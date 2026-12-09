--
--  Copyright (C) 2024-2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Characters.Handling;
with Ada.Strings.Fixed;

with GNAT.OS_Lib;
with GNAT.Regpat;
with GNATCOLL.OS.FS;
with GNATCOLL.OS.FSUtil;
with GNATCOLL.OS.Process;
with GNATCOLL.OS.Stat;
with GNATCOLL.Traces;
with GNATCOLL.Utils;

with GPR2.Build.Dependencies;
with GPR2.Build.Actions.Process.Post_Bind;
with GPR2.Build.Actions.Thread.Lib_Copy;
with GPR2.Build.Actions.Process.Compile.Ada;
with GPR2.Build.Actions.Process.Cargo_Support;
with GPR2.Build.Actions.Process.Link.Partial;
with GPR2.Build.External_Options;
with GPR2.Build.Source;
with GPR2.Build.View_Db;
with GPR2.Message;
with GPR2.Project.Attribute;
with GPR2.Project.Tree;
with GPR2.Reporter;
with GPR2.Source_Reference;
with GPR2.Source_Reference.Value;
with GPR2.Utils.File_IO;
with GPR2.Build.Response_Files;

package body GPR2.Build.Actions.Process.Link is

   Traces : constant GNATCOLL.Traces.Trace_Handle :=
              GNATCOLL.Traces.Create
                ("GPR.BUILD.ACTIONS.PROCESS.LINK", GNATCOLL.Traces.Off);

   function Generate_Export_File
     (Self : in out Object;
      From : Path_Name.Object) return Filename_Optional;
   --  Generates the export file that lists the symbols to be exported
   --  by the shared library.
   --  If not supported or an issue occured, Filename_Optional will be empty.

   function Object_Already_In_Cmd_Line
     (Self     : Object;
      Cmd_Line : in out GPR2.Build.Command_Line.Object;
      Object   : String) return Boolean;
   --  Returns true if the given object file is already present in the
   --  command line. The object will be first search as-is, then
   --  relative to the object object directory if the path is not absolute.

   function Depends_On_Partial_Link (Self : Object) return Boolean;
   --  Returns true if a partial linking output is used by this link action

   -------------------------------
   -- Add_Cyclic_Shared_Library --
   -------------------------------

   procedure Add_Cyclic_Shared_Library
     (Self    : in out Object;
      Library : Artifacts.Library.Object) is
   begin
      Self.Cyclic_Shared_Libraries.Append (Library);
   end Add_Cyclic_Shared_Library;

   ----------------------------------
   -- Add_Mapping_File_To_Cmd_Line --
   ----------------------------------

   procedure Add_Mapping_File_To_Cmd_Line
     (Self : Object; Cmd_Line : in out GPR2.Build.Command_Line.Object)
   is
      Attr : constant Project.Attribute.Object :=
        Self.View.Attribute (PRA.Linker.Map_File_Option);
   begin
      Cmd_Line.Add_Argument (Attr.Value.Text & To_String (Self.Mapping_File));
   end Add_Mapping_File_To_Cmd_Line;

   ----------------------------
   -- Add_Option_From_Binder --
   ----------------------------

   overriding
   procedure Add_Option_From_Binder
     (Self : in out Object; Option : String) is
   begin
      --  An empty option carries nothing to the link

      if Option /= "" then
         Self.Options_From_Binder.Append (Option);
      end if;
   end Add_Option_From_Binder;

   ---------------------
   -- Compute_Command --
   ---------------------

   overriding procedure Compute_Command
     (Self           : in out Object;
      Slot           : Positive;
      Cmd_Line       : in out GPR2.Build.Command_Line.Object;
      Signature_Only : Boolean)
   is
      pragma Unreferenced (Slot);

      function Add_Attr
        (Id           : Q_Attribute_Id;
         Index        : PAI.Object;
         Is_List      : Boolean;
         In_Signature : Boolean;
         Param        : String := "") return Boolean;

      procedure Append_Rpath_For_Each_Library_Search_Path;
      --  Add a rpath option for each library search path found in the
      --  command line.

      procedure Append_Rpath
        (Path : Path_Name.Object);

      procedure Check_Ada_Runtime_Needed
        (Libgnat : out Boolean;
         Libgnarl : out Boolean);
      --  When a shared library is linked without a binding phase, we need to
      --  detect if libgnat/libgnarl is needed or not. This uses the ali files
      --  for this end.


      Objects      : Tree_Db.Artifact_Sets.Set;
      Rpath        : Unbounded_String;
      Rpath_Origin : constant GPR2.Project.Attribute.Object :=
                       Self.Ctxt.Attribute (PRA.Run_Path_Origin);
      Runtime_Dir  : constant Path_Name.Object :=
        (if Self.Ctxt.Tree.Has_Runtime_Project
         then Self.Ctxt.Tree.Runtime_Project.Object_Directory
         else Path_Name.Undefined);

      --------------
      -- Add_Attr --
      --------------

      function Add_Attr
        (Id           : Q_Attribute_Id;
         Index        : PAI.Object;
         Is_List      : Boolean;
         In_Signature : Boolean;
         Param        : String := "") return Boolean
      is
         Attr : constant Project.Attribute.Object :=
                  Self.View.Attribute (Id, Index);
         Mode : constant Build.Command_Line.Signature_Mode :=
                  (if In_Signature
                   then Build.Command_Line.In_Signature
                   else Build.Command_Line.Ignore);
         Next_Arg_Is_Lib_Dir : Boolean := False;
         --  Set when the library directory option was given on its own, its
         --  path being the next value of the list. So, ("-L", "/my/path")
         --  instead of ("-L/my/path")

         procedure Add (Arg : String);
         --  Check for full path whenever possible

         procedure Add (Arg : String) is
            Lib_Dir_Expected : constant Boolean := Next_Arg_Is_Lib_Dir;
         begin
            Next_Arg_Is_Lib_Dir := False;

            if Arg'Length = 0 then
               --  There is nothing to resolve, and Filename_Type rejects an
               --  empty name, so hand the value over untouched.

               Cmd_Line.Add_Argument (Arg, Mode);

               return;
            end if;

            if Lib_Dir_Expected and then Arg (Arg'First) /= '-' then
               --  This value is the path of the option added just before. A
               --  value starting with '-' is another option instead, so the
               --  previous one was left without a path: handle this one
               --  normally below.

               Cmd_Line.Add_Argument
                 (Path_Name.Create_Directory
                    (Filename_Type (Arg), Self.Ctxt.Dir_Name.Value),
                  Mode);

               return;
            end if;

            if Arg (Arg'First) = '-' then
               if GNATCOLL.Utils.Starts_With
                 (Arg, Self.Tree.Linker_Lib_Dir_Option)
               then
                  declare
                     Sub : constant Value_Type :=
                             Arg
                               (Arg'First +
                                  Self.Tree.Linker_Lib_Dir_Option'Length
                                    .. Arg'Last);
                  begin
                     if Sub'Length > 0 then
                        declare
                           Path : constant Path_Name.Object :=
                                    Path_Name.Create_Directory
                                      (Filename_Type (Sub),
                                       Self.Ctxt.Dir_Name.Value);
                        begin
                           Cmd_Line.Add_Argument
                             (Self.Tree.Linker_Lib_Dir_Option &
                                Path.String_Value,
                              Mode);
                        end;

                     else
                        --  The option was given on its own, so its path is
                        --  the next value of the list: emit the option as is
                        --  and resolve that path when it comes in. Creating a
                        --  directory out of the empty suffix would raise.

                        Cmd_Line.Add_Argument (Arg, Mode);
                        Next_Arg_Is_Lib_Dir := True;
                     end if;
                  end;
               else
                  Cmd_Line.Add_Argument (Arg, Mode);
               end if;
            else
               declare
                  Full : constant Path_Name.Object :=
                           Path_Name.Create_File
                             (Filename_Type (Arg),
                              Self.Ctxt.Dir_Name.Value);
               begin
                  if Full.Exists then
                     Cmd_Line.Add_Argument (Full, Mode);
                  else
                     Cmd_Line.Add_Argument (Arg, Mode);
                  end if;
               end;
            end if;
         end Add;

      begin
         if not Attr.Is_Defined then
            return False;
         end if;

         if Is_List then
            for Idx in Attr.Values.First_Index .. Attr.Values.Last_Index loop
               if Idx < Attr.Values.Last_Index then
                  if Attr.Values.Element (Idx).Text'Length > 0 then
                     Add (Attr.Values.Element (Idx).Text);
                  end if;

               elsif Param'Length > 0
                 or else Attr.Values.Element (Idx).Text'Length > 0
               then
                  Add (Attr.Values.Element (Idx).Text & Param);
               end if;
            end loop;

         elsif Param'Length > 0 or else Attr.Value.Text'Length > 0 then
            Add (Attr.Value.Text & Param);
         end if;

         return True;
      end Add_Attr;

      ------------------
      -- Append_Rpath --
      ------------------

      procedure Append_Rpath (Path : Path_Name.Object) is
         use type Path_Name.Object;
      begin
         if Length (Rpath) /= 0 then
            --  ??? hard coded value: ok for now since this is not
            --  used on windows, but we may need an attribute for that
            --  at some point.
            Append (Rpath, ':');
         end if;

         if Rpath_Origin.Is_Defined then
            if Path = Runtime_Dir and then not Self.View.Tree.Is_Cross_Target
            then
               --  Keep an absolute runtime path first so installed libraries
               --  can find it after relocation. This is only useful for
               --  native targets. Cross targets only need the relative path,
               --  which is used by cross linkers to search absolute RPATHs
               --  inside the sysroot.

               Append (Rpath, String (Path.Dir_Name));
               Append (Rpath, ':');
            end if;

            --  ??? This processing is unix-oriented with unix
            --  path and directory delimiters. This is somewhat
            --  expected since this mechanism is not available on
            --  windows, but then we still need to properly cross
            --  compilation on windows hosts, so may need to
            --  "posixify" the paths here.

            declare
               From : constant Path_Name.Object :=
                 Self.Output.Path.Containing_Directory;
               Rel  : constant String :=
                        String (Path.Relative_Path (From));
               Last : constant Natural :=
                        (if Rel (Rel'Last) = '/'
                         then Rel'Last - 1
                         else Rel'Last);
            begin
               Append
                 (Rpath,
                  Rpath_Origin.Value.Text & "/" & Rel (Rel'First .. Last));
            end;
         else
            Append (Rpath, String (Path.Dir_Name));
         end if;
      end Append_Rpath;

      --------------------------------------------
      -- Add_Rpath_For_Each_Library_Search_Path --
      --------------------------------------------

      procedure Append_Rpath_For_Each_Library_Search_Path is
         Lib_Opt : constant Value_Type := Self.Tree.Linker_Lib_Dir_Option;
      begin
         for Arg of Cmd_Line.Argument_List loop
            if Arg'Length > Lib_Opt'Length
              and then GNATCOLL.Utils.Starts_With (Arg, Lib_Opt)
            then
               declare
                  Path : constant Path_Name.Object :=
                    Path_Name.Create_Directory
                      (Filename_Type
                         (Arg (Arg'First + Lib_Opt'Length .. Arg'Last)),
                       Self.Ctxt.Dir_Name.Value);
               begin
                  Append_Rpath (Path);
               end;
            end if;
         end loop;
      end Append_Rpath_For_Each_Library_Search_Path;

      ------------------------------
      -- Check_Ada_Runtime_Needed --
      ------------------------------

      procedure Check_Ada_Runtime_Needed
        (Libgnat : out Boolean;
         Libgnarl : out Boolean) is
      begin
         Libgnat  := False;
         Libgnarl := False;

         for Obj of Objects loop
            if Self.Tree.Has_Predecessor (Obj)
              and then
                Self.Tree.Predecessor (Obj) in Compile.Ada.Object'Class
            then
               Libgnat := True;

               declare
                  Comp : constant Compile.Ada.Object'Class :=
                           Compile.Ada.Object'Class
                             (Self.Tree.Predecessor (Obj));
               begin
                  if Comp.ALI_Is_Parsed
                    and then
                      GPR2.Build.Dependencies.Filenames.Contains
                        (Comp.ALI_Dependencies, "s-osinte.ads")
                  then
                     Libgnarl := True;

                     exit;
                  end if;
               end;
            end if;
         end loop;
      end Check_Ada_Runtime_Needed;

      Status       : Boolean;
      Src_Idx      : constant PAI.Object :=
                       (if not Self.Is_Library
                        then PAI.Create
                          (String (Self.Main_Src.Source.Simple_Name),
                           Case_Sensitive => File_Names_Case_Sensitive,
                           At_Pos         => Self.Main_Src.Index)
                        else PAI.Undefined);
      Link_Exec    : constant Boolean := Src_Idx.Is_Defined;
      Ign          : Boolean with Unreferenced;
      Lib_Dir_Opt  : constant Value_Type :=
                       Self.Tree.Linker_Lib_Dir_Option;
      Dash_l_Opts  : GPR2.Containers.Value_List;
      --  -l needs to be last in the command line, so we add them here and
      --  then append to the command line in the end
      Links_Rust   : Boolean :=
                       Self.View.Language_Ids.Contains (Rust_Language);
      --  Whether the view or its closure holds a Rust view

   begin
      Objects := Self.Embedded_Objects;

      for Lib of Self.Library_Dependencies loop
         declare
            Pred : constant Actions.Object'Class :=
              Self.Tree.Predecessor (Lib);
         begin
            if Pred not in Object'Class then
               --  Not a GPR2 link action (e.g. Cargo_Build): no embedded
               --  objects or standalone binder options to process.
               goto Next_Lib;
            end if;

            declare
               Link : constant Object'Class := Object'Class (Pred);
            begin
               --  Remove from this list of objects the ones that come from
               --  libraries.

               Objects.Difference (Link.Embedded_Objects);

               --  For standalone static libraries, linker options must be
               --  updated to ensure proper elaboration of the library. There
               --  are two possible scenarios:
               --  * If the library is externally built, the linker options are
               --    embedded within the library itself, typically in a custom
               --    section of the object file generated by the binder. An
               --    action should have been created to extract this
               --    information.
               --  * If the library is not externally built, the linker options
               --    can be directly retrieved from the associated action, as
               --    demonstrated in the following code.

               if not Self.Is_Library
                 and then not Link.View.Is_Externally_Built
                 and then Link.View.Is_Library
                 and then Link.View.Is_Static_Library
                 and then Link.View.Is_Library_Standalone
               then
                  for Opt of Link.Options_From_Binder loop
                     Traces.Trace
                       ("Adding the link option """
                        & Opt
                        & """ to "
                        & Self.UID.Image
                        & " coming from the static "
                        & " standalone library "
                        & String (Link.View.Library_Name));
                     Self.Add_Option_From_Binder (Opt);
                  end loop;
               end if;
            end;

            <<Next_Lib>>
         end;
      end loop;

      if Self.Is_Static_Library then
         declare
            Attr : constant GPR2.Project.Attribute.Object :=
                     Self.View.Attribute (PRA.Archive_Builder);
            First : Boolean := True;
         begin
            pragma Assert (Attr.Is_Defined, "No archiver is defined");

            for Val of Attr.Values loop
               if First then
                  --  The driver value
                  Cmd_Line.Set_Driver (Val.Text);
                  First := False;

               --  [eng/gpr/gpr-issues#446] Hack to speed up and ease the
               --  generation of archives :
               --  instead of using "ar cr" then use ranlib, we generate
               --  directly the symbol table by using "ar csr".

               elsif Val.Text = "cr" then
                  Cmd_Line.Add_Argument ("csr");
               else
                  Cmd_Line.Add_Argument (Val.Text);
               end if;
            end loop;

            declare
               Options : constant Project.Attribute.Object :=
                 Self.View.Attribute (PRA.Archive_Builder_Transient_Options);
            begin
               if Options.Is_Defined then
                  for Option of Options.Values loop
                     Cmd_Line.Add_Argument (Option.Text);
                  end loop;
               end if;
            end;

            Cmd_Line.Add_Argument (Self.Output.Path);
         end;

      else
         declare
            Attr : constant GPR2.Project.Attribute.Object :=
                     Self.Ctxt.Attribute (PRA.Linker.Driver);
         begin
            if not Attr.Is_Defined then
               return;
            end if;

            Cmd_Line.Set_Driver (Attr.Value.Text);
         end;

         if Src_Idx.Is_Defined then
            Status :=
              Add_Attr (PRA.Linker.Leading_Switches, Src_Idx, True, True);
         end if;

         if Self.Is_Library then

         --  shared lib case, add the leading and minimal options

            Status := Add_Attr
              (PRA.Leading_Library_Options, PAI.Undefined, True, True);
            Status := Add_Attr
              (PRA.Shared_Library_Minimum_Switches, PAI.Undefined, True, True);
         end if;

         Cmd_Line.Add_Argument ("-o");
         Cmd_Line.Add_Argument (Self.Output.Path);

         if not Self.View.Tree.Is_Windows_Target then
            declare
               Library_Version          : constant Project.Attribute.Object :=
                 Self.View.Attribute (PRA.Library_Version);
               Library_Version_Switches : constant Project.Attribute.Object :=
                 Self.View.Attribute (PRA.Library_Version_Switches);
            begin
               if Library_Version.Is_Defined
                 and then Library_Version_Switches.Is_Defined
               then
                  for Val of Library_Version_Switches.Values loop
                     Cmd_Line.Add_Argument
                       (Val.Text & Library_Version.Value.Text);
                  end loop;
               end if;
            end;
         end if;
      end if;

      for Obj of Objects loop
         Cmd_Line.Add_Argument
           (Artifacts.Files.Object'Class (Obj).Path,
            Build.Command_Line.Simple,
            Build.Command_Line.Obj);
      end loop;

      if not Self.Is_Static_Library then
         --  Add the runtime directory to the rpath: it won't be listed in the
         --  library dependencies.

         if Self.Ctxt.Tree.Has_Runtime_Project then
            Append_Rpath (Self.Ctxt.Tree.Runtime_Project.Object_Directory);
         end if;

         if Self.Lib_Dep_Circle then
            Cmd_Line.Add_Argument
              (Self.Ctxt.Attribute (PRA.Linker.Group_Start_Switch).Value.Text);
         end if;

         for Lib of Self.Library_Dependencies loop
            declare
               Lib_Path : constant GPR2.Path_Name.Object := Lib.Path;
            begin
               if Lib.Is_Static then

                  --  Add the static archive

                  Cmd_Line.Add_Argument (Lib_Path.String_Value);
               else
                  --  Shared library: add lib directory, rpath and -l flags.
                  --
                  --  Both come from the artifact rather than from the
                  --  producing view: a library built by Cargo sits in
                  --  Cargo's target directory under its crate name, not in
                  --  Library_Dir under Library_Name.

                  declare
                     Lib_Dir : constant Path_Name.Object :=
                       Lib_Path.Containing_Directory;
                     BN      : constant Value_Type := Lib.Link_Name;
                  begin
                     pragma Assert
                       (BN /= "",
                        "The shared library artifact carries no link name: "
                        & Lib_Path.String_Value);
                     Cmd_Line.Add_Argument
                       (Lib_Dir_Opt
                        & String
                            (Lib_Dir.Relative_Path (Self.Working_Directory)));
                     Append_Rpath (Lib_Dir);
                     Dash_l_Opts.Append ("-l" & String (BN));
                  end;
               end if;
            end;
         end loop;

         for C of Self.View.Closure loop
            declare
               Opt     : constant Project.Attribute.Object :=
                           C.Attribute (PRA.Linker.Linker_Options);
               Lib_Opt : constant Value_Type :=
                           Self.Tree.Linker_Lib_Dir_Option;
               use GNATCOLL.Utils;
            begin
               if Opt.Is_Defined then
                  for Val of Opt.Values loop
                     declare
                        Arg  : constant Value_Type := Val.Text;
                        Path : Path_Name.Object;
                     begin
                        if Arg'Length = 0 then
                           --  Ignore
                           null;

                        elsif Arg'Length >= Lib_Opt'Length
                          and then Starts_With (Arg, Lib_Opt)
                        then
                           --  Need to check that any -L<path> option has an
                           --  absolute dir.

                           Path := Path_Name.Create_Directory
                             (Filename_Type
                                (Arg (Arg'First + Lib_Opt'Length .. Arg'Last)),
                              C.Dir_Name.Value);
                           Cmd_Line.Add_Argument
                             (Lib_Opt & Path.String_Value);

                        elsif Arg (Arg'First) = '-' then
                           --  ??? How about case where linker switches don't
                           --  start with a dash?

                           if Starts_With (Arg, "-l") then
                              Dash_l_Opts.Append (Arg);
                           else
                              Cmd_Line.Add_Argument (Val.Text);
                           end if;

                        else
                           --  Check for relative paths and translate them
                           --  as absolute.

                           Cmd_Line.Add_Argument
                             (Path_Name.Create_File
                                (Filename_Type (Val.Text),
                                 C.Dir_Name.Value));
                        end if;
                     end;
                  end loop;
               end if;

               if C.Language_Ids.Contains (Rust_Language) then
                  Links_Rust := True;
               end if;
            end;
         end loop;

         if Links_Rust then

            --  A link mixing Rust and GPR code needs switches of its own,
            --  which depend on the target only. This should be moved to the
            --  KB, but probably with a new attribute, since these options must
            --  be added only when linking a Rust view, and Linker_Options is
            --  not an indexed attribute.

            for Opt of Cargo_Support.Link_Options (Self.View) loop
               if GNATCOLL.Utils.Starts_With (Opt, "-l") then
                  Dash_l_Opts.Append (Opt);
               else
                  Cmd_Line.Add_Argument (Opt);
               end if;
            end loop;
         end if;

         for Arg of Dash_l_Opts loop
            Cmd_Line.Add_Argument (Arg);
         end loop;

         if Self.Lib_Dep_Circle then
            Cmd_Line.Add_Argument
              (Self.Ctxt.Attribute (PRA.Linker.Group_End_Switch).Value.Text);
         end if;
      end if;

      if Link_Exec then
         --  Add switches for linking an executable
         Status := Add_Attr (PRA.Linker.Switches, Src_Idx, True, True);

         if not Status then
            Status := Add_Attr
              (PRA.Linker.Default_Switches,
               PAI.Create
                 (Self.View.Visible_Source (Self.Main_Src.Source).Language),
               True,
               True);
         end if;
      end if;

      if not Self.Is_Static_Library then
         --  Add -largs

         for Arg
           of Self.Tree.External_Options.Fetch
             (External_Options.Linker, GPR2.No_Language)
         loop
            Cmd_Line.Add_Argument (Arg);
         end loop;
      end if;

      --  Runtime flags usually come from the binder. However, there is no
      --  binding phase when creating a non-standalone library. Therefore,
      --  we need to add the runtime flags manually in this case. Note that
      --  static libraries do not require any runtime flags, so we are
      --  processing only the shared libraries here, and moreover this is only
      --  needed on Windows.

      if Self.View.Tree.Has_Runtime_Project
        and then Self.View.Is_Library
        and then not Self.Tree.View_Database (Self.View).Is_Ada_Runtime
        and then not Self.View.Is_Library_Standalone
        and then Self.View.Is_Shared_Library
      then
         declare
            Gnat_Version          : constant String :=
                                      Self.View.Tree.Ada_Compiler_Version;
            Needs_Libgnat         : Boolean;
            Needs_Libgnarl        : Boolean;
            Must_Not_Link_Runtime : constant Boolean :=
              (for some Opt of Self.Tree.External_Options.Fetch
                 (Build.External_Options.Binder, GPR2.No_Language)
               => Opt = "-nostdlib");
            --  -nostdlib passed to the linker prevents standard libraries like
            --  libgcc or libc to be linked, but it does not impact libgnat.
            --  The linking against libgnat is all controlled by the binder,
            --  so even if shared libraries don't have one executed, rely on
            --  its value.

         begin
            if Gnat_Version /= "" then
               if not Must_Not_Link_Runtime then
                  Check_Ada_Runtime_Needed (Needs_Libgnat, Needs_Libgnarl);

                  if Needs_Libgnat then
                     if Needs_Libgnarl then
                        Cmd_Line.Add_Argument ("-lgnarl-" & Gnat_Version);
                     end if;

                     Cmd_Line.Add_Argument ("-lgnat-" & Gnat_Version);
                  end if;
               end if;

               --  Stay coherent with gcc that also adds the path to its
               --  runtime directory even with -nostdlib
               Cmd_Line.Add_Argument
                 (Self.Tree.Linker_Lib_Dir_Option &
                 Self.View.Tree.Runtime_Project.Object_Directory.String_Value);
            end if;
         end;
      end if;

      if Self.Mapping_File /= Null_Unbounded_String then
         Self.Add_Mapping_File_To_Cmd_Line (Cmd_Line);
      end if;

      if not Self.View.Is_Library
        or else Self.View.Is_Shared_Library
      then
         for Option of Self.Options_From_Binder loop

            --  ??? Weird bug on windows happening when a backslash is ending
            --  the argument, and the arg contains a space, then ld reacts just
            --  as if there was some hidden \" ending the argument and thus
            --  escapes the rest of the command line. Skip any trailing
            --  backslash...

            if Option (Option'Last) = '\' then
               Cmd_Line.Add_Argument
                 (Option (Option'First .. Option'Last - 1));
            else
               Cmd_Line.Add_Argument (Option);
            end if;
         end loop;
      end if;

      if Self.View.Is_Library and then not Self.Is_Static then
         if not Self.View.Is_Library_Standalone then
            --  In case of a shared non-standalone library, there's no binding
            --  phase so the potential pragma Linker_Options present in its
            --  closure are not parsed. So we need to walk through the Ali
            --  files to pick them up here.

            for Obj of Objects loop
               if Self.Tree.Has_Predecessor (Obj)
                 and then Self.Tree.Predecessor (Obj)
                          in Compile.Ada.Object'Class
               then
                  for Opt of
                    Compile.Ada.Object (Self.Tree.Predecessor (Obj))
                      .ALI_Linker_Options
                  loop
                     declare
                        First : Natural := Opt'First;
                        Idx   : Natural := Opt'First;
                     begin
                        while Idx < Opt'Last loop
                           if Opt'Last - Idx > 3
                             and then Opt (Idx .. Idx + 3) = "{00}"
                           then
                              Cmd_Line.Add_Argument (Opt (First .. Idx - 1));
                              Idx := Idx + 4;
                              First := Idx;
                           else
                              Idx := Idx + 1;
                           end if;
                        end loop;

                        Cmd_Line.Add_Argument (Opt (First .. Opt'Last));
                     end;
                  end loop;
               end if;
            end loop;
         end if;
      end if;

      if Self.View.Is_Library and then not Self.Depends_On_Partial_Link then
         --  Linker options should be handled by the partial link actions,
         --  if present, or otherwise by this action.

         Self.Process_Library_Options (Cmd_Line, Signature_Only);
      end if;

      --  For shared libs, use an export symbol file when possible

      if Self.Is_Library and then not Self.Is_Static then
         Self.Handle_Export_File (Cmd_Line, Signature_Only, False);
      end if;

      if Link_Exec then
         Status :=
           Add_Attr (PRA.Linker.Required_Switches, PAI.Undefined, True, True);

         Status :=
           Add_Attr (PRA.Linker.Trailing_Switches, Src_Idx, True, True);
      end if;

      --  Filter out some duplicates that may happen during command line
      --  construction:

      --  on 32-bit windows, contradictory --shared-libgcc and --static-libgcc
      --  lead to invalid link for cross-handling of c++/Ada exceptions. Only
      --  the last one should remain.
      --  ??? That's the linker's job to handle those contradictory switches,
      --  we probably can do something to fix it rather than this very specific
      --  handling. All other linkers seem to handle that properly.
      --  ??? If we want to have a generic answer to this kind of situation,
      --  how to express that in KB terms?

      Cmd_Line.Filter_Conflicting_Switches
        ("-static-libgcc", "-shared-libgcc");

      if not Self.Is_Static_Library then
         if Link_Exec then
            Append_Rpath_For_Each_Library_Search_Path;
         end if;

         --  Ignore: no presence of Run_Path_Option is expected if
         --  Run_Path_Option is not available, like with windows dlls.

         if not Self.No_Rpath and then Length (Rpath) > 0 then
            Ign := Add_Attr
              (PRA.Run_Path_Option,
               PAI.Undefined,
               True,
               True,
               -Rpath);
         end if;
      end if;


      --  Finally remove any duplicated --specs switch as this may cause
      --  trouble by introducing duplicated symbols in the result.

      Cmd_Line.Filter_Duplicate_Switches ("--specs");

      --  Same for linker scripts, this time keeping the first one seen on the
      --  command line so that order is respected.

      Cmd_Line.Filter_Duplicate_Switches ("-T", Keep_Leftmost => True);
   end Compute_Command;

   ----------------------------
   -- Compute_Response_Files --
   ----------------------------

   overriding procedure Compute_Response_Files
     (Self           : in out Object;
      Cmd_Line       : in out GPR2.Build.Command_Line.Object)
   is
      use Build.Response_Files;

      CL_Max_Length_Attr : constant Project.Attribute.Object :=
                             Self.View.Attribute
                               (PRA.Linker.Max_Command_Line_Length);
      CL_Max_Length      : constant Natural :=
                             (if CL_Max_Length_Attr.Is_Defined
                              then Natural'Value
                                (CL_Max_Length_Attr.Value.Text)
                              else Natural'Last);
      Format_Attr        : constant Project.Attribute.Object :=
                             Self.View.Attribute
                               (PRA.Linker.Response_File_Format);
      Format             : Response_File_Format := None;
      Switches_Attr      : constant Project.Attribute.Object :=
                             Self.View.Attribute
                               (PRA.Linker.Response_File_Switches);
      Switches           : constant Containers.Source_Value_List :=
                             (if Switches_Attr.Is_Defined
                              then Switches_Attr.Values
                              else Containers.Empty_Source_Value_List);
   begin
      if Cmd_Line.Total_Length <= CL_Max_Length then
         return;
      end if;

      --  [eng/gpr/gpr-issues#446]
      --  The archive builder has a specific format for its response file
      --  which does not correspond to what the attribute
      --  Response_File_Format yields hence the need to override here.
      --  This should probably be dealt with the KB.
      if Object'Class (Self).Is_Static_Library then
         Format := GNU_Archiver;
      elsif Format_Attr.Is_Defined then
         Format :=
           GPR2.Build.Response_Files.Response_File_Format'Value
             (Format_Attr.Value.Text);
         Traces.Trace ("Using response file format " & Format'Image);
      end if;

      Self.Response_Files.Initialize
        (Format,
         Linker,
         Switches);

      if Format in GCC_Formatting_Required then
         declare
            Resp_File : constant Tree_Db.Temp_File :=
                          Self.Get_Or_Create_Temp_File
                            ("response_file", Local);
         begin
            Self.Response_Files.Register
              (Resp_File.FD,
               Resp_File.Path,
               Secondary => True);
         end;
      end if;

      declare
         RF_Name   : constant Filename_Type :=
                       (if Format in GCC_Formatting_Required
                        then "encapsulated_"
                        else "") & "response_file";
         Resp_File : constant Tree_Db.Temp_File :=
                       Self.Get_Or_Create_Temp_File
                         (RF_Name, Local);
      begin
         Self.Response_Files.Register
           (Resp_File.FD,
            Resp_File.Path);
      end;

      Self.Response_Files.Create (Cmd_Line);
   end Compute_Response_Files;

   -----------------------
   -- Compute_Signature --
   -----------------------

   overriding
   procedure Compute_Signature
     (Self : in out Object; Check_Checksums : Boolean) is
   begin
      for Obj of Self.Embedded_Objects loop
         if not Self.Signature.Add_Input (Obj, Check_Checksums) then
            return;
         end if;
      end loop;

      for Obj of Self.Signature_Only_Objects loop
         if not Self.Signature.Add_Input (Obj, Check_Checksums) then
            return;
         end if;
      end loop;

      for Lib of Self.Library_Dependencies loop
         if Lib.Is_Static
           and then not Self.Signature.Add_Input (Lib, Check_Checksums)
         then
            return;
         end if;
      end loop;

      if Self.Lib_Symbol_File.Is_Defined then
         if not Self.Signature.Add_Input
           (Self.Lib_Symbol_File, Check_Checksums)
         then
            return;
         end if;
      end if;

      if not Self.Signature.Add_Output (Self.Output, Check_Checksums)
      then
         return;
      end if;
   end Compute_Signature;

   -----------------------------
   -- Depends_On_Partial_Link --
   -----------------------------

   function Depends_On_Partial_Link (Self : Object) return Boolean is
   begin
      for Input of Self.Tree.Inputs (Self.UID) loop
         if Self.Tree.Has_Predecessor (Input)
            and then Self.Tree.Predecessor (Input)
                     in GPR2.Build.Actions.Process.Link.Partial.Object'Class
         then
            return True;
         end if;
      end loop;

      return False;
   end Depends_On_Partial_Link;

   ----------------------
   -- Embedded_Objects --
   ----------------------

   function Embedded_Objects
     (Self : Object'Class) return Build.Tree_Db.Artifact_Sets.Set
   is
   begin
      return Result : Tree_Db.Artifact_Sets.Set do
         for Input of Self.Tree.Inputs (Self.UID) loop
            --  Action inputs can be of various types, but objects at least
            --  inherit from Artifacts.Files.Object.
            --  Libraries are represented by the Artifact.Library class, which
            --  we ignore since we are only interested in the objects contained
            --  within the libraries.

            if Input in Artifacts.Files.Object'Class and then
               Input not in Artifacts.Library.Object'Class
            then
               Result.Include (Input);
            end if;
         end loop;
      end return;
   end Embedded_Objects;

   --------------------------
   -- Generate_Export_File --
   --------------------------

   function Generate_Export_File
     (Self : in out Object;
      From : Path_Name.Object) return Filename_Optional
   is
      procedure Extract_Symbols (Obj : Path_Name.Object);

      Syms    : GPR2.Containers.Value_Set;
      Obj     : Path_Name.Object;
      Nm      : constant Project.Attribute.Object :=
                  Self.View.Attribute (PRA.Object_Lister);
      Nm_Cmd  : GNATCOLL.OS.Process.Argument_List;
      Matcher : constant GNAT.Regpat.Pattern_Matcher :=
                  GNAT.Regpat.Compile
                    (Self.View.Attribute
                       (PRA.Object_Lister_Matcher).Value.Text);
      Attrs   : GNATCOLL.OS.Stat.File_Attributes;

      ---------------------
      -- Extract_Symbols --
      ---------------------

      procedure Extract_Symbols (Obj : Path_Name.Object)
      is
         use GNATCOLL.OS;
         use GPR2.Reporter;
         Args   : GNATCOLL.OS.Process.Argument_List := Nm_Cmd;
         Status : Integer;
         Output : Unbounded_String;
      begin
         Args.Append (String (Obj.Relative_Path (Self.Working_Directory)));

         if Self.Tree.Reporter.User_Verbosity >= Verbose
           or else (Self.Tree.Reporter.User_Verbosity = Unset
                    and then Self.Tree.Reporter.Verbosity >= Verbose)
         then
            declare
               Img   : Unbounded_String;
               First : Boolean := True;
            begin
               for A of Args loop
                  if First then
                     First := False;
                  else
                     Append (Img, " ");
                  end if;

                  Append (Img, A);
               end loop;

               Self.Tree.Reporter.Report (-Img);
            end;
         end if;

         begin
            Output := GNATCOLL.OS.Process.Run
              (Args,
               Cwd    => Self.Working_Directory.String_Value,
               Stderr => FS.Standout,
               Status => Status);

         exception
            when GNATCOLL.OS.OS_Error =>
               Status := -1;
         end;

         declare
            use GNAT.Regpat;

            Outp    : constant String := -Output;
            Idx     : Natural := Outp'First;
            Matches : Match_Array (1 .. Paren_Count (Matcher));
         begin
            loop
               GNAT.Regpat.Match
                 (Self       => Matcher,
                  Data       => Outp,
                  Matches    => Matches,
                  Data_First => Idx);

               exit when Matches (1).First = 0;

               if Outp (Matches (1).Last) = ASCII.CR then
                  Matches (1).Last := Matches (1).Last - 1;
               end if;

               Syms.Include (Outp (Matches (1).First .. Matches (1).Last));
               Idx := Matches (1).Last + 1;
               exit when Idx > Outp'Last;
            end loop;
         end;
      end Extract_Symbols;

   begin
      if not From.Is_Defined then
         --  Add symbold from the Ada interface:
         for V of Nm.Values loop
            Nm_Cmd.Append (V.Text);
         end loop;

         for CU of Self.Interface_Units loop
            declare
               --  Only Ada sources considered here
               UID  : constant Compile.Ada.Ada_Compile_Id :=
                        Compile.Ada.Create (CU);
               Comp : constant Compile.Ada.Object :=
                        Compile.Ada.Object (Self.Tree.Action (UID));
            begin
               Extract_Symbols (Comp.Object_File.Path);
            end;
         end loop;

         --  Now add symbols from the non-Ada interfaces
         for C in Self.Ctxt.Interface_Sources.Iterate loop
            declare
               Path : constant Filename_Type :=
                        Containers.Source_Path_To_Sloc.Key (C);
               Src  : constant Build.Source.Object :=
                        Self.Ctxt.Visible_Source (Path);
            begin
               if not Src.Has_Units then
                  if Src.Kind = S_Body then
                     --  Found a non-Ada body as part of the interface, add its
                     --  corresponding object file
                     declare
                        Comp_Id : constant Compile.Compile_Id'Class :=
                                    Compile.Create
                                      (Src.Path_Name.Simple_Name,
                                       Src.Language,
                                       Src.Owning_View);
                        Comp    : constant Compile.Object :=
                                    Compile.Object
                                      (Self.Tree.Action (Comp_Id));
                     begin
                        Extract_Symbols (Comp.Object_File.Path);
                     end;

                  else
                     --  ??? A spec is declared as Interfaces, old tool used
                     --  to consider basename.o as a candidate which looks
                     --  sematically wrong. However considering the history,
                     --  let's lookup for an equivalent .c file and use it if
                     --  it exists.

                     --  ??? Ideally we should build the spec with the current
                     --  view's attributes, and extract the undefined symbols
                     --  (which are the symbols the spec wants to include).

                     declare
                        Attr    : constant Project.Attribute.Object :=
                                    Self.Ctxt.Attribute
                                      (PRA.Naming.Body_Suffix,
                                       PAI.Create (Src.Language));
                        pragma Assert (Attr.Is_Defined,
                                       "Source spec found in interfaces " &
                                         "without proper implementation " &
                                         "definition");
                        Suffix  : constant Simple_Name :=
                                    Simple_Name (Attr.Value.Text);
                        Eq_Body : constant Simple_Name :=
                                    Src.Path_Name.Base_Filename & Suffix;
                        Src_B   : constant Build.Source.Object :=
                                    Self.Ctxt.Visible_Source (Eq_Body);
                     begin
                        if Src_B.Is_Defined then
                           declare
                              Comp_Id : constant Compile.Compile_Id'Class :=
                                          Compile.Create
                                            (Src_B.Path_Name.Simple_Name,
                                             Src_B.Language,
                                             Src.Owning_View);
                              Comp    : constant Compile.Object :=
                                          Compile.Object
                                            (Self.Tree.Action (Comp_Id));
                           begin
                              Extract_Symbols (Comp.Object_File.Path);
                           end;

                           --  ??? if Src_B is undefined we should probably
                           --  issue a warning that the spec in the interface
                           --  is unused.
                        end if;
                     end;
                  end if;
               end if;
            end;
         end loop;

         --  Finally don't forget the binder-generated object if any

         if not Self.Bind.Is_Empty then
            declare
               Bind : constant Ada_Bind.Object :=
                        Ada_Bind.Object (Self.Tree.Action (-Self.Bind));
            begin
               Obj := Bind.Post_Bind.Object_File.Path;
            end;

            Extract_Symbols (Obj);
         end if;

      else
         --  Read the symbols from the specified file

         Attrs := GNATCOLL.OS.Stat.Stat (From.String_Value);

         if not GNATCOLL.OS.Stat.Is_File (Attrs) then
            Self.Tree.Reporter.Report
              (GPR2.Message.Create
                 (GPR2.Message.Critical_Error,
                  '"' & From.String_Value & """ is not a file",
                  GPR2.Source_Reference.Create
                    (Self.Ctxt.Path_Name.Value, 0, 0)));
            return "";

         elsif not GNATCOLL.OS.Stat.Is_Readable (Attrs) then
            Self.Tree.Reporter.Report
              (GPR2.Message.Create
                 (GPR2.Message.Critical_Error,
                  '"' & From.String_Value & """ is not a readable",
                  GPR2.Source_Reference.Create
                    (Self.Ctxt.Path_Name.Value, 0, 0)));
            return "";

         elsif GNATCOLL.OS.Stat.Length (Attrs) >
           Long_Long_Integer (Natural'Last)
         then
            Self.Tree.Reporter.Report
              (GPR2.Message.Create
                 (GPR2.Message.Critical_Error,
                  '"' & From.String_Value & """ is too big",
                  GPR2.Source_Reference.Create
                    (Self.Ctxt.Path_Name.Value, 0, 0)));
            return "";
         end if;

         declare
            Buffer : String (1 .. Natural (GNATCOLL.OS.Stat.Length (Attrs)));
            FD     : constant GNATCOLL.OS.FS.File_Descriptor :=
                       GNATCOLL.OS.FS.Open (From.String_Value);
            Ign    : Natural with Unreferenced;
            First  : Natural := 1;
            Last   : Natural;

         begin
            Ign := GNATCOLL.OS.FS.Read (FD, Buffer);
            GNATCOLL.OS.FS.Close (FD);

            while First < Buffer'Last loop
               --  Look from the First index instead of First + 1 to not match
               --  an empty line as an empty symbol.
               Last := GNATCOLL.Utils.Line_End (Buffer, First);

               declare
                  Line : constant String :=
                           Ada.Strings.Fixed.Trim
                             (Buffer (First .. Last),
                              Ada.Strings.Both);
               begin
                  if Line'Length > 0 then
                     Syms.Include (Line);
                  end if;
               end;

               First := GNATCOLL.Utils.Next_Line
                 (Buffer, Natural'Max (First, Last));
            end loop;
         end;
      end if;

      if not Syms.Is_Empty then
         declare
            type Supported_Export_File_Format is (Flat, GNU, DEF);

            File_Format : Supported_Export_File_Format := GNU;
            Attr        : constant GPR2.Project.Attribute.Object :=
                            Self.View.Attribute
                              (PRA.Linker.Export_File_Format);
            Tmp         : Tree_Db.Temp_File :=
                            Actions.Get_Or_Create_Temp_File
                              (Self,
                               "syms_export",
                               Local,
                               ".def",
                               Bounded_Path => True);
         begin
            if Attr.Is_Defined then
               File_Format :=
                 Supported_Export_File_Format'Value (Attr.Value.Text);
            end if;

            if File_Format = GNU then
               GNATCOLL.OS.FS.Write
                 (Tmp.FD,
                  "SYMS {" & ASCII.LF &
                    "   global:" & ASCII.LF);
            elsif File_Format = DEF then
               GNATCOLL.OS.FS.Write
                 (Tmp.FD,
                  "EXPORTS" & ASCII.LF);
            end if;

            for S of Syms loop
               GNATCOLL.OS.FS.Write (Tmp.FD, S);

               if File_Format = GNU then
                  GNATCOLL.OS.FS.Write (Tmp.FD, ";");
               end if;

               GNATCOLL.OS.FS.Write (Tmp.FD, "" & ASCII.LF);
            end loop;

            if File_Format = GNU then
               GNATCOLL.OS.FS.Write
                 (Tmp.FD,
                  "   local: *;" & ASCII.LF &
                    "};" & ASCII.LF);
            end if;

            GNATCOLL.OS.FS.Close (Tmp.FD);

            return Tmp.Path;
         end;
      else
         return "";
      end if;
   end Generate_Export_File;

   ------------------------
   -- Handle_Export_File --
   ------------------------

   procedure Handle_Export_File
     (Self           : in out Object;
      Cmd_Line       : in out GPR2.Build.Command_Line.Object;
      Signature_Only : Boolean;
      No_Warning     : Boolean)
   is
      use GPR2.Project;
      Export_File_Switch : constant Project.Attribute.Object :=
                             Self.View.Attribute
                               (PRA.Linker.Export_File_Switch);
      Symbol_File        : Path_Name.Object;
      Export_Policy_Attr : constant Project.Attribute.Object :=
                             Self.View.Attribute
                               (PRA.Library_Symbol_Policy);
      type Symbol_Policy is (Restricted, Unrestricted);
      Export_Policy      : constant Symbol_Policy :=
                             (if not Export_Policy_Attr.Is_Defined
                              or else Name_Type
                                (Export_Policy_Attr.Value.Text) =
                                "restricted"
                              then Restricted
                              else Unrestricted);

   begin
      if Self.View.Library_Standalone = No then
         --  On Windows, if we are building a standard library or a library
         --  with unrestricted symbol-policy make sure all symbols are
         --  exported.

         if Self.View.Tree.Is_Windows_Target
           and then (Export_Policy = Unrestricted
                     or else Self.Ctxt.Library_Standalone = No
                     or else not Export_File_Switch.Is_Defined)
         then
            --  This is needed if an object contains a declspec(dllexport)
            --  as in this case only the specified symbols will be exported.
            --  That is the linker change from export-all to export only the
            --  symbols specified as dllexport.

            --  ??? Create a proper Linker attribute for that

            Cmd_Line.Add_Argument ("-Wl,--export-all-symbols");
         end if;

         return;
      end if;

      if Signature_Only then
         --  Don't go further, as this generates a temporary file
         return;
      end if;

      if Export_Policy = Unrestricted then
         --  unrestricted symbol policy: export all symbols. Nothing to do
         --  appart emitting a warning if a library symbol file is defined

         if not No_Warning then
            if Self.Lib_Symbol_File.Is_Defined then
               Self.Tree.Reporter.Report
                 (GPR2.Message.Create
                    (GPR2.Message.Warning,
                     "Library_Symbol_File attribute is ignored",
                     Self.View.Attribute
                       (PRA.Library_Symbol_File).Value));
               Self.Tree.Reporter.Report
                 (GPR2.Message.Create
                    (GPR2.Message.Warning,
                     "because Library_Symbol_Policy attribute has """ &
                       Export_Policy_Attr.Value.Text & """ value",
                     Export_Policy_Attr.Value));
            end if;
         end if;

         return;
      end if;

      if Export_File_Switch.Is_Defined then
         declare
            Tmp_File : constant Filename_Optional :=
                         Self.Generate_Export_File
                           (Self.Lib_Symbol_File.Path);
         begin
            if Tmp_File'Length > 0 then
               Symbol_File := Path_Name.Create_File (Tmp_File);
            end if;
         end;

         if Symbol_File.Is_Defined then
            Cmd_Line.Add_Argument
              (Export_File_Switch.Value.Text &
                 (if On_Windows then
                     GPR2.Utils.File_IO.Native_Path (Symbol_File.String_Value)
                  else String
                    (Symbol_File.Relative_Path (Self.Working_Directory))),
               Build.Command_Line.Ignore);
         end if;
      end if;
   end Handle_Export_File;

   -----------------------------------
   -- Has_Transient_Archive_Options --
   -----------------------------------

   function Has_Transient_Archive_Options
     (Self : Object'Class) return Boolean is
   begin
      if not Self.Is_Static_Library then
         return False;
      end if;

      declare
         Attr : constant Project.Attribute.Object :=
           Self.View.Attribute (PRA.Archive_Builder_Transient_Options);
      begin
         return Attr.Is_Defined and then not Attr.Values.Is_Empty;
      end;
   end Has_Transient_Archive_Options;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Self     : in out Object;
      Kind     : Link_Kind;
      Context  : GPR2.Project.View.Object       := GPR2.Project.View.Undefined;
      Src      : Compilation_Unit.Unit_Location := Compilation_Unit.No_Unit;
      No_Rpath : Boolean                        := True;
      Output   : Filename_Optional              := "")
   is
      Attr : GPR2.Project.Attribute.Object;
   begin
      --  Ensure the object wasn't previously initialized prior to this call
      Self := Undefined;

      case Kind is
         when Executable =>
            declare
               Exec : GPR2.Path_Name.Object;
            begin
               Self.Is_Library := False;
               Self.Main_Src   := Src;
               Self.Ctxt       := Src.View;
               Self.No_Rpath   := No_Rpath;

               if Output'Length = 0 then
                  Exec :=
                    Self.Ctxt.Executable (Src.Source.Simple_Name, Src.Index);
               else
                  if GNAT.OS_Lib.Is_Absolute_Path (String (Output)) then
                     Exec := Path_Name.Create_File (Output);
                  else
                     declare
                        Suff : constant Filename_Optional :=
                          Self.Ctxt.Executable_Suffix;
                     begin
                        if Ada.Strings.Fixed.Index (String (Output), ".") = 0
                        then
                           Exec :=
                             Self.Ctxt.Executable_Directory.Compose
                               (Output & Suff);
                        else
                           Exec :=
                             Self.Ctxt.Executable_Directory.Compose (Output);
                        end if;
                     end;
                  end if;
               end if;

               Self.Executable := Artifacts.Files.Create (Exec);
            end;

         when Global_Archive =>
            declare
               Project_Name_Low : constant String :=
                                    Ada.Characters.Handling.To_Lower
                                      (String (Context.Name));
               Library_Filename : constant Simple_Name :=
                                    "lib" & Filename_Type (Project_Name_Low) &
                                  Context.Tree.Configuration.Archive_Suffix;
            begin
               Self.Ctxt       := Context;
               Self.Is_Library := True;
               Self.Is_Static  := True;
               Self.Library    := Artifacts.Library.Create_Static
                 (Context.Object_Directory.Compose (Library_Filename));
            end;

         when Library =>
            Self.Ctxt       := Context;
            Self.Is_Library := True;
            Self.Is_Static  := Context.Is_Static_Library;

            declare
               function Link_Name return Value_Type;
               --  The base name to link against, without prefix, extension
               --  nor version. Only a shared library has one.

               ---------------
               -- Link_Name --
               ---------------

               function Link_Name return Value_Type is
                  Prefix : constant Value_Type :=
                    Context.Attribute (PRA.Shared_Library_Prefix)
                      .Value.Text;
                  BN     : constant String :=
                    String
                      (Context.Library_Filename (Without_Version => True)
                         .Base_Name);
               begin
                  pragma Assert
                    (GNATCOLL.Utils.Starts_With (BN, String (Prefix)),
                     "The library artifact name doesn't start"
                     & " with the prefix """ & String (Prefix) & """");

                  return
                    Value_Type (BN (BN'First + Prefix'Length .. BN'Last));
               end Link_Name;

            begin
               if Context.Is_Static_Library then
                  Self.Library :=
                    Artifacts.Library.Create_Static
                      (Context.Library_Filename);
               else
                  Self.Library :=
                    Artifacts.Library.Create_Shared
                      (Context.Library_Filename, Link_Name => Link_Name);
               end if;
            end;

            Self.No_Rpath   := No_Rpath;

            Attr := Context.Attribute (PRA.Library_Symbol_File);

            if Attr.Is_Defined then
               Self.Lib_Symbol_File :=
                 Artifacts.Files.Create
                   (Path_Name.Create_File
                      (Filename_Type (Attr.Value.Text),
                       Context.Dir_Name.Value));
            end if;
      end case;
   end Initialize;

   ---------------------
   -- Interface_Units --
   ---------------------

   function Interface_Units
     (Self : Object'Class) return Compilation_Unit.Maps.Map
   is
      Units : Compilation_Unit.Maps.Map;
   begin
      if Self.Ctxt.Is_Library_Standalone then
         Units := Self.Ctxt.Interface_Closure;

         if not Self.Bind.Is_Empty then
            for CU of Ada_Bind.Object
              (Self.Tree.Action (-Self.Bind)).Extended_Interface
            loop
               Units.Include (CU.Name, CU);
            end loop;
         end if;

      else
         Units := Self.Ctxt.Own_Units;
      end if;

      return Units;
   end Interface_Units;

   --------------------------
   -- Library_Dependencies --
   --------------------------

   function Library_Dependencies
     (Self : Object'Class) return Artifacts.Library.Vectors.Vector is
   begin
      return Result : Artifacts.Library.Vectors.Vector do
         for Input of Self.Tree.Inputs (Self.UID) loop
            if Input in Artifacts.Library.Object'Class then
               Result.Append (Artifacts.Library.Object (Input));
            end if;
         end loop;
         Result.Append (Self.Cyclic_Shared_Libraries);
      end return;
   end Library_Dependencies;

   --------------------------------
   -- Object_Already_In_Cmd_Line --
   --------------------------------

   function Object_Already_In_Cmd_Line
     (Self     : Object;
      Cmd_Line : in out GPR2.Build.Command_Line.Object;
      Object   : String) return Boolean is
   begin
      if Cmd_Line.Argument_List.Contains (Object) then
         return True;
      end if;

      declare
         Object_Path : constant GPR2.Path_Name.Object :=
           Path_Name.Create_File
             (Filename_Type (Object), Self.View.Object_Directory.Value);
      begin
         for Arg of Cmd_Line.Argument_List loop
            declare
               use type GPR2.Path_Name.Object;

               Arg_Path : constant Path_Name.Object :=
                 Path_Name.Create_File
                   (Filename_Type (Arg), Self.View.Object_Directory.Value);
            begin
               if Arg_Path = Object_Path then
                  return True;
               end if;
            end;
         end loop;
      end;

      return False;
   end Object_Already_In_Cmd_Line;

   -----------------------
   -- On_Tree_Insertion --
   -----------------------

   overriding function On_Tree_Insertion
     (Self     : Object;
      Db       : in out GPR2.Build.Tree_Db.Object) return Boolean
   is
      UID : constant Actions.Action_Id'Class := Object'Class (Self).UID;
   begin
      if not Db.Add_Output (UID, Self.Output) then
         return False;
      end if;

      if Self.Is_Library and then not Self.Is_Static then
         --  Shared libraries may need symbolic links, reflect that at the
         --  tree db level

         for Variant of Self.Ctxt.Library_Filename_Variants loop
            declare
               Path : constant GPR2.Path_Name.Object :=
                        Self.Ctxt.Library_Directory.Compose (Variant);
            begin
               if not Db.Add_Output (UID, Artifacts.Files.Create (Path)) then
                  return False;
               end if;
            end;
         end loop;
      end if;

      return True;
   end On_Tree_Insertion;

   -------------------------
   -- On_Tree_Propagation --
   -------------------------

   overriding function On_Tree_Propagation
     (Self : in out Object) return Boolean
   is
      package LC renames Actions.Thread.Lib_Copy;
   begin
      --  The interface of a standalone library is fed by the bind action,
      --  which is what creates the compile actions of its units

      if not Self.Ctxt.Is_Library
        or else Self.Ctxt.Is_Library_Standalone
      then
         return True;
      end if;

      declare
         Copy_Id : constant LC.Lib_Copy_Id := LC.Create (Self.Ctxt);
      begin
         if not Self.Tree.Has_Action (Copy_Id) then
            return True;
         end if;

         for U of Self.Interface_Units loop
            declare
               C_Id : constant Compile.Ada.Ada_Compile_Id :=
                        Compile.Ada.Create (U);
               Dep  : Path_Name.Object;

            begin
               if Self.Tree.Has_Action (C_Id) then
                  --  Fetch the values in their own scope, so that no
                  --  reference to the compile action is held while the copy
                  --  action is updated.

                  declare
                     C_Ref : constant Tree_Db.Action_Reference_Type :=
                               Self.Tree.Action_Id_To_Reference (C_Id);
                     Comp  : Compile.Ada.Object'Class renames
                               Compile.Ada.Object'Class (C_Ref.Element.all);
                  begin
                     Dep := Comp.Dependency_File.Path;
                  end;

                  if not LC.Object'Class
                           (Self.Tree.Action_Id_To_Reference
                              (Copy_Id).Element.all)
                           .Add_Interface_Unit (U, Dep)
                  then
                     return False;
                  end if;
               end if;
            end;
         end loop;
      end;

      return True;
   end On_Tree_Propagation;

   --------------------
   -- Post_Execution --
   --------------------

   overriding function Post_Execution
     (Self   : in out Object;
      Status : Execution_Status;
      Stdout : Unbounded_String := Null_Unbounded_String;
      Stderr : Unbounded_String := Null_Unbounded_String) return Boolean
   is
   begin
      if Self.Has_Transient_Archive_Options then
         --  The options may produce an archive that references its objects.
         --  Track the members without interpreting archiver-specific options.
         --  Members may be added during binding, so forward the complete
         --  set once the archive is ready. Do this for skipped archives
         --  too: each build needs to populate its consumers' signatures.

         declare
            Members : constant Tree_Db.Artifact_Sets.Set :=
              Self.Embedded_Objects;
            Consumers : Tree_Db.Actions_List'Class :=
              Self.Tree.Successors (Self.Output);
         begin
            for Act of Consumers loop
               if Act in Object'Class then
                  Object'Class (Act).Signature_Only_Objects.Union (Members);
               end if;
            end loop;
         end;
      end if;

      if Status /= Success then
         return True;
      end if;

      --  No need for post-processing in case we didn't link a library

      if not Self.Ctxt.Is_Library then
         return True;
      end if;

      --  Create symlinks for shared libs when needed

      if not Self.Ctxt.Is_Static_Library then

         for Variant of Self.Ctxt.Library_Filename_Variants loop
            declare
               S_Link : constant GPR2.Path_Name.Object :=
                          Self.Ctxt.Library_Directory.Compose (Variant);
               use type GPR2.Reporter.User_Verbosity_Level;
            begin
               if S_Link.Exists
                 and then not GNATCOLL.OS.FSUtil.Remove_File
                   (S_Link.String_Value)
               then
                  pragma Annotate (Xcov, Exempt_On, "defensive code");
                  Self.Tree.Reporter.Report
                    (GPR2.Message.Create
                       (GPR2.Message.Critical_Error,
                        "cannot replace symbolic link " & String (Variant),
                        GPR2.Source_Reference.Create
                          (Self.Ctxt.Path_Name.Value, 0, 0)));

                  return False;
                  pragma Annotate (Xcov, Exempt_Off);
               end if;

               --  No symbolic link support for now on Windows
               if GPR2.On_Windows then
                  pragma Warnings (Off, "*this code can never be executed*");
                  if not GNATCOLL.OS.FSUtil.Copy_File
                    (Src => Self.Output.Path.String_Value,
                     Dst => S_Link.String_Value)
                  then
                     pragma Annotate (Xcov, Exempt_On, "defensive code");
                     Self.Tree.Reporter.Report
                       (GPR2.Message.Create
                          (GPR2.Message.Critical_Error,
                           "cannot copy library variant " & String (Variant),
                           GPR2.Source_Reference.Create
                             (Self.Ctxt.Path_Name.Value, 0, 0)));

                     return False;
                     pragma Annotate (Xcov, Exempt_Off);

                  elsif Self.Tree.Reporter.User_Verbosity >= Reporter.Verbose
                  then
                     Self.Tree.Reporter.Report
                       ("cd " & Self.Ctxt.Library_Directory.String_Value &
                          " && cp " & String (Self.Output.Path.Simple_Name) &
                          " " & String (Variant));
                  end if;

               else
                  if not GNATCOLL.OS.FSUtil.Create_Symbolic_Link
                    (S_Link.String_Value,
                     String (Self.Output.Path.Simple_Name))
                  then
                     pragma Annotate (Xcov, Exempt_On, "defensive code");
                     Self.Tree.Reporter.Report
                       (GPR2.Message.Create
                          (GPR2.Message.Critical_Error,
                           "cannot create symbolic link " & String (Variant),
                           GPR2.Source_Reference.Create
                             (Self.Ctxt.Path_Name.Value, 0, 0)));

                     return False;
                     pragma Annotate (Xcov, Exempt_Off);

                  elsif Self.Tree.Reporter.User_Verbosity >= Reporter.Verbose
                  then
                     Self.Tree.Reporter.Report
                       ("cd " & Self.Ctxt.Library_Directory.String_Value &
                        " && ln -s " & String (Self.Output.Path.Simple_Name) &
                        " " & String (Variant));
                  end if;
                  pragma Warnings (On, "*this code can never be executed*");
               end if;
            end;
         end loop;
      end if;

      return True;
   end Post_Execution;

   -------------------
   -- Pre_Execution --
   -------------------

   overriding function Pre_Execution (Self : in out Object) return Boolean is
   begin
      if Self.Is_Static_Library and then Self.Output.Path.Exists then
         --  Remove the old .a since otherwise ar will just accumulate the
         --  objects there
         if not GNATCOLL.OS.FSUtil.Remove_File
           (Self.Output.Path.String_Value)
         then
            Self.Tree.Reporter.Report
              (GPR2.Message.Create
                 (GPR2.Message.Critical_Error,
                  "cannot remove the old archive " &
                    String (Self.Output.Path.Simple_Name),
                  GPR2.Source_Reference.Create
                    (Self.Ctxt.Path_Name.Value, 0, 0)));

            return False;
         end if;
      end if;

      return True;
   end Pre_Execution;

   -----------------------------
   -- Process_Library_Options --
   -----------------------------

   procedure Process_Library_Options
     (Self           : Object;
      Cmd_Line       : in out GPR2.Build.Command_Line.Object;
      Signature_Only : Boolean := False)
   is
      Attr             : constant GPR2.Project.Attribute.Object :=
        Self.View.Attribute (PRA.Library_Options);
      Add_Objects_Only : constant Boolean :=
        Self.View.Is_Library
        and then Self.View.Is_Static_Library
        and then (not Self.View.Is_Library_Standalone
                  or else not Self.Depends_On_Partial_Link);
      --  If true, ignore switches and only add object files
      --  to the link options. This is to avoid passing invalid switches
      --  to the archive builder when building a static library.
      --  We can have the case of a standalone library that does not
      --  have any partial link, if the attribute Library_Partial_Linker is
      --  set to "".

   begin
      if Attr.Is_Defined then
         for Val of Attr.Values loop
            if Val.Text'Length > 0 then
               declare
                  Path : constant Path_Name.Object :=
                           Path_Name.Create_File
                             (Filename_Type (Val.Text),
                              Self.View.Object_Directory.Value);
               begin
                  if Path.Exists then
                     --  Library_Options does only accept object files
                     --  and switches. So, if the path exists, it must be
                     --  an object file.
                     --  Also, because Library_Options is added as last
                     --  arguments to the command line, we must ensure
                     --  that there is no duplication of object files
                     --  between the options already added.

                     if not Self.Object_Already_In_Cmd_Line
                       (Cmd_Line, Val.Text)
                     then
                        Cmd_Line.Add_Argument (Val.Text);
                     end if;
                  else
                     if not Add_Objects_Only then
                        Cmd_Line.Add_Argument (Val.Text);
                     elsif not Signature_Only then
                        Self.Tree.Reporter.Report
                          (GPR2.Message.Create
                             (GPR2.Message.Critical_Error,
                              "unknown object file """ & Val.Text & '"',
                              Val));
                        raise Action_Error;
                     end if;
                  end if;
               end;
            end if;
         end loop;
      end if;
   end Process_Library_Options;

   ---------------------
   -- Set_Bind_Action --
   ---------------------

   procedure Set_Bind_Action
     (Self : in out Object;
      Bind : Actions.Process.Ada_Bind.Ada_Bind_Id) is
   begin
      Self.Bind := +Bind;
   end Set_Bind_Action;

   ---------------------------------------
   -- Set_Has_Library_Dependency_Circle --
   ---------------------------------------

   procedure Set_Has_Library_Dependency_Circle
     (Self  : in out Object;
      State : Boolean) is
   begin
      Self.Lib_Dep_Circle := State;
   end Set_Has_Library_Dependency_Circle;

   ----------------------
   -- Set_Mapping_File --
   ----------------------

   procedure Set_Mapping_File
     (Self : in out Object; Mapping_File : Filename_Type) is
   begin
      Self.Mapping_File := To_Unbounded_String (String (Mapping_File));
   end Set_Mapping_File;

   -----------
   -- State --
   -----------

   overriding function State (Self : Object) return Actions.Action_State is
      Inherited : constant Actions.Action_State := Actions.Object (Self).State;
   begin
      if Inherited /= Actions.Actionable then
         return Inherited;
      end if;

      --  If no object was added to the link action, do not run the action
      if Self.Embedded_Objects.Is_Empty then
         return Actions.Deactivated;
      end if;

      if (Object'Class (Self).Is_Static_Library
         and then not Self.Check_Archive_Driver)
         or else not Self.Check_Linker_Driver
      then
         return Actions.Deactivated;
      end if;

      declare
         Attr : constant GPR2.Project.Attribute.Object :=
                  Self.View.Attribute (PRA.Disable_Linking);
      begin
         if Attr.Is_Defined and then Attr.Value.Text = "true" then
            return Actions.Deactivated;
         end if;
      end;

      return Actions.Actionable;
   end State;

   ---------
   -- UID --
   ---------

   overriding function UID (Self : Object) return Actions.Action_Id'Class is
      BN     : constant Simple_Name := Self.Output.Path.Simple_Name;
      Result : constant Link_Id :=
                 (Name_Len      => BN'Length,
                  Is_Static_Lib => Self.Is_Library and then Self.Is_Static,
                  View          => Self.Ctxt,
                  Exec_Name     => BN);
   begin
      return Result;
   end UID;

end GPR2.Build.Actions.Process.Link;
