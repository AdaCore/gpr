--
--  Copyright (C) 2025, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Characters.Handling; use Ada.Characters.Handling;

with GNATCOLL.OS.FSUtil;
with GNATCOLL.Traces;

with GPR2.Build.Actions.Process.Ada_Bind;
with GPR2.Build.Actions.Thread.Lib_Copy;
with GPR2.Build.Artifacts.Key_Value;
with GPR2.Build.Artifacts.Source_Files;
with GPR2.Build.External_Options;
with GPR2.Build.Tree_Db;
with GPR2.Message;
with GPR2.Project.Attribute;
with GPR2.Project.Attribute_Index;
with GPR2.Project.Registry.Attribute;
with GPR2.Project.Tree;
with GPR2.Project.View.Set;
with GPR2.Source_Reference;

package body GPR2.Build.Actions.Process.Compile.Ada is

   function Preprocessed_Source
     (Self : Object; Source : Path_Name.Object) return Artifacts.Files.Object;
   --  Return the preprocessed source artifact related to specified Source
   --  when the -gnateG switch is specified in the command line. Return
   --  Undefined otherwise.

   Traces : constant GNATCOLL.Traces.Trace_Handle :=
              GNATCOLL.Traces.Create
                ("GPR.BUILD.ACTIONS.COMPILE.ADA", GNATCOLL.Traces.Off);

   package PRA renames GPR2.Project.Registry.Attribute;
   package PAI renames GPR2.Project.Attribute_Index;
   package Actions renames GPR2.Build.Actions;

   function Artifacts_Base_Name (Loc : BCU.Unit_Location) return Simple_Name;

   function Can_Unit_Be_Imported
     (Self : Object;
      CU   : BCU.Object) return Boolean;
   --  Ensure that a unit coming from another project can be imported.
   --  It is the case, if the unit is part of the Interfaces or the
   --  Library_Interface attributes. Otherwise, this units is reserved for
   --  internal project implementation.

   function Get_Attr
     (V       : GPR2.Project.View.Object;
      Name    : Q_Attribute_Id;
      Idx     : Language_Id;
      Default : Value_Type) return Value_Type;

   function On_ALI_Updated (Self : in out Object)
     return Boolean;
   --  Parse the ALI files and inform the bind and copy_lib actions that also
   --  depend on this ALI file so that they can update their dependencies.

   ----------------------
   -- Action_Parameter --
   ----------------------

   overriding function Action_Parameter
     (Self : Ada_Compile_Id) return Value_Type is
   begin
      if Self.Index = No_Index then
         return String (Self.Src_Name);
      else
         return String (Self.Src_Name) & "@" & Idx_Image (Self.Index);
      end if;
   end Action_Parameter;

   ---------------------
   -- ALI_Has_Imports --
   ---------------------

   function ALI_Has_Imports (Self : in out Object) return Boolean is
   begin
      if not Self.ALI_Object.Parse then
         Traces.Trace
           ("Failed to parse the ALI file " &
            Self.ALI_Object.Path_Name.String_Value);

         return False;
      end if;

      return Self.ALI_Object.Has_Imports;
   end ALI_Has_Imports;

   -------------------------
   -- Artifacts_Base_Name --
   -------------------------

   function Artifacts_Base_Name (Loc : BCU.Unit_Location) return Simple_Name
   is
      BN  : constant Simple_Name := Simple_Name (Loc.Source.Base_Name);
   begin
      if Loc.Index = No_Index then
         return BN;
      else
         declare
            Img : constant String := Loc.Index'Image;
            Sep : constant String :=
              Get_Attr
                (Loc.View, PRA.Compiler.Multi_Unit_Object_Separator,
                 Ada_Language, "~");
         begin
            return BN & Simple_Name (Sep & Img (Img'First + 1 .. Img'Last));
         end;
      end if;
   end Artifacts_Base_Name;

   --------------------------
   -- Can_Unit_Be_Imported --
   --------------------------

   function Can_Unit_Be_Imported
     (Self : Object;
      CU   : BCU.Object) return Boolean
   is
      use GPR2.Project.View;

      CU_View : constant GPR2.Project.View.Object := CU.Owning_View;

   begin
      --  There is no restriction of units visibility inside the same view

      if Self.View /= CU_View then
         --  Two cases here:
         --  * The view is a standalone library: if the unit is not
         --    listed by the Library_Interface, or its source by the
         --    Interfaces attribute, then it can not be imported.Allowed
         --  * The view is not a standalone library: if the unit source
         --    is not listed by the Interfaces attribute, then it can
         --   not be imported.

         if CU_View.Has_Any_Interfaces
           and then not CU_View.Is_Interface_Unit (CU.Name)
         then
            Self.Tree.Reporter.Report
              (GPR2.Message.Create
                 (GPR2.Message.Critical_Error,
                  "unit """
                  & String (Self.CU.Name)
                  & """ can not import unit """
                  & String (CU.Name)
                  & """:"
                  & ASCII.LF
                  & " it is not part of the interfaces of the project "
                  & String (CU_View.Name),
                  GPR2.Source_Reference.Object
                    (GPR2.Source_Reference.Create
                       (Self.Ctxt.Path_Name.Value, 0, 0))));

            return False;

         elsif Self.Tree.Build_Options.No_Indirect_Imports
           and then not CU_View.Is_Runtime
           and then not Self.View.Imports.Contains (CU_View)
           and then not Self.View.Limited_Imports.Contains (CU_View)
         then
            Self.Tree.Reporter.Report
              (GPR2.Message.Create
                 (GPR2.Message.Critical_Error,
                  "unit """
                  & String (Self.CU.Name)
                  & """ cannot import unit """
                  & String (CU.Name)
                  & ":"
                  & ASCII.LF
                  & " """
                  & String (Self.View.Name)
                  & """ does not directly import project """
                  & String (CU_View.Name)
                  & """",
                  GPR2.Source_Reference.Create
                    (Self.Src.Path_Name.Value, 0, 0)));

            return False;
         end if;
      end if;

      return True;
   end Can_Unit_Be_Imported;

   --------------------------
   -- Change_Intf_Ali_File --
   --------------------------

   procedure Change_Intf_Ali_File
     (Self : in out Object;
      Path : Path_Name.Object) is
   begin
      --  Usually already set by Initialize

      if Self.Lib_Ali_File.Path = Path then
         return;
      end if;

      Self.Lib_Ali_File := Artifacts.Files.Create (Path);
   end Change_Intf_Ali_File;

   ---------------------
   -- Compute_Command --
   ---------------------

   overriding procedure Compute_Command
     (Self           : in out Object;
      Slot           : Positive;
      Cmd_Line       : in out GPR2.Build.Command_Line.Object;
      Signature_Only : Boolean)
   is
      Attr : GPR2.Project.Attribute.Object;
   begin
      Compile.Object (Self).Compute_Command (Slot, Cmd_Line, Signature_Only);

      if Self.Global_Config_Pragmas.Is_Defined
        or else Self.Local_Config_Pragmas.Is_Defined
        or else not Self.CLI_Config_File.Is_Empty
      then
         Attr := Self.View.Attribute
           (PRA.Compiler.Config_File_Switches, PAI.Create (Ada_Language));
      end if;

      if Self.Global_Config_Pragmas.Is_Defined then
         for J in Attr.Values.First_Index .. Attr.Values.Last_Index - 1 loop
            Cmd_Line.Add_Argument (Attr.Values.Element (J).Text);
         end loop;

         Cmd_Line.Add_Argument
           (Attr.Values.Last_Element.Text &
              Self.Global_Config_Pragmas.String_Value);
      end if;

      if Self.Local_Config_Pragmas.Is_Defined then
         for J in Attr.Values.First_Index .. Attr.Values.Last_Index - 1 loop
            Cmd_Line.Add_Argument (Attr.Values.Element (J).Text);
         end loop;

         Cmd_Line.Add_Argument
           (Attr.Values.Last_Element.Text &
              Self.Local_Config_Pragmas.String_Value);
      end if;

      for CF of Self.CLI_Config_File loop
         if CF.Is_Defined then
            for J in Attr.Values.First_Index .. Attr.Values.Last_Index - 1 loop
               Cmd_Line.Add_Argument (Attr.Values.Element (J).Text);
            end loop;

            Cmd_Line.Add_Argument
              (Attr.Values.Last_Element.Text & CF.String_Value);
         end if;
      end loop;

   end Compute_Command;

   -----------------------
   -- Compute_Signature --
   -----------------------

   overriding procedure Compute_Signature
     (Self            : in out Object;
      Check_Checksums : Boolean)
   is
      Stop : Boolean := False;

      procedure Add_To_Signature
        (Kind     : Unit_Kind;
         View     : GPR2.Project.View.Object;
         Path     : Path_Name.Object;
         Index    : Unit_Index;
         Sep_Name : Optional_Name_Type);
      --  Add the file artifact found at the given path to the signature

      procedure Add_Prep_Output
        (Kind     : Unit_Kind;
         View     : GPR2.Project.View.Object;
         Path     : Path_Name.Object;
         Index    : Unit_Index;
         Sep_Name : Optional_Name_Type);
      --  Add Path's preprocessed form to the signature if the file exists
      --  and if the -gnateG option is present.

      ---------------------
      -- Add_Prep_Output --
      ---------------------

      procedure Add_Prep_Output
        (Kind     : Unit_Kind;
         View     : GPR2.Project.View.Object;
         Path     : Path_Name.Object;
         Index    : Unit_Index;
         Sep_Name : Optional_Name_Type)
      is
         pragma Unreferenced (Kind, View, Index, Sep_Name);
         Prep : constant Artifacts.Files.Object :=
                  Self.Preprocessed_Source (Path);
      begin
         --  Because only source code containing preprocessing directives
         --  have a .prep file generated, we need to check each unit part.
         --  Also, because .prep files have been removed during the
         --  Pre_Execution phase, only correct .prep files are present during
         --  the signature writing.

         if Prep.Is_Defined
           and then Prep.Path.Exists
           and then not Self.Signature.Add_Output (Prep, Check_Checksums)
         then
            Stop := True;
         end if;
      end Add_Prep_Output;

      ----------------------
      -- Add_To_Signature --
      ----------------------

      procedure Add_To_Signature
        (Kind     : Unit_Kind;
         View     : GPR2.Project.View.Object;
         Path     : Path_Name.Object;
         Index    : Unit_Index;
         Sep_Name : Optional_Name_Type)
      is
         pragma Unreferenced (Kind, View, Index, Sep_Name);
      begin
         if not Self.Signature.Add_Input
           (Artifacts.Source_Files.Create (Path), Check_Checksums)
         then
            Stop := True;
         end if;
      end Add_To_Signature;

      Version : Artifacts.Key_Value.Object;
   begin

      BCU.For_All_Part
        (Self.CU, Add_To_Signature'Access);

      if Stop then
         return;
      end if;

      --  The list of dependencies is only accurate if the Ali file is
      --  accurate, so check it first: if it changed there's no need to
      --  go further.

      if not Self.Signature.Add_Output (Self.Dep_File, Check_Checksums) then
         return;
      end if;

      if Self.Ctxt.Tree.Has_Ada_Compiler_Version then
         Version := Artifacts.Key_Value.Create
           ("compiler_version",
            Self.Ctxt.Tree.Ada_Compiler_Version);

         if not Self.Signature.Add_Input (Version, Check_Checksums)
         then
            return;
         end if;
      end if;

      declare
         Units : constant GPR2.Containers.Name_Set :=
                   Self.Withed_Units (All_Units => False);
      begin
         for Unit of Units loop
            --  Look for Unit Part naming exception and add it to the signature
            --  in case there are any. This allows to properly rebuild the
            --  action in the case of scenario variable switching from one
            --  naming exception to the other.

            declare
               CU : constant Build.Compilation_Unit.Object :=
                      Self.Ctxt.Namespace_Roots.First_Element.Unit (Unit);
            begin
               if CU.Is_Defined
                 and then not CU.Owning_View.Is_Runtime
               then
                  if CU.Owning_View.Has_Implementation (Value_Type (CU.Name))
                  then
                     if not Self.Signature.Add_Input
                       (Artifacts.Source_Files.Create (CU.Main_Body.Source),
                        Check_Checksums)
                     then
                        return;
                     end if;
                  end if;

                  if CU.Owning_View.Has_Specification (Value_Type (CU.Name))
                  then
                     if not Self.Signature.Add_Input
                       (Artifacts.Source_Files.Create (CU.Spec.Source),
                        Check_Checksums)
                     then
                        return;
                     end if;
                  end if;
               end if;
            end;
         end loop;
      end;

      declare
         Deps : constant GPR2.Build.Dependencies.Set := Self.Dependencies;
      begin
         if Deps.Is_Empty then
            Self.Signature.Invalidate;
            return;
         end if;

         for Dep of Deps loop
            --  Configuration pragma file, preprocessor data or symbol
            --  definition file are returned as dependency but are
            --  not sources of the view. Sources are always reported as simple
            --  names while the other types of dependency can be simple names
            --  or full path.

            if Dep.Filename in Simple_Name then
               declare
                  Src : constant GPR2.Build.Source.Object :=
                          Self.View.Visible_Source (Dep.Filename);
               begin
                  if not Src.Is_Defined then
                     if (Self.Global_Config_Pragmas.Is_Defined
                         and then Dep.Filename =
                            Self.Global_Config_Pragmas.Simple_Name)
                       or else
                         (Self.Local_Config_Pragmas.Is_Defined
                          and then Dep.Filename =
                            Self.Local_Config_Pragmas.Simple_Name)
                       or else
                         (Self.Global_Config_File.Is_Defined
                          and then Dep.Filename =
                          Self.Global_Config_File.Simple_Name)
                       or else
                         (Self.Local_Config_File.Is_Defined
                          and then Dep.Filename =
                          Self.Local_Config_File.Simple_Name)
                       or else
                         (not Self.CLI_Config_File.Is_Empty
                          and then (for some CF of Self.CLI_Config_File =>
                                          Dep.Filename = CF.Simple_Name))
                     then
                        Traces.Trace
                          ("configuration pragmas or config file reported "
                           & "as dependency, ignoring : "
                           & String (Dep.Filename));
                     else
                        --  A dependency that is either a preprocessor data
                        --  file or a symbol definition file. The ALI names it
                        --  without a directory, which we do not support for
                        --  the signature computation: the same preprocessor
                        --  data file could be duplicated across several source
                        --  directories, and we can not know which one was
                        --  picked by the compiler.

                        Traces.Trace
                          ("Compute_Signature: cannot find dependency " &
                             String (Dep.Filename));

                        if Check_Checksums then
                           Self.Signature.Invalidate;

                           return;
                        end if;
                     end if;

                  elsif not Self.Signature.Add_Input
                              (Artifacts.Source_Files.Create (Src.Path_Name),
                               Check_Checksums)
                  then
                     return;
                  end if;
               end;

            else
               --  Not a source dependency. Add it no matter the nature of the
               --  dependency.

               if not Self.Signature.Add_Input
                 (Artifacts.Files.Create
                    (Path_Name.Create_File (Dep.Filename)),
                  Check_Checksums)
               then
                  return;
               end if;
            end if;
         end loop;
      end;

      for CF of Self.CLI_Config_File loop
         if not Self.Signature.Add_Input
           (Artifacts.Files.Create (CF), Check_Checksums)
         then
            return;
         end if;
      end loop;

      if Self.Local_Config_Pragmas.Is_Defined
        and then not Self.Signature.Add_Input
                       (Artifacts.Files.Create (Self.Local_Config_Pragmas),
                        Check_Checksums)
      then
         return;
      end if;

      if Self.Global_Config_Pragmas.Is_Defined
        and then not Self.Signature.Add_Input
                       (Artifacts.Files.Create (Self.Global_Config_Pragmas),
                        Check_Checksums)
      then
         return;
      end if;

      if Self.Local_Config_File.Is_Defined
        and then not Self.Signature.Add_Input
                       (Artifacts.Files.Create (Self.Local_Config_File),
                        Check_Checksums)
      then
         return;
      end if;

      if Self.Global_Config_File.Is_Defined
        and then not Self.Signature.Add_Input
                       (Artifacts.Files.Create (Self.Global_Config_File),
                        Check_Checksums)
      then
         return;
      end if;

      BCU.For_All_Part (Self.CU, Add_Prep_Output'Access);

      if Stop then
         return;
      end if;

      --  Object file checksum is the heaviest to compute since those are
      --  pretty large compared to the other artifacts involved in this
      --  signature. So compute it last so that if there's any other
      --  artifact that changed we don't compute it.

      if Self.Obj_File.Is_Defined
        and then not Self.Signature.Add_Output (Self.Obj_File, Check_Checksums)
      then
         return;
      end if;
   end Compute_Signature;

   ------------
   -- Create --
   ------------

   function Create
     (Src : BCU.Object; Loc : BCU.Unit_Location) return Ada_Compile_Id is
   begin
      return (Compile_Id
              (Compile.Create
                 (Main_Src => Loc.Source.Simple_Name,
                  Lang     => Ada_Language,
                  View     => (if Src.Owning_View.Is_Defined
                               then Src.Owning_View else Loc.View)))
              with Index    => Loc.Index,
                   CU       => Src,
                   UL       => Loc);
   end Create;

   function Create (Src : BCU.Object) return Ada_Compile_Id is
      (Create (Src, Src.Main_Part));

   ------------------
   -- Dependencies --
   ------------------

   overriding function Dependencies
     (Self : in out Object) return GPR2.Build.Dependencies.Set
   is
   begin
      if not Self.ALI_Object.Parse then
         Traces.Trace
            ("Failed to parse dependencies from the ALI file " &
             Self.ALI_Object.Path_Name.String_Value);

         return GPR2.Build.Dependencies.Sets.Empty_Set;
      end if;

      return Self.ALI_Object.Dependencies;
   end Dependencies;

   --------------
   -- Extended --
   --------------

   overriding function Extended (Self : Object) return Object is
   begin
      return Result : Object := Self do
         Result.Ctxt :=
           Self.Inh_From;
         Result.Src  :=
           Self.Inh_From.Source (Self.Input.Path_Name.Simple_Name);
         Result.Inh_From := GPR2.Project.View.Undefined;
      end return;
   end Extended;

   --------------
   -- Get_Attr --
   --------------

   function Get_Attr
     (V       : GPR2.Project.View.Object;
      Name    : Q_Attribute_Id;
      Idx     : Language_Id;
      Default : Value_Type) return Value_Type
   is
      Attr : constant GPR2.Project.Attribute.Object :=
               V.Attribute (Name, PAI.Create (Idx));
   begin
      if Attr.Is_Defined then
         return Attr.Value.Text;
      else
         return Default;
      end if;
   end Get_Attr;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize
     (Self     : in out Object;
      Src      : BCU.Object;
      Kind     : Unit_Kind := S_Body;
      Sep_Name : Optional_Name_Type := No_Name)
   is
      function Resolve_Location return Compilation_Unit.Unit_Location;
      function Resolve_Location return Compilation_Unit.Unit_Location is
      begin
         if Kind = S_Spec and then Src.Has_Part (S_Spec) then
            return Src.Get (S_Spec);
         elsif Kind = S_Separate and then Src.Has_Part (S_Separate) then
            return Src.Get (S_Separate, Sep_Name);
         else
            return Src.Main_Part;
         end if;
      end Resolve_Location;

      Loc     : constant BCU.Unit_Location := Resolve_Location;
      --  An orphan subunit has no owning view. Use its source view so that
      --  explicit compilation can report the missing parent.

      View    : constant GPR2.Project.View.Object :=
                  (if Src.Owning_View.Is_Defined
                   then Src.Owning_View else Loc.View);
      No_Obj  : constant Boolean :=
                  (View.Is_Library and then View.Is_Externally_Built)
                    or else View.Is_Runtime;
      Attr    : GPR2.Project.Attribute.Object;
      Closure : GPR2.Project.View.Set.Object;

   begin
      --  Ensure the object wasn't previously initialized prior to this call
      Self := Undefined;

      Self.Ctxt := View;
      Self.Lang := Ada_Language;
      Self.CU   := Src;
      Self.UL   := Loc;
      Self.Src  := View.Source (Loc.Source.Simple_Name);

      --  ??? For Standalone libraries, we should probably not lookup for
      --  previous compilation artifacts, since we need to amend the ali
      --  file from the library directory.
      declare
         BN        : constant Simple_Name := Artifacts_Base_Name (Loc);
         Ali_BN    : constant Simple_Name := BN & Self.Dep_File_Suffix;
         O_Suff    : constant Simple_Name :=
                       Simple_Name
                         (Get_Attr
                            (Self.View, PRA.Compiler.Object_File_Suffix,
                             Ada_Language,
                             ".o"));
         Candidate : GPR2.Project.View.Object;
         Inh_Src   : GPR2.Build.Source.Object;
         Found     : Boolean := False;
         Local_O   : GPR2.Path_Name.Object;
         Local_Ali : GPR2.Path_Name.Object;
         Lkup_O    : GPR2.Path_Name.Object;
         Lkup_Ali  : GPR2.Path_Name.Object;

      begin
         if not No_Obj then
            Local_O := Self.View.Object_Directory.Compose (BN & O_Suff);
         else
            Self.Obj_File := Artifacts.Object_File.Undefined;
         end if;

         Local_Ali := Self.View.Object_Directory.Compose (Ali_BN);

         if not Self.Input.Is_Inherited
           or else ((No_Obj or else Local_O.Exists)
                    and then Local_Ali.Exists)
         then
            --  Simple case: just use the local .o and .ali

            if not No_Obj then
               Self.Obj_File := Artifacts.Object_File.Create (Local_O);
            end if;

            Self.Dep_File := Artifacts.Files.Create (Local_Ali);

         else
            --  Lookup if the object file exists in the hierarchy

            Candidate := Self.Input.Inherited_From;

            while not Found and then Candidate.Is_Defined loop
               --  Note: we cannot extend an externally built project, so
               --  there's always supposed to be an object dir and file here.
               Lkup_O := Candidate.Object_Directory.Compose (BN & O_Suff);

               if Lkup_O.Exists then
                  Lkup_Ali :=
                    Candidate.Object_Directory.Compose (Ali_BN);

                  if Lkup_Ali.Exists then
                     Found := True;

                     exit;
                  end if;
               end if;

               Inh_Src :=
                 Candidate.Source (Self.Input.Path_Name.Simple_Name);

               if Inh_Src.Is_Inherited then
                  Candidate := Inh_Src.Inherited_From;
               else
                  Candidate := GPR2.Project.View.Undefined;
               end if;
            end loop;

            --  If not found, set the value to the object generated by the
            --  compilation.

            if not Found then
               Self.Obj_File := Artifacts.Object_File.Create (Local_O);
               Self.Dep_File := Artifacts.Files.Create (Local_Ali);
            else
               Self.Obj_File := Artifacts.Object_File.Create (Lkup_O);
               Self.Dep_File := Artifacts.Files.Create (Lkup_Ali);
               Self.Inh_From := Candidate;
            end if;
         end if;

         Self.ALI_Object :=
           GPR2.Build.ALI_Parser.Create (Self.Dep_File.Path);
      end;

      --  Identify the copies of the ali file in libraries

      if Self.Ctxt.Is_Aggregated_In_Library then
         Closure := Self.Ctxt.Aggregated_By;
      elsif Self.Ctxt.Is_Library then
         Closure.Include (Self.Ctxt);
      end if;

      for V of Closure loop
         if not V.Is_Library_Standalone
           or else V.Is_Interface_Unit (Self.CU.Name)
         then
            Self.In_Library := V;
            exit;
         end if;
      end loop;

      if Self.In_Library.Is_Defined then
         Self.Lib_Ali_File :=
           Artifacts.Files.Create
             (Self.In_Library.Library_Ali_Directory.Compose
                (Self.Dep_File.Path.Simple_Name));
      else
         Self.Lib_Ali_File := Self.Dep_File;
      end if;

      --  Check the configuration pragmas files

      Attr := Self.View.Tree.Root_Project.Attribute
        (PRA.Builder.Global_Configuration_Pragmas);

      if Attr.Is_Defined then
         --  Note: the Global/Local configuration pragmas attribute are
         --  expanded by the GPR parser to full names, so that they still
         --  reference the initial project dir when copied/renamed accross
         --  views.

         Self.Global_Config_Pragmas :=
           Path_Name.Create_File (Filename_Type (Attr.Value.Text),
                                  Self.View.Tree.Root_Project.Dir_Name.Value);
      end if;

      Attr := Self.View.Attribute (PRA.Compiler.Local_Configuration_Pragmas);

      if Attr.Is_Defined then
         Self.Local_Config_Pragmas :=
           Path_Name.Create_File (Filename_Type (Attr.Value.Text),
                                  Self.View.Dir_Name.Value);
      end if;

      Attr := Self.View.Tree.Root_Project.Attribute
        (PRA.Builder.Global_Config_File,
         PAI.Create (Ada_Language));

      if Attr.Is_Defined then
         --  Note: the Global/Local configuration pragmas attribute are
         --  expanded by the GPR parser to full names, so that they still
         --  reference the initial project dir when copied/renamed accross
         --  views.

         Self.Global_Config_File :=
           Path_Name.Create_File (Filename_Type (Attr.Value.Text),
                                  Self.View.Tree.Root_Project.Dir_Name.Value);
      end if;

      Attr := Self.View.Attribute
        (PRA.Compiler.Local_Config_File,
         PAI.Create (Ada_Language));

      if Attr.Is_Defined then
         Self.Local_Config_File :=
           Path_Name.Create_File (Filename_Type (Attr.Value.Text),
                                  Self.View.Dir_Name.Value);
      end if;
   end Initialize;

   --------------------
   -- On_ALI_Updated --
   --------------------

   function On_ALI_Updated (Self : in out Object) return Boolean is
      Binds  : Action_Id_Sets.Set;
      Copies : Action_Id_Sets.Set;
   begin

      --  Now that we know the ALI file is correct, let the bind action know
      --  the actual list of imported units from this dependency file.

      if not Self.ALI_Object.Parse then
         Self.Tree.Reporter.Report
           (GPR2.Message.Create
              (GPR2.Message.Critical_Error,
               "failed to analyze the ALI file",
               GPR2.Source_Reference.Object
                 (GPR2.Source_Reference.Create
                    (Self.ALI_Object.Path_Name.Value, 0, 0))));
         return False;
      end if;

      --  Retrieve a list of Bind actions that are using this ali file.

      for Action of Self.Tree.Successors (Self.Dep_File) loop
            --  Note: do not call On_Ali_Parsed from this loop since we're
            --  iterating over Self.Tree.Successors so any modification to
            --  the tree within this loop may raise a Program_Error "attempt
            --  to tamper with cursors".

         if Action in Ada_Bind.Object'Class then
            Binds.Include (Action.UID);
         end if;

         if Action in Thread.Lib_Copy.Object'Class then
            Copies.Include (Action.UID);
         end if;
      end loop;

      for UID of Binds loop
         declare
            Bind : constant access Ada_Bind.Object'Class :=
                     Ada_Bind.Object'Class
                       (Self.Tree.Action_Id_To_Reference
                          (UID).Element.all)'Access;
         begin
            if not Bind.On_Ali_Parsed (Self) then
               return False;
            end if;
         end;
      end loop;

      for UID of Copies loop
         declare
            Copy : constant access Thread.Lib_Copy.Object'Class :=
              Thread.Lib_Copy.Object'Class
                (Self.Tree.Action_Id_To_Reference (UID).Element.all)'Access;
         begin
            if not Copy.On_Ali_Parsed (Self) then
               return False;
            end if;
         end;
      end loop;

      return True;
   end On_ALI_Updated;

   --------------------------
   -- On_Static_Completion --
   --------------------------

   overriding function On_Static_Completion
     (Self : in out Object) return Boolean
   is
   begin
      if Self.Ctxt.Is_Externally_Built and then Self.Ctxt.Is_Library then
         --  The ALI file may not be present for externally built libraries,
         --  because object directories are not installed by gprinstall.
         --  The ALI installed in the library directory needs to be parsed
         --  instead.

         Self.ALI_Object :=
           GPR2.Build.ALI_Parser.Create (Self.Lib_Ali_File.Path);
      end if;

      --  The action may not have been executed, or the ALI file may have been
      --  removed since the last execution, so just report an error if the
      --  ALI file is missing.

      if Self.ALI_Object.Path_Name.Exists then
         return Self.On_ALI_Updated;
      else
         return False;
      end if;
   end On_Static_Completion;

   -----------------------
   -- On_Tree_Insertion --
   -----------------------

   overriding function On_Tree_Insertion
     (Self : Object;
      Db   : in out GPR2.Build.Tree_Db.Object) return Boolean
   is
      UID : constant Actions.Action_Id'Class := Object'Class (Self).UID;

      procedure Add_Input_For
        (Kind     : Unit_Kind;
         View     : GPR2.Project.View.Object;
         Path     : Path_Name.Object;
         Index    : Unit_Index;
         Sep_Name : Optional_Name_Type);
      --  Add the provided input source file as an input to the current action

      procedure Add_Input_For
        (Kind     : Unit_Kind;
         View     : GPR2.Project.View.Object;
         Path     : Path_Name.Object;
         Index    : Unit_Index;
         Sep_Name : Optional_Name_Type)
      is
         pragma Unreferenced (Kind, View, Index, Sep_Name);
      begin
         Db.Add_Input (UID, Artifacts.Source_Files.Create (Path));
      end Add_Input_For;
   begin
      BCU.For_All_Part (Self.CU, Add_Input_For'Access);

      if Self.Obj_File.Is_Defined then
         if not Db.Add_Output (UID, Self.Obj_File) then
            return False;
         end if;
      end if;

      if not Db.Add_Output (UID, Self.Dep_File) then
         return False;
      end if;

      return True;
   end On_Tree_Insertion;

   -------------------------
   -- On_Tree_Propagation --
   -------------------------

   overriding function On_Tree_Propagation
     (Self : in out Object) return Boolean is
   begin
      for Opt of Self.Tree.External_Options.Fetch
        (External_Options.Compiler, Self.Lang)
      loop
         declare
            CF : constant Path_Name.Object :=
              Self.Config_File_From_Option (Opt);
         begin
            if CF.Is_Defined then
               Self.CLI_Config_File.Append (CF);

               if not Self.Signature.Add_Input
                 (Artifacts.Files.Create (CF), False)
               then
                  return False;
               end if;
            end if;
         end;
      end loop;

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
      use GPR2.Path_Name;
      CU     : Compilation_Unit.Object;
      Result : Boolean := True;

   begin
      if Status /= Skipped then
         --  An already existing ALI parsed before the compilation can contain
         --  deprecated dependencies, such as now unused pragma config files.
         --  Ensure that up-to-date version of the ALI file is used.

         Self.ALI_Object.Reset;

         --  If the .o and .ali stored in this action were inherited, and we
         --  finally decided to compile, we need to now redirect to the new .o
         --  and .ali

         if Self.Inh_From.Is_Defined then
            declare
               BN        : constant Simple_Name :=
                 Artifacts_Base_Name (Self.UL);
               O_Suff    : constant Simple_Name :=
                             Simple_Name
                               (Get_Attr
                                  (Self.View, PRA.Compiler.Object_File_Suffix,
                                   Ada_Language,
                                   ".o"));
               Ali_Suff  : constant Simple_Name := Self.Dep_File_Suffix;
               Local_O   : Artifacts.Object_File.Object;
               Local_Ali : Artifacts.Files.Object;
               use type Artifacts.Object_File.Object;

            begin
               Local_O := Artifacts.Object_File.Create
                 (Self.View.Object_Directory.Compose (BN & O_Suff));

               if Local_O /= Self.Obj_File then
                  Local_Ali := Artifacts.Files.Create
                    (Self.View.Object_Directory.Compose (BN & Ali_Suff));

                  Self.Tree.Replace_Artifact (Self.Obj_File, Local_O);
                  Self.Tree.Replace_Artifact (Self.Dep_File, Local_Ali);
                  Self.Obj_File := Local_O;
                  Self.Dep_File := Local_Ali;
                  Self.Inh_From := GPR2.Project.View.Undefined;

                  Self.ALI_Object :=
                    GPR2.Build.ALI_Parser.Create (Self.Dep_File.Path);

                  --  At this point make sure Self is updated in the tree
                  --  so that any use of it reference the proper .o and .ali.
                  --  In particular during the call to
                  --  Update_Binds_From_ALI below.

                  Self.Tree.Action_Id_To_Reference (Self.UID) :=
                    Actions.Object'Class (Self);
               end if;
            end;
         end if;
      end if;

      if not Self.ALI_Object.Path_Name.Exists then

      --  A custom driver may not produce an ALI file, so we need to warn
      --  that this leads to invalid dependency analysis without
      --  preventing the driver from executing.

         Self.Tree.Reporter.Report
           (GPR2.Message.Create
              (GPR2.Message.Warning,
               "ALI file " & String (Self.ALI_Object.Path_Name.Simple_Name) &
               " produced by " & Self.UID.Image & " is missing",
               GPR2.Source_Reference.Object
                 (GPR2.Source_Reference.Create
                    (Self.Dep_File.Path.Value, 0, 0))));

      --  Now that we know the ALI file is correct, let the bind action know
      --  the actual list of imported units from this dependency file.

      else
         if not Self.ALI_Object.Parse then
            Self.Tree.Reporter.Report
              (GPR2.Message.Create
                 (GPR2.Message.Critical_Error,
                  "failed to analyze the ALI file",
                  GPR2.Source_Reference.Object
                    (GPR2.Source_Reference.Create
                       (Self.ALI_Object.Path_Name.Value, 0, 0))));
            return False;
         end if;

         if not Self.On_ALI_Updated then
            return False;
         end if;

         --  Check if the dependencies of the just compiled unit are allowed
         --  (direct import if --no-indirect-import is specified, or part of
         --  the interface if the owning view is a standalone library). Use the
         --  actual imports from the ALI: source parsing stops at preprocessing
         --  constructs and cannot provide the complete list of imports.

         for Unit of Self.Withed_Units (Explicit_Only => True) loop
            CU := Self.Ctxt.Namespace_Roots.First_Element.Unit (Unit);

            if CU.Is_Defined then
               Result := Self.Can_Unit_Be_Imported (CU) and then Result;
            end if;
         end loop;

         return Result;
      end if;

      return Result;
   end Post_Execution;

   -------------------
   -- Pre_Execution --
   -------------------

   overriding function Pre_Execution (Self : in out Object) return Boolean is

      Success : Boolean := True;

      procedure Remove_Prep_File
        (Kind     : Unit_Kind;
         View     : GPR2.Project.View.Object;
         Path     : Path_Name.Object;
         Index    : Unit_Index;
         Sep_Name : Optional_Name_Type);
      --  Remove Path's ".prep" file if it exists

      ----------------------
      -- Remove_Prep_File --
      ----------------------

      procedure Remove_Prep_File
        (Kind     : Unit_Kind;
         View     : GPR2.Project.View.Object;
         Path     : Path_Name.Object;
         Index    : Unit_Index;
         Sep_Name : Optional_Name_Type)
      is
         pragma Unreferenced (Kind, View, Index, Sep_Name);
         Prep : constant Artifacts.Files.Object :=
                  Self.Preprocessed_Source (Path);
      begin
         if Success
           and then Prep.Is_Defined
           and then Prep.Path.Exists
           and then not GNATCOLL.OS.FSUtil.Remove_File
                          (Prep.Path.String_Value)
         then
            Self.Tree.Reporter.Report
              (GPR2.Message.Create
                 (GPR2.Message.Critical_Error,
                  "cannot remove the preprocessed file " &
                    String (Prep.Path.Simple_Name),
                  GPR2.Source_Reference.Create
                    (Self.Src.Path_Name.Value, 0, 0)));

            Success := False;
         end if;
      end Remove_Prep_File;

   begin
      BCU.For_All_Part (Self.CU, Remove_Prep_File'Access);

      return Success;
   end Pre_Execution;

   -------------------------
   -- Preprocessed_Source --
   -------------------------

   function Preprocessed_Source
     (Self : Object; Source : Path_Name.Object) return Artifacts.Files.Object
   is
      Save_Preprocessed_Option : constant Value_Type := "-gnateG";
      --  The switch that makes the compiler save the preprocessed form of the
      --  source it compiles.

      Prep_Suffix : constant Filename_Type := ".prep";
      --  Suffix the compiler gives preprocessed files

      function Is_Saved return Boolean;
      --  Whether "-gnateG" is among the switches of this compilation

      --------------
      -- Is_Saved --
      --------------

      function Is_Saved return Boolean is

         function Has_Preproc_Opt
           (Id : Q_Attribute_Id; Index : PAI.Object) return Boolean;
         --  Whether that attribute of the view holds the "-gnateG" option

         ---------------------
         -- Has_Preproc_Opt --
         ---------------------

         function Has_Preproc_Opt
           (Id : Q_Attribute_Id; Index : PAI.Object) return Boolean
         is
            Attr : constant GPR2.Project.Attribute.Object :=
                     Self.View.Attribute (Id, Index);
         begin
            return Attr.Is_Defined
                   and then Attr.Has_Value (Save_Preprocessed_Option);
         end Has_Preproc_Opt;

         Lang_Idx : constant PAI.Object := PAI.Create (Self.Lang);
         Src_Idx  : constant PAI.Object :=
                      PAI.Create_Source (Source.Simple_Name);

      begin
         if Has_Preproc_Opt (PRA.Compiler.Leading_Required_Switches, Lang_Idx)
           or else Has_Preproc_Opt (PRA.Compiler.Required_Switches, Lang_Idx)
           or else Has_Preproc_Opt (PRA.Compiler.Switches, Src_Idx)
           or else Has_Preproc_Opt
                     (PRA.Compiler.Trailing_Required_Switches, Lang_Idx)
         then
            return True;
         end if;

         --  Then the command line, "-cargs" and the switches gprbuild
         --  registers from Builder'Global_Compilation_Switches

         for Opt of Self.Tree.External_Options.Fetch
                      (External_Options.Compiler, Self.Lang)
         loop
            if Opt = Save_Preprocessed_Option then
               return True;
            end if;
         end loop;

         return False;
      end Is_Saved;

   begin
      if not Is_Saved then
         return Artifacts.Files.Undefined;
      end if;

      return Artifacts.Files.Create
               (Self.View.Object_Directory.Compose
                  (Source.Simple_Name & Prep_Suffix));
   end Preprocessed_Source;

   ---------------------
   -- Spec_Needs_Body --
   ---------------------

   function Spec_Needs_Body (Self : in out Object) return Boolean is
   begin
      if not Self.ALI_Object.Parse then
         Traces.Trace
           ("Failed to parse withed units from the ALI file " &
            Self.ALI_Object.Path_Name.String_Value);

         --  Return an arbitrary value
         return False;
      end if;

      return Self.ALI_Object.Spec_Needs_Body;
   end Spec_Needs_Body;

   ------------------
   -- Withed_Units --
   ------------------

   function Withed_Units
     (Self          : in out Object;
      All_Units     : Boolean := True;
      Explicit_Only : Boolean := False) return Containers.Name_Set is
   begin
      if not Self.ALI_Object.Parse then
         Traces.Trace
           ("Failed to parse withed units from the ALI file " &
            Self.ALI_Object.Path_Name.String_Value);

         return Containers.Empty_Name_Set;
      end if;

      if All_Units then
         return Self.ALI_Object.Withed_From_Spec (Explicit_Only).Union
           (Self.ALI_Object.Withed_From_Body (Explicit_Only)).Difference
             (Self.ALI_Object.Unresolved_Withs);
      else
         if Self.CU.Main_Part = S_Spec then
            return Self.Withed_Units_From_Spec (Explicit_Only);
         else
            return Self.Withed_Units_From_Body (Explicit_Only);
         end if;
      end if;
   end Withed_Units;

   ----------------------------
   -- Withed_Units_From_Body --
   ----------------------------

   function Withed_Units_From_Body
     (Self          : in out Object;
      Explicit_Only : Boolean := False) return Containers.Name_Set is
   begin
      if not Self.ALI_Object.Parse then
         Traces.Trace
           ("Failed to parse withed units from the ALI file " &
            Self.ALI_Object.Path_Name.String_Value);

         return Containers.Empty_Name_Set;
      end if;

      return Self.ALI_Object.Withed_From_Body (Explicit_Only).Difference
        (Self.ALI_Object.Unresolved_Withs);
   end Withed_Units_From_Body;

   ----------------------------
   -- Withed_Units_From_Spec --
   ----------------------------

   function Withed_Units_From_Spec
     (Self          : in out Object;
      Explicit_Only : Boolean := False) return Containers.Name_Set is
   begin
      if not Self.ALI_Object.Parse then
         Traces.Trace
           ("Failed to parse withed units from the ALI file " &
              Self.ALI_Object.Path_Name.String_Value);

         return Containers.Empty_Name_Set;
      end if;

      return Self.ALI_Object.Withed_From_Spec (Explicit_Only).Difference
        (Self.ALI_Object.Unresolved_Withs);
   end Withed_Units_From_Spec;

end GPR2.Build.Actions.Process.Compile.Ada;
