------------------------------------------------------------------------------
--                                                                          --
--                           GPR2 PROJECT MANAGER                           --
--                                                                          --
--                     Copyright (C) 2019-2025, AdaCore                     --
--                                                                          --
-- This is  free  software;  you can redistribute it and/or modify it under --
-- terms of the  GNU  General Public License as published by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for more details.  You should have received  a copy of the  GNU  --
-- General Public License distributed with GNAT; see file  COPYING. If not, --
-- see <http://www.gnu.org/licenses/>.                                      --
--                                                                          --
------------------------------------------------------------------------------

with Ada.Characters.Handling;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Unbounded;

with GNAT.OS_Lib;
with GNATCOLL.OS.Dir;

with GNATCOLL.OS.Process;
with GNATCOLL.OS.Stat;
with GNATCOLL.Traces;
with GNATCOLL.Utils;

with GPR2.Build.Actions.Process.Post_Bind;
with GPR2.Build.Actions_Population;
with GPR2.Build.Actions.Process.Cargo_Support;
with GPR2.Build.Actions.Process.Compile;
with GPR2.Build.Actions.Process.Compile.Ada;
with GPR2.Build.Actions.Process.Link;
with GPR2.Build.Artifacts.Files;
with GPR2.Build.Compilation_Unit;
with GPR2.Log;
with GPR2.Message;
with GPR2.Options;
with GPR2.Path_Name;
with GPR2.Project.Attribute;
with GPR2.Project.Attribute_Index;
with GPR2.Project.Configuration;
with GPR2.Project.Registry.Attribute;
with GPR2.Project.Tree;
with GPR2.Project.View.Set;
with GPR2.Project.View.Vector;
with GPR2.Reporter;
with GPR2.Source_Reference;
with GPR2.Utils.File_IO;

with GPRtools.Options;
with GPRtools.Program_Termination;
with GPRtools.Util;

with GPRclean.Options;

function GPRclean.Main return Ada.Command_Line.Exit_Status is

   use Ada.Exceptions;

   use GPR2;
   use GPR2.Build;
   use GPR2.Build.Actions.Process;
   use GPRtools.Program_Termination;
   use GPR2.Path_Name;

   package PRA renames GPR2.Project.Registry.Attribute;
   package PAI renames GPR2.Project.Attribute_Index;

   procedure Clean_Rust_Views (Opts : GPRclean.Options.Object);
   --  For every in-scope view that uses the Rust language, run
   --  "cargo clean --target <triple>" so Cargo removes the artifacts it
   --  produced. These live under Cargo's own "target" directory (rooted at
   --  Cargo.Root, outside the GPR object/library/exec directories) and so are
   --  not covered by the artifact-driven cleanup loop.

   procedure Delete_File
     (Name : String; Opts : GPRclean.Options.Object);
   --  Remove file if exists.
   --  Opts parameter need because the command line options is used inside of
   --  this routine and could be different for different projects because of
   --  Switches attribute in project package Clean.

   procedure Delete_File
     (Dir     : Path_Name.Object;
      Pattern : String;
      Opts    : GPRclean.Options.Object);
   --  Similar to above, but accepts a file pattern and then looks up the
   --  matching files in Dir.

   procedure Remove_Artifacts_Dirs
     (View : GPR2.Project.View.Object; Opts : GPRclean.Options.Object);
   --  Removes the empty obj/lib/exec dirs of View

   ----------------------
   -- Clean_Rust_Views --
   ----------------------

   procedure Clean_Rust_Views (Opts : GPRclean.Options.Object) is
      Unknown_Package : constant String := "<package named by cargo metadata>";
      --  Package name can only be obtained with the cargo metadata command.
      --  Because we do not execute commands in dry run, this is the substitute
      --  of the package name displayed in the command line.

      Rust_Views : GPR2.Project.View.Set.Object;
   begin
      for Action of Opts.Tree.Artifacts_Database.All_Actions loop
         if not Action.View.Is_Externally_Built
           and then
             (Opts.All_Projects
              or else Opts.Tree.Namespace_Root_Projects.Contains (Action.View))
           and then Action.View.Language_Ids.Contains (Rust_Language)
         then
            Rust_Views.Include (Action.View);
         end if;
      end loop;

      for View of Rust_Views loop
         declare
            Driver : constant String :=
              GPR2.Build.Actions.Process.Cargo_Support.Driver (View);
            Triple : constant String :=
              GPR2.Build.Actions.Process.Cargo_Support.Rust_Triple (View);
            Remove_All : constant Boolean := Opts.Remove_Cargo_Build_Dir;
            --  Set when the whole Cargo target directory must be cleaned.

            Pkg    : constant String :=
              (if Remove_All
               then ""
               elsif Opts.Dry_Run
               then Unknown_Package
               else GPR2.Build.Actions.Process.Cargo_Support.Package_Name
                      (View));
            Root   : constant GPR2.Project.Attribute.Object :=
              View.Attribute (PRA.Cargo.Root);
         begin
            pragma Assert (Root.Is_Defined);

            if Driver = "" then
               Opts.Tree.Reporter.Report
                 ("cannot clean Rust project """
                  & String (View.Name)
                  & """: Rust driver is not defined");

            elsif Triple = "" then
               Opts.Tree.Reporter.Report
                 ("cannot clean Rust project """
                  & String (View.Name)
                  & """: no Rust target triple known for GPR target """
                  & String (Opts.Tree.Target)
                  & """");

            elsif Pkg = "" and then not Remove_All then
               Opts.Tree.Reporter.Report
                 ("cannot clean Rust project """
                  & String (View.Name)
                  & """: ""cargo metadata"" reports no package for its "
                  & "manifest");

            else
               declare
                  package Cargo_Support renames
                    GPR2.Build.Actions.Process.Cargo_Support;

                  use GNAT.OS_Lib;

                  Exe : String_Access :=
                    (if Is_Absolute_Path (Driver)
                     then new String'(Driver)
                     else Locate_Exec_On_Path (Driver));
                  Manifest : constant String :=
                    Cargo_Support.Manifest (View).String_Value;
                  Prof     : constant GPR2.Project.Attribute.Object :=
                    View.Attribute (PRA.Cargo.Profile);
                  Profile  : constant String :=
                    (if Prof.Is_Defined
                     then Ada.Characters.Handling.To_Lower (Prof.Value.Text)
                     else "release");
                  --  The profile the build used, so the clean removes what it
                  --  produced.

                  Cmd      : constant String :=
                    Driver
                    & " clean"
                    & (if Remove_All
                       then ""
                       else " -p " & Pkg
                            & " --profile " & Profile
                            & " --target=" & Triple)
                    & " --manifest-path="
                    & Manifest;
               begin
                  Opts.Tree.Reporter.Report (Cmd);

                  if Exe = null then
                     Opts.Tree.Reporter.Report
                       ("cargo executable """ & Driver & """ not found");

                  elsif not Opts.Dry_Run then
                     declare
                        Root_Dir : constant String :=
                          Cargo_Support.Root_Directory (View).String_Value;
                        Args     : GNATCOLL.OS.Process.Argument_List;
                        Output   : Ada.Strings.Unbounded.Unbounded_String;
                        Status   : Integer := 0;
                     begin
                        Args.Append (Exe.all);
                        Args.Append ("clean");

                        if not Remove_All then
                           --  Clean only this package, so the other
                           --  members of the workspace are not impacted.

                           Args.Append ("-p");
                           Args.Append (Pkg);
                           Args.Append ("--profile");
                           Args.Append (Profile);
                           Args.Append ("--target=" & Triple);
                        end if;

                        --  Remove all Cargo artifacts otherwise, no matter
                        --  the target, profile or package.

                        Args.Append ("--manifest-path=" & Manifest);

                        begin
                           Output := GNATCOLL.OS.Process.Run
                             (Args   => Args,
                              Cwd    => Root_Dir,
                              Stdin  => GNATCOLL.OS.Process.FS.Null_FD,
                              Stderr => GNATCOLL.OS.Process.FS.To_Stdout,
                              Status => Status);

                        exception
                           when GNATCOLL.OS.OS_Error =>
                              Status := -1;
                        end;

                        if Status /= 0 then
                           Opts.Tree.Reporter.Report
                             ("cannot clean Rust project """
                              & String (View.Name)
                              & """: ""cargo clean"" failed"
                              & (if Ada.Strings.Unbounded.Length (Output) = 0
                                 then ""
                                 else ASCII.LF
                                      & Ada.Strings.Unbounded.To_String
                                          (Output)));
                        end if;
                     end;
                  end if;

                  if Exe /= null then
                     Free (Exe);
                  end if;
               end;
            end if;
         end;
      end loop;
   end Clean_Rust_Views;

   -----------------
   -- Delete_File --
   -----------------

   procedure Delete_File
     (Dir     : Path_Name.Object;
      Pattern : String;
      Opts    : GPRclean.Options.Object)
   is
      DH : GNATCOLL.OS.Dir.Dir_Handle;
      DE : GNATCOLL.OS.Dir.Dir_Entry;
      use GNATCOLL.OS.Dir;

   begin
      if not Dir.Exists then
         return;
      end if;

      DH := GNATCOLL.OS.Dir.Open (Dir.String_Value);

      loop
         DE := GNATCOLL.OS.Dir.Read (DH);

         exit when GNATCOLL.OS.Dir.End_Of_Iteration (DE);

         if Is_File (DE)
           and then GNATCOLL.Utils.Match (Name (DE), Pattern)
         then
            Delete_File
              (Dir.Compose (Filename_Type (Name (DE))).String_Value, Opts);
         end if;
      end loop;

      GNATCOLL.OS.Dir.Close (DH);
   end Delete_File;

   -----------------
   -- Delete_File --
   -----------------

   procedure Delete_File
     (Name : String; Opts : GPRclean.Options.Object)
   is
      use GNATCOLL.OS;
      use GPR2.Reporter;
      Success : Boolean := False;
      Attrs   : GNATCOLL.OS.Stat.File_Attributes;

   begin
      Attrs := GNATCOLL.OS.Stat.Stat (Name, Follow_Symlinks => False);

      if Stat.Is_File (Attrs) or else Stat.Is_Symbolic_Link (Attrs) then
         if Opts.Dry_Run then
            Opts.Tree.Reporter.Report (Name);

         else
            --  Permission checks and changes need the same path handling as
            --  deletion, while preserving read-only protection without -f.
            if Opts.Force_Deletions
              or else GPR2.Utils.File_IO.Is_Writable (Name)
              or else Stat.Is_Symbolic_Link (Attrs)
            then
               Success := GPR2.Utils.File_IO.Remove_File (Name);

               if not Success then
                  GPR2.Utils.File_IO.Set_Writable (Name);
                  Success := GPR2.Utils.File_IO.Remove_File (Name);
               end if;
            else
               Success := False;
            end if;

            if Success then
               Opts.Tree.Reporter.Report
                 ('"' & Name & """ has been deleted",
                  Level => GPR2.Message.Optional);
            elsif Opts.Tree.Reporter.Verbosity > No_Warnings then
               Opts.Tree.Reporter.Report
                 ("Warning: """ & Name & """ could not be deleted");
            end if;
         end if;
      end if;
   end Delete_File;

   ---------------------------
   -- Remove_Artifacts_Dirs --
   ---------------------------

   procedure Remove_Artifacts_Dirs
     (View : GPR2.Project.View.Object; Opts : GPRclean.Options.Object)
   is
      procedure Remove_Dir (Path : GPR2.Path_Name.Object);

      Subdirs     : constant Filename_Optional :=
                      Opts.Tree.Subdirs;
      Src_Subdirs : constant Filename_Optional :=
                      Opts.Tree.Src_Subdirs;

      ----------------
      -- Remove_Dir --
      ----------------

      procedure Remove_Dir (Path : GPR2.Path_Name.Object) is
         use Ada.Directories;
      begin
         if Path = View.Dir_Name then
            return;
         end if;

         if not Path.Exists then
            return;
         end if;

         if Kind (Path.String_Value) = Directory then
            Delete_Directory (Path.String_Value);
         end if;

         if Subdirs'Length > 0 then
            if Path.Containing_Directory = View.Dir_Name then
               return;
            end if;

            Delete_Directory (Path.Containing_Directory.String_Value);
         end if;
      exception
         when Use_Error =>
            declare
               Search : Search_Type;
            begin
               Start_Search (Search, Path.String_Value, "");
               Opts.Tree.Reporter.Report
                 ("warning: Directory """ & Path.String_Value
                  & """ could not be removed"
                  & (if More_Entries (Search)
                    then " because it is not empty"
                    else "") & '.');
            end;
      end Remove_Dir;

   begin
      if View.Kind in GPR2.With_Object_Dir_Kind then
         if Src_Subdirs'Length > 0 then
            Remove_Dir (View.Object_Directory.Compose (Src_Subdirs, True));
         end if;

         Remove_Dir (View.Object_Directory);

         if View.Is_Namespace_Root
           and then (View.Has_Mains
                     or else not Opts.Build_Options.Mains.Is_Empty)
           and then View.Executable_Directory /= View.Object_Directory
         then
            Remove_Dir (View.Executable_Directory);
         end if;
      end if;

      if View.Is_Library then
         Remove_Dir (View.Library_Directory);

         if View.Library_Ali_Directory /= View.Library_Directory then
            Remove_Dir (View.Library_Ali_Directory);
         end if;

         if View.Is_Library_Standalone
           and then View.Has_Library_Src_Directory
         then
            Remove_Dir (View.Library_Src_Directory);
         end if;
      end if;
   end Remove_Artifacts_Dirs;

   Opt           : GPRclean.Options.Object;
   Parser        : GPRtools.Options.Command_Line_Parser;
   Lang          : GPR2.Language_Id;
   Artifact_Path : Path_Name.Object;

begin
   GNATCOLL.Traces.Parse_Config_File;
   GPRtools.Util.Set_Program_Name ("gprclean");
   GPRclean.Options.Setup (Parser);
   GPRclean.Options.Parse_Command_Line (Parser, Opt);

   if not GPRtools.Options.Load_Project (Opt, GPR2.No_Error) then
      Handle_Program_Termination (Message => "");
   end if;

   --  Check gprclean's Switch attribute from loaded project

   declare
      Attr : constant GPR2.Project.Attribute.Object :=
               Opt.Tree.Root_Project.Attribute (PRA.Clean.Switches);
      Tree : constant GPR2.Project.Tree.Object := Opt.Tree;
   begin
      if Attr.Is_Defined then
         Opt := (GPRtools.Options.Empty_Options with others => <>);
         Opt.Tree := Tree;

         GPRclean.Options.Parse_Attribute_Switches
           (Parser, Opt, Attr.Values);

         --  re-parse the command line to allow it to overwrite project
         --  defined Switches attribute.

         GPRclean.Options.Parse_Command_Line (Parser, Opt);

         --  Set the reporter in case it has changed in the new options
         Opt.Tree.Set_Reporter (Opt.Console_Reporter);
      end if;
   end;

   if Opt.Tree.Has_Configuration
     and then Opt.Tree.Configuration.Log_Messages.Has_Element
       (Error    => True,
        Warning  => True,
        Hint     => False,
        End_User => True)
   then
      Opt.Tree.Reporter.Report
        (GPR2.Message.Create
           (GPR2.Message.Warning,
            "Cleaning may be incomplete, as there were problems during"
            & " auto-configuration",
            Source_Reference.Create
              (Opt.Tree.Root_Project.Path_Name.Value, 0, 0)));
   end if;

   Opt.Tree.Update_Sources;

   --  Create actions that will be used to iterate and obtain artifacts
   --  for removal.

   if not GPR2.Build.Actions_Population.Populate_Actions
     (Opt.Tree, Opt.Build_Options, With_Static_Completion => True)
   then
      return To_Exit_Status (E_Abort);
   end if;

   --  Iterate on all actions, and clean their output artifacts

   for Action of Opt.Tree.Artifacts_Database.All_Actions loop
      if not Action.View.Is_Externally_Built
        and then
          (Opt.All_Projects
           or else Opt.Tree.Namespace_Root_Projects.Contains (Action.View))
        and then not
          (Opt.Compil_Only
           and then Action in Link.Object'Class)
      then
         for Artifact of
           Opt.Tree.Artifacts_Database.Outputs (Action.UID)
         loop
            if Artifact in GPR2.Build.Artifacts.Files.Object'Class then
               Artifact_Path :=
                 GPR2.Build.Artifacts.Files.Object'Class (Artifact).Path;

               Delete_File (Artifact_Path.String_Value, Opt);

               if Action in Compile.Object'Class
                 or else Action in Post_Bind.Object'Class
               then
                  if Action in Compile.Object'Class then
                     Lang :=
                       Compile.Object'Class
                         (Action).Language;
                  else
                     Lang := Ada_Language;
                  end if;

                  declare
                     Src_Exts : constant GPR2.Project.Attribute.Object :=
                                  Action.View.Attribute
                                    (PRA.Clean.Source_Artifact_Extensions,
                                     PAI.Create (Lang));
                     Obj_Exts : constant GPR2.Project.Attribute.Object :=
                                  Action.View.Attribute
                                    (PRA.Clean.Object_Artifact_Extensions,
                                     PAI.Create (Lang));
                     Obj_BN   : constant Filename_Type :=
                                  Artifact_Path.Base_Filename;
                     Obj_Dir  : constant Path_Name.Object :=
                                  Artifact_Path.Containing_Directory;
                     Path     : Path_Name.Object;
                  begin
                     if Obj_Exts.Is_Defined then
                        for Val of Obj_Exts.Values loop
                           Path := Obj_Dir.Compose
                             (Obj_BN &
                              Filename_Type
                                (if Val.Text (Val.Text'First) = '.'
                                 then Val.Text
                                 else "." & Val.Text));
                           Delete_File (Path.String_Value, Opt);
                        end loop;
                     end if;

                     if Src_Exts.Is_Defined then
                        for Val of Src_Exts.Values loop
                           if Action in Compile.Ada.Object'Class then
                              declare
                                 CU : constant Compilation_Unit.Object :=
                                        Compile.Ada.Object'Class
                                          (Action).Unit;

                                 procedure For_Part
                                   (Kind     : Unit_Kind;
                                    View     : GPR2.Project.View.Object;
                                    Path     : Path_Name.Object;
                                    Index    : Unit_Index;
                                    Sep_Name : Optional_Name_Type);

                                 --------------
                                 -- For_Part --
                                 --------------

                                 procedure For_Part
                                   (Kind     : Unit_Kind;
                                    View     : GPR2.Project.View.Object;
                                    Path     : Path_Name.Object;
                                    Index    : Unit_Index;
                                    Sep_Name : Optional_Name_Type)
                                 is
                                    pragma Unreferenced
                                      (Kind, View, Index, Sep_Name);
                                    Candidate : Path_Name.Object;
                                 begin
                                    Candidate := Obj_Dir.Compose
                                      (Path.Simple_Name &
                                       Filename_Type
                                         (if Val.Text (Val.Text'First) = '.'
                                          then Val.Text
                                          else "." & Val.Text));
                                    Delete_File (Candidate.String_Value, Opt);
                                 end For_Part;

                              begin
                                 CU.For_All_Part (For_Part'Access);
                              end;
                           end if;

                           Path := Obj_Dir.Compose
                             (Obj_BN &
                              Filename_Type
                                (if Val.Text (Val.Text'First) = '.'
                                 then Val.Text
                                 else "." & Val.Text));

                           Delete_File (Path.String_Value, Opt);
                        end loop;
                     end if;
                  end;
               end if;
            end if;
         end loop;

         Delete_File
           (Action.View.Object_Directory.Compose
              (GPR2.Build.Actions.Db_Filename (Action.UID)).String_Value,
            Opt);
      end if;
   end loop;

   --  Because Rust projects are entirely managed by Cargo, we also rely on
   --  it for the cleaning.

   Clean_Rust_Views (Opt);

   if Opt.Remove_Config then
      Delete_File (Opt.Config_Project.String_Value, Opt);
   end if;

   --  Cleanup the file index
   declare
      File_Index_Save : constant Path_Name.Object :=
                          Opt.Tree.Artifacts_Database.File_Index_Save_Path;
   begin
      if File_Index_Save.Exists then
         Delete_File (File_Index_Save.String_Value, Opt);
      end if;
   end;

   declare
      Views       : GPR2.Project.View.Vector.Object;
      Obj_Attr    : constant GPR2.Project.Attribute.Object :=
                      Opt.Tree.Root_Project.Attribute
                        (PRA.Clean.Artifacts_In_Object_Dir);
      Exe_Attr    : constant GPR2.Project.Attribute.Object :=
                      Opt.Tree.Root_Project.Attribute
                        (PRA.Clean.Artifacts_In_Exec_Dir);
      Src_Subdirs : constant GPR2.Filename_Optional := Opt.Tree.Src_Subdirs;
      Path        : GPR2.Path_Name.Object;

   begin
      --  Cleanup in object/exec dirs

      if Opt.All_Projects then
         Views := Opt.Tree.Ordered_Views;
      else
         for V of Opt.Tree.Namespace_Root_Projects loop
            Views.Append (V);
         end loop;
      end if;

      for V of Views loop
         if not V.Is_Externally_Built then
            if Obj_Attr.Is_Defined then
               if V.Kind in With_Object_Dir_Kind then
                  for Val of Obj_Attr.Values loop
                     Delete_File
                       (V.Object_Directory,
                        Val.Text,
                        Opt);
                  end loop;

               else
                  for Val of Obj_Attr.Values loop
                     Delete_File
                       (V.Dir_Name,
                        Val.Text,
                        Opt);
                  end loop;
               end if;
            end if;

            if Exe_Attr.Is_Defined
              and then V.Kind = K_Standard
            then
               for Val of Exe_Attr.Values loop
                  Delete_File
                    (V.Executable_Directory,
                     Val.Text,
                     Opt);
               end loop;
            end if;

            if Src_Subdirs'Length > 0
              and then V.Kind in With_Object_Dir_Kind
            then
               Path := V.Object_Directory.Compose (Src_Subdirs, True);

               if Path.Exists then
                  Delete_File (Path, "*", Opt);
               end if;
            end if;

            if Opt.Remove_Empty_Dirs then
               Remove_Artifacts_Dirs (V, Opt);
            end if;
         end if;
      end loop;
   end;

   return To_Exit_Status (E_Success);

exception
   when E : GPR2.Options.Usage_Error =>
      Handle_Program_Termination
        (Display_Command_Line_Help => True,
         Force_Exit                => False,
         Message                   => Exception_Message (E));
      return To_Exit_Status (E_Fatal);

   when Project_Error  =>
      Handle_Program_Termination
        (Force_Exit => False,
         Message    =>
         '"' & String (Opt.Project_File.Simple_Name) &
           """ processing failed");
      return To_Exit_Status (E_Fatal);

   when E_Program_Termination =>
      return To_Exit_Status (E_Fatal);

   when E : others =>
      Handle_Program_Termination
        (Force_Exit => False,
         Exit_Cause => E_Generic,
         Message    => Exception_Information (E));
      return To_Exit_Status (E_Fatal);
end GPRclean.Main;
