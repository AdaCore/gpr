------------------------------------------------------------------------------
--                                                                          --
--                           GPRLS                                          --
--                                                                          --
--                     Copyright (C) 2025, AdaCore                          --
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

with Ada.Command_Line;
with Ada.Containers.Ordered_Sets;
with Ada.Containers.Vectors;
with Ada.Exceptions;

with Ada.Text_IO;

with GNATCOLL.Traces;
with Ada.Strings.Unbounded;
with GPR2;
with GPR2.Build.Actions;
with GPR2.Build.Actions_Population;
with GPR2.Build.Actions.Process.Compile;
with GPR2.Build.Actions.Process.Compile.Ada;
with GPR2.Build.Artifacts;
with GPR2.Build.Artifacts.Files;
with GPR2.Build.Artifacts.Source_Files;
with GPR2.Build.Compilation_Unit;
with GPR2.Build.Dependencies;
with GPR2.Build.Signature;
with GPR2.Build.Source;
with GPR2.Build.Tree_Db;
with GPR2.Containers;
with GPR2.Log;
with GPR2.Message;
with GPR2.Options;
with GPR2.Path_Name;
with GPR2.Path_Name.Set;
with GPR2.Project.Configuration;
with GPR2.Project.Tree;
with GPR2.Project.View;
with GPR2.Reporter;
with GPR2.Source_Reference;
with GPR2.Version;

with GPRtools.Options;
with GPRtools.Program_Termination;
with GPRtools.Util;

with GPRls.Options;

function GPRls.Main return Ada.Command_Line.Exit_Status is

   Traces : constant GNATCOLL.Traces.Trace_Handle :=
     GNATCOLL.Traces.Create ("GPRLS", GNATCOLL.Traces.Off);

   use Ada.Exceptions;

   use GPR2;
   use GPR2.Build;
   use GPRtools.Program_Termination;
   use GPR2.Path_Name;
   use GPR2.Project.View;
   use type GPRtools.Options.Reporting_Mode;

   package Path_Sets is new Ada.Containers.Ordered_Sets
     (Element_Type => GPR2.Path_Name.Object);

   type Indexed_Path is record
      Path  : GPR2.Path_Name.Object;
      Index : Unit_Index;
   end record;

   function "<" (Left, Right : Indexed_Path) return Boolean is
     (Left.Path < Right.Path
      or else (Left.Path = Right.Path and then Left.Index < Right.Index));

   package Indexed_Path_Sets is new Ada.Containers.Ordered_Sets
     (Indexed_Path);

   package Compile renames GPR2.Build.Actions.Process.Compile;

   Opt    : GPRls.Options.Object;
   Parser : GPRtools.Options.Command_Line_Parser;

   Missing_Dependency_Files : Path_Sets.Set;
   --  Missing dependency files to report before printing the actions

   function Dependencies_Wrapper
     (Action : in out Compile.Object'Class)
      return GPR2.Build.Dependencies.Set;
   --  Prefer dependency files and fall back to cached Ada source imports.
   --  --source-parser suppresses warnings about missing Ada dependency files.

   procedure Print_Line (Str : String; Offset : Integer := 0);
   --  Print a line with an optional offset (for indentation)

   procedure Print_File_Artifact
     (Artifact        : GPR2.Build.Artifacts.Files.Object'Class;
      Signature       : GPR2.Build.Signature.Object;
      With_Status     : Boolean;
      Displayed_Paths : in out Indexed_Path_Sets.Set;
      Offset          : Integer := 0;
      Simple_Name     : Boolean := False;
      Index           : Unit_Index := No_Index);
   --  Print the artifact.
   --  @param Artifact The artifact to print.
   --  @param Signature The signature to use to check the artifact status if
   --     the status needs to be printed.
   --  @param With_Status If True, print the status (OK or DIF) of the
   --     artifact.
   --  @param Displayed_Paths Contains the paths already displayed. It is used
   --    to avoid duplicated outputs.
   --  @param Offset The Print_Line offset to use when printing the artifact.
   --  @param Simple_Name If True, print only the simple name of the artifact
   --    instead of the full path.

   procedure Print_Action
     (Action        : Compile.Object'Class;
      Dep_Unit_Locs : Compilation_Unit.Unit_Location_Vector;
      Signature     : GPR2.Build.Signature.Object);
   --  Print the action according to the options in Opt.
   --  @param Action The action to print.
   --  @param Dep_Unit_Locs The source locations of the selected dependencies.
   --  @param Signature The signature to use to check the action status if
   --     the status needs to be printed.

   function Unit_Name_To_Unit
     (Unit_Name : Name_Type) return GPR2.Build.Compilation_Unit.Object;
   --  Return the compilation unit corresponding to the unit name in the given
   --  project tree.
   --  If not found, returns an undefined compilation unit.

   function Unit_Name_To_Ada_Compile_Action
     (Unit_Name : Name_Type) return Actions.Process.Compile.Ada.Object;
   --  Return the Ada compile action corresponding to the unit name in the
   --  given project tree.
   --  If not found, returns an undefined action.

   function File_To_Compile_Action
     (File : Filename_Type) return Compile.Object'Class;
   --  Return the compile action that takes as input or output the provided
   --  file, without extension. If not found, return an undefined
   --  action.

   function Compute_Closure
     (Comp_Action : Compile.Object'Class)
      return GPR2.Build.Tree_Db.Action_Sets.Set;
   --  Compute all the actions required to compile the given action in the tree

   procedure Display_Paths;

   ---------------------
   -- Compute_Closure --
   ---------------------

   function Compute_Closure
     (Comp_Action : Compile.Object'Class)
      return GPR2.Build.Tree_Db.Action_Sets.Set
   is
      use GPR2.Build.Tree_Db.Action_Sets;

      Closure     : GPR2.Build.Tree_Db.Action_Sets.Set;
      To_Process  : GPR2.Build.Tree_Db.Action_Sets.Set;
      Inserted    : Boolean;
      Unused_Curs : GPR2.Build.Tree_Db.Action_Sets.Cursor;
   begin
      if Comp_Action.Is_Defined then
         Traces.Trace ("Computing Closure for " & Comp_Action.UID.Image);
         Include (To_Process, Comp_Action.UID);
      end if;

      while not To_Process.Is_Empty loop
         declare
            Action_UID : constant Actions.Action_Id'Class :=
              To_Process.First_Element;
            Action     : constant Actions.Object'Class :=
              Opt.Tree.Artifacts_Database.Action_Id_To_Reference (Action_UID);
         begin
            To_Process.Delete_First;

            if Action in Compile.Object'Class then
               Insert (Closure, Action.UID, Unused_Curs, Inserted);

               --  Do not process twice the action if it was already in
               --  the closure

               if Inserted then
                  Traces.Trace ("* " & Action.UID.Image);

                  declare
                     Comp_Action : Compile.Object'Class :=
                       Compile.Object'Class (Action);
                     Processed_Units : GPR2.Containers.Name_Set;
                     Position : GPR2.Containers.Name_Type_Set.Cursor;
                     Added    : Boolean;
                  begin
                     for Dep of Dependencies_Wrapper (Comp_Action) loop
                        if Dep.Units.Is_Empty then
                           declare
                              Imported : constant Compile.Object'Class :=
                                File_To_Compile_Action (Dep.Filename);
                           begin
                              if Imported.Is_Defined then
                                 Include (To_Process, Imported.UID);
                              end if;
                           end;

                        else
                           for Unit of Dep.Units loop
                              Processed_Units.Insert
                                (Unit.Name, Position, Added);

                              if Added then
                                 declare
                                    Imported : constant Compile.Ada.Object :=
                                      Unit_Name_To_Ada_Compile_Action
                                        (Unit.Name);
                                 begin
                                    Traces.Trace
                                      ("  - with " & String (Unit.Name));

                                    if Imported.Is_Defined then
                                       Include (To_Process, Imported.UID);
                                    end if;
                                 end;
                              end if;
                           end loop;
                        end if;
                     end loop;
                  end;
               end if;
            end if;
         end;
      end loop;

      return Closure;
   end Compute_Closure;

   --------------------------
   -- Dependencies_Wrapper --
   --------------------------

   function Dependencies_Wrapper
     (Action : in out Compile.Object'Class)
      return GPR2.Build.Dependencies.Set
   is
      Dep_File : constant GPR2.Build.Artifacts.Files.Object :=
        Action.Dependency_File;
      Is_Ada : constant Boolean := Action in Compile.Ada.Object'Class;
      Deps   : GPR2.Build.Dependencies.Set;
   begin
      if Dep_File.Is_Defined and then Dep_File.Path.Exists then
         Deps := Action.Dependencies;

         if not Deps.Is_Empty then
            return Deps;
         end if;

      elsif not Opt.Source_Parser or else not Is_Ada then
         Missing_Dependency_Files.Include
           (if Dep_File.Is_Defined then Dep_File.Path
            else Action.Input.Path_Name);
      end if;

      if not Is_Ada then
         --  We do not parse sources of other languages than Ada, so we
         --  fully rely on the dependency file, which is missing in that case.
         return Deps;
      end if;

      --  Fallback to Ada source parser

      declare
         Ada_Action : Compile.Ada.Object renames Compile.Ada.Object (Action);
         Unit_Names : constant GPR2.Containers.Name_Set :=
           Ada_Action.Unit.Known_Dependencies;
      begin
         return Result : GPR2.Build.Dependencies.Set do
            for Unit_Name of Unit_Names loop
               declare
                  CU : constant GPR2.Build.Compilation_Unit.Object :=
                    Unit_Name_To_Unit (Unit_Name);
               begin
                  if CU.Is_Defined then
                     for Part in GPR2.Build.Dependencies.Part_Kind loop
                        if CU.Has_Part (Part) then
                           GPR2.Build.Dependencies.Include
                             (Result,
                              Filename_Type (CU.Get (Part).Source.Value),
                              (Name_Length => Unit_Name'Length,
                               Name        => Unit_Name,
                               Part        => Part));

                           --  Except for generics or specific cases,
                           --  dependencies can be stopped at spec.
                           --  This information is usually contained in the
                           --  ALI, but this code relies only on source
                           --  parsing.
                           --  Closure requires all the files to be included.

                           exit when not Opt.Closure_Mode;
                        end if;
                     end loop;

                     if Opt.Closure_Mode then
                        for Sep of CU.Separates loop
                           GPR2.Build.Dependencies.Include
                             (Result, Filename_Type (Sep.Source.Value));
                        end loop;
                     end if;
                  end if;
               end;
            end loop;
         end return;
      end;
   end Dependencies_Wrapper;

   -------------------
   -- Display_Paths --
   -------------------

   procedure Display_Paths is
      Sources, Objects : GPR2.Path_Name.Set.Object;
      Current_Dir : constant GPR2.Path_Name.Object := Create_Directory (".");

      procedure Collect (View : GPR2.Project.View.Object);
      --  Retrieve the sources and objects paths

      procedure Put_Paths
        (Title : String; Paths : GPR2.Path_Name.Set.Object;
         Mask_Current : Boolean := False);
      --  Print the paths. If Mask_Current is true, replace the current
      --  directory with <Current_Directory>.

      -------------
      -- Collect --
      -------------

      procedure Collect (View : GPR2.Project.View.Object) is
      begin
         if View.Kind in With_Source_Dirs_Kind then
            for Path of View.Source_Directories loop
               Sources.Append (Path);
            end loop;
         end if;
         if View.Kind = K_Standard then
            Objects.Append (View.Object_Directory);
         elsif View.Kind in GPR2.Library_Kind then
            Objects.Append (View.Library_Ali_Directory);
         end if;
      end Collect;

      ---------------
      -- Put_Paths --
      ---------------

      procedure Put_Paths
        (Title : String; Paths : GPR2.Path_Name.Set.Object;
         Mask_Current : Boolean := False)
      is
         Seen : Path_Sets.Set;
      begin
         Ada.Text_IO.New_Line;
         Print_Line (Title & " Search Path:");
         for Path of Paths loop
            if not Seen.Contains (Path) then
               Seen.Insert (Path);
               Print_Line
                 ((if Mask_Current and then Path = Current_Dir
                   then "<Current_Directory>" else String (Path.Dir_Name)), 1);
            end if;
         end loop;
      end Put_Paths;
   begin
      Ada.Text_IO.New_Line;
      GPR2.Version.Display
        ("GPRLS", "2026", Version_String => GPR2.Version.Long_Value);
      for View of Opt.Tree loop
         if not View.Is_Runtime then
            Collect (View);
         end if;
      end loop;
      if Opt.Tree.Has_Runtime_Project then
         Collect (Opt.Tree.Runtime_Project);
      end if;
      Put_Paths ("Source", Sources);
      Put_Paths ("Object", Objects);
      Put_Paths ("Project", Opt.Tree.Project_Search_Paths,
                 Mask_Current => True);
      Ada.Text_IO.New_Line;
   end Display_Paths;

   ----------------------------
   -- File_To_Compile_Action --
   ----------------------------

   function File_To_Compile_Action
     (File : Filename_Type) return Compile.Object'Class
   is
      File_Path      : constant GPR2.Path_Name.Object :=
        GPR2.Path_Name.Create_File (File);
      File_Is_Simple : constant Boolean := GPR2.Is_Simple_Name (File);
   begin
      Traces.Trace
        ("Searching the compile action for file " & String (File));

      for Action of Opt.Tree.Artifacts_Database.All_Actions loop
         if Action in Compile.Object'Class then
            declare
               Act : Compile.Object'Class renames
                 Compile.Object'Class (Action);
            begin
               for Input of Opt.Tree.Artifacts_Database.Inputs (Act.UID) loop
                  if Input in GPR2.Build.Artifacts.Source_Files.Object'Class
                  then
                     declare
                        Source : GPR2.Build.Artifacts.Source_Files.Object'Class
                          renames
                            GPR2.Build.Artifacts.Source_Files.Object'Class
                              (Input);
                     begin
                        if Source.Path = File_Path
                          or else (File_Is_Simple
                            and then
                              Source.Path.Simple_Name = File_Path.Simple_Name)
                        then
                           Traces.Trace
                             ("Found compile action: " & Act.UID.Image);
                           return Act;
                        end if;
                     end;
                  end if;
               end loop;

               for Output of Opt.Tree.Artifacts_Database.Outputs (Act.UID)
               loop
                  if Output in GPR2.Build.Artifacts.Files.Object'Class then
                     declare
                        Output_File : GPR2.Build.Artifacts.Files.Object'Class
                          renames GPR2.Build.Artifacts.Files.Object'Class
                            (Output);
                        Found : Boolean := False;
                     begin
                        if Output_File.Path = File_Path then
                           Found := True;
                        elsif File_Is_Simple then
                           if Output_File.Path.Simple_Name =
                                File_Path.Simple_Name
                           then
                              Found := True;
                           elsif File_Path.Extension = ""
                             and then
                               Output_File.Path.Base_Name =
                                 File_Path.Base_Name
                           then

                              --  Basename can be specified in command line. We
                              --  only check the outputs, because objects
                              --  follow the same name as the main part of the
                              --  compilation. Checking sources for that could
                              --  produce strange behavior with naming
                              --  exception: for instance if a.ads and b.adb
                              --  are for the unit B, and b.ads and a.adb
                              --  are for the unit A.
                              Found := True;
                           end if;
                        end if;

                        if Found then
                           Traces.Trace
                             ("Found compile action: " & Act.UID.Image);
                           return Act;
                        end if;
                     end;
                  end if;
               end loop;
            end;
         end if;
      end loop;

      Traces.Trace
        ("Did not find any compile action related to " & String (File));
      return Compile.Undefined;
   end File_To_Compile_Action;

   ------------------
   -- Print_Action --
   ------------------

   procedure Print_Action
     (Action        : Compile.Object'Class;
      Dep_Unit_Locs : Compilation_Unit.Unit_Location_Vector;
      Signature     : GPR2.Build.Signature.Object)
   is
      Offset          : Integer := 0;
      Displayed_Paths : Indexed_Path_Sets.Set;

      Unit : constant Compilation_Unit.Object :=
        (if Action in Compile.Ada.Object'Class
         then Compile.Ada.Object (Action).Unit
         else Compilation_Unit.Undefined);

      procedure Print_Source (File : Artifacts.Source_Files.Object);

      procedure Print_Source (File : Artifacts.Source_Files.Object) is
         Matched : Boolean := False;

         procedure Print_Part
           (Kind     : Unit_Kind;
            View     : Project.View.Object;
            Path     : GPR2.Path_Name.Object;
            Index    : Unit_Index;
            Sep_Name : Optional_Name_Type);

         procedure Print_Part
           (Kind     : Unit_Kind;
            View     : Project.View.Object;
            Path     : GPR2.Path_Name.Object;
            Index    : Unit_Index;
            Sep_Name : Optional_Name_Type)
         is
            pragma Unreferenced (Kind, View, Sep_Name);
         begin
            if Path = File.Path then
               Matched := True;
               if Index = No_Index or else not Opt.Dependency_Mode
                 or else not (for some Dep_Loc of Dep_Unit_Locs =>
                                Dep_Loc.Source = Path
                                and then Dep_Loc.Index = Index)
               then
                  Print_File_Artifact
                    (File, Signature, Opt.Print_Status, Displayed_Paths,
                     Offset, Index => Index);
               end if;
            end if;
         end Print_Part;
      begin
         if Unit.Is_Defined then
            Unit.For_All_Part (Print_Part'Access);
         end if;
         if not Matched then
            Print_File_Artifact
              (File, Signature, Opt.Print_Status, Displayed_Paths, Offset);
         end if;
      end Print_Source;

   begin
      if Opt.Print_Object_Files then
         Print_File_Artifact
           (Action.Object_File,
            Signature,
            Opt.Print_Status,
            Displayed_Paths,
            Offset);
         Offset := Offset + 1;
      end if;

      if Opt.Print_Units then
         if Action in Actions.Process.Compile.Ada.Object'Class then
            declare
               Compile_Action :
                 constant Actions.Process.Compile.Ada.Object :=
                   Actions.Process.Compile.Ada.Object (Action);
            begin
               Print_Line (String (Compile_Action.Unit.Name), Offset);
               Offset := Offset + 1;
            end;
         end if;
      end if;

      if Opt.Print_Sources then
         for Artifact of Opt.Tree.Artifacts_Database.Inputs (Action.UID) loop
            if Artifact in Artifacts.Source_Files.Object'Class then
               Print_Source (Artifacts.Source_Files.Object (Artifact));
            end if;
         end loop;

         for Dep_Loc of Dep_Unit_Locs loop
            Print_File_Artifact
              (Artifacts.Source_Files.Create (Dep_Loc.Source), Signature,
               Opt.Print_Status, Displayed_Paths, Offset,
               Dep_Loc.View.Is_Runtime and then Opt.Hide_Runtime_Directory,
               Dep_Loc.Index);
         end loop;
      end if;
   end Print_Action;

   -------------------------
   -- Print_File_Artifact --
   -------------------------

   procedure Print_File_Artifact
     (Artifact        : GPR2.Build.Artifacts.Files.Object'Class;
      Signature       : GPR2.Build.Signature.Object;
      With_Status     : Boolean;
      Displayed_Paths : in out Indexed_Path_Sets.Set;
      Offset          : Integer := 0;
      Simple_Name     : Boolean := False;
      Index           : Unit_Index := No_Index)
   is
      use Ada.Strings.Unbounded;
      Status       : Unbounded_String;
      Artifact_Img : Unbounded_String;
      Position     : Indexed_Path_Sets.Cursor;
      Inserted     : Boolean;
   begin
      Displayed_Paths.Insert ((Artifact.Path, Index), Position, Inserted);
      if Inserted then
         if With_Status then
            if not Artifact.Path.Exists then
               Status := To_Unbounded_String ("MISSING ");
            else
               Status :=
                 To_Unbounded_String
                   (if Signature.Valid (Artifact) then "OK " else "DIF ");
            end if;
         end if;

         if Simple_Name then
            Artifact_Img :=
              To_Unbounded_String (String (Artifact.Path.Simple_Name));
         else
            Artifact_Img := To_Unbounded_String (Artifact.Path.String_Value);
         end if;

         if Index /= No_Index then
            Append (Artifact_Img, " at index" & Index'Image);
         end if;

         Print_Line (To_String (Status) & To_String (Artifact_Img), Offset);
      end if;
   end Print_File_Artifact;

   ----------------
   -- Print_Line --
   ----------------

   procedure Print_Line (Str : String; Offset : Integer := 0) is
      Spaces : constant String (1 .. Offset * 3) := (others => ' ');
   begin
      Ada.Text_IO.Put_Line (Spaces & Str);
   end Print_Line;

   -------------------------------------
   -- Unit_Name_To_Ada_Compile_Action --
   -------------------------------------

   function Unit_Name_To_Ada_Compile_Action
     (Unit_Name : Name_Type) return Actions.Process.Compile.Ada.Object
   is
      use Actions.Process.Compile.Ada;
      use GPR2.Build.Compilation_Unit;
      CU : constant GPR2.Build.Compilation_Unit.Object :=
        Unit_Name_To_Unit (Unit_Name);
   begin

      Traces.Trace
        (" Searching the compile action for unit " & String (Unit_Name));
      if CU.Is_Defined then
         for Action of Opt.Tree.Artifacts_Database.All_Actions loop
            if Action in Actions.Process.Compile.Ada.Object'Class then
               declare
                  Act : constant Actions.Process.Compile.Ada.Object :=
                    Actions.Process.Compile.Ada.Object (Action);
               begin
                  if Act.Unit = CU then
                     Traces.Trace (" Found : " & Act.UID.Image);
                     return Act;
                  end if;
               end;
            end if;
         end loop;
      end if;

      Traces.Trace
        ("Did not find any Ada compile action related to the unit "
         & String (Unit_Name));
      return Actions.Process.Compile.Ada.Undefined;
   end Unit_Name_To_Ada_Compile_Action;

   -----------------------
   -- Unit_Name_To_Unit --
   -----------------------

   function Unit_Name_To_Unit
     (Unit_Name : Name_Type) return GPR2.Build.Compilation_Unit.Object
   is
      use GPR2.Build.Compilation_Unit;
      CU : GPR2.Build.Compilation_Unit.Object;
   begin

      for View of Opt.Tree.Ordered_Views loop
         CU := View.Own_Unit (Unit_Name);
         if CU.Is_Defined then
            return CU;
         end if;
      end loop;

      return GPR2.Build.Compilation_Unit.Undefined;
   end Unit_Name_To_Unit;

   type Search_Scope is (Root_Project, All_Projects, Units_Of_Interest);

   Scope               : Search_Scope;
   Actions_Of_Interest : GPR2.Build.Tree_Db.Action_Sets.Set;

   type Action_Data is record
      Id            : Actions.Action_Id_Holder.Holder;
      Dep_Unit_Locs : Compilation_Unit.Unit_Location_Vector;
   end record;

   package Action_Vectors is new Ada.Containers.Vectors
     (Positive, Action_Data);

   Actions_To_Print : Action_Vectors.Vector;
begin
   GNATCOLL.Traces.Parse_Config_File;
   GPRtools.Util.Set_Program_Name ("gprls");
   GPRls.Options.Setup (Parser);
   GPRls.Options.Parse_Command_Line (Parser, Opt);

   if not GPRtools.Options.Load_Project (Opt, GPR2.No_Error) then
      Handle_Program_Termination (Message => "");
   end if;

   if Opt.Verbosity = GPRtools.Options.Verbose then
      Display_Paths;
      if Opt.Only_Display_Paths then
         return To_Exit_Status (E_Success);
      end if;
   end if;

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
            "Listing may be incomplete, as there were problems during"
            & " auto-configuration",
            Source_Reference.Create
              (Opt.Tree.Root_Project.Path_Name.Value, 0, 0)));
   end if;

   Opt.Tree.Update_Sources;

   if not GPR2.Build.Actions_Population.Populate_Actions
            (Opt.Tree,
             Opt.Build_Options,
             With_Static_Completion => True,
             Populate_Mains_Only    => False,
             With_Externally_Built  => True)
   then
      return To_Exit_Status (E_Abort);
   end if;

   if Opt.Files.Is_Empty then
      --  In closure mode, if no files are explicitly specified, only mains
      --  are considered for the actions of interest.

      if Opt.Closure_Mode then

         --  Closure mode without specified files nor mains does show nothing

         if Opt.Tree.Root_Project.Has_Mains then
            for Main of Opt.Tree.Root_Project.Mains loop
               declare
                  Act : constant Compile.Object'Class :=
                    File_To_Compile_Action (Main.Source.Value);
               begin
                  if Act.Is_Defined then
                     GPR2.Build.Tree_Db.Action_Sets.Union
                       (Actions_Of_Interest, Compute_Closure (Act));
                  else
                     Opt.Tree.Reporter.Report
                       (GPR2.Message.Create
                          (GPR2.Message.Warning,
                           "Cannot find source or unit for '"
                           & String (Main.Source.Value)
                           & "'"));
                  end if;
               end;
            end loop;
         end if;
      end if;
   else
      for File of Opt.Files loop
         declare
            Act : constant Compile.Object'Class :=
                    File_To_Compile_Action (Filename_Type (File));
         begin
            if not Act.Is_Defined then
               Opt.Tree.Reporter.Report
                 (GPR2.Message.Create
                    (GPR2.Message.Warning,
                     "Cannot find source for '" & File & "'"));
            else
               Actions_Of_Interest.Include (Act.UID);

               if Opt.Closure_Mode then
                  GPR2.Build.Tree_Db.Action_Sets.Union
                    (Actions_Of_Interest, Compute_Closure (Act));
               end if;
            end if;
         end;
      end loop;
   end if;

   if Opt.Closure_Mode or else not Opt.Files.Is_Empty then
      Scope := Units_Of_Interest;
   elsif Opt.All_Projects then
      Scope := All_Projects;
   else
      Scope := Root_Project;
   end if;

   for Action of Opt.Tree.Artifacts_Database.All_Actions loop
      if (Scope = Units_Of_Interest
          and then Actions_Of_Interest.Contains (Action.UID))
        or else
          (((Scope = Root_Project and then Action.View = Opt.Tree.Root_Project)
            or else Scope = All_Projects)
           and then Action in Compile.Object'Class)
      then
         declare
            Act : Compile.Object'Class := Compile.Object'Class (Action);
            --  The dependency parser may update the action.

            Item : Action_Data :=
              (Id => Actions.Action_Id_Holder.To_Holder (Act.UID),
               Dep_Unit_Locs => <>);
         begin
            if Opt.With_Predefined_Units or else Opt.Dependency_Mode then
               for Dep of Dependencies_Wrapper (Act) loop
                  if Dep.Units.Is_Empty then
                     for View of Opt.Tree.Ordered_Views loop
                        declare
                           Src : constant GPR2.Build.Source.Object :=
                             View.Source
                               (GPR2.Path_Name.Simple_Name (Dep.Filename));
                        begin
                           if Src.Is_Defined then
                              if (if View.Is_Runtime
                                  then Opt.With_Predefined_Units
                                  else Opt.Dependency_Mode)
                              then
                                 --  Older ALIs may only provide filename
                                 --  and not unit information. We process
                                 --  these files as no-indexed one for
                                 --  simplicity.
                                 Item.Dep_Unit_Locs.Append
                                   (Compilation_Unit.Unit_Location'
                                      (View, Src.Path_Name, No_Index));
                              end if;
                              exit;
                           end if;
                        end;
                     end loop;
                  else
                     for Part of Dep.Units loop
                        declare
                           Unit : constant Compilation_Unit.Object :=
                             Unit_Name_To_Unit (Part.Name);
                        begin
                           if Unit.Is_Defined
                             and then Unit.Has_Part (Part.Part)
                           then
                              declare
                                 Dep_Loc : constant
                                   Compilation_Unit.Unit_Location :=
                                     Unit.Get (Part.Part);
                              begin
                                 if (if Dep_Loc.View.Is_Runtime
                                     then Opt.With_Predefined_Units
                                     else Opt.Dependency_Mode)
                                 then
                                    Item.Dep_Unit_Locs.Append (Dep_Loc);
                                 end if;
                              end;
                           end if;
                        end;
                     end loop;
                  end if;
               end loop;
            end if;
            Actions_To_Print.Append (Item);
         end;
      end if;
   end loop;

   if not Missing_Dependency_Files.Is_Empty then
      declare
         use Ada.Strings.Unbounded;

         Warning : Unbounded_String := To_Unbounded_String
           ("Listing may be incomplete because the following dependency "
            & "files are missing:");
      begin
         for Path of Missing_Dependency_Files loop
            Append (Warning, ASCII.LF & "   - " & Path.String_Value);
         end loop;

         Append (Warning, ASCII.LF);

         Opt.Tree.Reporter.Report
           (GPR2.Message.Create (GPR2.Message.Warning, To_String (Warning)));
      end;
   end if;

   for Item of Actions_To_Print loop
      declare
         Action : constant Actions.Object'Class :=
           Opt.Tree.Artifacts_Database.Action_Id_To_Reference
             (Actions.Action_Id_Holder.Element (Item.Id));
         Act : Compile.Object'Class := Compile.Object'Class (Action);
      begin
         Act.Load_Signature (Check_Checksums => False);
         Print_Action (Act, Item.Dep_Unit_Locs, Act.Signature);
      end;
   end loop;

   return To_Exit_Status (E_Success);

exception
   when E : GPR2.Options.Usage_Error =>
      Handle_Program_Termination
        (Display_Command_Line_Help => True,
         Force_Exit                => False,
         Message                   => Exception_Message (E));
      return To_Exit_Status (E_Fatal);

   when Project_Error =>
      Handle_Program_Termination
        (Force_Exit => False,
         Message    =>
           '"'
           & String (Opt.Project_File.Simple_Name)
           & """ processing failed");
      return To_Exit_Status (E_Fatal);

   when E_Program_Termination =>
      return To_Exit_Status (E_Fatal);

   when E : others =>
      Handle_Program_Termination
        (Force_Exit => False,
         Exit_Cause => E_Generic,
         Message    => Exception_Information (E));
      return To_Exit_Status (E_Fatal);
end GPRls.Main;
