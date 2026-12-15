--
--  Copyright (C) 2019-2025, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Characters.Handling;
with Ada.Directories;
with Ada.IO_Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Text_IO;

with GNAT.OS_Lib;
with GNAT.Regexp;
with GNAT.String_Split;

with GNATCOLL.Damerau_Levenshtein_Distance;
with GNATCOLL.OS.Constants;
with GNATCOLL.Tribooleans;

with GPR2.Build.ALI_Parser;
pragma Warnings (Off, ".* is not referenced");
with GPR2.Build.Source.Sets;
pragma Warnings (On, ".* is not referenced");
with GPR2.Configuration_Internal;
with GPR2.Project_Parser;
with GPR2.Project.Attribute_Index;
with GPR2.Project.Attribute.Set;
with GPR2.Project.Import.Set;
with GPR2.Project.Registry.Pack;
with GPR2.Tree_Internal.View_Builder;
with GPR2.Source_Reference.Attribute;
with GPR2.Source_Reference.Value;
with GPR2.View_Ids.Set;
with GPR2.View_Ids.Vector;

package body GPR2.Tree_Internal is

   use GNAT;
   use type GPR2.Path_Name.Object;
   use type GNATCOLL.OS.OS_Type;

   package PAI renames Project.Attribute_Index;
   package PRP renames Project.Registry.Pack;
   package IDS renames GPR2.View_Ids;
   function Distance (L, R : String) return Natural renames
     GNATCOLL.Damerau_Levenshtein_Distance;

   Is_Windows_Host : constant Boolean :=
                       GNATCOLL.OS.Constants.OS = GNATCOLL.OS.Windows
                         with Warnings => Off;

   Wildcards       : constant Strings.Maps.Character_Set :=
                       Strings.Maps.To_Set ("?*[]");
   --  Wild chars for filename pattern

   Compiler_Version_Var : constant Name_Type := "Compiler_Version";
   --  Variable used in the runtime project to store the compiler version
   --  used to build this runtime.

   procedure Error
      (Self : in out Object;
       Msg  : String;
       Sloc : Source_Reference.Object'Class);
   --  Append an error to Self.Messages

   procedure Warning
      (Self : in out Object;
       Msg  : String;
       Sloc : Source_Reference.Object'Class);
   --  Append a warning to Self.Messages

   procedure Lint
      (Self : in out Object;
       Msg  : String;
       Sloc : Source_Reference.Object'Class);
   --  Append a lint message to Self.Messages

   procedure Check_Parents
     (Self : in out Object; Views : Project.View.Vector.Object);
   --  Check child project relationships once the graph is complete

   function Register_View
     (Def : in out View_Internal.Data) return Project.View.Object
     with Post => Register_View'Result.Is_Defined;
   --  Register view View_Internal in the Tree and return the View object

   procedure Set_Context
     (Self    : in out Object;
      Changed : access procedure (Project : View.Object) := null);
   --  Update project tree with updated context

   function Recursive_Load
     (Self          : in out Object;
      Root_Project  : Project_Descriptor;
      Context       : Context_Kind;
      Starting_From : View.Object := View.Undefined) return View.Object
     with Pre =>
       (if Starting_From.Is_Defined
        then Starting_From.Qualifier in Aggregate_Kind);
   --  Load a project Filename recursively and returns the corresponding root
   --  view.
   --  Context indicates if project is loaded using the root context or the
   --  root aggregate context.
   --  Starting_From if set is the aggregate or aggregate library starting
   --  point for the parsing.

   function Create_Runtime_View (Self : in out Object) return View.Object
     with Pre => Self.Is_Defined
                 and then Self.Has_Configuration;
   --  Create the runtime view given the configuration project

   procedure Update_Context
     (Context     : in out GPR2.Context.Object;
      Externals   : Containers.External_Name_Set;
      Environment : GPR2.Environment.Object);
   --  For all externals in Externals, if external is not already present in
   --  the context, fetch its value from the environment and insert it into the
   --  context.

   procedure Update_Project_Search_Path_From_Config
     (Self : in out Object;
      Conf : Project.Configuration.Object)
     with Pre => Conf.Is_Defined;
   --  Update project search path with directories relevant to

   procedure Append_Search_Paths
     (Self : in out Object; Dir : GPR2.Path_Name.Object)
     with Pre => Dir.Is_Defined;

   procedure Update_Search_Paths (Self : in out Object);
   --  Update Self.Search_Paths after Prepend, Append & Environment changes

   --------------------------
   -- Ada_Compiler_Version --
   --------------------------

   function Ada_Compiler_Version (Self : Object) return Value_Type is
   begin
      return Self.Runtime.Variable (Compiler_Version_Var).Value.Text;
   end Ada_Compiler_Version;

   --------------------
   -- Append_Message --
   --------------------

   procedure Append_Message
     (Self    : in out Object;
      Message : GPR2.Message.Object) is
   begin
      Self.Messages.Append (Message);
   end Append_Message;

   -------------------------
   -- Append_Search_Paths --
   -------------------------

   procedure Append_Search_Paths
     (Self : in out Object; Dir : GPR2.Path_Name.Object) is
   begin
      Self.Search_Paths.Appended.Append (Dir);
      Self.Update_Search_Paths;
   end Append_Search_Paths;

   ------------------------
   -- Artifacts_Database --
   ------------------------

   function Artifacts_Database
     (Self : Object) return Build.Tree_Db.Object_Access is
   begin
      if Self.Tree_Db.Is_Defined then
         return Self.Tree_Db.Ref;
      else
         return null;
      end if;
   end Artifacts_Database;

   --------------------
   -- Artifacts_Dir --
   --------------------

   function Artifacts_Dir (Self : Object) return Path_Name.Object is
   begin
      --  Object_Directory has a precondition to prevent its use when the view
      --  don't expect one (aggregate, abstract). But Apply_Root_And_Subdirs
      --  doesn't, and object_directory will default to Project_Dir in such
      --  case.

      if Self.Root_Project.Kind in With_Object_Dir_Kind then
         return Self.Root_Project.Object_Directory;
      else
         return Self.Root_Project.Apply_Root_And_Subdirs (PRA.Object_Dir);
      end if;
   end Artifacts_Dir;

   -------------------
   -- Check_Parents --
   -------------------

   procedure Check_Parents
     (Self : in out Object; Views : Project.View.Vector.Object)
   is
      Parent : Project.View.Object;
   begin
      for V of Views loop
         declare
            P_Name : constant Optional_Name_Type := Parent_Name (V.Name);
            Data   : constant View_Internal.Const_Ref :=
                       View_Internal.Get_RO (V);
            Sloc   : constant Source_Reference.Object :=
                       Data.Trees.Project.Name_Source_Reference;
         begin
            if P_Name /= No_Name and then not V.Check_Parent (Parent) then
               Self.Error
                 ("project """ & String (V.Name)
                  & """ does not import or extend project """
                  & String (P_Name) & '"',
                  (if Sloc.Is_Defined then Sloc
                   else Source_Reference.Create (V.Path_Name.Value, 0, 0)));
            end if;
         end;
      end loop;
   end Check_Parents;

   -------------------
   -- Clear_Sources --
   -------------------

   procedure Clear_Sources (Self : Object) is
   begin
      Self.Self.Tree_Db.Unload (Complete => False);
   end Clear_Sources;

   -------------------
   -- Configuration --
   -------------------

   function Configuration (Self : Object) return PC.Object is
   begin
      return Self.Conf;
   end Configuration;

   ------------------------
   -- Constant_Reference --
   ------------------------

   function Constant_Reference
     (Self     : aliased Object;
      Position : Cursor) return View.Object  is
   begin
      return Project_View_Store.Element (Position.Current);
   end Constant_Reference;

   -------------
   -- Context --
   -------------

   function Context (Self : Object) return GPR2.Context.Object is
   begin
      return Self.Root.Context;
   end Context;

   -------------------------
   -- Create_Runtime_View --
   -------------------------

   function Create_Runtime_View (Self : in out Object) return View.Object is
      CV       : constant View.Object := Self.Conf.Corresponding_View;
      RTS_View : View_Builder.Object;
      Attr     : Attribute.Object;
      RTD      : Path_Name.Object;

   begin
      --  Check runtime path

      Attr := CV.Attribute (Name  => PRA.Runtime_Dir,
                           Index => Attribute_Index.Create (Ada_Language));

      if Attr.Is_Defined and then Attr.Value.Text /= "" then
         --  Runtime_Dir (Ada) exists, this is used to compute the Source_Dirs
         --  and Object_Dir for the Runtime project view.

         RTD := Path_Name.Create_Directory (Filename_Type (Attr.Value.Text));

         if not RTD.Exists then
            Self.Error
              ("runtime directory """ & Attr.Value.Text & """ does not exist",
               Attr);
            return Project.View.Undefined;

         elsif not Configuration_Internal.Check_Runtime_Dir (RTD) then
            Self.Error
              ("invalid runtime directory """ & Attr.Value.Text & """", Attr);
            return Project.View.Undefined;
         end if;

         RTS_View := View_Builder.Create
           (Project_Dir => RTD,
            Name        => "runtime",
            Qualifier   => K_Standard);
         RTS_View.Data.Unique_Id := View_Ids.Runtime_View_Id;
         RTS_View.Data.Tree      := Self.Self;

         declare
            Dirs : Containers.Value_List;

            procedure Add_If_Exists (Dir_Name : Path_Name.Object);
            --  Add directory name into Dirs if it exists

            -------------------
            -- Add_If_Exists --
            -------------------

            procedure Add_If_Exists (Dir_Name : Path_Name.Object) is
            begin
               if Dir_Name.Exists then
                  Dirs.Append (Dir_Name.String_Value);
               end if;
            end Add_If_Exists;

            Ada_Source_Path : constant Path_Name.Object :=
                                RTD.Compose
                                  ("ada_source_path",
                                   Directory => False);

            use Ada.Text_IO;

            File : File_Type;

         begin
            if Ada_Source_Path.Exists then
               Open (File, Text_IO.In_File, Ada_Source_Path.String_Value);

               while not End_Of_File (File) loop
                  declare
                     Line : constant String := Get_Line (File);
                  begin
                     if Line /= "" then
                        if OS_Lib.Is_Absolute_Path (Line) then
                           Add_If_Exists
                             (Path_Name.Create_Directory
                                (Filename_Type (Line)));
                        else
                           Add_If_Exists
                             (RTD.Compose
                                (Filename_Type (Line), Directory => True));
                        end if;
                     end if;
                  end;
               end loop;

               Close (File);

            else
               Add_If_Exists (RTD.Compose ("adainclude", Directory => True));
            end if;

            RTS_View.Set_Attribute (PRA.Source_Dirs, Dirs);
         end;

         RTS_View.Set_Attribute
           (PRA.Object_Dir, RTD.Compose ("adalib", True).String_Value);

         --  Retrieve the compiler version from system.ali

         declare
            System_Ali : constant Path_Name.Object :=
                           RTD.Compose ("adalib", True).Compose ("system.ali");
         begin
            if System_Ali.Exists then
               RTS_View.Set_Variable
                 (Compiler_Version_Var,
                  GPR2.Build.ALI_Parser.Version (System_Ali));
            end if;
         end;

         --  The only language supported is Ada

         RTS_View.Set_Attribute (PRA.Languages, "ada");

         --  The runtime is externally built

         RTS_View.Set_Attribute (PRA.Externally_Built, "true");

         --  Exclude memtrack.adb from the runtime as it's a duplicate unit
         --  of System.Memory

         RTS_View.Set_Attribute (PRA.Excluded_Source_Files, "memtrack.adb");

         return Register_View (RTS_View.Data);
      else
         return Project.View.Undefined;
      end if;
   end Create_Runtime_View;

   -------------
   -- Element --
   -------------

   function Element (Position : Cursor) return View.Object is
   begin
      return Project_View_Store.Element (Position.Current);
   end Element;

   -----------
   -- Error --
   -----------

   procedure Error
     (Self : in out Object;
      Msg  : String;
      Sloc : Source_Reference.Object'Class) is
   begin
      Self.Messages.Append
        (Message.Create (Message.Critical_Error, Msg, Sloc));
   end Error;

   ------------------
   -- Find_Project --
   ------------------

   function Find_Project
     (Self       : Object;
      Base_Name  : Simple_Name) return Path_Name.Object
   is
      use GNATCOLL.Tribooleans;
      GPR_Name : constant Simple_Name :=
                   Project.Ensure_Extension (Base_Name);

   begin
      for V in Self.Iterate
        (Status => (Project.S_Externally_Built => Indeterminate))
      loop
         declare
            View : constant Project.View.Object := Element (V);
         begin
            if View.Path_Name.Simple_Name = GPR_Name then
               return View.Path_Name;
            end if;
         end;
      end loop;

      return Path_Name.Undefined;
   end Find_Project;

   -----------
   -- First --
   -----------

   overriding function First (Iter : Iterator) return Cursor is
   begin
      if Iter.Views.Is_Empty then
         return No_Element;
      else
         return (Current => Iter.Views.First,
                 Tree    => Iter.Tree);
      end if;
   end First;

   --------------
   -- Get_View --
   --------------

   function Get_View
     (Self : Tree_Internal.Object;
      Id   : IDS.View_Id) return Project.View.Object
   is
      CV : constant Id_Maps.Cursor := Self.View_Ids.Find (Id);
   begin
      if Id_Maps.Has_Element (CV) then
         return Id_Maps.Element (CV);
      else
         return Project.View.Undefined;
      end if;
   end Get_View;

   ------------------------------
   -- Has_Ada_Compiler_Version --
   ------------------------------

   function Has_Ada_Compiler_Version (Self : Object) return Boolean is
   begin
      return Self.Runtime.Is_Defined
        and then Self.Runtime.Has_Variables (Compiler_Version_Var);
   end Has_Ada_Compiler_Version;

   -----------------------
   -- Has_Configuration --
   -----------------------

   function Has_Configuration (Self : Object) return Boolean is
   begin
      return Self.Conf.Is_Defined;
   end Has_Configuration;

   -----------------
   -- Has_Context --
   -----------------

   function Has_Context (Self : Object) return Boolean is
   begin
      return not Self.Root.Context.Is_Empty;
   end Has_Context;

   -----------------
   -- Has_Element --
   -----------------

   function Has_Element (Position : Cursor) return Boolean is
   begin
      return Project_View_Store.Has_Element (Position.Current);
   end Has_Element;

   -------------------------
   -- Has_Runtime_Project --
   -------------------------

   function Has_Runtime_Project (Self : Object) return Boolean is
   begin
      return Self.Runtime.Is_Defined;
   end Has_Runtime_Project;

   ---------------------
   -- Has_Src_Subdirs --
   ---------------------

   function Has_Src_Subdirs (Self : Object) return Boolean is
   begin
      return Self.Src_Subdirs /= Null_Unbounded_String;
   end Has_Src_Subdirs;

   -----------------
   -- Instance_Of --
   -----------------

   function Instance_Of
     (Self        : Object;
      Instance_Id : GPR2.View_Ids.View_Id) return View.Object is
   begin
      return Self.View_Ids.Element (Instance_Id);
   end Instance_Of;

   -------------
   -- Is_Root --
   -------------

   function Is_Root (Position : Cursor) return Boolean is
      V : constant View.Object := Element (Position);
   begin
      return Position.Tree.Root = V;
   end Is_Root;

   -------------
   -- Iterate --
   -------------

   function Iterate
     (Self   : Object;
      Kind   : Iterator_Control := Default_Iterator;
      Filter : Filter_Control   := Default_Filter;
      Status : Status_Control   := Default_Status)
      return Project_Iterator.Forward_Iterator'Class
   is
      Iter  : Iterator;
      --  The returned object

      Seen  : GPR2.Project.View.Set.Object;
      --  Keep track of already seen projects. Better than using the P vector
      --  which is not efficient when checking if an element exists.

      P_Set : GPR2.Project.View.Set.Object;
      --  Set of projects for the iterator which is returned in the Cursor and
      --  fill by the recursive procedure For_Project and For_Imports. P_Set is
      --  used to have a fast check on views already in Projects.

      procedure Append (View : Project.View.Object)
        with Post => P_Set.Contains (View);
      --  Append into P if not already seen and View matches the filter

      procedure For_Project (View : Project.View.Object);
      --  Handle project node

      procedure For_Imports (View : Project.View.Object);
      --  Handle import nodes

      procedure For_Aggregated (View : Project.View.Object);
      --  Handle aggregated nodes

      ------------
      -- Append --
      ------------

      procedure Append (View : Project.View.Object) is
         use GNATCOLL.Tribooleans;
      begin
         if not P_Set.Contains (View) then
            if Equal
              (Status (S_Externally_Built),
               View.Is_Externally_Built) in True | Indeterminate
            then
               declare
                  Qualifier : constant Project_Kind := View.Kind;
               begin
                  --  Check if it corresponds to the current filter
                  if (Qualifier = K_Library and then Filter (F_Library))
                    or else
                     (Qualifier = K_Standard and then Filter (F_Standard))
                    or else
                     (Qualifier = K_Abstract and then Filter (F_Abstract))
                    or else
                     (Qualifier = K_Aggregate and then Filter (F_Aggregate))
                    or else
                     (Qualifier = K_Aggregate_Library
                      and then Filter (F_Aggregate_Library))
                  then
                     Iter.Views.Append (View);
                  end if;
               end;
            end if;

            P_Set.Insert (View);
         end if;
      end Append;

      --------------------
      -- For_Aggregated --
      --------------------

      procedure For_Aggregated (View : Project.View.Object) is
      begin
         if View.Kind in Aggregate_Kind then
            for A of View_Internal.Get_RO (View).Aggregated loop
               if Kind (I_Recursive) then
                  For_Project (A);
               else
                  Append (A);
               end if;
            end loop;
         end if;
      end For_Aggregated;

      -----------------
      -- For_Imports --
      -----------------

      procedure For_Imports (View : Project.View.Object) is
      begin
         for I of View_Internal.Get_RO (View).Imports loop
            if Kind (I_Recursive) then
               For_Project (I);
            else
               Append (I);
            end if;
         end loop;

         for I of View_Internal.Get_RO (View).Limited_Imports loop
            if Kind (I_Recursive) then
               For_Project (I);
            else
               Append (I);
            end if;
         end loop;
      end For_Imports;

      -----------------
      -- For_Project --
      -----------------

      procedure For_Project (View : Project.View.Object) is
         Position : Project.View.Set.Set.Cursor;
         Inserted : Boolean;
      begin
         Seen.Insert (View, Position, Inserted);

         if Inserted then
            --  Handle imports

            if Kind (I_Imported) or else Kind (I_Recursive) then
               For_Imports (View);

               if View_Internal.Get_RO (View).Has_Runtime_Dependency then
                  if Kind (I_Recursive) then
                     For_Project (Self.Runtime_Project);
                  else
                     Append (Self.Runtime_Project);
                  end if;
               end if;
            end if;

            --  Handle extended if any

            if Kind (I_Extended) then
               declare
                  Data : constant View_Internal.Const_Ref :=
                           View_Internal.Get_RO (View);
               begin
                  if Data.Extended_Root.Is_Defined then
                     if Kind (I_Recursive) then
                        For_Project (Data.Extended_Root);
                     else
                        Append (Data.Extended_Root);
                     end if;
                  end if;
               end;
            end if;

            --  The project itself

            Append (View);

            --  Now if View is an aggregate or aggregate library project we
            --  need to run through all aggregated projects.

            if Kind (I_Aggregated) then
               For_Aggregated (View);
            end if;
         end if;
      end For_Project;

   begin
      Iter := (Project_View_Store.Empty, Self.Self);
      For_Project (Self.Root);

      if Self.Has_Configuration and then Kind (I_Configuration) then
         For_Project (Self.Configuration.Corresponding_View);
      end if;

      return Iter;
   end Iterate;

   ----------
   -- Lint --
   ----------

   procedure Lint
     (Self : in out Object;
      Msg  : String;
      Sloc : Source_Reference.Object'Class) is
   begin
      Self.Messages.Append (Message.Create (Message.Lint, Msg, Sloc));
   end Lint;

   ----------
   -- Load --
   ----------

   procedure Load
     (Self             : in out Object;
      Root_Project     : Project_Descriptor;
      Context          : GPR2.Context.Object;
      With_Runtime     : Boolean                   := False;
      Config           : PC.Object                 := PC.Undefined;
      Build_Path       : Path_Name.Object          := Path_Name.Undefined;
      Root_Path        : Path_Name.Object          := Path_Name.Undefined;
      Subdirs          : Optional_Name_Type        := No_Name;
      Src_Subdirs      : Optional_Name_Type        := No_Name;
      Check_Shared_Lib : Boolean                   := True;
      Implicit_With    : GPR2.Path_Name.Set.Object :=
                           GPR2.Path_Name.Set.Empty_Set;
      Resolve_Links    : Boolean                   := False;
      Pre_Conf_Mode    : Boolean                   := False;
      File_Reader      : GPR2.File_Readers.File_Reader_Reference :=
                           GPR2.File_Readers.No_File_Reader_Reference;
      Environment      : GPR2.Environment.Object :=
                           GPR2.Environment.Process_Environment)
   is
      Gpr_Path     : Path_Name.Object;
      Root_Context : GPR2.Context.Object := Context;
      Def          : View_Internal.Ref;

   begin
      Self.Self := Self'Unchecked_Access;
      Self.With_Runtime := With_Runtime;

      Self.Set_Environment (Environment);

      --  Let ada or gpr parser use this reader

      Self.File_Reader_Ref := File_Reader;

      --  If re-loading, invalidate the views cache

      for V of Self.Views_Set loop
         View_Internal.Get (V).Clear_Cache;
      end loop;

      --  First record and parse the configuration object, this is needed as
      --  used to check the target in Set_Project_Search_Paths above.

      if Config.Is_Defined then
         --  Set Tree for this config project

         Self.Conf := Config;

         if Self.Conf.Log_Messages.Has_Error then
            raise Project_Error with "configuration project has errors";
         end if;

         if Config.Has_Externals then
            declare
               External_Names : Containers.External_Name_Set;
            begin
               for C in
                 View_Internal.Configuration_Externals (Config).Iterate
               loop
                  External_Names.Include
                    (Project_Parser.Externals_Map_Package.Key (C));
               end loop;

               Update_Context (Root_Context, External_Names, Environment);
            end;
         end if;

         View_Internal.Bind_Configuration_To_Tree (Self.Conf, Self.Self);

         declare
            C_View : constant GPR2.Project.View.Object :=
                       Self.Conf.Corresponding_View;
            P_Data : constant View_Internal.Ref :=
                       View_Internal.Get_RW (C_View);
         begin
            --  Set and record the tree now, needed for the parsing

            P_Data.Tree := Self.Self;
            P_Data.Is_Root := True;

            --  Parse the configuration project, no need for full/complex
            --  parsing as a configuration project is a simple project no
            --  with clauses.

            GPR2.Project_Parser.Process
              (P_Data.Trees.Project,
               Self,
               Root_Context,
               C_View,
               Ext_Conf_Mode => True);

            if Self.Conf.Is_Defined then
               Update_Project_Search_Path_From_Config
                 (Self, Self.Conf);
            end if;

            pragma Assert
              (P_Data.Kind = K_Configuration,
               "expected K_Configuration, found : " & P_Data.Kind'Img);
         end;
      end if;

      if Self.Has_Configuration
        and then With_Runtime
        and then not Self.Runtime.Is_Defined
      then
         --  Create the runtime view
         Self.Runtime := Self.Create_Runtime_View;

         if Self.Runtime.Is_Defined then
            Self.View_DAG.Add_Vertex (View_Ids.Runtime_View_Id);
         end if;
      end if;

      Self.Build_Path       := Build_Path;
      Self.Root_Path        := Root_Path;
      Self.Subdirs          := To_Unbounded_String (String (Subdirs));
      Self.Src_Subdirs      := To_Unbounded_String (String (Src_Subdirs));
      Self.Check_Shared_Lib := Check_Shared_Lib;
      Self.Implicit_With    := Implicit_With;
      Self.Resolve_Links    := Resolve_Links;
      Self.Pre_Conf_Mode    := Pre_Conf_Mode;

      if Root_Project.Kind = Project_Definition then
         Gpr_Path := Root_Project.Data.Trees.Project.Path_Name;

      elsif Root_Project.Path.Has_Dir_Name then
         Gpr_Path := Root_Project.Path;

      else
         --  If project directory still not defined, search it in full set
         --  of search paths.

         Gpr_Path := Create
           (Root_Project.Path.Name,
            Resolve_Links,
            Self.Search_Paths.All_Paths);
      end if;

      --  Add full project path in the message log

      Self.Messages.Append
        (Message.Create
           (Message.Hint,
            "Parsing """ & Gpr_Path.String_Value & """",
            Source_Reference.Create (Gpr_Path.Value, 0, 0)));

      --  Add all search paths into the message log

      declare
         Search_Paths : Unbounded_String;
      begin
         for P of Self.Search_Paths.All_Paths loop
            Append
              (Search_Paths, GNAT.OS_Lib.Path_Separator & P.String_Value);
         end loop;

         --  Remove first path separator

         Delete (Search_Paths, 1, 1);

         Self.Messages.Append
           (Message.Create
              (Message.Hint,
               "project search path: " & To_String (Search_Paths),
               Source_Reference.Create (Gpr_Path.Value, 0, 0)));
      end;

      Self.Root := Recursive_Load
        (Self,
         Root_Project => (if Root_Project.Kind = Project_Definition
                          then Root_Project
                          else (Project_Path, Gpr_Path)),
         Context      => Root);

      --  Do nothing more if there are errors during the parsing

      if not Self.Messages.Has_Critical_Error then
         --  Add to root view's externals, configuration project externals

         Def := View_Internal.Get (Self.Root);

         if Config.Is_Defined and then Config.Has_Externals then
            for C in
              View_Internal.Configuration_Externals (Config).Iterate
            loop
               Def.Externals.Include
                 (Project_Parser.Externals_Map_Package.Key (C));
            end loop;
         end if;

         for V_Data of Self.Views_Set loop
            --  Compute the external dependencies for the views. This
            --  is the set of external used in the project and in all
            --  imported/extended project.

            for E of View_Internal.Get_RO (V_Data).Externals loop
               --  Note that if we have an aggregate project, then
               --  we are not dependent on the external if it is
               --  statically redefined in the aggregate project. But
               --  at this point we have not yet parsed the project.
               --
               --  The externals will be removed in Set_Context when
               --  the parsing is done.

               Def.Externals.Include (E);
            end loop;
         end loop;

         if Config.Is_Defined and then Config.Has_Externals
           and then Self.Root.Kind in Aggregate_Kind
         then
            declare
               External_Names : Containers.External_Name_Set;

            begin
               for C in
                 View_Internal.Configuration_Externals (Config).Iterate
               loop
                  External_Names.Include
                    (Project_Parser.Externals_Map_Package.Key (C));
               end loop;

               Update_Context
                  (Self.Context (Aggregate), External_Names, Environment);
            end;
         end if;

         Set_Context (Self, Context);

         if not Self.Pre_Conf_Mode then
            --  We only need those checks if we are not in pre-configuration
            --  stage, otherwise we might have errors if a project references
            --  corresponding attributes from a not yet found project and their
            --  values default to empty ones.
            View_Internal.Check_Library_Dirs (Self);
            View_Internal.Check_Package_Naming (Self);
            View_Internal.Check_Excluded_Source_Dirs (Self);

            --  Check that we don't have for the same subtree both extended
            --  and regularly withed views
            for NS of Self.Namespace_Root_Projects loop
               declare
                  Non_Extended : GPR2.Containers.Filename_Set;
               begin
                  for V of NS.Closure
                             (True, False, True, Use_Cache => False)
                  loop
                     Non_Extended.Include (V.Path_Name.Value);
                  end loop;

                  for V of NS.Closure
                             (True, True, True, Use_Cache => False)
                  loop
                     if V.Is_Extended
                       and then V.Kind /= K_Abstract
                       and then Non_Extended.Contains (V.Path_Name.Value)
                     then
                        Self.Messages.Append
                          (Message.Create
                             (Message.Critical_Error,
                              "cannot extend an already imported project file",
                              Source_Reference.Create
                                (V.Extending.Path_Name.Value, 0, 0)));
                     end if;
                  end loop;
               end;
            end loop;

            --  Check that Required_Toolchain_Version is respected

            if Self.Has_Configuration then
               for L of Self.Root_Project.Language_Ids loop
                  declare
                     function Filter_GNAT
                       (A : GPR2.Project.Attribute.Object) return String;

                     ------------------------
                     -- Filter_GNAT_Prefix --
                     ------------------------

                     function Filter_GNAT
                       (A : GPR2.Project.Attribute.Object) return String
                     is
                        Val : constant Value_Type := A.Value.Text;
                     begin
                        if GNATCOLL.Utils.Starts_With (Val, "GNAT ") then
                           return Val (Val'First + 5 .. Val'Last);
                        else
                           return Val;
                        end if;
                     end Filter_GNAT;

                     Conf : constant GPR2.Project.View.Object :=
                              Self.Configuration.Corresponding_View;
                     L_Idx : constant PAI.Object := PAI.Create (L);
                     Required : constant Project.Attribute.Object :=
                                  Self.Root_Project.Attribute
                                    (PRA.Required_Toolchain_Version, L_Idx);
                     Actual   : constant Project.Attribute.Object :=
                                  Conf.Attribute
                                    (PRA.Toolchain_Version, L_Idx);
                  begin

                     if Required.Is_Defined then
                        if not Actual.Is_Defined then
                           Self.Messages.Append
                             (GPR2.Message.Create
                                (GPR2.Message.Critical_Error,
                                 "toolchain version for language " & Image (L)
                                 & " differs from the required one """
                                 & Filter_GNAT (Required) & '"',
                                 Required));

                        elsif Filter_GNAT (Actual) /= Filter_GNAT (Required)
                        then
                           Self.Messages.Append
                             (GPR2.Message.Create
                                (GPR2.Message.Critical_Error,
                                 "toolchain version """
                                 & Filter_GNAT (Actual)
                                 & """ for language " & Image (L)
                                 & " differs from the required one """
                                 & Filter_GNAT (Required) & '"',
                                 Required));
                        end if;
                     end if;
                  end;
               end loop;
            end if;
         end if;
      end if;

      if not Self.Messages.Has_Critical_Error then
         --  Tree is now fully loaded, we can create the artifacts database
         --  object.
         Init_Tree_Database (Self.Tree_Db, Self);

      elsif not Self.Pre_Conf_Mode then
         raise Project_Error
           with Gpr_Path.String_Value
                & ": fatal error, cannot load the project tree";
      end if;
   end Load;


   -------------------
   -- Load_Autoconf --
   -------------------

   procedure Load_Autoconf
     (Self              : in out Object;
      Root_Project      : Project_Descriptor;
      Context           : GPR2.Context.Object;
      With_Runtime      : Boolean                   := False;
      Build_Path        : Path_Name.Object          := Path_Name.Undefined;
      Root_Path         : Path_Name.Object          := Path_Name.Undefined;
      Subdirs           : Optional_Name_Type        := No_Name;
      Src_Subdirs       : Optional_Name_Type        := No_Name;
      Check_Shared_Lib  : Boolean                   := True;
      Implicit_With     : GPR2.Path_Name.Set.Object :=
                            GPR2.Path_Name.Set.Empty_Set;
      Resolve_Links     : Boolean                   := False;
      Target            : Optional_Name_Type        := No_Name;
      Language_Runtimes : Containers.Lang_Value_Map :=
                            Containers.Lang_Value_Maps.Empty_Map;
      Base              : GPR2.KB.Object            := GPR2.KB.Undefined;
      Config_Project    : GPR2.Path_Name.Object     :=
                            GPR2.Path_Name.Undefined;
      File_Reader       : GPR2.File_Readers.File_Reader_Reference :=
                            GPR2.File_Readers.No_File_Reader_Reference;
      Environment       : GPR2.Environment.Object :=
                            GPR2.Environment.Process_Environment)
   is separate;

   ------------------------
   -- Load_Configuration --
   ------------------------

   procedure Load_Configuration
     (Self     : in out Object;
      Filename : Path_Name.Object) is
   begin
      pragma Assert (Self.Self = Self'Unrestricted_Access);

      Self.Conf := PC.Load (Filename);
      View_Internal.Bind_Configuration_To_Tree (Self.Conf, Self.Self);

      if not Self.Conf.Log_Messages.Has_Critical_Error
        and then not Self.Messages.Has_Critical_Error
      then
         Set_Context (Self);
      end if;
   end Load_Configuration;

   ------------------
   -- Log_Messages --
   ------------------

   function Log_Messages (Self : Object) return not null access Log.Object is
   begin
      return Self.Self.Messages'Access;
   end Log_Messages;

   -----------------------------
   -- Namespace_Root_Projects --
   -----------------------------

   function Namespace_Root_Projects (Self : Object) return View.Set.Object is
   begin
      return Result : View.Set.Object do
         if Self.Root.Kind = K_Aggregate then
            for V of Self.Root.Aggregated loop
               Result.Insert (V);
            end loop;

         else
            Result.Insert (Self.Root);
         end if;
      end return;
   end Namespace_Root_Projects;

   ----------
   -- Next --
   ----------

   overriding function Next
     (Iter : Iterator; Position : Cursor) return Cursor is
   begin
      return (Current => Project_View_Store.Next (Position.Current),
              Tree    => Position.Tree);
   end Next;

   -------------------
   -- Ordered_Views --
   -------------------

   function Ordered_Views (Self : Object) return View.Vector.Object is
      use GPR2.View_Ids.DAGs;

      Result : View.Vector.Object;

   begin
      for Id of Self.View_DAG.Topological_Sort loop
         Result.Append (Self.Instance_Of (Id));
      end loop;

      return Result;
   end Ordered_Views;

   --------------------------
   -- Project_Search_Paths --
   --------------------------

   function Project_Search_Paths (Self : Object) return Path_Name.Set.Object is
   begin
      return Self.Search_Paths.All_Paths;
   end Project_Search_Paths;

   --------------------
   -- Recursive_Load --
   --------------------

   function Recursive_Load
     (Self          : in out Object;
      Root_Project  : Project_Descriptor;
      Context       : Context_Kind;
      Starting_From : View.Object := View.Undefined) return View.Object
   is

      type Relation_Status is
        (Root,            --  Root project
         Extended,        --  Extended project
         Aggregated,      --  In an aggregate project
         Simple);         --  Import, Limited import or aggregate library

      P_Names     : Containers.Name_Value_Map;
      --  Used to check for duplicate project names possibly in
      --  different (inconsistent naming) filenames.

      Loaded_Views : Project.View.Vector.Object;
      --  Views whose relationships must be checked after recursive loading

      Search_Paths : Path_Name.Set.Object := Self.Search_Paths.All_Paths;
      --  Search path to be complemented later with values from the
      --  Project_Path attribute.

      Project_Path_Attr : Attribute.Object;

      Project_Path_Attr_Search_Paths : Path_Name.Set.Object;
      --  Use to display the origin of each search path when a project file
      --  is not found.

      function Load (Filename : Path_Name.Object) return View_Internal.Data;
      --  Returns the Data View_Internal for the given project

      function Internal
        (Project     : Project_Descriptor;
         Aggregate   : View.Object;
         Status      : Relation_Status;
         Parent      : View.Object;
         Extends_Ctx : View.Vector.Object) return View.Object;
      --  Internal function doing the actual load of the tree.
      --  Project:   the project to load
      --  Aggregate: if defines, is set to the aggregate project that includes
      --             "Filename".
      --  Status:    denotes the context of the load.
      --             "root": the root project is being loaded.
      --             "extended": the current project is extending "Filename"
      --             "aggregated": the current project is aggregating
      --                "filename". It can be either an aggregate project or
      --                an aggregate library project.
      --             "simple": a regular import.
      --  Parent:    the loading project.
      --  Extends_Ctx: In case the project is loaded in a subtree of an
      --               extends all, the extending project is .

      function Is_Limited
         (View         : GPR2.Project.View.Object;
          Import_Path  : Path_Name.Object) return Boolean;
      --  Returns True if the Import_Path is a limited with in View

      procedure Propagate_Aggregate
        (View : in out GPR2.Project.View.Object;
         Root : GPR2.View_Ids.View_Id) with Inline;
      --  Make sure that all views in the subtree of View reference the
      --  namespace root project "Root".
      --
      --  This is also needed if a subproject is withed from several subtrees
      --  of the aggregate.

      --------------
      -- Internal --
      --------------

      function Internal
        (Project     : Project_Descriptor;
         Aggregate   : View.Object;
         Status      : Relation_Status;
         Parent      : View.Object;
         Extends_Ctx : View.Vector.Object) return View.Object
      is
         Extending : constant IDS.View_Id :=
                       (if Status = Extended then Parent.Id
                        elsif not Extends_Ctx.Is_Empty
                        then Extends_Ctx.First_Element.Id
                        else View_Ids.Undefined);
         --  A project can be extended either explicitly (Status is then
         --  Extended and the parent points to the extending project), or
         --  implicitly (withed unit of the extending project replaces withed
         --  using of the extended project, creating an implicit extension).
         --  In this case Extends_Ctx is not empty.

         Filename  : constant GPR2.Path_Name.Object :=
                       (if Project.Kind = Project_Definition
                        then Project.Data.Trees.Project.Path_Name
                        else Project.Path);
         Id        : constant IDS.View_Id :=
                       IDS.Create
                         (Project_File => Filename,
                          Context      => Context,
                          Extending    => Extending);
         View      : GPR2.Project.View.Object := Self.Get_View (Id);

      begin
         --  If the view is already defined just return it

         if not View.Is_Defined then
            declare
               Data : View_Internal.Data :=
                        (if Project.Kind = Project_Definition
                         then Project.Data
                         else Load (Filename));
            begin
               --  If there are parsing errors, do not go further

               if Self.Messages.Has_Critical_Error then
                  return View;
               end if;

               --  Compute directory used as project file directory
               --  This is influenced by the Project_Dir parameters used on
               --  load to simulate that a project is in another location.

               Data.Path := Path_Name.Create_Directory (Filename.Dir_Name);

               --  If parent view is an extending project keep track of the
               --  relationship.

               if Status = Extended then
                  Data.Extending := View_Internal.Weak (Parent);

               elsif not Extends_Ctx.Is_Empty then
                  Data.Extending :=
                    View_Internal.Weak (Extends_Ctx.First_Element);
               end if;

               --  Update context associated with the the list of externals
               --  defined in that project file.

               Update_Context
                 (Self.Context (Context), Data.Externals, Self.Environment);

               --  At this stage even if not complete we can create the view
               --  and register it so that we can have references to it.

               Data.Tree      := Self.Self;
               Data.Context   := Context;
               Data.Is_Root   := Status = Root;
               Data.Unique_Id := Id;

               View := Register_View (Data);

               --  Check if we already have a project recorded with the same
               --  name. Issue an error if it is on a different filename.

               declare
                  Full_Name : constant String :=
                                OS_Lib.Normalize_Pathname
                                  (View.Path_Name.String_Value);
               begin
                  if P_Names.Contains (View.Name) then
                     if P_Names (View.Name) /= Full_Name then
                        Self.Messages.Append
                          (GPR2.Message.Create
                             (Level   => Message.Critical_Error,
                              Message => "duplicate project name """
                                          & String (View.Name) & """ in """
                                          & P_Names (View.Name)
                                          & """",
                              Sloc    => Source_Reference.Create
                                           (Filename_Type (Full_Name), 1, 1)));
                     end if;

                  else
                     P_Names.Insert (View.Name, Full_Name);
                  end if;
               end;
            end;

            declare
               Data            : constant View_Internal.Ref :=
                                   View_Internal.Get_RW (View);
               New_Extends_Ctx : GPR2.Project.View.Vector.Object :=
                                   Extends_Ctx;
               --  Extends all context for the extended project if any

            begin
               --  Set the root view(s), so the view that is at the top level
               --  of a standalone hierarchy (so either the root project,
               --  or the top-level aggregated projects.
               --
               --  Note that in case of aggregated projects, a view can have
               --  several root views.

               if not Parent.Is_Defined
                 or else View.Kind = K_Aggregate
                 or else Parent.Kind = K_Aggregate
               then
                  --  This is the root project or an aggregated project. This
                  --  creates a new namespace (i.e. root in the subtree)

                  Data.Root_Views.Include (View.Id);

               else
                  Data.Root_Views :=
                    View_Internal.Get_RO (Parent).Root_Views;

                  if Parent.Kind = K_Aggregate_Library
                    and then Status = Aggregated
                  then
                     if not Parent.Is_Aggregated_In_Library then
                        Data.Agg_Libraries.Include (Parent.Id);
                     else
                        for V of Parent.Aggregated_By loop
                           Data.Agg_Libraries.Include (V.Id);
                        end loop;
                     end if;
                  end if;
               end if;

               --  Update the extends all view

               if not Extends_Ctx.Is_Empty then
                  declare
                     --  We need to add the current view to the extended
                     --  property of the extends all view. To this end, we
                     --  use a local variable that will allow us to write
                     --  its definition
                     Temp_View : GPR2.Project.View.Object :=
                                   Extends_Ctx.First_Element;
                  begin
                     View_Internal.Get_RW (Temp_View).Extended.Include (View);
                  end;
               end if;

               --  Load all imported projects

               if Status = Extended then
                  --  Temporarily add the parent to the list of
                  --  extending projects so that we can simply loop over
                  --  those to gather all the imports of extending projects

                  New_Extends_Ctx.Prepend (Parent);
               end if;

               for Prj of Data.Trees.Imports loop
                  declare
                     Imported_View : GPR2.Project.View.Object;
                     Limited_With  : Boolean := False;

                  begin
                     --  Look for the list of imported projects from the
                     --  extending project to see if we need to substitute
                     --  regular imports with their extended view.

                     Extends_Loop : for Ext of New_Extends_Ctx loop
                        Import_Loop : for Imp of Ext.Imports loop
                           if Imp.Is_Extending
                             and then
                               Imp.Extended_Root.Path_Name = Prj.Path_Name
                           then
                              Imported_View := Imp;
                              exit Extends_Loop;
                           end if;
                        end loop Import_Loop;
                     end loop Extends_Loop;

                     if not Imported_View.Is_Defined then
                        Imported_View :=
                          Internal
                            ((Project_Path, Prj.Path_Name),
                             Aggregate   => GPR2.Project.View.Undefined,
                             Status      => Simple,
                             Parent      => View,
                             Extends_Ctx => Extends_Ctx);

                        if not Imported_View.Is_Defined then
                           --  Some issue happened

                           pragma Assert (Self.Messages.Has_Error);

                           return GPR2.Project.View.Undefined;
                        end if;

                        --  limited with and with are tracked separately due
                        --  their very distinct nature.

                        if Is_Limited (View, Prj.Path_Name) then
                           Limited_With := True;
                        end if;
                     end if;

                     if Data.Limited_Imports.Contains (Prj.Name)
                       or else Data.Imports.Contains (Prj.Name)
                     then
                        --  Do not try to insert the project below as it is
                        --  a duplicate import. The error will be reported
                        --  later, so here we do nothing.
                        null;

                     else
                        if Limited_With then
                           Data.Limited_Imports.Insert
                             (Prj.Name, Imported_View);
                        else
                           Data.Imports.Insert (Prj.Name, Imported_View);
                        end if;
                     end if;
                  end;
               end loop;

               if Status = Extended then
                  --  Remove Parent from New_Extends_Ctx: simple extension
                  --  don't propagate to the subtree.
                  New_Extends_Ctx.Delete_First;
               end if;

               --  Load the extended project if any:

               if Data.Trees.Extended.Is_Defined then
                  if Data.Trees.Project.Is_Extending_All then
                     --  Update the extends context in case we do an
                     --  extends all: this is applied to the whole sub-tree.

                     New_Extends_Ctx.Prepend (View);
                  end if;

                  declare
                     Extended_View : constant GPR2.Project.View.Object :=
                                       Internal
                                         ((Project_Path,
                                           Data.Trees.Extended.Path_Name),
                                          Aggregate     =>
                                            GPR2.Project.View.Undefined,
                                          Status        => Extended,
                                          Parent        => View,
                                          Extends_Ctx   => New_Extends_Ctx);
                  begin
                     if Extended_View.Is_Defined then
                        Data.Extended.Include (Extended_View);
                        Data.Extended_Root := Extended_View;
                     end if;
                  end;
               end if;
            end;

            --  At this stage the view is complete. Update mappings
            --  (i.e effective view for extends and extends all) and DAG to
            --  order the views.

            declare
               use IDS;
               Unique_ID : constant View_Id := View.Id;
            begin
               pragma Assert (Is_Defined (Unique_ID));

               --  Finally update the DAG structure that will define the
               --  processing order for the views.

               declare
                  Predecessors : GPR2.View_Ids.Set.Set;
               begin
                  for Import of View.Imports loop
                     Predecessors.Include (Import.Id);
                  end loop;

                  Self.View_DAG.Update_Vertex
                    (Vertex       => Unique_ID,
                     Predecessors => Predecessors);
               end;

               --  Add aggregate dependency

               if Status = Aggregated then
                  --  inclusion of a project by an aggregate/aggregate library
                  --  project.

                  if Parent.Is_Defined then
                     Self.View_DAG.Update_Vertex
                       (Vertex      => Parent.Id,
                        Predecessor => Unique_ID);
                  else
                     --  Inclusion from the root aggregate project

                     Self.View_DAG.Update_Vertex
                       (Vertex      => Aggregate.Id,
                        Predecessor => Unique_ID);
                  end if;
               end if;

               --  Add dependency on extended if not a "extends all"

               if View.Is_Extending then
                  Self.View_DAG.Update_Vertex
                    (Vertex      => Unique_ID,
                     Predecessor => View.Extended_Root.Id);
               end if;
            end;

            Loaded_Views.Append (View);

         else
            if Parent.Is_Defined
              and then Parent.Kind = K_Aggregate_Library
              and then Status = Aggregated
            then
               --  We need to keep track of aggregate libraries
               if not Parent.Is_Aggregated_In_Library then
                  View_Internal.Get_RW (View).Agg_Libraries.Include
                    (Parent.Id);
               else
                  for V of Parent.Aggregated_By loop
                     View_Internal.Get_RW (View).Agg_Libraries.Include (V.Id);
                  end loop;
               end if;
            end if;

            if Parent.Is_Defined and then Parent.Kind /= K_Aggregate then
               for Root of Parent.Namespace_Roots loop
                  Propagate_Aggregate (View, Root.Id);
               end loop;
            elsif Status = Aggregated then
               Propagate_Aggregate (View, View.Id);
            end if;
         end if;

         return View;
      end Internal;

      ----------------
      -- Is_Limited --
      ----------------

      function Is_Limited
         (View        : GPR2.Project.View.Object;
          Import_Path : Path_Name.Object) return Boolean is
      begin
         return View_Internal.Get_RO
            (View).Trees.Project.Imports.Element (Import_Path).Is_Limited;
      end Is_Limited;

      ----------
      -- Load --
      ----------

      function Load (Filename : Path_Name.Object) return View_Internal.Data is

         Project_Dir : constant GPR2.Path_Name.Object :=
           Path_Name.Create_Directory (Filename_Type (Filename.Dir_Name));
         Project     : GPR2.Project_Parser.Object :=
           GPR2.Project_Parser.Undefined;
         Data        : View_Internal.Data;

         Final_Search_Paths : Path_Name.Set.Object := Search_Paths;
         --  Search path to be complemented with the project directory

         function Get_Missing_Project_Err_Msg
           (File : Path_Name.Object; Message_Prefix : String) return String;
         --  Return the error message to display when dealing with a missing
         --  project file.

         ---------------------------------
         -- Get_Missing_Project_Err_Msg --
         ---------------------------------

         function Get_Missing_Project_Err_Msg
           (File : Path_Name.Object; Message_Prefix : String) return String
         is
            function Search_Paths_Image return String;
            --  Return the list of search paths categorized by origin,
            --  displayed as a multi-line string.

            ------------------------
            -- Search_Paths_Image --
            ------------------------

            function Search_Paths_Image return String is
               Result : Unbounded_String := To_Unbounded_String ("");
            begin
               if Self.Search_Paths.Default.Current_Directory /= Project_Dir
               then
                  Append
                    (Result,
                     "* Project file "
                     & String (Filename.Simple_Name)
                     & " directory: "
                     & Project_Dir.String_Value
                     & ASCII.LF);
               end if;

               if not Project_Path_Attr_Search_Paths.Is_Empty then
                  Append (Result, "* Project_Path attribute:" & ASCII.LF);
                  for P of Project_Path_Attr_Search_Paths loop
                     Append (Result, "   - " & P.String_Value & ASCII.LF);
                  end loop;
               end if;

               if not Self.Search_Paths.Registered.Is_Empty then
                  Append
                    (Result,
                     "* Registered search paths with the -aP switch or "
                     & "directly with the libgpr2 API:"
                     & ASCII.LF);
                  for P of Self.Search_Paths.Registered loop
                     Append (Result, "   - " & P.String_Value & ASCII.LF);
                  end loop;
               end if;

               Append
                 (Result,
                  "* Current directory: "
                  & Self.Search_Paths.Default.Current_Directory.String_Value
                  & ASCII.LF);
               if not Self
                        .Search_Paths
                        .Default
                        .From_Gpr_Project_File_Path
                        .Is_Empty
               then
                  Append
                    (Result,
                     "* GPR_PROJECT_FILE_PATH environment variable:"
                     & ASCII.LF);
                  for P of Self.Search_Paths.Default.From_Gpr_Project_File_Path
                  loop
                     Append (Result, "   - " & P.String_Value & ASCII.LF);
                  end loop;
               end if;

               if not Self.Search_Paths.Default.From_Gpr_Project_Path.Is_Empty
               then
                  Append
                    (Result,
                     "* GPR_PROJECT_PATH environment variable:" & ASCII.LF);
                  for P of Self.Search_Paths.Default.From_Gpr_Project_Path loop
                     Append (Result, "   - " & P.String_Value & ASCII.LF);
                  end loop;
               end if;

               if not Self.Search_Paths.Default.From_Ada_Project_Path.Is_Empty
               then
                  Append
                    (Result,
                     "* ADA_PROJECT_PATH environment variable:" & ASCII.LF);
                  for P of Self.Search_Paths.Default.From_Ada_Project_Path loop
                     Append (Result, "   - " & P.String_Value & ASCII.LF);
                  end loop;
               end if;

               if not Self.Search_Paths.Appended.Is_Empty then
                  Append (Result, "* Configuration file:" & ASCII.LF);
                  for P of Self.Search_Paths.Appended loop
                     Append (Result, "   - " & P.String_Value & ASCII.LF);
                  end loop;
               end if;

               return To_String (Result);
            end Search_Paths_Image;
         begin
            if GNAT.OS_Lib.Is_Absolute_Path (String (File.Name)) then
               return
                 Message_Prefix
                 & "project file """
                 & String (File.Name)
                 & """ not found";
            else
               return
                 Message_Prefix
                 & "project file """
                 & String (File.Name)
                 & """ not found"
                 & ASCII.LF
                 & "The following directories"
                 & " have been searched:"
                 & ASCII.LF
                 & Search_Paths_Image;
            end if;
         end Get_Missing_Project_Err_Msg;

      begin
         Final_Search_Paths.Prepend (Project_Dir);

         if not Filename.Exists then
            Self.Messages.Append
              (GPR2.Message.Create
                 (Level   => Message.Critical_Error,
                  Message => Get_Missing_Project_Err_Msg (Filename, "")));
            return Data;
         end if;

         --  Record the project tree for this view
         Data.Tree := Self.Self;
         Data.Kind := K_Standard;
         Project :=
            GPR2.Project_Parser.Parse
               (Filename,
               Self.Implicit_With,
               Self.Messages,
               GPR2.File_Readers.Convert (Self.File_Reader));

         Data.Trees.Project := Project;

         --  Do the following only if there are no error messages

         if not Self.Messages.Has_Critical_Error then
            Data.Kind := Project.Qualifier;

            declare
               External_Names : Containers.External_Name_Set;

            begin
               for C in Project.Externals.Iterate loop
                  External_Names.Include
                    (GPR2.Project_Parser.Externals_Map_Package.Key (C));
               end loop;

               Data.Externals := External_Names;
            end;

            --  Now load all imported projects if any

            for Import of Data.Trees.Project.Imports loop
               declare
                  Import_Filename : constant Path_Name.Object :=
                    Create
                      (Import.Path_Name.Name,
                       Self.Resolve_Links,
                       Final_Search_Paths);
               begin
                  if Import_Filename.Exists then
                     Data.Trees.Imports.Insert
                       (Import_Filename,
                        GPR2.Project_Parser.Parse
                          (Import_Filename,
                           Self.Implicit_With,
                           Self.Messages,
                           GPR2.File_Readers.Convert (Self.File_Reader)));

                  else
                     Self.Messages.Append
                       (GPR2.Message.Create
                          (Level   => (if Self.Pre_Conf_Mode
                                       then Message.Warning
                                       else Message.Critical_Error),
                           Message => Get_Missing_Project_Err_Msg
                             (Import_Filename, "imported "),
                           Sloc    => Import));
                  end if;
               end;
            end loop;

            if Data.Trees.Project.Has_Extended then
               declare
                  Extended          : constant GPR2.Project.Import.Object :=
                    Data.Trees.Project.Extended;
                  Extended_Name     : constant Filename_Type :=
                    Extended.Path_Name.Name;
                  Extended_Filename : constant Path_Name.Object :=
                    Create
                      (Extended_Name, Self.Resolve_Links, Final_Search_Paths);
               begin
                  if Extended_Filename.Exists then
                     Data.Trees.Extended := GPR2.Project_Parser.Parse
                       (Extended_Filename,
                        Self.Implicit_With,
                        Self.Messages,
                        GPR2.File_Readers.Convert (Self.File_Reader));
                  else
                     Self.Messages.Append
                       (GPR2.Message.Create
                          (Level   => (if Self.Pre_Conf_Mode
                                       then Message.Warning
                                       else Message.Critical_Error),
                           Message => Get_Missing_Project_Err_Msg
                             (Extended_Filename, "extended "),
                           Sloc    => Data.Trees.Project.Extended));
                  end if;
               end;
            end if;
         end if;

         return Data;
      end Load;

      -------------------------
      -- Propagate_Aggregate --
      -------------------------

      procedure Propagate_Aggregate
        (View : in out GPR2.Project.View.Object;
         Root : GPR2.View_Ids.View_Id)
      is
         Data     : constant GPR2.View_Internal.Ref :=
                      View_Internal.Get_RW (View);
         Position : GPR2.View_Ids.Set.Cursor;
         Inserted : Boolean := False;

      begin
         Data.Root_Views.Insert (Root, Position, Inserted);

         if not Inserted then
            --  Already a known namespace root project
            return;
         end if;

         if Data.Extended_Root.Is_Defined then
            Propagate_Aggregate (Data.Extended_Root, Root);
         end if;

         for Import of Data.Imports loop
            Propagate_Aggregate (Import, Root);
         end loop;

         for Import of Data.Limited_Imports loop
            Propagate_Aggregate (Import, Root);
         end loop;

         if Data.Kind = K_Aggregate_Library then
            --  Propagate the namespace root
            for Agg of Data.Aggregated loop
               Propagate_Aggregate (Agg, Root);
            end loop;
         end if;
      end Propagate_Aggregate;

   begin
      if Starting_From.Is_Defined then
         Project_Path_Attr := Starting_From.Attribute (PRA.Project_Path);
      end if;

      if Project_Path_Attr.Is_Defined then
         declare
            Prepend : Boolean := False;
            Path    : Path_Name.Object;
         begin
            for P of Project_Path_Attr.Values loop
               if P.Text = "-" then
                  Prepend := True;

               else
                  Path := Path_Name.Create_Directory
                    (Filename_Type (P.Text),
                     Starting_From.Dir_Name.Value);

                  if Prepend then
                     Search_Paths.Prepend (Path);
                  else
                     Search_Paths.Append (Path);
                  end if;

                  Project_Path_Attr_Search_Paths.Append (Path);
               end if;
            end loop;
         end;
      end if;

      declare
         Aggregate : GPR2.Project.View.Object;
         Parent    : GPR2.Project.View.Object;
         Status    : Relation_Status;
         Result    : View.Object;

      begin
         if Context = GPR2.Context.Aggregate then
            --  In the closure of an aggregate project

            --  Take care of nested aggregates: only the root aggregate project
            --  defines the context.

            if Starting_From.Context = Root then
               --  Starting_From is the root aggregate project, and the view
               --  being loaded will thus define a new namespace for its
               --  subtree.

               Aggregate := Starting_From;
               Parent    := GPR2.Project.View.Undefined;
               Status    := Aggregated;

            else
               --  Nested aggregate, or inclusion from an aggregate context:
               --  we retrieve the Aggregate from the parent view, or
               --  inclusion from an aggregate context

               Parent := Starting_From;

               if Parent.Kind in Aggregate_Kind then
                  Aggregate := Parent;
                  Status    := Aggregated;
               else
                  Aggregate := GPR2.Project.View.Undefined;
                  Status    := Simple;
               end if;
            end if;

         else
            --  Root context: no aggregate project

            Aggregate := GPR2.Project.View.Undefined;
            Parent    := Starting_From;

            --  Parent may be an aggregate library project, we need to set
            --  the status to Aggregate in this case
            if not Parent.Is_Defined then
               Status := Root;

            elsif Parent.Kind in Aggregate_Kind then
               --  Aggregate library project
               Status := Aggregated;

            else
               Status := Simple;
            end if;
         end if;

         Result := Internal
           (Project     => Root_Project,
            Aggregate   => Aggregate,
            Status      => Status,
            Parent      => Parent,
            Extends_Ctx => View.Vector.Empty_Vector);

         --  Update the DAG with the newly loaded tree.
         --
         --  ??? This is certainly not optimal, in particular when there's
         --  a lot of aggregates, potentially nested, in the final tree, as
         --  Recursive_Load will be called for each aggregated project. However
         --  that's convenient to do it there as we have a single entry point
         --  to handle circularity issues. If performance becomes an issue, we
         --  would need to move this DAG update to the upper level to have a
         --  smarter handling of aggregated projects, so in Set_Context and
         --  Load (and of course we need to propagate the list to this upper
         --  level handling)

         declare
            use type GPR2.View_Ids.View_Id;

            Cycle          : GPR2.View_Ids.Vector.Vector;
            Circularity    : Boolean;
            Result_Index   : Natural := 0;
            Index          : Natural;
            Previous_Index : Natural;
         begin
            Self.View_DAG.Update (Circularity);

            if Circularity then
               Cycle := Self.View_DAG.Shortest_Circle;

               Cycle.Delete_Last;
               --  First and last elements of the vector are same, remove last
               --  element.

               for J in Cycle.First_Index .. Cycle.Last_Index loop
                  if Cycle (J) = Result.Id then
                     Result_Index := J;

                     exit;
                  end if;
               end loop;

               Index :=
                 (if Result_Index = 0
                  then Cycle.First_Index else Result_Index);
               --  Start from the result project then it is in the cycle to
               --  improve ordering, otherwise starts from the first element.

               declare
                  Report_Sloc : constant GPR2.Source_Reference.Object'Class :=
                    Source_Reference.Create
                      (Self.Instance_Of (Cycle (Index)).Path_Name.Value, 1, 1);
               begin
                  Self.Messages.Append
                    (Message.Create
                       (Message.Critical_Error, "circular dependency detected",
                        Report_Sloc));

                  loop
                     Previous_Index :=
                       (if Index = Cycle.First_Index
                        then Cycle.Last_Index else Index - 1);

                     Self.Messages.Append
                       (Message.Create
                          (Message.Critical_Error,
                           Source_Reference.Create
                             (Self.Instance_Of (Cycle (Index)).Path_Name.Value,
                              1, 1).Format (Full_Path_Name => True)
                           & " depends on "
                           & Self.Instance_Of (Cycle (Previous_Index))
                           .Path_Name.String_Value,
                           Report_Sloc));
                     Index := Previous_Index;

                     exit when
                       (if Result_Index = 0
                        then Index = Cycle.First_Index
                        else Index = Result_Index);
                  end loop;
               end;
            end if;
         end;

         if not Self.Pre_Conf_Mode
           and then not Self.Messages.Has_Critical_Error
         then
            Check_Parents (Self, Loaded_Views);
         end if;

         return Result;
      end;
   end Recursive_Load;

   ----------------------------------
   -- Register_Project_Search_Path --
   ----------------------------------

   procedure Register_Project_Search_Path
     (Self : in out Object; Dir : Path_Name.Object) is
   begin
      Self.Search_Paths.Registered.Prepend (Dir);
      Self.Update_Search_Paths;
   end Register_Project_Search_Path;

   -------------------
   -- Register_View --
   -------------------

   function Register_View
     (Def : in out View_Internal.Data) return Project.View.Object
   is
      View : Project.View.Object;

   begin
      --  Populate the view with its View_Internals
      View_Internal.Set (View, Def);

      --  Ensure Views_Set and View_Ids know about it

      Def.Tree.Views_Set.Insert (View);

      pragma Assert (View_Internal.Refcount (View) = 2);

      Def.Tree.View_Ids.Include (Def.Unique_Id, View);

      pragma Assert (View_Internal.Refcount (View) = 3);

      return View;
   end Register_View;

   --------------
   -- Reporter --
   --------------

   function Reporter
     (Self : aliased in out Object) return GPR2.Reporter.Holders.Reference_Type
   is
   begin
      return Self.Reporter_Holder.Reference;
   end Reporter;

   ------------------------------------
   -- Restrict_Autoconf_To_Languages --
   ------------------------------------

   procedure Restrict_Autoconf_To_Languages
     (Self  : in out Object;
      Langs : Containers.Language_Set) is
   begin
      Self.Langs_Of_Interest := Langs;
   end Restrict_Autoconf_To_Languages;

   ------------------
   -- Root_Project --
   ------------------

   function Root_Project (Self : Object) return View.Object is
   begin
      return Self.Root;
   end Root_Project;

   -------------
   -- Runtime --
   -------------

   function Runtime
     (Self : Object; Language : Language_Id) return Optional_Name_Type
   is
      TA : Attribute.Object;
   begin
      if Self.Root.Is_Defined then
         TA := Self.Root.Attribute
           (PRA.Runtime, Index => Attribute_Index.Create (Language));

         if TA.Is_Defined then
            return Optional_Name_Type (TA.Value.Text);
         end if;
      end if;

      return No_Name;
   end Runtime;

   ---------------------
   -- Runtime_Project --
   ---------------------

   function Runtime_Project (Self : Object) return View.Object is
   begin
      return Self.Runtime;
   end Runtime_Project;

   -----------------
   -- Set_Context --
   -----------------

   procedure Set_Context
     (Self    : in out Object;
      Context : GPR2.Context.Object;
      Changed : access procedure (Project : View.Object) := null)
   is
      Root : constant View_Internal.Ref := View_Internal.Get_RW (Self.Root);
      Def  : View_Internal.Ref;
      Attr : Attribute.Object;

   begin
      --  Register the root context for this project tree

      Self.Context (GPR2.Context.Root) := Context;

      --  Take missing external values from environment

      Update_Context
        (Self.Context (GPR2.Context.Root), Root.Externals, Self.Environment);

      Set_Context (Self, Changed);

      for V of Self.Views_Set loop
         Def := View_Internal.Get (V);
         Def.Clear_Cache;

         if Self.Has_Src_Subdirs
           and then V.Kind not in K_Configuration | K_Abstract | Aggregate_Kind
           and then V /= Self.Runtime
         then
            --  ensure we don't cache the value of Source_Dirs
            Def.Disable_Cache;

            declare
               SD : constant Attribute.Object    :=
                      V.Attribute (PRA.Source_Dirs);
               SV : Containers.Source_Value_List := SD.Values;
            begin
               SV.Prepend
                 (Source_Reference.Value.Object
                    (Source_Reference.Value.Create
                         (Source_Reference.Object (SD),
                          V.Source_Subdirectory.String_Value)));

               Def.Attrs.Include (Attribute.Create (SD.Name, SV));
            end;

            Def.Enable_Cache;
         end if;

         if V.Is_Library then
            Def.Interface_Units.Clear;

            if V.Check_Attribute (PRA.Library_Interface, Result => Attr) then
               for Val of Attr.Values loop
                  Def.Interface_Units.Insert
                    (Name_Type (Val.Text), Source_Reference.Object (Val));
               end loop;
            end if;
         end if;

         Def.Interface_Sources.Clear;

         if V.Check_Attribute (PRA.Interfaces, Result => Attr) then
            for Val of Attr.Values loop
               Def.Interface_Sources.Insert
                 (Filename_Type (Val.Text),
                  Source_Reference.Object (Val));
            end loop;
         end if;

         if V.Check_Attribute (PRA.Warning_Message, Result => Attr) then
            Self.Messages.Append
              (GPR2.Message.Create
                (Level   => Message.Warning,
                 Message => Attr.Value.Text,
                 Sloc    => Attr));
         end if;
      end loop;
   end Set_Context;

   procedure Set_Context
     (Self    : in out Object;
      Changed : access procedure (Project : View.Object) := null)
   is

      procedure Set_View (View : Project.View.Object);
      --  Set the context for the given view

      procedure Validity_Check (View : Project.View.Object);
      --  Do validity check on the given view

      procedure Check_Library_Names_Are_Unique;
      --  Check that library names are unique within each closure. If not,
      --  report an error.

      function Has_Critical_Error return Boolean is
        (Self.Messages.Has_Critical_Error);


      ------------------------------------
      -- Check_Library_Names_Are_Unique --
      ------------------------------------

      procedure Check_Library_Names_Are_Unique is

         package Simple_Name_To_View_Id_Maps is new
           Ada.Containers.Indefinite_Hashed_Maps
             (Key_Type        => Simple_Name,
              Element_Type    => GPR2.View_Ids.View_Id,
              Hash            => GPR2.Hash,
              Equivalent_Keys => "=",
              "="             => GPR2.View_Ids."=");

         subtype Simple_Name_To_View_Id_Map is Simple_Name_To_View_Id_Maps.Map;

         Library_Name_To_View_Ids : Simple_Name_To_View_Id_Map;

         Closure  : GPR2.Project.View.Vector.Object;
         Cursor   : Simple_Name_To_View_Id_Maps.Cursor;
         Inserted : Boolean;
      begin
         for Root_Project of Self.Namespace_Root_Projects loop
            Library_Name_To_View_Ids.Clear;

            Closure :=
              Root_Project.Closure
                (Include_Self       => True,
                 Include_Extended   => False,
                 Include_Aggregated => False,
                 Use_Cache          => False);

            for V of Closure loop
               if V.Is_Library then
                  Library_Name_To_View_Ids.Insert
                    (V.Library_Name, V.Id, Cursor, Inserted);

                  if not Inserted then
                     --  There is already a library with the same name,
                     --  report an error.

                     declare
                        View : constant GPR2.Project.View.Object :=
                          Self.Get_View
                            (Library_Name_To_View_Ids.Element
                               (V.Library_Name));
                        Library_Name_Attr :
                          constant Project.Attribute.Object :=
                            View.Attribute (PRA.Library_Name);
                     begin
                        if Library_Name_Attr.Has_Source_Reference then
                           Self.Error
                             ("Library name cannot be the same as "
                              & "in project """
                              & String (V.Name)
                              & """",
                              Source_Reference.Create
                                (View.Path_Name.Value,
                                 Library_Name_Attr.Line,
                                 Library_Name_Attr.Column));
                        else
                           Self.Error
                             ("Library name cannot be the same as "
                              & "in project """
                              & String (V.Path_Name.Value)
                              & """",
                              Source_Reference.Create
                                (View.Path_Name.Value, 0, 0));
                        end if;
                     end;
                  end if;
               end if;
            end loop;
         end loop;
      end Check_Library_Names_Are_Unique;

      --------------
      -- Set_View --
      --------------

      procedure Set_View (View : Project.View.Object) is
         use type GPR2.Context.Binary_Signature;

         P_Data        : constant View_Internal.Ref :=
                           View_Internal.Get (View);
         Agg_Paths     : GPR2.Containers.Filename_Set;
         Old_Signature : constant GPR2.Context.Binary_Signature :=
                           P_Data.Signature;
         New_Signature : GPR2.Context.Binary_Signature;
         Paths         : Path_Name.Set.Object;
         Tmp_Attr      : Project.Attribute.Object;

         function Get_Matching_Files
           (Projects : Source_Reference.Value.Object)
            return Path_Name.Set.Object;
         --  Return all gpr files matching Source_Reference text

         ------------------------
         -- Get_Matching_Files --
         ------------------------

         function Get_Matching_Files
           (Projects : Source_Reference.Value.Object)
            return Path_Name.Set.Object
         is

            Files           : GPR2.Path_Name.Set.Object;
            --  matching files

            procedure Get_Files;

            procedure Log (Level : GPR2.Message.Level_Value; Msg : String);

            ---------------
            -- Get_Files --
            ---------------

            procedure Get_Files is
               use GNAT.OS_Lib;

               package PN renames GPR2.Path_Name;

               View_Dir      : constant GPR2.Path_Name.Object :=
                                 Path_Name.Create_Directory
                                   (Filename_Optional
                                      (View.Path_Name.Dir_Name));
               --  View root directory

               Pattern       : constant GPR2.Path_Name.Object :=
                                 (if OS_Lib.Is_Absolute_Path (Projects.Text)
                                  then Path_Name.Create_File
                                    (Filename_Optional (Projects.Text),
                                     Path_Name.No_Resolution)
                                  else View_Dir.Compose
                                    (Filename_Optional (Projects.Text)));
               --  The absolute path pattern to get matching files

               Rel           : constant Filename_Optional :=
                                  Filename_Optional
                                    (Pattern.Containing_Directory.Relative_Path
                                       (View_Dir));
               Dir_Part      : constant Filename_Optional :=
                                 (if Rel'Length > 0
                                       and then Rel (Rel'Last) =
                                         Directory_Separator
                                  then Rel (Rel'First .. Rel'Last - 1)
                                  else Rel);
               --  The dir part without the trailing directory separator

               Filename_Part : constant Filename_Optional :=
                                 Pattern.Simple_Name;
               --  The filename pattern of matching files

               Filename      : constant Filename_Optional :=
                                 (if Strings.Fixed.Index
                                    (String (Filename_Part),
                                     Wildcards,
                                     Going => Strings.Backward) = 0
                                  then Filename_Part
                                  else "");
               --  "" if Filename part is a regular expression otherwise the
               --  filename to locate.

               Filename_Regexp : constant GNAT.Regexp.Regexp :=
                                   GPR2.Compile_Regexp (Filename_Part);
               --  regexp pattern for matching Filename

               procedure Handle_File
                 (File      : GPR2.Path_Name.Full_Name;
                  Timestamp : Ada.Calendar.Time);

               procedure Is_Directory_Handled
                 (Directory       : GPR2.Path_Name.Object;
                  Is_Root_Dir     : Boolean;
                  Do_Dir_Visit    : in out Boolean;
                  Do_Subdir_Visit : in out Boolean);

               -----------------
               -- Handle_File --
               -----------------

               procedure Handle_File
                 (File      : GPR2.Path_Name.Full_Name;
                  Timestamp : Ada.Calendar.Time)
               is
                  pragma Unreferenced (Timestamp);
               begin
                  if GNAT.Regexp.Match (String (PN.Simple_Name (File)),
                                        Filename_Regexp)
                  then
                     declare
                        Path : constant PN.Object := PN.Create_File (File);
                     begin
                        if not Files.Contains (Path) then
                           Files.Append (Path);
                        end if;
                     end;
                  end if;
               end Handle_File;

               --------------------------
               -- Is_Directory_Handled --
               --------------------------

               procedure Is_Directory_Handled
                 (Directory       : GPR2.Path_Name.Object;
                  Is_Root_Dir     : Boolean;
                  Do_Dir_Visit    : in out Boolean;
                  Do_Subdir_Visit : in out Boolean)
               is
                  pragma Unreferenced (Is_Root_Dir, Do_Subdir_Visit);
               begin
                  if Filename /= "" then
                     Do_Dir_Visit := False;
                     declare
                        File : constant GPR2.Path_Name.Object :=
                                 Directory.Compose (Filename);
                        use Ada.Directories;
                     begin
                        if File.Exists
                          and then not Files.Contains (File)
                          and then Kind (File.String_Value) /=
                            Directories.Directory
                        then
                           Files.Append (File);
                        end if;
                     end;
                  end if;
               end Is_Directory_Handled;

            begin
               View_Internal.Foreach
                 (Base_Dir          => View.Dir_Name,
                  Messages          => Self.Log_Messages.all,
                  Directory_Pattern => Dir_Part,
                  Source            => Projects,
                  File_CB           => Handle_File'Access,
                  Directory_CB      => Is_Directory_Handled'Access);
            end Get_Files;

            ---------
            -- Log --
            ---------

            procedure Log (Level : GPR2.Message.Level_Value; Msg : String) is
            begin
               Self.Append_Message (Message.Create (Level, Msg, Projects));
            end Log;

         begin
            if Projects.Text /= "" then
               Get_Files;
            end if;

            if Files.Is_Empty then
               Log
                 (Message.Critical_Error,
                  "file """ & Projects.Text & """ not found");
            end if;

            return Files;
         exception
            when IO_Exceptions.Name_Error =>
               Log (Message.Critical_Error,
                    Projects.Text & " contains an invalid directory");
               return Files;
         end Get_Matching_Files;

         function Is_Implicitly_Abstract
           (View : Project.View.Object) return Boolean;
         --  Returns True if project can be recognized as abstract project.
         --  I.e. not inherited from non abstract project and one of
         --  source list defining attributes is empty.

         function Is_Implicitly_Library
           (View : Project.View.Object) return Boolean;
         --  Returns true if project can be recognized as a library project:
         --  so has a lib_name and if not externally build a lib dir

         ----------------------------
         -- Is_Implicitly_Abstract --
         ----------------------------

         function Is_Implicitly_Abstract
           (View : Project.View.Object) return Boolean
         is

            function Is_Defined_Empty (Attr : Q_Attribute_Id) return Boolean;
            --  Returns True if attribute defined as empty list in view

            ----------------------
            -- Is_Defined_Empty --
            ----------------------

            function Is_Defined_Empty (Attr : Q_Attribute_Id) return Boolean is
            begin
               Tmp_Attr := View.Attribute (Attr);

               return Tmp_Attr.Is_Defined and then Tmp_Attr.Values.Is_Empty;
            end Is_Defined_Empty;

         begin
            if View.Is_Abstract then
               return True;
            end if;

            if View.Is_Extending
              and then not Is_Implicitly_Abstract (View.Extended_Root)
            then
               --  Project extending non abstract one is not abstract

               return False;
            end if;

            if View.Kind = K_Aggregate_Library then
               --  Aggregate libraries don't define source_dirs, source_files
               --  and don't accept the Languages attribute, and they're
               --  definitely not abstract.
               return False;
            end if;

            --  We need at least Source_Dirs, Source_Files, or Languages
            --  explicitly empty.

            return Is_Defined_Empty (PRA.Source_Dirs)
              or else Is_Defined_Empty (PRA.Source_Files)
              or else Is_Defined_Empty (PRA.Languages);
         end Is_Implicitly_Abstract;

         ---------------------------
         -- Is_Implicitly_Library --
         ---------------------------

         function Is_Implicitly_Library
           (View : Project.View.Object) return Boolean is
         begin
            return View.Check_Attribute
              (PRA.Library_Name, Result => Tmp_Attr)
              and then (Tmp_Attr.Value.Text /= ""
                        or else Tmp_Attr.Value.Is_From_Default)
              and then
                (View.Is_Externally_Built
                 or else
                   (View.Check_Attribute
                      (PRA.Library_Dir, Result => Tmp_Attr)
                    and then (Tmp_Attr.Value.Text /= ""
                              or else Tmp_Attr.Value.Is_From_Default)));
         end Is_Implicitly_Library;

      begin
         GPR2.Project_Parser.Process
           (P_Data.Trees.Project,
            Self,
            (if View.Kind = K_Configuration
                  and then Self.Root.Kind in Aggregate_Kind
             then Self.Context (Aggregate)
             else View.Context),
            View,
            Self.Pre_Conf_Mode);

         if Self.Messages.Has_Critical_Error then
            return;
         end if;

         if View.Qualifier not in Aggregate_Kind then
            New_Signature := View.Context.Signature (P_Data.Externals);

         elsif not P_Data.Attrs.Contains (PRA.Project_Files.Attr) then
            --  Aggregate project must have Project_Files attribute

            Self.Error
              ("attribute ""Project_Files"" must be defined in"
               & " an aggregate project",
               Source_Reference.Create (View.Path_Name.Value, 0, 0));

         else
            --  If an aggregate project and an attribute external is defined
            --  then remove the dependency on the corresponding externals.

            if P_Data.Is_Root then
               for C in P_Data.Attrs.Iterate (Name => PRA.External.Attr) loop
                  declare
                     P : Containers.External_Name_Type_Set.Cursor :=
                           P_Data.Externals.Find
                             (External_Name_Type
                                (P_Data.Attrs (C).Index.Text));
                  begin
                     if Containers.External_Name_Type_Set.Has_Element (P) then
                        P_Data.Externals.Delete (P);
                     end if;
                  end;
               end loop;
            end if;

            if P_Data.Is_Root then
               --  This is the root aggregate project which defines the context
               --  for all aggregated projects.

               --  Starts from the root context

               Self.Context (Aggregate) := Self.Context (GPR2.Context.Root);

               --  And then adjust context based on External attribute values
               --  inside the root aggregate project.

               for C in P_Data.Attrs.Iterate (PRA.External.Attr) loop
                  declare
                     use all type PRA.Value_Kind;

                     External : constant Attribute.Object := P_Data.Attrs (C);
                     Position : GPR2.Context.Key_Value.Cursor;
                     Inserted : Boolean;
                  begin
                     --  Check for the validity of the external attribute here
                     --  as the validity check will come after it is fully
                     --  loaded/resolved.

                     if External.Kind = Single then
                        Self.Context (Aggregate).Insert
                          (External_Name_Type (External.Index.Text),
                           External.Value.Text,
                           Position, Inserted);
                     end if;
                  end;
               end loop;
            end if;

            --  Now we can record the aggregated projects based on the possibly
            --  new Project_Files attribute value. This attribute may be set
            --  depending on the parsing of the imported projects.

            P_Data.Aggregated.Clear;
            Agg_Paths.Clear;

            --  Pathname for Project_Files projects are relative to the
            --  aggregate project only.

            Paths.Append (View.Path_Name);

            for Project
              of P_Data.Attrs.Element (PRA.Project_Files.Attr).Values
            loop
               declare
                  Found : Boolean := False;
               begin
                  for Pathname of Get_Matching_Files (Project) loop
                     if Pathname = View.Path_Name then
                        --  We are loading recursively the aggregate project
                        --  As in GPR1 ignore it.

                        Found := True;

                     elsif Agg_Paths.Contains (Pathname.Value) then
                        --  Duplicate in the project_files attribute

                        Self.Messages.Append
                          (Message.Create
                             (Message.Warning,
                              "duplicate aggregated project "
                              & String (Pathname.Base_Name),
                              Project));
                        Found := True;

                     elsif Pathname.Exists then
                        declare
                           Context : constant Context_Kind :=
                                       (if View.Kind = K_Aggregate_Library
                                        then View_Internal.Get_RO
                                          (View).Context
                                        else Aggregate);
                           A_View  : constant GPR2.Project.View.Object :=
                                       Recursive_Load
                                         (Self          => Self,
                                          Root_Project  => (Project_Path,
                                                            Pathname),
                                          Context       => Context,
                                          Starting_From => View);
                        begin
                           --  If there was error messages during the parsing
                           --  of the aggregated project, just exit now.

                           if Self.Messages.Has_Critical_Error then
                              raise Project_Error with Pathname.String_Value;
                           end if;

                           --  Record aggregated view into the aggregate's view

                           P_Data.Aggregated.Append (A_View);
                           Agg_Paths.Insert (Pathname.Value);
                        end;

                        Found := True;
                     end if;
                  end loop;

                  if not Found then
                     Self.Error
                       ("file """ & Project.Text & """ not found", Project);
                  end if;
               end;
            end loop;

            New_Signature := View.Context.Signature (P_Data.Externals);
         end if;

         if P_Data.Kind not in K_Configuration
           and then not View.Is_Runtime
         then
            P_Data.Signature := New_Signature;

            --  Let's compute the project kind if needed. A project without an
            --  explicit qualifier may actually be an abstract project or a
            --  library project.

            P_Data.Kind := P_Data.Trees.Project.Qualifier;

            if (P_Data.Kind = K_Abstract
                or else Is_Implicitly_Abstract (View))
              and then
                (P_Data.Kind = K_Library
                 or else Is_Implicitly_Library (View))
              and then not View.Is_Externally_Built
            then
               Self.Messages.Append
                 (Message.Create
                    (Message.Critical_Error,
                     "a project with no sources cannot be a " &
                       "library project",
                     Tmp_Attr));
            end if;

            if P_Data.Kind = K_Standard then
               --  An externally built project holding the library attributes
               --  describes a library that is built elsewhere, so it has no
               --  source of its own: it is a library project, not an abstract
               --  one.

               if Is_Implicitly_Abstract (View)
                 and then not (View.Is_Externally_Built
                               and then Is_Implicitly_Library (View))
               then
                  if P_Data.Trees.Project.Explicit_Qualifier then
                     --  Error message depend on Tmp_Attr because this
                     --  attribute was used to detect that project has no
                     --  sources.

                     Self.Messages.Append
                       (Message.Create
                          (Message.Critical_Error,
                           "a standard project must have "
                           & (if Tmp_Attr.Name.Id = PRA.Source_Dirs
                              then "source directories"
                              elsif Tmp_Attr.Name.Id = PRA.Languages
                              then "languages"
                              else "sources"),
                           Tmp_Attr));
                  else
                     P_Data.Kind := K_Abstract;
                  end if;

               elsif Is_Implicitly_Library (View) then
                  --  If Library_Name, Library_Dir are declared, then the
                  --  project is a library project.
                  --  Note: Library_Name may be inherited from an extended
                  --  project while Library_Dir has to be defined in the
                  --  project.

                  --  If the project is an implicit library but the project is
                  --  explicitely declared as a standard project.
                  if P_Data.Trees.Project.Explicit_Qualifier
                  then
                     --  If the standard project isn't extending a library
                     --  project that makes it an implicit library, then raise
                     --  an error.
                     --  Otherwise allow that construction but keep it as a
                     --  standard project.
                     if not (View.Is_Extending
                             and then View.Extended_Root.Is_Library)
                     then
                        Self.Messages.Append
                          (Message.Create
                             (Message.Critical_Error,
                              "a standard project cannot be a library project",
                              Tmp_Attr));
                     end if;

                  else
                     P_Data.Kind := K_Library;
                  end if;
               end if;

            elsif P_Data.Kind = K_Abstract then
               if View.Check_Attribute (PRA.Source_Dirs, Result => Tmp_Attr)
                 and then not Tmp_Attr.Values.Is_Empty
               then
                  Self.Error
                    ("an abstract project can only have an empty set of " &
                       "Sources",
                     Tmp_Attr);
               end if;
            end if;

            --  Signal project change if we have different signature.
            --  That is if there is at least some external used otherwise the
            --  project is stable and won't change.

            if Old_Signature /= New_Signature then
               if Changed /= null then
                  Changed (View);
               end if;
            end if;
         end if;
      end Set_View;

      --------------------
      -- Validity_Check --
      --------------------

      procedure Validity_Check (View : Project.View.Object)
      is
         use type PRA.Index_Value_Type;

         function Source_Loc
           (Imp : Project.View.Object)
            return Source_Reference.Object'Class;

         P_Kind : constant Project_Kind := View.Kind;
         P_Data : constant View_Internal.Const_Ref :=
                    View_Internal.Get_RO (View);
         To_Check : Project.View.Set.Object;
         Done     : Project.View.Set.Object;
         Imported : Project.View.Object;

         ----------------
         -- Source_Loc --
         ----------------

         function Source_Loc
           (Imp : Project.View.Object)
            return Source_Reference.Object'Class
         is
            Imports  : constant Project.Import.Set.Object :=
                         P_Data.Trees.Project.Imports;
            Position : constant Project.Import.Set.Cursor :=
                         Imports.Find (Imp.Path_Name);
         begin
            if Project.Import.Set.Has_Element (Position) then
               return Project.Import.Set.Element (Position);
            else
               return Source_Reference.Create
                 (View.Path_Name.Value, 0, 0);
            end if;
         end Source_Loc;

      begin
         --  Check global properties

         if View.Kind /= View.Qualifier then
            Self.Lint
              ("project qualifier could be explicitly set to "
               & Image (View.Kind),
               Source_Reference.Create (View.Path_Name.Value, 0, 0));
         end if;

         if View.Is_Extended then
            --  Extended project are not to be checked since their extending
            --  project may refine its nature and interfaces.
            return;
         end if;

         --  The build of a Rust project is entirely driven by cargo, which
         --  produces the whole library or executable by itself. There is thus
         --  no way to also compile and link the sources of another language
         --  in such a project.

         if View.Language_Ids.Contains (Rust_Language)
           and then Natural (View.Language_Ids.Length) > 1
         then
            Self.Error
              ("language Rust cannot be combined with other languages, as the"
               & " build of a Rust project is entirely driven by cargo",
               Source_Reference.Create (View.Path_Name.Value, 0, 0));
         end if;

         --  Check no concrete view is in the closure of an aggregate project

         if Self.Root_Project.Kind = K_Aggregate
           and then View_Internal.Get (View).Context = Root
           and then View.Kind not in K_Abstract | K_Aggregate
           and then not View.Is_Runtime
         then
            Self.Error
              ("can only import abstract projects, not """
               & String (View.Name) & '"',
               Source_Reference.Create
                 (Self.Root_Project.Path_Name.Value, 0, 0));
         end if;

         if View.Is_Library then
            if not View.Is_Library_Supported then
               if View.Library_Support = None then
                  Self.Error
                    ("libraries are not supported on this platform",
                     Source_Reference.Create (View.Path_Name.Value, 0, 0));
               elsif View.Library_Support = Static then
                  Self.Error
                    ("only static libraries are supported on this platform",
                     Source_Reference.Create (View.Path_Name.Value, 0, 0));
               end if;
            end if;

            if View.Is_Library_Standalone
              and then not View.Has_Any_Interfaces
            then
               Self.Error
                 ("Library_Standalone valid only if library has interfaces",
                  Source_Reference.Create (View.Path_Name.Value, 0, 0));

            elsif not View.Is_Library_Standalone
              and then View.Has_Library_Interface
            then
               Self.Error
                 ("wrong value for Library_Standalone when " &
                    "Library_Interface defined",
                  View.Attribute (PRA.Library_Standalone).Value);
            end if;
         end if;

         To_Check := View.Imports.Union (View.Limited_Imports);

         if View.Is_Extending then
            --  Check imports from the full extended subtree
            for V of View_Internal.Get_RO (View).Extended loop
               To_Check.Union (V.Imports);
               To_Check.Union (V.Limited_Imports);
            end loop;
         end if;

         while not To_Check.Is_Empty loop
            Imported := To_Check.First_Element;
            To_Check.Delete_First;

            if not Done.Contains (Imported) then
               Done.Include (Imported);

               --  Check for import of aggregate project
               if View.Kind /= K_Aggregate
                 and then Imported.Kind = K_Aggregate
               then
                  Self.Error
                    ("aggregate project """
                     & String (Imported.Name)
                     & """ can only be imported by an aggregate project",
                     Source_Loc (Imported));
               end if;

               if Self.Check_Shared_Lib
                 and then View.Is_Library
                 and then View.Is_Shared_Library
               then
                  if Imported.Is_Runtime then
                     --  Ignore the checks here
                     null;

                  elsif View.Kind = K_Aggregate_Library
                    and then View.Aggregated.Contains (Imported)
                  then
                     --  Kill any warning or error here: aggregated projects
                     --  will comply to the aggregating project.
                     null;

                  elsif Imported.Is_Abstract then
                     --  Need to check the importes of the abstract project
                     To_Check.Union (Imported.Imports);
                     To_Check.Union (Imported.Limited_Imports);

                  elsif not Imported.Is_Library then
                     Self.Error
                       ("shared library project """
                        & String (View.Name)
                        & """ cannot import project """
                        & String (Imported.Name)
                        & """ that is not a shared library project",
                        Source_Loc (Imported));

                  elsif Imported.Library_Kind = "static"
                    and then View.Library_Standalone /= Encapsulated
                  then
                     Self.Error
                       ("shared library project """
                        & String (View.Name)
                        & """ cannot import static library project """
                        & String (Imported.Name) & '"',
                     Source_Loc (Imported));

                  elsif Imported.Is_Shared_Library
                    and then View.Library_Standalone = Encapsulated
                  then
                     Self.Error
                       ("encapsulated library project """
                        & String (View.Name)
                        & """ cannot import shared library project """
                        & String (Imported.Name) & '"',
                        Source_Loc (Imported));
                  end if;
               end if;
            end if;
         end loop;

         --  Check packages

         for P of P_Data.Packs loop
            if Registry.Pack.Exists (P.Id) then
               --  Check the package itself

               if not Registry.Pack.Is_Allowed_In (P.Id, P_Kind) then
                  Self.Warning
                    ("package """ & Image (P.Id)
                     & """ cannot be used in " & Image (P_Kind) & 's',
                     P);
               end if;

               --  Check package's attributes

               for A of P.Attrs loop
                  declare
                     Q_Name : constant Q_Attribute_Id :=
                                (P.Id, A.Name.Id.Attr);
                     Def    : constant PRA.Def := PRA.Get (Q_Name);

                  begin
                     if not Def.Is_Allowed_In (P_Kind) then
                        Self.Warning
                          ("attribute """ & Image (Q_Name)
                           & """ cannot be used in " & Image (P_Kind),
                           A);
                     end if;

                     --  In aggregate project, the Builder package only
                     --  accepts the index "others" for file globs.

                     if P_Data.Kind in Aggregate_Kind
                       and then P.Id = PRP.Builder
                       and then Def.Index_Type in
                            PRA.FileGlob_Index | PRA.FileGlob_Or_Language_Index
                       and then A.Index.Is_Defined
                       and then not A.Index.Is_Others
                     then
                        Self.Warning
                          ("attribute """ & Image (Q_Name)
                           & """ only supports index ""others"""
                           & " in aggregate projects",
                           A);
                     end if;
                  end;
               end loop;

            else
               --  Check if the package name is a potential misspelling of an
               --  existing package
               declare
                  Val    : Natural;
                  Min    : Natural := Natural'Last;
                  Min_Id : Package_Id;
                  package ACL renames Ada.Characters.Handling;
               begin
                  for P_Def of PRP.All_Packages loop
                     Val := Distance
                       (ACL.To_Lower (Image (P.Id)),
                        ACL.To_Lower (Image (P_Def)));
                     if Val < Min then
                        Min_Id := P_Def;
                        Min    := Val;
                     end if;
                  end loop;

                  if Min < 3 then
                     Self.Warning
                       ("package """ & Image (P.Id) & """ is unknown and a "
                        &
                          "potential misspelling of """ & Image (Min_Id) & '"',
                        P);
                  end if;
               end;
            end if;
         end loop;

         --  Check top level attributes

         for A of P_Data.Attrs loop
            declare
               Q_Name : constant Q_Attribute_Id := A.Name.Id;
            begin
               declare
                  Allowed : constant PRA.Allowed_In :=
                              PRA.Get (Q_Name).Is_Allowed_In;
                  Found   : Natural := 0;
                  Allow   : Project_Kind;
               begin
                  if not Allowed (P_Kind) then
                     for A in Allowed'Range loop
                        if Allowed (A) then
                           Found := Found + 1;
                           exit when Found > 1;
                           Allow := A;
                        end if;
                     end loop;

                     pragma Assert (Found > 0);

                     if Found = 1 or else Allow = K_Aggregate then
                        --  If one or Aggregate_Kind allowed use including
                        --  error message.

                        Self.Warning
                          ('"' & Image (A.Name.Id) & """ is only valid in "
                           & Image (Allow) & 's',
                           A);
                     else
                        --  If more than one is allowed use excluding
                        --  error message.

                        Self.Warning
                          ("attribute """ & Image (A.Name.Id)
                           & """ cannot be used in "
                           & Image (P_Kind) & 's',
                           A);
                     end if;
                  end if;
               end;
            end;
         end loop;

         --  Check Library_Version attribute format

         declare
            procedure Check_Directory
              (Name          : Q_Attribute_Id;
               Human_Name    : String;
               Get_Directory : not null access function
                                 (Self : Project.View.Object)
                                  return Path_Name.Object;
               Mandatory     : Boolean := False);
            --  Check if there is try to relocate absolute path with
            --  --relocate-build-tree gpr tool command line parameter.
            --  Similar check for attributes with directory names.
            --
            --  Mandatory: when set, check that the attribute is defined.

            ---------------------
            -- Check_Directory --
            ---------------------

            procedure Check_Directory
              (Name          : Q_Attribute_Id;
               Human_Name    : String;
               Get_Directory : not null access function
                                 (Self : Project.View.Object)
                                  return Path_Name.Object;
               Mandatory     : Boolean := False)
            is
               Attr : constant Attribute.Object := View.Attribute (Name);

            begin
               --  We don't warn for default attributes (such as exec dir
               --  defaulting to a non-existing object dir), as we already
               --  warn for the referenced attribute.

               if not Attr.Is_Defined or else Attr.Is_Default then
                  if Mandatory then
                     Self.Messages.Append
                       (Message.Create
                          (Message.Critical_Error,
                           "attribute " & Image (Name.Attr) & " not declared",
                           Source_Reference.Create
                             (View.Path_Name.Value, 0, 0)));
                  end if;

                  return;
               end if;

               declare
                  AV  : Source_Reference.Value.Object renames Attr.Value;
                  PN  : constant Path_Name.Object := Get_Directory (View);

               begin
                  if Self.Build_Path.Is_Defined
                    and then not View.Is_Externally_Built
                  then
                     if OS_Lib.Is_Absolute_Path (AV.Text)
                       and then Self.Build_Path /= Self.Root.Dir_Name
                       and then not View.Is_Externally_Built
                     then
                        Self.Messages.Append
                          (Message.Create
                             (Message.Warning,
                              '"' & PN.String_Value
                              & """ cannot relocate absolute "
                              & (if Human_Name = "" then ""
                                else Human_Name & ' ')
                              & "directory",
                              Sloc => AV));

                     elsif Self.Build_Path /= Self.Root.Dir_Name
                       and then not Self.Build_Path.Contains (PN)
                     then
                        Self.Messages.Append
                          (Message.Create
                             (Message.Critical_Error,
                              '"' & String (Self.Build_Path.Dir_Name)
                              & String (PN.Relative_Path (Self.Build_Path))
                              & """ cannot relocate "
                              & (if Human_Name = "" then ""
                                 else Human_Name & ' ')
                              & "directory deeper than relocated build "
                              & "tree,",
                              Sloc => AV));
                     end if;
                  end if;
               end;
            end Check_Directory;

         begin
            if View.Kind = K_Standard
              or else (View.Kind = K_Library
                       and then not View.Is_Externally_Built)
            then
               Check_Directory
                 (PRA.Object_Dir,
                  "object",
                  Project.View.Object_Directory'Access);
            end if;

            if View.Is_Library
              and then not View.Is_Aggregated_In_Library
            then
               Check_Directory
                 (PRA.Library_Dir,
                  "library",
                  Project.View.Library_Directory'Access,
                  Mandatory  => True);

               Check_Directory
                 (PRA.Library_Ali_Dir,
                  "library ALI",
                  Project.View.Library_Ali_Directory'Access);

               if View.Has_Library_Interface
                 or else View.Has_Attribute (PRA.Interfaces)
               then
                  Check_Directory
                    (PRA.Library_Src_Dir,
                     "",
                     Project.View.Library_Src_Directory'Access);
               end if;

               if not View.Attribute (PRA.Library_Name).Is_Defined then
                  Self.Messages.Append
                    (Message.Create
                       (Message.Critical_Error,
                        "attribute Library_Name not declared",
                        Source_Reference.Create (View.Path_Name.Value, 0, 0)));
               end if;
            end if;

            if View.Is_Library
              and then View.Is_Library_Standalone
              and then View.Attribute (PRA.Library_Auto_Init).Is_Defined
            then
               if Boolean'Value
                    (View.Attribute (PRA.Library_Auto_Init).Value.Text)
                 and then not Boolean'Value
                                (View.Attribute
                                   (PRA.Library_Auto_Init_Supported)
                                   .Value
                                   .Text)
               then
                  Self.Messages.Append
                    (Message.Create
                       (Message.Warning,
                        "attribute Library_Auto_Init can not be set to true"
                        & " if Library_Auto_Init_Supported is false",
                        Source_Reference.Create (View.Path_Name.Value, 0, 0)));
               end if;
            end if;

            case View.Kind is
               when K_Standard =>
                  if not View.Is_Aggregated_In_Library then
                     Check_Directory
                       (PRA.Exec_Dir,
                        "exec",
                        Project.View.Executable_Directory'Access);
                  end if;

               when Aggregate_Kind =>
                  for Agg of View.Aggregated loop
                     if Agg.Is_Externally_Built then
                        Self.Messages.Append
                          (Message.Create
                             (Message.Critical_Error,
                              "cannot aggregate externally built project """
                              & String (Agg.Name) & '"',
                              Sloc => View.Attribute (PRA.Project_Files)));
                     elsif Agg.Kind = K_Abstract then
                        declare
                           Non_Empty_Imports : Boolean := False;
                        begin
                           for Imp of
                             Agg.Imports.Union (Agg.Limited_Imports)
                           loop
                              if Imp.Kind /= K_Abstract then
                                 Non_Empty_Imports := True;
                                 exit;
                              end if;
                           end loop;

                           if not Non_Empty_Imports then
                              Self.Messages.Append
                                (Message.Create
                                   (Message.Critical_Error,
                                    "cannot aggregate abstract project """
                                    & String (Agg.Name) & '"',
                                    Sloc =>
                                      View.Attribute (PRA.Project_Files)));
                           end if;
                        end;
                     end if;
                  end loop;

               when K_Abstract =>
                  declare
                     A1 : Attribute.Object;
                     H1 : constant Boolean :=
                            View.Check_Attribute
                              (PRA.Source_Dirs, Result => A1);
                     A2 : Attribute.Object;
                     H2 : constant Boolean :=
                            View.Check_Attribute
                              (PRA.Source_Files, Result => A2);
                     A3 : Attribute.Object;
                     H3 : constant Boolean :=
                            View.Check_Attribute
                              (PRA.Languages, Result => A3);
                  begin
                     if (H1 or else H2 or else H3)
                       and then not (H1 and then A1.Values.Is_Empty)
                       and then not (H2 and then A2.Values.Is_Empty)
                       and then not (H3 and then A3.Values.Is_Empty)
                     then
                        Self.Messages.Append
                          (Message.Create
                             (Message.Critical_Error,
                              "non-empty set of sources can't be defined in an"
                              & " abstract project",
                              Source_Reference.Create
                                (View.Path_Name.Value, 0, 0)));
                     end if;
                  end;

               when others =>
                  null;
            end case;
         end;

         --  Check library attributes validity that do not depend on
         --  the whole closure, such as the library name uniqueness.
         --  To do check on the closure, we first need to ensure that all
         --  views are valid.

         declare
            procedure Check_Library_Is_Standalone (Name : Q_Attribute_Id);

            ---------------------------------
            -- Check_Library_Is_Standalone --
            ---------------------------------

            procedure Check_Library_Is_Standalone (Name : Q_Attribute_Id) is
               Attr : Attribute.Object;
            begin
               if View.Check_Attribute (Name, Result => Attr) then
                  declare
                     SA_Exists : constant Boolean :=
                                   View.Has_Attribute (PRA.Library_Standalone);
                  begin
                     if not SA_Exists
                       or else
                         (SA_Exists and then View.Library_Standalone = No)
                     then
                        Self.Warning
                          ("attribute """ & Image (Name) &
                           """ is only used in standalone libraries",
                           Attr);
                     end if;
                  end;
               end if;
            end Check_Library_Is_Standalone;

         begin
            if View.Is_Library then
               Check_Library_Is_Standalone (PRA.Library_Symbol_File);
               Check_Library_Is_Standalone (PRA.Library_Symbol_Policy);
            end if;
         end;
      end Validity_Check;

   begin
      --  Clear attribute value cache

      for V of Self.Views_Set loop
         View_Internal.Get (V).Clear_Cache;
      end loop;

      declare
         Closure_Found : Boolean := True;
         Closure       : GPR2.View_Ids.Set.Set;
         Position      : GPR2.View_Ids.Set.Cursor;
         Inserted      : Boolean;
      begin
         --  First do a pass on the subtree that starts from root of
         --  projects not part of any aggregates. In case there is an
         --  aggregate, the root project will be an aggregate and after
         --  processing that subtree we are sure that aggregate context is
         --  set correctly.

         for View of Self.Ordered_Views loop
            if not View.Has_Aggregate_Context then
               Set_View (View);
               Closure.Insert (View.Id);

               exit when Has_Critical_Error;
            end if;
         end loop;

         --  Finalize the configuration only after setting the root project
         --  so that if the root is an aggregate, the configuration view can
         --  use its external definition when needed.

         if Self.Has_Configuration then
            Set_View (Self.Conf.Corresponding_View);
         end if;

         --  Now evaluate the remaining views

         if not Has_Critical_Error then
            Closure_Loop :
            loop
               for View of Self.Ordered_Views loop
                  Closure.Insert (View.Id, Position, Inserted);

                  if Inserted then
                     Closure_Found := False;
                     Set_View (View);
                     exit Closure_Loop when Has_Critical_Error;
                  end if;
               end loop;

               exit Closure_Loop when Closure_Found;
               Closure_Found := True;
            end loop Closure_Loop;
         end if;
      end;

      if not Self.Pre_Conf_Mode then
         if not Has_Critical_Error then
            for View of Self.Ordered_Views loop
               --  Finally add a dependency over the runtime view if the view
               --  has Ada language

               declare
                  Data : constant View_Internal.Ref :=
                    View_Internal.Get_RW (View);
               begin
                  if Self.Has_Runtime_Project
                    and then not View.Is_Runtime
                    and then View.Kind in With_Source_Dirs_Kind
                    and then View.Language_Ids.Contains (Ada_Language)
                    and then
                      (Self.Root_Project.Kind /= K_Aggregate
                       or else Data.Context = Aggregate)
                  then
                     Data.Has_Runtime_Dependency := True;

                     for Root of Data.Root_Views loop
                        View_Internal.Get_RW (Self.Runtime).Root_Views.Include
                          (Root);
                     end loop;
                  end if;
               end;

               --  We now have an up-to-date tree, do some validity checks if
               --  there is no issue detected yet.

               Validity_Check (View);
            end loop;
         end if;

         if not Has_Critical_Error then

            --  Now that we know that each view is valid, do cross view checks
            --  for library names uniqueness.

            Check_Library_Names_Are_Unique;
         end if;

         if Self.Messages.Has_Error then
            raise Project_Error
              with Self.Root.Path_Name.String_Value & " semantic error";
         end if;
      end if;
   end Set_Context;

   ---------------------
   -- Set_Environment --
   ---------------------

   procedure Set_Environment
     (Self : in out Object; Environment : GPR2.Environment.Object) is
   begin
      Self.Environment := Environment;
      Self.Search_Paths.Default := Default_Search_Paths (Environment);
      Self.Update_Search_Paths;
   end Set_Environment;

   ------------
   -- Set_KB --
   ------------

   procedure Set_KB (Self : in out Object; KB : GPR2.KB.Object) is
   begin
      Self.Base := KB;
   end Set_KB;

   --------------------------------
   -- Set_Languages_To_Compilers --
   --------------------------------

   procedure Set_Languages_To_Compilers
     (Self                  : in out Object;
     Languages_To_Compilers : Containers.Lang_Value_Map) is
   begin
      Self.Lang_To_Compilers := Languages_To_Compilers;
   end Set_Languages_To_Compilers;

   ------------------
   -- Set_Reporter --
   ------------------

   procedure Set_Reporter
     (Self : in out Object; Reporter : GPR2.Reporter.Object'Class)
   is
   begin
      Self.Reporter_Holder.Replace_Element (Reporter);
   end Set_Reporter;

   ------------
   -- Target --
   ------------

   function Target
     (Self : Object; Canonical : Boolean := False) return Name_Type
   is

      function Normalized (Target : Name_Type) return Name_Type
        with Inline;

      ----------------
      -- Normalized --
      ----------------

      function Normalized (Target : Name_Type) return Name_Type is
      begin
         if Self.Base.Is_Defined then
            declare
               Ret : constant Name_Type :=
                       Self.Base.Normalized_Target (Target);
            begin
               if Ret /= "unknown" then
                  return Ret;
               end if;
            end;
         end if;

         return Target;
      end Normalized;

      TA : Attribute.Object;

   begin
      if Self.Has_Configuration
        and then Self.Configuration.Corresponding_View.Check_Attribute
          ((if Canonical then PRA.Canonical_Target else PRA.Target),
           Result => TA)
      then
         return Name_Type (TA.Value.Text);

      elsif Self.Root.Is_Defined
        and then Self.Root.Check_Attribute (PRA.Target, Result => TA)
      then
         return Name_Type (TA.Value.Text);

      elsif Self.Base.Is_Defined then
         return Normalized (Target_Name);

      else
         --  Target name as specified during the build
         return Target_Name;
      end if;
   end Target;

   ------------------------------
   -- Target_From_Command_Line --
   ------------------------------

   function Target_From_Command_Line
     (Self       : Object;
      Normalized : Boolean := False) return Name_Type
   is
      Target : constant Optional_Name_Type := -Self.Explicit_Target;
   begin
      if Target = No_Name then
         return "all";
      end if;

      if Normalized and then Self.Base.Is_Defined then
         declare
            Ret : constant Name_Type :=
                    Self.Base.Normalized_Target (Target);
         begin
            if Ret /= "unknown" then
               return Ret;
            end if;
         end;
      end if;

      return Target;
   end Target_From_Command_Line;

   ------------
   -- Unload --
   ------------

   procedure Unload
     (Self : in out Object;
      Full : Boolean := True) is
   begin
      if Full then
         GPR2.Project_Parser.Clear_Cache;
         Self.Environment  := Undefined.Environment;
         Self.Search_Paths := Undefined.Search_Paths;
         Self.Base         := Undefined.Base;
      else
         Self.Search_Paths.Appended.Clear;
         Self.Update_Search_Paths;
      end if;

      Self.Self             := Undefined.Self;
      Self.Root             := Undefined.Root;
      Self.Conf             := Undefined.Conf;
      Self.Runtime          := Undefined.Runtime;
      Self.Implicit_With    := Undefined.Implicit_With;
      Self.Build_Path       := Undefined.Build_Path;
      Self.Subdirs          := Undefined.Subdirs;
      Self.Src_Subdirs      := Undefined.Src_Subdirs;
      Self.Check_Shared_Lib := Undefined.Check_Shared_Lib;
      Self.Pre_Conf_Mode    := Undefined.Pre_Conf_Mode;
      Self.Explicit_Target  := Undefined.Explicit_Target;
      Self.File_Reader_Ref  := Undefined.File_Reader_Ref;

      --  Break the reference cycles held by the view caches

      for V of Self.Views_Set loop
         View_Internal.Get (V).Clear_Cache;
      end loop;

      Self.Tree_Db.Unload;
      Self.Messages.Clear;
      Self.Views_Set.Clear;
      Self.View_Ids.Clear;
      Self.View_DAG.Clear;
      Self.Explicit_Runtimes.Clear;
   end Unload;

   --------------------
   -- Update_Context --
   --------------------

   procedure Update_Context
     (Context     : in out GPR2.Context.Object;
      Externals   : Containers.External_Name_Set;
      Environment : GPR2.Environment.Object) is
   begin
      for External of Externals loop
         declare
            External_Value : constant String :=
                               Environment.Value
                                 (String (External), "");
            Position       : GPR2.Context.Key_Value.Cursor;
            Inserted       : Boolean;
         begin
            if External_Value /= "" then
               --  The external is not present in the current context. Try to
               --  fetch its value from the environment and insert it in the
               --  context.

               Context.Insert (External, External_Value, Position, Inserted);
            end if;
         end;
      end loop;
   end Update_Context;

   --------------------------------------------
   -- Update_Project_Search_Path_From_Config --
   --------------------------------------------

   procedure Update_Project_Search_Path_From_Config
     (Self : in out Object;
      Conf : Project.Configuration.Object)
   is
      use OS_Lib;

      Drivers      : Project.Attribute.Set.Object;

      PATH         : constant String := Self.Environment.Value ("PATH");
      PATH_Subs    : String_Split.Slice_Set;

      Given_Target : Project.Attribute.Object;
      Canon_Target : Project.Attribute.Object;
      Canon_Set    : Boolean;
      Given_Set    : Boolean;
      Unique       : Containers.Filename_Set;

      function Is_Bin_Path (T_Path : String) return Boolean;

      procedure Append (Dir : String);

      ------------
      -- Append --
      ------------

      procedure Append (Dir : String) is
         Position : Containers.Filename_Type_Set.Cursor;
         Inserted : Boolean;
      begin
         Unique.Insert (Filename_Type (Dir), Position, Inserted);

         if Inserted then
            Append_Search_Paths
              (Self, Path_Name.Create_Directory (Filename_Type (Dir)));
         end if;
      end Append;

      -----------------
      -- Is_Bin_Path --
      -----------------

      function Is_Bin_Path (T_Path : String) return Boolean is
      begin
         return Directories.Simple_Name (T_Path) = "bin";
      exception
         when IO_Exceptions.Name_Error =>
            return False;
      end Is_Bin_Path;

   begin
      if not Conf.Corresponding_View.Has_Package (Registry.Pack.Compiler) then
         return;
      end if;

      Canon_Set := Conf.Corresponding_View.Check_Attribute
                     (PRA.Canonical_Target, Result => Canon_Target);

      Given_Set := Conf.Corresponding_View.Check_Attribute
                     (PRA.Target, Result => Given_Target);

      String_Split.Create
        (PATH_Subs,
         PATH,
         (1 => Path_Separator),
         String_Split.Multiple);

      Drivers := Conf.Corresponding_View.Attributes (PRA.Compiler.Driver);

      --  We need to arrange toolchains in the order of appearance on PATH

      for Sub of PATH_Subs loop
         if Is_Bin_Path (Sub) then
            for Driver of Drivers loop
               if Driver.Value.Text /= "" then
                  declare
                     Driver_Dir    : constant String :=
                                       Normalize_Pathname
                                         (Directories.Containing_Directory
                                            (String (Driver.Value.Text)),
                                          Case_Sensitive => False);
                     Toolchain_Dir : constant String :=
                                       Directories.Containing_Directory
                                         (Driver_Dir);
                     Index         : constant Language_Id :=
                                       +Name_Type (Driver.Index.Value);
                  begin
                     if Driver_Dir =
                       Normalize_Pathname (Sub, Case_Sensitive => False)
                     then
                        if Given_Set then
                           --  We only care for runtime if it is a simple
                           --  name. Runtime specific names go with explicitly
                           --  specified target (if it has been specified).

                           if Conf.Runtime (Index) /= No_Name
                             and then not
                               (for some C of Conf.Runtime (Index) =>
                                      C in '/' | '\')
                           then
                              Append
                                (Toolchain_Dir
                                 & Directory_Separator
                                 & (String (Given_Target.Value.Text))
                                 & Directory_Separator
                                 & String (Conf.Runtime (Index))
                                 & Directory_Separator
                                 & "share"
                                 & Directory_Separator
                                 & "gpr");
                              Append
                                (Toolchain_Dir
                                 & Directory_Separator
                                 & (String (Given_Target.Value.Text))
                                 & Directory_Separator
                                 & String (Conf.Runtime (Index))
                                 & Directory_Separator
                                 & "lib"
                                 & Directory_Separator
                                 & "gnat");
                           end if;

                           --  Explicitly specified target may be not in
                           --  canonical form.

                           Append
                             (Toolchain_Dir
                              & Directory_Separator
                              & (String (Given_Target.Value.Text))
                              & Directory_Separator
                              & "share"
                              & Directory_Separator
                              & "gpr");
                           Append
                             (Toolchain_Dir
                              & Directory_Separator
                              & (String (Given_Target.Value.Text))
                              & Directory_Separator
                              & "lib"
                              & Directory_Separator
                              & "gnat");
                        end if;

                        if Canon_Set then
                           --  Old cgpr files can miss Canonical_Target

                           Append
                             (Toolchain_Dir
                              & Directory_Separator
                              & (String (Canon_Target.Value.Text))
                              & Directory_Separator
                              & "share"
                              & Directory_Separator
                              & "gpr");
                           Append
                             (Toolchain_Dir
                              & Directory_Separator
                              & (String (Canon_Target.Value.Text))
                              & Directory_Separator
                              & "lib"
                              & Directory_Separator
                              & "gnat");
                        end if;

                        Append
                          (Toolchain_Dir
                           & Directory_Separator
                           & "share"
                           & Directory_Separator
                           & "gpr");
                        Append
                          (Toolchain_Dir
                           & Directory_Separator
                           & "lib"
                           & Directory_Separator
                           & "gnat");
                     end if;
                  end;
               end if;
            end loop;
         end if;
      end loop;
   end Update_Project_Search_Path_From_Config;

   -------------------------
   -- Update_Search_Paths --
   -------------------------

   procedure Update_Search_Paths (Self : in out Object) is
   begin
      Self.Search_Paths.All_Paths := Self.Search_Paths.Registered;

      for P of To_Path_Name_Set (Self.Search_Paths.Default) loop
         Self.Search_Paths.All_Paths.Append (P);
      end loop;

      for P of Self.Search_Paths.Appended loop
         Self.Search_Paths.All_Paths.Append (P);
      end loop;
   end Update_Search_Paths;

   --------------------
   -- Update_Sources --
   --------------------

   procedure Update_Sources
     (Self           : Object;
      Option         : Source_Info_Option := Sources_Units;
      Messages       : out GPR2.Log.Object;
      Matching_Units : Boolean := True) is
   begin
      Self.Tree_Db.Ref.Refresh (Option, Messages, Matching_Units);
   end Update_Sources;

   -------------
   -- Warning --
   -------------

   procedure Warning
     (Self : in out Object;
      Msg  : String;
      Sloc : Source_Reference.Object'Class) is
   begin
      Self.Messages.Append (Message.Create (Message.Warning, Msg, Sloc));
   end Warning;

begin
   --  Export routines to View_Internals to avoid cyclic dependencies

   View_Internal.Register    := Register_View'Access;

end GPR2.Tree_Internal;
