--
--  Copyright (C) 2025, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Containers.Vectors;

with GNATCOLL.Directed_Graph;
with GNATCOLL.Traces;

with GPR2.Build.Actions.Process.Ada_Bind;
with GPR2.Build.Actions.Process.Archive_Table_List;
with GPR2.Build.Actions.Process.Cargo_Build;
with GPR2.Build.Actions.Process.Cargo_Metadata;
with GPR2.Build.Actions.Process.Compile.Ada;
with GPR2.Build.Actions.Process.Link;
with GPR2.Build.Actions.Process.Link_Options_Insert;
with GPR2.Build.Actions.Process.Link.Partial;
with GPR2.Build.Actions.Process.Post_Bind;
with GPR2.Build.Actions.Thread.Lib_Copy;
use GPR2.Build.Actions.Process;
use GPR2.Build.Actions.Thread;
with GPR2.Build.Actions.Sets;
with GPR2.Build.Artifacts;
with GPR2.Build.Artifacts.Library;
with GPR2.Build.Artifacts.Files;
with GPR2.Build.Artifacts.Object_File;
pragma Warnings (Off);
with GPR2.Build.Compilation_Unit.Maps;
with GPR2.Build.Source.Sets;
pragma Warnings (On);
with GPR2.Build.Tree_Db;
with GPR2.Message;
with GPR2.Path_Name;
with GPR2.Project.Attribute;
with GPR2.Project.Attribute_Index;
with GPR2.Project.Registry.Attribute;
with GPR2.Project.View.Set;
with GPR2.Project.View.Vector;
with GPR2.Source_Reference;
with GPR2.View_Ids.Set;

package body GPR2.Build.Actions_Population is

   Traces : constant GNATCOLL.Traces.Trace_Handle :=
              GNATCOLL.Traces.Create ("GPR.BUILD.ACTIONS_POPULATION",
                                      GNATCOLL.Traces.Off);

   --  Some notes on the initial DAG population:
   --  First step, population of libraries for the tree:
   --  - the output artifacts is created and added to the tree
   --  - proper link or archive operation is created for the libs
   --  - the list of objects that belong the lib is created
   --    * corresponding compilation actions are populatedw

   package PRA renames GPR2.Project.Registry.Attribute;
   package PAI renames GPR2.Project.Attribute_Index;

   type Link_Array is
     array (Positive range <>) of Link.Object;

   type Bind_Array is
     array (Positive range <>) of Ada_Bind.Object;

   package Library_Helper is

      type Object is tagged record
         View                : GPR2.Project.View.Object;
         Bind                : Ada_Bind.Object;
         Static_Libs_Deps    : GPR2.View_Ids.Set.Set;
         Shared_Libs_Deps    : GPR2.View_Ids.Set.Set;
         Link_Options_Insert : Actions.Process.Link_Options_Insert.Object;
         Partial_Link        : Link.Partial.Object;
         Main_Link           : Link.Object;
         Cargo_Metadata_Act  : Actions.Process.Cargo_Metadata.Object;
         --  Set when the library is a Rust project managed by Cargo.
      end record;

      function Initial_Link_Action
        (Self : in out Object) return Link.Object'Class;

      function Final_Link_Action
        (Self : Object) return Link.Object'Class;

   private

      function Initial_Link_Action
        (Self : in out Object) return Link.Object'Class
      is (if Self.Partial_Link.Is_Defined
          then Self.Partial_Link
          else Self.Main_Link);

      function Final_Link_Action
        (Self : Object) return Link.Object'Class
      is (Self.Main_Link);

   end Library_Helper;

   package LH renames Library_Helper;
   use type LH.Object;

   package View_Id_Library_Map is new Ada.Containers.Ordered_Maps
     (Key_Type     => View_Ids.View_Id,
      Element_Type => LH.Object,
      "<"          => View_Ids."<");
   package Library_Vector is new Ada.Containers.Vectors
     (Positive, LH.Object);

   package Library_Map is
      function Order_Libs
        (Root_Libs : View_Ids.Set.Set;
         Cache     : View_Id_Library_Map.Map;
         Has_Cycle : out Boolean) return Library_Vector.Vector;
      --  Order only Root_Libs, using their static and shared dependencies to
      --  determine the order between members of that set. If the dependency
      --  graph has a cycle, set Has_Cycle and return the libraries in map
      --  order instead.

      procedure Append_Missing
        (Ordered_Libs    : in out Library_Vector.Vector;
         Additional_Libs : View_Ids.Set.Set;
         Cache           : View_Id_Library_Map.Map);
      --  Append libraries not already in Ordered_Libs

   private

      use GNATCOLL.Directed_Graph;

      package View_Node_Map is new Ada.Containers.Ordered_Maps
        (Key_Type     => View_Ids.View_Id,
         Element_Type => GNATCOLL.Directed_Graph.Node_Id,
         "<"          => View_Ids."<",
         "="          => GNATCOLL.Directed_Graph."=");
      package Node_View_Map is new Ada.Containers.Ordered_Maps
        (Key_Type     => GNATCOLL.Directed_Graph.Node_Id,
         Element_Type => View_Ids.View_Id,
         "<"          => GNATCOLL.Directed_Graph."<",
         "="          => View_Ids."=");

      type Map is tagged limited record
         DAG     : Directed_Graph;
         To_Node : View_Node_Map.Map;
         To_View : Node_View_Map.Map;
         Values  : View_Id_Library_Map.Map;
      end record;

      procedure Include
        (Self    : in out Map;
         Element : LH.Object);

      procedure Add_Successor
        (Self      : in out Map;
         Key       : GPR2.Project.View.Object;
         Successor : GPR2.Project.View.Object);

      function Serialize
        (Self       : in out Map;
         Has_Circle :    out Boolean) return Library_Vector.Vector;
   end Library_Map;

   function Populate_Library
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      View                  : GPR2.Project.View.Object;
      Options               : Build.Options.Build_Options;
      Cache                 : in out View_Id_Library_Map.Map;
      SAL_Closure           : in out Boolean;
      With_Externally_Built : Boolean) return Boolean;
   --  If previous is set, it indicates the previously withed lib for the
   --  view that populates its library dependencies. This is used to keep the
   --  proper topological order of the withed libraries (and thus proper
   --  symbol resolutions)

   function As_Unit_Location
     (Basename       : Value_Type;
      Index          : Unit_Index;
      View           : GPR2.Project.View.Object;
      Options        : Build.Options.Build_Options;
      Error_Reported : out Boolean)
      return Compilation_Unit.Unit_Location_Vector;

   function Populate_All
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      View                  : GPR2.Project.View.Object;
      Single_View           : Boolean;
      Options               : Build.Options.Build_Options;
      Populated             : in out View_Ids.Set.Set;
      With_Externally_Built : Boolean) return Boolean;
   --  Populated holds the views whose sources have already been turned into
   --  compilation actions. In an aggregate project the namespace roots share
   --  most of their closure, so without it each shared view is processed once
   --  per root and all but the first are dropped by Add_Action.

   function Populate_Mains
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      View                  : GPR2.Project.View.Object;
      Mains                 : GPR2.Build.Compilation_Unit.Unit_Location_Vector;
      Options               : Build.Options.Build_Options;
      With_Externally_Built : Boolean) return Boolean;

   function Populate_Cargo_Metadata
     (Tree_Db     : GPR2.Build.Tree_Db.Object_Access;
      View        : GPR2.Project.View.Object;
      Cache       : View_Id_Library_Map.Map;
      Static_Libs : View_Ids.Set.Set;
      Shared_Libs : View_Ids.Set.Set;
      Act         : in out Actions.Process.Cargo_Metadata.Object;
      Mains       : Compilation_Unit.Unit_Location_Vector :=
                      Compilation_Unit.Empty_Vector)
      return Boolean;
   --  Create the Cargo_Metadata action for the Rust view View, and wire the
   --  library dependencies Static_Libs and Shared_Libs to it.
   --  Mains names the mains explicitly asked to build, if any.
   --
   --  Cargo drives the whole build, so this is the only action a Rust view
   --  gets while the tree is populated, whether it produces a library or an
   --  executable. The Cargo build itself is created later, by Post_Execution,
   --  once "cargo metadata" has reported what the package builds and where.
   --  The dependencies are wired here and carried over there, because the
   --  action that consumes them does not exist yet.

   function Populate_Rust_Executable
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      View                  : GPR2.Project.View.Object;
      Mains                 : GPR2.Build.Compilation_Unit.Unit_Location_Vector;
      Options               : Build.Options.Build_Options;
      With_Externally_Built : Boolean) return Boolean;
   --  Populate actions for a standard view whose sole language is Rust.
   --  Mains names the mains explicitly asked to build, if any.
   --  Creates a single Cargo_Metadata action and wires library dependencies
   --  as its inputs. The Cargo build itself is created by that action once
   --  "cargo metadata" has reported what the package really builds.

   function Check_Linkable_By_Cargo
     (Tree_Db : GPR2.Build.Tree_Db.Object_Access;
      View    : GPR2.Project.View.Object;
      Dep     : GPR2.Project.View.Object) return Boolean;
   --  Whether Cargo can link View against the library dependency Dep, which
   --  means Dep is encapsulated, or holds no Ada at all. Reports why not
   --  when it cannot, so a False result is already diagnosed.
   --
   --  Cargo is handed the library file and nothing else: the binder options
   --  and the archive table that the GPR2 link action derives from a view do
   --  not reach it. An Ada library therefore has to be encapsulated, the one
   --  kind that carries both its elaboration code and the Ada runtime;
   --  anything else would be linked without them. A library holding no Ada
   --  needs neither, so it qualifies whatever its kind. The restriction is
   --  not one of Cargo but of what the artifact model carries today.

   function Mains_Of
     (Mains : Compilation_Unit.Unit_Location_Vector;
      View  : GPR2.Project.View.Object)
      return Compilation_Unit.Unit_Location_Vector;
   --  The entries of Mains that belong to View.
   --
   --  Mains holds what was named on the command line, for the whole tree, so
   --  a main selected in one view says nothing about another. Testing the
   --  vector as a whole would have every Rust view take itself as asked for,
   --  and a view with no entry of its own would then find its selection empty
   --  and build every binary its package declares.

   function Populate_Withed_Projects
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      Options               : Build.Options.Build_Options;
      Closure               : in out GPR2.Project.View.Set.Object;
      Cache                 : in out View_Id_Library_Map.Map;
      Static_Lib_Closure    : out View_Ids.Set.Set;
      Shared_Lib_Closure    : out View_Ids.Set.Set;
      Has_SAL               : in out Boolean;
      With_Externally_Built : Boolean) return Boolean;
   --  Handle the population of withed projects
   --  Closure will contain the list of withed standard views
   --  Libs is the list of withed libraries

   package body Library_Map is

      procedure Initialize
        (Self : out Map;
         Root_Libs : View_Ids.Set.Set;
         Cache     : View_Id_Library_Map.Map);

      -------------------
      -- Add_Successor --
      -------------------

      procedure Add_Successor
        (Self      : in out Map;
         Key       : GPR2.Project.View.Object;
         Successor : GPR2.Project.View.Object)
      is
         From : constant Node_Id := Self.To_Node.Element (Key.Id);
         Succ : constant Node_Id := Self.To_Node.Element (Successor.Id);
      begin
         if Succ /= From then
            Self.DAG.Add_Predecessor (Succ, From);
         end if;
      end Add_Successor;

      --------------------
      -- Append_Missing --
      --------------------

      procedure Append_Missing
        (Ordered_Libs    : in out Library_Vector.Vector;
         Additional_Libs : View_Ids.Set.Set;
         Cache           : View_Id_Library_Map.Map)
      is
         Seen : View_Ids.Set.Set;
      begin
         for Lib of Ordered_Libs loop
            Seen.Include (Lib.View.Id);
         end loop;

         for Id of Additional_Libs loop
            if not Seen.Contains (Id) then
               Ordered_Libs.Append (Cache.Element (Id));
               Seen.Include (Id);
            end if;
         end loop;
      end Append_Missing;

      -------------
      -- Include --
      -------------

      procedure Include
        (Self    : in out Map;
         Element : LH.Object)
      is
         New_Node : Node_Id;
      begin
         if not Self.Values.Contains (Element.View.Id) then
            New_Node := Self.DAG.Add_Node;
            Self.To_Node.Insert (Element.View.Id, New_Node);
            Self.To_View.Insert (New_Node, Element.View.Id);
            Self.Values.Insert (Element.View.Id, Element);
         end if;
      end Include;

      ----------------
      -- Initialize --
      ----------------

      procedure Initialize
        (Self : out Map;
         Root_Libs : View_Ids.Set.Set;
         Cache     : View_Id_Library_Map.Map) is
      begin
         --  Create every node before adding edges

         for Id of Root_Libs loop
            Self.Include (Cache.Element (Id));
         end loop;

         for Id of Root_Libs loop
            declare
               Lib : constant LH.Object :=
                       Cache.Element (Id);
               Sub : LH.Object;
            begin
               for V_Id of Lib.Static_Libs_Deps.Union
                 (Lib.Shared_Libs_Deps)
               loop
                  if Root_Libs.Contains (V_Id) then
                     Sub := Cache.Element (V_Id);
                     Self.Add_Successor (Lib.View, Sub.View);
                  end if;
               end loop;
            end;
         end loop;
      end Initialize;

      ----------------
      -- Order_Libs --
      ----------------

      function Order_Libs
        (Root_Libs : View_Ids.Set.Set;
         Cache     : View_Id_Library_Map.Map;
         Has_Cycle : out Boolean) return Library_Vector.Vector
      is
         Self : Map;
      begin
         Self.Initialize (Root_Libs, Cache);

         return Self.Serialize (Has_Cycle);
      end Order_Libs;

      ---------------
      -- Serialize --
      ---------------

      function Serialize
        (Self       : in out Map;
         Has_Circle : out Boolean) return Library_Vector.Vector
      is
         Node : Node_Id;
      begin
         Has_Circle := False;

         return Result : Library_Vector.Vector do
            Self.DAG.Start_Iterator;

            while Self.DAG.Next (Node) loop
               Result.Append (Self.Values (Self.To_View (Node)));
            end loop;
         end return;

      exception
         when GNATCOLL.Directed_Graph.DG_Error =>
            Traces.Trace
              ("Circular dependency detected in the library dependencies, " &
                 "will use --start-group/--end-group");
            Has_Circle := True;

            return Result : Library_Vector.Vector do
               for Lib of Self.Values loop
                  Result.Append (Lib);
               end loop;
            end return;
      end Serialize;

   end Library_Map;

   ----------------------
   -- As_Unit_Location --
   ----------------------

   function As_Unit_Location
     (Basename       : Value_Type;
      Index          : Unit_Index;
      View           : GPR2.Project.View.Object;
      Options        : Build.Options.Build_Options;
      Error_Reported : out Boolean)
      return Compilation_Unit.Unit_Location_Vector
   is
      use Compilation_Unit;
      use type GPR2.Path_Name.Object;

      Src       : GPR2.Build.Source.Object;
      Tree_Db   : constant GPR2.Build.Tree_Db.Object_Access :=
                    View.Tree.Artifacts_Database;
      Res       : Unit_Location_Vector;
      SN        : constant Simple_Name :=
                    Path_Name.Simple_Name (Filename_Type (Basename));
      Full      : Path_Name.Object;
      Ambiguous : Boolean := False;

   begin
      Error_Reported := False;

      if Filename_Optional (SN) /= Filename_Optional (Basename) then
         --  The parameter is not a simple name, so check for a relative
         --  path.
         Full := Path_Name.Create_File (Filename_Type (Basename));
         Src := View.Visible_Source (Full);

         if not Src.Is_Defined then
            --  If the source is still not defined, then try to resolve
            --  potential symbolic links.
            Full := Path_Name.Create_File
              (Filename_Type (Basename), Resolve_Links => True);
            Src := View.Visible_Source (Full);
         end if;

      else
         Src := View.Visible_Source (SN, Ambiguous);
      end if;

      if not Src.Is_Defined then
         for Driver of View.Attributes (PRA.Compiler.Driver) loop
            --  Check all languages that have a compiler driver
            declare
               Lang : constant Language_Id :=
                        +Name_Type
                          (GPR2.Project.Attribute.Index (Driver).Value);
            begin
               Src := View.Visible_Source
                 (View.Suffixed_Simple_Name (String (SN), Lang), Ambiguous);

               exit when Src.Is_Defined;

               --  Ada also accepts specs as main
               if Lang = Ada_Language then
                  Src := View.Visible_Source
                    (SN & Simple_Name
                       (View.Attribute
                            (PRA.Naming.Spec_Suffix,
                             PAI.Create (Ada_Language)).Value.Text),
                     Ambiguous);
               end if;
            end;

            exit when Src.Is_Defined;
         end loop;
      end if;

      if not Src.Is_Defined then
         return Compilation_Unit.Empty_Vector;
      end if;

      if Src.Is_Defined
        and then Filename_Type (SN) /= Filename_Type (Basename)
      then
         --  Input was not a simple_name but a relative path, check that we
         --  have the right source, otherwise this means the source is not
         --  visible.

         declare
            Path : constant Path_Name.Object :=
                     GPR2.Path_Name.Create_File (Filename_Type (Basename));

         begin
            if Path /= Src.Path_Name then
               declare
                  SPath : constant Path_Name.Object :=
                            GPR2.Path_Name.Create_File
                              (Filename_Type (Basename),
                               Resolve_Links => True);

               begin
                  if SPath /= Src.Path_Name then
                     return Compilation_Unit.Empty_Vector;
                  end if;
               end;
            end if;
         end;
      end if;

      if Ambiguous then
         Tree_Db.Reporter.Report
           (Message.Create
              (Message.Critical_Error,
               "multiple sources were found for: """ &
                 Basename & '"',
               Source_Reference.Create (View.Path_Name.Value, 0, 0)));
         Error_Reported := True;

         return Compilation_Unit.Empty_Vector;
      end if;

      if Index /= No_Index then
         if not Src.Has_Units then
            Tree_Db.Reporter.Report
              (Message.Create
                 (Message.Critical_Error,
                  "unit index specified with a non unit-based source",
                  Source_Reference.Create (Src.Path_Name.Value, 0, 0)));
            Error_Reported := True;

            return Compilation_Unit.Empty_Vector;

         elsif not Src.Has_Unit_At (Index) then
            Tree_Db.Reporter.Report
              (Message.Create
                 (Message.Critical_Error,
                  " no unit for the index" & Index'Image,
                  Source_Reference.Create (Src.Path_Name.Value, 0, 0)));
            Error_Reported := True;

            return Compilation_Unit.Empty_Vector;
         end if;
      end if;

      if Src.Owning_View.Is_Library
        and then not Options.Unique_Compilation
        and then not Options.Unique_Compilation_Recursive
        and then (not Options.Restricted_Build_Phase
                  or else Options.Bind_Phase_Mandated
                  or else Options.Link_Phase_Mandated)
      then
         Tree_Db.Reporter.Report
           (Message.Create
              (Message.Critical_Error,
               "main cannot be a source of a library project: """ &
                 Basename & '"',
               Source_Reference.Create
                 (Src.Owning_View.Path_Name.Value, 0, 0)));
         Error_Reported := True;

         return Compilation_Unit.Empty_Vector;
      end if;

      if Src.Has_Units
        and then not Src.Has_Single_Unit
        and then Index = No_Index
      then
         for U of Src.Units loop
            Res.Append
              (Unit_Location'(View   => Src.Owning_View,
                              Source => Src.Path_Name,
                              Index  => U.Index));
         end loop;

      else
         Res.Append
           (Unit_Location'(View   => Src.Owning_View,
                           Source => Src.Path_Name,
                           Index  => Index));
      end if;

      return Res;
   end As_Unit_Location;

   -----------------------------
   -- Check_Linkable_By_Cargo --
   -----------------------------

   function Check_Linkable_By_Cargo
     (Tree_Db : GPR2.Build.Tree_Db.Object_Access;
      View    : GPR2.Project.View.Object;
      Dep     : GPR2.Project.View.Object) return Boolean
   is
      use GPR2.Project;

      Holds_Ada : constant Boolean :=
        Dep.Has_Source_Of_Language (Ada_Language)
        or else (Dep.Kind = K_Aggregate_Library
                 and then (for some Agg of Dep.Aggregated =>
                             Agg.Has_Source_Of_Language (Ada_Language)));
   begin
      if not Holds_Ada
        or else Dep.Library_Standalone = Encapsulated
      then
         return True;
      end if;

      Tree_Db.Reporter.Report
        (Message.Create
           (Message.Critical_Error,
            "project " & String (View.Name) & " is built by Cargo and "
            & "cannot link against Ada library " & String (Dep.Name)
            & ", which is not encapsulated: Cargo is handed the library "
            & "file alone, without the elaboration code and the Ada "
            & "runtime a GPR link would add; declare "
            & "Library_Standalone as ""encapsulated"" in "
            & String (Dep.Path_Name.Simple_Name),
            Source_Reference.Create (View.Path_Name.Value, 0, 0)));

      return False;
   end Check_Linkable_By_Cargo;

   --------------
   -- Mains_Of --
   --------------

   function Mains_Of
     (Mains : Compilation_Unit.Unit_Location_Vector;
      View  : GPR2.Project.View.Object)
      return Compilation_Unit.Unit_Location_Vector
   is
      use type GPR2.View_Ids.View_Id;

      Result : Compilation_Unit.Unit_Location_Vector;
   begin
      for Loc of Mains loop
         if Loc.View.Id = View.Id then
            Result.Append (Loc);
         end if;
      end loop;

      return Result;
   end Mains_Of;

   ----------------------
   -- Populate_Actions --
   ----------------------

   function Populate_Actions
     (Tree                   : GPR2.Project.Tree.Object;
      Options                : GPR2.Build.Options.Build_Options;
      With_Static_Completion : Boolean := False;
      With_Externally_Built  : Boolean := False;
      Populate_Mains_Only    : Boolean := False) return Boolean

   is
      Tree_Db     : GPR2.Build.Tree_Db.Object_Access renames
                      Tree.Artifacts_Database;
      Result      : Boolean := True;
      Visited     : View_Ids.Set.Set;
      Populated   : View_Ids.Set.Set;
      --  The views already turned into compilation actions, shared by all the
      --  namespace roots (see Populate_All).
      Pos         : View_Ids.Set.Cursor;
      Inserted    : Boolean;
      Cache       : View_Id_Library_Map.Map;
      Static_Libs : View_Ids.Set.Set;
      Shared_Libs : View_Ids.Set.Set;
      Src         : GPR2.Build.Source.Object;
      Mains       : GPR2.Build.Compilation_Unit.Unit_Location_Vector;
      To_Remove   : Actions.Sets.Set;
      Has_Error   : Boolean;
      Has_SAL     : Boolean := False;
      Closure     : GPR2.Project.View.Set.Object;
      use type Ada.Containers.Count_Type;

   begin
      Tree_Db.Set_Build_Options (Options);

      --  Lookup the source(s) given explicitly on the command line, if any

      Inserted := False;

      Mains := Resolve_Mains_From_Options
        (Tree, Options, Has_Error);

      if Has_Error then
         return False;
      end if;

      --  Check if we need to generate the mapping file for mains, and perform
      --  verifications that all parameters are correct in the given context

      if Options.Create_Map_File then
         declare
            Attr           : constant GPR2.Project.Attribute.Object :=
                               Tree.Configuration.Corresponding_View.Attribute
                                 (PRA.Linker.Map_File_Option);
            Multiple_Mains : Boolean := False;
         begin
            --  Check if there's support from the linker, and then check that
            --  we have a main to link

            if not Attr.Is_Defined or else Attr.Values.Is_Empty then
               pragma Annotate (Xcov, Exempt_On, "defensive code");
               Tree_Db.Reporter.Report
                 ("error: selected linker does not allow creating a map file",
                  To_Stderr => True,
                  Level     => GPR2.Message.Important);
               return False;
               pragma Annotate (Xcov, Exempt_Off);

            elsif Options.Mapping_File_Name /= Null_Unbounded_String then
               if Mains.Length > 1 then
                  Multiple_Mains := True;

               elsif Mains.Length = 0 then
                  for V of Tree.Namespace_Root_Projects loop
                     if V.Has_Mains and then V.Mains.Length > 1 then
                        Multiple_Mains := True;
                     end if;
                  end loop;
               end if;

               if Multiple_Mains then
                  Tree_Db.Reporter.Report
                    ("error: map file name is specified while there are " &
                       "multiple mains",
                     To_Stderr => True,
                     Level     => GPR2.Message.Important);

                  return False;
               end if;
            end if;
         end;
      end if;

      for V of Tree.Namespace_Root_Projects loop
         Visited.Insert (V.Id, Pos, Inserted);

         if Inserted then
            if Options.Unique_Compilation
              or else Options.Unique_Compilation_Recursive
            then
               -----------------------
               --  Handle -u and -U --
               -----------------------

               if Mains.Is_Empty then
                  if not Populate_Mains_Only then
                  --  compile all sources, recursively in case -U is set
                     if Options.Unique_Compilation then
                        Result := Populate_All
                        (Tree_Db, V, True, Options, Populated,
                         With_Externally_Built);

                     else
                        for C of V.Closure (True, False, True) loop
                           Result := Populate_All
                           (Tree_Db, C, True, Options, Populated,
                            With_Externally_Built);
                           exit when not Result;
                        end loop;
                     end if;
                  end if;
               else
                  --  Only compile the given sources.
                  --
                  --  When both the spec and the body of the same unit are
                  --  named on the command line (e.g. "-u foo.ads foo.adb"),
                  --  only the unit's Main_Part must actually be compiled:
                  --  Object_File is always derived from Main_Part, so
                  --  creating one Compile.Ada action per named source would
                  --  produce two actions targeting the same object file,
                  --  which Tree_Db.Add_Action rightly rejects as a
                  --  conflicting output. A lone "-u foo.ads" (without
                  --  foo.adb) must still compile the spec alone, so the
                  --  filtering below only applies when a unit is named more
                  --  than once.

                  declare
                     Spec_Units : GPR2.Containers.Name_Set;
                     Body_Units : GPR2.Containers.Name_Set;
                  begin
                     --  First pass: record, for each named unit, whether
                     --  its spec and/or its body was explicitly given.

                     for M of Mains loop
                        Src := V.Visible_Source (M.Source);

                        if Src.Is_Defined
                          and then Src.Language = Ada_Language
                          and then Src.Kind (M.Index) /= S_Separate
                        then
                           case Src.Kind (M.Index) is
                              when S_Spec =>
                                 Spec_Units.Include
                                   (Src.Unit (M.Index).Name);
                              when S_Body =>
                                 Body_Units.Include
                                   (Src.Unit (M.Index).Name);
                              when others =>
                                 null;
                           end case;
                        end if;
                     end loop;

                     --  Second pass: create the compile actions, skipping
                     --  the non-Main_Part entry whenever both parts of a
                     --  unit were named.

                     for M of Mains loop
                        Src := V.Visible_Source (M.Source);

                        --  Src may not be part of the current subtree

                        if Src.Is_Defined then
                           if Src.Language = Ada_Language then
                              declare
                                 Unit_Name : constant Name_Type :=
                                               Src.Unit (M.Index).Name;
                                 Unit      : constant
                                   Compilation_Unit.Object :=
                                     V.Unit (Unit_Name);
                                 Kind      : constant Valid_Unit_Kind :=
                                               Src.Kind (M.Index);
                                 Skip      : Boolean := False;
                              begin
                                 if Kind /= S_Separate
                                   and then Spec_Units.Contains (Unit_Name)
                                   and then Body_Units.Contains (Unit_Name)
                                   and then Kind /= Unit.Main_Part
                                 then
                                    --  Both spec and body were named on
                                    --  the command line: only the
                                    --  Main_Part (the body) is compiled.

                                    Skip := True;
                                 end if;

                                 if not Skip then
                                    declare
                                       Comp : Compile.Ada.Object;
                                    begin
                                       --  Compile exactly the source named
                                       --  on the command line: when the
                                       --  spec is given alone, compile the
                                       --  spec even if the unit also has a
                                       --  body. When a separate is given,
                                       --  compile the separate

                                       Comp.Initialize
                                         (Unit,
                                          Kind,
                                          (if Kind = S_Separate
                                           then Src.Unit (M.Index)
                                                  .Separate_Name
                                           else No_Name));

                                       if not Tree_Db.Add_Action (Comp) then
                                          return False;
                                       end if;
                                    end;
                                 end if;
                              end;

                           else
                              declare
                                 Comp : Compile.Object;
                              begin
                                 Comp.Initialize (Src);

                                 if not Tree_Db.Add_Action (Comp) then
                                    return False;
                                 end if;
                              end;
                           end if;
                        end if;
                     end loop;
                  end;
               end if;

            else
               --------------------------
               --  Handle general case --
               --------------------------

               case V.Kind is
                  when K_Standard | K_Abstract =>
                     if V.Language_Ids.Contains (Rust_Language) then
                        declare
                           Wanted : constant Boolean :=
                             (if Mains.Is_Empty
                              then V.Has_Mains
                                   or else not Populate_Mains_Only
                              else not Mains_Of (Mains, V).Is_Empty);
                           --  If no main has been specified, it means that
                           --  each Rust view is free to manage their own
                           --  build.
                           --  If mains have been specified, we need to check
                           --  first if the wanted mains are part of this view.

                        begin
                           if Wanted then
                              Result := Populate_Rust_Executable
                                (Tree_Db, V, Mains, Options,
                                 With_Externally_Built);
                           end if;
                        end;
                     elsif V.Has_Mains or else not Mains.Is_Empty then
                        Result := Populate_Mains
                          (Tree_Db, V, Mains, Options, With_Externally_Built);
                     elsif not Populate_Mains_Only then
                        Result := Populate_All
                          (Tree_Db, V, False, Options, Populated,
                           With_Externally_Built);
                     end if;

                  when K_Library | K_Aggregate_Library =>
                     if not Populate_Mains_Only then
                        Result :=
                          Populate_Library
                            (Tree_Db, V, Options, Cache, Has_SAL,
                             With_Externally_Built);
                     end if;

                  when others =>
                     if not Populate_Mains_Only then

                        Closure.Include (V);
                        Result := Populate_Withed_Projects
                        (Tree_Db, Options, Closure, Cache,
                           Static_Libs, Shared_Libs, Has_SAL,
                           With_Externally_Built);
                     end if;
               end case;
            end if;
         end if;

         if not Result then
            return False;
         end if;
      end loop;

      if not Options.Unique_Compilation
        and then not Options.Unique_Compilation_Recursive
      then
         Result := Tree_Db.Propagate_Actions;
      end if;

      if Options.Restricted_Build_Phase then
         for A of Tree_Db.All_Actions loop
            declare
               Compile_Phase_En : Boolean;
               Bind_Phase_En    : Boolean;
               Link_Phase_En    : Boolean;
            begin
               --  Handling of -c -b and -l is a bit tricky for gpr2 since you
               --  need to remember how gpr1 was structured. Binding of mains
               --  was done by gprbind while links were done for libs by
               --  gprlib, while the (optional) binding phase for libs is
               --  thus just hidden so do not apply to those switches, and link
               --  actually done by gprbuild was only for mains..
               --
               --  So basically -c is pretty well respected, because the old
               --  gprbuild had full control over this phase.
               --
               --  -b only used to control calls to gprbind, so is only valid
               --  if the action is a bind action for an executable, but not
               --  for a library.
               --
               --  -l is only applicable to executables, so not for linking
               --  libs.
               --
               --  ??? for testsuite reasons we try to keep here the same
               --  reasoning, but this set of switches don't really make sense
               --  here anymore and could be simplified to simply filter the
               --  actions according to their classes.

               Compile_Phase_En := Options.Compile_Phase_Mandated
                 and then A in Compile.Object'Class;

               Bind_Phase_En := Options.Bind_Phase_Mandated
                 and then
                   (A in Ada_Bind.Object'Class
                    or else A in Post_Bind.Object'Class
                    or else
                      (A in Link.Object'Class
                       and then Link.Object (A).Is_Library)
                    or else A in Lib_Copy.Object'Class);

               Link_Phase_En :=
                 Options.Link_Phase_Mandated
                 and then
                   ((A in Link.Object'Class
                     and then not Link.Object (A).Is_Library)
                    or else A in Lib_Copy.Object'Class);
               --  Lib_Copy is gated by Link_Phase_Mandated like regular link
               --  actions: the ALI files it copies may be needed by the
               --  binder (Ada_Bind) of a dependent executable, where
               --  Ada_Bind is required by Post_Bind, which is itself
               --  required by the link phase.

               if not
                 (Compile_Phase_En
                  or else Bind_Phase_En
                  or else Link_Phase_En)
               then
                  To_Remove.Include (A);
               end if;
            end;
         end loop;
      end if;

      if not Options.Restricted_To_Languages.Is_Empty then
         for A of Tree_Db.All_Actions loop
            if A in Compile.Object'Class
              and then not Options.Restricted_To_Languages.Contains
                (Compile.Object'Class (A).Language)
            then
               To_Remove.Include (A);
            end if;
         end loop;
      end if;

      for A of To_Remove loop
         Tree_Db.Action_Id_To_Reference (A.UID).Deactivate;
      end loop;

      if With_Static_Completion then
         --  This action tree is amended when executed by the Action's post
         --  command. In the case the tree is not executed, but need a complete
         --  tree, we thus need to manually iterate on the actions to allow
         --  them to perform this post-processing.

         Tree_Db.Set_Static_Completion (True);

         declare
            New_Actions  : GPR2.Build.Actions.Action_Id_Sets.Set;
            Done_Actions : GPR2.Build.Actions.Action_Id_Sets.Set;
            List         : constant Build.Tree_Db.Actions_List'Class :=
                             Tree_Db.All_Actions;
         begin
            loop
               New_Actions.Clear;

               for C in List.Action_Iterate loop
                  declare
                     Action : constant Build.Actions.Object'Class :=
                                Build.Tree_Db.Element (C);
                  begin
                     if not Done_Actions.Contains (Action.UID) then
                        Done_Actions.Include (Action.UID);
                        New_Actions.Include (Action.UID);
                     end if;
                  end;
               end loop;

               exit when New_Actions.Is_Empty;

               for UID of New_Actions loop
                  declare
                     Action : Build.Actions.Object'Class :=
                                Tree_Db.Action (UID);
                  begin
                     if not Action.On_Static_Completion
                     then
                        Traces.Trace
                           ("Static completion of action " &
                             Action.UID.Image & " failed. Dependent actions " &
                             " may have an incomplete state");
                     end if;

                     Tree_Db.Action_Id_To_Reference (UID) := Action;
                  end;
               end loop;
            end loop;
         end;

         Tree_Db.Set_Static_Completion (False);
      end if;

      return Result;
   end Populate_Actions;

   ------------------
   -- Populate_All --
   ------------------

   function Populate_All
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      View                  : GPR2.Project.View.Object;
      Single_View           : Boolean;
      Options               : Build.Options.Build_Options;
      Populated             : in out View_Ids.Set.Set;
      With_Externally_Built : Boolean) return Boolean
   is
      Closure     : GPR2.Project.View.Set.Object;
      Cache       : View_Id_Library_Map.Map;
      Static_Libs : View_Ids.Set.Set;
      Shared_Libs : View_Ids.Set.Set;
      Has_SAL     : Boolean := False;
   begin
      if View.Is_Externally_Built and then not With_Externally_Built then
         return True;
      end if;

      Closure.Include (View);

      if not Single_View
        and then not Populate_Withed_Projects
          (Tree_Db, Options, Closure, Cache, Static_Libs, Shared_Libs, Has_SAL,
           With_Externally_Built)
      then
         return False;
      end if;

      for V of Closure loop
         if (not V.Is_Externally_Built or else With_Externally_Built)
           and then not Populated.Contains (V.Id)
         then
            Populated.Insert (V.Id);

            declare
               Comp : Compile.Ada.Object;
            begin
               for CU of V.Own_Units loop
                  Comp.Initialize (CU);

                  if not Tree_Db.Add_Action (Comp) then
                     return False;
                  end if;
               end loop;
            end;

            declare
               Comp : Compile.Object;
            begin
               for Src of V.Sources loop
                  if not Src.Has_Units
                    and then Src.Is_Compilation_Enabled
                    and then Src.Kind = S_Body
                  then
                     Comp.Initialize (Src);

                     if not Tree_Db.Add_Action (Comp)
                     then
                        return False;
                     end if;
                  end if;
               end loop;
            end;
         end if;
      end loop;

      return True;
   end Populate_All;

   -----------------------------
   -- Populate_Cargo_Metadata --
   -----------------------------

   function Populate_Cargo_Metadata
     (Tree_Db     : GPR2.Build.Tree_Db.Object_Access;
      View        : GPR2.Project.View.Object;
      Cache       : View_Id_Library_Map.Map;
      Static_Libs : View_Ids.Set.Set;
      Shared_Libs : View_Ids.Set.Set;
      Act         : in out Actions.Process.Cargo_Metadata.Object;
      Mains       : Compilation_Unit.Unit_Location_Vector :=
                      Compilation_Unit.Empty_Vector)
      return Boolean
   is
      package Cargo_Build renames GPR2.Build.Actions.Process.Cargo_Build;

      Sorted_Libs : Library_Vector.Vector;
      Has_Cycle   : Boolean;

      Profile : constant GPR2.Project.Attribute.Object :=
                  View.Attribute (PRA.Cargo.Profile);
      --  Which Cargo profile to build with. Defaulted, and its value list
      --  keeps it to one Cargo knows.

      Mode : constant Cargo_Build.Cargo_Mode :=
               (if Profile.Is_Defined
                  and then Ada.Characters.Handling.To_Lower
                             (Profile.Value.Text) = "dev"
                then Cargo_Build.Debug
                else Cargo_Build.Release);

   begin
      Act.Initialize (View, Mode => Mode, Mains => Mains);

      if not Tree_Db.Add_Action (Act) then
         return False;
      end if;

      Sorted_Libs := Library_Map.Order_Libs (Static_Libs, Cache, Has_Cycle);
      Library_Map.Append_Missing (Sorted_Libs, Shared_Libs, Cache);

      for Lib of Sorted_Libs loop
         if not Check_Linkable_By_Cargo (Tree_Db, View, Lib.View) then
            return False;
         end if;

         if Lib.View.Language_Ids.Contains (Rust_Language) then
            Tree_Db.Add_Input (Act.UID, Lib.Cargo_Metadata_Act.UID_Artifact);
         else
            declare
               Lib_Artifact : constant Artifacts.Library.Object :=
                 Artifacts.Library.Object (Lib.Final_Link_Action.Output);
            begin
               Tree_Db.Add_Input (Act.UID, Lib_Artifact);

               if Lib.View.Is_Library_Standalone
                 and then Lib.View.Is_Static_Library
                 and then Lib.View.Is_Externally_Built
               then
                  --  Such a library holds its options in a
                  --  ".GPR.linker_options" section: listing the archive
                  --  creates the action extracting them. An archive built
                  --  here needs none of this, Cargo_Build reads them off its
                  --  link action.

                  declare
                     Table_List :
                       Actions.Process.Archive_Table_List.Object;
                  begin
                     Table_List.Initialize (Lib_Artifact, View, Lib.View);

                     if not Tree_Db.Add_Action (Table_List) then
                        return False;
                     end if;

                     Tree_Db.Add_Input (Act.UID, Table_List.UID_Artifact);
                  end;
               end if;
            end;
         end if;
      end loop;

      return True;
   end Populate_Cargo_Metadata;

   ----------------------
   -- Populate_Library --
   ----------------------

   function Populate_Library
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      View                  : GPR2.Project.View.Object;
      Options               : Build.Options.Build_Options;
      Cache                 : in out View_Id_Library_Map.Map;
      SAL_Closure           : in out Boolean;
      With_Externally_Built : Boolean) return Boolean
   is
      Self           : LH.Object;
      Closure        : GPR2.Project.View.Set.Object;
      Static_Libs    : View_Ids.Set.Set;
      Shared_Libs    : View_Ids.Set.Set;
      Has_SAL        : Boolean := False;
      Partial_Linker : constant GPR2.Project.Attribute.Object :=
                         View.Attribute (PRA.Library_Partial_Linker);
      Response_File  : constant GPR2.Project.Attribute.Object :=
                         View.Attribute (PRA.Linker.Response_File_Format);
      use type Ada.Containers.Count_Type;

      Requires_Partial_Linking : constant Boolean :=
        View.Is_Library_Standalone
        and then (View.Is_Static_Library
                  or else (Response_File.Is_Defined
                           and then Ada.Characters.Handling.To_Lower
                             (Response_File.Value.Text) = "none"))
        and then Partial_Linker.Is_Defined
        and then (Partial_Linker.Values.Length > 0
                  and then Partial_Linker.Values.First_Element.Text /= "");

      Requires_Binding : constant Boolean :=
        View.Is_Library_Standalone
        and then (View.Has_Source_Of_Language (Ada_Language)
                  or else (View.Kind = K_Aggregate_Library
                           and then (for some Agg of View.Aggregated =>
                                       Agg.Has_Source_Of_Language
                                         (Ada_Language))));

      Sorted_Libs : Library_Vector.Vector;
      Has_Cycle   : Boolean;

      use GPR2.Project;

   begin
      if View.Is_Extended or else Cache.Contains (View.Id) then
         --  Extended library projects won't produce any library, so skip
         --  them. Also skip already analyzed library projects.

         return True;
      end if;

      Self.View := View;

      if View.Language_Ids.Contains (Rust_Language) then

         --  Rust library: only populate withed projects, then create a
         --  Cargo_Metadata action. No GPR2 link, archive or compile actions
         --  are created — Cargo drives the full build.

         --  Add to cache first to prevent infinite recursion.
         Cache.Include (View.Id, Self);

         if View.Kind /= K_Aggregate_Library then
            Closure.Include (View);
         else
            for V of View.Aggregated loop
               Closure.Include (V);
            end loop;
         end if;

         if not Populate_Withed_Projects
           (Tree_Db, Options, Closure, Cache, Static_Libs, Shared_Libs,
            Has_SAL, With_Externally_Built)
         then
            return False;
         end if;

         if not Populate_Cargo_Metadata
           (Tree_Db, View, Cache, Static_Libs, Shared_Libs,
            Self.Cargo_Metadata_Act)
         then
            return False;
         end if;

         Cache.Replace (View.Id, Self);
         return True;
      end if;

      Self.Main_Link.Initialize
        (Kind     => Link.Library,
         Context  => View,
         No_Rpath => Options.No_Run_Path);

      if not Tree_Db.Add_Action (Self.Main_Link) then
         return False;
      end if;

      if Requires_Partial_Linking then
         Self.Partial_Link.Initialize (View);

         if not Tree_Db.Add_Action (Self.Partial_Link) then
            return False;
         end if;

         Tree_Db.Add_Input (Self.Main_Link.UID, Self.Partial_Link.Output);
      end if;

      --  Add lib copy action. Dependencies towards the compile actions are
      --  generated during the tree insertion, and during ALI parsing of the
      --  binder if any.

      if Lib_Copy.Needed_For_View (View) then
         declare
            Lib_Copy_Action : Lib_Copy.Object;
         begin
            Lib_Copy_Action.Initialize (View);

            if not Tree_Db.Add_Action (Lib_Copy_Action) then
               return False;
            end if;
         end;
      end if;

      --  Add the lib now to prevent infinite recursion in case of
      --  circular dependencies (e.g. A withes B that limited_withes A)

      Cache.Include (View.Id, Self);

      --  Gather the list of standard view deps and ensure the libs are
      --  populated.

      if View.Kind /= K_Aggregate_Library then
         Closure.Include (View);
      else
         for V of View.Aggregated loop
            Closure.Include (V);
         end loop;
      end if;

      if not Populate_Withed_Projects
        (Tree_Db, Options, Closure, Cache, Static_Libs, Shared_Libs, Has_SAL,
         With_Externally_Built)
      then
         return False;
      end if;

      --  Keep track of library dependencies and store them

      for Id of Static_Libs loop
         declare
            Sub    : constant LH.Object := Cache.Element (Id);
            Encaps : constant Boolean :=
                       Sub.View.Is_Library and then
                           Sub.View.Library_Standalone = Encapsulated;
         begin
            if not Self.Static_Libs_Deps.Contains (Sub.View.Id) then
               Self.Static_Libs_Deps.Include (Sub.View.Id);

               if not Encaps then
                  --  Also add the sublib's library dependencies. Skip for
                  --  encapsulated library, as it already contains eerything.

                  Self.Static_Libs_Deps.Union (Sub.Static_Libs_Deps);
                  Self.Shared_Libs_Deps.Union (Sub.Shared_Libs_Deps);
               end if;
            end if;
         end;
      end loop;

      for Id of Shared_Libs loop
         declare
            Sub    : constant LH.Object := Cache.Element (Id);
            Encaps : constant Boolean :=
                       Sub.View.Is_Library and then
                           Sub.View.Library_Standalone = Encapsulated;
         begin
            if not Self.Shared_Libs_Deps.Contains (Sub.View.Id) then
               Self.Shared_Libs_Deps.Include (Sub.View.Id);

               if not Encaps then
                  --  Also add the sublib's shared library dependencies
                  Self.Shared_Libs_Deps.Union (Sub.Static_Libs_Deps);
               end if;
            end if;
         end;
      end loop;

      --  A limited-import cycle can lead back to this library. Its own
      --  output must never become an input of its link action.

      Self.Static_Libs_Deps.Exclude (View.Id);
      Self.Shared_Libs_Deps.Exclude (View.Id);

      SAL_Closure :=
        SAL_Closure or else Has_SAL or else View.Is_Library_Standalone;

      if View.Is_Externally_Built and then not With_Externally_Built then
         --  Update the Library object in Libs and stop the processing.

         Cache.Replace (View.Id, Self);

         return True;
      end if;

      if Requires_Binding then
         --  Create the binder action that will create the file in charge of
         --  elaborating and finalizing the lib. Used for standalone libraries.

         Self.Bind.Initialize
           (Basename       => View.Library_Name,
            Context        => View,
            Main_Unit      => Compilation_Unit.Undefined,
            SAL_In_Closure => Has_SAL,
            Skip           => Options.No_SAL_Binding);

         if not Tree_Db.Add_Action (Self.Bind) then
            return False;
         end if;

         --  Used by the linker so it can find its bind action easily.

         Link.Object'Class
           (Tree_Db.Action_Id_To_Reference (Self.Initial_Link_Action.UID)
              .Element.all)
           .Set_Bind_Action (Self.Bind);

         Link.Object'Class
           (Tree_Db.Action_Id_To_Reference (Self.Final_Link_Action.UID)
              .Element.all)
           .Set_Bind_Action (Self.Bind);

         --  Save the linker options in the form of an object file with a
         --  gpr-specific text section so that they can be retrieved later on
         --  by the final link, when such linker option has been removed from
         --  the project file (such as after an installation).
         --  Note that this action is only added for static libraries, because
         --  object file insertion is not easily supported on Windows for
         --  DLLs, and because shared libraries are already linked
         --  with the correct options, unlike static libs.

         if View.Is_Static_Library then
            Self.Link_Options_Insert.Initialize
              (Object_File => Self.Bind.Post_Bind.Object_File, View => View);

            if not Tree_Db.Add_Action (Self.Link_Options_Insert) then
               return False;
            end if;

            --  The linker options object is added directly to the last link
            --  phase so is skipped by the partial link that may not pick it up
            --  since it is not referenced.

            Tree_Db.Add_Input
              (Self.Final_Link_Action.UID,
               Self.Link_Options_Insert.Output_Object_File);
         end if;

         Tree_Db.Add_Input
           (Self.Initial_Link_Action.UID, Self.Bind.Post_Bind.Object_File);

      else
         --  Non standalone libraries: add all Ada units

         if View.Kind = K_Aggregate_Library then
            for Agg of View.Aggregated loop
               for CU of Agg.Own_Units loop
                  declare
                     Comp : Compile.Ada.Object;
                  begin
                     Comp.Initialize (CU);

                     if not Tree_Db.Add_Action (Comp) then
                        return False;
                     end if;

                     if Comp.Object_File.Is_Defined then
                        Tree_Db.Add_Input
                          (Self.Initial_Link_Action.UID, Comp.Object_File);
                     end if;
                  end;
               end loop;
            end loop;

         else
            for CU of View.Own_Units loop
               declare
                  Comp : Compile.Ada.Object;
               begin
                  Comp.Initialize (CU);

                  if not Tree_Db.Add_Action (Comp) then
                     return False;
                  end if;

                  if Comp.Object_File.Is_Defined then
                     Tree_Db.Add_Input
                       (Self.Initial_Link_Action.UID, Comp.Object_File);
                  end if;
               end;
            end loop;
         end if;
      end if;

      --  Now add all non-Ada compilable sources, including the ones from
      --  the withed standard projects.

      for V of Closure loop
         for Src of V.Sources loop
            if not Src.Has_Units
              and then Src.Is_Compilation_Enabled
              and then Src.Kind = S_Body
            then
               declare
                  Comp : Compile.Object;
               begin
                  Comp.Initialize (Src);

                  if not Tree_Db.Add_Action (Comp) then
                     return False;
                  end if;

                  if Comp.Object_File.Is_Defined then
                     Tree_Db.Add_Input
                       (Self.Initial_Link_Action.UID, Comp.Object_File);
                  end if;
               end;
            end if;
         end loop;
      end loop;

      Sorted_Libs :=
        Library_Map.Order_Libs
          (Self.Static_Libs_Deps.Union (Self.Shared_Libs_Deps),
           Cache,
           Has_Cycle);

      Self.Main_Link.Set_Has_Library_Dependency_Circle (Has_Cycle);

      for Lib of Sorted_Libs loop
         declare
            Sublib : constant LH.Object := Cache.Element (Lib.View.Id);
            Encaps : constant Boolean :=
                       Self.View.Library_Standalone = Encapsulated;
         begin
            --  Update the DAG to ensure that libraries required to link a
            --  shared lib are present during the final link

            if (not Self.Final_Link_Action.Is_Static_Library)
              or else Encaps
            then
               if Sublib.View.Language_Ids.Contains (Rust_Language) then
                  Tree_Db.Add_Input
                    (Self.Initial_Link_Action.UID,
                     Sublib.Cargo_Metadata_Act.UID_Artifact);
               elsif not Self.Final_Link_Action.Is_Static_Library
                 and then not Sublib.Final_Link_Action.Is_Static_Library
                 and then Sublib.View.Closure
                   (Include_Extended   => True,
                    Include_Aggregated => True).Contains (View)
               then
                  --  Do not create a DAG dependency between the two shared
                  --  links to prevent a cycle, but keep the -L/-l options.
                  --  This behavior is the same as with gprbuild1, an error
                  --  will be raised during the link, except if the dependency
                  --  is provided manually.

                  Link.Object'Class
                    (Tree_Db.Action_Id_To_Reference
                       (Self.Initial_Link_Action.UID).Element.all)
                    .Add_Cyclic_Shared_Library
                      (Artifacts.Library.Object
                         (Sublib.Final_Link_Action.Output));
               else
                  Tree_Db.Add_Input
                    (Self.Initial_Link_Action.UID,
                     Sublib.Final_Link_Action.Output);
               end if;
            end if;
         end;
      end loop;

      --  Update the Library object in Libs

      Cache.Replace (View.Id, Self);

      return True;
   end Populate_Library;

   --------------------
   -- Populate_Mains --
   --------------------

   function Populate_Mains
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      View                  : GPR2.Project.View.Object;
      Mains                 : GPR2.Build.Compilation_Unit.Unit_Location_Vector;
      Options               : Build.Options.Build_Options;
      With_Externally_Built : Boolean) return Boolean
   is
      use type GPR2.Path_Name.Object;
      use type Ada.Containers.Count_Type;

      function Overridden_Runtime_Deps
        (Root    : Compilation_Unit.Object;
         NS_Root : GPR2.Project.View.Object) return Compilation_Unit.Maps.Map;
      --  Units in Root's transitive closure (via Known_Dependencies) that are
      --  Overridden_From_Runtime. Ensures only reachable overrides get
      --  recompiled, not every override in the project.

      A_Comp       : Compile.Ada.Object;
      Comp         : Compile.Object;
      Source       : GPR2.Build.Source.Object;
      Archive      : Link.Object;
      Actual_Mains : Compilation_Unit.Unit_Location_Vector;

      -----------------------------
      -- Overridden_Runtime_Deps --
      -----------------------------

      function Overridden_Runtime_Deps
        (Root    : Compilation_Unit.Object;
         NS_Root : GPR2.Project.View.Object) return Compilation_Unit.Maps.Map
      is
         Result   : Compilation_Unit.Maps.Map;
         --  Only the Overridden_From_Runtime units found in Root's transitive
         --  closure.

         Visited  : GPR2.Containers.Name_Set;
         --  Every unit visited during traversal, overridden or not: needed
         --  purely to stop recursion, since an overridden unit may only be
         --  reachable through several ordinary (non-overridden) units.

         Worklist : GPR2.Containers.Name_Set;
      begin
         Worklist.Include (Root.Name);

         while not Worklist.Is_Empty loop
            declare
               Name     : constant Name_Type := Worklist.First_Element;
               CU       : Compilation_Unit.Object;
               Pos      : GPR2.Containers.Name_Type_Set.Cursor;
               Inserted : Boolean;
            begin
               Worklist.Delete_First;
               Visited.Insert (Name, Pos, Inserted);

               if Inserted then
                  CU := NS_Root.Unit (Name);

                  if CU.Is_Defined then
                     if CU.Overridden_From_Runtime then
                        Result.Include (Name, CU);
                     end if;

                     for Dep of CU.Known_Dependencies loop
                        if not Visited.Contains (Dep) then
                           Worklist.Include (Dep);
                        end if;
                     end loop;
                  end if;
               end if;
            end;
         end loop;

         return Result;
      end Overridden_Runtime_Deps;

   begin
      if Mains.Is_Empty then
         Actual_Mains := View.Mains;
      else
         Actual_Mains := Mains;
      end if;

      for Loc of Actual_Mains loop
         if Loc.View.Is_Library
           and then not Options.Unique_Compilation
           and then not Options.Unique_Compilation_Recursive
           and then (not Options.Restricted_Build_Phase
                     or else Options.Link_Phase_Mandated)
         then
            Tree_Db.Reporter.Report
              (Message.Create
                 (Message.Critical_Error,
                  "main cannot be a source of a library project: """ &
                    String (Loc.Source.Simple_Name) & '"',
                  Source_Reference.Create (Loc.View.Path_Name.Value, 0, 0)));
            return False;
         end if;
      end loop;

      if Actual_Mains.Length > 1
        and then Length (Options.Output_File) > 0
      then
         Tree_Db.Reporter.Report
           (GPR2.Message.Create
              (GPR2.Message.Critical_Error,
               "cannot specify an output filename when there are several " &
                 "mains.",
               Source_Reference.Create (View.Path_Name.Value, 0, 0)));
         return False;
      end if;

      declare
         Tree          : constant GPR2.Project.Tree.Object := View.Tree;
         Bind          : Bind_Array (1 .. Natural (Actual_Mains.Length));
         Link          : Link_Array (1 .. Natural (Actual_Mains.Length));
         Closure       : GPR2.Project.View.Set.Object;
         Libs_Cache    : View_Id_Library_Map.Map;
         Sorted_Libs   : Library_Vector.Vector;
         Has_Cycle     : Boolean;
         Static_Libs   : View_Ids.Set.Set;
         Shared_Libs   : View_Ids.Set.Set;
         Idx           : Natural := 1;
         Skip          : Boolean := False;
         Direct_Import : Boolean := False;
         Has_SAL       : Boolean := False;
      begin
         --  First check the dependencies and retrieve the libraries

         Closure.Include (View);

         if not Populate_Withed_Projects
           (Tree_Db, Options, Closure, Libs_Cache,
            Static_Libs, Shared_Libs, Has_SAL, With_Externally_Built)
         then
            return False;
         end if;

         --  Organize the library dependencies

         Sorted_Libs :=
           Library_Map.Order_Libs (Static_Libs, Libs_Cache, Has_Cycle);
         Library_Map.Append_Missing (Sorted_Libs, Shared_Libs, Libs_Cache);

         --  Check if we have non-ada objects that will require an archive
         --  before the final link

         Non_Ada_Archive_Loop :
         for V of Closure loop
            --  Add the non-Ada objects as dependencies

            for Src of V.Sources loop
               Skip := False;
               Direct_Import := False;

               if Src.Has_Units
                 or else not Src.Is_Compilation_Enabled
                 or else Src.Kind /= S_Body
               then
                  Skip := True;
               end if;

               for Main of Actual_Mains loop
                  if Src.Path_Name = Main.Source then
                     --  Don't include mains in the closure of another main
                     Skip := True;
                  end if;
               end loop;

               if not Skip then
                  declare
                     Attr : constant Project.Attribute.Object :=
                              Src.Owning_View.Attribute
                                (PRA.Linker.Unconditional_Linking,
                                 PAI.Create (Src.Language));
                  begin
                     Direct_Import := Name_Type (Attr.Value.Text) = "True";
                  end;
               end if;

               if not Skip then
                  if not Direct_Import then
                     --  Need to create an intermediate library so that
                     --  foreign objects can be ignored by the linker
                     --  if no symbol is used from them. Else the linker
                     --  uses all objects that are on the command line.

                     Archive.Initialize
                       (Kind     => Actions.Process.Link.Global_Archive,
                        Context  => View);

                     if not Tree_Db.Add_Action (Archive) then
                        return False;
                     end if;

                     exit Non_Ada_Archive_Loop;
                  end if;
               end if;
            end loop;
         end loop Non_Ada_Archive_Loop;

         --  A named main that is actually a subunit has no Main_Part of its
         --  own and cannot be linked - compile it directly instead.

         declare
            Real_Mains : Compilation_Unit.Unit_Location_Vector;
         begin
            for Loc of Actual_Mains loop
               declare
                  Src : constant GPR2.Build.Source.Object :=
                    Loc.View.Visible_Source (Loc.Source);
               begin
                  if Src.Is_Defined
                    and then Src.Kind (Loc.Index) = S_Separate
                  then
                     declare
                        Unit_Name : constant Name_Type :=
                          Src.Unit (Loc.Index).Name;
                        Unit      : constant Compilation_Unit.Object :=
                          Loc.View.Unit (Unit_Name);
                        Comp      : Compile.Ada.Object;
                     begin
                        Comp.Initialize
                          (Unit, S_Separate,
                           Src.Unit (Loc.Index).Separate_Name);

                        --  There is no need to add the output to any
                        --  bind/link action as this compilation will fail.
                        --  But this is required when invoked with -gnatc
                        --  where the ALI will be generated but not the .o
                        --  In this case "-c" is required as well as bind/link
                        --  will fail.

                        if not Tree_Db.Add_Action (Comp) then
                           return False;
                        end if;
                     end;
                  else
                     Real_Mains.Append (Loc);
                  end if;
               end;
            end loop;

            Actual_Mains := Real_Mains;
         end;

         --  Process the mains one by one

         for Main of Actual_Mains loop
            Source := Main.View.Visible_Source (Main.Source);

            Link (Idx).Initialize
              (Kind     => Actions.Process.Link.Executable,
               Src      => Main,
               No_Rpath => Options.No_Run_Path,
               Output   => -Options.Output_File);

            if Options.Create_Map_File then
               if Length (Options.Mapping_File_Name) > 0 then
                  Link (Idx).Set_Mapping_File
                    (Filename_Type (To_String (Options.Mapping_File_Name)));
               else
                  Link (Idx).Set_Mapping_File
                    (Filename_Type (String (Link (Idx).Output.Path.Base_Name))
                     & ".map");
               end if;
            end if;

            if not Tree_Db.Add_Action (Link (Idx)) then
               return False;
            end if;

            if Source.Language = Ada_Language then
               declare
                  Unit : constant Compilation_Unit.Object :=
                           Main.View.Own_Unit
                             (Source.Units.Element (Main.Index).Name);
               begin
                  A_Comp.Initialize (Unit);

                  if not Tree_Db.Add_Action (A_Comp) then
                     return False;
                  end if;

                  Bind (Idx).Initialize
                    (A_Comp.Local_Ali_File.Path.Base_Filename,
                     Main.View,
                     Main_Unit      => Unit,
                     SAL_In_Closure => Has_SAL);

                  if not Tree_Db.Add_Action (Bind (Idx)) then
                     return False;
                  end if;

                  --  We must detect all units from the main view that
                  --  overrides the runtime in order to properly discover
                  --  other overriden dependencies to compile and link to
                  --  them. Only do so for units actually reachable from the
                  --  main, to avoid forcing a recompile of every override
                  --  in the project regardless of whether it's used.
                  declare
                     Reachable_Overrides : constant Compilation_Unit.Maps.Map
                       := Overridden_Runtime_Deps
                         (Unit, View.Namespace_Roots.First_Element);
                  begin

                     for U of Reachable_Overrides loop
                        declare
                           R_Comp : Compile.Ada.Object;
                        begin
                           R_Comp.Initialize (U);

                           if not Tree_Db.Add_Action (R_Comp) then
                              return False;
                           end if;

                           Tree_Db.Add_Input
                             (Bind (Idx).UID, R_Comp.Local_Ali_File);
                           Ada_Bind.Object'Class
                             (Tree_Db.Action_Id_To_Reference
                                (Bind (Idx).UID).Element.all)
                               .Track_ALI_Input
                                 (U, R_Comp.Local_Ali_File, False);

                           --  Add the resulting object file to the final
                           --  link to resolve their symbols before the
                           --  runtime for proper overriding.
                           Tree_Db.Add_Input
                             (Link (Idx).UID, R_Comp.Object_File);
                        end;
                     end loop;
                  end;
               end;

               Tree_Db.Add_Input (Bind (Idx).UID, A_Comp.Local_Ali_File);
               Ada_Bind.Object'Class
                 (Tree_Db.Action_Id_To_Reference (Bind (Idx).UID).Element.all)
                 .Track_ALI_Input (A_Comp.Unit, A_Comp.Local_Ali_File, True);

               Tree_Db.Add_Input (Link (Idx).UID, A_Comp.Object_File);
               Tree_Db.Add_Input
                 (Link (Idx).UID, Bind (Idx).Post_Bind.Object_File);

            else
               Comp.Initialize (Source);

               if not Tree_Db.Add_Action (Comp) then
                  return False;
               end if;

               Tree_Db.Add_Input (Link (Idx).UID, Comp.Object_File);

               if (for some Lib of Closure =>
                     Lib.Has_Source_Of_Language (Ada_Language))
                 or else (for some Lib of Static_Libs.Union (Shared_Libs) =>
                            Tree.Get_View
                              (Lib).Has_Source_Of_Language (Ada_Language)
                          and then
                            not Tree.Get_View
                              (Lib).Is_Library_Standalone)
                 or else not Main.View.Attributes (PRA.Roots).Is_Empty
               then
                  --  ??? We don't need a bind phase per non-Ada main, we just
                  --  need one for the view. We do that only to remain
                  --  compatible with what gpr1build does?

                  Bind (Idx).Initialize
                    (Source.Path_Name.Base_Filename,
                     View,
                     Main_Unit      => Compilation_Unit.Undefined,
                     SAL_In_Closure => Has_SAL);

                  for V of Closure loop
                     for CU of V.Own_Units loop
                        --  If we don't have Roots at all or CU.Name is a Root
                        --  of the main source add the Root to the bind.
                        if Main.View.Attributes (PRA.Roots).Is_Empty
                          or else Main.View.Is_Roots
                            (Source.Path_Name, Source.Language, CU.Name)
                        then
                           Bind (Idx).Add_Root_Unit (CU);
                        end if;
                     end loop;
                  end loop;

                  for Lib of Static_Libs.Union (Shared_Libs) loop
                     declare
                        V : constant Project.View.Object :=
                              Tree.Get_View (Lib);
                     begin
                        if not V.Is_Library_Standalone then
                           for CU of V.Own_Units loop
                              --  Same rule as for the Closure loop above:
                              --  a unit coming from a "with"ed non-standalone
                              --  library is only forced into the bind
                              --  closure when there is no Roots restriction,
                              --  or when it actually matches it. Otherwise
                              --  it stays out of the bind unless it is
                              --  independently reached through an actual
                              --  Ada dependency.
                              if Main.View.Attributes (PRA.Roots).Is_Empty
                                or else Main.View.Is_Roots
                                  (Source.Path_Name, Source.Language, CU.Name)
                              then
                                 Bind (Idx).Add_Root_Unit (CU);
                              end if;
                           end loop;
                        end if;
                     end;
                  end loop;

                  if not Tree_Db.Add_Action (Bind (Idx)) then
                     return False;
                  end if;

                  Tree_Db.Add_Input
                    (Link (Idx).UID, Bind (Idx).Post_Bind.Object_File);
               end if;
            end if;

            if Bind (Idx).Is_Defined then
               --  Used by the linker so it can find its bind action easily.

               Actions.Process.Link.Object'Class
                 (Tree_Db.Action_Id_To_Reference (Link (Idx).UID)
                  .Element.all)
                 .Set_Bind_Action (Bind (Idx));
            end if;

            --  Add library dependencies: we need a proper ordering in
            --  particular when linking with archives, so that if libA.a
            --  depends on symbols from libB.a then we have -lA -lB in this
            --  order on the link command line, so that the linker knows about
            --  libA's undefined symbols before looking into libB.

            declare

               procedure Add_Archive_Table_List_Action
                 (Lib      : LH.Object;
                  Link_Idx : Natural);

               ----------------------------
               -- Add_Archive_Table_List --
               ----------------------------

               procedure Add_Archive_Table_List_Action
                 (Lib      : LH.Object;
                  Link_Idx : Natural)
               is
                  Archive_Table_List :
                    Actions.Process.Archive_Table_List.Object;
               begin
                  Archive_Table_List.Initialize
                    (Artifacts.Library.Object (Lib.Final_Link_Action.Output),
                     Main.View,
                     Lib.View);

                  if not Tree_Db.Add_Action (Archive_Table_List) then
                     return;
                  end if;

                  --  The "archive table list" action generates additional
                  --  actions during its post-command phase. One of these
                  --  actions is required by the main link action to ensure
                  --  proper command-line options. To guarantee that the
                  --  "archive table list" action executes before the main
                  --  link, its output is added as a dependency of the linker
                  --  in the graph.

                  Tree_Db.Add_Input
                    (Link (Link_Idx).UID, Archive_Table_List.UID_Artifact);
               end Add_Archive_Table_List_Action;
            begin
               if Archive.Is_Defined then
                  Tree_Db.Add_Input (Link (Idx).UID, Archive.Output);
               end if;

               for Lib of Sorted_Libs loop
                  if Lib.View.Language_Ids.Contains (Rust_Language) then
                     --  Rust library: wire cargo_metadata's UID artifact so
                     --  Post_Execution can add cargo_build's output once the
                     --  target directory is known.
                     Tree_Db.Add_Input
                       (Link (Idx).UID,
                        Lib.Cargo_Metadata_Act.UID_Artifact);
                  else
                     Tree_Db.Add_Input
                       (Link (Idx).UID, Lib.Final_Link_Action.Output);

                     --  For standalone static libraries, linker options must
                     --  be updated to ensure proper elaboration of the
                     --  library.
                     --  There are two possible scenarios:
                     --  * If the library is not externally built, the linker
                     --    options can be directly retrieved from the
                     --  associated action.
                     --  * If the library is externally built, the linker
                     --    options are embedded within the library itself,
                     --    typically in a custom section of the object file
                     --    generated by the binder. An action is created
                     --    to extract this information, as demonstrated above.

                     if Lib.View.Is_Library_Standalone
                       and then Lib.View.Is_Static_Library
                       and then Lib.View.Is_Externally_Built
                     then
                        Add_Archive_Table_List_Action (Lib, Idx);
                     end if;
                  end if;
               end loop;

               if Has_Cycle then
                  --  Only valid cycles with "limited with" are reported here,
                  --  invalid one are caught before during project parsing.
                  --  Make the linker action generate --start-group --end-group
                  --  to resolve recursively the symbols in the libraries.

                  Actions.Process.Link.Set_Has_Library_Dependency_Circle
                    (Actions.Process.Link.Object'Class
                       (Tree_Db.Action_Id_To_Reference
                            (Link (Idx).UID).Element.all),
                     True);
               end if;
            end;

            Idx := Idx + 1;
         end loop;

         --  Check non-Ada sources: we create an intermedidate library for
         --  those sources so that the final link only picks up the actually
         --  used objects. A direct link with an explicit list of objects
         --  would actually use all those objects.

         for V of Closure loop
            --  Add the non-Ada objects as dependencies

            for Src of V.Sources loop
               Skip := False;
               Direct_Import := False;

               if Src.Has_Units
                 or else not Src.Is_Compilation_Enabled
                 or else Src.Kind /= S_Body
               then
                  Skip := True;
               end if;

               for Main of Actual_Mains loop
                  if Src.Path_Name = Main.Source then
                     --  Don't include mains in the closure of another main
                     Skip := True;
                  end if;
               end loop;

               if not Skip then
                  declare
                     Attr : constant Project.Attribute.Object :=
                              Src.Owning_View.Attribute
                                (PRA.Linker.Unconditional_Linking,
                                 PAI.Create (Src.Language));
                  begin
                     Direct_Import := Name_Type (Attr.Value.Text) = "True";
                  end;
               end if;

               if not Skip then
                  Comp.Initialize (Src);

                  if not Tree_Db.Add_Action (Comp) then
                     return False;
                  end if;

                  if Comp.Object_File.Is_Defined then
                     if Direct_Import then
                        for J in Link'Range loop
                           Tree_Db.Add_Input (Link (J).UID, Comp.Object_File);
                        end loop;
                     else
                        Tree_Db.Add_Input (Archive.UID, Comp.Object_File);
                     end if;
                  end if;
               end if;
            end loop;
         end loop;
      end;

      return True;
   end Populate_Mains;

   ------------------------------
   -- Populate_Rust_Executable --
   ------------------------------

   function Populate_Rust_Executable
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      View                  : GPR2.Project.View.Object;
      Mains                 : GPR2.Build.Compilation_Unit.Unit_Location_Vector;
      Options               : Build.Options.Build_Options;
      With_Externally_Built : Boolean) return Boolean
   is
      Closure     : GPR2.Project.View.Set.Object;
      Libs_Cache  : View_Id_Library_Map.Map;
      Static_Libs : View_Ids.Set.Set;
      Shared_Libs : View_Ids.Set.Set;
      Has_SAL     : Boolean := False;
      CM          : Actions.Process.Cargo_Metadata.Object;

      Actual_Mains : Compilation_Unit.Unit_Location_Vector;
   begin
      if Mains.Is_Empty then
         Actual_Mains := View.Mains;
      else
         Actual_Mains := Mains_Of (Mains, View);
      end if;

      Closure.Include (View);

      if not Populate_Withed_Projects
        (Tree_Db, Options, Closure, Libs_Cache,
         Static_Libs, Shared_Libs, Has_SAL, With_Externally_Built)
      then
         return False;
      end if;

      return Populate_Cargo_Metadata
        (Tree_Db, View, Libs_Cache, Static_Libs, Shared_Libs, CM,
         Mains => Actual_Mains);
   end Populate_Rust_Executable;

   ------------------------------
   -- Populate_Withed_Projects --
   ------------------------------

   function Populate_Withed_Projects
     (Tree_Db               : GPR2.Build.Tree_Db.Object_Access;
      Options               : Build.Options.Build_Options;
      Closure               : in out GPR2.Project.View.Set.Object;
      Cache                 : in out View_Id_Library_Map.Map;
      Static_Lib_Closure    : out View_Ids.Set.Set;
      Shared_Lib_Closure    : out View_Ids.Set.Set;
      Has_SAL               : in out Boolean;
      With_Externally_Built : Boolean) return Boolean
   is
      procedure Add_Deps (V  : GPR2.Project.View.Object);

      Todo : GPR2.Project.View.Vector.Object;
      Seen : GPR2.Project.View.Set.Object;

      --------------
      -- Add_Deps --
      --------------

      procedure Add_Deps (V : GPR2.Project.View.Object) is
      begin
         for Imp of V.Imports.Union (V.Limited_Imports) loop
            if not Seen.Contains (Imp) and then not Imp.Is_Extended then
               Todo.Append (Imp);
            end if;
         end loop;

         if V.Is_Extending then
            declare
               Extending_Views : GPR2.Project.View.Set.Object := V.Extended;
               --  Contains the extended views. This list allows to process
               --  transitively the extended views.
               Ext             : GPR2.Project.View.Object;
               --  Current processed extended view
            begin
               while not Extending_Views.Is_Empty loop
                  Ext := Extending_Views.First_Element;
                  Extending_Views.Delete_First;

                  for Imp of Ext.Imports.Union (Ext.Limited_Imports) loop
                     if not Seen.Contains (Imp) and then not Imp.Is_Extended
                     then
                        Todo.Append (Imp);
                     end if;
                  end loop;

                  if Ext.Is_Extending then

                     --  Process transitively the extended views
                     Extending_Views.Union (Ext.Extended);
                  end if;
               end loop;
            end;
         end if;
      end Add_Deps;

      Current : GPR2.Project.View.Object;
      use all type GPR2.Project.Standalone_Library_Kind;

   begin
      for V of Closure loop
         Add_Deps (V);
      end loop;

      while not Todo.Is_Empty loop
         Current := Todo.First_Element;
         Todo.Delete_First;
         Seen.Include (Current);

         if Current.Is_Library then
            if not Populate_Library
              (Tree_Db, Current, Options, Cache, Has_SAL,
               With_Externally_Built)
            then
               return False;
            end if;

            if Current.Is_Static_Library then
               Static_Lib_Closure.Include (Current.Id);

               --  A static encapsulated library contains all the resolved
               --  dependencies in the archive, so the closure should not
               --  be updated with them.

               if Current.Library_Standalone /= Encapsulated then
                  Static_Lib_Closure.Union
                    (Cache.Element (Current.Id).Static_Libs_Deps);
                  Shared_Lib_Closure.Union
                    (Cache.Element (Current.Id).Shared_Libs_Deps);
               end if;

            else
               Shared_Lib_Closure.Include (Current.Id);
               Shared_Lib_Closure.Union
                 (Cache.Element (Current.Id).Shared_Libs_Deps);
            end if;

         elsif Current.Is_Abstract then
               Add_Deps (Current);

         elsif not Current.Is_Configuration
           and then not Current.Is_Runtime
         then
            Closure.Include (Current);
            Add_Deps (Current);
         end if;
      end loop;

      return True;
   end Populate_Withed_Projects;

   --------------------------------
   -- Resolve_Mains_From_Options --
   --------------------------------

   function Resolve_Mains_From_Options
     (Tree    : GPR2.Project.Tree.Object;
      Options : Build.Options.Build_Options;
      Error   : out Boolean)
      return GPR2.Build.Compilation_Unit.Unit_Location_Vector
   is
      Result   : Compilation_Unit.Unit_Location_Vector;
      Inserted : Boolean;
   begin
      Error := False;

      for Main of Options.Mains loop
         Inserted := False;

         NS_Loop :
         for V of Tree.Namespace_Root_Projects loop
            declare
               M : constant Compilation_Unit.Unit_Location_Vector :=
                     As_Unit_Location
                       (Main,
                        Options.Unit_Index,
                        V,
                        Options,
                        Error);
            begin
               if Error then
                  return Compilation_Unit.Empty_Vector;
               end if;

               if not M.Is_Empty then
                  Inserted := True;
                  Result.Append (M);
                  exit NS_Loop;
               end if;
            end;
         end loop NS_Loop;

         if not Inserted then
            if Options.Unique_Compilation
              or else Options.Unique_Compilation_Recursive
            then
               Tree.Reporter.Report
                 (Message.Create
                    (Message.Critical_Error,
                     '"' & Main &
                       """ was not found in the sources of any project",
                     Source_Reference.Create
                       (Tree.Root_Project.Path_Name.Value, 0, 0)));
            else
               Tree.Reporter.Report
                 (Message.Create
                    (Message.Critical_Error,
                     '"' & Main &
                       """ was not found in the project",
                     Source_Reference.Create
                       (Tree.Root_Project.Path_Name.Value, 0, 0)));
            end if;

            Error := True;

            return Compilation_Unit.Empty_Vector;
         end if;
      end loop;

      return Result;
   end Resolve_Mains_From_Options;

end GPR2.Build.Actions_Population;
