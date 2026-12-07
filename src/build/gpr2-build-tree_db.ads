--
--  Copyright (C) 2022-2025, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Iterator_Interfaces;

with GNATCOLL.Directed_Graph;
with GNATCOLL.OS.FS;

with GPR2.Build.Actions;
with GPR2.Build.Actions_Scheduler;
with GPR2.Build.Artifacts;
with GPR2.Build.External_Options;
with GPR2.Build.Jobserver;
with GPR2.Build.Options;
with GPR2.Build.View_Db;
with GPR2.Log;
with GPR2.Path_Name;
with GPR2.Project.View;
with GPR2.Reporter;
with GPR2.Reporter.Holders;
with GPR2.Utils.Hash;
with GPR2.View_Ids;

private with Ada.Containers.Hashed_Maps;
private with Ada.Containers.Indefinite_Ordered_Maps;

limited private with GPR2.Tree_Internal;

package GPR2.Build.Tree_Db is

   type Object is tagged limited private;
   type Object_Access is access all Object;

   Undefined : constant Object;

   package Action_Sets is new Ada.Containers.Indefinite_Ordered_Sets
     (GPR2.Build.Actions.Action_Id'Class,
      GPR2.Build.Actions."<", GPR2.Build.Actions."=");

   package DG renames GNATCOLL.Directed_Graph;

   function Is_Defined (Self : Object) return Boolean;

   --  CREATING/UNLOADING/REFRESHING THE TREE DATABASE:

   procedure Unload (Self : in out Object; Complete : Boolean := True)
     with Post => (if Complete then not Self.Is_Defined);

   procedure Refresh
     (Self           : in out Object;
      Option         : Source_Info_Option;
      Messages       : out GPR2.Log.Object;
      Matching_Units : Boolean := True)
     with Pre => Self.Is_Defined;
   --  Reload sources and rebuild source and unit tables in dependency order

   function Source_Option (Self : Object) return Optional_Source_Info_Option;

   function Source_Generation (Self : Object) return Natural
     with Pre => Self.Is_Defined, Inline;
   --  Identifies the current state of the views' visible sources. Caches
   --  derived from them are dropped when it changes.

   procedure Invalidate_Source_Caches (Self : in out Object)
     with Pre => Self.Is_Defined, Inline;
   --  To be called whenever the sources visible from a view change. This is
   --  tree-wide: a view resolves names against its whole closure.

   procedure Update_Runtime_Overrides (Self : Object)
     with Pre => Self.Is_Defined;
   --  Recompute runtime overrides for all views after refreshing sources.
   --  A per-view update can also change the overrides visible to other views.

   --  VIEW DATABASE LOOKUP:

   function View_Database
     (Self : Object;
      View : GPR2.Project.View.Object) return Build.View_Db.Object
     with Pre => Self.Is_Defined
                   and then View.Is_Defined
                   and then View.Kind not in K_Aggregate | K_Configuration,
          Inline;

   function View_Database
     (Self : Object;
      View : GPR2.View_Ids.View_Id) return Build.View_Db.Object
     with Pre => Self.Is_Defined,
          Inline;

   function Ref (Self : Object) return access Object
     with Pre => Self.Is_Defined;

   --  BUILD GRAPH SUPPORT

   function Add_Action
     (Self   : in out Object;
      Action : in out Actions.Object'Class) return Boolean
     with Pre => Self.Is_Defined;

   function Has_Action
     (Self : Object;
      Id   : Actions.Action_Id'Class) return Boolean
     with Pre => Self.Is_Defined;

   function Action
     (Self : Object;
      Id   : Actions.Action_Id'Class) return Actions.Object'Class
     with Pre => Self.Is_Defined;
   --  Return the action object corresponding to the given action id

   procedure Add_Artifact
     (Self     : in out Object;
      Artifact : Artifacts.Object'Class)
     with Pre => Self.Is_Defined;

   procedure Replace_Artifact
     (Self  : in out Object;
      Old   : Artifacts.Object'Class;
      Value : Artifacts.Object'Class);
   --  Replace Artifact "Old" by "Value", so for each action inputs and
   --  outputs, if Old is used, Value will be used instead. This is
   --  particularly useful in case of project extension when an action decides
   --  to finally exdecute, and thus replace the generated object or dependency
   --  file from the extended project by its own generated files.

   procedure Redirect_Consumers
     (Self     : in out Object;
      Old      : Artifacts.Object'Class;
      Value    : Artifacts.Object'Class;
      Redirect : access function
                   (Action : in out Actions.Object'Class) return Boolean);
   --  Offer the consumers of Old to take Value instead: Redirect updates the
   --  action and returns whether it switched. Old stays in the tree.

   function Has_Artifact
     (Self     : Object;
      Artifact : Artifacts.Object'Class) return Boolean;

   procedure Add_Input
     (Self     : in out Object;
      Action   : Actions.Action_Id'Class;
      Artifact : Artifacts.Object'Class)
   with
     Pre =>
       Self.Is_Defined
       and then Self.Has_Action (Action)
       and then Artifact.Is_Defined;

   function Add_Output
     (Self     : in out Object;
      Action   : Actions.Action_Id'Class;
      Artifact : Artifacts.Object'Class) return Boolean
     with Pre => Self.Is_Defined
                   and then Self.Has_Action (Action)
                   and then Artifact.Is_Defined;

   function Execute
     (Self              : in out Object;
      Actions_Scheduler : in out GPR2.Build.Actions_Scheduler.Object'Class;
      Options           : GPR2.Build.Actions_Scheduler.Options'Class;
      Make_JS           : in out GPR2.Build.Jobserver.Object)
      return GPR2.Build.Actions_Scheduler.Execution_Status;

   function Execute_Next_Action
     (Self              : in out Object;
      Catch_Exceptions   : Boolean := True;
      Force_Execution    : Boolean := False;
      Keep_Temp_Files    : Boolean := False;
      No_Warnings_Replay : Boolean := False;
      Clear_Exec_Ctxt    : Boolean := False)
   return GPR2.Build.Actions_Scheduler.Action_Report;
   --  Execute the next available action in the DAG and return a report
   --  describing the outcome. Unlike Execute, this runs one action at a time,
   --  allowing the caller to drive execution step by step.
   --
   --  The execution context is populated on the first call and reused on
   --  subsequent calls. Set Clear_Exec_Ctxt to True to force a rebuild of the
   --  DAG (e.g. after adding new actions).
   --
   --  Catch_Exceptions:   if True (default), exceptions raised during
   --                      execution are caught and reported in the return
   --                      value instead of propagated.
   --  Force_Execution:    if True, re-execute even if the action's signature
   --                      is still valid.
   --  Keep_Temp_Files:    if True, temporary files are preserved after
   --                      execution.
   --  No_Warnings_Replay: if True, the saved stderr of a skipped action is
   --                      not replayed.


   --  ACTION MANAGEMENT

   function Db_Filename_Path
     (Self       : in out Object;
      Action     : Actions.Action_Id'Class;
      Must_Exist : Boolean) return Path_Name.Object;

   function Propagate_Actions (Self : Object) return Boolean;
   --  Call the On_Tree_Propagation subprogram for each new action of the tree

   ----------------------------
   -- Iteration on artifacts --
   ----------------------------

   type Artifact_Cursor is private;

   No_Artifact_Element : constant Artifact_Cursor;

   function Has_Element (Position : Artifact_Cursor) return Boolean;

   package Artifact_Iterators is new Ada.Iterator_Interfaces
     (Artifact_Cursor, Has_Element);

   type Artifacts_List (<>) is tagged private
     with Default_Iterator  => Artifact_Iterate,
          Iterator_Element  => Artifacts.Object'Class,
          Constant_Indexing => Constant_Artifact_Reference;

   function Artifact_Iterate
     (List : Artifacts_List) return Artifact_Iterators.Forward_Iterator'Class;

   type Constant_Artifact_Reference_Type
     (Element : not null access constant Artifacts.Object'Class) is
     limited private
       with Implicit_Dereference => Element;

   function Constant_Artifact_Reference
     (Iterator : aliased Artifacts_List;
      Pos      : Artifact_Cursor)
      return Constant_Artifact_Reference_Type;

   package Artifact_Sets is new Ada.Containers.Indefinite_Ordered_Sets
     (GPR2.Build.Artifacts.Object'Class,
      GPR2.Build.Artifacts.Less, GPR2.Build.Artifacts."=");

   package Artifact_Vectors is new Ada.Containers.Indefinite_Vectors
     (Positive, GPR2.Build.Artifacts.Object'Class, GPR2.Build.Artifacts."=");

   --------------------------
   -- Iteration on actions --
   --------------------------

   type Action_Cursor is private;
   No_Action_Element : constant Action_Cursor;

   function Has_Element (Position : Action_Cursor) return Boolean;

   package Action_Iterators is new Ada.Iterator_Interfaces
     (Action_Cursor, Has_Element);

   type Actions_List is tagged private
     with Variable_Indexing => Action_Reference,
          Constant_Indexing => Constant_Action_Reference,
          Default_Iterator  => Action_Iterate,
          Iterator_Element  => Actions.Object'Class;

   function Action_Iterate
     (List : Actions_List) return Action_Iterators.Forward_Iterator'Class;

   type Action_Reference_Type
     (Element : not null access Actions.Object'Class) is limited private
       with Implicit_Dereference => Element;

   function Action_Id_To_Reference
     (Self : aliased in out Object;
      Id   : Actions.Action_Id'Class) return Action_Reference_Type
     with Pre => Self.Is_Defined;

   function Action_Reference
     (Iterator : aliased in out Actions_List;
      Pos      : Action_Cursor) return Action_Reference_Type;

   type Constant_Action_Reference_Type
     (Element : not null access constant Actions.Object'Class) is
     limited private
       with Implicit_Dereference => Element;

   function Constant_Action_Reference
     (Iterator : aliased Actions_List;
      Pos      : Action_Cursor)
      return Constant_Action_Reference_Type;

   function Element (Pos : Action_Cursor) return Actions.Object'Class;

   function All_Actions (Self : Object) return Actions_List'Class;

   function Inputs
     (Self : Object; Action : Actions.Action_Id'Class)
      return Artifacts_List'Class;

   function Outputs
     (Self   : Object;
      Action : Actions.Action_Id'Class) return Artifacts_List'Class;

   function Successors
     (Self     : Object;
      Artifact : Artifacts.Object'Class) return Actions_List'Class;

   function Has_Predecessor
     (Self : Object;
      Artifact : Artifacts.Object'Class) return Boolean;

   function Predecessor
     (Self     : Object;
      Artifact : Artifacts.Object'Class) return Actions.Object'Class;

   function Predecessor_Reference
     (Self     : aliased in out Object;
      Artifact : Artifacts.Object'Class) return Action_Reference_Type;

   -------------------------
   -- Temp files handling --
   -------------------------

   type Temp_File (Path_Len : Natural) is record
      FD   : GNATCOLL.OS.FS.File_Descriptor;
      Path : Filename_Type (1 .. Path_Len);
   end record;

   function Create_Temp_File
     (Self         : Object;
      For_View     : GPR2.Project.View.Object;
      Prefix       : Filename_Type;
      Extension    : Simple_Name := ".tmp";
      Bounded_Path : Boolean := False) return Temp_File
   with Pre => For_View.Kind in With_Object_Dir_Kind;
   --  Apply the build's temporary-directory selection for local and global
   --  files. For bounded consumers, use the system temporary directory if
   --  even a compact name cannot fit in the requested object directory.

   function Get_Or_Create_Temp_File
     (Self         : Object;
      For_View     : GPR2.Project.View.Object;
      Purpose      : Simple_Name;
      Extension    : Simple_Name := ".tmp";
      Bounded_Path : Boolean := False) return Temp_File
   with Pre => For_View.Kind in With_Object_Dir_Kind;

   procedure Clear_Temp_Files (Self : Object);
   --  Make sure all temp files are cleaned up

   -----------------------------------------------
   -- Message reporting for the Build hierarchy --
   -----------------------------------------------

   function Reporter
     (Self : Object) return GPR2.Reporter.Holders.Reference_Type;

   ----------------------
   -- External options --
   ----------------------

   function External_Options
     (Self : Object) return GPR2.Build.External_Options.Object;
   --  Returns the tree external options object

   procedure Set_External_Options
     (Self    : in out Object;
      Options : GPR2.Build.External_Options.Object);

   function Build_Options
     (Self : Object) return GPR2.Build.Options.Build_Options;

   procedure Set_Build_Options
     (Self : in out Object; Options : GPR2.Build.Options.Build_Options);

   ------------------------------
   -- Support for file indexer --
   ------------------------------

   function File_Indexer (Self : Object) return access GPR2.Utils.Hash.Object;

   function File_Index_Save_Path (Self : Object) return Path_Name.Object
     with Pre => Self.Is_Defined;

   --------------------------------------
   -- Helper functions for the Actions --
   --------------------------------------

   function Linker_Lib_Dir_Option (Self : Object) return Value_Type;
   --  returns -L for ld and family, or whatever option for the linker
   --  in use for the build.

   -------------------------------------------------------------------
   -- Helper for tools that processes the DAG without the Scheduler --
   -------------------------------------------------------------------

   function Is_Static_Completion (Self : Object) return Boolean;
   --  True while running a static-completion pass (used by gprclean/gprinstall
   --  /gprls, never by gprbuild).

   procedure Set_Static_Completion (Self : in out Object; Active : Boolean);
   --  Mark the start/end of a static-completion pass.

private

   use type GPR2.Build.Actions.Action_Id'Class;

   function Hash (A : Artifacts.Object'Class) return Ada.Containers.Hash_Type
   is (A.Hash);

   package Build_DB_Maps is new Ada.Containers.Hashed_Maps
     (GPR2.View_Ids.View_Id, Build.View_Db.Object,
      GPR2.View_Ids.Hash, GPR2.View_Ids."=", Build.View_Db."=");

   package Action_Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (GPR2.Build.Actions.Action_Id'Class, GPR2.Build.Actions.Object'Class,
      GPR2.Build.Actions."<", GPR2.Build.Actions."=");

   package Action_Artifacts_Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (GPR2.Build.Actions.Action_Id'Class, Artifact_Vectors.Vector,
      GPR2.Build.Actions."<", Artifact_Vectors."=");

   package Artifact_Actions_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (GPR2.Build.Artifacts.Object'Class, Action_Sets.Set, Hash,
      GPR2.Build.Artifacts."=", Action_Sets."=");

   package Artifact_Action_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (GPR2.Build.Artifacts.Object'Class, Actions.Action_Id'Class, Hash,
      GPR2.Build.Artifacts."=", Actions."=");

   type Object is tagged limited record
   --  Options:
      Src_Option         : Optional_Source_Info_Option := No_Source;
      External_Options   : Build.External_Options.Object;
      Build_Options      : Build.Options.Build_Options;

      Self               : access Object;
      --  Handy self-reference

      Tree               : access GPR2.Tree_Internal.Object;
      --  The project tree

      Build_Dbs          : Build_DB_Maps.Map;
      --  Distributed database objects sources from the views

      Actions            : Action_Maps.Map;
      Artifacts          : Artifact_Sets.Set;
      New_Actions        : Action_Sets.Set;

      Inputs             : Action_Artifacts_Maps.Map;
      --  Input(s) for each action
      Outputs            : Action_Artifacts_Maps.Map;
      --  Artifacts produced by a given action

      Successors         : Artifact_Actions_Maps.Map;
      Predecessor        : Artifact_Action_Maps.Map;

      Src_Generation     : Natural := 0;
      --  See Source_Generation

      Executing          : Boolean := False;
      First_Single_Exec  : Boolean := False;
      --  Indicates whether a first single action execution has already been
      --  done with Execute_Next_Action. If not, the execution context will
      --  be populated.

      Exec_Ctxt          : aliased GPR2.Build.Actions_Scheduler.Context;

      File_Index         : aliased GPR2.Utils.Hash.Object;

      Linker_Lib_Dir_Opt : Unbounded_String;

      Static_Completion  : Boolean := False;
   end record;

   procedure Create
     (Self : in out Object;
      Tree : GPR2.Tree_Internal.Object)
     with Pre => not Self.Is_Defined;

   Undefined : constant Object := (others => <>);

   function Is_Defined (Self : Object) return Boolean is
     (Self.Self /= null);

   function Is_Static_Completion (Self : Object) return Boolean is
     (Self.Static_Completion);

   function Ref (Self : Object) return access Object is
     (Self.Self);

   function Source_Option (Self : Object) return Optional_Source_Info_Option is
     (Self.Src_Option);

   function External_Options
     (Self : Object) return Build.External_Options.Object
   is (Self.External_Options);

   function Build_Options
     (Self : Object) return Build.Options.Build_Options
   is (Self.Build_Options);

   function View_Database
     (Self : Object; View : GPR2.Project.View.Object)
      return Build.View_Db.Object
   is (Self.Build_Dbs.Element (View.Id));

   function View_Database
     (Self : Object;
      View : GPR2.View_Ids.View_Id) return Build.View_Db.Object
   is (Self.Build_Dbs.Element (View));

   function Has_Action
     (Self : Object;
      Id   : Actions.Action_Id'Class) return Boolean
   is (Self.Actions.Contains (Id));

   function Action
     (Self : Object;
      Id   : Actions.Action_Id'Class) return Actions.Object'Class
   is (Self.Actions (Id));

   function Has_Artifact
     (Self     : Object;
      Artifact : Artifacts.Object'Class) return Boolean
   is (Self.Artifacts.Contains (Artifact));

   function File_Indexer (Self : Object) return access GPR2.Utils.Hash.Object
   is (Self.Self.File_Index'Unrestricted_Access);

   type Artifact_List_Kind is (Inputs, Outputs);

   type Artifact_Cursor is record
      Pos     : Artifact_Vectors.Cursor;
      --  Cursor to the artifact vector of an input or output list
      Map_Pos : Action_Artifacts_Maps.Cursor;
      --  Cursor to the action->artifacts map element that contains Pos
   end record;

   No_Artifact_Element : constant Artifact_Cursor := (others => <>);

   function Has_Element (Position : Artifact_Cursor) return Boolean
   is (Artifact_Vectors.Has_Element (Position.Pos));

   type Constant_Artifact_Reference_Type
     (Element : not null access constant Artifacts.Object'Class)
   is limited record
      Ref : Artifact_Vectors.Constant_Reference_Type (Element);
   end record;

   type Artifacts_List is tagged record
      Kind   : Artifact_List_Kind;
      Db     : access Object;
      Action : Action_Maps.Cursor;
   end record;

   type Action_Cursor is record
      Pos     : Action_Maps.Cursor;
      Set_Pos : Action_Sets.Cursor;
   end record;

   No_Action_Element : constant Action_Cursor := (others => <>);

   function Has_Element (Position : Action_Cursor) return Boolean
   is (Action_Maps.Has_Element (Position.Pos));

   function Element (Pos : Action_Cursor) return Actions.Object'Class is
     (Action_Maps.Element (Pos.Pos));

   type Action_Reference_Type
     (Element : not null access Actions.Object'Class)
   is limited record
      Ref : Action_Maps.Reference_Type (Element);
   end record;

   type Constant_Action_Reference_Type
     (Element : not null access constant Actions.Object'Class)
   is limited record
      Ref : Action_Maps.Constant_Reference_Type (Element);
   end record;

   type Action_List_Kind is (Global_List,
                             Successors);

   type Actions_List is tagged record
      Kind     : Action_List_Kind := Global_List;
      Db       : access Object;
      Artifact : Artifact_Sets.Cursor := Artifact_Sets.No_Element;
   end record;

   function All_Actions (Self : Object) return Actions_List'Class is
     (Actions_List'(Kind     => Global_List,
                    Db       => Self.Self,
                    Artifact => Artifact_Sets.No_Element));

   function Inputs
     (Self : Object; Action : Actions.Action_Id'Class)
      return Artifacts_List'Class
   is (Artifacts_List'
         (Kind   => Inputs,
          Db     => Self.Self,
          Action => Self.Actions.Find (Action)));

   function Outputs
     (Self   : Object;
      Action : Actions.Action_Id'Class) return Artifacts_List'Class
   is (Artifacts_List'
         (Kind   => Outputs,
          Db     => Self.Self,
          Action => Self.Actions.Find (Action)));

   function Has_Predecessor
     (Self : Object;
      Artifact : Artifacts.Object'Class) return Boolean
   is (Self.Predecessor.Contains (Artifact));

   function Predecessor
     (Self     : Object;
      Artifact : Artifacts.Object'Class) return Actions.Object'Class
   is (Self.Actions (Self.Predecessor (Artifact)));

   function Predecessor_Reference
     (Self     : aliased in out Object;
      Artifact : Artifacts.Object'Class) return Action_Reference_Type
   is (Self.Action_Id_To_Reference (Self.Predecessor (Artifact)));

   function Successors
     (Self     : Object;
      Artifact : Artifacts.Object'Class) return Actions_List'Class
   is (Actions_List'
         (Kind     => Successors,
          Db       => Self.Self,
          Artifact => Self.Artifacts.Find (Artifact)));

end GPR2.Build.Tree_Db;
