--
--  Copyright (C) 2022-2025, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with GNATCOLL.Directed_Graph; use GNATCOLL.Directed_Graph;
with GNATCOLL.OS.Temp;

pragma Warnings (Off);
with GPR2.Build.Artifacts.Files;
with GPR2.Build.Source.Sets;
pragma Warnings (On);

with GPR2.Build.View_Tables;
with GPR2.Containers;
with GPR2.Message;
with GPR2.Project.Attribute;
with GPR2.Project.Attribute_Index;
with GPR2.Project.Registry.Attribute;
with GPR2.Project.View.Vector;
with GPR2.Source_Reference;
with GPR2.Tree_Internal;
with GPR2.Utils.File_IO;

------------------------
-- GPR2.Build.Tree_Db --
------------------------

package body GPR2.Build.Tree_Db is

   package GOF renames GNATCOLL.OS.FS;
   package PRA renames GPR2.Project.Registry.Attribute;
   package PAI renames GPR2.Project.Attribute_Index;

   procedure Create_View_Dbs  (Self : in out Object);
   procedure Populate_Exec_Ctxt (Self : in out Object);
   --  Clear the execution context and rebuild the DAG from scratch

   type Artifact_Internal_Iterator is limited new
     Artifact_Iterators.Forward_Iterator with record
      Db     : access Object;
      Kind   : Artifact_List_Kind;
      Action : Action_Maps.Cursor;
   end record;

   overriding function First
     (Iter : Artifact_Internal_Iterator) return Artifact_Cursor;

   overriding function Next
     (Iter     : Artifact_Internal_Iterator;
      Position : Artifact_Cursor) return Artifact_Cursor;

   function Artifact_Iterate
     (List : Artifacts_List) return Artifact_Iterators.Forward_Iterator'Class
   is (Artifact_Internal_Iterator'
         (Db     => List.Db,
          Kind   => List.Kind,
          Action => List.Action));

   type Action_Internal_Iterator is limited new
     Action_Iterators.Forward_Iterator with record
      Db       : access Object;
      Kind     : Action_List_Kind;
      Artifact : Artifact_Sets.Cursor;
   end record;

   overriding function First
     (Iter : Action_Internal_Iterator) return Action_Cursor;

   overriding function Next
     (Iter : Action_Internal_Iterator;
      Position : Action_Cursor) return Action_Cursor;

   function File_Index_Base_Name (Self : Object) return Filename_Type is
     (".gpr-file-index-" & Self.Tree.Root_Project.Path_Name.Base_Filename
      & ".json");

   function File_Index_Save_Path (Self : Object) return Path_Name.Object is
     (if Self.Tree.Root_Project.Kind in With_Object_Dir_Kind
      then Self.Tree.Root_Project.Object_Directory.Compose
        (Self.File_Index_Base_Name)
      else Self.Tree.Root_Project.Dir_Name.Compose
        (Self.File_Index_Base_Name));

   --------------------
   -- Action_Iterate --
   --------------------

   function Action_Iterate
     (List : Actions_List) return Action_Iterators.Forward_Iterator'Class
   is (Action_Internal_Iterator'
         (Db       => List.Db,
          Kind     => List.Kind,
          Artifact => (if List.Kind = Global_List
                       then Artifact_Sets.No_Element
                       else List.Artifact)));

   ----------------------------
   -- Action_Id_To_Reference --
   ----------------------------

   function Action_Id_To_Reference
     (Self : aliased in out Object;
      Id   : Actions.Action_Id'Class) return Action_Reference_Type
   is
      Ref : constant Action_Maps.Reference_Type := Self.Actions.Reference (Id);
   begin
      return (Element => Ref.Element.all'Unchecked_Access,
              Ref     => Self.Actions.Reference (Id));
   end Action_Id_To_Reference;

   ----------------------
   -- Action_Reference --
   ----------------------

   function Action_Reference
     (Iterator : aliased in out Actions_List;
      Pos      : Action_Cursor) return Action_Reference_Type
   is
      Ref : constant Action_Maps.Reference_Type :=
              Iterator.Db.Actions.Reference (Pos.Pos);
   begin
      return (Element => Ref.Element.all'Unchecked_Access,
              Ref     => Iterator.Db.Actions.Reference (Pos.Pos));
   end Action_Reference;

   ----------------
   -- Add_Action --
   ----------------

   function Add_Action
     (Self     : in out Object;
      Action   : in out Actions.Object'Class) return Boolean
   is
      Curs : Action_Maps.Cursor;
      Done : Boolean;
      Node : GNATCOLL.Directed_Graph.Node_Id;
   begin
      Action.Attach (Self);
      Self.Actions.Insert (Action.UID, Action, Curs, Done);

      if not Done then
         Action := Self.Actions.Reference (Curs);
         return True;
      end if;

      Self.New_Actions.Include (Action.UID);

      Self.Inputs.Insert (Action.UID, Artifact_Vectors.Empty_Vector);
      Self.Outputs.Insert (Action.UID, Artifact_Vectors.Empty_Vector);

      if Self.Executing then
         --  Adding a new action while executing the graph: we need to
         --  amend the Execution context.
         --  This needs to be done before adding calling Add_Input or
         --  Add_Output for this action, because these functions rely on
         --  Self.Exec_Ctxt.Nodes.

         Node := Self.Exec_Ctxt.Graph.Add_Node;
         Self.Exec_Ctxt.Actions.Insert (Node, Action.UID);
         Self.Exec_Ctxt.Nodes.Insert (Action.UID, Node);
      end if;

      if not Action.On_Tree_Insertion (Self) then
         return False;
      end if;

      --  Some actions produce no artifacts but only output their result to the
      --  standard output. To enable reusing this output in other actions,
      --  a fake unique artifact is created per action, simplifying the
      --  insertion of DAG dependencies in such cases.

      if not Self.Add_Output (Action.UID, Action.UID_Artifact) then
         return False;
      end if;

      Action := Self.Actions.Reference (Curs);

      return True;
   end Add_Action;

   ------------------
   -- Add_Artifact --
   ------------------

   procedure Add_Artifact
     (Self     : in out Object;
      Artifact : Artifacts.Object'Class)
   is
      Curs : Artifact_Sets.Cursor;
      Done : Boolean;
   begin
      Self.Artifacts.Insert (Artifact, Curs, Done);

      if Done then
         Self.Successors.Insert (Artifact, Action_Sets.Empty_Set);
      end if;
   end Add_Artifact;

   ---------------
   -- Add_Input --
   ---------------

   procedure Add_Input
     (Self     : in out Object;
      Action   : Actions.Action_Id'Class;
      Artifact : Artifacts.Object'Class)
   is
      Pred : Artifact_Action_Maps.Cursor;
   begin
      Self.Add_Artifact (Artifact);

      declare
         Succs : constant Artifact_Actions_Maps.Reference_Type :=
                   Self.Successors.Reference (Artifact);
      begin
         --  Equivalent to checking Inputs, but Successors is a set

         if not Succs.Contains (Action) then
            Succs.Insert (Action);
            Self.Inputs.Reference (Action).Append (Artifact);
         end if;
      end;

      if Self.Executing then
         --  need to amend the execution context dependencies
         Pred := Self.Predecessor.Find (Artifact);

         if Artifact_Action_Maps.Has_Element (Pred)
           and then Self.Exec_Ctxt.Nodes.Contains
                      (Artifact_Action_Maps.Element (Pred))
         then
            Self.Exec_Ctxt.Graph.Add_Predecessor
              (Node        => Self.Exec_Ctxt.Nodes (Action),
               Predecessor =>
                 Self.Exec_Ctxt.Nodes (Artifact_Action_Maps.Element (Pred)));
         end if;
      end if;
   end Add_Input;

   ----------------
   -- Add_Output --
   ----------------

   function Add_Output
     (Self     : in out Object;
      Action   : Actions.Action_Id'Class;
      Artifact : Artifacts.Object'Class) return Boolean
   is
      use type Actions.Action_Id;
      Pred     : Artifact_Action_Maps.Cursor;

   begin
      Self.Add_Artifact (Artifact);

      Pred := Self.Predecessor.Find (Artifact);

      if Artifact_Action_Maps.Has_Element (Pred) then
         if Self.Predecessor (Pred) /= Action then
            --  Two actions produce the same output, raise an error
            if Artifact in GPR2.Build.Artifacts.Files.Object'Class then
               Self.Tree.Reporter.Report
                 (GPR2.Message.Create
                    (GPR2.Message.Critical_Error,
                     '"'
                     & Action.Image
                     & """ and """
                     & Self.Predecessor (Artifact).Image
                     & """ produce the same output """
                     & String
                         (GPR2.Build.Artifacts.Files.Object'Class (Artifact)
                            .Path
                            .Simple_Name)
                     & '"',
                     GPR2.Source_Reference.Object
                       (GPR2.Source_Reference.Create
                          (GPR2.Build.Artifacts.Files.Object'Class (Artifact)
                             .Path
                             .Value,
                           0,
                           0))));
            else
               Self.Tree.Reporter.Report
                 (GPR2.Message.Create
                    (GPR2.Message.Critical_Error,
                     '"'
                     & Action.Image
                     & """ and """
                     & Self.Predecessor (Artifact).Image
                     & """ produce the same output """
                     & Artifact.Image
                     & '"'));
            end if;

            return False;
         end if;
      else
         --  Not produced by anything yet, so not an output of Action either

         Self.Predecessor.Insert (Artifact, Action);
         Self.Outputs.Reference (Action).Append (Artifact);
      end if;

      if Self.Executing then
         for Id of Self.Successors (Artifact) loop
            Self.Exec_Ctxt.Graph.Add_Predecessor
              (Node        => Self.Exec_Ctxt.Nodes (Id),
               Predecessor => Self.Exec_Ctxt.Nodes (Action));
         end loop;
      end if;

      return True;
   end Add_Output;

   ----------------------
   -- Clear_Temp_Files --
   ----------------------

   procedure Clear_Temp_Files (Self : Object) is
   begin
      for V_Db of Self.Build_Dbs loop
         declare
            Data_Ref : constant View_Tables.View_Data_Ref :=
                         View_Tables.Get_Ref (V_Db);
            Dead     : Boolean with Unreferenced;
         begin
            for Temp of Data_Ref.Temp_Files loop
               Dead := GPR2.Utils.File_IO.Remove_File (String (Temp));
            end loop;

            Data_Ref.Temp_Files.Clear;
         end;
      end loop;
   end Clear_Temp_Files;

   -------------------------------
   -- Constant_Action_Reference --
   -------------------------------

   function Constant_Action_Reference
     (Iterator : aliased Actions_List;
      Pos      : Action_Cursor) return Constant_Action_Reference_Type
   is
      Ref : constant Action_Maps.Constant_Reference_Type :=
              Iterator.Db.Actions.Constant_Reference (Pos.Pos);
   begin
      return (Element => Ref.Element.all'Unchecked_Access,
              Ref     => Iterator.Db.Actions.Constant_Reference (Pos.Pos));
   end Constant_Action_Reference;

   ---------------------------------
   -- Constant_Artifact_Reference --
   ---------------------------------

   function Constant_Artifact_Reference
     (Iterator : aliased Artifacts_List;
      Pos      : Artifact_Cursor) return Constant_Artifact_Reference_Type
   is
      Ref : constant Artifact_Vectors.Constant_Reference_Type :=
              (case Iterator.Kind is
               when Inputs  =>
                  Iterator.Db.Inputs.Constant_Reference
                    (Pos.Map_Pos).Constant_Reference (Pos.Pos),
               when Outputs =>
                  Iterator.Db.Outputs.Constant_Reference
                    (Pos.Map_Pos).Constant_Reference (Pos.Pos));
   begin
      return (Element => Ref.Element.all'Unchecked_Access,
              Ref     =>
                (case Iterator.Kind is
                 when Inputs  =>
                    Iterator.Db.Inputs.Constant_Reference
                      (Pos.Map_Pos).Constant_Reference (Pos.Pos),
                 when Outputs =>
                    Iterator.Db.Outputs.Constant_Reference
                      (Pos.Map_Pos).Constant_Reference (Pos.Pos)));
   end Constant_Artifact_Reference;

   ------------
   -- Create --
   ------------

   procedure Create
     (Self : in out Object;
      Tree : GPR2.Tree_Internal.Object)
   is
   begin
      if Self.Self = null then
         Self.Self := Self'Unrestricted_Access;
         Self.Tree := Tree.Reference;
      end if;

      Self.Create_View_Dbs;

      --  Load the file index if possible

      Self.File_Index :=
        GPR2.Utils.Hash.Load (Self.File_Index_Save_Path);
   end Create;

   ----------------------
   -- Create_Temp_File --
   ----------------------

   function Create_Temp_File
     (Self         : Object;
      For_View     : GPR2.Project.View.Object;
      Prefix       : Filename_Type;
      Extension    : Simple_Name := ".tmp";
      Bounded_Path : Boolean := False) return Temp_File
   is
      Dir : constant String :=
        (if Self.Build_Options.Use_Obj_Dir_As_Temp_Dir
         then For_View.Object_Directory.String_Value
         else GNATCOLL.OS.Temp.System_Temp_Dir);
      File : constant GPR2.Utils.File_IO.Temp_File :=
        GPR2.Utils.File_IO.Create_Temp_File
          (String (Prefix), String (Extension), Dir, Bounded_Path,
           Reporter => Self.Reporter);
   begin
      return (Path_Len => File.Path'Length,
              FD       => File.FD,
              Path     => Filename_Type (File.Path));
   end Create_Temp_File;

   ---------------------
   -- Create_View_Dbs --
   ---------------------

   procedure Create_View_Dbs  (Self : in out Object) is
      Db_Inst : View_Db.Object;

   begin
      for V of Self.Tree.Ordered_Views loop
         if V.Kind in GPR2.Build.View_Tables.With_View_Db then
            declare
               Db_Data : View_Tables.View_Data
                           (Is_Root => V.Is_Namespace_Root);
            begin
               Db_Data.View    := V;
               Db_Data.Tree_Db := Self.Self;
               Db_Data.Visible_Source_Closure :=
                 V.Closure (False, False, True);
               Db_Inst := View_Tables.View_Base_For (Db_Data);
               Self.Build_Dbs.Insert (V.Id, Db_Inst);
            end;
         end if;
      end loop;
   end Create_View_Dbs;

   ----------------------
   -- DB_Filename_Path --
   ----------------------

   function Db_Filename_Path
     (Self       : in out Object;
      Action     : Actions.Action_Id'Class;
      Must_Exist : Boolean) return Path_Name.Object
   is
      Curs   : constant Action_Maps.Cursor := Self.Actions.Find (Action);
      Result : Path_Name.Object;
      Found  : Boolean := False;

   begin
      Result := Self.Actions.Reference (Curs).View.Object_Directory.Compose
        (Self.Actions.Reference (Curs).UID.Db_Filename);

      if Must_Exist then
         Found := Result.Exists;

         declare
            Action_Instance : Actions.Object'Class :=
                                Action_Maps.Element (Curs);
         begin
            while not Found and then Action_Instance.Is_Extending loop
               Action_Instance := Action_Instance.Extended;
               Result := Action_Instance.View.Object_Directory.Compose
                 (Action_Instance.UID.Db_Filename);

               Found := Result.Exists;
            end loop;
         end;
      end if;

      if not Must_Exist or else Found then
         return Result;
      else
         return Path_Name.Undefined;
      end if;
   end Db_Filename_Path;

   -------------
   -- Execute --
   -------------

   function Execute
     (Self              : in out Object;
      Actions_Scheduler : in out GPR2.Build.Actions_Scheduler.Object'Class;
      Options           : GPR2.Build.Actions_Scheduler.Options'Class;
      Make_JS           : in out GPR2.Build.Jobserver.Object)
      return GPR2.Build.Actions_Scheduler.Execution_Status
   is
   begin
      Populate_Exec_Ctxt (Self);

      if not Self.Actions.Is_Empty then
         Self.Executing := True;
         Actions_Scheduler.Execute
           (Self.Self,
            Context => Self.Exec_Ctxt'Access,
            Options => Options,
            Make_JS => Make_JS);

         Self.Executing := False;
         Self.Exec_Ctxt.Graph.Clear;
         Self.Exec_Ctxt.Actions.Clear;
         Self.Exec_Ctxt.Nodes.Clear;
      end if;

      --  Save the file index of the involved artifacts
      begin
         Self.File_Index.Save (Self.File_Index_Save_Path);
      exception
         when others =>
            --  Ignore issues when saving the index: this is optimization
            --  and not being able to save the index don't impact the
            --  functionality of libgpr2.
            null;
      end;

      return Self.Exec_Ctxt.Status;
   end Execute;

   -------------------------
   -- Execute_Next_Action --
   -------------------------

   function Execute_Next_Action
     (Self               : in out Object;
      Catch_Exceptions   : Boolean := True;
      Force_Execution    : Boolean := False;
      Keep_Temp_Files    : Boolean := False;
      No_Warnings_Replay : Boolean := False;
      Clear_Exec_Ctxt    : Boolean := False)
      return GPR2.Build.Actions_Scheduler.Action_Report
   is
   begin
      if not Self.First_Single_Exec or else Clear_Exec_Ctxt then
         Self.First_Single_Exec := True;
         Populate_Exec_Ctxt (Self);
      end if;

      Self.Executing := True;
      declare
         Result : constant GPR2.Build.Actions_Scheduler.Action_Report :=
           GPR2.Build.Actions_Scheduler.Execute_Next_Action
             (Self.Self,
              Context            => Self.Exec_Ctxt'Access,
              Catch_Exceptions   => Catch_Exceptions,
              Force_Execution    => Force_Execution,
              Keep_Temp_Files    => Keep_Temp_Files,
              No_Warnings_Replay => No_Warnings_Replay);
      begin
         --  Save the file index of the involved artifacts
         Self.File_Index.Save (Self.File_Index_Save_Path);
         Self.Executing := False;

         return Result;
      exception
         when others =>
            --  Ignore issues when saving the index: this is optimization
            --  and not being able to save the index don't impact the
            --  functionality of libgpr2.

            Self.Executing := False;
            return Result;
      end;
   end Execute_Next_Action;

   -----------
   -- First --
   -----------

   overriding function First
     (Iter : Artifact_Internal_Iterator) return Artifact_Cursor
   is
      Res     : Artifact_Cursor;
      Map_Pos : Action_Artifacts_Maps.Cursor;

   begin
      if Iter.Db.Artifacts.Is_Empty then
         return No_Artifact_Element;
      end if;

      case Iter.Kind is
         when Inputs =>
            Map_Pos := Iter.Db.Inputs.Find
              (Action_Maps.Key (Iter.Action));
            Res :=
              (Pos     => Iter.Db.Inputs.Constant_Reference (Map_Pos).First,
               Map_Pos => Map_Pos);

         when Outputs =>
            Map_Pos := Iter.Db.Outputs.Find (Action_Maps.Key (Iter.Action));
            Res :=
              (Pos     => Iter.Db.Outputs.Constant_Reference (Map_Pos).First,
               Map_Pos => Map_Pos);

      end case;

      if not Artifact_Vectors.Has_Element (Res.Pos) then
         return No_Artifact_Element;
      else
         return Res;
      end if;
   end First;

   -----------
   -- First --
   -----------

   overriding function First
     (Iter : Action_Internal_Iterator) return Action_Cursor
   is
      Res : Action_Cursor;
   begin
      if Iter.Db.Actions.Is_Empty then
         return No_Action_Element;
      end if;

      case Iter.Kind is
         when Global_List =>
            return (Pos     => Iter.Db.Actions.First,
                    Set_Pos => Action_Sets.No_Element);

         when Successors =>
            if not Artifact_Sets.Has_Element (Iter.Artifact) then
               return No_Action_Element;
            end if;

            declare
               Artifact : constant Artifacts.Object'Class :=
                            Iter.Db.Artifacts.Element (Iter.Artifact);
            begin
               Res.Set_Pos :=
                 Iter.Db.Successors.Constant_Reference (Artifact).First;

               if not Action_Sets.Has_Element (Res.Set_Pos) then
                  return No_Action_Element;
               else
                  Res.Pos :=
                    Iter.Db.Actions.Find (Action_Sets.Element (Res.Set_Pos));
                  return Res;
               end if;
            end;
      end case;
   end First;

   -----------------------------
   -- Get_Or_Create_Temp_File --
   -----------------------------

   function Get_Or_Create_Temp_File
     (Self         : Object;
      For_View     : GPR2.Project.View.Object;
      Purpose      : Simple_Name;
      Extension    : Simple_Name := ".tmp";
      Bounded_Path : Boolean := False) return Temp_File
   is
      Data : constant View_Tables.View_Data_Ref :=
               View_Tables.Get_Ref (Self.Build_Dbs (For_View.Id));

   begin
      if Data.Temp_Files.Contains (Purpose) then
         declare
            Path : constant Filename_Type := Data.Temp_Files.Element (Purpose);
         begin
            return
              (Path_Len => Path'Length,
               FD       => GOF.Null_FD,
               Path     => Path);
         end;
      else
         declare
            File   : constant Temp_File :=
                       Self.Create_Temp_File
                         (For_View     => For_View,
                          Prefix       => "." & Purpose,
                          Extension    => Extension,
                          Bounded_Path => Bounded_Path);
            Dest   : constant Filename_Type :=
                       File.Path;
            FD     : constant GOF.File_Descriptor :=
                       File.FD;

            use type GOF.File_Descriptor;
         begin
            pragma Assert (FD /= GOF.Null_FD
                           and then FD /= GOF.Invalid_FD,
                           "could not create " & String (Dest));

            Data.Temp_Files.Insert (Purpose, Dest);

            return
              (Path_Len => Dest'Length,
               FD       => FD,
               Path     => Dest);
         end;
      end if;
   end Get_Or_Create_Temp_File;

   ------------------------------
   -- Invalidate_Source_Caches --
   ------------------------------

   procedure Invalidate_Source_Caches (Self : in out Object) is
   begin
      Self.Src_Generation := Self.Src_Generation + 1;
   end Invalidate_Source_Caches;

   ---------------------------
   -- Linker_Lib_Dir_Option --
   ---------------------------

   function Linker_Lib_Dir_Option (Self : Object) return Value_Type is
      Attr : GPR2.Project.Attribute.Object;
   begin
      if Length (Self.Linker_Lib_Dir_Opt) = 0 then
         if Self.Tree.Has_Configuration then
            Attr := Self.Tree.Configuration.Corresponding_View.Attribute
              (PRA.Linker_Lib_Dir_Option);
         end if;

         if Attr.Is_Defined then
            Self.Self.Linker_Lib_Dir_Opt := +Attr.Value.Text;
         else
            Self.Self.Linker_Lib_Dir_Opt := To_Unbounded_String ("-L");
         end if;
      end if;

      return -Self.Linker_Lib_Dir_Opt;
   end Linker_Lib_Dir_Option;

   ----------
   -- Next --
   ----------

   overriding function Next
     (Iter     : Artifact_Internal_Iterator;
      Position : Artifact_Cursor) return Artifact_Cursor
   is
      Res : Artifact_Cursor := Position;
   begin
      Artifact_Vectors.Next (Res.Pos);

      if not Artifact_Vectors.Has_Element (Res.Pos) then
         return No_Artifact_Element;
      end if;

      return Res;
   end Next;

   ----------
   -- Next --
   ----------

   overriding function Next
     (Iter : Action_Internal_Iterator;
      Position : Action_Cursor) return Action_Cursor
   is
      Res : Action_Cursor := Position;
   begin
      case Iter.Kind is
         when Global_List =>
            Action_Maps.Next (Res.Pos);

         when Successors =>
            Action_Sets.Next (Res.Set_Pos);

            if not Action_Sets.Has_Element (Res.Set_Pos) then
               return No_Action_Element;
            else
               Res.Pos :=
                 Iter.Db.Actions.Find (Action_Sets.Element (Res.Set_Pos));
            end if;
      end case;

      return Res;
   end Next;

   ------------------------
   -- Populate_Exec_Ctxt --
   ------------------------

   procedure Populate_Exec_Ctxt (Self : in out Object) is
      Node : GNATCOLL.Directed_Graph.Node_Id;
      Pred : Artifact_Action_Maps.Cursor;
   begin
      GPR2.Build.Actions_Scheduler.Clear (Self.Exec_Ctxt);

      --  First ensure all actions correspond to a node in the DAG

      for Action of Self.Actions loop
         if not Action.View.Is_Externally_Built then
            Node := Self.Exec_Ctxt.Graph.Add_Node;
            Self.Exec_Ctxt.Actions.Insert (Node, Action.UID);
            Self.Exec_Ctxt.Nodes.Insert (Action.UID, Node);
         end if;
      end loop;

      --  Now propagate the dependencies

      for Action of Self.Actions loop
         if not Action.View.Is_Externally_Built then
            for Input of Self.Inputs (Action.UID) loop
               --  Find the action that generated this input
               Pred := Self.Predecessor.Find (Input);

               if Artifact_Action_Maps.Has_Element (Pred)
                 and then not Artifact_Action_Maps.Element
                   (Pred).View.Is_Externally_Built
               then
                  Self.Exec_Ctxt.Graph.Add_Predecessor
                    (Node        => Self.Exec_Ctxt.Nodes (Action.UID),
                     Predecessor =>
                       Self.Exec_Ctxt.Nodes
                         (Artifact_Action_Maps.Element (Pred)));
               end if;
            end loop;

            for Output of Self.Outputs (Action.UID) loop
               for Suc of Self.Successors (Output) loop
                  Self.Exec_Ctxt.Graph.Add_Predecessor
                    (Node        => Self.Exec_Ctxt.Nodes (Suc),
                     Predecessor => Self.Exec_Ctxt.Nodes (Action.UID));
               end loop;
            end loop;
         end if;
      end loop;
   end Populate_Exec_Ctxt;

   -----------------------
   -- Propagate_Actions --
   -----------------------

   function Propagate_Actions (Self : Object) return Boolean is
      New_Actions : Action_Sets.Set;
   begin
      loop
         if not Self.New_Actions.Is_Empty then
            New_Actions.Union (Self.New_Actions);
            Self.Self.New_Actions.Clear;
         end if;

         exit when New_Actions.Is_Empty;

         declare
            Item : constant Actions.Action_Id'Class :=
                     New_Actions.First_Element;
            Act  : Actions.Object'Class :=
                     Self.Actions.Element (Item);
         begin
            New_Actions.Delete_First;

            if not Act.On_Tree_Propagation then
               return False;
            end if;

            Self.Self.Action_Id_To_Reference (Item) := Act;
         end;
      end loop;

      return True;
   end Propagate_Actions;

   ------------------------
   -- Redirect_Consumers --
   ------------------------

   procedure Redirect_Consumers
     (Self     : in out Object;
      Old      : Artifacts.Object'Class;
      Value    : Artifacts.Object'Class;
      Redirect : access function
                   (Action : in out Actions.Object'Class) return Boolean)
   is
      C_Succ    : constant Artifact_Actions_Maps.Cursor :=
                    Self.Successors.Find (Old);
      Consumers : Action_Sets.Set;
      Switched  : Boolean;

   begin
      if not Artifact_Actions_Maps.Has_Element (C_Succ) then
         return;
      end if;

      --  Snapshot the consumers: the loop below updates Self.Successors

      Consumers := Self.Successors (C_Succ);

      for Id of Consumers loop
         --  Hold no reference to the action while the tree is updated

         declare
            Ref : constant Action_Reference_Type :=
                    Self.Action_Id_To_Reference (Id);
         begin
            Switched := Redirect (Ref.Element.all);
         end;

         if Switched then
            declare
               Input_List : constant Action_Artifacts_Maps.Reference_Type :=
                              Self.Inputs.Reference (Id);
               C          : Artifact_Vectors.Cursor :=
                              Input_List.Find (Old);
            begin
               if Artifact_Vectors.Has_Element (C) then
                  Input_List.Delete (C);
               end if;
            end;

            Self.Successors.Reference (Old).Exclude (Id);
            Self.Add_Input (Id, Value);
         end if;
      end loop;
   end Redirect_Consumers;

   -------------
   -- Refresh --
   -------------

   procedure Refresh
     (Self           : in out Object;
      Option         : Source_Info_Option;
      Messages       : out GPR2.Log.Object;
      Matching_Units : Boolean := True)
   is
      Views : constant Project.View.Vector.Object := Self.Tree.Ordered_Views;
   begin
      Self.Src_Option := Option;

      Self.Invalidate_Source_Caches;
      for V of Views loop
         if V.Kind in GPR2.Build.View_Tables.With_View_Db then
            View_Tables.Reset_Sources (View_Tables.Get_Data (Self.Self, V));
         end if;
      end loop;

      --  Load extension chains before resolving separates

      for V of Views loop
         if V.Kind in With_Source_Dirs_Kind and then not V.Is_Extended then
            View_Tables.Load_Sources
              (View_Tables.Get_Data (Self.Self, V), Messages, Matching_Units);
         end if;
      end loop;

      for V of Views loop
         if V.Kind in With_Object_Dir_Kind then
            View_Tables.Resolve_Separates
              (View_Tables.Get_Data (Self.Self, V), Messages);
         end if;
      end loop;

      --  Do a set of checks for tree/view validity/errors

      for V of Views loop
         if V.Kind in With_Source_Dirs_Kind
           and then not V.Is_Runtime
           and then not V.Is_Externally_Built
         then
            --  Check languages

            declare
               SF   : constant Project.Attribute.Object :=
                        V.Attribute (PRA.Source_Files);
               V_Db : constant GPR2.Build.View_Tables.View_Data_Ref :=
                        View_Tables.Get_Data (Self.Self, V);
            begin
               if not SF.Is_Defined
                 or else not SF.Values.Is_Empty
               then
                  for L of V.Languages loop
                     declare
                        Lang : constant Language_Id := +Name_Type (L.Text);
                     begin
                        --  Don't print the warning for Extended projects:
                        --  only interesting for the extending one.

                        if (not V_Db.Langs_Usage.Contains (Lang)
                            or else V_Db.Langs_Usage (Lang) = 0)
                          and then V.Attribute (PRA.Compiler.Driver,
                                                PAI.Create (Lang)).Is_Defined
                          and then not V.Is_Extended
                        then
                           Messages.Append
                             (Message.Create
                                (Message.Warning,
                                 "there are no sources of language """ & L.Text
                                 & """ in this project",
                                 L));
                        end if;
                     end;
                  end loop;
               end if;
            end;
         end if;
      end loop;

      for V of Self.Tree.Namespace_Root_Projects loop
         if V.Kind in GPR2.Build.View_Tables.With_View_Db then
            V.Check_Mains (Messages);
         end if;
      end loop;

      if Self.Src_Option >= Sources_Units then
         for V of Self.Tree.Namespace_Root_Projects loop
            if V.Kind in GPR2.Build.View_Tables.With_View_Db then
               declare
                  V_Db : constant View_Tables.View_Data_Ref :=
                           View_Tables.Get_Data (Self.Self, V);
               begin
                  for U of V_Db.CUs loop
                     U.Check_Name_Validity (Messages);
                  end loop;
               end;
            end if;
         end loop;

         for V of Views loop
            if V.Kind in GPR2.Build.View_Tables.With_View_Db then
               declare
                  use GPR2.Containers;
                  Closure : GPR2.Project.View.Vector.Object;
                  Found   : Boolean;
               begin
                  if V.Kind /= K_Aggregate_Library then
                     Closure.Append (V);
                  else
                     for Agg of V.Aggregated loop
                        Closure.Append (Agg);
                     end loop;
                  end if;

                  if V.Is_Library
                    and then not V.Is_Extended
                  then
                     for C in V.Interface_Units.Iterate loop
                        Found := False;

                        for Sub of Closure loop
                           if View_Tables.Get_Data
                             (Self.Self, Sub).Own_CUs.Contains
                             (Unit_Name_To_Sloc.Key (C))
                           then
                              Found := True;
                              exit;
                           end if;
                        end loop;

                        if not Found then
                           Messages.Append
                             (Message.Create
                                (Message.Critical_Error,
                                 "source for interface unit '" &
                                 String (Unit_Name_To_Sloc.Key (C)) &
                                 "' not found",
                                 Unit_Name_To_Sloc.Element (C)));
                        end if;
                     end loop;
                  end if;

                  for C in V.Interface_Sources.Iterate loop
                     Found := False;

                     for Sub of Closure loop
                        if View_Tables.Get_Data
                          (Self.Self, Sub).Basenames.Contains
                          (Source_Path_To_Sloc.Key (C))
                        then
                           Found := True;
                           exit;
                        end if;
                     end loop;

                     if not Found then
                        Messages.Append
                          (Message.Create
                             (Message.Critical_Error,
                              "source for interface '" &
                                String (Source_Path_To_Sloc.Key (C)) &
                                "' not found",
                              Source_Path_To_Sloc.Element (C)));
                     end if;
                  end loop;
               end;
            end if;
         end loop;
      end if;
      Self.Update_Runtime_Overrides;
   end Refresh;

   ----------------------
   -- Replace_Artifact --
   ----------------------

   procedure Replace_Artifact
     (Self  : in out Object;
      Old   : Artifacts.Object'Class;
      Value : Artifacts.Object'Class)
   is
      C_Glob  : Artifact_Sets.Cursor;
      C       : Artifact_Vectors.Cursor;
      C_Succ  : Artifact_Actions_Maps.Cursor;
      C_New   : Artifact_Actions_Maps.Cursor;
      C_Pred  : Artifact_Action_Maps.Cursor;
      Success : Boolean;

   begin
      --  ??? This is mainly used in case of extended projects. In this context
      --  it would certainly be desirable to filter on namespace_root views
      --  so that we don't mess with artifacts expected for a given subtree
      --  where e.g. the artifact is not inherited with another subtree where
      --  the artifact is now located in some extending view.

      C_Glob := Self.Artifacts.Find (Old);
      pragma Assert
        (Artifact_Sets.Has_Element (C_Glob),
         "Replace_Artifact: cannot find old artifact '" &
           Old.Serialize & "'");
      Self.Artifacts.Delete (C_Glob);

      Self.Artifacts.Insert (Value, C_Glob, Success);
      pragma Assert
        (Success,
         "Replace_Artifact: cannot insert new artifact '" &
           Value.Serialize & "'");

      Self.Successors.Insert (Value, Action_Sets.Empty_Set, C_New, Success);
      pragma Assert
        (Success,
         "Replace_Artifact: cannot setup list of successors for '" &
           Value.Serialize & "'");

      C_Succ := Self.Successors.Find (Old);

      for Succ of Self.Successors (C_Succ) loop
         Self.Successors (C_New).Include (Succ);
         C := Self.Inputs (Succ).Find (Old);

         if Artifact_Vectors.Has_Element (C) then
            Self.Inputs (Succ).Replace_Element (C, Value);
         end if;
      end loop;

      Self.Successors.Delete (C_Succ);

      C_Pred := Self.Predecessor.Find (Old);

      if Artifact_Action_Maps.Has_Element (C_Pred) then
         Self.Predecessor.Include
           (Value, Artifact_Action_Maps.Element (C_Pred));

         C := Self.Outputs
           (Artifact_Action_Maps.Element (C_Pred)).Find (Old);

         if Artifact_Vectors.Has_Element (C) then
            Self.Outputs
              (Artifact_Action_Maps.Element
                 (C_Pred)).Replace_Element (C, Value);
         end if;

         Self.Predecessor.Delete (C_Pred);
      end if;
   end Replace_Artifact;

   --------------
   -- Reporter --
   --------------

   function Reporter
     (Self : Object) return GPR2.Reporter.Holders.Reference_Type
   is
   begin
      return Self.Tree.Reporter;
   end Reporter;

   -----------------------
   -- Set_Build_Options --
   -----------------------

   procedure Set_Build_Options
     (Self : in out Object;
      Options : GPR2.Build.Options.Build_Options) is
   begin
      Self.Build_Options := Options;
   end Set_Build_Options;

   --------------------------
   -- Set_External_Options --
   --------------------------

   procedure Set_External_Options
     (Self    : in out Object;
      Options : GPR2.Build.External_Options.Object) is
   begin
      Self.External_Options := Options;
   end Set_External_Options;

   ----------------------------
   -- Set_Static_Completion --
   ----------------------------

   procedure Set_Static_Completion (Self : in out Object; Active : Boolean) is
   begin
      Self.Static_Completion := Active;
   end Set_Static_Completion;

   -----------------------
   -- Source_Generation --
   -----------------------

   function Source_Generation (Self : Object) return Natural is
     (Self.Src_Generation);

   ------------
   -- Unload --
   ------------

   procedure Unload
     (Self : in out Object;
      Complete : Boolean := True) is
   begin
      Self.Build_Dbs.Clear;

      if Complete then
         Self.Self := null;
         Self.Tree := null;
         Self.External_Options.Clear;
      else
         Self.Create_View_Dbs;
      end if;
   end Unload;

   ------------------------------
   -- Update_Runtime_Overrides --
   ------------------------------

   procedure Update_Runtime_Overrides (Self : Object) is
   begin
      for Db of Self.Build_Dbs loop
         View_Tables.Update_Runtime_Overrides (View_Tables.Get_Ref (Db));
      end loop;
   end Update_Runtime_Overrides;

begin

   GPR2.Tree_Internal.Init_Tree_Database := Create'Access;

end GPR2.Build.Tree_Db;
