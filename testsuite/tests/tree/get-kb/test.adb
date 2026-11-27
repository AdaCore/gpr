with Test_Assert; use Test_Assert;

with GPR2; use GPR2;
with GPR2.Options;
with GPR2.Path_Name;
with GPR2.Project;
with GPR2.Project.Tree;
with GPR2.Project.Tree.View_Builder;

function Test return Integer is
   Proj_Opt : Options.Object;
   Status : Boolean;
   Tree : Project.Tree.Object;
begin
   Proj_Opt.Add_Switch (Options.P, "./tree/main.gpr");
   Proj_Opt.Add_Switch (Options.Autoconf, "myconf.cgpr");

   --  Loading the tree in autoconf mode
   Status := Tree.Load (Proj_Opt, Absent_Dir_Error => GPR2.No_Error);
   Assert (Status, "Loading the tree");
   Assert (Tree.Get_KB.Is_Defined, "Get KB");

   Tree.Unload;

   --  Reloading the tree, this time with the configuration file present
   Status := Tree.Load (Proj_Opt, Absent_Dir_Error => GPR2.No_Error);
   Assert (Status, "Loading the tree");
   Assert (Tree.Get_KB.Is_Defined, "Get KB");

   --  Load a virtual tree with the existing configuration

   declare
      Expected_Target : constant Name_Type := Tree.Target;
      Expected_Canonical : constant Name_Type := Tree.Target (True);
      Expected_Cross : constant Boolean := Tree.Is_Cross_Target;
      Root : constant Project.Tree.View_Builder.Object :=
        Project.Tree.View_Builder.Create
          (Path_Name.Create_Directory ("./tree/src"), "Virtual_Project");
      Virtual_Options : Options.Object;
      Virtual_Tree : Project.Tree.Object;
   begin
      Virtual_Options.Add_Switch (Options.Config, "myconf.cgpr");
      Status := Virtual_Tree.Load_Virtual_View
        (Root, Virtual_Options, Absent_Dir_Error => GPR2.No_Error);
      Assert (Status, "Loading the virtual view");
      Assert (Virtual_Tree.Get_KB.Is_Defined, "Virtual view retains its KB");
      Assert (Virtual_Tree.Target = Expected_Target, "Virtual view target");
      Assert
        (Virtual_Tree.Target (True) = Expected_Canonical,
         "Virtual view canonical target");
      Assert
        (Virtual_Tree.Is_Cross_Target = Expected_Cross,
         "Virtual view cross-target detection");
   end;

   return Report;

end Test;
