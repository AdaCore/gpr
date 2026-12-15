with Ada.Text_IO;
with GPR2.Options;
with GPR2.Project.Tree;
with GPR2.Project.View;
with GPR2.Project.Variable;

procedure Main is
   use Ada.Text_IO;
   use GPR2;

   procedure Check (Filename : String) is
      Tree   : Project.Tree.Object;
      Opt    : Options.Object;
      Parent : Project.View.Object;
      Loaded : Boolean;
   begin
      Put_Line ("== " & Filename & " ==");
      Opt.Add_Switch (Options.P, "projects/" & Filename);
      Loaded := Tree.Load (Opt, Absent_Dir_Error => No_Error);
      Put_Line ("loaded: " & Loaded'Img);

      if Loaded then
         Parent := Tree.Root_Project;
         if Tree.Root_Project.Check_Parent (Parent) then
            Put_Line ("parent: " & String (Parent.Name));
         elsif Parent.Is_Defined then
            raise Program_Error with "undefined parent expected";
         else
            Put_Line ("parent: none");
         end if;

         if Tree.Root_Project.Has_Variables ("Result") then
            Put_Line
              ("result: " & Tree.Root_Project.Variable ("Result").Value.Text);
         end if;
      end if;
      Tree.Unload;
   end Check;

begin
   Check ("configured/p-c.gpr");
   Check ("orphan/p-c.gpr");
   Check ("present/p-c.gpr");
   Check ("external/p-c.gpr");
   Check ("direct/p-c.gpr");
   Check ("extends/p-c.gpr");
   Check ("imported-extension/p-c.gpr");
   Check ("extension-chain/p-c.gpr");
   Check ("transitive/p-c.gpr");
   Check ("limited/p-c.gpr");
   Check ("ancestor/p-c-d.gpr");
   Check ("extends-proxy/p-c.gpr");
   Check ("inherited-import/p-c.gpr");
   Check ("extended-orphan/app.gpr");
   Check ("consumer/app.gpr");
   Check ("cycle/proxy.gpr");
   Check ("parent-priority/p-c.gpr");
   Check ("parent-only/p-c.gpr");
   Check ("extension-only/p-c.gpr");
   Check ("nested-parent-fallback/p-c.gpr");
   Check ("qualified-parent-missing/p-c.gpr");
   Check ("missing-variable/p-c.gpr");
   Check ("extension-only/flat.gpr");
   Check ("multi/p-c-d.gpr");
   Check ("aggregate-invalid/agg.gpr");
   Check ("aggregate-valid/agg.gpr");
   Check ("flat.gpr");
end Main;
