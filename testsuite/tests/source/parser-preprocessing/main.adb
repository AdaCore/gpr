with Ada.Command_Line;
with Ada.Text_IO;

with GPR2.Build.Source;
with GPR2.Options;
with GPR2.Project.Tree;
with GPR2.Project.View;

procedure Main is
   use GPR2;

   Tree : Project.Tree.Object;
   Opts : Options.Object;
begin
   if Ada.Command_Line.Argument_Count = 3 then
      Ada.Text_IO.Put_Line
        ("=== " & Ada.Command_Line.Argument (3) & " ("
         & Ada.Command_Line.Argument (2) & ") ===");
      Opts.Add_Switch
        (Options.X, "SOURCE_DIR=" & Ada.Command_Line.Argument (3));
   else
      Ada.Text_IO.Put_Line
        ("=== " & Ada.Command_Line.Argument (1) & " ("
         & Ada.Command_Line.Argument (2) & ") ===");
   end if;

   Opts.Add_Switch (Options.P, Ada.Command_Line.Argument (1));
   if not Tree.Load (Opts, Absent_Dir_Error => No_Error)
     or else not Tree.Update_Sources (Sources_Units)
   then
      raise Program_Error with "could not load project sources";
   end if;

   declare
      Source : constant Build.Source.Object := Tree.Root_Project.Visible_Source
        (Simple_Name (Ada.Command_Line.Argument (2)));
   begin
      if not Source.Is_Defined then
         raise Program_Error with "source was not discovered";
      end if;

      for Unit of Source.Units loop
         Ada.Text_IO.Put_Line
           (Unit.Index'Image & " " & Unit.Kind'Image & " "
            & String (Unit.Full_Name));
         for Dependency of Unit.Dependencies loop
            Ada.Text_IO.Put_Line ("with " & String (Dependency));
         end loop;
      end loop;
   end;
end Main;
