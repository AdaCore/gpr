with Ada.Command_Line;
with Ada.Text_IO;
with GPR2.Message;
with GPR2.Reporter;
with GPR2.Reporter.Console;
with GPR2.Reporter.Terminal;
with GPR2.Terminal;

procedure Test is
   File : Ada.Text_IO.File_Type;

   function Create_Reporter return GPR2.Reporter.Object'Class;

   ---------------------
   -- Create_Reporter --
   ---------------------

   function Create_Reporter return GPR2.Reporter.Object'Class is
   begin
      if Ada.Command_Line.Argument_Count > 0
        and then Ada.Command_Line.Argument (1) = "redirect"
      then
         Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, "redirected.out");
         Ada.Text_IO.Set_Output (File);
      end if;

      if (Ada.Command_Line.Argument_Count > 0
          and then Ada.Command_Line.Argument (1) = "plain")
        or else not GPR2.Terminal.Is_Supported (8, 4)
      then
         return GPR2.Reporter.Console.Create;
      else
         return GPR2.Reporter.Terminal.Create;
      end if;
   end Create_Reporter;

   Reporter : GPR2.Reporter.Object'Class := Create_Reporter;
begin
   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) in "failed" | "warning"
   then
      Reporter.Start_Activity
        ("one", Ada.Command_Line.Argument (1) & " action");
      Reporter.Refresh_Activities;
      Reporter.Finish_Activity
        ("one", Level => (if Ada.Command_Line.Argument (1) = "failed"
                          then GPR2.Message.Non_Critical_Error
                          else GPR2.Message.Warning));
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "cycle"
   then
      Reporter.Start_Activity ("one", "first action");
      for Frame in 1 .. 20 loop
         Reporter.Refresh_Activities;
         delay 0.12;
      end loop;
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "refresh"
   then
      Reporter.Start_Activity ("one", "first action");
      Reporter.Start_Activity
        ("two", (if Ada.Command_Line.Argument_Count > 1
                 then Ada.Command_Line.Argument (2) else "second action"));
      for Frame in 1 .. 4 loop
         Reporter.Refresh_Activities;
         delay 0.12;
      end loop;
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "grow"
   then
      Reporter.Start_Activity ("one", "first action");
      Reporter.Refresh_Activities;
      delay 0.12;
      Reporter.Start_Activity ("two", "second action");
      Reporter.Refresh_Activities;
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "hidden"
   then
      for Index in 1 .. 4 loop
         Reporter.Start_Activity
           (Index'Image, "long activity" & Index'Image & " suffix");
      end loop;
      Reporter.Refresh_Activities;
      for Index in 5 .. 20 loop
         Reporter.Start_Activity
           (Index'Image, "long activity" & Index'Image & " suffix");
      end loop;
      delay 0.12;
      Reporter.Refresh_Activities;
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "burst"
   then
      for Index in 1 .. 40 loop
         Reporter.Start_Activity
           (Index'Image, "long activity" & Index'Image & " suffix");
      end loop;
      Reporter.Refresh_Activities;
      for Index in 1 .. 40 loop
         Reporter.Finish_Activity (Index'Image);
      end loop;
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "throttle"
   then
      Reporter.Start_Activity ("one", "first action");
      for Frame in 1 .. 100 loop
         Reporter.Refresh_Activities;
      end loop;
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "complete"
   then
      Reporter.Start_Activity ("one", "first action");
      Reporter.Refresh_Activities;
      Reporter.Finish_Activity ("one");
      delay 0.12;
      Reporter.Refresh_Activities;
      if Reporter.Has_Activities then
         raise Program_Error with "completed activity remains after refresh";
      end if;
      Reporter.Start_Activity ("two", "second action");
      Reporter.Finish_Activity ("two");
      Reporter.Report ("diagnostic", To_Stderr => True);
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "many"
   then
      for Index in 1 .. 20 loop
         Reporter.Start_Activity
           (Index'Image, "long activity" & Index'Image & " suffix");
      end loop;
      Reporter.Refresh_Activities;
      Reporter.Finish_Activities;
      return;
   end if;

   Reporter.Start_Activity ("one", "first action");
   delay 0.2;
   Reporter.Refresh_Activities;
   Reporter.Start_Activity ("two", "second action");
   delay 0.12;
   Reporter.Refresh_Activities;
   Reporter.Report ("diagnostic", To_Stderr => True);
   Reporter.Finish_Activity ("one");
   Reporter.Refresh_Activities;
   Reporter.Finish_Activity ("two");
   Reporter.Start_Activity ("three", "unfinished action");
   Reporter.Finish_Activities;

   if Reporter.Has_Activities then
      raise Program_Error with "activities remain after cleanup";
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "redirect"
   then
      Ada.Text_IO.Set_Output (Ada.Text_IO.Standard_Output);
      Ada.Text_IO.Close (File);
   end if;
end Test;
