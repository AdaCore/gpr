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
   Progress_Supported : constant Boolean := Reporter.Supports_Progress;

   procedure Progress (Completed, Total : Natural);

   --------------
   -- Progress --
   --------------

   procedure Progress (Completed, Total : Natural) is
   begin
      if Progress_Supported then
         Reporter.Update_Progress (Completed, Total);
         Reporter.Refresh_Activities;
      end if;
   end Progress;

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
     and then Ada.Command_Line.Argument (1) in
       "progress-once" | "progress-idle"
   then
      Reporter.Start_Activity ("one", "first action");
      Reporter.Start_Activity ("two", "second action");
      Progress (0, 10);
      delay 0.55;
      Progress (0, 10);
      delay 0.12;
      Reporter.Finish_Activity ("one");
      Progress (1, 10);
      delay 0.12;
      Progress (1, 20);
      delay 0.12;
      Reporter.Report ("diagnostic", To_Stderr => True);
      Progress (10, 20);
      delay 0.12;
      Reporter.Finish_Activity ("two");
      Progress (20, 20);
      if Ada.Command_Line.Argument (1) = "progress-idle" then
         for Tick in 1 .. 3 loop
            delay 0.12;
            Reporter.Refresh_Activities;
         end loop;
      end if;
      Reporter.Finish_Activities;
      if Reporter.Has_Activities then
         raise Program_Error with "progress remains after cleanup";
      end if;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "progress-large"
   then
      Progress (Natural'Last, Natural'Last);
      delay 0.55;
      Reporter.Refresh_Activities;
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "progress-delay"
   then
      Progress (0, 10);
      delay 0.2;
      Progress (1, 10);
      Reporter.Report ("before delay");
      delay 0.35;
      Progress (2, 10);
      for Completed in 3 .. 8 loop
         Progress (Completed, 10);
      end loop;
      Reporter.Report ("before refresh");
      delay 0.12;
      Progress (9, 10);
      Reporter.Finish_Activities;
      Progress (0, 2);
      delay 0.12;
      Progress (1, 2);
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "progress-empty"
   then
      Progress (0, 0);
      if Reporter.Has_Activities then
         raise Program_Error with "empty progress created an activity";
      end if;
      Reporter.Finish_Activities;
      return;
   end if;

   if Ada.Command_Line.Argument_Count > 0
     and then Ada.Command_Line.Argument (1) = "plain"
   then
      if Progress_Supported then
         raise Program_Error with "plain reporter handled progress";
      end if;
      Reporter.Update_Progress (1, 2);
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
