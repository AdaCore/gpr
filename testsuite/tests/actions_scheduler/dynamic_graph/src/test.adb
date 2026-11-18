--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Text_IO;

with GPR2.Build.Actions.Thread.Trigger;
with GPR2.Build.Actions_Scheduler;
with GPR2.Build.Jobserver;
with GPR2.Options;
with GPR2.Project.Tree;
with Progress_Reporter;

use GPR2;
use GPR2.Project.Tree;

function Test return Integer is
   Opts      : GPR2.Options.Object;
   Exec_Opts : GPR2.Build.Actions_Scheduler.Options;

   use type GPR2.Build.Actions_Scheduler.Execution_Status;

   Tree      : GPR2.Project.Tree.Object;
   Action    : GPR2.Build.Actions.Thread.Trigger.Object;
   Scheduler : GPR2.Build.Actions_Scheduler.Object;
   Make_JS   : GPR2.Build.Jobserver.Object;
   --  Never connected: this test does not run under make
   Status    : GPR2.Build.Actions_Scheduler.Execution_Status;
   Reporter  : Progress_Reporter.Object;
begin
   Opts.Add_Switch (GPR2.Options.P, "tree/main.gpr");
   Exec_Opts.Jobs := 1;

   if not Tree.Load
     (Opts, With_Runtime => False, Create_Missing_Dirs => Create_Always,
      Reporter => Reporter)
   then
      Ada.Text_IO.Put_Line ("Failed to load the tree");
      return 1;
   end if;

   if not Tree.Update_Sources (GPR2.Sources_Units_Artifacts) then
      Ada.Text_IO.Put_Line ("Failed to update sources");
      return 1;
   end if;

   Action.Initialize (Tree.Root_Project);

   if not Tree.Artifacts_Database.Add_Action (Action) then
      Ada.Text_IO.Put_Line ("Failed to add action");
      return 1;
   end if;

   Status := Tree.Artifacts_Database.Execute (Scheduler, Exec_Opts, Make_JS);

   if Status /= GPR2.Build.Actions_Scheduler.Success then
      Ada.Text_IO.Put_Line ("Scheduler failed");
      return 1;
   end if;

   if not Progress_Reporter.Completed_Dynamic_Graph then
      Ada.Text_IO.Put_Line ("Progress did not include the added action");
      return 1;
   end if;

   return 0;
end Test;
