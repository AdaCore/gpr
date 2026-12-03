--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

private with Ada.Finalization;

with GPR2.Build.Jobserver;

private package GPR2.Build.Actions_Scheduler.Notifications is

   pragma Elaborate_Body;

   protected type Scheduling_Signal is
      entry Wait;
      --  Wait for a notification and consume it

      procedure Signal;
      --  Record a notification until it is consumed by Wait
   private
      Signalled : Boolean := False;
   end Scheduling_Signal;

   type Signal_Access is access Scheduling_Signal;

   type Object (Make_JS : not null access Jobserver.Object)
     is tagged limited private;
   --  Own the signal and its jobserver callback registration

   function Get_Signal (Self : Object) return not null Signal_Access;
   --  The returned signal is valid until Self is finalized

   procedure Register_Token_Callback (Self : in out Object);
   --  Register for token delivery if a jobserver is available

private

   type Object (Make_JS : not null access Jobserver.Object)
     is new Ada.Finalization.Limited_Controlled with record
      Event : Signal_Access := null;
   end record;

   overriding procedure Initialize (Self : in out Object);
   overriding procedure Finalize (Self : in out Object);

end GPR2.Build.Actions_Scheduler.Notifications;
