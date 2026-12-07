--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Unchecked_Deallocation;

package body GPR2.Build.Actions_Scheduler.Notifications is

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Self : in out Object) is
      procedure Free is new Ada.Unchecked_Deallocation
        (Scheduling_Signal, Signal_Access);
   begin
      if Self.Event /= null then
         Self.Make_JS.Set_Token_Callback (null);
         Free (Self.Event);
      end if;
   end Finalize;

   ----------------
   -- Get_Signal --
   ----------------

   function Get_Signal (Self : Object) return not null Signal_Access is
   begin
      return Self.Event;
   end Get_Signal;

   ----------------
   -- Initialize --
   ----------------

   overriding procedure Initialize (Self : in out Object) is
   begin
      Self.Event := new Scheduling_Signal;
   end Initialize;

   -----------------------------
   -- Register_Token_Callback --
   -----------------------------

   procedure Register_Token_Callback (Self : in out Object) is
   begin
      if Self.Make_JS.Is_Available then
         Self.Make_JS.Set_Token_Callback (Self.Event.Signal'Access);
      end if;
   end Register_Token_Callback;

   -----------------------
   -- Scheduling_Signal --
   -----------------------

   protected body Scheduling_Signal is
      entry Wait when Signalled is
      begin
         Signalled := False;
      end Wait;

      procedure Signal is
      begin
         Signalled := True;
      end Signal;
   end Scheduling_Signal;

end GPR2.Build.Actions_Scheduler.Notifications;
