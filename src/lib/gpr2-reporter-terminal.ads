--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--
--  Console reporter with animated activity output on compatible terminals.

with Ada.Containers.Vectors;
with Ada.Real_Time;
with Ada.Strings.Unbounded;

with GPR2.Message; use GPR2.Message;
with GPR2.Reporter.Console;

package GPR2.Reporter.Terminal is

   type Object is new Console.Object with private;

   overriding function Create
     (Verbosity           : Verbosity_Level := Regular;
      User_Verbosity      : User_Verbosity_Level := Unset;
      Use_Full_Pathname   : Boolean := False;
      Level_Report_Format : Level_Format := Long) return Object;
   --  Use the same formatting and verbosity settings as Console.Create.
   --  Select this reporter after GPR2.Terminal.Is_Supported succeeds;
   --  use Console.Create otherwise.

   overriding procedure Internal_Report
     (Self    : in out Object;
      Message : GPR2.Message.Object;
      Binary  : Boolean := False);

   overriding procedure Finish_Activity
     (Self  : in out Object;
      Id    : String;
      Level : Message.Level_Value := Message.End_User);

   overriding procedure Finish_Activities (Self : in out Object);
   --  Finish activities before copying a reporter with active activities.

   overriding function Has_Activities (Self : Object) return Boolean;

   overriding procedure Refresh_Activities (Self : in out Object);

   overriding procedure Start_Activity
     (Self : in out Object; Id : String; Text : String);

   overriding function Supports_Progress (Self : Object) return Boolean;

   overriding procedure Update_Progress
     (Self : in out Object; Completed, Total : Natural);

private

   type Activity is record
      Id   : Ada.Strings.Unbounded.Unbounded_String;
      Text : Ada.Strings.Unbounded.Unbounded_String;
   end record;

   package Activity_Vectors is new Ada.Containers.Vectors (Positive, Activity);

   package Row_Vectors is new Ada.Containers.Vectors
     (Positive, Ada.Strings.Unbounded.Unbounded_String,
      Ada.Strings.Unbounded."=");

   type Activity_State is record
      Running : Activity_Vectors.Vector;
      Visible : Row_Vectors.Vector;
      Completed : Ada.Strings.Unbounded.Unbounded_String;
      Progress_Completed : Natural := 0;
      Progress_Total     : Natural := 0;
      Progress_Visible_After : Ada.Real_Time.Time := Ada.Real_Time.Time_Last;
   end record;

   type Activity_State_Access is access Activity_State;

   type Object is new Console.Object with record
      Activities : Activity_State_Access := null;
      --  Allocate state only for interactive activity and release it when
      --  the last activity finishes.
      Drawn_Width  : Natural := 0;
      Drawn_Height : Natural := 0;
      Frame        : Natural := 0;
      Use_UTF8     : Boolean := False;
      Next_Refresh : Ada.Real_Time.Time := Ada.Real_Time.Time_First;
   end record;

end GPR2.Reporter.Terminal;
