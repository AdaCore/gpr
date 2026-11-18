--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Unchecked_Deallocation;

with GPR2.Terminal;

package body GPR2.Reporter.Terminal is

   use type Ada.Real_Time.Time;

   package TTY renames GPR2.Terminal;

   Initial_Delay : constant Ada.Real_Time.Time_Span :=
     Ada.Real_Time.Milliseconds (500);

   procedure Clear_Activities
     (Self : in out Object; Output : in out TTY.Frame);
   --  Append an erase of the block, leaving the cursor at its first row.

   function Create_Frame (Self : Object) return TTY.Frame;

   function Dot (Self : Object) return String;

   procedure Draw_Activities (Self : in out Object);
   --  Update only the visible rows, collecting terminal writes in one frame.

   procedure Free_Activities is new Ada.Unchecked_Deallocation
     (Activity_State, Activity_State_Access);

   function Number (Value : Natural) return String;

   function Progress_Bar (Self : Object; Width : Natural) return String;

   function Spinner (Self : Object) return String;

   ----------------------
   -- Clear_Activities --
   ----------------------

   procedure Clear_Activities
     (Self : in out Object; Output : in out TTY.Frame) is
   begin
      if Self.Activities /= null
        and then not Self.Activities.Visible.Is_Empty
      then
         Output.Move_To (0);
         Output.Clear_Screen;
         Self.Activities.Visible.Clear;
      end if;
   end Clear_Activities;

   ------------
   -- Create --
   ------------

   overriding function Create
     (Verbosity           : Verbosity_Level := Regular;
      User_Verbosity      : User_Verbosity_Level := Unset;
      Use_Full_Pathname   : Boolean := False;
      Level_Report_Format : Level_Format := Long) return Object
   is
   begin
      return
        (Console.Create
           (Verbosity           => Verbosity,
            User_Verbosity      => User_Verbosity,
            Use_Full_Pathname   => Use_Full_Pathname,
            Level_Report_Format => Level_Report_Format)
         with Use_UTF8 => TTY.Supports_UTF8, others => <>);
   end Create;

   ------------------
   -- Create_Frame --
   ------------------

   function Create_Frame (Self : Object) return TTY.Frame is
     (TTY.Create_Frame
        (Cursor_Row =>
           (if Self.Activities = null then 0
            else Natural (Self.Activities.Visible.Length))));

   ---------
   -- Dot --
   ---------

   function Dot (Self : Object) return String is
     --  U+25CF BLACK CIRCLE, encoded in UTF-8.
     (if Self.Use_UTF8
      then Character'Val (16#E2#) & Character'Val (16#97#)
        & Character'Val (16#8F#)
      else "*");

   ---------------------
   -- Draw_Activities --
   ---------------------

   procedure Draw_Activities (Self : in out Object) is
      Width, Height : Natural;
      Count : constant Natural :=
        (if Self.Activities = null then 0
         else Natural (Self.Activities.Running.Length));
      Progress : constant Boolean :=
        Self.Activities /= null
          and then Self.Activities.Progress_Total > 0
          and then Ada.Real_Time.Clock >=
            Self.Activities.Progress_Visible_After;
      Activity_Rows, Rows, Previous_Rows : Natural;
      Changed : Boolean := False;
      Output : TTY.Frame := Create_Frame (Self);
   begin
      if Self.Activities = null then
         return;
      end if;

      TTY.Get_Size (Width, Height);
      if Width < 8 or else Height < 4 then
         Self.Finish_Activities;
         return;
      end if;

      Activity_Rows := Natural'Min
        (Count, Height - 2 - (if Progress then 1 else 0));
      Rows := Activity_Rows + (if Progress then 1 else 0);
      Previous_Rows := Natural (Self.Activities.Visible.Length);

      if Length (Self.Activities.Completed) > 0
        or else (Previous_Rows > 0
                 and then (Width /= Self.Drawn_Width
                           or else Height /= Self.Drawn_Height))
      then
         Clear_Activities (Self, Output);
         Output.Append (To_String (Self.Activities.Completed));
         Self.Activities.Completed := Null_Unbounded_String;
         Output.Reset_Origin;
         Previous_Rows := 0;
         Changed := True;
      end if;

      for Row in 1 .. Rows loop
         declare
            Progress_Row : constant Boolean := Progress and then Row = Rows;
            Text : constant String :=
              (if Progress_Row then Progress_Bar (Self, Width - 1)
               else To_String (Self.Activities.Running (Row).Text));
         begin
            if Row > Previous_Rows
              or else Self.Activities.Visible (Row) /= Text
            then
               Output.Move_To
                 (Row - 1, Column => (if Progress_Row then 0 else 2));
               if Progress_Row then
                  Output.Append (Text);
                  Output.Clear_Line;
               else
                  Output.Append_Clipped (Text, Last_Column => Width - 2);
               end if;
               Changed := True;
               if Row > Previous_Rows then
                  Self.Activities.Visible.Append (To_Unbounded_String (Text));
               else
                  Self.Activities.Visible.Replace_Element
                    (Row, To_Unbounded_String (Text));
               end if;
            end if;

            if not Progress_Row then
               Output.Move_To (Row - 1);
               Output.Append (Spinner (Self) & " ");
               Changed := True;
            end if;
            if Row > Previous_Rows then
               Output.New_Line;
            end if;
         end;
      end loop;

      if Previous_Rows > Rows then
         Output.Move_To (Rows);
         Output.Clear_Screen;
         Self.Activities.Visible.Delete_Last
           (Ada.Containers.Count_Type (Previous_Rows - Rows));
      elsif Changed then
         Output.Move_To (Rows);
      end if;

      Self.Drawn_Width := Width;
      Self.Drawn_Height := Height;
      Output.Flush;
      if Count = 0 and then Self.Activities.Progress_Total = 0 then
         Free_Activities (Self.Activities);
      end if;
   end Draw_Activities;

   -----------------------
   -- Finish_Activities --
   -----------------------

   overriding procedure Finish_Activities (Self : in out Object) is
      Output : TTY.Frame := Create_Frame (Self);
   begin
      Clear_Activities (Self, Output);

      if Self.Activities /= null then
         Output.Append (To_String (Self.Activities.Completed));
         for Item of Self.Activities.Running loop
            Output.Append (Dot (Self) & " " & To_String (Item.Text));
            Output.New_Line;
         end loop;

         Free_Activities (Self.Activities);
         Output.Flush;
      end if;
   end Finish_Activities;

   ---------------------
   -- Finish_Activity --
   ---------------------

   overriding procedure Finish_Activity
     (Self  : in out Object;
      Id    : String;
      Level : Message.Level_Value := Message.End_User) is
   begin
      if Self.Activities = null then
         return;
      end if;

      for Index in Self.Activities.Running.First_Index
        .. Self.Activities.Running.Last_Index
      loop
         if Self.Activities.Running (Index).Id = Id then
            --  Keep completions in the next frame. Ordinary reporting also
            --  flushes them, preserving their order before diagnostics.

            if Self.User_Verbosity not in Quiet | Important_Only
              and then (Self.User_Verbosity /= Unset
                        or else Self.Verbosity /= Quiet)
            then
               Append (Self.Activities.Completed,
                       TTY.Colorize
                         (Dot (Self),
                          (case Level is
                             when Any_Error => TTY.Red,
                             when Warning   => TTY.Yellow,
                             when others    => TTY.Green)) & " "
                       & TTY.Dim
                           (To_String (Self.Activities.Running (Index).Text))
                       & ASCII.LF);
            end if;
            Self.Activities.Running.Delete (Index);
            return;
         end if;
      end loop;
   end Finish_Activity;

   --------------------
   -- Has_Activities --
   --------------------

   overriding function Has_Activities (Self : Object) return Boolean is
     (Self.Activities /= null);
   --  Include completed lines awaiting a refresh or final cleanup.

   ---------------------
   -- Internal_Report --
   ---------------------

   overriding procedure Internal_Report
     (Self    : in out Object;
      Message : GPR2.Message.Object;
      Binary  : Boolean := False)
   is
      Output : TTY.Frame := Create_Frame (Self);
   begin
      Clear_Activities (Self, Output);
      if Self.Activities /= null then
         Output.Append (To_String (Self.Activities.Completed));
         Self.Activities.Completed := Null_Unbounded_String;
         if Self.Activities.Running.Is_Empty
           and then Self.Activities.Progress_Total = 0
         then
            Free_Activities (Self.Activities);
         end if;
      end if;
      Output.Flush;

      Console.Internal_Report (Console.Object (Self), Message, Binary);
   end Internal_Report;

   ------------
   -- Number --
   ------------

   function Number (Value : Natural) return String is
      Result : constant String := Natural'Image (Value);
   begin
      return Result (Result'First + 1 .. Result'Last);
   end Number;

   ------------------
   -- Progress_Bar --
   ------------------

   function Progress_Bar (Self : Object; Width : Natural) return String is
      Completed : constant Long_Long_Integer :=
        Long_Long_Integer (Self.Activities.Progress_Completed);
      Total : constant Long_Long_Integer :=
        Long_Long_Integer (Self.Activities.Progress_Total);
      Percent : constant String := Number (Natural (Completed * 100 / Total));
      Counts : constant String := Number (Natural (Completed)) & "/"
        & Number (Natural (Total));
   begin
      if Width < Counts'Length + 6 then
         return (if Width >= Counts'Length then Counts else Percent & "%");
      end if;

      declare
         Cells : constant Natural :=
           Natural'Min (30, Width - Counts'Length - 3);
         Eighths : constant Natural :=
           Natural (Completed * Long_Long_Integer (Cells) * 8 / Total);
         Filled : constant Natural :=
           Eighths / 8;
         Fraction : constant Natural := Eighths mod 8;
         Result : Unbounded_String := To_Unbounded_String ("[");
      begin
         for Cell in 1 .. Cells loop
            if Self.Use_UTF8
              and then (Cell <= Filled
                        or else (Cell = Filled + 1 and then Fraction > 0))
            then
               --  U+258F through U+2588 fill one to eight eighths of a cell.

               Append
                 (Result, Character'Val (16#E2#) & Character'Val (16#96#)
                  & Character'Val
                    (16#90# - (if Cell <= Filled then 8 else Fraction)));
            elsif Cell <= Filled then
               Append (Result,
                       (if Cell = Filled and then Completed < Total
                        then '>' else '='));
            else
               Append (Result, ' ');
            end if;
         end loop;
         return To_String (Result) & "] " & Counts;
      end;
   end Progress_Bar;

   ------------------------
   -- Refresh_Activities --
   ------------------------

   overriding procedure Refresh_Activities (Self : in out Object) is
      use Ada.Real_Time;

      Now     : constant Time := Clock;
      Refresh : Boolean := False;
   begin
      if Self.Next_Refresh = Ada.Real_Time.Time_First then
         Self.Next_Refresh := Now;
      end if;

      if Self.Has_Activities then
         while Now >= Self.Next_Refresh loop
            Self.Next_Refresh := Now + To_Time_Span (Refresh_Period);
            Self.Frame :=
              (Self.Frame + 1) mod (if Self.Use_UTF8 then 10 else 4);
            Refresh := True;
         end loop;

         if Refresh then
            Draw_Activities (Self);
         end if;
      end if;
   end Refresh_Activities;

   -------------
   -- Spinner --
   -------------

   function Spinner (Self : Object) return String is
      --  UTF-8 suffixes for these Unicode characters:
      --  U+280B BRAILLE PATTERN DOTS-124, U+2819 BRAILLE PATTERN DOTS-145
      --  U+2839 BRAILLE PATTERN DOTS-1456, U+2838 BRAILLE PATTERN DOTS-456
      --  U+283C BRAILLE PATTERN DOTS-3456, U+2834 BRAILLE PATTERN DOTS-356
      --  U+2826 BRAILLE PATTERN DOTS-236, U+2827 BRAILLE PATTERN DOTS-1236
      --  U+2807 BRAILLE PATTERN DOTS-123, U+280F BRAILLE PATTERN DOTS-1234
      Dots : constant array (0 .. 9) of Character :=
        (Character'Val (16#8B#), Character'Val (16#99#),
         Character'Val (16#B9#), Character'Val (16#B8#),
         Character'Val (16#BC#), Character'Val (16#B4#),
         Character'Val (16#A6#), Character'Val (16#A7#),
         Character'Val (16#87#), Character'Val (16#8F#));
      Bars : constant String := "|/-\";
   begin
      if Self.Use_UTF8 then
         return Character'Val (16#E2#) & Character'Val (16#A0#)
           & Dots (Self.Frame);
      else
         return String'(1 => Bars (Self.Frame mod 4 + 1));
      end if;
   end Spinner;

   --------------------
   -- Start_Activity --
   --------------------

   overriding procedure Start_Activity
     (Self : in out Object; Id : String; Text : String)
   is
   begin
      --  These are regular user messages, with the same filtering as Report.

      if Self.User_Verbosity in Quiet | Important_Only
        or else (Self.User_Verbosity = Unset
                 and then Self.Verbosity = Quiet)
      then
         return;
      end if;

      if Self.User_Verbosity = Verbose
        or else (Self.User_Verbosity = Unset
                 and then Self.Verbosity >= Verbose)
      then
         Self.Report (Text);
         return;
      end if;

      if Self.Activities = null then
         Self.Activities := new Activity_State;
      end if;

      Self.Activities.Running.Append
        (Activity'(Id   => To_Unbounded_String (Id),
                   Text => To_Unbounded_String (Text)));
   end Start_Activity;

   -----------------------
   -- Supports_Progress --
   -----------------------

   overriding function Supports_Progress (Self : Object) return Boolean is
   begin
      if Self.User_Verbosity in Quiet | Verbose
        or else (Self.User_Verbosity = Unset
                 and then (Self.Verbosity = Quiet
                           or else Self.Verbosity >= Verbose))
      then
         return False;
      end if;

      return True;
   end Supports_Progress;

   ---------------------
   -- Update_Progress --
   ---------------------

   overriding procedure Update_Progress
     (Self : in out Object; Completed, Total : Natural)
   is
   begin
      if Total = 0 then
         if Self.Activities /= null then
            Self.Activities.Progress_Total := 0;
         end if;
         return;
      end if;

      if Self.Activities = null then
         Self.Activities := new Activity_State;
      end if;

      if Self.Activities.Progress_Total = 0 then
         Self.Activities.Progress_Visible_After :=
           Ada.Real_Time.Clock + Initial_Delay;
      end if;
      Self.Activities.Progress_Completed := Natural'Min (Completed, Total);
      Self.Activities.Progress_Total := Total;
   end Update_Progress;

end GPR2.Reporter.Terminal;
