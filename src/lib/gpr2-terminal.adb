--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Characters.Handling;
with Ada.Environment_Variables;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO;
with Ada.Text_IO.C_Streams;
with Interfaces.C;
with Interfaces.C_Streams;

with GNAT.OS_Lib;
with GNATCOLL.OS.FS;

package body GPR2.Terminal is

   Last_Width  : Positive := 80;
   Last_Height : Positive := 24;

   function Number (Value : Natural) return String;
   --  Decimal digits for cursor sequences, without a leading space.

   function Query_Size (Width, Height : access Interfaces.C.int)
     return Interfaces.C.int
   with Import, Convention => C, External_Name => "gpr2_terminal_size";

   procedure Set_Binary_Mode
     (FD : GNAT.OS_Lib.File_Descriptor; To_Binary : Boolean);

   ------------
   -- Append --
   ------------

   procedure Append (Self : in out Frame; Text : String) is
   begin
      Ada.Strings.Unbounded.Append (Self.Output, Text);
   end Append;

   --------------------
   -- Append_Clipped --
   --------------------

   procedure Append_Clipped
     (Self        : in out Frame;
      Text        : String;
      Last_Column : Natural)
   is
      Clean_Text : String := Text;
   begin
      for Char of Clean_Text loop
         if Char < ' ' or else Char = ASCII.DEL then
            Char := '?';
         end if;
      end loop;

      Self.Append (ASCII.ESC & "[?7l");
      Self.Clear_Line;
      Self.Append (Clean_Text);

      --  With wrapping disabled, excess text overwrites the right edge.
      --  Overwrite the boundary to remove a straddling wide character.

      Self.Move_To (Self.Cursor_Row, Column => Last_Column);
      Self.Append (" " & ASCII.BS);
      Self.Clear_Line;
      Self.Append (ASCII.ESC & "[?7h");
   end Append_Clipped;

   ----------------
   -- Clear_Line --
   ----------------

   procedure Clear_Line (Self : in out Frame) is
   begin
      Self.Append (ASCII.ESC & "[K");
   end Clear_Line;

   ------------------
   -- Clear_Screen --
   ------------------

   procedure Clear_Screen (Self : in out Frame) is
   begin
      Self.Append (ASCII.ESC & "[J");
   end Clear_Screen;

   --------------
   -- Colorize --
   --------------

   function Colorize (Text : String; Foreground : Color) return String is
      --  Basic ANSI colors should be mapped to suitable shades by both
      --  light and dark terminal themes.
      Code : constant String :=
        (case Foreground is
            when Green  => "32",
            when Yellow => "33",
            when Red    => "31");
   begin
      if Ada.Environment_Variables.Value ("NO_COLOR", "") /= "" then
         return Text;
      end if;
      return ASCII.ESC & "[" & Code & "m" & Text & ASCII.ESC & "[39m";
   end Colorize;

   ------------------
   -- Create_Frame --
   ------------------

   function Create_Frame (Cursor_Row : Natural := 0) return Frame is
   begin
      return (Output => Null_Unbounded_String, Cursor_Row => Cursor_Row);
   end Create_Frame;

   ---------
   -- Dim --
   ---------

   function Dim (Text : String) return String is
   begin
      if Ada.Environment_Variables.Value ("NO_COLOR", "") /= "" then
         return Text;
      end if;
      return ASCII.ESC & "[2m" & Text & ASCII.ESC & "[22m";
   end Dim;

   -----------
   -- Flush --
   -----------

   procedure Flush (Self : in out Frame) is
   begin
      if Length (Self.Output) > 0 then
         Ada.Text_IO.Put
           (Ada.Text_IO.Current_Output, To_String (Self.Output));
         Ada.Text_IO.Flush (Ada.Text_IO.Current_Output);
         Self.Output := Null_Unbounded_String;
      end if;
   end Flush;

   --------------
   -- Get_Size --
   --------------

   procedure Get_Size (Width, Height : out Positive) is
      use type Interfaces.C.int;

      W, H : aliased Interfaces.C.int := 0;
   begin
      if Query_Size (W'Access, H'Access) /= 0
        and then W > 0 and then H > 0
      then
         Last_Width := Positive (W);
         Last_Height := Positive (H);
      end if;
      Width := Last_Width;
      Height := Last_Height;
   end Get_Size;

   ------------------
   -- Is_Supported --
   ------------------

   function Is_Supported
     (Minimum_Width  : Positive := 1;
      Minimum_Height : Positive := 1) return Boolean
   is
      use type Interfaces.C.int;

      function Supported return Interfaces.C.int
      with Import, Convention => C, External_Name => "gpr2_terminal_supported";

      Term : constant String := Ada.Environment_Variables.Value ("TERM", "");
      W, H : aliased Interfaces.C.int := 0;
   begin
      if not GNATCOLL.OS.FS.Is_Console (GNATCOLL.OS.FS.Standout)
        or else Interfaces.C_Streams.fileno
          (Ada.Text_IO.C_Streams.C_Stream (Ada.Text_IO.Current_Output)) /= 1
        or else Term = "dumb"
        or else (not On_Windows and then Term = "")
        or else Supported = 0
      then
         return False;
      end if;

      --  A tty alone does not guarantee compatible cursor sequences.

      pragma Warnings (Off, "this code can never be executed*");
      if not On_Windows
        and then not
          (Term = "ansi" or else Term = "linux" or else Term = "cygwin"
           or else Term = "vt100" or else Term = "vt102"
           or else Term = "vt220"
           or else Ada.Strings.Fixed.Index (Term, "xterm") = 1
           or else Ada.Strings.Fixed.Index (Term, "rxvt") = 1
           or else Ada.Strings.Fixed.Index (Term, "screen") = 1
           or else Ada.Strings.Fixed.Index (Term, "tmux") = 1
           or else Ada.Strings.Fixed.Index (Term, "alacritty") = 1
           or else Ada.Strings.Fixed.Index (Term, "foot") = 1
           or else Ada.Strings.Fixed.Index (Term, "wezterm") = 1
           or else Term = "st" or else Term = "st-256color")
      then
         return False;
      end if;
      pragma Warnings (On, "this code can never be executed*");

      if Query_Size (W'Access, H'Access) = 0 or else W <= 0 or else H <= 0 then
         return False;
      end if;
      Last_Width := Positive (W);
      Last_Height := Positive (H);
      return Last_Width >= Minimum_Width
        and then Last_Height >= Minimum_Height;
   end Is_Supported;

   -------------
   -- Move_To --
   -------------

   procedure Move_To
     (Self : in out Frame; Row : Natural; Column : Natural := 0) is
   begin
      if Row < Self.Cursor_Row then
         Self.Append (ASCII.ESC & "[" & Number (Self.Cursor_Row - Row) & "A");
      elsif Row > Self.Cursor_Row then
         Self.Append (ASCII.ESC & "[" & Number (Row - Self.Cursor_Row) & "B");
      end if;
      Self.Cursor_Row := Row;

      Ada.Strings.Unbounded.Append (Self.Output, ASCII.CR);
      if Column > 0 then
         Self.Append (ASCII.ESC & "[" & Number (Column) & "C");
      end if;
   end Move_To;

   --------------
   -- New_Line --
   --------------

   procedure New_Line (Self : in out Frame) is
   begin
      Ada.Strings.Unbounded.Append (Self.Output, ASCII.LF);
      Self.Cursor_Row := Self.Cursor_Row + 1;
   end New_Line;

   ------------
   -- Number --
   ------------

   function Number (Value : Natural) return String is
      Result : constant String := Natural'Image (Value);
   begin
      return Result (Result'First + 1 .. Result'Last);
   end Number;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line
     (Text      : String;
      To_Stderr : Boolean := False;
      Binary    : Boolean := False;
      Flush     : Boolean := False)
   is
      use Ada.Text_IO;

      Stream : constant File_Type :=
        (if To_Stderr then Current_Error else Current_Output);
   begin
      if Binary then
         declare
            FD : constant GNAT.OS_Lib.File_Descriptor :=
              (if To_Stderr then GNAT.OS_Lib.Standerr
               else GNAT.OS_Lib.Standout);
         begin
            Ada.Text_IO.Flush (Stream);
            Set_Binary_Mode (FD, To_Binary => True);
            Put (Stream, Text);
            Ada.Text_IO.Flush (Stream);
            Set_Binary_Mode (FD, To_Binary => False);

            if Text'Length = 0 or else Text (Text'Last) /= ASCII.LF then
               New_Line (Stream);
            end if;
         end;
      else
         Put_Line (Stream, Text);
      end if;

      if Flush then
         Ada.Text_IO.Flush (Stream);
      end if;
   end Put_Line;

   ------------------
   -- Reset_Origin --
   ------------------

   procedure Reset_Origin (Self : in out Frame) is
   begin
      Self.Cursor_Row := 0;
   end Reset_Origin;

   ---------------------
   -- Set_Binary_Mode --
   ---------------------

   procedure Set_Binary_Mode
     (FD : GNAT.OS_Lib.File_Descriptor; To_Binary : Boolean)
   is
      use Interfaces.C_Streams;
   begin
      if To_Binary then
         set_binary_mode (int (FD));
      else
         set_text_mode (int (FD));
      end if;
   end Set_Binary_Mode;

   -------------------
   -- Supports_UTF8 --
   -------------------

   function Supports_UTF8 return Boolean is
      Locale : Unbounded_String := To_Unbounded_String
        (Ada.Environment_Variables.Value ("LC_ALL", ""));
   begin
      if Length (Locale) = 0 then
         Locale := To_Unbounded_String
           (Ada.Environment_Variables.Value ("LC_CTYPE", ""));
      end if;
      if Length (Locale) = 0 then
         Locale := To_Unbounded_String
           (Ada.Environment_Variables.Value ("LANG", ""));
      end if;
      Locale := To_Unbounded_String
        (Ada.Characters.Handling.To_Lower (To_String (Locale)));

      return not On_Windows
        and then (Index (Locale, "utf-8") > 0
                  or else Index (Locale, "utf8") > 0);
   end Supports_UTF8;

end GPR2.Terminal;
