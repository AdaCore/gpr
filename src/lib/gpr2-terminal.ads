--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Strings.Unbounded;

package GPR2.Terminal is

   function Is_Supported
     (Minimum_Width  : Positive := 1;
      Minimum_Height : Positive := 1) return Boolean;
   --  Check the output terminal when selecting a reporter, including its
   --  cursor support and minimum dimensions.

   procedure Get_Size (Width, Height : out Positive);
   --  Query the size after Is_Supported succeeds. Retain the last valid
   --  dimensions if a later size query fails.

   type Color is (Green, Yellow, Red);

   function Colorize (Text : String; Foreground : Color) return String;
   --  Color Text, restoring the default foreground afterwards.
   --  Use the terminal's ANSI palette to respect light and dark themes.
   --  Honor NO_COLOR when it is set to a nonempty value.

   function Dim (Text : String) return String;
   --  Use the terminal's faint attribute; restore normal intensity afterwards.
   --  Honor NO_COLOR when it is set to a nonempty value.

   function Supports_UTF8 return Boolean;
   --  Whether the output encoding permits UTF-8. Keep an ASCII fallback on
   --  Windows, where the console code page can differ from the locale.

   type Frame is tagged private;
   --  Buffer cursor operations and text for one write to standard output.
   --  Rows and columns are zero-based, relative to the current block's origin.

   function Create_Frame (Cursor_Row : Natural := 0) return Frame;
   --  Start a frame with the cursor on the given row of the existing block.

   procedure Append (Self : in out Frame; Text : String);
   --  Append text. Use New_Line to advance the tracked cursor row, or reset
   --  the origin after appending permanent output containing line breaks.

   procedure Append_Clipped
     (Self        : in out Frame;
      Text        : String;
      Last_Column : Natural);
   --  Append text without wrapping, replacing control characters with '?'.
   --  Clear from Last_Column onwards; leave at least two terminal columns
   --  unused at the right edge. Restore wrapping and end at Last_Column.

   procedure Move_To
     (Self : in out Frame; Row : Natural; Column : Natural := 0);

   procedure Clear_Line (Self : in out Frame);
   --  Erase from the cursor to the end of the line.

   procedure Clear_Screen (Self : in out Frame);
   --  Erase from the cursor to the end of the screen.

   procedure New_Line (Self : in out Frame);

   procedure Reset_Origin (Self : in out Frame);
   --  Treat the current row as the start of a new block. Emit no output.

   procedure Flush (Self : in out Frame);
   --  Write and flush buffered output, then empty the frame.

   procedure Put_Line
     (Text      : String;
      To_Stderr : Boolean := False;
      Binary    : Boolean := False;
      Flush     : Boolean := False);
   --  Write to the current Ada.Text_IO output or error stream. Binary keeps
   --  captured line endings and adds a native newline when one is missing.

private

   type Frame is tagged record
      Output     : Ada.Strings.Unbounded.Unbounded_String;
      Cursor_Row : Natural := 0;
   end record;

end GPR2.Terminal;
