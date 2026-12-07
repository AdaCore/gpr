--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Interfaces.C;

with GNATCOLL.OS;
with GNATCOLL.WString_Builders;

with GPR2.Path_Name;

package body GPR2.Utils.File_IO.Platform is

   package WSB renames GNATCOLL.WString_Builders;

   use type Interfaces.Unsigned_32;

   Read_Only          : constant Interfaces.Unsigned_32 := 16#0000_0001#;
   Normal             : constant Interfaces.Unsigned_32 := 16#0000_0080#;
   Invalid_Attributes : constant Interfaces.Unsigned_32 := 16#FFFF_FFFF#;

   function Get_File_Attributes
     (Path : GNATCOLL.OS.C_WString) return Interfaces.Unsigned_32
   with Import, Convention => Stdcall,
        External_Name => "GetFileAttributesW";

   function Set_File_Attributes
     (Path       : GNATCOLL.OS.C_WString;
      Attributes : Interfaces.Unsigned_32) return Interfaces.C.int
   with Import, Convention => Stdcall,
        External_Name => "SetFileAttributesW";

   --  GNAT.OS_Lib's Windows permission routines convert paths into fixed-size
   --  buffers before calling Windows. Adding an extended-path prefix cannot
   --  make those buffers accept long names. Use the wide Windows APIs with
   --  buffers sized from the supplied path, as GNATCOLL does for open/delete.
   --
   --  Keep the read-only attribute as the deletion policy check; the native
   --  file operations enforce access rights. Set_Writable clears only this
   --  attribute so gprclean -f can remove a read-only file.

   -----------------
   -- Is_Writable --
   -----------------

   function Is_Writable (Path : String) return Boolean is
      C_Path : WSB.Static_WString_Builder (Path'Length + 1);
      Attrs  : Interfaces.Unsigned_32;
   begin
      WSB.Append (C_Path, Path);
      Attrs := Get_File_Attributes (WSB.As_C_WString (C_Path));
      return Attrs /= Invalid_Attributes and then (Attrs and Read_Only) = 0;
   end Is_Writable;

   -----------------
   -- Native_Path --
   -----------------

   function Native_Path (Path : String) return String is
   begin
      --  Existing extended and device paths already select their namespace.
      --  Normalizing them as ordinary UNC paths would change their meaning.
      if Path'Length >= 4
        and then Path (Path'First .. Path'First + 3) in "\\?\" | "\\.\"
      then
         return Path;
      end if;

      declare
         --  The extended namespace does not resolve relative paths or dot
         --  components. Make the name absolute and normalize it first.
         Name : String :=
                  Path_Name.Create_File (Filename_Type (Path)).String_Value;
      begin
         --  Win32 does not translate forward slashes after the extended-path
         --  prefix has been added, so use backslashes throughout the name.
         for C of Name loop
            if C = '/' then
               C := '\';
            end if;
         end loop;

         if Name'Length >= 3
           and then Name (1) in 'A' .. 'Z' | 'a' .. 'z'
           and then Name (2 .. 3) = ":\"
         then
            --  A drive path C:\... becomes \\?\C:\...
            return "\\?\" & Name;
         elsif Name'Length > 2 and then Name (1 .. 2) = "\\" then
            --  UNC paths use \\?\UNC\server\share\..., replacing the leading
            --  two backslashes rather than retaining them after the prefix.
            return "\\?\UNC\" & Name (3 .. Name'Last);
         else
            --  Create_File above must have produced an absolute drive or UNC
            --  path. Reject other forms instead of constructing a new name.
            raise Constraint_Error with "expected an absolute Windows path";
         end if;
      end;
   end Native_Path;

   ------------------
   -- Set_Writable --
   ------------------

   procedure Set_Writable (Path : String) is
      C_Path  : WSB.Static_WString_Builder (Path'Length + 1);
      Attrs   : Interfaces.Unsigned_32;
      Success : Interfaces.C.int with Unreferenced;
   begin
      WSB.Append (C_Path, Path);
      Attrs := Get_File_Attributes (WSB.As_C_WString (C_Path));
      if Attrs /= Invalid_Attributes and then (Attrs and Read_Only) /= 0 then
         Attrs := Attrs and not Read_Only;
         if Attrs = 0 then
            Attrs := Normal;
         end if;
         Success := Set_File_Attributes (WSB.As_C_WString (C_Path), Attrs);
      end if;
   end Set_Writable;

end GPR2.Utils.File_IO.Platform;
