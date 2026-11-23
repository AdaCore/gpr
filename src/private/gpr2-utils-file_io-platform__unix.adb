--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with GNAT.OS_Lib;

package body GPR2.Utils.File_IO.Platform is

   -----------------
   -- Is_Writable --
   -----------------

   function Is_Writable (Path : String) return Boolean is
   begin
      return GNAT.OS_Lib.Is_Owner_Writable_File (Path);
   end Is_Writable;

   -----------------
   -- Native_Path --
   -----------------

   function Native_Path (Path : String) return String is
   begin
      return Path;
   end Native_Path;

   ------------------
   -- Set_Writable --
   ------------------

   procedure Set_Writable (Path : String) is
   begin
      GNAT.OS_Lib.Set_Writable (Path);
   end Set_Writable;

end GPR2.Utils.File_IO.Platform;
