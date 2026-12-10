--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with GNATCOLL.Buffer;
with GNATCOLL.OS.FS;

with GPR2.Reporter.Holders;

package GPR2.Utils.File_IO is

   package FS renames GNATCOLL.OS.FS;

   function Native_Path (Path : String) return String;
   --  Prepare a path for a file operation or an external tool. Use the host's
   --  path representation when the name reaches the runtime's path limit.
   --  Keep ordinary names in path objects, signatures and temporary-file maps.

   function Open
     (Path : String;
      Mode : FS.Open_Mode := FS.Read_Mode) return FS.File_Descriptor;

   function Remove_File (Path : String) return Boolean;

   function Is_Writable (Path : String) return Boolean;
   --  Check owner-write permission on Unix and the read-only attribute on
   --  Windows. File operations themselves enforce access rights.

   procedure Set_Writable (Path : String);
   --  Add owner-write permission on Unix or clear the Windows read-only
   --  attribute. Preserve other permissions/attributes. Like OS_Lib's
   --  Set_Writable, leave error handling to the subsequent file operation.

   type Temp_File (Path_Length : Positive) is record
      FD   : FS.File_Descriptor;
      Path : String (1 .. Path_Length);
   end record;

   Temp_File_Error : exception;
   --  A temporary name cannot fit or its file cannot be created

   function Create_Temp_File
     (Prefix       : String;
      Suffix       : String;
      Dir          : String;
      Bounded_Path : Boolean := False;
      Reporter     : GPR2.Reporter.Holders.Reference_Type)
      return Temp_File;
   --  Exclusively create Prefix & "_" & random part & Suffix. Supply an
   --  absolute Dir, with or without a trailing directory separator.
   --  The caller owns the descriptor and is responsible for removing the file.
   --  For consumers limited by the host runtime, Bounded_Path replaces an
   --  overlong basename with a BLAKE3 digest of Prefix,
   --  retaining the random part and suffix.
   --  Before creation, try the ordinary and hashed names in Dir, then in the
   --  system temporary directory. Replacements must be shorter and fit. Raise
   --  Temp_File_Error if no bounded name fits or file creation fails.
   --  Creation failures do not cause relocation.
   --  Report errors through Reporter before raising Temp_File_Error.

   function Open_Reader
     (FD : FS.File_Descriptor) return GNATCOLL.Buffer.Reader;
   --  Read the complete contents for indexed access by parsers. Take ownership
   --  of FD and close it before returning, including if initialization fails.

   function Open_Reader (Path : String) return GNATCOLL.Buffer.Reader;
   --  Buffer paths reaching the runtime's path limit through a descriptor
   --  opened with Native_Path. Keep Buffer's normal read/mmap path elsewhere.

end GPR2.Utils.File_IO;
