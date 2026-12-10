--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Exceptions;
with Ada.Finalization;
with Ada.IO_Exceptions;

with GNAT.OS_Lib;

with GNATCOLL.OS.FSUtil;
with GNATCOLL.OS.Temp;

with GPR2.Message;
with GPR2.Utils.File_IO.Platform;
with GPR2.Utils.Hash;

package body GPR2.Utils.File_IO is

   use type FS.File_Descriptor;

   Max_Path : Integer
     with Import, Convention => C, External_Name => "__gnat_max_path_len";
   --  Use the same host path limit as GNAT.OS_Lib.Normalize_Pathname

   type Descriptor_Holder is new Ada.Finalization.Limited_Controlled with
   record
      FD : FS.File_Descriptor := FS.Invalid_FD;
   end record;

   overriding procedure Finalize (Self : in out Descriptor_Holder);

   ----------------------
   -- Create_Temp_File --
   ----------------------

   function Create_Temp_File
     (Prefix       : String;
      Suffix       : String;
      Dir          : String;
      Bounded_Path : Boolean := False;
      Reporter     : GPR2.Reporter.Holders.Reference_Type)
      return Temp_File
   is
      Name  : constant String := Prefix & Suffix;
      Error : Boolean := False;

      procedure Report_Error (Text : String);

      function Filename (Random_Part : String) return String;

      function Filename (Random_Part : String) return String is
         Ending : constant String := "_" & Random_Part & Suffix;
         Directory : constant String := Dir &
           (if Dir (Dir'Last) in '/' | GNAT.OS_Lib.Directory_Separator
            then "" else "" & GNAT.OS_Lib.Directory_Separator);
         Candidate : constant String := Directory & Prefix & Ending;
      begin
         if not Bounded_Path or else Candidate'Length < Max_Path then
            return Candidate;
         end if;

         --  The original is over the limit, so any name fitting below that
         --  limit is necessarily shorter. Preserve this selection order.
         declare
            Basename : constant String :=
              GPR2.Utils.Hash.Hash_Content (Prefix) & Ending;
            Hashed : constant String := Directory & Basename;
         begin
            if Hashed'Length < Max_Path then
               return Hashed;
            end if;

            declare
               Temp_Dir : constant String := GNATCOLL.OS.Temp.System_Temp_Dir;
               Temp_Prefix : constant String := Temp_Dir &
                 (if Temp_Dir (Temp_Dir'Last)
                       in '/' | GNAT.OS_Lib.Directory_Separator
                  then "" else "" & GNAT.OS_Lib.Directory_Separator);
               Relocated : constant String := Temp_Prefix & Prefix & Ending;
               Relocated_Hash : constant String := Temp_Prefix & Basename;
            begin
               if Relocated'Length < Max_Path then
                  return Relocated;
               elsif Relocated_Hash'Length < Max_Path then
                  return Relocated_Hash;
               end if;
            end;
         end;

         Report_Error
           ("temporary path exceeds the runtime limit in " & Dir
            & " and the system temporary directory");
         return "";
      end Filename;

      procedure Report_Error (Text : String) is
      begin
         Error := True;
         Reporter.Report
           (GPR2.Message.Create (GPR2.Message.Critical_Error, Text));
      end Report_Error;

   begin
      if Dir'Length = 0 then
         Report_Error ("temporary directory is empty");
      end if;

      for C of Name loop
         if C = ASCII.NUL
           or else C = '/'
           or else C = GNAT.OS_Lib.Directory_Separator
         then
            Report_Error
              ("temporary basename contains a directory separator or NUL");
            exit;
         end if;
      end loop;

      if not Error then
         for Attempt in 1 .. GNATCOLL.OS.Temp.DEFAULT_MAX_ATTEMPTS loop
            declare
               Path : constant String :=
                 Filename (GNATCOLL.OS.Temp.Random_Part);
               FD   : FS.File_Descriptor;
            begin
               exit when Error;

               --  Exclusive creation prevents overwriting an existing file
               --  if another process chooses the same random name.
               FD := Open (Path, FS.Create_Mode);
               if FD /= FS.Invalid_FD then
                  return (Path_Length => Path'Length, FD => FD, Path => Path);
               elsif Attempt = GNATCOLL.OS.Temp.DEFAULT_MAX_ATTEMPTS then
                  Report_Error
                    ("cannot create temporary file """
                     & Path
                     & """: possibly insufficient permissions or pathname "
                     & "too long");
               end if;
            end;
         end loop;
      end if;

      --  We shouldn't reach this without Error being True
      pragma Assert (Error);
      raise Temp_File_Error;
   exception
      when E : GNATCOLL.OS.OS_Error
             | Ada.IO_Exceptions.Name_Error
             | Ada.IO_Exceptions.Use_Error =>
         Report_Error (Ada.Exceptions.Exception_Message (E));
         raise Temp_File_Error;
   end Create_Temp_File;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Self : in out Descriptor_Holder) is
   begin
      if Self.FD /= FS.Invalid_FD then
         FS.Close (Self.FD);
         Self.FD := FS.Invalid_FD;
      end if;
   end Finalize;

   -----------------
   -- Is_Writable --
   -----------------

   function Is_Writable (Path : String) return Boolean is
   begin
      return Platform.Is_Writable (Native_Path (Path));
   end Is_Writable;

   -----------------
   -- Native_Path --
   -----------------

   function Native_Path (Path : String) return String is
   begin
      if Path'Length < Max_Path then
         return Path;
      else
         return Platform.Native_Path (Path);
      end if;
   end Native_Path;

   ----------
   -- Open --
   ----------

   function Open
     (Path : String;
      Mode : FS.Open_Mode := FS.Read_Mode) return FS.File_Descriptor is
   begin
      return FS.Open (Native_Path (Path), Mode);
   end Open;

   -----------------
   -- Open_Reader --
   -----------------

   function Open_Reader
     (FD : FS.File_Descriptor) return GNATCOLL.Buffer.Reader
   is
      File : constant Descriptor_Holder :=
               (Ada.Finalization.Limited_Controlled with FD => FD);
   begin
      if FD = FS.Invalid_FD then
         raise GNATCOLL.Buffer.Invalid_Reader with "invalid file descriptor";
      end if;

      --  Buffer.Open(FD) streams files larger than 64 KiB, whereas the JSON
      --  parser needs indexed access to the complete buffer.
      return GNATCOLL.Buffer.Open_String (FS.Read (File.FD));
   end Open_Reader;

   function Open_Reader (Path : String) return GNATCOLL.Buffer.Reader is
   begin
      if Path'Length >= Max_Path then
         --  Open the native path ourselves: Buffer.Open(Path) may use a
         --  different path representation for its stat and mmap operations.
         return Open_Reader (Open (Path));
      else
         return GNATCOLL.Buffer.Open (Path);
      end if;
   end Open_Reader;

   -----------------
   -- Remove_File --
   -----------------

   function Remove_File (Path : String) return Boolean is
   begin
      return GNATCOLL.OS.FSUtil.Remove_File (Native_Path (Path));
   end Remove_File;

   ------------------
   -- Set_Writable --
   ------------------

   procedure Set_Writable (Path : String) is
   begin
      Platform.Set_Writable (Native_Path (Path));
   end Set_Writable;

end GPR2.Utils.File_IO;
