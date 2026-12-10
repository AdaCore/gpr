--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

with Ada.Directories;
with Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;

with GNAT.Directory_Operations;
with GNAT.OS_Lib;
with GNATCOLL.Buffer;
with GNATCOLL.JSON;
with GNATCOLL.OS;
with GNATCOLL.OS.Temp;

with GPR2;
with GPR2.Log;
with GPR2.Message;
with GPR2.Reporter.Holders;
with GPR2.Reporter.Log;
with GPR2.Utils.File_IO;
with GPR2.Utils.Hash;

procedure Main is

   package IO renames GPR2.Utils.File_IO;
   package FS renames IO.FS;
   use type FS.File_Descriptor;
   use type FS.Open_Mode;

   Reporter : aliased GPR2.Reporter.Holders.Holder :=
     GPR2.Reporter.Holders.To_Holder (GPR2.Reporter.Log.Create);

   Max_Path : Integer
     with Import, Convention => C, External_Name => "__gnat_max_path_len";

   Root    : constant String := Ada.Directories.Current_Directory;
   Sep     : constant Character := GNAT.OS_Lib.Directory_Separator;
   Random_Sample : constant String := GNAT.Directory_Operations.Base_Name
     (GNATCOLL.OS.Temp.Random_Path (Dir => Root));
   Random_Length : constant Positive := Random_Sample'Length;
   Payload : constant String := (1 .. 128 * 1024 + 17 => 'x');
   Content : constant String := '"' & Payload & '"';
   --  The JSON parser needs indexed access beyond Buffer's 64 KiB buffer

   procedure Check (Condition : Boolean; Message : String);
   procedure Check_Native_Paths;
   procedure Check_Reader (Data : in out GNATCOLL.Buffer.Reader);
   procedure Check_IO (Label, Dir : String; Length : Positive);
   procedure Check_Reader_Errors;
   procedure Check_Temp_Name
     (Path, Prefix, Suffix : String; Hashed : Boolean := False);

   function Long_Directory (Reserve : Positive := 96) return String;
   --  Leave room for a filename on either side of Max_Path, while keeping
   --  the directory itself and each component below the host's limit.

   -----------
   -- Check --
   -----------

   procedure Check (Condition : Boolean; Message : String) is
   begin
      if not Condition then
         raise Program_Error with Message;
      end if;
   end Check;

   ------------------------
   -- Check_Native_Paths --
   ------------------------

   procedure Check_Native_Paths is
      Part    : constant String := (1 .. 128 => 'd');
      Drive   : constant String := "C:\obj\" & Part & '\' & Part & "\f.json";
      UNC     : constant String := "\\server\share\" & Part & '\' & Part;
      Unicode : constant String := "C:\á\" & Part & '\' & Part;
      Shifted : constant String := "prefix" & Drive;

      procedure Convert (Name, Expected : String);

      procedure Convert (Name, Expected : String) is
      begin
         Check
           (IO.Native_Path (Name) =
              (if GPR2.On_Windows and then Name'Length >= Max_Path
               then Expected else Name),
            "unexpected native path: " & Name);
      end Convert;

   begin
      Convert ("", "");
      Convert ("relative/file.json", "relative/file.json");
      Convert ("C:/obj/file.json", "C:/obj/file.json");
      Convert (Drive, "\\?\" & Drive);
      Convert ("C:/obj/" & Part & '/' & Part & "/f.json", "\\?\" & Drive);
      Convert ("C:\obj\sub\..\" & Part & '\' & Part & "\f.json",
               "\\?\" & Drive);
      Convert (UNC, "\\?\UNC\" & UNC (3 .. UNC'Last));
      Convert (Unicode, "\\?\" & Unicode);
      Convert (Shifted (7 .. Shifted'Last), "\\?\" & Drive);
      Convert ("\\?\" & Drive, "\\?\" & Drive);
      Convert ("\\?\UNC\" & UNC (3 .. UNC'Last),
               "\\?\UNC\" & UNC (3 .. UNC'Last));
      Convert ("\\.\" & Drive, "\\.\" & Drive);
      Put_Line ("native paths: OK");
   end Check_Native_Paths;

   ------------------
   -- Check_Reader --
   ------------------

   procedure Check_Reader (Data : in out GNATCOLL.Buffer.Reader) is
      use GNATCOLL.JSON;
      Parser : JSON_Parser;
      Event  : JSON_Parser_Event := Parser.Parse_Next (Data);
   begin
      Check
        (Event.Kind = STRING_VALUE
         and then Data.Token (Event.First + 1, Event.Last - 1) = Payload,
         "incomplete JSON string");
      Event := Parser.Parse_Next (Data);
      Check (Event.Kind = DOC_END, "unexpected JSON content");
   end Check_Reader;

   --------------
   -- Check_IO --
   --------------

   procedure Check_IO (Label, Dir : String; Length : Positive) is
      Name      : constant String (1 .. Length - Dir'Length - 1) :=
                    (others => 'f');
      Path      : constant String := Dir & Sep & Name;
      Local     : constant String := (if GPR2.On_Windows then Path else Name);
      Supported : Boolean := True;
      FD        : FS.File_Descriptor;
   begin
      Ada.Directories.Set_Directory (Dir);
      Check (Path'Length = Length, "incorrect test path length");
      Check
        (IO.Native_Path (Path) =
           (if GPR2.On_Windows and then Length >= Max_Path
            then (if Path (1 .. 2) = "\\"
                  then "\\?\UNC\" & Path (3 .. Path'Last)
                  else "\\?\" & Path)
            else Path),
         "incorrect native path at " & Label);

      --  A relative name lets Unix create the fixture even when its absolute
      --  name exceeds the kernel's limit. The absolute operations must then
      --  agree with the OS, rather than treating the file as missing.
      FD := FS.Open (IO.Native_Path (Local), FS.Write_Mode);
      Check (FD /= FS.Invalid_FD, "cannot create fixture");
      FS.Write (FD, Content);
      FS.Close (FD);
      if not GPR2.On_Windows then
         FD := FS.Open (Path);
         Supported := FD /= FS.Invalid_FD;
         if Supported then
            FS.Close (FD);
         end if;
      end if;

      Check (IO.Is_Writable (Path) = Supported, "incorrect write permission");
      IO.Set_Writable (Path);
      Check
        (IO.Is_Writable (Path) = Supported, "unexpected permission change");

      for Mode in FS.Open_Mode loop
         FD := IO.Open (Path, Mode);
         Check
           ((FD /= FS.Invalid_FD) = (Supported and Mode /= FS.Create_Mode),
            "unexpected open result: " & Mode'Image);
         if FD /= FS.Invalid_FD then
            case Mode is
               when FS.Read_Mode   =>
                  Check (FS.Read (FD) = Content, "incorrect file content");
               when FS.Write_Mode  => FS.Write (FD, Content);
               when FS.Append_Mode => FS.Write (FD, " ");
               when FS.Create_Mode => null;
            end case;
            FS.Close (FD);
         end if;
      end loop;

      begin
         declare
            Data : GNATCOLL.Buffer.Reader := IO.Open_Reader (Path);
         begin
            Check (Supported, "unexpected path reader success");
            Check_Reader (Data);
         end;
      exception
         when GNATCOLL.Buffer.Invalid_Reader =>
            Check (not Supported, "path reader rejected a usable path");
      end;
      declare
         Data : GNATCOLL.Buffer.Reader := IO.Open_Reader (IO.Open (Local));
      begin
         Check_Reader (Data);
      end;

      Check (IO.Remove_File (Path) = Supported, "unexpected removal result");
      if not Supported then
         Check (IO.Remove_File (Local), "cannot remove fixture");
      end if;
      Check (not IO.Is_Writable (Path), "missing file reported writable");
      FD := IO.Open (Path, FS.Create_Mode);
      Check ((FD /= FS.Invalid_FD) = Supported, "exclusive creation failed");
      if FD /= FS.Invalid_FD then
         FS.Close (FD);
         Check (IO.Remove_File (Path), "cannot remove created file");
      end if;

      declare
         Suffix : constant String := ".tmp";
         Prefix : constant String
           (1 .. Length - Dir'Length - 2 - Random_Length - Suffix'Length) :=
                    (others => 't');
      begin
         begin
            declare
               File : constant IO.Temp_File :=
                        IO.Create_Temp_File
                          (Prefix, Suffix, Dir,
                           Reporter => Reporter.Reference);
            begin
               FS.Close (File.FD);
               Check (Supported, "unexpected temporary-file success");
               Check
                 (File.Path'Length = Length, "incorrect temporary length");
               Check
                 (File.Path (1 .. Dir'Length) = Dir, "temporary path changed");
               Check (IO.Remove_File (File.Path), "cannot remove temp file");
            end;
         exception
            when IO.Temp_File_Error =>
               Check (not Supported, "temporary-file creation failed");
         end;

         declare
            File : constant IO.Temp_File :=
                     IO.Create_Temp_File
                       (Prefix, Suffix, Dir, Bounded_Path => True,
                        Reporter => Reporter.Reference);
         begin
            FS.Close (File.FD);
            Check
              (File.Path'Length < Max_Path,
               "bounded temporary file exceeds runtime limit");
            Check_Temp_Name (File.Path, Prefix, Suffix, Length >= Max_Path);
            declare
               Other : constant IO.Temp_File := IO.Create_Temp_File
                 (Prefix, Suffix, Dir, Bounded_Path => True,
                  Reporter => Reporter.Reference);
            begin
               FS.Close (Other.FD);
               Check (File.Path /= Other.Path, "temporary names reused");
               Check_Temp_Name
                 (Other.Path, Prefix, Suffix, Length >= Max_Path);
               Check (IO.Remove_File (Other.Path), "cannot remove second temp");
            end;
            Check
              (File.Path (1 .. Dir'Length) = Dir, "bounded temp file moved");
            Check (IO.Remove_File (File.Path), "cannot remove temporary file");
         end;
      end;

      Ada.Directories.Set_Directory (Root);
      Put_Line (Label & ": OK");
   end Check_IO;

   -------------------------
   -- Check_Reader_Errors --
   -------------------------

   procedure Check_Reader_Errors is
      Path       : constant String := Root & Sep & "reader.json";
      Test_Error : exception;
      FD         : FS.File_Descriptor;
   begin
      begin
         declare
            Data : GNATCOLL.Buffer.Reader := IO.Open_Reader (FS.Invalid_FD);
            pragma Unreferenced (Data);
         begin
            raise Program_Error with "accepted an invalid descriptor";
         end;
      exception
         when GNATCOLL.Buffer.Invalid_Reader => null;
      end;

      FD := IO.Open (Path, FS.Write_Mode);
      FS.Write (FD, Content);
      FS.Close (FD);
      begin
         declare
            Data : GNATCOLL.Buffer.Reader := IO.Open_Reader (IO.Open (Path));
         begin
            Check_Reader (Data);
            raise Test_Error;
         end;
      exception
         when Test_Error => null;
      end;
      --  On Windows, a leaked handle prevents removal
      Check (IO.Remove_File (Path), "reader did not release its descriptor");

      begin
         declare
            Data : GNATCOLL.Buffer.Reader :=
                     IO.Open_Reader (IO.Open (Path, FS.Write_Mode));
            pragma Unreferenced (Data);
         begin
            raise Program_Error with "accepted a write-only descriptor";
         end;
      exception
         when GNATCOLL.OS.OS_Error => null;
      end;
      Check (IO.Remove_File (Path), "failed read leaked its descriptor");
      Put_Line ("reader errors: OK");
   end Check_Reader_Errors;

   ---------------------
   -- Check_Temp_Name --
   ---------------------

   procedure Check_Temp_Name
     (Path, Prefix, Suffix : String; Hashed : Boolean := False)
   is
      Name : constant String := GNAT.Directory_Operations.Base_Name (Path);
      Stem : constant String :=
        (if Hashed then GPR2.Utils.Hash.Hash_Content (Prefix) else Prefix) & "_";
   begin
      Check
        (Name'Length = Stem'Length + Random_Length + Suffix'Length,
         "incorrect temporary basename length");
      Check
        (Name (Name'First .. Name'First + Stem'Length - 1) = Stem,
         "incorrect temporary prefix");
      if Suffix'Length > 0 then
         Check
           (Name (Name'Last - Suffix'Length + 1 .. Name'Last) = Suffix,
            "temporary suffix changed");
      end if;
   end Check_Temp_Name;

   --------------------
   -- Long_Directory --
   --------------------

   function Long_Directory (Reserve : Positive := 96) return String is
      use Ada.Strings.Unbounded;
      Target : constant Positive := Max_Path - Reserve;
      Dir    : Unbounded_String := To_Unbounded_String (Root & Sep & "data");
      Count  : Natural;
   begin
      Check (Length (Dir) < Target, "use a shorter testsuite temporary root");
      while Length (Dir) < Target loop
         Count := Natural'Min (64, Target - Length (Dir) - 1);
         if Count = 0 then
            Append (Dir, 'd');
         else
            Append (Dir, Sep & String'(1 .. Count => 'd'));
         end if;
      end loop;
      Ada.Directories.Create_Path (To_String (Dir));
      return To_String (Dir);
   end Long_Directory;

begin
   Check_Native_Paths;
   Check_IO ("short", Root, Root'Length + 48);
   declare
      File : constant IO.Temp_File := IO.Create_Temp_File
        ("separator", ".tmp", Root & Sep, Reporter => Reporter.Reference);
   begin
      FS.Close (File.FD);
      Check
        (File.Path = Root & Sep & GNAT.Directory_Operations.Base_Name (File.Path),
         "trailing directory separator was duplicated");
      Check (IO.Remove_File (File.Path), "cannot remove separator fixture");
   end;
   declare
      Dir : constant String := Long_Directory;
   begin
      Check_IO ("max - 1", Dir, Max_Path - 1);
      Check_IO ("max", Dir, Max_Path);
      Check_IO ("max + 1", Dir, Max_Path + 1);

      --  A short prefix cannot be shortened by hashing. Move its randomized
      --  basename to the system directory when the preferred directory is deep.
      declare
         Near_Dir : constant String := Long_Directory (32);
         Suffix : constant String := (1 .. 50 => 's');
         File : constant IO.Temp_File := IO.Create_Temp_File
           (".", Suffix, Near_Dir, Bounded_Path => True,
            Reporter => Reporter.Reference);
      begin
         FS.Close (File.FD);
         Check (File.Path'Length < Max_Path, "fallback path is too long");
         Check_Temp_Name (File.Path, ".", Suffix);
         Check
           (Ada.Directories.Containing_Directory (File.Path) /= Near_Dir,
            "temporary file not relocated");
         Check (IO.Remove_File (File.Path), "cannot remove fallback file");
      end;

      --  Only the prefix is hashed; its digest is independent of the directory.
      --  The random component remains present even with a hashed prefix.
      declare
         Prefix : constant String := (1 .. Max_Path + 1 => 'h');
         File : constant IO.Temp_File := IO.Create_Temp_File
           (Prefix, ".tmp", Dir, Bounded_Path => True,
            Reporter => Reporter.Reference);
         Other : constant IO.Temp_File := IO.Create_Temp_File
           (Prefix, ".tmp", Root, Bounded_Path => True,
            Reporter => Reporter.Reference);
      begin
         FS.Close (File.FD);
         FS.Close (Other.FD);
         Check_Temp_Name (File.Path, Prefix, ".tmp", Hashed => True);
         Check_Temp_Name (Other.Path, Prefix, ".tmp", Hashed => True);
         Check
           (GNAT.Directory_Operations.Base_Name (File.Path) /=
              GNAT.Directory_Operations.Base_Name (Other.Path),
            "hashed temporary names reused");
         Check (IO.Remove_File (File.Path), "cannot remove hashed basename");
         Check (IO.Remove_File (Other.Path), "cannot remove second hashed file");
      end;

      --  Both local names are too long. Keep each component valid on Windows
      --  and select the relocated original or digest according to its length.
      declare
         Near_Dir : constant String := Long_Directory (32);
         Prefix : constant String :=
           (1 .. (if GPR2.On_Windows then 200 else Max_Path) => 'p');
         Candidate : constant String := Ada.Directories.Compose
           (Near_Dir, Prefix & "_" & Random_Sample & ".tmp");
         Plain : constant String := Ada.Directories.Compose
           (GNATCOLL.OS.Temp.System_Temp_Dir,
            Prefix & "_" & Random_Sample & ".tmp");
         File : constant IO.Temp_File := IO.Create_Temp_File
           (Prefix, ".tmp", Near_Dir, Bounded_Path => True,
            Reporter => Reporter.Reference);
      begin
         FS.Close (File.FD);
         Check_Temp_Name
           (File.Path, Prefix, ".tmp", Hashed => Plain'Length >= Max_Path);
         Check
           (File.Path'Length < Max_Path
              and then File.Path'Length < Candidate'Length,
            "relocated digest did not fit or shorten the path");
         Check (IO.Remove_File (File.Path), "cannot remove hashed fallback");
      end;

      --  Validation failures must report before raising the File_IO exception.
      declare
         type Error_Kind is
           (Invalid_Basename, Empty_Directory, Overlong_Path);
      begin
         for Kind in Error_Kind loop
            Reporter.Replace_Element (GPR2.Reporter.Log.Create);
            begin
               declare
                  File : constant IO.Temp_File := IO.Create_Temp_File
                    ((if Kind = Invalid_Basename then "invalid/name" else "."),
                     (if Kind = Overlong_Path
                      then String'(1 .. Max_Path => 's') else ".tmp"),
                     (if Kind = Empty_Directory then "" else Dir),
                     Bounded_Path => True,
                     Reporter => Reporter.Reference);
                  pragma Unreferenced (File);
               begin
                  raise Program_Error with "accepted invalid temp arguments";
               end;
            exception
               when IO.Temp_File_Error => null;
            end;

            declare
               Log : constant GPR2.Log.Object :=
                 GPR2.Reporter.Log.Object (Reporter.Element).Log;
            begin
               Check
                 (Natural (Log.Count) = 1,
                  "temporary-file validation error was not reported once");
               Check
                 (Log.Has_Critical_Error,
                  "temporary-file validation did not report an error");
               if Kind = Overlong_Path then
                  for Msg of Log loop
                     Check
                       (GPR2.Message.Message (Msg)'Length > 200,
                        "temporary-file diagnostic was truncated");
                  end loop;
               end if;
            end;
         end loop;
      end;
      Put_Line ("bounded temporary files: OK");
   end;
   Check_Reader_Errors;
end Main;
