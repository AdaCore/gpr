with Ada.Command_Line;
with Ada.Text_IO;

with GPR2.Build.Compilation_Unit;
with GPR2.Build.Source.Sets;
with GPR2.Build.Source_Base.Ada_Parser;
with GPR2.File_Readers;
with GPR2.Options;
with GPR2.Project.Tree;
with GPR2.Project.View;
with GPR2.Reporter.Console;
with GPR2.Path_Name;
with Test_Reader;

procedure Main is
   use Ada.Command_Line;
   use Ada.Text_IO;
   use GPR2;

   procedure Check_Case (Mode, Filename : String);

   ----------------
   -- Check_Case --
   ----------------

   procedure Check_Case (Mode, Filename : String) is
   begin
      if Mode = "tree" then
         declare
            Tree : Project.Tree.Object;
            Opts : Options.Object;
         begin
            Opts.Add_Switch (Options.P, Filename);
            if not Tree.Load
              (Opts, True, Reporter.Console.Create (Reporter.Quiet))
            then
               raise Program_Error with "project load failed";
            end if;
            Tree.Update_Sources (Sources_Units);
            for Source of Tree.Root_Project.Sources loop
               declare
                  Unit : constant Build.Compilation_Unit.Object :=
                    Tree.Root_Project.Own_Unit (Name_Type (Source.Unit.Name));
               begin
                  if not Unit.Is_Defined then
                     raise Program_Error with "Unicode unit lookup failed";
                  end if;
                  Put_Line ("unit=" & String (Unit.Name));
               end;
            end loop;
         end;
      else
         declare
            Source : Build.Source_Base.Object'Class := Build.Source_Base.Create
              (Filename         => Path_Name.Create_File
                                     (Filename_Type (Filename)),
               Language         => Ada_Language,
               Kind             => S_Body,
               Tree_Db          => null,
               Naming_Exception => False,
               From_Src_Subdirs => False);
            Ref     : File_Readers.File_Reader_Reference :=
                        File_Readers.No_File_Reader_Reference;
            Success : Boolean;
         begin
            if Mode in "reader" | "reader-error" then
               Ref := Test_Reader.Create (Mode = "reader-error");
            end if;
            Build.Source_Base.Ada_Parser.Compute (Ref, Source, True, Success);
            if Success then
               if Source.Unit.Separate_Name /= "" then
                  Put_Line ("unit=" & String (Source.Unit.Separate_Name));
                  Put_Line ("parent=" & String (Source.Unit.Name));
               else
                  Put_Line ("unit=" & String (Source.Unit.Name));
               end if;
               for Name of Source.Unit.Dependencies loop
                  Put_Line ("with=" & String (Name));
               end loop;
            else
               Put_Line ("ERROR");
            end if;
         end;
      end if;
   end Check_Case;

begin
   for Code in 128 .. 255 loop
      declare
         Byte : constant String := (1 => Character'Val (Code));
      begin
         if To_Upper_ASCII (Byte) /= Byte or else To_Lower_ASCII (Byte) /= Byte
         then
            raise Program_Error with "non-ASCII byte changed casing";
         end if;
      end;
   end loop;

   if Argument (1) = "batch" then
      declare
         Cases : File_Type;
      begin
         Open (Cases, In_File, Argument (2));
         while not End_Of_File (Cases) loop
            declare
               Mode     : constant String := Get_Line (Cases);
               Filename : constant String := Get_Line (Cases);
            begin
               Check_Case (Mode, Filename);
               Put_Line ("END");
            end;
         end loop;
         Close (Cases);
      end;
   else
      Check_Case (Argument (1), Argument (2));
   end if;
end Main;
