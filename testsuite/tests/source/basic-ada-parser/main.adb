with Ada.Command_Line;
with Ada.Text_IO;

with GPR2.Build.Source_Base.Ada_Parser;
with GPR2.File_Readers;
with GPR2.Path_Name;

procedure Main is
   use GPR2;

   Source : Build.Source_Base.Object'Class := Build.Source_Base.Create
     (Filename         => Path_Name.Create_File
                            (Filename_Type (Ada.Command_Line.Argument (1))),
      Language         => Ada_Language,
      Kind             => S_Body,
      Tree_Db          => null,
      Naming_Exception => False,
      From_Src_Subdirs => False);
   Success : Boolean;
begin
   Ada.Text_IO.Put_Line ("Loading " & Ada.Command_Line.Argument (1));

   Build.Source_Base.Ada_Parser.Compute
     (File_Reader      => File_Readers.No_File_Reader_Reference,
      Data             => Source,
      Get_Withed_Units =>
        (if Ada.Command_Line.Argument_Count = 1 then True
         else Boolean'Value (Ada.Command_Line.Argument (2))),
      Success          => Success);

   if not Success then
      Ada.Text_IO.Put_Line ("Parsing failed");
   elsif Source.Kind = S_No_Body then
      Ada.Text_IO.Put_Line ("No body source file");
   else
      if Source.Kind = S_Separate then
         Ada.Text_IO.Put_Line
           ("Unit name: " & String (Source.Unit.Separate_Name));
         Ada.Text_IO.Put_Line
           ("Separate from: " & String (Source.Unit.Name));
      else
         Ada.Text_IO.Put_Line ("Unit name: " & String (Source.Unit.Name));
      end if;

      for Dependency of Source.Unit.Dependencies loop
         Ada.Text_IO.Put_Line ("Withed unit name: " & String (Dependency));
      end loop;
   end if;
end Main;
