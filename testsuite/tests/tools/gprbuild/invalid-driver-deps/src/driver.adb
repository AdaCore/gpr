with Ada.Command_Line;          use Ada.Command_Line;
with Ada.Environment_Variables;
with Ada.Text_IO;               use Ada.Text_IO;
with GNAT.OS_Lib;               use GNAT.OS_Lib;

procedure Driver is
   Gcc     : String_Access := Locate_Exec_On_Path ("gcc");
   Args    : String_List (1 .. Argument_Count);
   Success : Boolean;
   Spoil   : Boolean := False;
   File    : File_Type;
begin
   for J in Args'Range loop
      Args (J) := new String'(Argument (J));

      if Argument (J) = "-c" then
         Spoil := True;
      end if;
   end loop;

   Spawn (Gcc.all, Args, Success);

   if not Success then
      Put_Line ("Error on call for " & Gcc.all);

   elsif Spoil then
      if Ada.Environment_Variables.Value ("TEST_LANGUAGE", "C") = "Ada" then
         Create (File, Name => "main.ali");
         Put_Line (File, "invalid ALI");
      else
         Create (File, Name => "main.d");
         Put_Line (File, "main.o: \");
      end if;
      Close (File);
   end if;

   Free (Gcc);

   for Arg of Args loop
      Free (Arg);
   end loop;
end Driver;
