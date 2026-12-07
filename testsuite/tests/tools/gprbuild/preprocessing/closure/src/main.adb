with Ada.Text_IO;
   #if Never_Defined'Defined then
with Broken;
#end if;
#if ENABLED then
with Hi;
#end if;
procedure Main is
begin
#if ENABLED then
   Ada.Text_IO.Put_Line (Hi.Message);
#else
   Ada.Text_IO.Put_Line ("off");
#end if;
end Main;
