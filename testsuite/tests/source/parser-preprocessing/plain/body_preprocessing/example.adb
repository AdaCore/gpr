with Ada.Text_IO;
procedure Example is
#if FLAG then
   Value : Integer := $VALUE;
#end if;
begin
   null;
end Example;
