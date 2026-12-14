with Ada.Text_IO;
with Bug;
procedure Main1 is
begin
   Ada.Text_IO.Put_Line ("Bug.Value =" & Integer'Image (Bug.Value));
end Main1;
