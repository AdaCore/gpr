with Ada.Text_IO;
with Par.Child;
procedure Main2 is
begin
   Ada.Text_IO.Put_Line ("Par.Child.Value =" & Integer'Image (Par.Child.Value));
end Main2;
