with Ada.Text_IO;
with Pkg1;
with Pkg2;

procedure Main is
begin
   Ada.Text_IO.Put_Line (Integer'Image (Pkg1.Value + Pkg2.Value));
end Main;
