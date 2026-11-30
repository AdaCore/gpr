with Ada.Task_Identification;
with Ada.Text_IO;

package body Hello is
   procedure Say_Hello is
   begin
      Ada.Text_IO.Put_Line ("Hello");
   end Say_Hello;
end Hello;
