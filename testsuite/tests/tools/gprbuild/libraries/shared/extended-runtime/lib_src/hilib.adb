with Ada.Task_Identification;
with Ada.Text_IO;

package body Hilib is
   procedure Put_Hi is
      use type Ada.Task_Identification.Task_Id;
   begin
      if Ada.Task_Identification.Current_Task /=
        Ada.Task_Identification.Null_Task_Id
      then
         Ada.Text_IO.Put_Line ("Hi");
      end if;
   end Put_Hi;
end Hilib;
