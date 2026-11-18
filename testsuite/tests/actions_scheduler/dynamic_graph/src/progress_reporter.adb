package body Progress_Reporter is

   First_Total    : Natural := 0;
   Last_Completed : Natural := 0;
   Last_Total     : Natural := 0;
   Support_Checks : Natural := 0;

   -----------------------------
   -- Completed_Dynamic_Graph --
   -----------------------------

   function Completed_Dynamic_Graph return Boolean is
     (Support_Checks = 1 and then First_Total > 0
      and then Last_Total > First_Total
      and then Last_Completed = Last_Total);

   -----------------------
   -- Supports_Progress --
   -----------------------

   overriding function Supports_Progress (Self : Object) return Boolean is
      pragma Unreferenced (Self);
   begin
      Support_Checks := Support_Checks + 1;
      return True;
   end Supports_Progress;

   ---------------------
   -- Update_Progress --
   ---------------------

   overriding procedure Update_Progress
     (Self : in out Object; Completed, Total : Natural)
   is
      pragma Unreferenced (Self);
   begin
      if Support_Checks /= 1
        or else Completed > Total or else Completed < Last_Completed
        or else (Completed = Last_Completed and then Total = Last_Total)
      then
         raise Program_Error with "invalid scheduler progress";
      end if;
      if First_Total = 0 then
         if Completed /= 0 then
            raise Program_Error with "missing initial scheduler progress";
         end if;
         First_Total := Total;
      end if;
      Last_Completed := Completed;
      Last_Total := Total;
   end Update_Progress;

end Progress_Reporter;
