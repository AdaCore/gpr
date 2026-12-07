package Indexed is
   function Value return Integer;
end Indexed;

package body Indexed is
   function Value return Integer is
   begin
#if ENABLED then
      return 1;
#else
      return 2;
#end if;
   end Value;
end Indexed;
