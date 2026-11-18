with GPR2.Reporter.Console;

package Progress_Reporter is

   type Object is new GPR2.Reporter.Console.Object with null record;

   overriding function Supports_Progress (Self : Object) return Boolean;

   overriding procedure Update_Progress
     (Self : in out Object; Completed, Total : Natural);

   function Completed_Dynamic_Graph return Boolean;

end Progress_Reporter;
