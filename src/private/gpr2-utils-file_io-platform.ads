--
--  Copyright (C) 2026, AdaCore
--
--  SPDX-License-Identifier: Apache-2.0 WITH LLVM-Exception
--

private package GPR2.Utils.File_IO.Platform is

   function Native_Path (Path : String) return String;
   --  Prepare a path reaching the runtime's limit for the host's filesystem

   function Is_Writable (Path : String) return Boolean;

   procedure Set_Writable (Path : String);
   --  Permission operations receive the path prepared by Native_Path

end GPR2.Utils.File_IO.Platform;
