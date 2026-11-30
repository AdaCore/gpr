import os
import re
from pathlib import Path

from e3.env import Env
from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD

bnr = BuilderAndRunner()
host = Env().host

for kind in ("relocatable", "static"):
    shared = kind == "relocatable"
    for project in ("base", "extended", "extended_twice"):
        result = bnr.run(
            [GPRBUILD, "-P", project + ".gpr", "-p", "-v",
             "-XLIBRARY_KIND=" + kind],
            catch_error=True,
        )
        binder = [line for line in result.out.splitlines()
                  if "gnatbind" in line]
        assert len(binder) == 1, result.out
        assert ("-shared" in binder[0].split()) == shared, binder[0]

        for runtime in ("gnat", "gnarl"):
            assert ("lib" + runtime + ".a" in result.out) != shared, result.out

        executable = Path("obj") / kind / project / ("main" + host.os.exeext)
        if host.os.name == "linux":
            dynamic = bnr.simple_run(["readelf", "-d", str(executable)]).out
            needed = "\n".join(line for line in dynamic.splitlines()
                               if "(NEEDED)" in line)
            for runtime in ("gnat", "gnarl"):
                assert (re.search(r"\[lib" + runtime + r"[-.]", needed)
                        is not None) == shared, dynamic

            if shared:
                symbols = bnr.simple_run(
                    ["nm", "--defined-only", str(executable)]
                ).out
                # The binder defines runtime version stamps even with -shared;
                # only implementation symbols indicate a static runtime copy.
                assert re.search(
                    r" [Tt] (__gnat_raise_exception|system__tasking__)", symbols
                ) is None, symbols

        # Let Windows find the shared library when running the executable.
        run_env = {
            "PATH": str((Path("lib") / kind).resolve())
            + os.pathsep + os.environ["PATH"]
        }
        assert bnr.simple_run([str(executable)], env=run_env).out.splitlines() == [
            "Hi"
        ]
        print(f"{kind} {project}: runtime selection OK")
