import os
from pathlib import Path

from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD

bnr = BuilderAndRunner()
bnr.simple_run([GPRBUILD, "-Pdriver.gpr", "-p", "-q"])
suffix = ".exe" if os.name == "nt" else ""
os.environ["TEST_DRIVER"] = (
    Path("driver-obj/driver" + suffix).resolve().as_posix()
)

command = [GPRBUILD, "-Pdefault.gpr", "-p", "-q"]
for language in ("C", "Ada"):
    os.environ["TEST_LANGUAGE"] = language
    bnr.call(command + ["-XSPOIL=Yes"])
    bnr.call(command + ["-XSPOIL=No"])
    bnr.call(command + ["-XSPOIL=No"])
    bnr.call([str(Path("obj", language, "main" + suffix).resolve())])
