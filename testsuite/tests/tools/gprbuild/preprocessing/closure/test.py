from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD

bnr = BuilderAndRunner()

# Changing the preprocessing option must also work with existing ALIs.
for enabled in ("False", "True", "False"):
    bnr.check_call([GPRBUILD, "-p", "-q", "-Pprj.gpr",
                    f"-XENABLED={enabled}"])
    bnr.check_call(["./main"])
