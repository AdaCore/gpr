from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD

bnr = BuilderAndRunner()

print("disabled")
bnr.check_call([GPRBUILD, "-p", "-q", "-Papp.gpr", "-XENABLED=False"])

print("enabled")
result = bnr.call([GPRBUILD, "-p", "-q", "-Papp.gpr", "-XENABLED=True"])
assert result.status != 0
