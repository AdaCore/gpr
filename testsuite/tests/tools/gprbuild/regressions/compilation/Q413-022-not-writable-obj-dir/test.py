import os

from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD

bnr = BuilderAndRunner()

os.mkdir("obj")
os.chmod("obj", 0o555)
try:
    bnr.call([GPRBUILD, "-Pprj.gpr", "-j1", "--temp-dir=obj"])
finally:
    os.chmod("obj", 0o755)
