import os

from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD, GPRINSTALL

bnr = BuilderAndRunner()
inst = os.path.join(os.getcwd(), "inst")
gpr_dir = os.path.join(inst, "share", "gpr")


def check_project(name, content):
    path = os.path.join(gpr_dir, name)
    if not os.path.exists(path):
        print(f"{name}: NOT installed")
        return
    with open(path) as f:
        text = f.read()
    print(f"{name}: installed, contains '{content}': {content in text}")


def check_manifest(name):
    print(f"manifest {name}: "
          f"{os.path.exists(os.path.join(gpr_dir, 'manifests', name))}")


# Case 1: abstract parent project, installed without -r

print("=== abstract parent")
bnr.check_output([GPRBUILD, "-p", "-q", "-Pabs/test-bug.gpr"])
print(bnr.check_output(
    [GPRINSTALL, "-p", "--prefix=" + inst, "-Pabs/test-bug.gpr"]).out,
      end="")

check_project("test.gpr", "abstract project Test is")
check_project("test.gpr", 'Lib_Dir := "lib";')
check_project("test-bug.gpr", 'with "test";')
check_manifest("test")
check_manifest("test-bug")

# Case 2: parent project with sources, installed without -r

print("=== parent with sources")
bnr.check_output([GPRBUILD, "-p", "-q", "-Pstd/par-child.gpr"])
print(bnr.check_output(
    [GPRINSTALL, "-p", "--prefix=" + inst, "-Pstd/par-child.gpr"]).out,
      end="")

check_project("par.gpr", "library project Par is")
check_project("par-child.gpr", 'with "par";')
check_manifest("par")
check_manifest("par-child")

# Use the installed projects

print("=== use installed projects")
os.environ["GPR_PROJECT_PATH"] = gpr_dir

for main in ("main1", "main2"):
    bnr.check_output([GPRBUILD, "-p", "-q", f"-Pclient/{main}.gpr"])
    print(bnr.simple_run(
        [os.path.join("client", "obj" + main[-1], main)]).out, end="")
