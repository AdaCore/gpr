import json
import re
from pathlib import Path

from e3.env import Env
from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD

bnr = BuilderAndRunner()
search_dir = Path("binder search").absolute()
search_dir.mkdir()
search_switch = "-I" + str(search_dir)
# The binder has a fixed 8191-character limit, independent of the compiler's
# Max_Command_Line_Length attribute. Repeated valid switches force this branch
# without requiring thousands of source files.
switches = [search_switch] * (8192 // len(search_switch) + 1)

for case in ("short", "deep"):
    print(case)
    object_dir = Path("obj").absolute()
    if case == "deep":
        # Leave room for compiler outputs, but not a binder response basename.
        # Windows must relocate the response file to a shorter directory.
        while len(str(object_dir)) < 246:
            remaining = 246 - len(str(object_dir)) - 1
            if remaining == 0:
                object_dir = object_dir.with_name(object_dir.name + "d")
            else:
                object_dir /= "d" * min(remaining, 16)

    bnr.check_call(
        [GPRBUILD, "-Pprj", "-p", "-q", "-j1", "--json-summary",
         "--temp-dir=obj", "--keep-temp-files", "-XOBJ_DIR=" + str(object_dir),
         "-bargs"] + switches
    )
    jobs = json.loads(Path("jobs.json").read_text())
    binder = next(job for job in jobs
                  if job["uid"].startswith("[Ada Bind]"))
    print("binder status:", binder["status"])
    command = binder["command"]
    match = re.search(r' "?@(.+?)"?$', command)
    print("binder response file:", match is not None)
    response = Path(match.group(1))
    content = response.read_text()
    print("search switches preserved:", content.count(search_switch) == len(switches))
    print("path fits runtime limit:", Env().host.os.name != "windows"
          or len(str(response)) < 260)
    print("result:", bnr.simple_run(["./main"]).out.strip())
    response.unlink()
