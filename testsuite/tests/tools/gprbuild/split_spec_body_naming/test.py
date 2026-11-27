from pathlib import Path

from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD


bnr = BuilderAndRunner()

for mode in ("clean", "incremental"):
    bnr.check_call([GPRBUILD, "-P", "main.gpr", "-p", "-q"])
    print(f"{mode}: {bnr.check_output(['obj-main/main']).out.strip()}")

with_line = next(
    line.split()
    for line in Path("obj-specs/client.ali").read_text().splitlines()
    if line.startswith("W some_package%s")
)
print("client dependency:", *with_line[2:])
