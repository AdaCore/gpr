from pathlib import Path

from testsuite_support.builder_and_runner import BuilderAndRunner

bnr = BuilderAndRunner()
bnr.build("test.gpr", args=["-p"])

for directory in ("preprocessed", "plain"):
    for source in sorted(Path(directory).glob("*/*.ad[bs]")):
        bnr.check_call(
            ["./main", "case_project.gpr", source.name, str(source.parent)])
        print()

bnr.check_call(["./main", "indexed/indexed.gpr", "multi.ada"])
