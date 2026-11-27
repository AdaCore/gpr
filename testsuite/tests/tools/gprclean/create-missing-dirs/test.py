from pathlib import Path

from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRCLEAN

bnr = BuilderAndRunner()

for name, flags in [
    ("plain", []),
    ("remove-dirs", ["-p", "-r", "-v"]),
    ("dry-run", ["-n", "-r"]),
    ("dry-run-remove-dirs", ["-n", "-p", "-r"]),
]:
    build_dir = Path("build") / name
    assert not build_dir.exists(), build_dir

    result = bnr.check_call(
        [GPRCLEAN, "-P", "prj.gpr", f"-XBUILD_DIR={build_dir.as_posix()}", *flags]
    )
    assert '" created' not in result.out, result.out
    assert not build_dir.exists(), build_dir
    print(f"{name}: OK")
