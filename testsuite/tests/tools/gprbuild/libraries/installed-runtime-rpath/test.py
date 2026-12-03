import os
from pathlib import Path
import re
import shlex

from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD, GPRCONFIG, GPRINSTALL

bnr = BuilderAndRunner()

# Read the runtime directory from the configuration used for the build.
bnr.run([GPRCONFIG, "--batch", "--config=Ada", "--config=C",
         "-o", "config.cgpr"],
        catch_error=True)
config = Path("config.cgpr").read_text()
runtime = Path(re.search(
    r'for Runtime_Dir\s+\("Ada"\) use\s+"([^"]+)"', config)[1]) / "adalib"
assert runtime.is_dir(), runtime


def rpaths(library):
    dynamic = bnr.simple_run(["readelf", "-d", str(library)]).out
    match = re.search(r"\((?:RPATH|RUNPATH)\).*\[([^\]]*)\]", dynamic)
    return match[1].split(":") if match else []


def build(mode="default", style="regular"):
    args = ["--config=config.cgpr", "-XRPATH_MODE=" + mode,
            "-XLIBRARY_STYLE=" + style]
    bnr.run([GPRBUILD, "-Plibrary.gpr", "-p", "-q"] + args
            + (["-R"] if mode == "no-run-path" else []), catch_error=True)
    return Path("build") / style / mode / "lib/libhello.so", args


def check_runtime_path(library, original=None):
    paths = rpaths(library)
    assert os.path.isabs(paths[0]), paths
    assert {Path(path).resolve() for path in paths if os.path.isabs(path)} == {
        runtime.resolve()
    }, paths
    # Installation preserves the library's RPATH. Its relative fallback must
    # locate the runtime from the original build directory for cross linkers.
    origin = (original or library).resolve().parent
    relative = [(origin / path[len("$ORIGIN/"):]).resolve()
                for path in paths if path.startswith("$ORIGIN/")]
    assert set(relative) == {runtime.resolve()}, paths


# Build the loader with the same configuration as the library: the testsuite's
# Python interpreter may have a different architecture from the Ada toolchain.
bnr.run([GPRBUILD, "-Ploader.gpr", "-p", "-q", "--config=config.cgpr"],
        catch_error=True)
loader = Path("loader").resolve()

for style in ["regular", "standalone"]:
    built, args = build(style=style)
    # Different directory depths ensure the original relative runtime path
    # cannot accidentally remain valid after installation.
    prefix = Path("installed") / style / "prefix"
    bnr.run([GPRINSTALL, "-Plibrary.gpr", "-p", "-q", "-m",
             "--prefix=" + str(prefix.resolve())] + args, catch_error=True)
    installed = prefix / "lib/library/libhello.so"
    assert installed.read_bytes() == built.read_bytes()

    # A fresh, non-Ada process cannot hide missing library RPATHs by loading
    # the Ada runtime through an executable's own dependencies or RUNPATH.
    bnr.simple_run([str(loader), str(installed.resolve())],
                   env={"LD_LIBRARY_PATH": ""})
    check_runtime_path(installed, original=built)
    print(style + ": installed library loads with absolute adalib")

library, _ = build(style="encapsulated")
check_runtime_path(library)
print("encapsulated: adalib remains absolute")

for mode in ["disabled", "manual", "no-run-path"]:
    library, _ = build(mode=mode)
    paths = rpaths(library)
    if mode == "manual":
        assert paths == ["$ORIGIN/manual"], paths
    else:
        assert paths == [], paths
    print(mode + ": RPATH control respected")

# Executable linking also collects RPATHs from -L options. The runtime needs
# both absolute and $ORIGIN entries; project libraries retain relative entries.
output = bnr.run([GPRBUILD, "-Pmain.gpr", "-p", "-v", "--config=config.cgpr",
                  "-XADA_RUNTIME_DIR=" + str(runtime)], catch_error=True).out
executable = Path("main").resolve()
paths = rpaths(executable)
assert runtime.resolve() in {
    Path(path).resolve() for path in paths if os.path.isabs(path)
}, paths
relative = [(executable.parent / path[len("$ORIGIN/"):]).resolve()
            for path in paths if path.startswith("$ORIGIN/")]
assert runtime.resolve() in relative, paths
assert Path("build/regular/default/lib").resolve() in relative, paths

link = next(shlex.split(line) for line in output.splitlines()
            if " -o " in line and "-Wl,-rpath-link," in line)
assert runtime.resolve() in {
    Path(arg[2:]).resolve() for arg in link
    if arg.startswith("-L") and os.path.isabs(arg[2:])
}, link
assert "-Wl,-rpath-link," + str(runtime) in link, link
bnr.simple_run([str(executable)])
print("executable: adalib is absolute in RPATH, -L and -rpath-link")
