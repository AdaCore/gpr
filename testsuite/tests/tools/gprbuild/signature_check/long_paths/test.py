import json
import os
import stat
from pathlib import Path

from e3.env import Env
from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD, GPRCLEAN

bnr = BuilderAndRunner()
windows_max_path = 260


def build(label, response=False):
    print(label)
    bnr.check_call(
        [GPRBUILD, "-Pprj", "-p", "-q", "-j1", "--json-summary"]
        + scenario
        + (["-XRESPONSE=yes", "--temp-dir=obj"] if response else [])
    )
    jobs = json.loads(Path("jobs.json").read_text())
    statuses = {}
    for job in jobs:
        uid = job["uid"]
        # Keep the baseline independent of the testsuite working directory,
        # which determines the length of the two generated filenames.
        for i, name in enumerate(names, 1):
            uid = uid.replace(name, f"pkg{i}.ads")
        statuses[uid] = job["status"]
    for uid, status in sorted(statuses.items()):
        print(f"{uid}: {status}")
    return jobs


def native_path(path):
    path = str(path)
    if Env().host.os.name == "windows":
        path = ("\\\\?\\UNC\\" + path[2:] if path.startswith("\\\\")
                else "\\\\?\\" + path)
    return path


def clean(read_only=False):
    if read_only:
        # Protect one long signature. Normal cleanup must leave it intact;
        # forced cleanup must clear its read-only state and remove it.
        os.chmod(native_path(object_dir / signatures[0]), stat.S_IREAD)
    bnr.check_call([GPRCLEAN, "-Pprj", "-q"] + scenario)
    if read_only:
        print("read-only signature preserved:",
              signatures[0] in {p.name for p in object_dir.iterdir()})
        bnr.check_call([GPRCLEAN, "-Pprj", "-q", "-f"] + scenario)
    print("remaining files:", sorted(p.name for p in object_dir.iterdir()))


for case in ("long source names", "deep object directory",
             "deep object directory with fallback"):
    print(case)
    object_dir = Path("obj").absolute()
    if case == "long source names":
        # Only metadata paths reach MAX_PATH. Source and compiler output
        # paths remain short enough for a compiler without a long-path
        # manifest.
        length = windows_max_path - len(str(object_dir)) - 1 \
            - len(".ada_compile_.json")
        names = ["a" * (length - 5) + f"{i}.ads" for i in (1, 2)]
        assert length > 5 and length + len(".ada_compile_.json") <= 255
    else:
        # Short filenames, with the metadata length coming from its parent.
        # At 240 characters deterministic GNAT input names still fit. At
        # 246 the compiler outputs fit but generated GNAT inputs must use
        # the system temporary-directory fallback.
        target = windows_max_path - (20 if case == "deep object directory"
                                     else 14)
        assert len(str(object_dir)) < target
        while len(str(object_dir)) < target:
            remaining = target - len(str(object_dir)) - 1
            if remaining == 0:
                object_dir = object_dir.with_name(object_dir.name + "d")
            else:
                object_dir /= "d" * min(remaining, 16)
        names = ["pkg1.ads", "pkg2.ads"]

    scenario = ["-XOBJ_DIR=" + str(object_dir)]
    for i, name in enumerate(names, 1):
        if name != f"pkg{i}.ads":
            Path(f"src/pkg{i}.ads").rename(Path("src") / name)
        scenario.append(f"-XPKG{i}=" + name)

    signatures = [".ada_compile_" + name + ".json" for name in names]
    assert all(len(str(object_dir / name)) >= windows_max_path
               for name in signatures)
    assert all(len(str(Path("src", name).absolute())) < windows_max_path
               for name in names)
    assert all(len(str(object_dir / Path(name).with_suffix(".ali")))
               < windows_max_path for name in names)

    build("initial build")
    executable = "./main" + Env().host.os.exeext
    print("result:", bnr.simple_run([executable]).out.strip())
    print("signatures:", all(name in {p.name for p in object_dir.iterdir()}
                             for name in signatures))
    build("unchanged build")

    # Legal JSON whitespace leaves the build inputs unchanged. The next build
    # must still load signatures larger than the reader's 64 KiB buffer.
    for name in signatures + [".ada_compile_main.adb.json"]:
        with open(native_path(object_dir / name), "r+b") as stream:
            content = stream.read()
            stream.seek(0)
            stream.write(b" " * (128 * 1024) + content)
    build("large signatures")
    clean(read_only=True)

    jobs = build("response files", response=True)
    commands = [job["command"] for job in jobs
                if job["uid"].startswith("[Ada Compile]")]
    print("compiler response files:", len(commands) == 3
          and all(" @" in command for command in commands))
    long_commands = [
        job["command"] for job in jobs
        if any(job["uid"].startswith("[Ada Compile] " + name + " ")
               for name in names)
    ]
    print("long response paths:", len(long_commands) == 2
          and all(len(command.split(" @", 1)[1]) >= windows_max_path
                  for command in long_commands))
    print("result:", bnr.simple_run([executable]).out.strip())
    print("temporary files:", sorted(p.name for p in object_dir.glob("*.tmp")))
    build("unchanged response build", response=True)
    clean()

    for i, name in enumerate(names, 1):
        if name != f"pkg{i}.ads":
            (Path("src") / name).rename(f"src/pkg{i}.ads")
