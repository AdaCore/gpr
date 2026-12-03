"""Observe gprbuild filling every available GNU make jobserver slot."""

import array
import fcntl
import os
from pathlib import Path
import shutil
import subprocess
import termios
import time

from testsuite_support.tools import GPRBUILD


MAX_JOBS = 32
STARTUP_TIMEOUT = 60
FILL_TIMEOUT = 15
FINISH_TIMEOUT = 60
EMPTY_REQUEST = "Request_Token, none for now ( 2 try)"


class Observer:
    def __init__(self, process, events, read_fd, available):
        self.process = process
        self.events = events
        self.read_fd = read_fd
        self.available = available

    def free_tokens(self):
        value = array.array("i", [0])
        fcntl.ioctl(self.read_fd, termios.FIONREAD, value, True)
        return value[0]

    def active(self):
        started = len(list(self.events.glob("*.started")))
        finished = len(list(self.events.glob("*.finished")))
        assert finished == 0, "A compiler finished before the observer released it"
        assert started <= self.available, (
            f"gprbuild used {started} slots with only {self.available} available"
        )
        return started

    def wait_for(self, condition, deadline, reason):
        while True:
            active = self.active()
            assert self.process.poll() is None, "gprbuild exited: " + reason
            if condition(active):
                return active
            assert time.monotonic() < deadline, (
                f"{reason}: {active}/{self.available} slots in use, "
                f"{self.free_tokens()} tokens left in the pipe"
            )
            time.sleep(0.01)

    def requested_another_slot(self):
        trace = self.events / "jobserver.log"
        if not trace.exists():
            return False
        # All compilers are held, so the number of borrowed tokens only
        # increases. Find the failed check following this slot's acquisition.
        acquired = (
            "Request_Token: first token" if self.available == 1 else
            f"Request_Token: have one, {self.available} in total"
        )
        return EMPTY_REQUEST in trace.read_text().partition(acquired)[2]


def check(label, delayed):
    events = Path(label.replace(" ", "-")).resolve()
    events.mkdir()
    # The trace is only a rendezvous for delayed delivery. Slot usage is
    # measured independently from the compiler processes' start/finish events.
    Path(".gnatdebug").write_text(
        f"GPR.BUILD.JOBSERVER=yes >{events / 'jobserver.log'}:buffer_size=0\n"
    )
    read_fd, write_fd = os.pipe()
    tokens = bytes(range(1, MAX_JOBS))
    supplied = 0 if delayed else len(tokens)
    if supplied:
        os.write(write_fd, tokens)
    env = os.environ.copy()
    env.update({
        "MAKEFLAGS": f"-j{MAX_JOBS} --jobserver-auth={read_fd},{write_fd}",
        "SLOT_COMPILER": str(Path("compiler.py").resolve()),
        "SLOT_CC": shutil.which("gcc"),
        "SLOT_EVENTS": str(events),
        "SLOT_OBJECTS": str(events / "obj"),
    })
    try:
        with subprocess.Popen(
            [GPRBUILD, "-Pparallel.gpr", "-U", "-c", "-p", "-q", f"-j{MAX_JOBS}"],
            env=env, pass_fds=(read_fd, write_fd),
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
        ) as process:
            observer = Observer(process, events, read_fd, 1 if delayed else MAX_JOBS)
            try:
                observer.wait_for(
                    lambda active: active > 0,
                    time.monotonic() + STARTUP_TIMEOUT,
                    "No compiler started",
                )
                deadline = time.monotonic() + FILL_TIMEOUT
                if delayed:
                    for available in range(1, MAX_JOBS):
                        observer.wait_for(
                            lambda active: active == available and
                            observer.requested_another_slot(),
                            deadline,
                            "gprbuild did not fill the available slots and ask for more",
                        )
                        assert observer.free_tokens() == 0
                        # Another make client returns one slot only after
                        # gprbuild's final unsuccessful availability check.
                        # Each subsequent start must use that returned slot.
                        observer.available += 1
                        os.write(write_fd, tokens[supplied:supplied + 1])
                        supplied += 1

                active = observer.wait_for(
                    lambda active: active == MAX_JOBS,
                    deadline,
                    "gprbuild left available slots unused",
                )
                assert observer.free_tokens() == 0, "Unused jobserver tokens"
            finally:
                # Let the build finish even if an occupancy assertion failed.
                if supplied < len(tokens):
                    os.write(write_fd, tokens[supplied:])
                (events / "release").touch()
                try:
                    output, _ = process.communicate(timeout=FINISH_TIMEOUT)
                except subprocess.TimeoutExpired:
                    process.kill()
                    process.communicate()
                    raise
            assert process.returncode == 0, output.decode(errors="replace")
        assert len(list((events / "obj").glob("unit_*.o"))) == MAX_JOBS
        assert len(list(events.glob("*.finished"))) == MAX_JOBS
        assert observer.free_tokens() == len(tokens), "Jobserver token leak"
        assert sorted(os.read(read_fd, len(tokens))) == list(tokens)
    finally:
        os.close(read_fd)
        os.close(write_fd)
    print(
        f"{label}: observed {active} active compilers for "
        f"{observer.available} available slots; all tokens returned"
    )


Path("compiler.py").chmod(0o755)
Path("src").mkdir()
for index in range(MAX_JOBS):
    Path(f"src/unit_{index}.c").write_text(
        f"int unit_{index}(void) {{ return {index}; }}\n"
    )

check("available tokens", delayed=False)
check("delayed tokens", delayed=True)
