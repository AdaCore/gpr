import errno
import fcntl
import os
from pathlib import Path
import pty
import re
import select
import shutil
import struct
import subprocess
import sys
import termios
import time
import unicodedata

from testsuite_support.builder_and_runner import BuilderAndRunner
from testsuite_support.tools import GPRBUILD


FRAMES = "\u280b\u2819\u2839\u2838\u283c\u2834\u2826\u2827\u2807\u280f"
DOT = "\u25cf"
GREEN_DOT = f"\x1b[32m{DOT}\x1b[39m"
WARNING_DOT = f"\x1b[33m{DOT}\x1b[39m"
RED_DOT = f"\x1b[31m{DOT}\x1b[39m"
DIM = "\x1b[2m"
NORMAL_INTENSITY = "\x1b[22m"
ENV = dict(os.environ, TERM="xterm-256color", LC_ALL="C.UTF-8")
ENV.pop("NO_COLOR", None)


def run_terminal(command, env=ENV, separate_error=False, size=(24, 80),
                 redirected_input=False, resize=None):
    """Capture a real terminal, with a deadline and optional stderr pipe."""
    master, slave = pty.openpty()
    fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", *size, 0, 0))
    chunks = []
    error = subprocess.PIPE if separate_error else slave
    try:
        with subprocess.Popen(
            command, stdin=subprocess.DEVNULL if redirected_input else slave,
            stdout=slave, stderr=error, env=env
        ) as process:
            os.close(slave)
            slave = None
            deadline = time.monotonic() + 30
            while True:
                if time.monotonic() > deadline:
                    process.kill()
                    raise AssertionError("terminal process timed out")
                if not select.select([master], [], [], 0.1)[0]:
                    continue
                try:
                    data = os.read(master, 65536)
                except OSError as exc:
                    if exc.errno != errno.EIO:
                        raise
                    break
                if not data:
                    break
                chunks.append(data)
                if resize is not None and b"second action" in b"".join(chunks):
                    fcntl.ioctl(master, termios.TIOCSWINSZ,
                                struct.pack("HHHH", *resize, 0, 0))
                    resize = None
            process.wait(timeout=5)
            stderr = process.stderr.read() if separate_error else b""
            return process.returncode, b"".join(chunks).decode("utf-8"), stderr
    finally:
        os.close(master)
        if slave is not None:
            os.close(slave)


def render(text, width=80):
    """Apply cursor, erase and wrapping modes using terminal cell positions."""
    rows = [[]]
    row = column = 0
    wrapping = True

    def erase_line():
        del rows[row][column:]

    for token in re.findall(r"\x1b\[[?0-9;]*[A-Za-z]|[^\x1b]", text):
        movement = re.fullmatch(r"\x1b\[([0-9]+)([ABC])", token)
        if movement:
            count = int(movement[1])
            if movement[2] == "A":
                row -= count
            elif movement[2] == "B":
                row += count
                while row >= len(rows):
                    rows.append([])
            else:
                column += count
            assert row >= 0, "redraw moved above its own block"
        elif token == "\x1b[2K":
            rows[row] = []
        elif token == "\x1b[K":
            erase_line()
        elif token == "\x1b[J":
            erase_line()
            del rows[row + 1:]
        elif token == "\x1b[?7l":
            wrapping = False
        elif token == "\x1b[?7h":
            wrapping = True
        elif re.fullmatch(r"\x1b\[[0-9;]*m", token):
            pass
        elif token.startswith("\x1b"):
            raise AssertionError(f"unexpected escape sequence {token!r}")
        elif token == "\b":
            column = max(0, column - 1)
        elif token == "\r":
            column = 0
        elif token == "\n":
            row += 1
            column = 0
            if row == len(rows):
                rows.append([])
        else:
            cells = rows[row]
            if unicodedata.combining(token):
                previous = min(column, len(cells)) - 1
                while previous >= 0 and cells[previous] == "":
                    previous -= 1
                if previous >= 0:
                    cells[previous] += token
                continue
            size = 2 if unicodedata.east_asian_width(token) in "WF" else 1
            if not wrapping:
                column = min(column, max(0, width - size))
            cells.extend(" " for _ in range(column + size - len(cells)))
            if cells[column] == "" and column:
                cells[column - 1] = " "
            if column + size < len(cells) and cells[column + size] == "":
                cells[column + size] = " "
            cells[column] = token
            if size == 2:
                cells[column + 1] = ""
            column += size
    assert wrapping, "terminal wrapping was not restored"
    return "\n".join("".join(line).rstrip() for line in rows).strip("\n")


def plain(text):
    assert "\x1b" not in text, repr(text)
    assert DOT not in text, repr(text)
    assert not any(frame in text for frame in FRAMES), repr(text)


bnr = BuilderAndRunner()
bnr.build("test.gpr", args=["-p", "-q"])
expected = "first action\nsecond action\nunfinished action"
completed = "\n".join(f"{DOT} {line}" for line in expected.splitlines())

# The same reporting calls preserve ordinary output for files and pipes.
pipe = subprocess.run(["./test"], env=ENV, capture_output=True, check=True)
plain(pipe.stdout.decode())
assert pipe.stdout.decode().strip() == expected
assert pipe.stderr == b"diagnostic\n"
with open("captured.out", "wb") as output:
    subprocess.run(["./test"], env=ENV, stdout=output,
                   stderr=subprocess.PIPE, check=True)
assert Path("captured.out").read_bytes() == pipe.stdout

# A terminal retains each completed line and diagnostic exactly once.
status, output, _ = run_terminal(["./test"])
assert status == 0
assert len(set(output) & set(FRAMES)) >= 2, repr(output)
assert output.count(GREEN_DOT) == 2, repr(output)
assert f"{GREEN_DOT} {DIM}first action{NORMAL_INTENSITY}" in output
assert f"{GREEN_DOT} {DIM}second action{NORMAL_INTENSITY}" in output
# Only completed labels are dimmed; dots, diagnostics and unfinished labels
# keep normal intensity, with every dimmed span reset before subsequent output.
assert re.findall(r"\x1b\[2m(.*?)\x1b\[22m", output) == [
    "first action", "second action"]
assert output.count(DIM) == output.count(NORMAL_INTENSITY) == 2
assert render(output) == (
    f"diagnostic\n{completed}"
), repr(output)
status, output, error = run_terminal(["./test"], separate_error=True)
assert status == 0 and error == b"diagnostic\n"
assert render(output) == completed
plain(error.decode())

# Completion colors reflect severity; NO_COLOR disables every color.
for mode, marker in (("failed", RED_DOT), ("warning", WARNING_DOT)):
    status, output, _ = run_terminal(["./test", mode])
    assert status == 0 and f"{marker} {DIM}{mode} action{NORMAL_INTENSITY}" in output
    assert GREEN_DOT not in output
    assert render(output) == f"{DOT} {mode} action"
    status, output, _ = run_terminal(["./test", mode], dict(ENV, NO_COLOR="1"))
    assert status == 0 and not re.search(r"\x1b\[[0-9;]*m", output)
    assert render(output) == f"{DOT} {mode} action"
# Keep the theme's palette even when fixed 256-color or RGB colors are supported.
for term, colorterm in (("xterm", ""), ("xterm-256color", "truecolor"),
                        ("xterm", "24bit")):
    status, output, _ = run_terminal(["./test", "warning"],
                                     dict(ENV, TERM=term, COLORTERM=colorterm))
    assert status == 0 and f"{WARNING_DOT} {DIM}warning action{NORMAL_INTENSITY}" in output
status, output, _ = run_terminal(["./test"], dict(ENV, NO_COLOR="1"))
assert status == 0 and "\x1b[32m" not in output
assert DIM not in output and NORMAL_INTENSITY not in output
assert render(output) == f"diagnostic\n{completed}"

# The plain Console reporter never animates, including on a compatible tty.
status, output, _ = run_terminal(["./test", "plain"])
assert status == 0
plain(output)
assert render(output) == (
    "first action\nsecond action\ndiagnostic\nunfinished action"
)
status, output, error = run_terminal(["./test", "plain"], separate_error=True)
assert status == 0 and error == b"diagnostic\n"
plain(output)
assert render(output) == expected

# Progress stays below the actions, follows a growing graph, and disappears.
def progress_labels(output):
    return re.findall(
        r"\r([^\x1b\r\n]*\d+/\d+|\d+%)\x1b\[K", output)


status, progress_output, _ = run_terminal(["./test", "progress-once"])
assert status == 0
labels = progress_labels(progress_output)
for counts in ("0/10", "1/10", "1/20", "10/20", "20/20"):
    assert any(label.endswith(counts) for label in labels), progress_output
first_frame = render(progress_output.split("0/10", 1)[0] + "0/10").splitlines()
assert len(first_frame) == 3 and first_frame[-1].endswith("0/10")
assert next(label for label in labels if label.endswith("1/20")) == (
    "[█▌" + " " * 28 + "] 1/20")
assert next(label for label in labels if label.endswith("20/20")) == (
    "[" + "█" * 30 + "] 20/20")
assert "%" not in progress_output
assert render(progress_output) == f"{DOT} first action\ndiagnostic\n{DOT} second action"

# The ASCII fallback has a leading arrow and becomes solid at completion.
status, output, _ = run_terminal(["./test", "progress-once"],
                                 dict(ENV, LC_ALL="C"))
assert status == 0 and output.isascii()
labels = progress_labels(output)
assert "[>" + " " * 29 + "] 1/20" in labels
assert "[" + "=" * 30 + "] 20/20" in labels

# The initial delay survives updates and diagnostics; refreshes are throttled.
status, output, _ = run_terminal(["./test", "progress-delay"])
assert status == 0
assert not progress_labels(output.split("before delay", 1)[0])
assert [label.rsplit(" ", 1)[-1] for label in progress_labels(output)] == (
    ["2/10", "9/10"]), output
assert render(output) == "before delay\nbefore refresh"

# Once only the progress row remains, unchanged refreshes write no bytes.
status, output, _ = run_terminal(["./test", "progress-idle"])
assert status == 0 and output == progress_output

# The footer shrinks to counts when the bar no longer fits.
for size in ((6, 20), (4, 8)):
    status, output, _ = run_terminal(["./test", "progress-once"], size=size)
    assert status == 0
    labels = progress_labels(output)
    assert labels and all(len(label) < size[1] for label in labels), output
    assert labels[-1].endswith("20/20")
    assert render(output) == f"{DOT} first action\ndiagnostic\n{DOT} second action"
status, output, _ = run_terminal(["./test", "progress-once"], resize=(6, 20))
assert status == 0 and len(progress_labels(output)[-1]) < 20
assert render(output) == f"{DOT} first action\ndiagnostic\n{DOT} second action"

# Empty graphs have no indicator, and large counters do not overflow.
status, output, _ = run_terminal(["./test", "progress-empty"])
assert status == 0 and output == ""
status, output, _ = run_terminal(["./test", "progress-large"])
assert status == 0 and "█" in progress_labels(output)[-1]
assert render(output) == ""
pipe = subprocess.run(["./test", "progress-once"], env=ENV,
                      capture_output=True, check=True)
plain(pipe.stdout.decode())
assert pipe.stdout.decode() == "first action\nsecond action\n"
assert pipe.stderr == b"diagnostic\n"

# Only the visible rows are cached; idle ticks update their prefixes.
erase = "\x1b[J"
for locale, frame in (("C.UTF-8", FRAMES[4]), ("C", "|")):
    status, output, _ = run_terminal(["./test", "refresh"],
                                     dict(ENV, LC_ALL=locale))
    assert status == 0
    assert output.count(erase) == 1, repr(output)
    assert output.count("first action") == 2, repr(output)
    assert output.count("second action") == 2, repr(output)
    active = output.rsplit(erase, 1)[0]
    assert DIM not in output and NORMAL_INTENSITY not in output
    assert render(active) == (
        f"{frame} first action\n{frame} second action")
    dot = DOT if locale == "C.UTF-8" else "*"
    assert render(output) == f"{dot} first action\n{dot} second action"

# Complete Unicode and ASCII cycles wrap without skipping frames.
for locale, sequence in (("C.UTF-8", FRAMES[1:] + FRAMES[:1]),
                         ("C", "/-\\|")):
    status, output, _ = run_terminal(
        ["./test", "cycle"], dict(ENV, LC_ALL=locale))
    assert status == 0
    active = output.rsplit(erase, 1)[0]
    frames = "".join(re.findall(r"\r(.) ", active))
    assert frames == sequence * (20 // len(sequence)), repr(frames)
    dot = DOT if locale == "C.UTF-8" else "*"
    assert render(output) == f"{dot} first action"

# Unicode labels also stay untouched when their spinner changes.
label = "second action 字 e\u0301"
status, output, _ = run_terminal(["./test", "refresh", label])
assert status == 0 and output.count(erase) == 1
assert output.count("first action") == 2
assert output.count(label) == 2
active = output.rsplit(erase, 1)[0]
assert render(active) == (
    f"{FRAMES[4]} first action\n{FRAMES[4]} {label}")
assert render(output) == f"{DOT} first action\n{DOT} {label}"

# Labels are clipped by the terminal, and resizing rebuilds the layout.
label = "second action with a much longer label"
for resized in (False, True):
    status, output, _ = run_terminal(
        ["./test", "refresh", label], size=(24, 80) if resized else (6, 20),
        resize=(6, 20) if resized else None)
    assert status == 0
    assert output.count(erase) == (2 if resized else 1), repr(output)
    active = output.rsplit(erase, 1)[0]
    assert render(active, width=20) == (
        f"{FRAMES[4]} first action\n{FRAMES[4]} {label[:16]}")
    assert render(output) == f"{DOT} first action\n{DOT} {label}"

# Unicode cell widths and control filtering are independent of UTF-8 bytes.
for label, visible in (
        ("é" * 30, "é" * 16),
        ("e\u0301" * 30, "e\u0301" * 16),
        ("界" * 30, "界" * 8),
        ("a" * 13 + "界tail", "a" * 13 + "界t"),
        ("a" * 14 + "界tail", "a" * 14 + "界"),
        ("a" * 15 + "界tail", "a" * 15),
        ("a\tb\rc\nd\x1b[31m", "a?b?c?d?[31m")):
    status, output, _ = run_terminal(
        ["./test", "refresh", label], size=(6, 20))
    assert status == 0
    active = output.rsplit(erase, 1)[0]
    # Each full label is sent once; spinner refreshes only touch their cells.
    assert active.count(label if "\x1b" not in label
                        else visible) == 1
    assert active.count("\x1b[?7l") == active.count("\x1b[?7h") == 2
    assert render(active, width=20) == (
        f"{FRAMES[4]} first action\n{FRAMES[4]} {visible}"), repr(active)

# Adding a visible row preserves existing labels without clearing the block.
status, output, _ = run_terminal(["./test", "grow"])
assert status == 0 and output.count(erase) == 1
assert output.count("first action") == 2
assert output.count("second action") == 2
assert render(output) == f"{DOT} first action\n{DOT} second action"

# Off-screen starts leave all visible action labels untouched.
status, output, _ = run_terminal(["./test", "hidden"], size=(6, 80))
assert status == 0 and output.count(erase) == 1
assert output.count("long activity 1 suffix") == 2
assert output.count("long activity 4 suffix") == 2
assert output.count("long activity 5 suffix") == 1
assert "more running actions" not in output
active = output.rsplit(erase, 1)[0]
assert len(render(active).splitlines()) == 4
assert render(output) == "\n".join(
    f"{DOT} long activity {index} suffix" for index in range(1, 21))

# A burst is rendered once; completed lines are flushed together at cleanup.
status, output, _ = run_terminal(["./test", "burst"], size=(6, 80))
assert status == 0 and output.count(erase) == 1
assert output.count("long activity 1 suffix") == 2
assert output.count("long activity 4 suffix") == 2
assert "more running actions" not in output
assert render(output) == "\n".join(
    f"{DOT} long activity {index} suffix" for index in range(1, 41))

# Frequent scheduler notifications cannot trigger an animation per event.
started = time.monotonic()
status, output, _ = run_terminal(["./test", "throttle"])
elapsed = time.monotonic() - started
assert status == 0
frames = sum(output.count(frame) for frame in FRAMES)
assert 1 <= frames <= 1 + int(elapsed * 10)
assert render(output) == f"{DOT} first action"

# Refresh can flush the last completion, and diagnostics flush pending lines.
status, output, _ = run_terminal(["./test", "complete"])
assert status == 0
assert render(output) == f"{DOT} first action\n{DOT} second action\ndiagnostic"
assert re.findall(r"\x1b\[2m(.*?)\x1b\[22m", output) == [
    "first action", "second action"]
status, output, error = run_terminal(["./test", "complete"], separate_error=True)
assert status == 0 and error == b"diagnostic\n"
assert render(output) == f"{DOT} first action\n{DOT} second action"

# Ada.Text_IO redirection also disables terminal writes, even when fd 1 is a tty.
status, output, _ = run_terminal(["./test", "redirect"])
assert status == 0
plain(output)
assert Path("redirected.out").read_text().strip() == expected
# A tty too small for the activity layout selects the plain reporter.
for size in ((3, 7), (0, 0)):
    status, output, _ = run_terminal(["./test"], size=size)
    assert status == 0
    plain(output)
    assert render(output) == (
        "first action\nsecond action\ndiagnostic\nunfinished action")
for term in ("dumb", "", "vt52"):
    status, output, _ = run_terminal(["./test"], dict(ENV, TERM=term))
    assert status == 0
    plain(output)
status, output, _ = run_terminal(["./test"], redirected_input=True)
assert status == 0 and "\x1b" in output
assert render(output).count("diagnostic") == 1
status, output, _ = run_terminal(["./test"], dict(ENV, LC_ALL="C"))
assert status == 0 and "\x1b" in output
assert not any(frame in output for frame in FRAMES)
assert render(output) == (
    "diagnostic\n* first action\n* second action\n* unfinished action"
)
status, output, _ = run_terminal(["./test", "many"], size=(6, 20))
assert status == 0 and "more running actions" not in output
screen = render(output)
assert not any(frame in screen for frame in FRAMES)
assert screen.count("long activity") == 20

# Exercise the actual scheduler, including idle refreshes and parallel jobs.
compiler = Path("slow-cc").resolve()
compiler.write_text(
    f"#!{sys.executable}\n"
    "import os, sys, time\n"
    "if '-c' in sys.argv:\n"
    "    time.sleep(0.6)\n"
    "    if any(arg.endswith('helper.c') for arg in sys.argv):\n"
    "        if os.environ.get('DIAGNOSTIC_CC'):\n"
    "            print(os.environ['DIAGNOSTIC_CC'], file=(\n"
    "                sys.stdout if os.environ.get('DIAGNOSTIC_STDOUT')\n"
    "                else sys.stderr), flush=True)\n"
    "    if os.environ.get('FAIL_CC') and any(\n"
    "        arg.endswith('helper.c') for arg in sys.argv):\n"
    "        print('sentinel failure', file=sys.stderr)\n"
    "        sys.exit(1)\n"
    "os.execv(os.environ['REAL_CC'], ['gcc'] + sys.argv[1:])\n"
)
compiler.chmod(0o755)
build_env = dict(ENV, REAL_CC=shutil.which("gcc"))
command = [GPRBUILD, "-Ptree/main.gpr", "-p", "-f", "-j2",
           f"--compiler-subst=C,{compiler}"]
baseline = subprocess.run(command, env=build_env, capture_output=True,
                          check=True).stdout.decode()
plain(baseline)
status, output, _ = run_terminal(command, build_env)
assert status == 0
assert len(set(output) & set(FRAMES)) >= 3, repr(output)
screen = render(output)
assert "main.c" in screen and "helper.c" in screen
assert re.search(rf"^{DOT} \[.*main\.c", screen, re.M)
assert re.search(rf"^{DOT} \[.*helper\.c", screen, re.M)
assert not any(frame in render(output) for frame in FRAMES)
assert progress_labels(output), output
assert not re.search(r"\d+/\d+", render(output))

# -d retains its textual progress for pipes, and uses the footer on a tty.
text_progress = subprocess.run(command + ["-d"], env=build_env,
                               capture_output=True, check=True).stdout.decode()
plain(text_progress)
assert re.search(r"completed \d+ out of \d+", text_progress), text_progress
status, output, _ = run_terminal(command + ["-d"], build_env)
assert status == 0 and progress_labels(output)
assert " out of " not in output

# A real compiler warning colors only the action that emitted it.
helper = Path("tree/helper.c")
original_helper = helper.read_text()
try:
    helper.write_text('#warning "status dot warning"\n' + original_helper)
    status, output, _ = run_terminal(command, build_env)
    assert status == 0
    assert re.search(re.escape(WARNING_DOT) + r" [^\r\n]*helper\.c", output)
    assert re.search(re.escape(GREEN_DOT) + r" [^\r\n]*main\.c", output)
    lines = render(output).splitlines()
    label = next(index for index, line in enumerate(lines)
                 if line.startswith(f"{DOT} ") and line.endswith("helper.c"))
    assert "status dot warning" in lines[label + 1], lines
finally:
    helper.write_text(original_helper)

# Any displayed output warns on success, regardless of its wording or stream.
for text, stdout in (
    ("helper.c:1:1: WARNING: output warning", True),
    ("warning: first diagnostic\nerror: second diagnostic", False),
    ("\x1b[1;35mwarning\x1b[0m: colored diagnostic", False),
    ("helper.c:25:07: (style) space required [-gnatyc]", False),
    ("unstructured output", True),
    ("tool: ordinary status output", False),
    ("tool: not_a_warning: ordinary output", False),
    ('warning: the text "error:" is part of this warning', False),
):
    diagnostic_env = dict(build_env, DIAGNOSTIC_CC=text,
                          DIAGNOSTIC_STDOUT="1" if stdout else "")
    status, output, _ = run_terminal(command, diagnostic_env)
    assert status == 0
    assert re.search(re.escape(WARNING_DOT) + r" [^\r\n]*helper\.c", output)
    assert re.search(re.escape(GREEN_DOT) + r" [^\r\n]*main\.c", output)
    lines = render(output).splitlines()
    label = next(index for index, line in enumerate(lines)
                 if line.startswith(f"{DOT} ") and line.endswith("helper.c"))
    diagnostic = render(text).splitlines()
    assert lines[label + 1:label + 1 + len(diagnostic)] == diagnostic, lines

# Real GNAT style diagnostics also follow their warning-colored action label.
style = Path("style")
style.mkdir()
(style / "main.gpr").write_text(
    'project Main is\n'
    '   for Object_Dir use "obj";\n'
    '   for Main use ("style_main.adb");\n'
    '   package Compiler is\n'
    '      for Default_Switches ("Ada") use ("-gnatyc");\n'
    '   end Compiler;\n'
    'end Main;\n')
(style / "style_main.adb").write_text(
    "procedure Style_Main is\nbegin\n   null;\nend Style_Main;\n"
    "--missing space\n")
style_command = [GPRBUILD, "-Pstyle/main.gpr", "-p", "-f", "-j2"]
status, output, _ = run_terminal(style_command)
assert status == 0, output
assert re.search(re.escape(WARNING_DOT) + r" [^\r\n]*style_main\.adb", output)
lines = render(output).splitlines()
label = next(index for index, line in enumerate(lines)
             if line.startswith(f"{DOT} ") and line.endswith("style_main.adb"))
assert "(style)" in lines[label + 1], lines
for options in (["-q"], ["--no-progress-bar"], ["-v"]):
    status, output, _ = run_terminal(style_command + options)
    assert status == 0 and render(output).count("(style)") == 1
    if options == ["-q"]:
        assert DOT not in output
    else:
        plain(output)

# Plain output keeps ordinary action messages and disables all indicators.
for options in (["--no-progress-bar"],
                ["--no-progress-bar", "--no-progress-bar"]):
    status, output, _ = run_terminal(command + options, build_env)
    assert status == 0
    plain(output)
    assert "main.c" in output and "helper.c" in output

# Builder'Switches can disable indicators without a command-line switch.
project = Path("tree/main.gpr")
original_project = project.read_text()
try:
    project.write_text(original_project.replace(
        '("-j1")', '("-j1", "--no-progress-bar")'))
    status, output, _ = run_terminal(command, build_env)
    assert status == 0, output
    plain(output)
    assert "main.c" in output and "helper.c" in output
    status, output, _ = run_terminal(command + ["-q"], build_env)
    assert status == 0 and output == ""
finally:
    project.write_text(original_project)

# Quiet mode shows only the bar unless progress indicators are disabled.
status, output, _ = run_terminal(command + ["-q"], build_env)
assert status == 0 and progress_labels(output), output
assert not any(frame in output for frame in FRAMES)
assert "main.c" not in output and "helper.c" not in output
assert render(output) == ""
for options in (["-q", "--no-progress-bar"], ["--no-progress-bar", "-q"]):
    status, output, _ = run_terminal(command + options, build_env)
    assert status == 0 and output == ""

# Redirected output stays plain, including in verbose mode.
pipe = subprocess.run(command + ["-q"], env=build_env,
                      capture_output=True, check=True)
assert pipe.stdout == b""
pipe = subprocess.run(command + ["-v"], env=build_env,
                      capture_output=True, check=True)
plain(pipe.stdout.decode())
assert "slow-cc" in pipe.stdout.decode()

# Verbose output has no indicators, independently of --no-progress-bar.
for options in (["-v"], ["-v", "--no-progress-bar"]):
    status, output, _ = run_terminal(command + options, build_env)
    assert status == 0
    plain(output)
    assert not progress_labels(output)
    assert "slow-cc" in output
    assert "main.c" in output and "helper.c" in output

for value in ("auto", "plain", "invalid"):
    invalid = subprocess.run([GPRBUILD, f"--no-progress-bar={value}"], env=ENV,
                             capture_output=True)
    assert invalid.returncode != 0
    assert b"unexpected parameter" in invalid.stderr

# The replaced switch is no longer accepted.
for value in ("auto", "plain"):
    invalid = subprocess.run([GPRBUILD, f"--console={value}"], env=ENV,
                             capture_output=True)
    assert invalid.returncode != 0

for options in ([], ["-v"]):
    status, output, _ = run_terminal(command + options,
                                     dict(build_env, FAIL_CC="1"))
    assert status != 0
    assert render(output).count("sentinel failure") == 1
    assert not any(frame in render(output) for frame in FRAMES)
    assert not re.search(r"\d+/\d+", render(output))
    if options:
        plain(output)
    else:
        assert re.search(re.escape(RED_DOT) + r" [^\r\n]*helper\.c", output)
        lines = render(output).splitlines()
        label = next(index for index, line in enumerate(lines)
                     if line.startswith(f"{DOT} ") and line.endswith("helper.c"))
        assert lines[label + 1] == "sentinel failure", lines

print("OK")
