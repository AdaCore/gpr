#!/usr/bin/env python3
"""Report a live compilation and hold its slot until the observer releases it."""

import os
from pathlib import Path
import subprocess
import sys
import time


sources = [Path(arg) for arg in sys.argv[1:] if arg.endswith(".c")]
if not sources:
    os.execv(os.environ["SLOT_CC"], ["gcc", *sys.argv[1:]])

events = Path(os.environ["SLOT_EVENTS"])
name = sources[0].stem
(events / (name + ".started")).touch(exist_ok=False)
deadline = time.monotonic() + 120
while not (events / "release").exists():
    if time.monotonic() >= deadline:
        sys.exit("Observer did not release the compiler")
    time.sleep(0.01)

result = subprocess.call([os.environ["SLOT_CC"], *sys.argv[1:]])
(events / (name + ".finished")).touch(exist_ok=False)
sys.exit(result)
