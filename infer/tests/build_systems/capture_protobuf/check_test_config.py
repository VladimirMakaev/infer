# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Checks that the tests check the capture codec on every value they capture.

1. Every configuration file of the test tree sets "capture-check-codec": true. Infer reads only the
   nearest .inferconfig, so a file that does not would silently turn the check off for its tests.
2. The capture made with the test configuration ran the check (infer-out/stats records it), stores
   only protobuf, and every value survives the round trip (infer debug --capture-roundtrip).

Usage: check_test_config.py INFER RESULTS_DIR TESTS_DIR
"""

import json
import re
import subprocess
import sys
from pathlib import Path

infer, results, tests = sys.argv[1], Path(sys.argv[2]), Path(sys.argv[3])
failures = []
# .inferconfig files, and the infer.conf files tests pass with INFERCONFIG or --inferconfig-path
configs = sorted(tests.rglob(".inferconfig")) + sorted(tests.rglob("infer.conf"))
for path in configs:
    try:
        config = json.loads(path.read_text())
    except ValueError:
        continue  # not an Infer configuration
    if config.get("capture-check-codec") is not True:
        failures.append(f'{path}: needs "capture-check-codec": true')
print(f"{len(configs)} configuration files")

stats = [line for p in sorted((results / "stats").glob("*.jsonl")) for line in p.read_text().splitlines()]
ran = sum('"count.capture_check_codec"' in line for line in stats)
print(f"{ran} capture processes ran the codec check")
if ran == 0:
    failures.append("no capture process ran --capture-check-codec")

out = subprocess.run([infer, "debug", "--results-dir", str(results), "--capture-roundtrip"],
                     stdout=subprocess.PIPE, stderr=subprocess.STDOUT).stdout.decode(errors="replace")
m = re.search(r"CAPTURE ROUNDTRIP: (\d+) values checked, (\d+) stored in protobuf, \d+ procedures with caches, (\d+) failures", out)
if not m:
    failures.append(f"no round-trip summary: {out}")
else:
    values, protobuf, roundtrip_failures = map(int, m.groups())
    print(m.group(0))
    if values == 0 or protobuf != values or roundtrip_failures != 0:
        failures.append(f"not every captured value is protobuf and round-trips: {m.group(0)}")
for f in failures:
    print("FAIL " + f)
sys.exit(1 if failures else 0)
