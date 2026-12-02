# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Checks that the tests check the capture codec on every value they capture.

1. Every configuration file of the test tree sets "capture-check-codec": true. Infer reads only the
   nearest .inferconfig, so a file that does not would silently turn the check off for its tests.
2. The capture made with the test configuration ran the check (infer-out/stats records it) and
   stores only protobuf.

Usage: check_test_config.py INFER RESULTS_DIR TESTS_DIR
"""

import json
import sqlite3
import sys
from pathlib import Path

infer, results, tests = sys.argv[1], Path(sys.argv[2]), Path(sys.argv[3])
failures = []


def protobuf_census(results_dir):
    """(BLOB values, of which with the protobuf header) over the capture database and the procedures
    of the analysis database"""
    total = protobuf = 0
    for db_name, queries in (("capture.db", ("SELECT proc_attributes, cfg, callees FROM procedures",
                                            "SELECT type_environment, integer_type_widths, procedure_names FROM source_files")),
                             ("results.db", ("SELECT proc_attributes, cfg, callees FROM procedures",))):
        db = sqlite3.connect(f"{results_dir}/{db_name}")
        for q in queries:
            for row in db.execute(q):
                for v in row:
                    if isinstance(v, bytes):
                        total += 1
                        protobuf += v[:4] == b"\0IPB"
        db.close()
    return total, protobuf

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

total, protobuf = protobuf_census(results)
print(f"{total} stored values, {protobuf} protobuf")
if total == 0 or protobuf != total:
    failures.append(f"not every stored value is protobuf: {protobuf} of {total}")
for f in failures:
    print("FAIL " + f)
sys.exit(1 if failures else 0)
