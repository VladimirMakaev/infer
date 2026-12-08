#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""indexed_callees.py RESULTS_DIR NEEDLE: the callees that RacerD's caller table in RESULTS_DIR
holds a row for, one unique id per line, sorted, keeping only the ids that contain NEEDLE."""

import sqlite3
import sys

results_dir, needle = sys.argv[1], sys.argv[2]
db = sqlite3.connect(results_dir + "/results.db")
for (uid,) in sorted(db.execute("SELECT callee_uid FROM callers")):
    if needle in uid:
        print(uid)
db.close()
