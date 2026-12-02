#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Train the zstd dictionaries of the protobuf capture format from Infer's own test captures.

Usage, from the root of a checkout where infer is built:

    infer/src/captureproto/dict/train.py           # rewrite the dictionaries here
    infer/src/captureproto/dict/train.py --check   # fail unless retraining reproduces them

It runs the test suites in SUITES (the test configuration captures in protobuf), takes every value
stored in their captures, decompresses it with the dictionary its frame names, and trains one
dictionary per column with the zstd command-line tool. Training is deterministic: the same suites,
schema and zstd version give byte-identical dictionaries (README.md records the version).

A dictionary that has shipped is never changed in place: rows compressed with it name its id. A
retrained dictionary gets a new id (DICTIONARIES below and CaptureFormat.dictionaries), and the
schema major version changes if the old ones are dropped.
"""

import argparse
import filecmp
import os
import shutil
import sqlite3
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, "..", "..", "..", ".."))
TESTS = os.path.join(ROOT, "infer", "tests")

SUITES = [
    "codetoanalyze/c/pulse",
    "codetoanalyze/cpp/pulse",
    "codetoanalyze/java/pulse",
]

# id -> (file name, the stored values it is trained on: (table, column) or "global tenv")
DICTIONARIES = {
    1: ("1-attributes.zdict", [("procedures", "proc_attributes")]),
    2: ("2-cfg.zdict", [("procedures", "cfg")]),
    3: ("3-procnames.zdict", [("procedures", "callees"), ("source_files", "procedure_names")]),
    4: ("4-tenv.zdict", [("source_files", "type_environment"), "global tenv"]),
}

MAX_DICT = 112640  # the zstd default
MAGIC = b"\x00IPB"
HEADER = len(MAGIC) + 1 + 2 + 1  # magic, schema major, schema minor (2 bytes), payload kind


def frame_content_size(frame):
    """the decompressed size a zstd frame records in its header (RFC 8878, 3.1.1.1)"""
    if frame[:4] != b"\x28\xb5\x2f\xfd":
        sys.exit("train.py: a stored value is not a zstd frame")
    fhd = frame[4]
    single_segment = (fhd >> 5) & 1
    fcs_flag = fhd >> 6
    pos = 5 + (0 if single_segment else 1) + [0, 1, 2, 4][fhd & 3]
    size = [1 if single_segment else 0, 2, 4, 8][fcs_flag]
    if size == 0:
        sys.exit("train.py: a stored zstd frame does not record its size")
    value = int.from_bytes(frame[pos : pos + size], "little")
    return value + 256 if size == 2 else value


def stored_values(results_dir, source):
    if source == "global tenv":
        path = os.path.join(results_dir, ".global.tenv")
        if os.path.exists(path):
            with open(path, "rb") as f:
                yield f.read()
        return
    table, column = source
    db = sqlite3.connect(os.path.join(results_dir, "capture.db"))
    for (value,) in db.execute(f"SELECT {column} FROM {table} WHERE typeof({column}) = 'blob'"):
        yield bytes(value)
    db.close()


def frame_dictionary(frame):
    """the dictionary id a zstd frame header names (RFC 8878, 3.1.1.1), 0 for none"""
    fhd = frame[4]
    size = [0, 1, 2, 4][fhd & 3]
    pos = 5 + (0 if (fhd >> 5) & 1 else 1)
    return int.from_bytes(frame[pos : pos + size], "little")


def payloads(dict_id, frames):
    """decompress [frames], all compressed with dictionary [dict_id] (0: none), in one zstd run,
    then split them"""
    with tempfile.NamedTemporaryFile() as f:
        f.write(b"".join(frames))
        f.flush()
        use_dict = ["-D", os.path.join(HERE, DICTIONARIES[dict_id][0])] if dict_id else []
        out = subprocess.run(
            ["zstd", "-d", "-q", "-c", *use_dict, f.name], check=True, stdout=subprocess.PIPE
        ).stdout
    pos = 0
    for frame in frames:
        n = frame_content_size(frame)
        yield out[pos : pos + n]
        pos += n
    if pos != len(out):
        sys.exit("train.py: the decompressed values do not add up")


def capture_suites():
    for suite in SUITES:
        d = os.path.join(TESTS, suite)
        subprocess.run(["make", "-s", "-C", d, "clean"], check=True)
        subprocess.run(["make", "-s", "-C", d, "analyze"], check=True)
        yield os.path.join(d, "infer-out")


def train(out_dir, work):
    collected = {i: [] for i in DICTIONARIES}
    for results_dir in capture_suites():
        for dict_id, (_, sources) in DICTIONARIES.items():
            by_dictionary = {}
            for source in sources:
                for value in stored_values(results_dir, source):
                    if value[:4] != MAGIC:
                        sys.exit(f"train.py: a value in {results_dir} is not protobuf")
                    frame = value[HEADER:]
                    by_dictionary.setdefault(frame_dictionary(frame), []).append(frame)
            for i, fs in sorted(by_dictionary.items()):
                collected[dict_id].extend(payloads(i, fs))
    samples = {}
    for dict_id, payload_list in collected.items():
        # in a fixed order: the order rows are stored in depends on the capture's parallelism, and
        # the trained dictionary depends on the order of its samples
        d = os.path.join(work, str(dict_id))
        os.makedirs(d, exist_ok=True)
        for n, payload in enumerate(sorted(payload_list)):
            with open(os.path.join(d, "%08d" % n), "wb") as f:
                f.write(payload)
        samples[dict_id] = len(payload_list)
    for dict_id, (name, _) in DICTIONARIES.items():
        subprocess.run(
            ["zstd", "--train", "-q", "-T1", "-r", os.path.join(work, str(dict_id)),
             f"--maxdict={MAX_DICT}", f"--dictID={dict_id}", "-o", os.path.join(out_dir, name)],
            check=True,
        )
        print(f"{name}: {samples[dict_id]} samples")


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--check", action="store_true", help="retrain and compare, change nothing")
    args = ap.parse_args()
    with tempfile.TemporaryDirectory() as work:
        out_dir = os.path.join(work, "out") if args.check else HERE
        os.makedirs(out_dir, exist_ok=True)
        if args.check:
            train(out_dir, os.path.join(work, "samples"))
            differ = [n for n, _ in DICTIONARIES.values()
                      if not filecmp.cmp(os.path.join(out_dir, n), os.path.join(HERE, n), shallow=False)]
            if differ:
                sys.exit(f"train.py: retraining changes {', '.join(differ)}")
            print("the dictionaries are reproducible")
        else:
            # train from the current dictionaries' payloads into a scratch copy, then replace
            scratch = os.path.join(work, "new")
            os.makedirs(scratch)
            train(scratch, os.path.join(work, "samples"))
            for n, _ in DICTIONARIES.values():
                shutil.copyfile(os.path.join(scratch, n), os.path.join(HERE, n))


if __name__ == "__main__":
    main()
