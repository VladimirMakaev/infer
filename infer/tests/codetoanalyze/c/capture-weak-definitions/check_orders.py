#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check that the issues do not depend on the order in which the definitions are captured.

usage: check_orders.py --infer INFER --reference DIR --out DIR SOURCE... -- INFER_OPTION...

The reference is the results directory of SOURCE... captured and analyzed in the order given.
This captures them again in the reverse order, and also captures each file on its own and merges
the captures (--merge-capture) in the order given and in the reverse order, which stores the
procedures through the merge rather than one file at a time. Each of the three must report exactly
the issues of the reference.
"""

import argparse
import difflib
import shutil
import subprocess
import sys
from pathlib import Path


def run(cmd):
    cmd = [str(word) for word in cmd]
    result = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode != 0:
        print(f"{' '.join(cmd)} exited {result.returncode}", file=sys.stderr)
        print(result.stdout, file=sys.stderr)
        sys.exit(1)


def issues(infer, results_dir):
    out = results_dir / "issues.exp.orders"
    run([infer, "report", "-q", "--results-dir", results_dir, "--issues-tests", out])
    return out.read_text().splitlines(keepends=True)


def fresh(path):
    if path.exists():
        shutil.rmtree(path)
    return path


def main():
    argv = sys.argv[1:]
    infer_options = []
    if "--" in argv:
        split = argv.index("--")
        argv, infer_options = argv[:split], argv[split + 1 :]
    parser = argparse.ArgumentParser()
    parser.add_argument("--infer", required=True, type=Path)
    parser.add_argument("--reference", required=True, type=Path)
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument("sources", nargs="+")
    args = parser.parse_args(argv)

    reference = issues(args.infer, args.reference)
    if not reference:
        print(f"{args.reference}: the reference reports no issue", file=sys.stderr)
        return 1
    args.out.mkdir(parents=True, exist_ok=True)
    arms = []

    reverse = fresh(args.out / "reverse")
    run(
        [args.infer, "--results-dir", reverse, *infer_options, "--"]
        + ["clang", "-c", *reversed(args.sources)]
    )
    arms.append(("captured in the reverse order", reverse))

    captures = []
    for source in args.sources:
        capture = fresh(args.out / ("capture-" + Path(source).stem))
        run(
            [args.infer, "capture", "--results-dir", capture, *infer_options, "--"]
            + ["clang", "-c", source]
        )
        captures.append(capture.resolve())
    for name, order in (("given", captures), ("reverse", captures[::-1])):
        merged = fresh(args.out / ("merged-" + name))
        merge_options = [word for capture in order for word in ("--merge-capture", capture)]
        run([args.infer, "capture", "--results-dir", merged, *infer_options, *merge_options])
        run([args.infer, "analyze", "--results-dir", merged, *infer_options])
        arms.append((f"captured file by file and merged in the {name} order", merged))

    failed = False
    for name, results_dir in arms:
        found = issues(args.infer, results_dir)
        if found == reference:
            print(f"{name}: the {len(found)} issues of the reference")
        else:
            failed = True
            print(f"{name}: not the issues of the reference", file=sys.stderr)
            sys.stderr.writelines(difflib.unified_diff(reference, found, "reference", name))
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
