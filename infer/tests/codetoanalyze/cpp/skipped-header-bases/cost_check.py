# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Capture cost of a base whose own methods name the records derived from it.

cost_visitor.cpp and cost_control.cpp include the same skipped header of 2048 records and a record
Visitor with one method per record; in cost_visitor.cpp the records derive from Visitor, in
cost_control.cpp from an empty record. Fails when capturing cost_visitor.cpp takes more than RATIO
times the CPU time or the peak resident memory of capturing cost_control.cpp."""

import argparse
import os
import shutil
import subprocess
import sys

RATIO = 2.0
HERE = os.path.dirname(os.path.abspath(__file__))


def capture(infer, out, source):
    results = os.path.join(out, os.path.splitext(source)[0])
    cmd = [infer, "capture", "--results-dir", results, "--project-root", ".",
           "--skip-translation-headers", "lib/", "--", "clang", "-x", "c++", "-std=c++17", "-c",
           source]
    with open(results + ".log", "w") as log:
        proc = subprocess.Popen(cmd, cwd=HERE, stdout=log, stderr=subprocess.STDOUT)
        _, status, usage = os.wait4(proc.pid, 0)
    code = os.waitstatus_to_exitcode(status)
    if code != 0:
        sys.exit("capture of %s failed (exit code %d), see %s.log" % (source, code, results))
    # ru_maxrss: the peak of the capture's largest process, in KiB on Linux
    return usage.ru_utime + usage.ru_stime, usage.ru_maxrss / 1024.0


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--infer", required=True)
    parser.add_argument("--out", required=True)
    args = parser.parse_args()
    infer = os.path.abspath(args.infer)
    out = os.path.abspath(args.out)
    shutil.rmtree(out, ignore_errors=True)
    os.makedirs(out)
    control = capture(infer, out, "cost_control.cpp")
    visitor = capture(infer, out, "cost_visitor.cpp")
    summary = "visitor %.2f s, %.0f MiB; control %.2f s, %.0f MiB" % (visitor + control)
    with open(os.path.join(out, "cost.txt"), "w") as f:
        f.write(summary + "\n")
    if visitor[0] > RATIO * control[0] or visitor[1] > RATIO * control[1]:
        sys.exit("capture cost above %gx the control's: %s" % (RATIO, summary))


if __name__ == "__main__":
    main()
