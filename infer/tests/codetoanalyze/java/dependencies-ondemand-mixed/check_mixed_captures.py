#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Check captures that hold a class both as part of the program and as a dependency.

Library.java is captured from source as a program. Caller.java is captured with --dependencies,
which captures Library again, from its class file, together with Helper, which is only ever a
dependency. Since the program defines Library, its class file must be analysed and reported as
without the dependency capture, however the captures are combined:

- in both orders: captured one after the other into one results directory, the second merged
  into the first, and both merged into an empty one;
- the dependency capture made against a rebuilt Library and merged into the results of the
  program captured with the earlier version, where turnsBad() and turnsOk() swap bodies: the
  callers see the rebuilt bodies;
- reactive: the program analysed, then Caller captured and analysed with --reactive;
- incremental: the dependency captured first, Library promoted to the program, then the
  dependency recaptured, also after a change to Library.ownBad(), with --incremental-analysis,
  and a last analysis without it; checked after the last incremental analysis and after the last
  analysis.

Each must report the procedures the control reports, the control being the dependency capture
merged into the program's results, which the test prints. In each, Helper.nothing(), which the
program calls, has a summary and Helper.unused(), which nothing calls, has none. A last capture
of Caller's class files (--generated-classes) checks that the classes generated for its lambda
are part of the program.
"""

import argparse
import json
import shlex
import shutil
import sqlite3
import subprocess
import sys
from pathlib import Path

OWN_BAD = ("lib.Library.ownBad():int", "NULLPTR_DEREFERENCE")


def run(cmd):
    result = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode != 0:
        sys.stdout.write(result.stdout)
        raise SystemExit(f"command failed ({result.returncode}): {' '.join(cmd)}")


class Captures:
    def __init__(self, args):
        self.infer = args.infer
        self.javac = args.javac
        self.options = shlex.split(args.infer_options)
        self.build = Path(args.build).resolve()
        self.count = 0

    def classes_dir(self):
        self.count += 1
        out = self.build / f"classes-{self.count}"
        out.mkdir(parents=True)
        return str(out)

    def compile(self, sources, classpath=None):
        """javac outside Infer; returns the class directory"""
        out = self.classes_dir()
        run([self.javac, "-g", *(["-cp", str(classpath)] if classpath else []), "-d", out,
             *sources])
        return out

    def program(self, results_dir, source="Library.java", extra=()):
        run([self.infer, "capture", *extra, "--results-dir", str(results_dir), *self.options,
             "--", self.javac, "-g", "-d", self.classes_dir(), source])

    def dependency(self, results_dir, library, extra=()):
        run([self.infer, "capture", *extra, "--results-dir", str(results_dir), *self.options,
             "--dependencies", "--", self.javac, "-g", "-cp", str(library), "-d",
             self.classes_dir(), "Caller.java"])

    def merge(self, results_dir, sources, extra=()):
        merges = [arg for source in sources for arg in ("--merge-capture", str(source.resolve()))]
        run([self.infer, "capture", *extra, "--results-dir", str(results_dir), *self.options,
             *merges])

    def analyze(self, results_dir, extra=()):
        run([self.infer, "analyze", *extra, "--results-dir", str(results_dir), *self.options])


def as_text(value):
    return value.decode() if isinstance(value, bytes) else value


def source_files(results_dir):
    db = sqlite3.connect(str(results_dir / "capture.db"))
    try:
        return {as_text(name): flag for name, flag in
                db.execute("SELECT source_file, is_dependency FROM source_files")}
    finally:
        db.close()


def summarised(results_dir):
    db = sqlite3.connect(str(results_dir / "results.db"))
    try:
        return [as_text(uid) for (uid,) in db.execute("SELECT proc_uid FROM specs")]
    finally:
        db.close()


def reported(results_dir):
    with open(results_dir / "report.json") as report:
        return sorted({(issue["procedure"], issue["bug_type"]) for issue in json.load(report)})


def check(name, results_dir, expected_report, expected_files):
    errors = []
    files = source_files(results_dir)
    for part, flag in expected_files:
        found = {file: f for file, f in files.items() if part in file}
        if not found or any(f != flag for f in found.values()):
            errors.append(f"source files {part}: expected is_dependency={flag}, found {found}")
    specs = summarised(results_dir)
    if not any("Helper.nothing" in uid for uid in specs):
        errors.append("no summary of Helper.nothing(), which the program calls")
    if any("Helper.unused" in uid for uid in specs):
        errors.append("a summary of Helper.unused(), which nothing calls")
    report = reported(results_dir)
    if expected_report is not None and report != expected_report:
        errors.append(f"report {report}, expected {expected_report}")
    for error in errors:
        print(f"{name}: {error}")
    return report, not errors


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--infer", required=True)
    parser.add_argument("--javac", required=True)
    parser.add_argument("--infer-options", default="")
    parser.add_argument("--build", required=True)
    parser.add_argument("--control", required=True, type=Path)
    args = parser.parse_args()
    captures = Captures(args)
    shutil.rmtree(captures.build, ignore_errors=True)
    captures.build.mkdir(parents=True)
    library = captures.compile(["Library.java", "Helper.java"])
    changed_source = captures.build / "changed" / "Library.java"
    changed_source.parent.mkdir()
    text = Path("Library.java").read_text()
    changed_source.write_text(text.replace("return ref.hashCode();", "return ref.hashCode() + 1;"))
    changed_library = captures.compile([str(changed_source), "Helper.java"])
    # the version the program was first captured with: the bodies of turnsBad() and turnsOk()
    # swapped
    old_source = captures.build / "old" / "Library.java"
    old_source.parent.mkdir()
    bad, ok = "turnsBad() {\n    return null;", "turnsOk() {\n    return new Object();"
    if bad not in text or ok not in text:
        raise SystemExit("Library.java: turnsBad() or turnsOk() not found")
    old_source.write_text(
        text.replace(bad, "turnsBad() {\n    return new Object();").replace(
            ok, "turnsOk() {\n    return null;"))
    changed_files = captures.build / "changed-files.txt"
    changed_files.write_text("Caller.java\nLibrary.java\n")
    incremental_options = ["--incremental-analysis", "--changed-files-index", str(changed_files)]
    program_only = captures.build / "program"
    dependency_only = captures.build / "dependency"
    captures.program(program_only)
    captures.dependency(dependency_only, library)

    def recapture_program_first(out):
        captures.program(out)
        captures.dependency(out, library, extra=["--continue"])

    def recapture_dependency_first(out):
        captures.dependency(out, library)
        captures.program(out, extra=["--continue"])

    def merge_into_program(out):
        captures.program(out)
        captures.merge(out, [dependency_only], extra=["--continue"])

    def merge_into_dependency(out):
        captures.dependency(out, library)
        captures.merge(out, [program_only], extra=["--continue"])

    def merge_program_then_dependency(out):
        captures.merge(out, [program_only, dependency_only])

    def merge_dependency_then_program(out):
        captures.merge(out, [dependency_only, program_only])

    def merge_rebuilt_into_program(out):
        captures.program(out, source=str(old_source))
        captures.merge(out, [dependency_only], extra=["--continue"])

    def reactive(out):
        captures.program(out)
        captures.analyze(out)
        captures.dependency(out, library, extra=["--reactive"])

    def incremental(out):
        captures.dependency(out, library)
        captures.program(out, extra=["--continue"])
        captures.analyze(out)
        captures.dependency(out, library, extra=incremental_options)
        captures.analyze(out, extra=incremental_options)
        captures.dependency(out, changed_library, extra=incremental_options)
        captures.analyze(out, extra=incremental_options)
        # the report of the incremental analysis itself, before the last analysis replaces it
        _, passed = check("incremental, after the incremental analysis", out, state["expected"],
                          sources)
        state["ok"] = state["ok"] and passed

    def generated(out):
        caller_classes = captures.compile(["Caller.java"], classpath=library)
        run([captures.infer, "capture", "--results-dir", str(out), *captures.options,
             "--dependencies", "--generated-classes", caller_classes, "--classpath", library])

    sources = [("Library.java", 0), ("Caller.java", 0), ("/lib/Helper.class", 1)]
    classes = [("/app/Caller.class", 0), ("$Lambda$", 0), ("/lib/Library.class", 1),
               ("/lib/Helper.class", 1)]
    # name, results directory, combination, options of its last analysis, expected source files
    combinations = [
        ("merge into program", args.control, merge_into_program, [], sources),
        ("merge into dependency", "merge-into-dependency", merge_into_dependency, [], sources),
        ("recapture program first", "recapture-program", recapture_program_first, [], sources),
        ("recapture dependency first", "recapture-dependency", recapture_dependency_first, [],
         sources),
        ("merge program then dependency", "merge-program-dependency",
         merge_program_then_dependency, [], sources),
        ("merge dependency then program", "merge-dependency-program",
         merge_dependency_then_program, [], sources),
        ("merge rebuilt dependency into program", "merge-rebuilt", merge_rebuilt_into_program, [],
         sources),
        ("reactive", "reactive", reactive, ["--reactive"], sources),
        ("incremental", "incremental", incremental, [], sources),
        ("generated classes", "generated", generated, [], classes),
    ]
    state = {"expected": None, "ok": True}
    for name, out, combine, analyze_options, expected_files in combinations:
        out = out if isinstance(out, Path) else captures.build / out
        shutil.rmtree(out, ignore_errors=True)
        combine(out)
        captures.analyze(out, extra=analyze_options)
        expected = state["expected"]
        if expected is not None and combine is generated:
            # Library is not part of the program there
            expected = [issue for issue in expected if issue != OWN_BAD]
        report, passed = check(name, out, expected, expected_files)
        if state["expected"] is None:
            state["expected"] = report
            if OWN_BAD not in report:
                print(f"{name}: Library.ownBad() is not reported")
                passed = False
        state["ok"] = state["ok"] and passed
    return 0 if state["ok"] else 1


if __name__ == "__main__":
    sys.exit(main())
