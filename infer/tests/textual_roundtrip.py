# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Textual round trip of a test suite: native capture -> Textual -> capture again.

usage:
  textual_roundtrip.py run --infer INFER_BIN --suite NAME --expected LIST [--identical IDENTICAL]
      --native-dir DIR --native-status CODE [--native-log FILE] --export-dir DIR --out DIR
      --issues-exp FILE --issues-test FILE
      --infer-options OPTION... --report-options OPTION...    (these two groups last)
  textual_roundtrip.py check-list LIST SUITES
  textual_roundtrip.py check-identical IDENTICAL SUITES [--base-rev REVISION]
  textual_roundtrip.py self-test

`run` checks one suite. The native arm, the suite's own infer command with --store-textual, has
already run into --native-dir (exit code --native-status). Then:
  1. `infer debug --export-textual` writes one .sil file per source file of the native capture;
  2. `infer --capture-textual --keep-going` captures every exported file again, with the suite's
     own options (--infer-options), and analyzes them into --out; a file that is rejected is
     counted below, and the other files are still analyzed;
  3. `infer report` writes the round trip's issues (--report-options) to --issues-test, which must
     be the same as the suite's own --issues-exp;
  4. every procedure's summary in --out must equal the native one: same procedures (keyed by their
     unique id), and for each, the same issue log, dependencies and payload of every checker.
The suite passes when all exported files are captured, the issues are the same and every
summary is identical.

Summaries are compared as they are stored, one row per procedure in results.db (table `specs`).
Two stored values are equal when their bytes are equal or, failing that, when they are the same
OCaml value: Marshal's output depends on which equal sub-values happened to share memory, so the
values are compared with sharing expanded. Nothing else is ignored.

LIST is the expected-failure list: suites known to fail the round trip, one per line,
`<suite> <reason>`, the reason naming the Textual bug. Blank lines and `#` comments are ignored.
The list may only shrink:
- a suite that fails and is not listed fails the test;
- a listed suite that passes fails the test, so that its entry gets removed;
- `check-list` fails on entries that name no round-trip suite that runs (stale entries).

IDENTICAL is the list of procedures whose round trip is known to be exact, one per line,
`<suite> <procedure unique id>`. It holds even in a suite that is an expected failure, and it may
only grow:
- `run` fails when a listed procedure of the suite is missing on either side, when its summary
  differs in any column, or when its issues differ: the full report.json records whose
  `procedure` is the listed one, native and round trip, must be the same;
- `check-identical` fails on entries that name no round-trip suite that runs, on duplicate
  entries and, given --base-rev (the git revision the change is based on), on any entry of the
  list at that revision that is no longer listed.
"""

import collections
import hashlib
import json
import os
import re
import shutil
import sqlite3
import struct
import subprocess
import sys
import tempfile

# results.db columns of a summary (backend/Summary.ml, backend/Payloads.ml): the issue log and
# location, the dependencies, then one Marshal blob per checker payload
SUMMARY_COLUMNS = ["report_summary", "summary_metadata", "AnnotMap", "BufferOverrunAnalysis",
                   "BufferOverrunChecker", "ConfigImpactAnalysis", "Cost", "DisjunctiveDemo",
                   "StaticConstructorStallChecker", "LabResourceLeaks", "LithoRequiredProps",
                   "Pulse", "Purity", "RacerD", "ScopeLeakage", "SIOF", "Lineage", "LineageShape",
                   "Starvation"]


# ---------------------------------------------------------------------------------------------
# OCaml Marshal values, compared with sharing expanded
# ---------------------------------------------------------------------------------------------

class Undecodable(Exception):
    pass


def _h(*parts):
    h = hashlib.blake2b(digest_size=16)
    for p in parts:
        h.update(p)
    return h.digest()


def _custom_length(name, data, i):
    """Length of the serialized payload of a custom block (the ones a summary can contain)."""
    if name == "_j":
        return 8
    if name == "_i":
        return 4
    if name == "_n":
        return 1 + (4 if data[i] == 1 else 8)
    if name == "_z":  # zarith: sign byte, byte count, bytes
        return 5 + struct.unpack_from(">I", data, i + 1)[0]
    raise Undecodable(f"custom block {name}")


def marshal_digest(blob):
    """Digest of the value in an OCaml Marshal blob, the same for equal values however much
    sharing the blob has."""
    data = memoryview(blob)
    magic = struct.unpack_from(">I", data, 0)[0]
    if magic == 0x8495A6BE:
        pos, size = 20, struct.unpack_from(">I", data, 4)[0]
        objects = struct.unpack_from(">I", data, 8)[0]
    elif magic == 0x8495A6BF:
        pos, size = 32, struct.unpack_from(">Q", data, 8)[0]
        objects = struct.unpack_from(">Q", data, 16)[0]
    else:
        raise Undecodable(f"magic number {magic:x}")
    table = []  # shareable object -> digest, None while the block is being read
    stack = []  # blocks being read: [object index or -1, tag, size, children digests]
    result = None

    def emit(d):
        nonlocal result
        while True:
            if not stack:
                result = d
                return
            top = stack[-1]
            top[3].append(d)
            if len(top[3]) < top[2]:
                return
            stack.pop()
            d = _h(b"B", struct.pack(">IQ", top[1], top[2]), *top[3])
            if top[0] >= 0:
                table[top[0]] = d

    def block(tag, n):
        if n == 0:
            emit(_h(b"B", struct.pack(">IQ", tag, 0)))
        else:
            table.append(None)
            stack.append([len(table) - 1, tag, n, []])

    def shared_leaf(d):
        table.append(d)
        emit(d)

    while result is None:
        if pos >= len(data):
            raise Undecodable("truncated")
        code = data[pos]
        pos += 1
        if code >= 0x80:
            block(code & 0xF, (code >> 4) & 0x7)
        elif code >= 0x40:
            emit(_h(b"I", str(code & 0x3F).encode()))
        elif code >= 0x20:
            n = code & 0x1F
            shared_leaf(_h(b"S", bytes(data[pos:pos + n])))
            pos += n
        elif code <= 0x03:  # INT8, INT16, INT32, INT64
            fmt, n = [(">b", 1), (">h", 2), (">i", 4), (">q", 8)][code]
            emit(_h(b"I", str(struct.unpack_from(fmt, data, pos)[0]).encode()))
            pos += n
        elif code in (0x04, 0x05, 0x06, 0x14):  # SHARED8, SHARED16, SHARED32, SHARED64
            fmt, n = {4: (">B", 1), 5: (">H", 2), 6: (">I", 4), 0x14: (">Q", 8)}[code]
            index = len(table) - struct.unpack_from(fmt, data, pos)[0]
            pos += n
            d = table[index]
            if d is None:  # a cycle: refer to the enclosing block by its depth
                depth = next(k for k, e in enumerate(reversed(stack)) if e[0] == index)
                d = _h(b"C", str(depth).encode())
            emit(d)
        elif code in (0x08, 0x13):  # BLOCK32, BLOCK64
            fmt, n = (">I", 4) if code == 0x08 else (">Q", 8)
            header = struct.unpack_from(fmt, data, pos)[0]
            pos += n
            block(header & 0xFF, header >> 10)
        elif code in (0x09, 0x0A, 0x15):  # STRING8, STRING32, STRING64
            fmt, n = {9: (">B", 1), 0x0A: (">I", 4), 0x15: (">Q", 8)}[code]
            length = struct.unpack_from(fmt, data, pos)[0]
            pos += n
            shared_leaf(_h(b"S", bytes(data[pos:pos + length])))
            pos += length
        elif code in (0x0B, 0x0C):  # DOUBLE_BIG, DOUBLE_LITTLE
            raw = bytes(data[pos:pos + 8])
            pos += 8
            shared_leaf(_h(b"F", raw[::-1] if code == 0x0B else raw))
        elif code in (0x0D, 0x0E, 0x0F, 0x07, 0x16, 0x17):  # DOUBLE_ARRAY{8,32,64}_{BIG,LITTLE}
            fmt, n = {0x0D: (">B", 1), 0x0E: (">B", 1), 0x0F: (">I", 4), 0x07: (">I", 4),
                      0x16: (">Q", 8), 0x17: (">Q", 8)}[code]
            length = struct.unpack_from(fmt, data, pos)[0]
            pos += n
            raw = bytes(data[pos:pos + 8 * length])
            pos += 8 * length
            if code in (0x0D, 0x0F, 0x16):
                raw = b"".join(raw[k:k + 8][::-1] for k in range(0, len(raw), 8))
            shared_leaf(_h(b"D", raw))
        elif code == 0x10:  # CODEPOINTER: offset and code digest (both runs use the same binary)
            emit(_h(b"P", bytes(data[pos:pos + 20])))
            pos += 20
        elif code == 0x11:  # INFIXPOINTER: offset, then the closure
            stack.append([-1, 0xFFFF, 2, [_h(b"X", bytes(data[pos:pos + 4]))]])
            pos += 4
        elif code in (0x12, 0x18, 0x19):  # CUSTOM, CUSTOM_LEN, CUSTOM_FIXED
            end = bytes(data[pos:pos + 256]).index(0)
            name = bytes(data[pos:pos + end]).decode("latin-1")
            pos += end + 1
            if code == 0x18:
                pos += 12
            n = _custom_length(name, data, pos)
            shared_leaf(_h(b"U", name.encode(), bytes(data[pos:pos + n])))
            pos += n
        else:
            raise Undecodable(f"code {code:#x} at {pos - 1}")
    header_size = 20 if magic == 0x8495A6BE else 32
    if pos != len(data) or pos != header_size + size:
        raise Undecodable(f"read {pos} of {len(data)} bytes")
    if objects and len(table) != objects:  # No_sharing blobs record no objects
        raise Undecodable(f"{len(table)} objects, header says {objects}")
    return result


def same_value(a, b):
    if a == b:
        return True
    try:
        return marshal_digest(a) == marshal_digest(b)
    except (Undecodable, struct.error, IndexError, ValueError):
        return False


# ---------------------------------------------------------------------------------------------
# summaries
# ---------------------------------------------------------------------------------------------

def read_summaries(results_dir):
    """proc_uid -> {column: blob or None}; None if there is no results.db."""
    path = os.path.join(results_dir, "results.db")
    if not os.path.exists(path):
        return None
    db = sqlite3.connect(f"file:{path}?mode=ro", uri=True)
    try:
        columns = [r[1] for r in db.execute("PRAGMA table_info(specs)")]
        unknown = sorted(set(columns) - set(SUMMARY_COLUMNS) - {"proc_uid", "proc_name"})
        if unknown or not set(SUMMARY_COLUMNS) <= set(columns):
            sys.exit(f"{path}: unexpected summary columns {columns}; update SUMMARY_COLUMNS")
        rows = db.execute(f"SELECT proc_uid, {', '.join(SUMMARY_COLUMNS)} FROM specs")
        return {r[0]: dict(zip(SUMMARY_COLUMNS, r[1:])) for r in rows}
    finally:
        db.close()


def compare_summaries(native, roundtrip):
    """Counts of native procedures whose summary is identical / different / missing in the round
    trip, of procedures only in the round trip, and examples of each."""
    counts = collections.Counter()
    examples = collections.defaultdict(list)
    for uid in sorted(set(native) | set(roundtrip)):
        if uid not in roundtrip:
            kind = "native-only"
        elif uid not in native:
            kind = "round-trip-only"
        else:
            differing = differing_columns(native[uid], roundtrip[uid])
            kind = "identical" if not differing else "different"
            if differing:
                uid = f"{uid} ({', '.join(differing)})"
        counts[kind] += 1
        if kind != "identical" and len(examples[kind]) < 3:
            examples[kind].append(uid)
    return counts, examples


def differing_columns(native, roundtrip):
    return [c for c in SUMMARY_COLUMNS
            if not ((native[c] is None and roundtrip[c] is None)
                    or (native[c] is not None and roundtrip[c] is not None
                        and same_value(native[c], roundtrip[c])))]


def read_issues(results_dir):
    """procedure unique id -> multiset of its report.json records (as canonical JSON); None if
    there is no report.json."""
    path = os.path.join(results_dir, "report.json")
    if not os.path.exists(path):
        return None
    issues = collections.defaultdict(collections.Counter)
    for record in json.load(open(path)):
        issues[record.get("procedure")][json.dumps(record, sort_keys=True)] += 1
    return issues


def identical_regressions(procedures, native_dir, roundtrip_dir):
    """The listed procedures whose round trip is no longer exact, each with the reason."""
    if not procedures:
        return []
    native, roundtrip = read_summaries(native_dir) or {}, read_summaries(roundtrip_dir) or {}
    native_issues, roundtrip_issues = read_issues(native_dir), read_issues(roundtrip_dir)
    regressions = []
    for uid in procedures:
        if uid not in native:
            why = "no native summary"
        elif uid not in roundtrip:
            why = "no round-trip summary"
        elif differing_columns(native[uid], roundtrip[uid]):
            why = "summary differs: " + ", ".join(differing_columns(native[uid], roundtrip[uid]))
        elif native_issues is None or roundtrip_issues is None:
            why = "no report.json on the " + ("native" if native_issues is None else "round-trip") \
                + " side"
        elif native_issues.get(uid, collections.Counter()) != \
                roundtrip_issues.get(uid, collections.Counter()):
            n, r = native_issues.get(uid, collections.Counter()), \
                roundtrip_issues.get(uid, collections.Counter())
            why = "issues differ: {} native only, {} round trip only".format(
                sum((n - r).values()), sum((r - n).values()))
        else:
            continue
        regressions.append(f"{uid}: {why}")
    return regressions


# ---------------------------------------------------------------------------------------------
# one suite
# ---------------------------------------------------------------------------------------------

NATIVE_ERROR = re.compile(r"Internal Error|Uncaught|Fatal error|\berror:")


def read_list(path):
    entries = {}
    if not os.path.exists(path):
        return entries
    with open(path) as f:
        for lineno, line in enumerate(f, 1):
            line = line.strip()
            if not line or line.startswith("#"):
                continue
            name, _, reason = line.partition(" ")
            if not reason.strip():
                sys.exit(f"{path}:{lineno}: missing reason for {name}")
            if name in entries:
                sys.exit(f"{path}:{lineno}: {name} is listed twice")
            entries[name] = reason.strip()
    return entries


def read_identical(path):
    """(suite, procedure unique id) entries of the identical list, in order; exits on a malformed
    line. Duplicates are kept, for check-identical to report."""
    entries = []
    if not os.path.exists(path):
        return entries
    with open(path) as f:
        for lineno, line in enumerate(f, 1):
            line = line.strip()
            if not line or line.startswith("#"):
                continue
            suite, _, uid = line.partition(" ")
            if not uid.strip():
                sys.exit(f"{path}:{lineno}: missing procedure for {suite}")
            entries.append((suite, uid.strip()))
    return entries


def run(cmd, log):
    p = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    log.append(f"$ {' '.join(cmd)}\n{p.stdout}exit code {p.returncode}\n")
    return p.returncode, p.stdout


def roundtrip(a):
    """Run the round trip of one suite; return (failures, facts, log)."""
    failures, facts, log = [], [], []
    shutil.rmtree(a.export_dir, ignore_errors=True)
    shutil.rmtree(a.out, ignore_errors=True)
    native = read_summaries(a.native_dir)
    if a.native_status != 0 or native is None:
        if a.native_log and os.path.exists(a.native_log):
            lines = open(a.native_log, errors="replace").readlines()
            errors = [l for l in lines if NATIVE_ERROR.search(l)][:10]
            log.append(f"native arm, {a.native_log}, error lines:\n" + "".join(errors)
                       + "last lines:\n" + "".join(lines[-20:]))
        return [f"native capture with --store-textual failed (exit code {a.native_status})"], \
            facts, log
    rc, _ = run([a.infer, "debug", "--export-textual", a.export_dir, "-o", a.native_dir], log)
    sils = sorted(f for f in os.listdir(a.export_dir) if f.endswith(".sil")) \
        if rc == 0 and os.path.isdir(a.export_dir) else []
    if not sils:
        return [f"export produced no .sil file (exit code {rc})"], facts, log
    capture = capture_command(a.infer, a.out, a.infer_options,
                              [os.path.join(a.export_dir, sil) for sil in sils])
    rc, _ = run(capture, log)
    if rc != 0:
        return [f"round-trip capture or analysis failed (exit code {rc})"], facts, log
    rc, out = run([a.infer, "debug", "--source-files", "-o", a.out], log)
    manifest = os.path.join(a.export_dir, "manifest.json")
    source_of = {m["sil"]: m["source"] for m in json.load(open(manifest))} \
        if os.path.exists(manifest) else {}
    accepted = captured_files(sils, out.split(), source_of)
    facts.append(f"files captured {accepted}/{len(sils)}")
    if accepted < len(sils):
        failures.append(f"{len(sils) - accepted} of {len(sils)} exported files rejected")
    rc, _ = run([a.infer, "report", "-q", "--results-dir", a.out] + a.report_options
                + [a.issues_test], log)
    expected = open(a.issues_exp).read().splitlines() if os.path.exists(a.issues_exp) else []
    got = open(a.issues_test).read().splitlines() if rc == 0 and os.path.exists(a.issues_test) \
        else None
    if got is None:
        failures.append(f"no round-trip issues (report exit code {rc})")
    else:
        same = sum((collections.Counter(expected) & collections.Counter(got)).values())
        facts.append(f"issues matching {same}/{len(expected)} (round trip: {len(got)})")
        if got != expected:
            failures.append(f"issues differ from {a.issues_exp}")
    counts, examples = compare_summaries(native, read_summaries(a.out) or {})
    facts.append("summaries identical {}/{} (different {}, native-only {}, round-trip-only {})"
                 .format(counts["identical"], len(native), counts["different"],
                         counts["native-only"], counts["round-trip-only"]))
    if counts["identical"] != len(native) or counts["round-trip-only"]:
        failures.append("summaries differ: " + "; ".join(
            f"{k}: {', '.join(v)}" for k, v in sorted(examples.items())))
    return failures, facts, log


def captured_files(sils, recorded, source_of):
    """How many of the exported files `sils` were captured, given the source files the round
    trip recorded: a .sil file is recorded under its own name, or under the name of the source file
    it was exported from (`source_of`, the export's manifest) when it declares that source file."""
    names = {os.path.basename(r) for r in recorded}
    return sum(1 for sil in sils if sil in names or source_of.get(sil) in recorded)


def verdict(suite, listed_reason, failures, list_path):
    """(ok, message): the shrink-only rule."""
    if listed_reason is not None and not failures:
        return False, (f"UNEXPECTED PASS: the Textual round trip of {suite} passes; remove it "
                       f"from {list_path}")
    if listed_reason is not None:
        return True, f"expected failure: Textual round trip of {suite} ({listed_reason})"
    if failures:
        return False, f"FAILED: Textual round trip of {suite}: {'; '.join(failures)}"
    return True, f"Textual round trip of {suite} passes"


def parse_run_args(argv):
    """The named arguments, then `--infer-options OPTION... --report-options OPTION...` last:
    the suite's options start with "-", so they are passed as two groups after markers."""
    import argparse
    try:
        i, r = argv.index("--infer-options"), argv.index("--report-options")
    except ValueError:
        sys.exit("run: --infer-options and --report-options are required, in that order, last")
    if not i < r:
        sys.exit("run: --infer-options must come before --report-options")
    ap = argparse.ArgumentParser(prog="textual_roundtrip.py run")
    for name in ("infer", "suite", "expected", "native-dir", "export-dir", "out", "issues-exp",
                 "issues-test"):
        ap.add_argument("--" + name, required=True)
    ap.add_argument("--native-status", type=int, required=True)
    ap.add_argument("--native-log", help="output of the native arm, shown when it failed")
    ap.add_argument("--identical", help="the procedures whose round trip must stay exact")
    a = ap.parse_args(argv[:i])
    a.infer_options = argv[i + 1:r]
    a.report_options = argv[r + 1:]
    return a


def main_run(argv):
    a = parse_run_args(argv)
    failures, facts, log = roundtrip(a)
    listed = read_list(a.expected).get(a.suite)
    ok, message = verdict(a.suite, listed, failures, a.expected)
    print(message)
    if facts:
        print("  " + ", ".join(facts))
    procedures = [uid for suite, uid in read_identical(a.identical) if suite == a.suite] \
        if a.identical else []
    regressions = identical_regressions(procedures, a.native_dir, a.out)
    for r in regressions:
        print(f"REGRESSION: the round trip of {a.suite} {r} (listed in {a.identical})")
    if procedures and not regressions:
        print(f"  listed exact procedures still exact {len(procedures)}/{len(procedures)}")
    if (not ok and failures) or regressions:
        print("".join(log), end="")
    return 0 if ok and not regressions else 1


def stale_entries(entries, suites):
    """The entries that name no suite that runs (exact names: no prefix, no directory)."""
    return sorted(name for name in entries if name not in suites)


def main_check_list(argv):
    """SUITES is a file ("-": standard input) with the round-trip suites that run, one per line,
    as the suite directories print them (`make textual_roundtrip_suites`); a line `FAILED: <x>`
    means that a directory could not list its suites."""
    if len(argv) != 2:
        sys.exit("usage: textual_roundtrip.py check-list LIST SUITES")
    list_path, suites_path = argv
    lines = (sys.stdin if suites_path == "-" else open(suites_path)).read().split()
    failed = False
    if "FAILED:" in lines:
        print(f"FAILED: could not list the round-trip suites of: "
              f"{' '.join(lines[i + 1] for i, w in enumerate(lines) if w == 'FAILED:')}")
        failed = True
    suites = {w for w in lines if "/" in w}
    for name in stale_entries(read_list(list_path), suites):
        print(f"STALE ENTRY: {name} in {list_path} is not a Textual round-trip suite that runs")
        failed = True
    return 1 if failed else 0


def identical_list_errors(entries, suites, base_entries):
    """Stale and duplicate entries of the identical list, and entries of its base that were
    removed."""
    errors = []
    for suite in sorted({s for s, _ in entries} - suites):
        errors.append(f"STALE ENTRY: {suite} is not a Textual round-trip suite that runs")
    for (suite, uid), n in sorted(collections.Counter(entries).items()):
        if n > 1:
            errors.append(f"DUPLICATE ENTRY: {suite} {uid}")
    for suite, uid in sorted(set(base_entries) - set(entries)):
        errors.append(f"REMOVED ENTRY: {suite} {uid}; the list of exact procedures may only grow")
    return errors


def list_at_revision(path, revision):
    """The identical list `path` as it is at the git `revision`: [] if the file does not exist
    there; exits if the revision does not."""
    path = os.path.abspath(path)
    where = os.path.dirname(path)

    def git(*args):
        return subprocess.run(["git", "-C", where] + list(args), stdout=subprocess.PIPE,
                              stderr=subprocess.DEVNULL, text=True)
    if git("rev-parse", "--verify", "--quiet", f"{revision}^{{commit}}").returncode != 0:
        sys.exit(f"check-identical: no commit {revision} (the base revision of the list)")
    top = git("rev-parse", "--show-toplevel").stdout.strip()
    spec = f"{revision}:{os.path.relpath(path, top)}"
    if git("cat-file", "-e", spec).returncode != 0:
        return []
    with tempfile.TemporaryDirectory() as tmp:
        with open(os.path.join(tmp, "list"), "w") as f:
            f.write(git("show", spec).stdout)
        return read_identical(f.name)


def main_check_identical(argv):
    """SUITES as for check-list ("-": standard input)."""
    import argparse
    ap = argparse.ArgumentParser(prog="textual_roundtrip.py check-identical")
    ap.add_argument("identical")
    ap.add_argument("suites")
    ap.add_argument("--base-rev")
    a = ap.parse_args(argv)
    lines = (sys.stdin if a.suites == "-" else open(a.suites)).read().split()
    if "FAILED:" in lines:
        print(f"FAILED: could not list the round-trip suites of: "
              f"{' '.join(lines[i + 1] for i, w in enumerate(lines) if w == 'FAILED:')}")
        return 1
    base_entries = list_at_revision(a.identical, a.base_rev) if a.base_rev else []
    errors = identical_list_errors(read_identical(a.identical), {w for w in lines if "/" in w},
                                   base_entries)
    for e in errors:
        print(f"{e} ({a.identical})")
    return 1 if errors else 0


# ---------------------------------------------------------------------------------------------
# self test of the rule and of the comparison, on synthetic summaries
# ---------------------------------------------------------------------------------------------

def _marshal(value, sharing):
    """A minimal Marshal writer for the self test: ints, strings, tuples as blocks of tag 0."""
    out, table = bytearray(), {}

    def write(v):
        if isinstance(v, int):
            out.append(0x40 + v)
        elif isinstance(v, str) and sharing and v in table:
            out.extend((0x04, len(table) - table[v]))
        elif isinstance(v, str):
            table.setdefault(v, len(table))
            out.append(0x20 + len(v))
            out.extend(v.encode())
        else:
            table[id(v)] = len(table)
            out.append(0x80 | (len(v) << 4))
            for x in v:
                write(x)
    write(value)
    header = struct.pack(">IIIII", 0x8495A6BE, len(out), len(table) if sharing else 0, 0, 0)
    return bytes(header + out)


def _results_db(directory, summaries, issues=None):
    os.makedirs(directory)
    if issues is not None:
        with open(os.path.join(directory, "report.json"), "w") as f:
            json.dump(issues, f)
    db = sqlite3.connect(os.path.join(directory, "results.db"))
    db.execute(f"CREATE TABLE specs (proc_uid TEXT PRIMARY KEY, proc_name BLOB, "
               f"{', '.join(c + ' BLOB' for c in SUMMARY_COLUMNS)})")
    for uid, columns in summaries.items():
        row = [columns.get(c) for c in SUMMARY_COLUMNS]
        db.execute(f"INSERT INTO specs VALUES (?, ?, {', '.join('?' * len(row))})",
                   [uid, b""] + row)
    db.commit()
    db.close()


# Marshal blobs written by OCaml 5.2 (Marshal.to_string with [] and with [No_sharing]) for one
# value with shared sub-values, Int64, zarith Z/Q, floats and a float array, and for the same value
# with one float changed
OCAML_SHARED = bytes.fromhex(
    "8495a6be000000ec0000001900000070000000640800002b00a0a041a042a043a044a045a046a04740a00408a004"
    "09400800002300040a092268656c6c6f20776f726c642c2061206c6f6e6769736820737472696e6720686572650c"
    "1f85eb51b81e0940195f6a007fffffffffffffff185f7a0000000014000000000000001800000000100000000000"
    "0000000000000010000000a041430e02000000000000f03f000000000000004090a04102fffeee90c0c04041c040"
    "42404142434043185f7a000000001400000000000000180100000010c9e39dd02fdbf053059800000000000000fb"
    "01012c02000186a003000000012a05f2000078a0023535aa6c44")
OCAML_UNSHARED = bytes.fromhex(
    "8495a6be0000011300000000000000af000000a30800002b00a0a041a042a043a044a045a046a04740a0a041a042"
    "a043a044a045a046a04740a0a041a042a043a044a045a046a04740400800002300a041a042a043a044a045a046a0"
    "4740092268656c6c6f20776f726c642c2061206c6f6e6769736820737472696e6720686572650c1f85eb51b81e09"
    "40195f6a007fffffffffffffff185f7a000000001400000000000000180000000010000000000000000000000000"
    "10000000a041430e02000000000000f03f000000000000004090a04102fffeee90c0c04041c04042404142434043"
    "185f7a000000001400000000000000180100000010c9e39dd02fdbf053059800000000000000fb01012c02000186"
    "a003000000012a05f2000078a0023535aa6c44")
OCAML_OTHER = bytes.fromhex(
    "8495a6be000000ec0000001900000070000000640800002b00a0a041a042a043a044a045a046a04740a00408a004"
    "09400800002300040a092268656c6c6f20776f726c642c2061206c6f6e6769736820737472696e6720686572650c"
    "3333333333330940195f6a007fffffffffffffff185f7a0000000014000000000000001800000000100000000000"
    "0000000000000010000000a041430e02000000000000f03f000000000000004090a04102fffeee90c0c04041c040"
    "42404142434043185f7a000000001400000000000000180100000010c9e39dd02fdbf053059800000000000000fb"
    "01012c02000186a003000000012a05f2000078a0023535aa6c44")


def capture_command(infer, out, infer_options, sils):
    """The round-trip capture of the exported files [sils] with the suite's options. Since a
    rejected file stops the capture unless --keep-going, rejections are counted after it instead,
    so that the files that are accepted are still compared. --keep-going comes after the suite's
    options: an option such as --debug-exceptions turns it off."""
    capture = [infer, "--results-dir", out] + infer_options + ["--keep-going"]
    for sil in sils:
        capture += ["--capture-textual", sil]
    return capture


def self_test():
    checks = []
    shared = _marshal(("loc", ("x", "x")), sharing=True)
    unshared = _marshal(("loc", ("x", "x")), sharing=False)
    other = _marshal(("loc", ("x", "y")), sharing=True)
    checks.append(("a blob with sharing equals the same value without", shared != unshared
                   and same_value(shared, unshared)))
    checks.append(("a different value differs", not same_value(shared, other)))
    checks.append(("OCaml: the same value with and without sharing", OCAML_SHARED != OCAML_UNSHARED
                   and same_value(OCAML_SHARED, OCAML_UNSHARED)))
    checks.append(("OCaml: one float changed", not same_value(OCAML_SHARED, OCAML_OTHER)))
    with tempfile.TemporaryDirectory() as tmp:
        base = {"f": {"report_summary": shared, "Pulse": unshared},
                "g": {"report_summary": shared}}
        cases = {
            "identical": ({"f": {"report_summary": unshared, "Pulse": shared},
                           "g": {"report_summary": shared}}, (2, 0, 0, 0)),
            "one payload differs": ({"f": {"report_summary": shared, "Pulse": other},
                                     "g": {"report_summary": shared}}, (1, 1, 0, 0)),
            "payload only on one side": ({"f": {"report_summary": shared},
                                          "g": {"report_summary": shared}}, (1, 1, 0, 0)),
            "procedure renamed": ({"f": base["f"], "g2": base["g"]}, (1, 0, 1, 1)),
        }
        _results_db(os.path.join(tmp, "native"), base)
        native = read_summaries(os.path.join(tmp, "native"))
        for i, (name, (rt, expected)) in enumerate(cases.items()):
            _results_db(os.path.join(tmp, str(i)), rt)
            counts, _ = compare_summaries(native, read_summaries(os.path.join(tmp, str(i))))
            got = (counts["identical"], counts["different"], counts["native-only"],
                   counts["round-trip-only"])
            checks.append((f"summaries, {name}: {got}", got == expected))
        # the identical list: a planted regression of the listed procedure f fails, whatever
        # happens to the unlisted g
        issue = {"procedure": "f", "bug_type": "NULLPTR_DEREFERENCE", "line": 3, "column": 5}
        native_issues = [issue, {"procedure": "g", "bug_type": "MEMORY_LEAK_C", "line": 9}]
        _results_db(os.path.join(tmp, "native-f"), base, native_issues)
        moved = dict(issue, line=4)
        planted = {
            "f exact (other sharing, issues reordered)": (
                {"f": {"report_summary": unshared, "Pulse": shared}, "g": base["g"]},
                native_issues[::-1], None),
            "only g differs": ({"f": base["f"], "g": {"report_summary": other}},
                               native_issues[:1], None),
            "f payload differs": ({"f": {"report_summary": shared, "Pulse": other},
                                   "g": base["g"]}, native_issues, "summary differs: Pulse"),
            "f payload missing": ({"f": {"report_summary": shared}, "g": base["g"]},
                                  native_issues, "summary differs: Pulse"),
            "f missing": ({"g": base["g"]}, native_issues, "no round-trip summary"),
            "f issue moved": (base, [moved, native_issues[1]],
                              "issues differ: 1 native only, 1 round trip only"),
            "f issue lost": (base, native_issues[1:], "issues differ: 1 native only, 0 round trip only"),
            "no round-trip report": (base, None, "no report.json on the round-trip side"),
        }
        for i, (name, (rt, rt_issues, why)) in enumerate(planted.items()):
            d = os.path.join(tmp, f"planted{i}")
            _results_db(d, rt, rt_issues)
            got = identical_regressions(["f"], os.path.join(tmp, "native-f"), d)
            checks.append((f"identical list, {name}: {got}",
                           got == ([] if why is None else [f"f: {why}"])))
        checks.append(("identical list, no round trip at all",
                       identical_regressions(["f"], os.path.join(tmp, "native-f"),
                                             os.path.join(tmp, "absent"))
                       == ["f: no round-trip summary"]))
    sils, source_of = ["a.sil", "b.sil"], {"a.sil": "dir/a.c", "b.sil": "dir/b.c"}
    for name, recorded, expected in [("under the .sil names", ["out/a.sil", "out/b.sil"], 2),
                                     ("under the source names", ["dir/a.c", "dir/b.c"], 2),
                                     ("one rejected", ["dir/b.c"], 1),
                                     ("none", [], 0)]:
        checks.append((f"captured files, {name}", captured_files(sils, recorded, source_of)
                       == expected))
    running = {"c/pulse", "java/topl/hasnext"}
    entries = [("c/pulse", "f"), ("java/topl/hasnext", "A.m():void")]
    list_cases = [
        ("same as base", entries, entries, []),
        ("grown", entries + [("c/pulse", "g")], entries, []),
        ("new list", entries, [], []),
        ("entry removed", entries[1:], entries,
         ["REMOVED ENTRY: c/pulse f; the list of exact procedures may only grow"]),
        ("duplicate", entries + entries[:1], entries, ["DUPLICATE ENTRY: c/pulse f"]),
        ("stale suite", entries + [("java/topl", "B.m():void")], entries,
         ["STALE ENTRY: java/topl is not a Textual round-trip suite that runs"]),
    ]
    for name, now, before, expected in list_cases:
        got = identical_list_errors(now, running, before)
        checks.append((f"identical list, {name}: {got}", got == expected))
    with tempfile.TemporaryDirectory() as repo:
        def git(*args):
            subprocess.run(["git", "-C", repo, "-c", "user.name=t", "-c", "user.email=t@t"]
                           + list(args), check=True, stdout=subprocess.DEVNULL)
        git("init", "-q")
        os.makedirs(os.path.join(repo, "tests"))
        path = os.path.join(repo, "tests", "identical.list")
        open(os.path.join(repo, "README"), "w").write("x\n")
        git("add", "README")
        git("commit", "-q", "-m", "without the list")
        open(path, "w").write("# comment\nc/pulse f\njava/topl/hasnext A.m():void\n")
        git("add", "tests/identical.list")
        git("commit", "-q", "-m", "with the list")
        open(path, "w").write("java/topl/hasnext A.m():void\n")
        checks.append(("identical list at HEAD~1: none", list_at_revision(path, "HEAD~1") == []))
        checks.append(("identical list at HEAD, one entry removed since",
                       identical_list_errors(read_identical(path), running,
                                             list_at_revision(path, "HEAD"))
                       == ["REMOVED ENTRY: c/pulse f; the list of exact procedures may only grow"]))
    rule = [("listed, fails", "F1", ["x"], True), ("listed, passes", "F1", [], False),
            ("unlisted, fails", None, ["x"], False), ("unlisted, passes", None, [], True)]
    for name, reason, failures, expected_ok in rule:
        ok, message = verdict("s", reason, failures, "list")
        checks.append((f"rule, {name}: {message.split(':')[0]}", ok == expected_ok))
    capture = capture_command("infer", "out", ["--debug-exceptions", "--pulse-only"], ["a.sil"])
    checks.append(("the round-trip capture keeps going after the suite's --debug-exceptions",
                   capture.index("--keep-going") > capture.index("--debug-exceptions")))
    running = {"java/topl/hasnext", "java/topl/servlet", "cpp/pulse-11"}
    for entry in ("java/topl/baos", "java/topl", "java/topl/validRange", "cpp/pulse-17"):
        checks.append((f"stale entry {entry}", stale_entries({entry: "r"}, running) == [entry]))
    checks.append(("running entries are not stale",
                   stale_entries({e: "r" for e in running}, running) == []))
    for name, ok in checks:
        print(f"{'ok' if ok else 'FAILED'}: {name}")
    return 0 if all(ok for _, ok in checks) else 1


def main():
    commands = {"run": main_run, "check-list": main_check_list,
                "check-identical": main_check_identical}
    if len(sys.argv) < 2 or sys.argv[1] not in list(commands) + ["self-test"]:
        sys.exit(__doc__)
    if sys.argv[1] == "self-test":
        return self_test()
    return commands[sys.argv[1]](sys.argv[2:])


if __name__ == "__main__":
    sys.exit(main())
