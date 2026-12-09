#!/usr/bin/env python3
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""The summary export (infer/src/atd/jsonsummary.atd) as one line per item, for golden tests: a
change in one disjunct changes one line. A unit's line does not name the analysing clang: the
version, the triple's vendor and OS and the clang version macros of its target are placeholders.

  summary_export_lines.py lines EXPORT            print the lines
  summary_export_lines.py wire EXPORT1 EXPORT2    exit 1 unless both files are in canonical form
                                                  (RFC 8785 plus a newline, no duplicate key), no
                                                  disjunct is marked analysis_order, and the two
                                                  files are byte-identical
  summary_export_lines.py same EXPORT1 EXPORT2    exit 1 unless the two exports have the same
                                                  lines, disjuncts marked analysis_order excepted,
                                                  and the same number of those per procedure
                                                  (section 12.3)
  summary_export_lines.py doc EXPORT SPEC DIR [--write]
                                                  exit 1 unless the examples of the specification
                                                  (website/docs/summary-export.md) that come from
                                                  the test directory DIR are its export's, file
                                                  names without their directory; --write rewrites
                                                  them
  summary_export_lines.py lp64 CLANG OPTION...    print 1 when CLANG with the target options among
                                                  OPTION targets an LP64 platform, 0 when not;
                                                  exit 2 when the probe fails
  summary_export_lines.py selftest
"""

import json
import os
import re
import sys


def read(path):
    with open(path, encoding="utf-8") as f:
        return f.read()


def write_atomically(path, text):
    """a reader sees the old file or the new one, never a part: the text goes to a temporary file
    in the same directory, which then replaces [path] (keeping its mode)"""
    import tempfile

    directory = os.path.dirname(os.path.abspath(path))
    fd, tmp = tempfile.mkstemp(dir=directory, prefix=".summary-export-", suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            f.write(text)
        os.chmod(tmp, os.stat(path).st_mode & 0o7777)
        os.replace(tmp, path)
    except BaseException:
        if os.path.exists(tmp):
            os.unlink(tmp)
        raise


def lp64(clang, options):
    """1 when [clang], with the target options among [options], targets an LP64 platform, 0 when it
    targets another; a failed probe raises"""
    import subprocess

    target = []
    i = 0
    while i < len(options):
        o = options[i]
        if o == "-target" and i + 1 < len(options):
            target += [o, options[i + 1]]
            i += 1
        elif o.startswith("--target=") or o in ("-m16", "-m32", "-mx32", "-m64"):
            target.append(o)
        i += 1
    r = subprocess.run(
        [clang, *target, "-dM", "-E", "-x", "c", "/dev/null"], capture_output=True, text=True
    )
    defines = [line for line in r.stdout.splitlines() if line.startswith("#define ")]
    if r.returncode != 0 or not defines:
        raise RuntimeError(
            f"cannot tell the target of {clang} {' '.join(target)}: exit {r.returncode}, "
            f"{len(defines)} macro definitions, {r.stderr.strip()[:200]}"
        )
    return int(any(line.split()[1] == "__LP64__" for line in defines))


MAX_SAFE_INTEGER = 2**53 - 1
MAX_DEPTH = 512


class Malformed(ValueError):
    """outside the JSON subset of the format (section 3)"""


def no_duplicate_keys(pairs):
    keys = [k for k, _ in pairs]
    if len(keys) != len(set(keys)):
        raise Malformed(f"duplicate key {sorted(k for k in keys if keys.count(k) > 1)[0]!r}")
    return dict(pairs)


def no_constant(name):
    raise Malformed(f"the non-JSON constant {name}")


def no_float(text):
    raise Malformed(f"the number {text}: the format has no non-integer numbers")


def safe_int(text):
    n = int(text)
    if abs(n) > MAX_SAFE_INTEGER:
        raise Malformed(f"the integer {text} is outside +-(2^53-1)")
    return n


def is_noncharacter(c):
    o = ord(c)
    return 0xFDD0 <= o <= 0xFDEF or (o & 0xFFFE) == 0xFFFE


def check_string(s, path):
    try:
        s.encode("utf-8")
    except UnicodeEncodeError:
        raise Malformed(f"{path}: a lone surrogate") from None
    bad = next((c for c in s if is_noncharacter(c)), None)
    if bad is not None:
        raise Malformed(f"{path}: the noncharacter U+{ord(bad):04X}")


def check_subset(doc):
    """section 3 over the whole tree, the fields a reader ignores included; iterative, so that the
    deepest valid document does not hit Python's recursion limit. [depth] counts the objects and
    arrays around a value, itself included: at most MAX_DEPTH, as the exporter writes"""
    stack = [(doc, "$", 1)]
    while stack:
        x, path, depth = stack.pop()
        if x is None:
            raise Malformed(f"{path}: null")
        if isinstance(x, str):
            check_string(x, path)
        elif isinstance(x, (dict, list)):
            if depth > MAX_DEPTH:
                raise Malformed(f"nested deeper than {MAX_DEPTH} (in {path[:40]}...)")
            if isinstance(x, dict):
                for k, v in x.items():
                    check_string(k, f"{path} (a member name)")
                    stack.append((v, f"{path}.{k}", depth + 1))
            else:
                stack.extend((v, f"{path}[{i}]", depth + 1) for i, v in enumerate(x))


# the members every export has, and their JSON types (infer/src/atd/jsonsummary.atd, `export`)
ENVELOPE = {
    "format": str,
    "infer_version": str,
    "procedures": list,
    "sections": dict,
    "translation_units": list,
    "types": list,
    "version": dict,
}


def check_envelope(doc):
    if not isinstance(doc, dict):
        raise Malformed("$: not an object")
    for key, typ in ENVELOPE.items():
        if not isinstance(doc.get(key), typ):
            raise Malformed(f"$.{key}: missing or not a {typ.__name__}")
    for key in ("major", "minor"):
        v = doc["version"].get(key)
        if not isinstance(v, int) or isinstance(v, bool):
            raise Malformed(f"$.version.{key}: missing or not an integer")


def load_strict(raw):
    """bytes -> the export, refusing anything outside the format's JSON subset"""
    try:
        text = raw.decode("utf-8")
        doc = json.loads(
            text,
            object_pairs_hook=no_duplicate_keys,
            parse_constant=no_constant,
            parse_float=no_float,
            parse_int=safe_int,
        )
    except RecursionError:
        raise Malformed(f"nested deeper than {MAX_DEPTH}") from None
    except Malformed:
        raise
    except ValueError as e:  # UnicodeDecodeError, json.JSONDecodeError
        raise Malformed(str(e)) from None
    check_subset(doc)
    check_envelope(doc)
    return text, doc


def canonical(raw):
    """the problem with bytes that should be an export in canonical form, or None"""
    try:
        text, doc = load_strict(raw)
    except Malformed as e:
        return f"outside the format's JSON subset: {e}"
    if text != jcs(doc) + "\n":
        return "not in canonical form (RFC 8785 serialization plus a newline)"
    if any(flagged(doc).values()):
        return "a disjunct is marked analysis_order"
    return None


def wire(raw_a, raw_b):
    """both exports in canonical form, without analysis_order, and byte-identical"""
    for name, raw in (("the export", raw_a), ("the reversed export", raw_b)):
        problem = canonical(raw)
        if problem:
            return False, f"{name}: {problem}"
    if raw_a != raw_b:
        return False, "the exports differ: the export depends on the order of raw value ids"
    return True, "canonical and byte-identical under reversed raw order"


def utf16(key):
    return key.encode("utf-16-be")


def jcs(x):
    """RFC 8785 for the format's subset: members sorted by the UTF-16 code units of their names,
    strings as ECMAScript writes them (which json.dumps does without ensure_ascii), integers in
    decimal. Iterative (an explicit stack of what is left to write), like check_subset"""
    out = []
    todo = [(False, x)]  # (is the item already text, item), the next one last
    while todo:
        is_text, item = todo.pop()
        if is_text:
            out.append(item)
        elif isinstance(item, (dict, list)):
            if isinstance(item, dict):
                members = sorted(item.items(), key=lambda kv: utf16(kv[0]))
                parts = [
                    [(True, json.dumps(k, ensure_ascii=False) + ":"), (False, v)]
                    for k, v in members
                ]
                opening, closing = "{", "}"
            else:
                parts = [[(False, v)] for v in item]
                opening, closing = "[", "]"
            seq = [(True, opening)]
            for i, part in enumerate(parts):
                if i:
                    seq.append((True, ","))
                seq.extend(part)
            seq.append((True, closing))
            todo.extend(reversed(seq))
        else:
            out.append(json.dumps(item, ensure_ascii=False))
    return "".join(out)


CLANG_VERSION_MACROS = ("__clang_major__", "__clang_minor__", "__clang_patchlevel__")


def without_compiler_identity(unit):
    """[unit] with what names the analysing clang replaced by placeholders: target.compiler.version,
    the vendor and OS parts of target.triple and the clang version macros. They come from the clang
    the Infer build bundles, not from the test; their shape is still checked, and a malformed one
    raises."""
    target = unit.get("target")
    if target is None:
        return unit
    compiler = target["compiler"]
    version = compiler.get("version", "")
    if sorted(compiler) != ["id", "version"] or not re.fullmatch(r"\d+(\.\d+)*", version):
        raise ValueError(f"malformed target.compiler {compiler!r}")
    parts = target["triple"].split("-")
    if len(parts) < 3 or not all(parts):
        raise ValueError(f"malformed target.triple {target['triple']!r}")
    target = dict(
        target,
        compiler=dict(compiler, version="<version>"),
        triple="-".join([parts[0], "<vendor>", "<os>"] + parts[3:]),
    )
    if "macros" in target:
        macros = dict(target["macros"])
        for m in CLANG_VERSION_MACROS:
            if m in macros:
                if not re.fullmatch(r"\d+", macros[m]):
                    raise ValueError(f"malformed macro {m}={macros[m]!r}")
                macros[m] = "<n>"
        target["macros"] = macros
    return dict(unit, target=target)


def lines(doc):
    out = [
        "version " + jcs({k: doc[k] for k in ("format", "sections", "version")}),
        "unexported " + jcs(doc.get("unexported", {})),
    ]
    out += ["unit " + jcs(without_compiler_identity(u)) for u in doc["translation_units"]]
    out += ["type " + jcs(t) for t in doc["types"]]
    for p in doc["procedures"]:
        pid = p["id"]
        out.append("procedure " + jcs({k: v for k, v in p.items() if k != "summaries"}))
        pulse = p["summaries"].get("pulse")
        if pulse:
            out.append(
                f"pulse {pid} "
                + jcs({k: v for k, v in pulse.items() if k not in ("disjuncts", "specializations")})
            )
            out += [f"disjunct {pid} " + jcs(d) for d in pulse["disjuncts"]]
            for i, s in enumerate(pulse.get("specializations", [])):
                out.append(
                    f"specialization {pid} {i} "
                    + jcs({k: v for k, v in s.items() if k != "disjuncts"})
                )
                out += [f"disjunct {pid} {i} " + jcs(d) for d in s["disjuncts"]]
        bo = p["summaries"].get("bufferoverrun")
        if bo:
            out.append(
                f"bufferoverrun {pid} " + jcs({k: v for k, v in bo.items() if k != "obligations"})
            )
            out += [f"obligation {pid} " + jcs(o) for o in bo.get("obligations", [])]
    return out


def flagged(doc):
    """the number of disjuncts in analysis order, per procedure and specialization"""
    out = {}
    for p in doc["procedures"]:
        pulse = p["summaries"].get("pulse")
        if not pulse:
            continue
        groups = [("main", pulse["disjuncts"])] + [
            (f"spec {i}", s["disjuncts"]) for i, s in enumerate(pulse.get("specializations", []))
        ]
        for g, djs in groups:
            n = sum(1 for d in djs if d.get("analysis_order"))
            if n:
                out[(p["id"], g)] = n
    return out


def same(a, b):
    """two exports of the same analysis, with raw ids ordered differently: the same lines outside
    the disjuncts in analysis order, and the same number of those, in the same places, on both
    sides"""
    fa, fb = flagged(a), flagged(b)
    if fa != fb:
        return (
            False,
            f"disjuncts in analysis order differ: {sorted(set(fa.items()) ^ set(fb.items()))[:3]}",
        )

    def keep(ls):
        return [line for line in ls if '"analysis_order":true' not in line]

    la, lb = lines(a), lines(b)
    if keep(la) != keep(lb):
        return False, "the summary export depends on the order of raw value ids"
    return (
        True,
        f"raw-order independent ({sum(fa.values())} disjunct(s) in analysis order excluded, "
        "on both sides)",
    )


def compact(x, indent=0, width=100):
    """JSON indented by two spaces; objects and arrays that fit in the width stay on one line: the
    layout of the specification's examples"""
    one = json.dumps(x, ensure_ascii=False, separators=(", ", ": "))
    if len(one) + indent <= width or not isinstance(x, (dict, list)) or not x:
        return one
    pad = " " * (indent + 2)
    if isinstance(x, dict):
        items = [f"{pad}{json.dumps(k)}: {compact(v, indent + 2, width)}" for k, v in x.items()]
        return "{\n" + ",\n".join(items) + "\n" + " " * indent + "}"
    items = [pad + compact(v, indent + 2, width) for v in x]
    return "[\n" + ",\n".join(items) + "\n" + " " * indent + "]"


def basenames(x):
    """file names without their directory, in locations and in the ids of C records
    ("struct s@f.c"), as when each example is analyzed alone"""
    if isinstance(x, dict):
        return {
            k: os.path.basename(v) if k == "file" and isinstance(v, str) else basenames(v)
            for k, v in x.items()
        }
    if isinstance(x, list):
        return [basenames(v) for v in x]
    if isinstance(x, str):
        return re.sub(r"@[^@]*/([^/@]+)$", r"@\1", x)
    return x


def is_ok(dj):
    return "ok" in dj["kind"]


def is_error(dj):
    return "error" in dj["kind"]


def issue_type(dj):
    return dj["kind"].get("error", {}).get("issue_type")


SELECTORS = {
    "ok": is_ok,
    "error": is_error,
    "latent_uaf": lambda dj: issue_type(dj) == "USE_AFTER_FREE_LATENT",
    "fpnull": lambda dj: issue_type(dj) == "NULLPTR_DEREFERENCE",
}

# the examples of the specification: (source, procedure, what, the text the example follows); the
# source is in DIRS[source]
EXCERPTS = [
    (
        "latent_null.c",
        "first_char",
        "error",
        "**A latent null dereference** (`first_char`, disjunct",
    ),
    ("parse_record.c", "parse_record", "bo", "**Inferbo** (`parse_record`):"),
    ("uaf.c", "use_after", "latent_uaf", "`use_after`, disjunct "),
]
# and the disjunct numbers it cites, in its text and in the comments of its harnesses: (source,
# procedure, selector, pattern with the number as group 1)
INDICES = [
    ("latent_null.c", "first_char", "error", r"\(`first_char`, disjunct (\d+)\)"),
    ("trunc8.c", "trunc8_guarded", "fpnull", r"\(disjunct (\d+), whose `p` is `excluded`\)"),
    ("uaf.c", "use_after", "latent_uaf", r"`use_after`, disjunct (\d+) \("),
    ("trunc8.c", "trunc8", "error", r"finding harness \(shape\): trunc8, disjunct (\d+) \(error\)"),
    ("extra.c", "swap", "ok", r"witness harness \(bounded\): swap, disjunct (\d+) \(ok\)"),
    ("recency.c", "f3", "ok", r"witness harness \(bounded\): f3, disjunct (\d+) \(ok\)"),
]


# the test directory whose export each example comes from (infer/tests/codetoanalyze/...)
DIRS = {
    "latent_null.c": "c/summary-export",
    "parse_record.c": "c/summary-export",
    "uaf.c": "c/summary-export",
    "trunc8.c": "c/summary-export",
    "extra.c": "c/summary-export",
    "recency.c": "c/summary-export-recency",
}


def has_source(doc, source):
    return any(u["file"].endswith("/" + source) for u in doc["translation_units"])


def procedure(doc, source, name):
    return next(
        p for p in doc["procedures"] if p["name"] == name and p["translation_unit"].endswith(source)
    )


def disjunct_index(doc, source, name, sel):
    djs = procedure(doc, source, name)["summaries"]["pulse"]["disjuncts"]
    return next(i for i, dj in enumerate(djs) if SELECTORS[sel](dj))


def excerpt(doc, source, name, what):
    p = procedure(doc, source, name)
    if what == "bo":
        return compact(basenames(p["summaries"]["bufferoverrun"]))
    return compact(
        basenames(p["summaries"]["pulse"]["disjuncts"][disjunct_index(doc, source, name, what)])
    )


def spec_examples(doc, spec_path, test_dir, write):
    """the examples of the specification that come from [test_dir] against its export: the
    problems, and the text with the export's examples in their places"""
    text = read(spec_path)
    problems = []
    mine = {source for source, d in DIRS.items() if test_dir.endswith(d)}
    if not mine:
        raise ValueError(f"no example of the specification comes from {test_dir}")
    missing = sorted(source for source in mine if not has_source(doc, source))
    if missing:
        raise ValueError(f"the export of {test_dir} has no translation unit {', '.join(missing)}")
    for source, name, what, anchor in EXCERPTS:
        if source not in mine:
            continue  # the example of another test directory
        start = text.index("```json\n", text.index(anchor)) + len("```json\n")
        end = text.index("\n```", start)
        new = excerpt(doc, source, name, what)
        if text[start:end] != new:
            problems.append(f"the example of {name} ({what}) is not the export's")
            text = text[:start] + new + text[end:]
    for source, name, sel, pattern in INDICES:
        if source not in mine:
            continue
        number = disjunct_index(doc, source, name, sel)
        m = re.search(pattern, text)
        if int(m.group(1)) != number:
            problems.append(f"{name}'s {sel} disjunct is {number}, not {m.group(1)}")
            text = text[: m.start(1)] + str(number) + text[m.end(1) :]
    if write:
        write_atomically(spec_path, text)
    return problems


def selftest():
    """same() catches a changed line, a vanished flagged disjunct and a flag that moved; wire()
    catches reordered members, whitespace, a duplicate key, a flag, a byte difference, what
    section 3 excludes anywhere in the tree, a wrongly typed envelope member and members sorted by
    code points instead of UTF-16 code units; a unit's line is the same under another clang, still
    changes with a -D macro, and rejects a malformed version or triple"""
    import copy

    d = {
        "format": "infer-summary-export",
        "sections": {},
        "version": {"major": 1, "minor": 0},
        "translation_units": [],
        "types": [],
        "procedures": [
            {
                "id": "f",
                "summaries": {
                    "pulse": {
                        "disjuncts": [
                            {"kind": {"ok": True}, "values": [{"id": 1}]},
                            {
                                "analysis_order": True,
                                "kind": {"ok": True},
                                "values": [{"id": 1}, {"id": 2}],
                            },
                        ]
                    }
                },
            }
        ],
    }
    changed = copy.deepcopy(d)
    changed["procedures"][0]["summaries"]["pulse"]["disjuncts"][0]["values"].append({"id": 9})
    vanished = copy.deepcopy(d)
    del vanished["procedures"][0]["summaries"]["pulse"]["disjuncts"][1]
    reordered = copy.deepcopy(d)
    reordered["procedures"][0]["summaries"]["pulse"]["disjuncts"][1]["values"].reverse()
    cases = [
        ("identical", d, True),
        ("a changed line", changed, False),
        ("a flagged disjunct vanished", vanished, False),
        ("a flagged disjunct renumbered", reordered, True),
    ]
    bad = 0
    for name, other, want in cases:
        got, msg = same(d, other)
        bad += got != want
        print(f"{'ok ' if got == want else 'BAD'} {name:30} {msg}")
    plain = {
        "format": "infer-summary-export",
        "infer_version": "1.2.0",
        "procedures": [],
        "sections": {},
        "translation_units": [],
        "types": [],
        "version": {"major": 1, "minor": 0},
    }

    def enc(doc):
        return (jcs(doc) + "\n").encode()

    def with_version(text):
        # infer_version written as the JSON text given, the rest canonical
        return enc(plain).replace(b'"1.2.0"', text.encode())

    def nested(k):
        value = []
        for _ in range(k - 1):
            value = [value]
        return enc(dict(plain, zz_ignored=value))

    good = enc(plain)
    flagged_doc = dict(plain, procedures=d["procedures"])
    # by code points U+E000 sorts before U+1F600; by UTF-16 code units (0xD83D...) it sorts after
    by_code_points = good.replace(
        b'"sections":{}',
        '"sections":{"\ue000":{"major":1,"minor":0},'
        '"\U0001f600":{"major":1,"minor":0}}'.encode(),
    )
    by_utf16 = good.replace(
        b'"sections":{}',
        '"sections":{"\U0001f600":{"major":1,"minor":0},'
        '"\ue000":{"major":1,"minor":0}}'.encode(),
    )
    raw_cases = [
        ("canonical", good, good, True),
        (
            "reordered members",
            good,
            b'{"version":{"major":1,"minor":0},"format":"infer-summary-export",'
            b'"infer_version":"1.2.0","procedures":[],"sections":{},"translation_units":[],'
            b'"types":[]}\n',
            False,
        ),
        ("whitespace", good, (json.dumps(plain, sort_keys=True) + "\n").encode(), False),
        ("no final newline", good, jcs(plain).encode(), False),
        ("duplicate key", good, good[:-2] + b',"types":[]}\n', False),
        ("analysis_order", enc(flagged_doc), enc(flagged_doc), False),
        ("another document", good, enc(dict(plain, types=[{"id": "t"}])), False),
        ("infer_version null", good, with_version("null"), False),
        ("infer_version NaN", good, with_version("NaN"), False),
        ("infer_version 1.5", good, with_version("1.5"), False),
        ("infer_version 2^53", good, with_version("9007199254740992"), False),
        ("infer_version 2^53-1 (int)", good, with_version("9007199254740991"), False),
        ("a noncharacter", good, with_version('"\ufdd0"'), False),
        ("a lone surrogate", good, with_version('"\\ud800"'), False),
        # a member readers ignore, nested: the object around it counts, so 511 arrays make 512
        # levels and 512 make 513
        ("512 levels", nested(511), nested(511), True),
        ("513 levels", good, nested(512), False),
        ("members by UTF-16 code units", by_utf16, by_utf16, True),
        ("members by code points", by_code_points, by_code_points, False),
    ]
    for name, a, b, want in raw_cases:
        got, msg = wire(a, b)
        bad += got != want
        print(f"{'ok ' if got == want else 'BAD'} {name:30} {msg}")
    # the unit lines do not name the analysing clang, and still check its shape
    unit = {
        "file": "a.c",
        "target": {
            "compiler": {"id": "clang", "version": "21.1.6"},
            "macros": {"LEVEL": "1", "__clang_major__": "21", "__clang_patchlevel__": "6"},
            "triple": "x86_64-unknown-linux-gnu",
            "undefined": ["GONE"],
        },
    }
    other_clang = copy.deepcopy(unit)
    other_clang["target"].update(
        compiler={"id": "clang", "version": "21.1.0"}, triple="x86_64-redhat-linux-gnu"
    )
    other_clang["target"]["macros"]["__clang_patchlevel__"] = "0"
    other_macro = copy.deepcopy(unit)
    other_macro["target"]["macros"]["LEVEL"] = "2"
    bad_version = copy.deepcopy(unit)
    bad_version["target"]["compiler"]["version"] = "21.x"
    bad_triple = copy.deepcopy(unit)
    bad_triple["target"]["triple"] = "x86_64"

    def unit_line(u):
        try:
            return jcs(without_compiler_identity(u))
        except ValueError:
            return None

    shown = unit_line(unit)
    unit_cases = [
        ("another clang, same line", unit_line(other_clang) == shown),
        (
            "placeholders",
            '"triple":"x86_64-<vendor>-<os>-gnu"' in shown
            and '"version":"<version>"' in shown
            and '"__clang_major__":"<n>"' in shown,
        ),
        ("a -D macro still counts", unit_line(other_macro) != shown),
        ("undefined still counts", '"undefined":["GONE"]' in shown),
        ("a malformed version raises", unit_line(bad_version) is None),
        ("a malformed triple raises", unit_line(bad_triple) is None),
        ("no target, unchanged", unit_line({"file": "b.c"}) == jcs({"file": "b.c"})),
    ]
    for name, ok in unit_cases:
        bad += not ok
        print(f"{'ok ' if ok else 'BAD'} {name:30}")
    total = len(cases) + len(raw_cases) + len(unit_cases)
    print(f"lines self-test: {total - bad}/{total} as expected")
    sys.exit(1 if bad else 0)


def main():
    sys.stdout.reconfigure(encoding="utf-8")
    sys.stderr.reconfigure(encoding="utf-8")
    if sys.argv[1] == "lines":
        print("\n".join(lines(json.loads(read(sys.argv[2])))))
    elif sys.argv[1] == "wire":
        raws = []
        for f in sys.argv[2:4]:
            with open(f, "rb") as fh:
                raws.append(fh.read())
        ok, msg = wire(*raws)
        print(msg, file=sys.stdout if ok else sys.stderr)
        sys.exit(0 if ok else 1)
    elif sys.argv[1] == "same":
        ok, msg = same(*(json.loads(read(f)) for f in sys.argv[2:4]))
        print(msg, file=sys.stdout if ok else sys.stderr)
        sys.exit(0 if ok else 1)
    elif sys.argv[1] == "doc":
        write = "--write" in sys.argv[5:]
        try:
            problems = spec_examples(json.loads(read(sys.argv[2])), sys.argv[3], sys.argv[4], write)
        except ValueError as e:
            print(e, file=sys.stderr)
            sys.exit(1)
        for problem in problems:
            print(problem, file=sys.stderr)
        sys.exit(1 if problems and not write else 0)
    elif sys.argv[1] == "lp64":
        try:
            print(lp64(sys.argv[2], sys.argv[3:]))
        except (OSError, RuntimeError) as e:
            print(e, file=sys.stderr)
            sys.exit(2)
    elif sys.argv[1] == "selftest":
        selftest()


if __name__ == "__main__":
    main()
