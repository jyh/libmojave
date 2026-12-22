#!/usr/bin/env python3
"""The README's table of tests, derived from test/test_*.ml.

For each test file: the libmojave modules it calls (Lm_* names in its
code, comments removed), and its kind. A test is a "model" check when its
code holds the tests' fixed generator (the multiplier GENERATOR), so that
it runs on generated cases, or when its header comment says that it checks
against an oracle (ORACLE: a model, native ints, the C locale, Stdlib, ...).
Every other test is a "pin". Limits: a test that generates its cases some
other way, and does not name its oracle in the header in these words, is
listed as a pin; a file that holds both kinds is listed as a model check.
Comments are removed without regard to strings, so a string literal that
holds "(*" hides the modules named after it.

Run from the repository root:
  python3 scripts/test_table.py           print the table
  python3 scripts/test_table.py --write   put it into README.md
  python3 scripts/test_table.py --check   exit 1 if README.md's differs
"""
import difflib
import glob
import os
import re
import sys

README = "README.md"
BEGIN = "<!-- test table: "
END = "<!-- end test table -->"
GENERATOR = "1103515245"
ORACLE = (r"\bagainst (a |an |the )?(brute-force |list |bool )?"
          r"(models?|native|matrix|lm_symbol|c locale|earley|stdlib)\b")


def strip_comments(src):
    out, depth, i = [], 0, 0
    while i < len(src):
        if src.startswith("(*", i):
            depth += 1
            i += 2
        elif src.startswith("*)", i) and depth:
            depth -= 1
            i += 2
        else:
            if depth == 0:
                out.append(src[i])
            i += 1
    return "".join(out)


def header(src):
    m = re.match(r"\s*\(\*(.*?)\*\)", src, re.S)
    return m.group(1) if m else ""


def table():
    rows = []
    for path in sorted(glob.glob("test/test_*.ml")):
        with open(path, encoding="utf-8") as f:
            src = f.read()
        code = strip_comments(src)
        mods = sorted(set(re.findall(r"\bLm_[a-z0-9_]+", code)))
        words = " ".join(header(src).split()).lower()
        model = GENERATOR in code or re.search(ORACLE, words)
        rows.append((os.path.basename(path), "model" if model else "pin", mods))
    if not rows:
        sys.exit("test_table: no test/test_*.ml here; run from the repository root")
    models = sum(1 for r in rows if r[1] == "model")
    lines = ["| test | kind | modules |", "|---|---|---|"]
    for name, kind, mods in rows:
        cell = ", ".join("`" + m + "`" for m in mods) or "(no library module)"
        lines.append(f"| `{name}` | {kind} | {cell} |")
    lines += ["", f"{len(rows)} test files: {models} model checks, {len(rows) - models} pins."]
    return lines


def main(args):
    if args not in ([], ["--write"], ["--check"]):
        sys.exit("usage: test_table.py [--write | --check]")
    want = table()
    if not args:
        print("\n".join(want))
        return
    with open(README, encoding="utf-8", newline="") as f:
        lines = f.read().split("\n")
    begins = [i for i, l in enumerate(lines) if l.startswith(BEGIN)]
    ends = [i for i, l in enumerate(lines) if l == END]
    if len(begins) != 1 or len(ends) != 1 or ends[0] < begins[0]:
        sys.exit(f"test_table: {README} must hold one '{BEGIN}...' line and, after it, one '{END}' line")
    have = lines[begins[0] + 1:ends[0]]
    if args == ["--write"]:
        lines[begins[0] + 1:ends[0]] = want
        with open(README, "w", encoding="utf-8", newline="") as f:
            f.write("\n".join(lines))
    elif have != want:
        print("\n".join(difflib.unified_diff(have, want, README, "test/", lineterm="", n=0)))
        sys.exit(f"FAIL: {README}'s test table is not what test/ gives; "
                 "run python3 scripts/test_table.py --write")
    else:
        print(f"OK {README}: {want[-1]}")


if __name__ == "__main__":
    main(sys.argv[1:])
