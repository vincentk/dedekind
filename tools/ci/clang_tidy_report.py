"""clang-tidy over the library, counted and never failed (#1265).

    python3 tools/ci/clang_tidy_report.py [BUILD_DIR] [--tidy clang-tidy] [--budget SECONDS]

Runs clang-tidy, with the checks of tools/ci/clang-tidy.yaml, on every source file under
src/main that the build compiled, through the build's compilation database (one
entry per file, as the Jlt linter reads it), so it runs after the build: the
module interfaces a file imports are build outputs.  A finding is counted once,
by where it is and which check found it, however many files import its module.

The summary is Markdown, for the run's page ($GITHUB_STEP_SUMMARY); the
findings and the counts are kept under BUILD_DIR/clang-tidy.  The exit status
is 0 whatever is found: this measures, and gates nothing.  A file clang-tidy
could not parse is counted as such, and so is a file the budget did not reach,
so that a short count is not read as a clean one.
"""
import argparse
import collections
import concurrent.futures
import json
import os
import pathlib
import re
import subprocess
import sys
import time

ROOT = pathlib.Path(__file__).resolve().parent.parent.parent
CONFIG = ROOT / "tools" / "ci" / "clang-tidy.yaml"
sys.path.insert(0, str(ROOT / "tools" / "jlt-lint"))

FINDING = re.compile(r"^(?P<path>[^:\n]+):(?P<line>\d+):(?P<col>\d+): "
                     r"(?P<kind>warning|error): (?P<text>.*?)(?: \[(?P<check>[^\]\s]+)\])?$")
LAYER = re.compile(r"src/main/modules/dedekind/([^/]+)/")


def parse(output):
    """The findings in clang-tidy's output, as (path, line, col, check, text);
    and whether the file failed to parse (a compiler error, not a check's)."""
    found, failed = [], False
    for line in output.splitlines():
        m = FINDING.match(line)
        if not m:
            # An error with no place: the file was not found, or not compiled.
            failed = failed or line.startswith("error: ")
            continue
        check = m["check"] or ""
        if m["kind"] == "error" and (not check or check.startswith("clang-diagnostic")):
            failed = True
        elif check and not check.startswith("clang-diagnostic"):
            found.append((m["path"], int(m["line"]), int(m["col"]), check, m["text"]))
    return found, failed


def selftest():
    out = ("/r/src/main/modules/dedekind/order/a.cppm:3:5: warning: variable 'x' of type 'int' "
           "can be declared 'const' [misc-const-correctness]\n"
           "   3 |     int x = 1;\n"
           "/r/src/main/modules/dedekind/order/a.cppm:9:1: warning: avoid goto "
           "[cppcoreguidelines-avoid-goto]\n"
           "/r/src/main/modules/dedekind/order/a.cppm:9:1: note: label defined here\n"
           "/r/x.cpp:1:1: warning: unused [clang-diagnostic-unused-variable]\n")
    found, failed = parse(out)
    assert [f[3] for f in found] == ["misc-const-correctness", "cppcoreguidelines-avoid-goto"], found
    assert not failed
    assert parse("/r/a.cppm:1:8: error: module 'm' not found [clang-diagnostic-error]\n") == ([], True)
    assert parse("/r/a.cppm:1:8: error: unknown type name 'q'\n") == ([], True)
    assert parse("error: no input files [clang-diagnostic-error]\n") == ([], True)
    assert "order" in summary({found[0][:4]: found[0][4]}, 1, [], [], 0.0)
    print("clang_tidy_report: selftest passed")


def run(tidy, db, extra, path, deadline):
    left = deadline - time.monotonic()
    if left <= 0:
        return path, None
    try:
        p = subprocess.run([tidy, f"--config-file={CONFIG}", "-p", str(db), "--quiet", *extra, path],
                           capture_output=True, text=True, timeout=left)
    except subprocess.TimeoutExpired:
        return path, None
    found, failed = parse(p.stdout + p.stderr)
    # clang-tidy exits 0 when it only reports findings; any other status (a
    # compile error, a bad config, a crash) means the file was not measured.
    return path, (found, failed or p.returncode != 0)


def summary(findings, ran, failed, skipped, seconds):
    by_check = collections.Counter(k[3] for k in findings)
    by_layer = collections.Counter((LAYER.search(k[0]) or [None, "other"])[1] for k in findings)
    out = ["### clang-tidy, report only (#1265)", "",
           f"{len(findings)} findings in {ran} files of `src/main`, in {seconds:.0f} s.  "
           f"Not parsed: {len(failed)}.  Not reached within the budget: {len(skipped)}.", ""]
    if by_check:
        out += ["| check | findings |", "|---|---:|"]
        out += [f"| `{c}` | {n} |" for c, n in sorted(by_check.items(), key=lambda x: (-x[1], x[0]))]
        out += ["", "| layer | findings |", "|---|---:|"]
        out += [f"| {l} | {n} |" for l, n in sorted(by_layer.items(), key=lambda x: (-x[1], x[0]))]
    for name, files in (("Not parsed", failed), ("Not reached", skipped)):
        if files:
            out += ["", f"{name}: " + ", ".join(f"`{pathlib.Path(f).name}`" for f in sorted(files)[:20])
                    + (" …" if len(files) > 20 else "")]
    return "\n".join(out) + "\n"


def main():
    args = argparse.ArgumentParser(description=__doc__.split("\n", 1)[0])
    args.add_argument("build", nargs="?", type=pathlib.Path, default=ROOT / "build")
    args.add_argument("--tidy", default=os.environ.get("CLANG_TIDY") or "clang-tidy")
    args.add_argument("--budget", type=float, default=300,
                      help="seconds for the whole run; files not reached are counted, not run")
    args.add_argument("--selftest", action="store_true")
    a = args.parse_args()
    if a.selftest:
        selftest()
        return

    import jlt_lint  # the same database as the linter's: one entry per file
    db = jlt_lint.one_entry_per_file(a.build, "clang-tidy")
    entries = json.loads((db / "compile_commands.json").read_text())
    files = sorted(e["file"] for e in entries if "/src/main/" in e["file"]
                   and str(ROOT) in e["file"])
    extra = [f"--extra-arg={x.removeprefix('--extra-arg=')}"
             for x in jlt_lint.UNDO_FOR_CHECK] + [f"--extra-arg={x}" for x in jlt_lint.RESOURCE_DIR]

    start = time.monotonic()
    deadline = start + a.budget
    findings, failed, skipped = {}, [], []
    workers = int(os.environ.get("NCPU") or os.cpu_count() or 1)
    with concurrent.futures.ThreadPoolExecutor(workers) as pool:
        for path, result in pool.map(lambda f: run(a.tidy, db, extra, f, deadline), files):
            if result is None:
                skipped.append(path)
                continue
            found, bad = result
            if bad:
                failed.append(path)
            for p, line, col, check, text in found:
                if "/src/main/" in p:
                    findings.setdefault((os.path.relpath(p, ROOT), line, col, check), text)

    out = a.build / "clang-tidy"
    out.mkdir(parents=True, exist_ok=True)
    (out / "findings.txt").write_text("".join(
        f"{p}:{l}:{c}: {t} [{k}]\n" for (p, l, c, k), t in sorted(findings.items())))
    counts = collections.Counter(k[3] for k in findings)
    (out / "counts.txt").write_text(
        f"files {len(files) - len(skipped)} not-parsed {len(failed)} not-reached {len(skipped)}\n"
        + "".join(f"{c} {n}\n" for c, n in sorted(counts.items())))
    text = summary(findings, len(files) - len(skipped), failed, skipped, time.monotonic() - start)
    (out / "summary.md").write_text(text)
    sys.stdout.write(text)


if __name__ == "__main__":
    main()
