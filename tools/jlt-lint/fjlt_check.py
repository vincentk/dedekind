#!/usr/bin/env python3
"""Runs jlt-lint's FJlt mode (--fjlt) over its fixtures and the paper's
adversarial programs, and compares the verdicts.

  fjlt_check.py <jlt-lint binary> [--cxx clang++] [--verbose]

fixtures/fjlt/*.cpp: the first line is "// expect: admitted" or
"// expect: refused", the verdict of the FJlt mode; a second line
"// finding: <text>" asks that some finding contain <text>.

docs/paper/jlt/adversarial/*.cpp: their first line is the compiler's verdict,
not FJlt's.  The verdict FJlt should give is the table EXPECTED below, read
off each program's comment ("Refused by: ...").  Exit status 1 if a
fixture's verdict or finding differs.
"""
import argparse
import pathlib
import re
import subprocess
import sys

HERE = pathlib.Path(__file__).resolve().parent
ROOT = HERE.parent.parent
FIXTURES = HERE / "fixtures" / "fjlt"
ADVERSARIAL = ROOT / "docs" / "paper" / "jlt" / "adversarial"

# What FJlt should answer for each adversarial program, and by which rule.
EXPECTED = {
    "ambiguous_crossed": ("refused", "not C++ (ambiguous call); oneBest"),
    "ambiguous_ordered": ("admitted", "up to coherence: g/g and q/q"),
    "ambiguous_unrelated": ("refused", "not C++ (ambiguous call); oneBest"),
    "circle_qualified": ("admitted", "up to coherence: f/f (but the test is outside a namespace)"),
    "circle_unqualified": ("refused", "not C++; qualified call (2a)"),
    "conversion_agrees": ("admitted", "up to coherence: clamp/clamp, coherentSq agrees at the literals used (clamp(7), clamp(0))"),
    "conversion_bits": ("admitted", "up to coherence: g/g, coherentSq agrees at g(0) (~0 converted to unsigned is 4294967295)"),
    "conversion_differs": ("refused", "coherentSq at the use f(0): 2 against 1"),
    "conversion_promotion": ("refused", "coherentSq at the use h(1): h(bool) applies since bool represents 1, 2 against 1"),
    "conversion_template": ("admitted", "one template, its instances at int and unsigned: no pair of coherentSq"),
    "conversion_template_overloads": ("admitted", "up to coherence: g/g twice, and coherentSq twice, agreeing at g<int>(0) and g(0)"),
    "conversion_variable_agrees": ("admitted", "up to coherence: low/low, coherentSq along the widening of unsigned to unsigned long, agreeing at the special values"),
    "conversion_variable_differs": ("refused", "coherentSq at the two largest values of unsigned, where x + x wraps (at the maximum 4294967294 against 8589934590)"),
    "conversion_variable_narrows": ("refused", "the conversion of a value that narrows (int to unsigned)"),
    "conversion_variable_widens": ("admitted", "the conversion of a value that widens (unsigned to unsigned long), one definition"),
    "library_accumulate": ("refused", "no clause for the call in FJlt; parametric at the use by the effect specified in words ([accumulate]/2)"),
    "library_fold_left_lambda": ("refused", "no clause for the call in FJlt; Jlt sugar, three readings, stated and tested"),
    "library_fold_left_object": ("refused", "no clause for the call in FJlt; Jlt sugar by the reading of the fold (Fold.fold_eval)"),
    "library_transform_pipe": ("refused", "clause 2a at the pipe; no clause for the calls in FJlt"),
    "constraint_wider": ("refused", "constraints the standard says are satisfied hold by the rules"),
    "constraint_wider_overflow": ("refused", "not C++ (no constant expression)"),
    "header_self_qualified": ("refused", "not C++; noSelf (2a)"),
    "header_self_unqualified": ("refused", "qualified call (2a)"),
    "mode_function_template": ("admitted", "up to coherence: f/f"),
    "mode_functions": ("refused", "oneBest (coherence: an obligation, not decided)"),
    "mode_functions_call": ("refused", "not C++ (ambiguous call)"),
    "ranking_against_restriction": ("refused", "pointers, a namespace-scope constant, a trait"),
    "requirement_two_types": ("refused", "oneReq (2b)"),
    "restriction_not_ranked": ("refused", "not C++ (ambiguous call); conjunction"),
    "result_type_differs": ("refused", "oneType (coherence: an obligation, not decided)"),
    "result_type_dummy_parameter": ("refused", "default template argument, deducible"),
    "result_type_functions": ("refused", "not C++ (one entity, two types)"),
    "result_type_one": ("admitted", "up to coherence: g/g"),
}


def flags(cxx):
    rd = subprocess.run([cxx, "-print-resource-dir"], capture_output=True, text=True).stdout.strip()
    return ["-std=c++23", "-resource-dir", rd]


def run(tool, path, extra):
    p = subprocess.run([tool, "--fjlt", str(path), "--"] + extra, capture_output=True, text=True)
    out = p.stdout
    m = re.search(r"^FJlt: (admitted up to coherence \((\d+) obligations\)|refused.*)$", out, re.M)
    verdict = "error" if not m else ("admitted" if m.group(1).startswith("admitted") else "refused")
    obligations = int(m.group(2)) if m and m.group(2) else 0
    findings = [l for l in out.splitlines() if ": fjlt: " in l]
    return verdict, obligations, findings, out


def short(findings, n=3):
    msgs = [f.split(": fjlt: ", 1)[1] for f in findings]
    line = "; ".join(msgs[:n])
    return line + (f"; ... ({len(msgs)} in all)" if len(msgs) > n else "")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("tool")
    ap.add_argument("--cxx", default="clang++")
    ap.add_argument("--verbose", action="store_true")
    a = ap.parse_args()
    extra = flags(a.cxx)
    bad = 0
    print("## fixtures/fjlt (listings and negative fixtures)\n")
    print("| file | expected | verdict | obligations | first findings |")
    print("|---|---|---|---|---|")
    for f in sorted(FIXTURES.glob("*.cpp")):
        lines = f.read_text().splitlines()
        want = lines[0].removeprefix("// expect: ").strip()
        finding = None
        if lines[1].startswith("// finding: "):
            finding = lines[1].removeprefix("// finding: ").split(" (")[0].strip()
        verdict, obl, fs, out = run(a.tool, f, extra)
        ok = verdict == want and (finding is None or finding in out)
        if not ok:
            bad = 1
        mark = "" if ok else " **MISMATCH**"
        note = short(fs) if fs else ("compiler error" if "compiler reports an error" in out else "")
        print(f"| {f.name} | {want} | {verdict}{mark} | {obl} | {note} |")
        if a.verbose or not ok:
            sys.stderr.write(out)
    print("\n## docs/paper/jlt/adversarial (first line is the compiler's verdict)\n")
    print("| program | compiler | FJlt should | by | mode |")
    print("|---|---|---|---|---|")
    for f in sorted(ADVERSARIAL.glob("*.cpp")):
        text = f.read_text()
        compiler = text.splitlines()[0].removeprefix("// expect: ").strip()
        want, why = EXPECTED.get(f.stem, ("?", "?"))
        v, o, fs, out = run(a.tool, f, extra)
        cell = f"{v} ({o} obl.)" if v == "admitted" else f"{v}: " + (
            "compiler error" if "compiler reports an error" in out else short(fs, 2))
        if a.verbose:
            sys.stderr.write(out)
        # Compared wherever the verdict does not rest on coherence, which the
        # mode lists as an obligation and does not decide.
        ok = v == want or "not decided" in why
        if not ok:
            bad = 1
        mark = "" if ok else " **MISMATCH**"
        print(f"| {f.stem} | {compiler} | {want} | {why} | {cell}{mark} |")
    return bad


if __name__ == "__main__":
    sys.exit(main())
