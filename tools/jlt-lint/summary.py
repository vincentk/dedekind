"""The paper's summary table: Table 6's levels, summed over bodies of code.

Reads the levels the driver wrote beside its report (<out>/all-levels.json:
each file's definitions with their level, by levels.py's classify, the same
computation as Table 6) and sums them for each body of code: the listings,
the library, and two libraries not written under the rules: the ranges
library of the standard library in use, which constrains its templates by
concepts, and Catch2, which does not, its headers and its sources apart.  Per body:
the number of definitions, the share of them admitted (in FJlt or in Jlt,
which the paper's table gives as one share, the split being relative to the
linter's lists), refused and undecided, in per cent so that the rows compare, and of the function
templates how many the type check admits, does not admit, or leaves
undecided.

    python3 tools/jlt-lint/summary.py --levels build/jlt-lint/parts/all-levels.json [--latex OUT] [--check OUT]

--check regenerates the rows and fails, printing them, if OUT differs, so
that the paper's table cannot drift from the code.

--diagnostic [N] prints, for each body, every reason a definition is refused
or undecided, ranked by how many definitions it alone holds back (they would
be shown if it went), with N of them each as a remark in the compiler's style,
path:line:col: remark: ..., and stops: where
to start when raising the coverage.  For the definitions the type check
leaves undecided it ranks the type check's own reasons the same way, the
names in them taken out: which rule the archetype generator lacks.  jlt_lint.py --diagnostic prints the same
for the part it lints.

Every run also prints, for each body, the most frequent reasons of its
refused and its undecided definitions (a definition with several reasons
counts once for each), and after each reason, in parentheses, how many
definitions have it as their only reason, with no refused or open kind of
syntax beside it: what the rows' two last levels are
made of, and how much of each one reason alone accounts for.
"""
import argparse
import collections
import re
import json
import pathlib
import sys

BODIES = [
    # The paper's listings and the listings of the proofs beside it.
    ("listings", lambda key: key in ("tools/jlt-lint/fixtures/involution.cpp jlt_paper",
                                     "src/test/cpp/modules/dedekind/category/jlt_listings_test.cpp paper_listings")),
    ("library", lambda key: key.startswith("src/main/modules/dedekind/")),
    ("standard ranges", lambda key: key.startswith("build/_deps/stdlib-ranges/")),
    ("Catch2, headers", lambda key: key.startswith("build/_deps/catch2-src/") and key.split()[0].endswith(".hpp")),
    ("Catch2, sources", lambda key: key.startswith("build/_deps/catch2-src/") and key.split()[0].endswith(".cpp")),
]
LEVELS = ["FJlt", "Jlt", "refused", "undecided"]
BY_TYPE = ["admitted", "not admitted", "undecided"]


def rows(levels):
    out = []
    for name, member in BODIES:
        level, by_type, n = collections.Counter(), collections.Counter(), 0
        for key, defs in levels.items():
            if not member(key):
                continue
            for _name, _line, lv, _why, bt, *rest in defs:
                n += 1
                level[lv] += 1
                if bt:
                    by_type[bt] += 1
        if not n:
            sys.exit(f"summary.py: no definitions for {name}: a whole, successful run is needed")
        out.append(row(name, n, level, by_type))
    return "\n".join(out) + "\n"


def counts(levels):
    """The levels of each body as counts, one line each, for the ratchet:
    `<body>\t<definitions> <FJlt> <Jlt> <refused> <undecided>`."""
    out = ["# The levels of each body's definitions, counted: definitions, FJlt, Jlt, refused,",
           "# undecided.  Written by tools/jlt-lint/summary.py --counts, checked by every",
           "# build on Linux, held by ratchet.py: a body's definitions shown (FJlt and Jlt)",
           "# may not fall."]
    for name, member in BODIES:
        level, n = collections.Counter(), 0
        for key, defs in levels.items():
            if member(key):
                for _name, _line, lv, *rest in defs:
                    n += 1
                    level[lv] += 1
        out.append(f"{name}\t{n} " + " ".join(str(level[lv]) for lv in LEVELS))
    return "\n".join(out) + "\n"


def percent(k, n):
    """A share in per cent, whole; a share that is not zero is not shown as 0."""
    p = 100 * k / n
    return "0" if k == 0 else "<1" if p < 1 else str(round(p))


def row(name, n, level, by_type):
    """One body of code: its number of definitions, the admitted (FJlt and Jlt
    together), the refused and the undecided as shares of them in per cent, so
    that rows compare, and its function templates by the type check's outcome,
    as counts."""
    shares = [level["FJlt"] + level["Jlt"], level["refused"], level["undecided"]]
    return (f"{name} & {n} & " + " & ".join(percent(k, n) for k in shares) + " & "
            + " / ".join(str(by_type[k]) for k in BY_TYPE) + " \\\\")


def blockers(why, by_type, also):
    """Everything that keeps a definition from being shown, once each: the
    reason its level gives, the other refused or open kinds it uses, and the
    type check's undecided outcome where the reason does not already say so
    (Copilot on #1232)."""
    ws = [w.strip() for w in why.split(",") if w.strip()]
    ws += [k for k in (also or []) if k not in ws]
    if by_type == "undecided" and "by type" not in ws:
        ws.append("by type")
    return ws


def reasons(levels, top=8):
    """For each body and for refused and undecided, the most frequent reasons."""
    out = []
    for name, member in BODIES:
        for level in ("refused", "undecided"):
            count, alone, n = collections.Counter(), collections.Counter(), 0
            for key, defs in levels.items():
                if not member(key):
                    continue
                for _name, _line, lv, why, bt, *also in defs:
                    if lv == level:
                        n += 1
                        ws = blockers(why, bt, also[0] if also else [])
                        count.update(ws)
                        if len(ws) == 1:
                            alone[ws[0]] += 1
            out.append(f"summary.py: {name}, {level} ({n}): "
                       + ", ".join(f"{w} {c} ({alone[w]} alone)" for w, c in count.most_common(top)))
    return "\n".join(out) + "\n"


def diagnostic(levels, member=lambda key: True, examples=3):
    """Every reason a definition is refused or undecided, ranked by what
    fixing it alone would gain: first by how many definitions have it as
    their only reason (they would be shown if it went), then by how many
    have it at all; each with a few of the definitions it alone holds back,
    as the compiler writes a remark, path:line:col: remark: ..., to start from.  For one body, or for whatever run of
    the linter wrote the levels (a part, a file)."""
    out = []
    for level in ("refused", "undecided"):
        count, alone, where, n = collections.Counter(), collections.Counter(), collections.defaultdict(list), 0
        for key, defs in levels.items():
            if not member(key):
                continue
            path = key.split()[0]
            for name, line, lv, why, bt, *also in defs:
                if lv != level:
                    continue
                n += 1
                ws = blockers(why, bt, also[0] if also else [])
                count.update(ws)
                if len(ws) == 1:
                    alone[ws[0]] += 1
                    if len(where[ws[0]]) < examples:
                        where[ws[0]].append((path, line, name))
        out.append(f"  {level} ({n}), by what fixing a reason alone would show:")
        for w, c in sorted(count.items(), key=lambda wc: (-alone[wc[0]], -wc[1], wc[0])):
            out.append(f"    {alone[w]:>5} alone of {c:>5}  {w}")
            # The examples in the compiler's house style, so that an editor
            # or a CI problem matcher can jump to them.
            out += [f"{path}:{line}:1: remark: {name} is {level} by {w} alone [jlt-lint-diagnostic]"
                    for path, line, name in where[w]]
    out += by_type_causes(levels, member, examples)
    return "\n".join(out) + "\n"


def cause_kind(cause):
    """A reason of the type check with the names it mentions taken out, so
    that one rule of the archetype generator counts once: "no archetype for
    template parameter T" and "... U" are one cause, and so are a requirement's
    form met in two concepts."""
    if not cause:
        return "no reason given"
    cause = re.sub(r"(template parameter|parameter|concept|member|name|type) [^\s,;:()]+", r"\1 _", cause)
    # The concept a requirement was met in, "(in IsSetObject > ...)", says
    # where, not which rule: one cause wherever it is met.
    cause = re.sub(r"\s*\(in [^)]*\)", "", cause)
    return re.sub(r"'[^']*'|`[^`]*`", "_", cause)


def by_type_causes(levels, member=lambda key: True, examples=3, plan=8):
    """For the definitions the type check leaves undecided, its reasons:
    every requirement no rule of the archetype generator reads, not only the
    first ("first | also: second | also: ..."), the names in them taken out.
    Each ranked as a reason above is: how many definitions it alone holds
    back (it the type check's only reason, the type check the only thing
    between them and being shown), then how many it is given for.  Then a
    plan: the reasons in the order that frees the most definitions when
    fixed together, each with the number it adds."""
    count, alone, where = collections.Counter(), collections.Counter(), collections.defaultdict(list)
    held = []  # the reasons of each definition the type check alone holds back
    for key, defs in levels.items():
        if not member(key):
            continue
        path = key.split()[0]
        for name, line, lv, why, bt, *rest in defs:
            if bt != "undecided" or lv in ("FJlt", "Jlt"):
                continue
            text = rest[1] if len(rest) > 1 else None
            cs = sorted({cause_kind(c) for c in (text.split(" | also: ") if text else [None])})
            count.update(cs)
            if blockers(why, bt, rest[0] if rest else []) == ["by type"]:
                held.append(frozenset(cs))
                if len(cs) == 1:
                    alone[cs[0]] += 1
                    if len(where[cs[0]]) < examples:
                        where[cs[0]].append((path, line, name))
    if not count:
        return []
    out = [f"  undecided by type ({sum(1 for _ in held)} held back by it alone), by the type check's reasons:"]
    for c, n in sorted(count.items(), key=lambda cn: (-alone[cn[0]], -cn[1], cn[0])):
        out.append(f"    {alone[c]:>5} alone of {n:>5}  {c}")
        out += [f"{path}:{line}:1: remark: {name} is undecided by type alone: {c} [jlt-lint-diagnostic]"
                for path, line, name in where[c]]
    if held and plan:
        out.append("  the reasons fixed together, in the order that frees the most:")
        chosen, freed = set(), 0
        for _ in range(plan):
            best = max(set().union(*held) - chosen, default=None,
                       key=lambda c: (sum(1 for h in held if h <= chosen | {c}), c))
            if best is None:
                break
            chosen.add(best)
            now = sum(1 for h in held if h <= chosen)
            out.append(f"    +{now - freed:>4}  ({now:>4} in all)  {best}")
            freed = now
    return out


def diagnose(levels, examples=3):
    """The diagnostic of each body of code that has definitions."""
    out = []
    for name, member in BODIES:
        if any(member(key) for key in levels):
            out.append(f"summary.py: --diagnostic, {name}")
            out.append(diagnostic(levels, member, examples))
    return "\n".join(out)


FACTS = [("CatchSources", "Catch2, sources"), ("CatchHeaders", "Catch2, headers")]


def facts(levels):
    """Numbers the paper's prose states about the control, as TeX macros, so
    that a sentence cannot drift from the table: for Catch2's sources and its
    headers, the definitions, those shown to be in Jlt, those refused, those
    refused for a function not declared constexpr, and for that alone."""
    members = dict(BODIES)
    out = ["% regenerated by tools/jlt-lint/summary.py from the build; checked by every build"]
    for macro, body in FACTS:
        n = shown = refused = keyword = alone = 0
        for key, defs in levels.items():
            if not members[body](key):
                continue
            for _name, _line, lv, why, _bt, *also in defs:
                n += 1
                shown += lv in ("FJlt", "Jlt")
                if lv == "refused":
                    refused += 1
                    ws = [w.strip() for w in why.split(",") if w.strip()]
                    keyword += "rule1-constexpr" in ws
                    alone += ws == ["rule1-constexpr"] and not (also and also[0])
        for name, value in (("Definitions", n), ("Shown", shown), ("Refused", refused),
                            ("NotConstexpr", keyword), ("NotConstexprAlone", alone)):
            out.append(f"\\newcommand{{\\Jlt{macro}{name}}}{{{value}}}")
    return "\n".join(out) + "\n"


TIDY_GROUPS = {}
for _l in (pathlib.Path(__file__).resolve().parent / "tidy-checks.txt").read_text().splitlines():
    if _l.strip() and not _l.startswith("#"):
        TIDY_GROUPS[_l.split()[0]] = _l.split()[1]


def tidy_rows(levels, tidy):
    """The second cluster: per body, the share of definitions that clang-tidy's
    checks of tidy-checks.txt flag, in all and by what each check speaks to,
    and how that meets the linter's levels.  A finding is placed in every
    definition whose lines hold it, as levels.py places the linter's.  The
    definitions of a file clang-tidy did not parse are left out and counted."""
    groups = sorted(set(TIDY_GROUPS.values()))
    head = ["body", "n", "skipped", "flagged", *groups,
            "in Jlt, flagged", "in Jlt, clean", "not in Jlt, flagged", "not in Jlt, clean"]
    out = ["\t".join(head)]
    for name, member in BODIES:
        n = skipped = 0
        c = collections.Counter()
        for key, defs in levels.items():
            if not member(key):
                continue
            path = key.split()[0]
            found = tidy.get(path, None) if path in tidy else None
            for d in defs:
                if found is None:
                    skipped += 1
                    continue
                a, b = d[1], d[7] if len(d) > 7 else d[1]
                hit = {TIDY_GROUPS[ch] for line, ch in found if a <= line <= b}
                n += 1
                c["flagged"] += bool(hit)
                c.update(hit)
                c[("in Jlt" if d[2] in ("FJlt", "Jlt") else "not in Jlt") + (", flagged" if hit else ", clean")] += 1
        out.append("\t".join([name, str(n), str(skipped)] +
                              [percent(c[k], n) if n else "-" for k in head[3:]]))
    return "summary.py: clang-tidy beside the linter, per cent of the definitions parsed by both\n" + "\n".join(out) + "\n"


def main():
    args = argparse.ArgumentParser()
    args.add_argument("--levels", type=pathlib.Path, required=True)
    args.add_argument("--latex", type=pathlib.Path)
    args.add_argument("--check", type=pathlib.Path)
    args.add_argument("--facts", type=pathlib.Path, help="write the prose's numbers as TeX macros")
    args.add_argument("--check-facts", type=pathlib.Path, help="fail if the macros differ")
    args.add_argument("--counts", type=pathlib.Path, help="write each body's levels as counts")
    args.add_argument("--check-counts", type=pathlib.Path, help="fail if the counts differ")
    args.add_argument("--tidy", type=pathlib.Path,
                      help="clang-tidy's findings (jlt_lint.py with JLT_TIDY): print the second cluster")
    args.add_argument("--diagnostic", nargs="?", type=int, const=3, metavar="N",
                      help="print every reason a definition is refused or undecided, ranked by "
                           "what fixing it alone would show, with N example definitions each "
                           "(default 3), and stop")
    a = args.parse_args()
    levels = json.loads(a.levels.read_text())
    if a.diagnostic is not None:
        sys.stdout.write(diagnose(levels, a.diagnostic))
        return
    text = ("% regenerated by tools/jlt-lint/summary.py from the build; checked by every build\n"
            + rows(levels))
    sys.stdout.write(reasons(levels))
    if a.tidy and a.tidy.exists():
        sys.stdout.write(tidy_rows(levels, json.loads(a.tidy.read_text())))
    sys.stdout.flush()
    macros = facts(levels)
    tally = counts(levels)
    # Every generated file that differs is reported in one run, so that one
    # log has all of them.
    failed = []
    if a.facts:
        a.facts.write_text(macros)
    if a.check_facts and a.check_facts.read_text() != macros:
        failed.append(f"summary.py: {a.check_facts} differs from the build's numbers; "
                      f"regenerate it with --facts.  The macros:\n{macros}")
    if a.counts:
        a.counts.write_text(tally)
    if a.check_counts and a.check_counts.read_text() != tally:
        failed.append(f"summary.py: {a.check_counts} differs from the build's levels; "
                      f"regenerate it with --counts.  The counts:\n{tally}")
    if a.latex:
        a.latex.write_text(text)
    if a.check:
        if a.check.read_text() != text:
            failed.append(f"summary.py: {a.check} differs from the levels the linter gives; "
                          f"regenerate it with --latex.  The rows:\n{text}")
        else:
            print(f"summary.py: {a.check} matches")
    if failed:
        sys.exit("\n".join(failed))
    if not a.latex and not a.check:
        sys.stdout.write(text)
        sys.stdout.write(macros)


if __name__ == "__main__":
    main()
