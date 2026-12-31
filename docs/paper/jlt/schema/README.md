# Relational check of the paper (working tool)

A working tool of the pull request, not part of the paper's claims, and to be
dropped before the squash.

`sh run.sh` rebuilds `jlt.db` (SQLite) from the paper's LaTeX, the Lean
development and the sources of N4950, runs the integrity checks, and writes
`report.txt`. It exits with 1 while a hard check has a violation. It clones
the standard's sources into `ext/` and builds a copy of the Lean in
`leancopy/`; neither is checked in.

`jlt.sql` is the image of the database at the commit that adds or updates it:
`sqlite3 jlt.db < jlt.sql`.

The central tables are `statement` (kind, tier, support, site in Figure 1),
`premise` (conclusion, antecedent), `site`, `provenance`, `hypothesis` and
`discharges`. Edges read by hand, with the text they were read from, are in
`prop1.py` and `forms.py`.
