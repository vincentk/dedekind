"""The posture's clauses and what relates to them, tier by tier.  Called by build.py after graph.build
(posture.build(globals())), after graph.checks (posture.checks) and for the report (posture.report).

Tables:
  posture_target        the five clauses and the three rules as wholes (R1 = 1a+1b, R2 = 2a+2b, R3 = 3)
  posture_exclude       the rows of tab:posture-excludes (a-posture.tex): text, clause, remark, file, line
  posture_exclude_cite  what a row's Remark cites: std clause (with paragraph), bib key, \\ref, a rule
  posture_note          the sentences of app:posture after the table, with their std cites (posture_note_cite)
                        and a clause found by co-citation (posture_note_clause): a row of tab:transcription
                        or of tab:kernel-conditions that has a posture clause cites the same std clause
  kernel_absent         the rows of tab:kernel-absent (no clause column since f492a599b)
  lint_row              the row names of tools/jlt-lint/tool/fjlt.cpp, matched to the rows of the three tables
  tier_item             everything that relates to a clause: a statement of the graph, or a table row, an
                        item of an enumeration, a sentence of prose, a row name of the linter; with its tier
  item_link             a non-statement item attached to statements (said / judgement)
  rule_relation         item -> clause or rule, with how, file, line and the sentence it was read from
  fjlt_through          the check P-through, one row per FJlt relation
Views: clause_std (clause -> std through the rows), jlt_clause_std (Jlt item -> clause -> std).

Hand data (below) carries a fragment of the line it was read from; a fragment not on exactly one line of
its file is a violation of P-hand.
"""
import os
import re
from collections import defaultdict, deque

S_POST, A_POST, A_RULES = 'sections/2-posture.tex', 'sections/a-posture.tex', 'sections/a-rules.tex'
S_JLT, A_JLT, A_CL, A_MEAN = 'sections/2-jlt.tex', 'sections/a-jlt.tex', 'sections/a-clauses.tex', 'sections/a-meaning.tex'
S_FJ, A_FJ, A_LEAN, A_CHECK = 'sections/2-fjlt.tex', 'sections/a-fjlt.tex', 'sections/a-lean.tex', 'sections/a-check.tex'
LINT_REL = 'tools/jlt-lint/tool/fjlt.cpp'          # relative to the repository root (PAPER/../../..)

CLAUSES = ['1a', '1b', '2a', '2b', '3']
RULE_OF = {'1a': 'R1', '1b': 'R1', '2a': 'R2', '2b': 'R2', '3': 'R3'}
RULES = {'R1': ['1a', '1b'], 'R2': ['2a', '2b'], 'R3': ['3']}
TIER_OF_FILE = {S_POST: 'Posture', A_POST: 'Posture', A_RULES: 'Posture',
                S_JLT: 'Jlt', A_JLT: 'Jlt', A_CL: 'Jlt', A_MEAN: 'Jlt',
                S_FJ: 'FJlt', A_FJ: 'FJlt', A_LEAN: 'FJlt', LINT_REL: 'FJlt',
                A_CHECK: 'linter'}
# statements whose graph tier is not the tier of this check: tab:plugs rows are read as the formalisation's
# (graph: C++23), cor:decidable is "Decidable, on FJlt" (graph: Posture, by its file a-rules.tex)
TIER_OVERRIDE = {'cor:decidable': 'FJlt'}
BRIDGE_EXTRA = ['thm:fjlt:member']   # the membership result counts as a bridge into Jlt

# ---------------------------------------------------------------- hand data
# Jlt-tier relations the scanner cannot read off a mention (item, target, how, file, fragment, note)
JLT_HAND = [
    ('crit:C3', 'R1', 'composed', S_JLT, 'the two halves of total in (C3), at most one value and a value',
     '(C3) gives Theorem thm:jlt:onevalue, titled Rule 1'),
    ('crit:C3', 'R3', 'composed', S_JLT, 'the two halves of total in (C3), at most one value and a value',
     '(C3) gives Theorem cor:stddefined, titled Rule 3'),
    ('crit:C4', 'R2', 'composed', S_JLT, 'the two halves of total in (C3), at most one value and a value',
     '"and (C4) for Theorem thm:jlt:sufficient", titled Rule 2'),
    ('crit:C2', 'R2', 'composed', A_RULES, 'Theorem~\\ref{thm:jlt:sufficient}, and Corollary~\\ref{cor:meaning} by (C2)',
     'tab:aims row 2, column Jlt'),
    ('crit:C3', '1b', 'mention', S_JLT, 'Clause by clause, (C3) asks (1b) of a form where it asks no effect', 'par:criteria:clauses'),
    ('crit:C3', '1a', 'mention', S_JLT, 'Clause by clause, (C3) asks (1b) of a form where it asks no effect', 'par:criteria:clauses: the two halves of total'),
    ('crit:C3', '3', 'mention', S_JLT, 'Clause by clause, (C3) asks (1b) of a form where it asks no effect', 'par:criteria:clauses: the two halves of total'),
    ('crit:C1', '2a', 'mention', S_JLT, 'Clause (2a) is what (C1) and (C2) ask of a template', 'par:criteria:clauses'),
    ('crit:C2', '2a', 'mention', S_JLT, 'Clause (2a) is what (C1) and (C2) ask of a template', 'par:criteria:clauses'),
    ('def:coherent', '2b', 'mention', S_JLT, 'Clause (2a) is what (C1) and (C2) ask of a template', 'par:criteria:clauses: (2b) is Definition def:coherent'),
    ('thm:jlt:onevalue', '1a', 'composed', S_JLT, 'so equal arguments give a call equal values (Equation~\\eqref{eq:replacement})',
     'with a-rules.tex:54 "Clause~(1a) asks Equation~\\eqref{eq:replacement} of a function"'),
    ('def:jlt:criteria', 'R1', 'membership', S_JLT, 'A program of the posture (Definition~\\ref{def:posture}) is in \\emph{Jlt}', 'Jlt is a subset of the posture'),
    ('def:jlt:criteria', 'R2', 'membership', S_JLT, 'A program of the posture (Definition~\\ref{def:posture}) is in \\emph{Jlt}', 'Jlt is a subset of the posture'),
    ('def:jlt:criteria', 'R3', 'membership', S_JLT, 'A program of the posture (Definition~\\ref{def:posture}) is in \\emph{Jlt}', 'Jlt is a subset of the posture'),
    ('clcond:b', '3', 'inferred', A_CL, 'the tree of a form has no loop and no \\cppinline{goto} below its root',
     'INFERENCE: no loop below the root of a form is what lets Rule 3 be read at the forms; no rule is named'),
    ('clcond:c', '3', 'inferred', A_CL, 'its \\emph{bound}, says, as the standard does',
     'INFERENCE: the bound of (c) is the "explicit bound" of Rule 3; no rule is named'),
    ('text:%s:42' % A_CL, '1a', 'inferred', A_CL, 'no result depends on where an object is stored',
     'INFERENCE: the words of row 1 of tab:posture-excludes (1a); the sentence names Rule 1 only'),
]
# prose items of the FJlt and Jlt tiers attached to statements: (file, fragment) -> [(statement, said|judgement, note)]
ATTACH = {
    (S_FJ, 'Two rules are where the clauses of \\RuleTwo{} enter'): [
        ('rule:D-Template|plain', 'said', 'the next two sentences name D-Template and T-Use'),
        ('rule:T-Use|plain', 'said', 'the next two sentences name D-Template and T-Use')],
    (S_FJ, '\\textsc{D-Template} checks a body once'): [('rule:D-Template|plain', 'said', '')],
    (S_FJ, 'Where several definitions of a name apply, any of them is taken'): [
        ('rule:T-Call|plain', 'judgement', 'JUDGEMENT: the rules that take a definition of a name'),
        ('rule:T-Use|plain', 'judgement', 'JUDGEMENT: the rules that take a definition of a name')],
    (S_FJ, 'Apart from the rows of clause~(2b) on the better function and on the value'): [
        ('cond:C20', 'judgement', 'JUDGEMENT: "the better function" is C20 (one better)'),
        ('cond:C22', 'judgement', 'JUDGEMENT: "the value" is C22 (coherent)')],
    (S_FJ, 'By parametricity (\\RuleTwo{}), a template of FJlt commutes'): [
        ('thm:homomorphism', 'judgement', 'JUDGEMENT: the sentence is the claim of Corollary thm:homomorphism, said before it')],
    (A_FJ, 'The last group names no form of the grammar: it is clause~(2b)'): [
        ('cond:C20', 'said', 'the group Coherence of tab:kernel-conditions'), ('cond:C21', 'said', 'the group Coherence'),
        ('cond:C22', 'said', 'the group Coherence'), ('cond:C23', 'said', 'the group Coherence')],
    (A_FJ, 'clause~(2a) reads a requirement of a call with the object as its first parameter'): [],
    (A_CL, 'and so uses a type parameter of the caller only through what the caller'): [
        ('def:sugar', 'said', '"is sugar (Definition~\\ref{def:sugar}) where it is parametric at the use"')],
    (A_CL, 'clause~(2b) of \\RuleTwo{} asks that they agree there'): [
        ('def:coherent', 'judgement', 'JUDGEMENT: the paragraph "Coherence, tested at the template" of Definition def:coherent')],
    (A_CL, 'so nothing observes the reference (\\RuleOne{})'): [
        ('def:structural', 'judgement', 'JUDGEMENT: the paragraph "The structural clauses (Definition def:structural)"')],
}
# how ranks (lower is stronger) for a bridge's relation
RANK = {'mention': 0, 'title': 0, 'table': 0, 'name': 0, 'composed': 1, 'inherited': 2, 'membership': 3, 'inferred': 4}

SCHEMA = '''
CREATE TABLE posture_target (id TEXT PRIMARY KEY, rule TEXT NOT NULL, is_rule INTEGER NOT NULL,
  clause TEXT REFERENCES posture_clause(id), CHECK ((is_rule = 1) = (clause IS NULL)));
CREATE TABLE posture_exclude (row INTEGER PRIMARY KEY, text TEXT NOT NULL UNIQUE,
  clause TEXT REFERENCES posture_clause(id), remark TEXT NOT NULL, file TEXT NOT NULL, line INTEGER NOT NULL);  -- NULL: an empty Clause cell
CREATE TABLE posture_exclude_clause (row INTEGER NOT NULL REFERENCES posture_exclude(row),   -- a row with an empty Clause cell:
  clause TEXT NOT NULL REFERENCES posture_clause(id), evidence TEXT NOT NULL, PRIMARY KEY (row, clause));  -- its clause by co-citation
CREATE TABLE item_ref (item TEXT NOT NULL REFERENCES tier_item(id), statement TEXT NOT NULL REFERENCES statement(id),
  file TEXT NOT NULL, line INTEGER NOT NULL, PRIMARY KEY (item, statement, line));  -- a \\ref on the line of a mention
CREATE TABLE posture_exclude_cite (row INTEGER NOT NULL REFERENCES posture_exclude(row),
  kind TEXT NOT NULL CHECK (kind IN ('std','bib','ref','rule')), source TEXT NOT NULL, para TEXT NOT NULL DEFAULT '',
  resolves INTEGER NOT NULL, file TEXT NOT NULL, line INTEGER NOT NULL);
CREATE TABLE posture_note (id TEXT PRIMARY KEY, text TEXT NOT NULL, file TEXT NOT NULL, line INTEGER NOT NULL);
CREATE TABLE posture_note_cite (note TEXT NOT NULL REFERENCES posture_note(id), std_clause TEXT NOT NULL,
  para TEXT NOT NULL DEFAULT '', resolves INTEGER NOT NULL);
CREATE TABLE posture_note_clause (note TEXT NOT NULL REFERENCES posture_note(id),
  clause TEXT NOT NULL REFERENCES posture_clause(id), how TEXT NOT NULL CHECK (how IN ('co-cited')), evidence TEXT NOT NULL,
  PRIMARY KEY (note, clause));
CREATE TABLE kernel_absent (row INTEGER PRIMARY KEY, text TEXT NOT NULL, remark TEXT NOT NULL, file TEXT NOT NULL, line INTEGER NOT NULL);
CREATE TABLE lint_row (name TEXT PRIMARY KEY, tab TEXT NOT NULL, text TEXT NOT NULL, clause TEXT,
  row_text TEXT, row_clause TEXT, file TEXT NOT NULL, line INTEGER NOT NULL);
CREATE TABLE tier_item (id TEXT PRIMARY KEY,
  tier TEXT NOT NULL CHECK (tier IN ('Posture','Jlt','FJlt','linter','other')),
  kind TEXT NOT NULL, statement TEXT REFERENCES statement(id), file TEXT NOT NULL, line INTEGER, text TEXT NOT NULL);
CREATE TABLE item_link (item TEXT NOT NULL REFERENCES tier_item(id), statement TEXT NOT NULL REFERENCES statement(id),
  how TEXT NOT NULL CHECK (how IN ('said','judgement')), note TEXT NOT NULL DEFAULT '', PRIMARY KEY (item, statement));
CREATE TABLE rule_relation (item TEXT NOT NULL REFERENCES tier_item(id), target TEXT NOT NULL REFERENCES posture_target(id),
  how TEXT NOT NULL CHECK (how IN ('mention','title','table','name','composed','inherited','membership','inferred')),
  file TEXT NOT NULL, line INTEGER, sentence TEXT NOT NULL, note TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (item, target, how, file, line));
CREATE TABLE fjlt_through (item TEXT NOT NULL, target TEXT NOT NULL, file TEXT NOT NULL, line INTEGER,
  verdict TEXT NOT NULL CHECK (verdict IN ('through Jlt','through Jlt, inherited','membership only','inferred only','through Jlt, by the criteria','through thm:fjlt:member','direct only')),
  via TEXT, level TEXT, link TEXT, reach TEXT);
CREATE VIEW clause_std AS
  SELECT e.clause, c.source AS std_clause, c.para, e.row, 'row' AS how FROM posture_exclude e
    JOIN posture_exclude_cite c ON c.row = e.row WHERE c.kind = 'std' AND e.clause IS NOT NULL
  UNION SELECT k.clause, c.source, c.para, k.row, 'row, clause by co-citation' FROM posture_exclude_clause k
    JOIN posture_exclude_cite c ON c.row = k.row WHERE c.kind = 'std'
  UNION SELECT k.clause, n.std_clause, n.para, NULL, 'co-cited note ' || k.note FROM posture_note_clause k
    JOIN posture_note_cite n ON n.note = k.note;
CREATE VIEW jlt_clause_std AS
  SELECT DISTINCT r.item, t.clause, s.std_clause, s.para, r.how FROM rule_relation r JOIN tier_item i ON i.id = r.item
    JOIN posture_target p ON p.id = r.target
    JOIN posture_target t ON t.clause IS NOT NULL AND (t.id = p.id OR t.rule = p.id)
    JOIN clause_std s ON s.clause = t.clause
  WHERE i.tier = 'Jlt';
'''

CL = r'\(?(1a|1b|2a|2b|3)\)?'
CLAUSE_RE = re.compile(r'[Cc]lauses?~?\s*' + CL + r'((?:\s*,\s*' + CL + r'|\s*,?\s*and~?\s*' + CL + r')*)')
RULE_RE = re.compile(r'\\Rule(One|Two|Three)\{\}|\bRule~?\s?([123])\b')
GEN_RE = re.compile(r'rules? of Section~\\ref\{sec:posture\}')
NUM = {'One': 'R1', 'Two': 'R2', 'Three': 'R3', '1': 'R1', '2': 'R2', '3': 'R3'}


def _norm(s):
    return re.sub(r'[^a-z0-9 ]', '', s.lower()).strip()


def build(g):
    db, TEX, viol, plain = g['db'], g['TEX'], g['viol'], g['plain']
    q = db.execute
    db.executescript(SCHEMA)
    for c in CLAUSES:
        q('INSERT INTO posture_target VALUES (?,?,0,?)', (c, RULE_OF[c], c))
    for r in RULES:
        q('INSERT INTO posture_target VALUES (?,?,1,NULL)', (r, r))
    stmts = {sid: (tier, kind, f, l, tx) for sid, tier, kind, f, l, tx in
             q('SELECT id, tier, kind, source_file, source_line, text FROM statement')}
    lines = {}

    def lines_of(rel):
        if rel not in lines:
            root = os.path.join(g['PAPER'], '..', '..', '..') if rel == LINT_REL else g['PAPER']
            lines[rel] = open(os.path.join(root, rel), encoding='utf-8').read().split('\n')
        return lines[rel]

    def one_line(rel, frag, what):
        hits = [i for i, ln in enumerate(lines_of(rel), 1) if frag in ln]
        if len(hits) != 1:
            viol('P-hand', rel, '%s: fragment on %d lines: "%s"' % (what, len(hits), frag[:70]))
            return None
        return hits[0]

    def sentence(rel, line):
        return plain(lines_of(rel)[line - 1])[:240] if line else ''

    items = {}

    def item(iid, tier, kind, st, rel, line, text):
        if iid not in items:
            items[iid] = tier
            q('INSERT INTO tier_item VALUES (?,?,?,?,?,?,?)', (iid, tier, kind, st, rel, line, text[:300]))
        return iid

    def stmt_item(sid):
        t, k, f, l, tx = stmts[sid]
        tier = TIER_OVERRIDE.get(sid, 'FJlt' if k == 'plug' else t)
        tier = tier if tier in ('Posture', 'Jlt', 'FJlt') else 'other'
        return item(sid, tier, k, sid, f, l, tx)

    rel_seen = set()

    def relate(iid, target, how, rel, line, note=''):
        key = (iid, target, how, rel, line)
        if key in rel_seen:
            return
        rel_seen.add(key)
        q('INSERT INTO rule_relation VALUES (?,?,?,?,?,?,?)', (iid, target, how, rel, line, sentence(rel, line), note))

    # ------------------------------------------------ tab:posture-excludes
    ap = TEX[A_POST]
    std_ok = lambda n, p: g['stdindex'].check(g['std'], n, p) is None
    for i, (line, cells, group) in enumerate(g['table_rows'](ap, 'tab:posture-excludes'), 1):
        cl = plain(cells[1])
        if cl and cl not in CLAUSES:
            viol('P-table', '%s:%d' % (A_POST, line), 'row %d: clause "%s" is none of the posture' % (i, cl))
            continue
        cl = cl or None
        q('INSERT INTO posture_exclude VALUES (?,?,?,?,?,?)', (i, plain(cells[0]), cl, plain(cells[2]), A_POST, line))
        for m in re.finditer(r'\\cite(?:\[((?:[^\[\]]|\[[^\]]*\])*)\])?\{([^}]+)\}', cells[2]):
            for key in [k.strip() for k in m.group(2).split(',')]:
                if key == 'cpp23standard':
                    for pos, name, paras in g['std_cites_in'](m.group(1) or '', 0):
                        for p in paras or ['']:
                            q('INSERT INTO posture_exclude_cite VALUES (?,?,?,?,?,?,?)', (i, 'std', name, p, int(std_ok(name, p)), A_POST, line))
                else:
                    q('INSERT INTO posture_exclude_cite VALUES (?,?,?,?,?,?,?)', (i, 'bib', key, m.group(1) or '', 1, A_POST, line))
        for m in re.finditer(r'\\ref\{([^}]+)\}', cells[2]):
            ok = q('SELECT 1 FROM label WHERE label=?', (m.group(1),)).fetchone() is not None
            q('INSERT INTO posture_exclude_cite VALUES (?,?,?,?,?,?,?)', (i, 'ref', m.group(1), '', int(ok), A_POST, line))
        for m in RULE_RE.finditer(cells[2]):
            q('INSERT INTO posture_exclude_cite VALUES (?,?,?,?,?,?,?)', (i, 'rule', NUM[m.group(1) or m.group(2)], '', 1, A_POST, line))
        iid = item('excl:%d' % i, 'Posture', 'posture-exclude', None, A_POST, line, plain(cells[0]))
        if cl:
            relate(iid, cl, 'table', A_POST, line, 'tab:posture-excludes, column Clause')
    # the sentences after the table, and their clause by co-citation
    t = ap.text
    tail = t[t.index('\\end{table}'):]
    off = t.index('\\end{table}')
    k = 0
    for m in re.finditer(r'[^\n]+', tail):
        s = m.group(0)
        if '\\cite' not in s:
            continue
        k += 1
        nid = 'note:%d' % k
        line = ap.line(off + m.start())
        q('INSERT INTO posture_note VALUES (?,?,?,?)', (nid, plain(s)[:300], A_POST, line))
        for cm in re.finditer(r'\\cite\[((?:[^\[\]]|\[[^\]]*\])*)\]\{cpp23standard\}', s):
            for pos, name, paras in g['std_cites_in'](cm.group(1), 0):
                for p in paras or ['']:
                    q('INSERT INTO posture_note_cite VALUES (?,?,?,?)', (nid, name, p, int(std_ok(name, p))))
    # co-citation: a row of tab:transcription (row_cites) or of tab:kernel-conditions (condition_cites) with a clause
    cocite = defaultdict(set)
    for row, name, para in q('SELECT row, std_clause, para FROM row_cites'):
        for (pc,) in q("SELECT a.ref FROM premise p JOIN statement s ON s.id=p.conclusion JOIN statement a ON a.id=p.antecedent "
                       "WHERE s.kind='row' AND s.ref=? AND a.kind='posture'", (str(row),)):
            cocite[(name, para)].add((pc, 'tab:transcription row %s' % row))
        for (sid,) in q("SELECT id FROM statement WHERE kind='row' AND ref=?", (str(row),)):
            mm = re.search(r'\((1a|1b|2a|2b|3)\)', sid)
            if mm:
                cocite[(name, para)].add((mm.group(1), 'tab:transcription row "%s"' % sid[9:]))
    for cid, name, para in q('SELECT condition, std_clause, para FROM condition_cites'):
        for (pc,) in q('SELECT posture_clause FROM condition WHERE id=? AND posture_clause IS NOT NULL', (cid,)):
            cocite[(name, para)].add((pc, 'condition %s' % cid))
    for row, name, para in q("SELECT c.row, c.source, c.para FROM posture_exclude_cite c JOIN posture_exclude e ON e.row=c.row "
                             "WHERE c.kind='std' AND e.clause IS NULL").fetchall():
        for pc, w in sorted(cocite.get((name, para), set())):
            have = q('SELECT evidence FROM posture_exclude_clause WHERE row=? AND clause=?', (row, pc)).fetchone()
            txt = '%s/%s: %s' % (name, para, w)
            if have:
                q('UPDATE posture_exclude_clause SET evidence=? WHERE row=? AND clause=?', (have[0] + '; ' + txt, row, pc))
            else:
                q('INSERT INTO posture_exclude_clause VALUES (?,?,?)', (row, pc, txt))
    for nid, name, para in q('SELECT note, std_clause, para FROM posture_note_cite').fetchall():
        ev = cocite.get((name, para), set())
        by = defaultdict(list)
        for pc, w in ev:
            by[pc].append(w)
        for pc, ws in by.items():
            have = q('SELECT evidence FROM posture_note_clause WHERE note=? AND clause=?', (nid, pc)).fetchone()
            txt = '%s/%s: %s' % (name, para, ', '.join(sorted(set(ws))))
            if have:
                q('UPDATE posture_note_clause SET evidence=? WHERE note=? AND clause=?', (have[0] + '; ' + txt, nid, pc))
            else:
                q('INSERT INTO posture_note_clause VALUES (?,?,?,?)', (nid, pc, 'co-cited', txt))
    # ------------------------------------------------ tab:kernel-absent (three rows, no Clause column)
    fa = TEX[A_FJ]
    for i, (line, cells, group) in enumerate(g['table_rows'](fa, 'tab:kernel-absent'), 1):
        if len(cells) != 2:
            viol('P-table', '%s:%d' % (A_FJ, line), 'tab:kernel-absent row %d has %d cells, not 2' % (i, len(cells)))
        q('INSERT INTO kernel_absent VALUES (?,?,?,?,?)', (i, plain(cells[0]), plain(cells[-1]), A_FJ, line))

    # ------------------------------------------------ containers of a mention
    spans = []   # (rel, a, b, lab, title_end)
    for lab, env, title, rel, line, sp in g['results']:
        for k2, (r, a, b) in enumerate(sp):
            te = a
            if k2 == 0 and title:
                j = TEX[r].text.find('[', a)
                te = g['balanced'](TEX[r].text, j, '[', ']') if 0 <= j < a + 40 else a
            spans.append((r, a, b, lab, te))
    table_at = {}   # (rel, line) -> (label, item id)
    cond_by_line = {l: sid for sid, (t_, k_, f, l, tx) in stmts.items() if k_ == 'condition'}
    row_by_line = {l: sid for sid, (t_, k_, f, l, tx) in stmts.items() if k_ == 'row'}
    plug_by_line = {l: sid for sid, (t_, k_, f, l, tx) in stmts.items() if k_ == 'plug'}
    for lab, by in (('tab:kernel-conditions', cond_by_line), ('tab:transcription', row_by_line), ('tab:plugs', plug_by_line)):
        for line, cells, group in g['table_rows'](fa, lab):
            if line in by:
                table_at[(A_FJ, line)] = (lab, stmt_item(by[line]))
    for line, cells, group in g['table_rows'](TEX[A_LEAN], 'tab:lean'):
        mods = re.findall(r'\\texttt\{([A-Za-z]+)\}', cells[0])
        table_at[(A_LEAN, line)] = ('tab:lean', item('tablean:' + '+'.join(mods), 'FJlt', 'tab:lean row', None, A_LEAN, line, plain(cells[0] + ': ' + cells[1])))
    for line, cells, group in g['table_rows'](ap, 'tab:posture-excludes'):
        table_at[(A_POST, line)] = ('tab:posture-excludes', None)
    for line, cells, group in g['table_rows'](TEX[A_RULES], 'tab:aims'):
        table_at[(A_RULES, line)] = ('tab:aims', None)   # read by columns below
    enum_at = {}
    for rel, pre in ((A_JLT, 'rdcond'), (A_CL, 'clcond')):
        tx = TEX[rel]
        for m in re.finditer(r'\\item\[\(([a-f])\)\]\s*(.*)', tx.text):
            ln = tx.line(m.start())
            head = tx.text[max(0, m.start() - 800):m.start()]
            if pre == 'rdcond' and 'A list of readings is such that' not in head:
                continue
            if pre == 'clcond' and 'A list of clauses is such that' not in head:
                continue
            enum_at[(rel, ln)] = item('%s:%s' % (pre, m.group(1)), TIER_OF_FILE[rel],
                                      'condition on a list of %s' % ('readings' if pre == 'rdcond' else 'clauses'), None, rel, ln, plain(m.group(2)))

    def refs_on(iid, rel, ln):
        for m in re.finditer(r'\\ref\{([^}]+)\}', lines_of(rel)[ln - 1]):
            lab = g['graph_alias'].get(m.group(1), m.group(1))
            if lab in stmts and lab != iid:
                q('INSERT OR IGNORE INTO item_ref VALUES (?,?,?,?)', (iid, lab, rel, ln))

    def container(rel, pos, line):
        best = None
        for r, a, b, lab, te in spans:
            if r == rel and a <= pos <= b and (best is None or b - a < best[1] - best[0]):
                best = (a, b, lab, te)
        if best:
            return stmt_item(best[2]), ('title' if pos < best[3] else 'mention')
        if (rel, line) in table_at:
            lab, iid = table_at[(rel, line)]
            return iid, 'table' if lab in ('tab:kernel-conditions',) else 'mention'
        if (rel, line) in enum_at:
            return enum_at[(rel, line)], 'mention'
        tier = TIER_OF_FILE.get(rel, 'other')
        return item('text:%s:%d' % (rel, line), tier, 'prose', None, rel, line, sentence(rel, line)), 'mention'

    # ------------------------------------------------ mentions in the paper
    for rel, tx in sorted(TEX.items()):
        if rel == S_POST:
            continue          # the rules themselves
        for m in CLAUSE_RE.finditer(tx.text):
            cls = [m.group(1)] + re.findall(r'(1a|1b|2a|2b|3)', m.group(2) or '')
            ln = tx.line(m.start())
            iid, how = container(rel, m.start(), ln)
            if iid is None:
                continue
            for c in cls:
                relate(iid, c, how, rel, ln)
            refs_on(iid, rel, ln)
        for m in RULE_RE.finditer(tx.text):
            ln = tx.line(m.start())
            iid, how = container(rel, m.start(), ln)
            if iid is None:
                continue
            relate(iid, NUM[m.group(1) or m.group(2)], how, rel, ln)
            refs_on(iid, rel, ln)
        for m in GEN_RE.finditer(tx.text):
            ln = tx.line(m.start())
            iid, how = container(rel, m.start(), ln)
            if iid is None:
                continue
            for r in RULES:
                relate(iid, r, how, rel, ln, 'the rules of Section sec:posture, all three')
    # Table 1's Clause column (the same edges as graph's table-clause) and tab:transcription heads "(1b)"
    for sid, (t_, k_, f, l, tx) in stmts.items():
        if k_ == 'condition':
            for (pc,) in q('SELECT posture_clause FROM condition WHERE id=? AND posture_clause IS NOT NULL', (sid[5:],)):
                relate(stmt_item(sid), pc, 'table', f, l, 'tab:kernel-conditions, column Clause')
        if k_ == 'row':
            mm = re.search(r'\((1a|1b|2a|2b|3)\)', sid)
            if mm:
                relate(stmt_item(sid), mm.group(1), 'table', f, l, 'tab:transcription, the name of a condition row')
        if k_ in ('lean', 'lean-aux'):
            mm = re.search(r'Posture\.rule(1a|1b|2a|2b|3)', sid)
            if mm and k_ == 'lean':
                relate(stmt_item(sid), mm.group(1), 'name', f or '', l, 'a theorem of the Lean module Posture named for the clause')
    # tab:aims by columns: Rule n <-> Jlt cell, FJlt cell
    ar = TEX[A_RULES]
    for line, cells, group in g['table_rows'](ar, 'tab:aims'):
        rno = 'R' + plain(cells[0])
        for col, cell in (('Jlt', cells[2]), ('FJlt', cells[3])):
            aid = 'aim:%s:%s' % (plain(cells[0]), col)
            if aid in stmts:
                relate(stmt_item(aid), rno, 'table', A_RULES, line, 'tab:aims, column ' + col)
            for m in re.finditer(r'\\ref\{([^}]+)\}', cell):
                lab = g['graph_alias'].get(m.group(1), m.group(1))
                if lab in stmts:
                    relate(stmt_item(lab), rno, 'table', A_RULES, line, 'tab:aims row %s, column %s' % (rno[1], col))
            for m in re.finditer(r'\\texttt\{([^{}]*)\}', cell):
                res, how_ = g['resolve_lean'](m.group(1).replace('\\_', '_'))
                if res and ('lean:' + res) in stmts:
                    relate(stmt_item('lean:' + res), rno, 'table', A_RULES, line, 'tab:aims row %s, column %s' % (rno[1], col))
    # the caption of tab:aims: the FJlt column reaches the rule also through the Jlt column, by Corollary thm:fjlt:member
    cap = one_line(A_RULES, 'so it has the theorem also as the column of Jlt says', 'tab:aims caption through Jlt')
    if cap and 'thm:fjlt:member' in stmts:
        for line, cells, group in g['table_rows'](ar, 'tab:aims'):
            fj_items = ['aim:%s:FJlt' % plain(cells[0])]
            fj_items += [g['graph_alias'].get(m.group(1), m.group(1)) for m in re.finditer(r'\\ref\{([^}]+)\}', cells[3])]
            for m in re.finditer(r'\\texttt\{([^{}]*)\}', cells[3]):
                res, how_ = g['resolve_lean'](m.group(1).replace('\\_', '_'))
                if res:
                    fj_items.append('lean:' + res)
            for sid in fj_items:
                if sid in stmts:
                    q('INSERT OR IGNORE INTO item_ref VALUES (?,?,?,?)', (stmt_item(sid), 'thm:fjlt:member', A_RULES, cap))
    g['posture_cond_through'] = one_line(A_FJ, 'The condition reaches it also through Jlt', 'the Clause column through Jlt')
    # the grammar: what it leaves out, by the rows of tab:posture-excludes (a-fjlt.tex, app:grammar)
    gl = one_line(A_FJ, 'lists what the grammar leaves out because it breaks a clause of a rule', 'grammar')
    if gl:
        gid = item('grammar', 'FJlt', 'figure', None, S_FJ, None, 'the grammar of Figure fig:kernel-syntax')
        for row, cl in q('SELECT row, clause FROM posture_exclude WHERE clause IS NOT NULL').fetchall():
            relate(gid, cl, 'table', A_FJ, gl, 'through row %d of tab:posture-excludes' % row)
    # the row names of the linter's --fjlt mode
    src = '\n'.join(lines_of(LINT_REL))
    rows_of = {}
    for lab, rel in (('tab:posture-excludes', A_POST), ('tab:kernel-absent', A_FJ), ('tab:kernel-notyet', A_FJ)):
        rows_of[lab] = [(plain(c[0]), plain(c[1]) if lab == 'tab:posture-excludes' else None) for _, c, _ in g['table_rows'](TEX[rel], lab)]
    for m in re.finditer(r'constexpr const char\*\s+(k\w+)\s*=\s*((?:"(?:[^"\\]|\\.)*"\s*)+);', src):
        text = ''.join(re.findall(r'"((?:[^"\\]|\\.)*)"', m.group(2)))
        mm = re.match(r'(tab:[\w-]+): (.*)', text)
        if not mm:
            continue
        lab, body = mm.group(1), mm.group(2)
        cm = re.search(r'\((1a|1b|2a|2b|3)\)\s*$', body)
        cl = cm.group(1) if cm else None
        words = _norm(re.sub(r'\s*\([^)]*\)\s*$', '', body))
        hit = [(rt, rc) for rt, rc in rows_of.get(lab, []) if _norm(rt).startswith(words[:25]) or words.startswith(_norm(rt)[:25])]
        line = src[:m.start()].count('\n') + 1
        q('INSERT INTO lint_row VALUES (?,?,?,?,?,?,?,?)', (m.group(1), lab, body, cl, hit[0][0] if len(hit) == 1 else None,
                                                             hit[0][1] if len(hit) == 1 else None, LINT_REL, line))
        if cl:
            iid = item('lint:' + m.group(1), 'FJlt', 'linter row name', None, LINT_REL, line, text)
            relate(iid, cl, 'mention', LINT_REL, line, 'the --fjlt mode names a row of %s' % lab)
    # ------------------------------------------------ hand data: Jlt relations, attachments
    for iid, tgt, how, rel, frag, note in JLT_HAND:
        ln = one_line(rel, frag, '%s -> %s' % (iid, tgt))
        if ln is None:
            continue
        if iid in stmts:
            stmt_item(iid)
        elif iid not in items:
            item(iid, TIER_OF_FILE[rel], 'prose', None, rel, ln, sentence(rel, ln))
        relate(iid, tgt, how, rel, ln, note)
    for (rel, frag), ats in ATTACH.items():
        ln = one_line(rel, frag, 'attach')
        if ln is None:
            continue
        iid = 'text:%s:%d' % (rel, ln)
        if iid not in items:
            # the sentence sits inside a statement, a row or an enumeration: attach that container instead
            viol('P-hand', '%s:%d' % (rel, ln), 'attachment for a line that carries no prose item: "%s"' % frag[:60])
            continue
        for st, how, note in ats:
            if st not in stmts:
                viol('P-hand', '%s:%d' % (rel, ln), 'attachment to %s, which is no statement' % st)
                continue
            q('INSERT OR IGNORE INTO item_link VALUES (?,?,?,?)', (iid, st, how, note))
    # ------------------------------------------------ inherited: a Jlt statement resting on a Jlt statement with a relation
    par = defaultdict(set)
    for c, a in q('SELECT conclusion, antecedent FROM premise'):
        par[c].add(a)
    direct = defaultdict(set)
    for it, tgt, how in q("SELECT r.item, r.target, r.how FROM rule_relation r JOIN tier_item i ON i.id=r.item "
                          "WHERE i.tier='Jlt' AND i.statement IS NOT NULL AND r.how NOT IN ('inferred','membership') "
                          "AND r.note NOT LIKE '%column FJlt%'"):
        direct[it].add(tgt)
    jlt_st = {sid for sid, (t_, k_, f, l, tx) in stmts.items() if t_ == 'Jlt' and k_ in ('result', 'definition', 'criterion')}
    for sid in sorted(jlt_st):
        seen, dq, got = {sid}, deque([(sid, [])]), {}
        while dq:
            u, path = dq.popleft()
            for a in par.get(u, ()):
                if a in seen or a not in jlt_st:
                    continue
                seen.add(a)
                for tgt in direct.get(a, ()):
                    got.setdefault(tgt, path + [a])
                dq.append((a, path + [a]))
        for tgt, path in got.items():
            if tgt in direct.get(sid, set()):
                continue
            stmt_item(sid)
            f, l = stmts[sid][2], stmts[sid][3]
            relate(sid, tgt, 'inherited', f, l, 'rests on ' + ' <- '.join(path))
    db.commit()
    g['posture_par'] = par


def _covers(bt, t):
    """level at which a bridge's target bt covers the FJlt relation's target t, or None."""
    if bt == t:
        return 'clause' if t in RULE_OF or RULES.get(t) == [t[1:]] else 'rule'
    if bt in RULES and RULES[bt] == [t] or t in RULES and RULES[t] == [bt]:
        return 'clause'          # Rule 3 has the one clause (3)
    if bt in RULES and t in RULES[bt]:
        return 'rule'
    if t in RULES and bt in RULES[t]:
        return 'clause of the rule'
    return None


def checks(g):
    db, viol = g['db'], g['viol']
    q = db.execute
    par = g['posture_par']
    kid = defaultdict(set)
    for c, ants in par.items():
        for a in ants:
            kid[a].add(c)
    bridges = defaultdict(list)   # statement -> [(target, how, file, line)]
    for it, tgt, how, f, l in q("SELECT r.item, r.target, r.how, r.file, r.line FROM rule_relation r JOIN tier_item i ON i.id=r.item "
                                "WHERE i.statement IS NOT NULL AND r.note NOT LIKE '%%column FJlt%%' AND (i.tier='Jlt' OR i.id IN (%s))" % ','.join('?' * len(BRIDGE_EXTRA)), BRIDGE_EXTRA):
        bridges[it].append((tgt, how, f, l))

    def path(src, dst, nxt):
        seen, dq = {src: None}, deque([src])
        while dq:
            u = dq.popleft()
            if u == dst:
                p = [u]
                while seen[p[-1]] is not None:
                    p.append(seen[p[-1]])
                return list(reversed(p))
            for v in nxt.get(u, ()):
                if v not in seen:
                    seen[v] = u
                    dq.append(v)
        return None

    def best_bridge(X, T, member):
        """best bridge at one edge and best by a directed path, from statement X; member: only thm:fjlt:member
        (True) or only Jlt statements (False).  Key: level (clause before rule), then the rank of how."""
        one, far = [], []
        for B, rels in bridges.items():
            if B == X or (B in BRIDGE_EXTRA) != member:
                continue
            for bt, how, f, l in rels:
                lev = _covers(bt, T)
                if not lev:
                    continue
                key = (0 if lev == 'clause' else 1, RANK[how])
                desc = '%s [%s %s at %s:%s]' % (B, how, bt, os.path.basename(f), l)
                if B in par.get(X, ()) or X in par.get(B, ()):
                    one.append((key, desc, lev, how, 'one edge: %s %s %s' % (X, '<-' if B in par.get(X, ()) else '->', B)))
                else:
                    p = path(X, B, par) or path(X, B, kid)
                    if p:
                        far.append((len(p), key, desc, lev, how, ' -> '.join(p)))
        return (min(one) if one else None), (min(far) if far else None)

    par_ties, par_line = defaultdict(set), None
    for it_, tgt, l_ in q("SELECT item, target, line FROM rule_relation WHERE note LIKE 'par:criteria:clauses%'"):
        par_ties[tgt].add(it_)
        par_line = l_
    cond_clause = {'cond:' + c: pc for c, pc in q('SELECT id, posture_clause FROM condition')}
    cond_line = g.get('posture_cond_through')
    VERD = {0: 'through Jlt', 1: 'through Jlt', 2: 'through Jlt, inherited', 3: 'membership only', 4: 'inferred only'}
    rows = q("SELECT r.item, r.target, r.how, r.file, r.line, i.statement FROM rule_relation r JOIN tier_item i ON i.id=r.item "
             "WHERE i.tier='FJlt' ORDER BY r.item, r.target").fetchall()
    for it, T, how, f, l, st in rows:
        starts = [(st, 'is')] if st else [(s_, h) for s_, h in q('SELECT statement, how FROM item_link WHERE item=?', (it,))]
        res = {}
        for member in (False, True):
            b1, bf, lh = None, None, None
            for s_, h in starts:
                o, fr = best_bridge(s_, T, member)
                if o and (b1 is None or o[0] < b1[0]):
                    b1, lh = o, h
                if fr and (bf is None or fr[:2] < bf[:2]):
                    bf = fr
            res[member] = (b1, bf, lh)
        (j1, jf, jh), (m1, mf, mh) = res[False], res[True]
        # a \ref on the line of the mention, to a Jlt statement with the relation: one edge, said beside the clause
        if not j1:
            for (R, rl) in q('SELECT statement, line FROM item_ref WHERE item=? AND file=?', (it, f)):
                for bt, bhow, f2, l2 in bridges.get(R, []):
                    lev = _covers(bt, T)
                    if lev and RANK[bhow] <= 1 and R not in BRIDGE_EXTRA:
                        cand = ((0 if lev == 'clause' else 1, RANK[bhow]), '%s [%s %s at %s:%s]' % (R, bhow, bt, os.path.basename(f2), l2),
                                lev, bhow, 'cited beside the clause at %s:%s' % (os.path.basename(f), rl))
                        if j1 is None or cand[0] < j1[0]:
                            j1, jh = cand, 'is'
        # through the criteria: the item reaches thm:fjlt:member (for a condition with a Clause, by the sentence
        # before tab:kernel-conditions), and par:criteria:clauses ties a criterion or def:coherent to the clause
        crit = None
        if not j1:
            ties = sorted({c for tt in ([T] + RULES.get(T, [])) for c in par_ties.get(tt, ())})
            if ties:
                # a condition row of tab:transcription is its row of Table 1 (condition_alias), and a \ref to
                # Corollary thm:fjlt:member on the line of the mention reaches it at one step
                alias = [('cond:' + c, 'alias') for (c,) in q("SELECT condition FROM condition_alias WHERE source='transcription' "
                                                               "AND condition IS NOT NULL AND (? = 'row:cond:' || alias OR ? = 'row:cond:' || alias || ' (' || posture_clause || ')')", (it, it))]
                refs = {R for (R,) in q('SELECT statement FROM item_ref WHERE item=? AND file=?', (it, f))}
                if 'thm:fjlt:member' in refs:
                    crit = (', '.join('thm:fjlt:member -> ' + c for c in ties), 'Corollary thm:fjlt:member cited beside the clause')
                for s_, h in ([] if crit else starts + alias):
                    how_reach = None
                    if s_ in cond_clause and cond_line and cond_clause[s_]:
                        how_reach = 'said at a-fjlt.tex:%d (the Clause column reaches its clause also through Jlt)%s' % (
                            cond_line, ', the row being %s of Table 1' % s_ if h == 'alias' else '')
                    else:
                        pth = path(s_, 'thm:fjlt:member', kid)
                        if pth:
                            how_reach = 'by the path ' + ' -> '.join(pth)
                    if how_reach is None and 'def:coherent' in ties:
                        pth = path(s_, 'def:coherent', par)
                        if pth:
                            crit = ('def:coherent', 'by the path ' + ' -> '.join(pth))
                            break
                    if how_reach:
                        crit = (', '.join('thm:fjlt:member -> ' + c for c in ties), how_reach)
                        break
        if j1:
            verdict = VERD[j1[0][1]]
            via, lev, link = j1[1], j1[2], j1[4] + ('' if jh in (None, 'is') else ' (item attached by %s)' % jh)
        elif crit:
            verdict = 'through Jlt, by the criteria'
            via, lev, link = crit[0] + ' [par:criteria:clauses, 2-jlt.tex:%s]' % par_line, 'clause', crit[1]
        elif m1:
            verdict = 'through thm:fjlt:member'
            via, lev, link = m1[1], m1[2], m1[4] + ('' if mh in (None, 'is') else ' (item attached by %s)' % mh)
        else:
            verdict, via, lev, link = 'direct only', None, None, None
        reach = []
        if jf:
            reach.append('to a Jlt statement by a path of %d: %s, %s' % (jf[0], jf[2], jf[5]))
        if mf and not m1:
            reach.append('to thm:fjlt:member by a path of %d: %s' % (mf[0], mf[5]))
        if not starts:
            link = (link + ' (the item is attached to no statement)') if link else 'no statement: the item is attached to none'
        q('INSERT INTO fjlt_through VALUES (?,?,?,?,?,?,?,?,?)', (it, T, f, l, verdict, via, lev, link, ' | '.join(reach) or None))
        if verdict == 'direct only':
            viol('P-through', '%s:%s' % (f, l), '%s -> %s (%s): no Jlt statement and not thm:fjlt:member at one edge%s' % (
                it, T, how, '; reach ' + ' | '.join(reach) if reach else '; none by a path either'))
    # converse: clauses with no Jlt statement, rows of tab:posture-excludes whose clause has none
    for c in CLAUSES:
        js = q("SELECT DISTINCT r.item, r.how FROM rule_relation r JOIN tier_item i ON i.id=r.item WHERE i.tier='Jlt' "
               "AND (r.target=? OR r.target=?)", (c, RULE_OF[c])).fetchall()
        spec = [x for x in js if x[1] not in ('membership', 'inferred', 'inherited')]
        at = (c, 'R3') if c == '3' else (c, c)   # Rule 3 is its one clause
        atc = [x for x in spec if q('SELECT target FROM rule_relation WHERE item=? AND target IN (?,?) AND how NOT IN '
                                    "('membership','inferred','inherited')", (x[0],) + at).fetchone()]
        stat = [x for x in atc if q('SELECT statement FROM tier_item WHERE id=?', (x[0],)).fetchone()[0]]
        if not stat:
            viol('P-jlt-gap', c, 'clause %s: no Jlt statement relates to the clause itself (%d at the rule, %d in prose or an enumeration, '
                 '%d only inferred/inherited/by membership)' % (c, len([x for x in spec if x not in atc]), len(atc), len(js) - len(spec)))
        for row, txt in q('SELECT row, text FROM posture_exclude WHERE clause=?', (c,)):
            if not stat:
                viol('P-jlt-gap', 'tab:posture-excludes row %d' % row, '"%s" (%s): no Jlt statement at the clause' % (txt[:60], c))
    # the linter's row names against the tables
    for name, lab, body, cl, rt, rc, f, l in q('SELECT * FROM lint_row'):
        if rt is None:
            viol('P-lint', '%s:%d' % (f, l), '%s names "%s" of %s, which matches no row (or several)' % (name, body[:60], lab))
        elif lab == 'tab:posture-excludes' and cl != rc:
            viol('P-lint', '%s:%d' % (f, l), '%s gives clause %s, the row gives %s' % (name, cl, rc))
    for row, txt, cl in q('SELECT row, text, clause FROM posture_exclude'):
        if not q('SELECT 1 FROM lint_row WHERE row_text=?', (txt,)).fetchone():
            viol('P-lint', 'tab:posture-excludes row %d' % row, '"%s" (%s) is named by no row name of the linter' % (txt[:60], cl))
    # forms.py's fragments
    import forms
    for lab, d, rel in (('tab:posture-excludes', forms.EXCLUDES_SPEAK, A_POST), ('tab:kernel-absent', forms.ABSENT_SPEAK, A_FJ)):
        rows_ = g['table_rows'](g['TEX'][rel], lab)
        for k in d:
            n = sum(1 for _, c, _ in rows_ if k in c[0])
            if n != 1:
                viol('P-speak', lab, 'forms.py key "%s" matches %d rows' % (k, n))
        for line, c, _ in rows_:
            if not any(k in c[0] for k in d):
                viol('P-speak', '%s:%d' % (rel, line), 'row not judged in forms.py')
    db.commit()


CHECKS = [
    ('P-table', 'tab:posture-excludes and tab:kernel-absent read as expected'),
    ('P-hand', 'hand-read edges of posture.py still match the text'),
    ('P-through', 'FJlt relation to a posture clause with no path through Jlt: none at one edge, none by the criteria (listed, soft)'),
    ('P-jlt-gap', 'posture clause, or row of tab:posture-excludes, with no Jlt statement at the clause (listed, soft)'),
    ('P-lint', 'row names of the linter vs the rows of the tables (listed, soft)'),
    ('P-speak', 'forms.py judgements of tab:posture-excludes and tab:kernel-absent match one row each'),
]


def report(g, out):
    q = g['db'].execute
    out.append('POSTURE: tab:posture-excludes (a-posture.tex), its citations, and the standard through each clause')
    for row, txt, cl, line in q('SELECT row, text, clause, line FROM posture_exclude ORDER BY row'):
        cs = ', '.join('%s:%s%s%s' % (k, s, '/' + p if p else '', '' if ok else ' (UNRESOLVED)') for k, s, p, ok in
                       q('SELECT kind, source, para, resolves FROM posture_exclude_cite WHERE row=?', (row,)))
        out.append('  %d %-3s l.%-3d %-60s %s' % (row, cl or '-', line, txt[:60], cs or '-'))
        for c2, ev in q('SELECT clause, evidence FROM posture_exclude_clause WHERE row=?', (row,)):
            out.append('        clause %s by co-citation: %s' % (c2, ev[:300]))
    for nid, txt, line in q('SELECT id, text, line FROM posture_note'):
        cs = ', '.join('%s%s' % (n, '/' + p if p else '') for n, p in q('SELECT std_clause, para FROM posture_note_cite WHERE note=?', (nid,)))
        cl = '; '.join('%s by co-citation (%s)' % (c, e) for c, e in q('SELECT clause, evidence FROM posture_note_clause WHERE note=?', (nid,)))
        out.append('  %s l.%d %s | %s | clause: %s' % (nid, line, txt[:70], cs, cl or 'none found'))
    out.append('  clause -> standard (view clause_std): ' + '; '.join('%s: %s' % (c, ', '.join(s)) for c, s in
               ((c, sorted({'%s%s' % (n, '/' + p if p else '') for n, p in q('SELECT std_clause, para FROM clause_std WHERE clause=?', (c,))})) for c in CLAUSES)))
    out.append('  tab:kernel-absent: ' + '; '.join('%d l.%d %s' % r for r in q('SELECT row, line, text FROM kernel_absent')))
    out.append('')
    out.append('POSTURE: relations to the clauses, by clause and tier (how: mention/title/table/name said, composed = two said sentences, '
               'inherited = rests on such a Jlt statement, membership = Definition Jlt, inferred = judgement)')
    for c in CLAUSES + list(RULES):
        out.append('  %s' % c)
        for tier in ('Jlt', 'FJlt', 'linter', 'other'):
            rs = q('SELECT r.item, r.how, r.file, r.line FROM rule_relation r JOIN tier_item i ON i.id=r.item WHERE r.target=? AND i.tier=? '
                   'ORDER BY r.item', (c, tier)).fetchall()
            if rs:
                out.append('    %-6s %s' % (tier, '; '.join('%s (%s, %s:%s)' % (i, h, os.path.basename(f), l) for i, h, f, l in rs)))
    out.append('')
    out.append('POSTURE: P-through, each FJlt relation (verdict | via a Jlt statement at one edge | the edge | by a path)')
    for it, T, f, l, v, via, lev, link, reach in q('SELECT * FROM fjlt_through ORDER BY verdict, target, item'):
        out.append('  %-18s %-3s %-44s %s:%s' % (v, T, it[:44], os.path.basename(f), l))
        if via:
            out.append('      via %s (%s); %s' % (via, lev, link))
        if reach:
            out.append('      reach: %s' % reach[:300])
    out.append('  by verdict: ' + ', '.join('%s %d' % r for r in q('SELECT verdict, count(*) FROM fjlt_through GROUP BY verdict')))
    out.append('')
    out.append('POSTURE: the linter\'s row names (fjlt.cpp)')
    for name, lab, body, cl, rt, rc, f, l in q('SELECT * FROM lint_row ORDER BY line'):
        out.append('  %-14s l.%-4d %-22s %-4s -> %s' % (name, l, lab, cl or '', (rt or 'NO ROW')[:70]))
    out.append('')
