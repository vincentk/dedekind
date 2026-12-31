"""The implication graph: one table `statement`, one table `premise`, the sites of
Figure 1, and the (rule, variant) keys of the Lean constructors.  Called by
build.py after the extraction (graph.build(globals())) and before the checks.
The earlier edge tables (uses, result_cites_result, result_cites_lean,
row_needs, condition_field_all, condition_field) are dropped and re-made as
views over premise.
"""
import os
import re
from collections import defaultdict

import prop1
import forms

RANK = {'mechanised': 3, 'paper': 2, 'argued': 1}

SITES = [
    # id, kind, source, target, label
    ('Cpp23', 'object', None, None, 'C++23'),
    ('Posture', 'object', None, None, 'Posture'),
    ('Jlt', 'object', None, None, 'Jlt'),
    ('FJlt', 'object', None, None, 'FJlt'),
    ('resolved', 'object', None, None, 'resolved program'),
    ('term', 'object', None, None, 'term'),
    ('tree', 'object', None, None, 'tree'),
    ('SystemF', 'object', None, None, 'System F'),
    ('value', 'object', None, None, 'value'),
    ('executable', 'object', None, None, 'executable'),
    ('rules', 'arrow', 'Posture', 'Cpp23', 'rules'),
    ('criteria', 'arrow', 'Jlt', 'Posture', 'criteria'),
    ('admitted', 'arrow', 'FJlt', 'Jlt', 'admitted'),
    ('translate', 'arrow', 'Cpp23', 'resolved', 'translate'),
    ('execute', 'arrow', 'resolved', 'value', 'execute'),
    ('parse', 'arrow', 'resolved', 'term', 'parse'),
    ('clauses', 'arrow', 'term', 'SystemF', 'clauses'),
    ('eval', 'arrow', 'SystemF', 'value', 'eval'),
    ('translate_FJlt', 'arrow', 'FJlt', 'tree', 'translate_FJlt'),
    ('execute_FJlt', 'arrow', 'tree', 'value', 'execute_FJlt'),
    ('clang', 'arrow', 'Cpp23', 'executable', 'clang++'),
    ('run', 'arrow', 'executable', 'value', 'run'),
    ('jlt_term', 'arrow', 'Jlt', 'term', '(unlabelled)'),
    ('tree_term', 'arrow', 'tree', 'term', '(unlabelled, hook)'),
    ('readings', 'cell', 'resolved', 'SystemF', 'readings'),
    ('Lean', 'cell', 'tree', 'SystemF', 'Lean'),
    ('assumed', 'cell', 'resolved', 'value', 'assumed'),
]

SCHEMA = '''
CREATE TABLE site (
  id      TEXT PRIMARY KEY,
  kind    TEXT NOT NULL CHECK (kind IN ('object','arrow','cell')),
  source  TEXT REFERENCES site(id),
  target  TEXT REFERENCES site(id),
  label   TEXT NOT NULL,
  CHECK ((kind = 'object') = (source IS NULL))
);
CREATE TABLE statement (
  id          TEXT PRIMARY KEY,
  kind        TEXT NOT NULL CHECK (kind IN ('posture','criterion','condition','field','plug',
                                            'rule','row','result','definition','lean','lean-aux','aim','form','meaning','criterion-at-form','hypothesis')),
  tier        TEXT NOT NULL CHECK (tier IN ('C++23','Posture','Jlt','FJlt','System F')),
  support     TEXT NOT NULL CHECK (support IN ('mechanised','paper','argued','cited','definition',
                                               'standard','asked')),
  support_read TEXT NOT NULL,            -- where the support was read: file:line "words", or 'not stated ...'
  ref         TEXT,                      -- the native key: C11, ok, 3 (plug), row id, label, Lean name, ...
  site        TEXT REFERENCES site(id),  -- one site of Figure 1; NULL: none or several (see statement_site)
  source_file TEXT NOT NULL,
  source_line INTEGER,
  text        TEXT NOT NULL
);
CREATE TABLE statement_site (            -- every site of a statement; more than one = composite / several cells
  statement TEXT NOT NULL REFERENCES statement(id),
  site      TEXT NOT NULL REFERENCES site(id),
  PRIMARY KEY (statement, site)
);
CREATE TABLE premise (
  conclusion  TEXT NOT NULL REFERENCES statement(id),
  antecedent  TEXT NOT NULL REFERENCES statement(id),
  how         TEXT NOT NULL CHECK (how IN ('lean-uses','lean-in-statement','lean-in-proof',
                  'ref-in-statement','ref-in-proof','mention-in-statement','mention-in-proof',
                  'lean-doc','table-clause','table-needs','table-proof','table-cell','prose','inferred','rule-form','mention','row-rule','evidence')),
  source_file TEXT NOT NULL,
  source_line INTEGER,
  note        TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (conclusion, antecedent),
  CHECK (conclusion <> antecedent)
);
CREATE TABLE premise_also (              -- a second reading of an edge already in premise (other how/line)
  conclusion TEXT NOT NULL, antecedent TEXT NOT NULL, how TEXT NOT NULL,
  source_file TEXT NOT NULL, source_line INTEGER, note TEXT NOT NULL DEFAULT '',
  FOREIGN KEY (conclusion, antecedent) REFERENCES premise(conclusion, antecedent)
);
CREATE TABLE reach (                     -- input kinds among the transitive antecedents (and the statement itself)
  statement TEXT NOT NULL REFERENCES statement(id),
  input_kind TEXT NOT NULL CHECK (input_kind IN ('standard','posture','criterion','form','definition','cited')),
  PRIMARY KEY (statement, input_kind)
);
CREATE TABLE provenance (                -- where a definition or a cited theorem comes from; not a logical premise
  statement TEXT NOT NULL REFERENCES statement(id),
  source    TEXT NOT NULL,               -- a statement id, std:<clause>, bib:<key>, label:<figure/table/equation/section>
  how       TEXT NOT NULL CHECK (how IN ('std-clause','cite','ref','ref-other','mention')),
  resolves  INTEGER NOT NULL,            -- 1 if the source exists (statement, clause of N4950, bib key, label)
  file TEXT NOT NULL, line INTEGER NOT NULL
);
CREATE TABLE meaning (                   -- form -> clause of the meaning: a function, injective
  form   TEXT PRIMARY KEY REFERENCES statement(id),
  clause TEXT NOT NULL UNIQUE REFERENCES statement(id)
);
CREATE TABLE meaning_violations (form TEXT, clause TEXT, reason TEXT);
CREATE TABLE record_of (                 -- form -> the record rec(.) a use passes for it
  form TEXT REFERENCES statement(id), clause TEXT NOT NULL REFERENCES statement(id)
);
CREATE TABLE hypothesis (                -- a hypothesis of a cited theorem, as the paper words it
  id TEXT PRIMARY KEY REFERENCES statement(id),
  theorem TEXT NOT NULL REFERENCES statement(id),
  text TEXT NOT NULL, file TEXT NOT NULL, line INTEGER NOT NULL
);
CREATE TABLE discharges (
  hypothesis TEXT NOT NULL REFERENCES hypothesis(id),
  tier TEXT NOT NULL CHECK (tier IN ('FJlt','Jlt')),
  by_statement TEXT REFERENCES statement(id),   -- NULL: the paper names nothing
  file TEXT, line INTEGER,
  said_or_inferred TEXT NOT NULL CHECK (said_or_inferred IN ('said','inferred','none')),
  note TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (hypothesis, tier, by_statement)
);
CREATE TABLE rule_key (                  -- (rule, variant) -> Lean constructor: a function, injective
  rule    TEXT NOT NULL,
  variant TEXT NOT NULL,
  ctor    TEXT NOT NULL UNIQUE REFERENCES lean_decl(name),
  statement TEXT NOT NULL UNIQUE REFERENCES statement(id),
  doc_line INTEGER NOT NULL,
  PRIMARY KEY (rule, variant)
);
CREATE TABLE ctor_mark (                 -- every constructor of a judgement inductive and how its doc marks it
  ctor TEXT PRIMARY KEY REFERENCES lean_decl(name),
  inductive TEXT NOT NULL,
  mark TEXT NOT NULL CHECK (mark IN ('rule','not-in-figures','unmarked')),
  also TEXT NOT NULL DEFAULT '',          -- further rules its doc names in bold
  doc_line INTEGER NOT NULL
);
CREATE TABLE row_key (                   -- the keys whose constructor a row of tab:transcription lists
  row INTEGER NOT NULL REFERENCES transcription_row(id),
  rule TEXT NOT NULL, variant TEXT NOT NULL,
  FOREIGN KEY (rule, variant) REFERENCES rule_key(rule, variant),
  PRIMARY KEY (row, rule, variant)
);
'''

VIEWS = '''
CREATE VIEW uses AS
  SELECT s.ref AS lean_theorem, a.ref AS admitted_field, p.note AS how
  FROM premise p JOIN statement s ON s.id = p.conclusion JOIN statement a ON a.id = p.antecedent
  WHERE p.how = 'lean-uses';
CREATE VIEW result_cites_lean AS
  SELECT s.ref AS result, a.ref AS lean_decl FROM premise p
  JOIN statement s ON s.id = p.conclusion JOIN statement a ON a.id = p.antecedent
  WHERE p.how IN ('lean-in-statement','lean-in-proof');
CREATE VIEW result_cites_result AS
  SELECT s.ref AS result, a.ref AS cited, p.source_file AS file, p.source_line AS line FROM premise p
  JOIN statement s ON s.id = p.conclusion JOIN statement a ON a.id = p.antecedent
  WHERE s.kind = 'result' AND a.kind = 'result' AND p.how IN ('ref-in-statement','ref-in-proof');
CREATE VIEW condition_field_all AS
  SELECT DISTINCT a.ref AS condition, s.ref AS field FROM premise p
  JOIN statement s ON s.id = p.conclusion JOIN statement a ON a.id = p.antecedent WHERE p.how = 'lean-doc';
CREATE VIEW row_needs AS
  SELECT CAST(s.ref AS INTEGER) AS row,
         CASE WHEN a.kind = 'condition' THEN a.ref END AS condition,
         CASE WHEN a.kind = 'plug' THEN CAST(a.ref AS INTEGER) END AS plug,
         CASE WHEN a.kind = 'posture' THEN a.ref END AS posture_clause,
         p.how AS phrase
  FROM premise p JOIN statement s ON s.id = p.conclusion JOIN statement a ON a.id = p.antecedent
  WHERE s.kind = 'row';
CREATE VIEW rule_needs AS
  SELECT DISTINCT rr.rule, n.condition, n.plug, n.posture_clause FROM row_rule rr JOIN row_needs n ON n.row = rr.row;
'''


def build(g):
    db = g['db']
    TEX = g['TEX']
    PAPER = g['PAPER']
    LEANDIR = g['LEANDIR']
    decls = g['decls']
    viol = g['viol']
    suffix = g['suffix']
    out_notes = []
    g['graph_notes'] = out_notes

    raw_lines = {}

    def lines_of(rel):
        if rel not in raw_lines:
            p = os.path.join(PAPER, rel)
            raw_lines[rel] = open(p, encoding='utf-8').read().split('\n')
        return raw_lines[rel]

    def find_line(rel, frag):
        hits = [i for i, ln in enumerate(lines_of(rel), 1) if frag in ln]
        return hits

    # the old edge tables go; their names come back as views over premise
    old_needs = db.execute('SELECT row, condition, plug, posture_clause, phrase FROM row_needs').fetchall()
    old_cf = db.execute('SELECT condition, field FROM condition_field_all').fetchall()
    db.executescript('''DROP VIEW rule_needs; DROP VIEW rule_cites;
        DROP TABLE row_needs; DROP TABLE uses; DROP TABLE result_cites_result; DROP TABLE result_cites_lean;
        DROP TABLE condition_field_all; DROP TABLE condition_field;''')
    db.executescript('''CREATE VIEW rule_cites AS
  SELECT DISTINCT rr.rule, rc.std_clause, rc.para FROM row_rule rr JOIN row_cites rc ON rc.row = rr.row
  WHERE rc.col = 'clauses';''')
    db.executescript(SCHEMA)
    for s in SITES:
        db.execute('INSERT INTO site VALUES (?,?,?,?,?)', s)

    def stmt(id_, kind, tier, support, read, ref, sites, file, line, text):
        site = sites[0] if len(sites) == 1 else None
        db.execute('INSERT INTO statement VALUES (?,?,?,?,?,?,?,?,?,?)',
                   (id_, kind, tier, support, read, ref, site, file, line, text))
        for s in sites:
            db.execute('INSERT INTO statement_site VALUES (?,?)', (id_, s))

    edges_seen = {}

    def edge(concl, ante, how, file, line, note=''):
        if concl == ante:
            return
        key = (concl, ante)
        if key in edges_seen:
            db.execute('INSERT INTO premise_also VALUES (?,?,?,?,?,?)', (concl, ante, how, file, line, note))
            return
        try:
            db.execute('INSERT INTO premise VALUES (?,?,?,?,?,?)', (concl, ante, how, file, line, note))
            edges_seen[key] = how
        except Exception as e:  # FK failure: reported
            viol('G-key', '%s:%s' % (file, line), 'edge %s -> %s (%s) does not resolve: %s' % (ante, concl, how, e))

    # ---------------------------------------------------------------- posture, criteria
    for cid, rno, text, file, line in db.execute('SELECT id, rule_no, statement, file, line FROM posture_clause').fetchall():
        stmt('post:' + cid, 'posture', 'Posture', 'definition', '%s:%d (a clause of Definition def:posture)' % (file, line),
             cid, ['rules'], file, line, text)
    jt = TEX['sections/2-jlt.tex']
    for m in re.finditer(r'\(C([123])\)~(.*)', jt.text):
        stmt('crit:C' + m.group(1), 'criterion', 'Jlt', 'definition', '%s:%d (in Definition def:admissible)' % (jt.rel, jt.line(m.start())),
             'C' + m.group(1), ['criteria'], jt.rel, jt.line(m.start()), g['plain'](m.group(2)))

    # ---------------------------------------------------------------- conditions (Table 1), split where two facts
    SPLIT = {'C11': [('a', 'two definitions of a name'), ('b', 'two requirements of a declaration')],
             'C15': [('a', 'sentence 1'), ('b', 'sentence 2')],
             'C18': [('a', 'sentence 1'), ('b', 'sentence 2')]}
    cond_ids = {}   # Table-1 id -> [statement ids]
    fj = g['fj']
    for cid, text, clause, line, raw in g['conds']:
        kind = g['kind_of'][cid]
        parts = SPLIT.get(cid)
        sents = re.split(r'(?<=\.) (?=[A-Z])', text)
        if not parts:
            stmt('cond:' + cid, 'condition', 'FJlt', 'asked', '%s:%d (Table 1, kind %s)' % (fj.rel, line, kind),
                 cid, ['admitted'], fj.rel, line, text)
            cond_ids[cid] = ['cond:' + cid]
            continue
        cond_ids[cid] = []
        for k, (suf, what) in enumerate(parts):
            t = sents[k] if what.startswith('sentence') and len(sents) == len(parts) else '%s [%s]' % (text, what)
            stmt('cond:' + cid + suf, 'condition', 'FJlt', 'asked', '%s:%d (Table 1, kind %s, part %s)' % (fj.rel, line, kind, suf),
                 cid, ['admitted'], fj.rel, line, t)
            cond_ids[cid].append('cond:' + cid + suf)
        if what.startswith('sentence') and len(sents) != len(parts):
            viol('G-split', '%s:%d' % (fj.rel, line), '%s has %d sentences, split expects %d' % (cid, len(sents), len(parts)))
        if clause:
            pass
    for cid, text, clause, line, raw in g['conds']:
        if clause:
            for sid in cond_ids[cid]:
                edge(sid, 'post:' + clause, 'table-clause', fj.rel, line, 'Table 1, column Clause: the condition is what the clause asks at the grammar')

    # ---------------------------------------------------------------- fields of Program.admitted
    inst_rel = 'lean/Jlt/Instances.lean'
    inst_lines = open(os.path.join(LEANDIR, 'Instances.lean'), encoding='utf-8').read().split('\n')
    s0 = next(i for i, ln in enumerate(inst_lines) if ln.startswith('structure Program.admitted'))
    for f, doc in db.execute('SELECT field, doc FROM admitted_field').fetchall():
        ln = next((i + 1 for i in range(s0, len(inst_lines)) if re.match(r'\s+%s\s*:' % re.escape(f), inst_lines[i])), None)
        stmt('field:' + f, 'field', 'FJlt', 'asked', '%s:%s (a field of Program.admitted, a hypothesis)' % (inst_rel, ln),
             f, ['admitted'], inst_rel, ln, doc or '(no bullet)')
    FIELD_PART = {('C11', 'oneType'): ['C11a'], ('C11', 'oneReq'): ['C11b'],
                  ('C15', 'ok'): ['C15a'], ('C15', 'req'): ['C15b'],
                  ('C18', 'sat'): ['C18a', 'C18b']}
    for cid, f in old_cf:
        parts = FIELD_PART.get((cid, f), [cid] if cid not in SPLIT else None)
        if parts is None:
            viol('G-split', inst_rel, 'condition %s maps to field %s, which no part takes' % (cid, f))
            continue
        bl = next((b[2] for b in g['bullets'] if f in b[0]), None)
        for p in parts:
            edge('field:' + f, 'cond:' + p, 'lean-doc', inst_rel, bl, 'the doc comment of Program.admitted')

    # ---------------------------------------------------------------- tab:plugs
    fa = g['fa']
    for i, kind, ordn, cells, line in g['plugs']:
        tr = g['plain'](cells[2])
        if kind.startswith('Reading'):
            sup, why = 'asked', 'a reading supplied'
        elif re.search(r'Proved not to matter', tr):
            sup, why = 'mechanised', 'Treatment: "Proved not to matter (...)"'
        else:
            sup, why = 'argued', 'Treatment states it without a proof or a Lean name' if not re.search(r'\(\w+\.\w+', tr) \
                else 'Treatment states it, with a Lean name for part of it'
        stmt('plug:P%02d' % i, 'plug', 'C++23', sup, '%s:%d (%s; %s)' % (fa.rel, line, kind, why), str(i), ['readings'],
             fa.rel, line, '%s: %s / %s' % (kind, g['plain'](cells[1]), tr))

    # ---------------------------------------------------------------- (rule, variant) keys from the doc comments
    fw_rel = 'lean/Jlt/Featherweight.lean'
    fw = open(os.path.join(LEANDIR, 'Featherweight.lean'), encoding='utf-8').read().split('\n')
    ind = None
    doc = None
    docl = None
    pending = None
    marks = []    # (ctor full, inductive, mark, rule, variant, also, line)
    for i, ln in enumerate(fw, 1):
        m = re.match(r'(?:mutual\s+)?inductive (\w+)', ln.strip())
        if m:
            ind = m.group(1)
        if doc is not None:
            doc += ' ' + ln.strip()
            if '-/' in ln:
                pending, doc = (doc, docl), None
            continue
        if re.match(r'\s*/--', ln):
            doc, docl = ln.strip(), i
            if '-/' in ln:
                pending, doc = (doc, docl), None
            continue
        m = re.match(r'\s*\| (\w+)', ln)
        if m and ind:
            full = [n for n in suffix.get('%s.%s' % (ind, m.group(1)), []) if decls[n][1] == 'constructor']
            if full:
                d = pending[0] if pending else ''
                bold = re.findall(r'\*\*([TEDQ]-[A-Za-z]+)\*\*', d)
                if 'Not in the figures' in d:
                    marks.append((full[0], ind, 'not-in-figures', None, None, '', i))
                elif bold:
                    r = bold[0]
                    after = d.split('**%s**' % r, 1)[1]
                    vm = re.match(r'\s*,\s*([^:.]*?)\s*[:.]', after)
                    variant = re.sub(r'\s+', ' ', vm.group(1)).strip() if vm else 'plain'
                    marks.append((full[0], ind, 'rule', r, variant, ','.join(bold[1:]), i))
                else:
                    marks.append((full[0], ind, 'unmarked', None, None, '', i))
            pending = None
        elif ln.strip() and not ln.strip().startswith('--') and not ln.startswith(' '):
            pending = None
    judg = {ind for _, ind, mk, _, _, _, _ in marks if mk != 'unmarked'}
    rules = g['rules']
    for c, ind, mk, r, v, also, line in marks:
        if ind not in judg:
            continue
        db.execute('INSERT INTO ctor_mark VALUES (?,?,?,?,?)', (c, ind, mk, also, line))
        if mk == 'rule':
            sid = 'rule:%s|%s' % (r, v)
            fig = rules.get(r, (None,))[0]
            site = 'execute_FJlt' if r.startswith('E-') else 'translate_FJlt'
            try:
                stmt(sid, 'rule', 'FJlt', 'definition', '%s:%d (a constructor, a definition)' % (fw_rel, line),
                     c, [site], fw_rel, line, '%s, %s: %s (%s)' % (r, v, c.split('Featherweight.')[-1], fig or 'in no figure'))
                db.execute('INSERT INTO rule_key VALUES (?,?,?,?,?)', (r, v, c, sid, line))
            except Exception as e:
                viol('G-ctor', '%s:%d' % (fw_rel, line), 'key (%s, %s) -> %s: %s' % (r, v, c, e))
    ctor_key = {c: (r, v) for r, v, c in db.execute('SELECT rule, variant, ctor FROM rule_key')}
    g['graph_marks'] = marks
    g['graph_judg'] = judg

    # ---------------------------------------------------------------- rows of tab:transcription
    row_sid = {}
    head_sid = {}
    for rid, ri in g['row_info'].items():
        hid = ('cond:' if ri['kind'] == 'condition' else '') + ri['head']
        sid = 'row:' + hid
        row_sid[rid] = sid
        head_sid[ri['head']] = sid
        stmt(sid, 'row', 'FJlt', 'paper', 'the row of a rule in the proof of prop:transcription (see that result)'
             if ri['kind'] != 'condition' else 'a condition row: where Table 1 stands in the standard (no proof)',
             str(rid), ['readings'], fa.rel, ri['line'],
             '%s | %s | Needs: %s' % (ri['head'], g['plain'](ri['clauses'])[:150], g['plain'](ri['needs'])[:150]))
        for w, res in ri['leans']:
            if res in ctor_key:
                r, v = ctor_key[res]
                db.execute('INSERT OR IGNORE INTO row_key VALUES (?,?,?)', (rid, r, v))

    # ---------------------------------------------------------------- results
    sup_words = [('mechanised', r'[Cc]hecked in Lean|\b(?:is|are|it is) mechanised\b|mechanised in Lean|\bmechanised\b'),
                 ('paper', r'[Oo]n paper'),
                 ('argued', r'\bargued\b')]
    res_spans = {}
    for lab, env, title, rel, line, spans in g['results']:
        res_spans[lab] = (rel, line, spans)
        found = []
        for k, (r, a, b) in enumerate(spans):
            tx = TEX[r]
            for sup, pat in sup_words:
                for m in re.finditer(pat, tx.text[a:b]):
                    found.append((sup, '%s:%d "%s"' % (r, tx.line(a + m.start()), m.group(0))))
        sups = sorted({f[0] for f in found}, key=lambda s: RANK[s])
        if env == 'definition':
            sup, read = 'definition', 'a definition'
        elif env == 'citedtheorem':
            sup, read = 'cited', 'a cited theorem (citedtheorem)'
        elif sups:
            sup = sups[0]
            read = '; '.join(sorted(set(f[1] for f in found)))
            if len(sups) > 1:
                read = 'mixed (%s), weakest taken: ' % '+'.join(reversed(sups)) + read
        elif len(spans) > 1:
            sup, read = 'paper', 'not stated; it has a proof in the paper'
        else:
            sup, read = 'cited', 'not stated; no proof, only citations in its statement'
        if lab in prop1.SUPPORT_NOTE:
            f, frag, note = prop1.SUPPORT_NOTE[lab]
            hits = find_line(f, frag)
            read += ' | %s:%s "%s" (%s)' % (f, hits[0] if hits else '?', frag, note)
        sites = prop1.RESULT_SITES.get(lab, [])
        text = g['plain'](TEX[rel].text[spans[0][1]:spans[0][2]])
        text = re.sub(r'^\\begin\s*', '', text)[:300]
        stmt(lab, 'definition' if env == 'definition' else 'result', 'FJlt' if 'fjlt' in lab or rel.endswith(('2-fjlt.tex', 'a-fjlt.tex')) else
             ('Posture' if rel.endswith(('2-posture.tex', 'a-rules.tex')) else
              ('System F' if rel.endswith('a-fiter.tex') else 'Jlt')),
             sup, read, lab, sites, rel, line, '%s [%s] %s' % (env, title or '', text))

    # ---------------------------------------------------------------- Lean theorems
    lean_files = {}
    for fn in os.listdir(LEANDIR):
        if fn.endswith('.lean'):
            lean_files[fn[:-5]] = open(os.path.join(LEANDIR, fn), encoding='utf-8').read().split('\n')

    def lean_line(n):
        mod = decls[n][0]
        ls = lean_files.get(mod, [])
        comps = n.split('.')
        for k in range(1, len(comps)):
            nm = '.'.join(comps[-k:])
            pat = re.compile(r'^\s*(?:@\[[^\]]*\]\s*)?(?:private\s+|protected\s+)?(?:theorem|lemma)\s+' + re.escape(nm) + r'(?:\s|$|\{|\(|:)')
            for i, ln in enumerate(ls, 1):
                if pat.match(ln):
                    return 'lean/Jlt/%s.lean' % mod, i
        return 'lean/Jlt/%s.lean' % mod, None

    cited = {}
    for rel, line, pos, w, res, how in g['paper_lean']:
        if res and decls[res][1] == 'theorem':
            cited.setdefault(res, (rel, line))
    uses_thms = {t for t, f, h in g['uses_rows'] if decls.get(t, ('', ''))[1] == 'theorem'}
    for n in sorted(set(cited) | uses_thms):
        f, ln = lean_line(n)
        stmt('lean:' + n, 'lean' if n in cited else 'lean-aux', 'FJlt', 'mechanised',
             '%s:%s (a theorem of the Lean development)' % (f, ln), n, [], f, ln,
             n + ('' if n in cited else ' (not cited in the paper)'))
    # lean-uses
    for t, fld, how in g['uses_rows']:
        if decls.get(t, ('', ''))[1] != 'theorem':
            continue
        edge('lean:' + t, 'field:' + fld, 'lean-uses', 'lean/dump.tsv', None, how)
    # Lean theorem -> result
    for lab, (rel, line, spans) in res_spans.items():
        for rel2, l2, pos, w, res, how in g['paper_lean']:
            if not res or decls[res][1] != 'theorem':
                continue
            for k, (r, a, b) in enumerate(spans):
                if rel2 == r and a <= pos <= b:
                    edge(lab, 'lean:' + res, 'lean-in-statement' if k == 0 else 'lean-in-proof', rel2, l2)
    # every label inside a result's statement names it (def:image is def:translation)
    alias = {}
    for lab, (rel, line, spans) in res_spans.items():
        r0, a0, b0 = spans[0]
        for m in re.finditer(r'\\label\{([^}]+)\}', TEX[r0].text[a0:b0]):
            alias[m.group(1)] = lab
    g['graph_alias'] = alias
    env_of = {r[0]: r[1] for r in g['results']}
    g['graph_env_of'] = env_of
    bibfile = os.path.join(PAPER, '..', 'references.bib')
    bibkeys = set(re.findall(r'@\w+\{([^,\s]+),', open(bibfile, encoding='utf-8').read())) if os.path.exists(bibfile) else set()
    labels_all = {r[0] for r in db.execute('SELECT label FROM label')}

    def prov(sid, src, how, ok, f, l):
        db.execute('INSERT INTO provenance VALUES (?,?,?,?,?,?)', (sid, src, how, int(bool(ok)), f, l))
    for lab, (rel, line, spans) in res_spans.items():
        if env_of[lab] not in ('definition', 'citedtheorem'):
            continue
        r, a, b = spans[0]
        tx = TEX[r]
        seg = tx.text[a:b]
        for m in re.finditer(r'\\cite(?:\[((?:[^\[\]]|\[[^\]]*\])*)\])?\{([^}]+)\}', seg):
            l = tx.line(a + m.start())
            for key in [k.strip() for k in m.group(2).split(',')]:
                if key == 'cpp23standard':
                    n0 = 0
                    for pos, name, paras in g['std_cites_in'](m.group(1) or '', 0):
                        n0 += 1
                        prov(lab, 'std:' + name, 'std-clause', db.execute('SELECT 1 FROM std_clause WHERE name=?', (name,)).fetchone(), r, l)
                    if not n0:
                        prov(lab, 'bib:cpp23standard', 'cite', key in bibkeys, r, l)
                else:
                    prov(lab, 'bib:' + key, 'cite', key in bibkeys, r, l)
        for m in re.finditer(r'\\(?:eq)?ref\{([^}]+)\}', seg):
            t = m.group(1)
            l = tx.line(a + m.start())
            if t in alias and alias[t] != lab:
                prov(lab, alias[t], 'ref', 1, r, l)
            elif t not in alias:
                prov(lab, 'label:' + t, 'ref-other', t in labels_all, r, l)
        for m in re.finditer(r'[Cc]lause[s]?~?\(?(1a|1b|2a|2b)\)?', seg):
            prov(lab, 'post:' + m.group(1), 'mention', 1, r, tx.line(a + m.start()))
        for m in re.finditer(r'\\Rule(One|Two|Three)\{\}', seg):
            prov(lab, 'rule:' + m.group(1), 'mention', 1, r, tx.line(a + m.start()))
    # result -> result, and mentions of posture clauses and criteria (edges into a definition go to provenance)
    for lab, (rel, line, spans) in res_spans.items():
        if env_of[lab] == 'definition':
            continue
        for k, (r, a, b) in enumerate(spans):
            tx = TEX[r]
            seg = tx.text[a:b]
            for m in re.finditer(r'\\(?:eq)?ref\{([^}]+)\}', seg):
                if m.group(1) in alias and alias[m.group(1)] != lab:
                    edge(lab, alias[m.group(1)], 'ref-in-statement' if k == 0 else 'ref-in-proof', r, tx.line(a + m.start()))
            for m in re.finditer(r'[Cc]lause[s]?~?\(?(1a|1b|2a|2b)\)?', seg):
                edge(lab, 'post:' + m.group(1), 'mention-in-statement' if k == 0 else 'mention-in-proof', r, tx.line(a + m.start()))
            for m in re.finditer(r'\(C([123])\)', seg):
                edge(lab, 'crit:C' + m.group(1), 'mention-in-statement' if k == 0 else 'mention-in-proof', r, tx.line(a + m.start()))
    for i, lean in db.execute('SELECT plug, lean_decl FROM plug_lean').fetchall():
        if db.execute('SELECT 1 FROM statement WHERE id=?', ('lean:' + lean,)).fetchone():
            line = next(p[4] for p in g['plugs'] if p[0] == i)
            edge('plug:P%02d' % i, 'lean:' + lean, 'lean-in-proof', g['fa'].rel, line, 'tab:plugs, column Treatment')
    # Lean theorems inherit the sites of the results that cite them
    for (sid,) in db.execute("SELECT id FROM statement WHERE kind IN ('lean','lean-aux')").fetchall():
        ss = sorted({s for (s,) in db.execute(
            "SELECT ss.site FROM premise p JOIN statement_site ss ON ss.statement = p.conclusion "
            "WHERE p.antecedent = ? AND p.how IN ('lean-in-statement','lean-in-proof')", (sid,))})
        if not ss:
            ss = prop1.LEAN_SITES.get(sid[5:], [])
        for s in ss:
            db.execute('INSERT INTO statement_site VALUES (?,?)', (sid, s))
        if len(ss) == 1:
            db.execute('UPDATE statement SET site = ? WHERE id = ?', (ss[0], sid))

    # ---------------------------------------------------------------- tab:aims: each rule's theorem, held by Jlt and by FJlt
    ar = TEX['sections/a-rules.tex']
    for line, cells, group in g['table_rows'](ar, 'tab:aims'):
        rno = g['plain'](cells[0])
        for col, tier, cell in (('Jlt', 'Jlt', cells[2]), ('FJlt', 'FJlt', cells[3])):
            sid = 'aim:%s:%s' % (rno, col)
            words = [w for w, pat in (('mechanised', r'[Mm]echanised'), ('paper', r'[Oo]n paper'), ('argued', r'\bargued\b')) if re.search(pat, cell)]
            if words:
                sup = min(words, key=lambda w: RANK[w])
                read = '%s:%d (tab:aims, column %s) words: %s%s' % (ar.rel, line, col, '+'.join(words), ', weakest taken' if len(words) > 1 else '')
            else:
                sup, read = 'paper', 'not stated (tab:aims %s:%d, column %s); taken as paper' % (ar.rel, line, col)
            stmt(sid, 'aim', tier, sup, read, '%s/%s' % (rno, col), ['rules'], ar.rel, line,
                 'Rule %s: a program of %s has the theorem of %s | %s' % (rno, col, g['plain'](cells[1]), g['plain'](cell)))
            for m in re.finditer(r'\\ref\{([^}]+)\}', cells[1]):
                if m.group(1) in res_spans:
                    edge(sid, m.group(1), 'table-cell', ar.rel, line, 'column Theorem')
            for m in re.finditer(r'\\ref\{([^}]+)\}', cell):
                if m.group(1) in res_spans:
                    edge(sid, m.group(1), 'table-cell', ar.rel, line, 'column ' + col)
            for m in re.finditer(r'\\texttt\{([^{}]*)\}', cell):
                res, how = g['resolve_lean'](m.group(1).replace('\\_', '_'))
                if res and db.execute('SELECT 1 FROM statement WHERE id=?', ('lean:' + res,)).fetchone():
                    edge(sid, 'lean:' + res, 'table-cell', ar.rel, line, 'column ' + col)

    # ---------------------------------------------------------------- Proposition 1: rows
    S2 = 'sections/2-fjlt.tex'
    hits = find_line(S2, 'By induction on the derivation, rule by rule')
    for rid, ri in g['row_info'].items():
        if ri['kind'] != 'condition':
            edge('prop:transcription', row_sid[rid], 'table-proof', S2, hits[0] if hits else None,
                 'the proof: rule by rule, against Table tab:transcription')
    hits = find_line(S2, 'read the standard with Table~\\ref{tab:plugs}')
    for i, kind, ordn, cells, line in g['plugs']:
        edge('prop:transcription', 'plug:P%02d' % i, 'ref-in-statement', S2, hits[0] if hits else None)
    # table-needs: the Needs column as build.py read it, with the splits of prop1.NEEDS_SPLIT
    needs_of = defaultdict(list)
    for rid, c, p, pc, phrase in old_needs:
        if c:
            ants = ['cond:' + x for x in prop1.NEEDS_SPLIT.get(c, [c])]
        elif p:
            ants = ['plug:P%02d' % p]
        else:
            ants = ['post:' + pc]
        for a in ants:
            needs_of[rid].append((a, phrase))
    for rid, ri in g['row_info'].items():
        for w, res in ri['leans']:
            pass
    for rid, col_decls in defaultdict(list, {}).items():
        pass
    for rid, name, col in db.execute("SELECT row, lean_decl, col FROM row_lean WHERE col = 'needs'").fetchall():
        if 'lean:' + name in {r[0] for r in db.execute('SELECT id FROM statement WHERE id = ?', ('lean:' + name,))}:
            needs_of[rid].append(('lean:' + name, 'Lean name in Needs'))
    for rid, ri in g['row_info'].items():
        for a, phrase in needs_of[rid]:
            edge(row_sid[rid], a, 'table-needs', fa.rel, ri['line'], phrase)
        m = re.match(r'\s*As \\textsc\{([A-Z]-[A-Za-z]+)\}', ri['needs'])
        if m:
            src = next((r2 for r2, x in g['row_info'].items() if x['head'] == m.group(1)), None)
            if src is None:
                viol('G-prop1', '%s:%d' % (fa.rel, ri['line']), 'row %s: "As %s" names no row' % (ri['head'], m.group(1)))
            for a, phrase in needs_of.get(src, []):
                edge(row_sid[rid], a, 'table-needs', fa.rel, ri['line'], 'via "As %s": %s' % (m.group(1), phrase))
    # prose and inferred, by hand
    for head, ante, how, f, frag, note in prop1.EDGES:
        hits = find_line(f, frag)
        if head not in head_sid:
            viol('G-prop1', f, 'hand edge for row "%s": no such row' % head)
            continue
        if len(hits) != 1:
            viol('G-prop1', f, 'hand edge %s -> row %s: fragment found on %d lines: "%s"' % (ante, head, len(hits), frag[:60]))
            continue
        edge(head_sid[head], ante, how, f, hits[0], note)
    for concl, ante, how, f, frag, note in prop1.RESULT_EDGES:
        hits = find_line(f, frag)
        if len(hits) != 1:
            viol('G-prop1', f, 'hand edge %s -> %s: fragment found on %d lines' % (ante, concl, len(hits)))
            continue
        edge(concl, ante, how, f, hits[0], note)
    # ---------------------------------------------------------------- forms of Figure 2, clauses of the meaning
    def one_line(rel, frag, what):
        hits = find_line(rel, frag)
        if len(hits) != 1:
            viol('G-forms', rel, '%s: fragment on %d lines: "%s"' % (what, len(hits), frag[:60]))
            return None
        return hits[0]
    form_keys = set()
    for key, prod, alt, frag in forms.FORMS:
        ln = one_line(S2, frag, key)
        stmt('form:' + key, 'form', 'FJlt', 'definition', '%s:%s (an alternative of Figure 2, fig:kernel-syntax)' % (S2, ln),
             key, ['admitted'], S2, ln, '%s ::= ... %s' % (prod, alt))
        form_keys.add(key)
    for key, form, frag in forms.MEANING:
        ln = one_line(S2, frag, key)
        stmt(key, 'meaning', 'FJlt', 'definition', '%s:%s (a clause of the meaning, Figures fig:fjlt-image-types/fig:fjlt-image)' % (S2, ln),
             form or '', ['tree_term', 'clauses'], S2, ln, '%s of %s' % (key, form or '(no one form)'))
        for f in ([form] if form else []) + forms.MEANING_ALSO.get(key, []):
            edge(key, 'form:' + f, 'rule-form', S2, ln, 'the clause is about the form')
    g['graph_meaning_noform'] = [k for k, f, _ in forms.MEANING if not f]

    def rule_form(sid):
        k = sid[5:]
        if k in forms.RULE_FORM:
            return True, forms.RULE_FORM[k]
        for kk, v in forms.RULE_FORM.items():
            if k.startswith(kk):
                return True, v
        return False, None
    g['graph_rule_noform'] = []
    for sid, line in db.execute("SELECT id, source_line FROM statement WHERE kind='rule'").fetchall():
        known, f = rule_form(sid)
        if f is None:
            g['graph_rule_noform'].append((sid, 'not in forms.RULE_FORM' if not known else 'no one form'))
            continue
        edge(sid, 'form:' + f, 'rule-form', 'lean/Jlt/Featherweight.lean', line, 'the form of the conclusion')
    for cid, ms in forms.COND_MENTION.items():
        sid = 'cond:' + cid
        line = db.execute('SELECT source_line FROM statement WHERE id=?', (sid,)).fetchone()
        for f, words in ms:
            if words.replace('\\', '\\') and not any(words in l for l in lines_of(fj.rel)[line[0] - 1:line[0]]):
                viol('G-forms', '%s:%d' % (fj.rel, line[0]), '%s: the words "%s" are not on its line' % (cid, words))
            edge(sid, 'form:' + f, 'mention', fj.rel, line[0], words)
    g['graph_cond_noform'] = [c for c, ms in forms.COND_MENTION.items() if not ms]
    # a row of tab:transcription is about the rules whose constructors it lists
    for rid, r, v in db.execute('SELECT row, rule, variant FROM row_key').fetchall():
        sid = db.execute('SELECT statement FROM rule_key WHERE rule=? AND variant=?', (r, v)).fetchone()[0]
        edge(row_sid[rid], sid, 'row-rule', fa.rel, g['row_info'][rid]['line'], 'the row lists its constructor')
    for concl, ante, how, f, frag, note in forms.AIM_EDGES:
        ln = one_line(f, frag, '%s <- %s' % (concl, ante))
        if ln:
            edge(concl, ante, how, f, ln, note)

    # ---------------------------------------------------------------- A. form -> clause of the meaning
    for key, form, frag in forms.MEANING:
        fl = ([form] if form else []) + forms.MEANING_ALSO.get(key, [])
        if key.startswith('mean:rec-'):
            for f in fl or [None]:
                db.execute('INSERT INTO record_of VALUES (?,?)', ('form:' + f if f else None, key))
            continue
        if not fl:
            db.execute('INSERT INTO meaning_violations VALUES (?,?,?)', (None, key, 'clause whose form is no alternative of Figure 2'))
        for f in fl:
            try:
                db.execute('INSERT INTO meaning VALUES (?,?)', ('form:' + f, key))
            except Exception as e:
                db.execute('INSERT INTO meaning_violations VALUES (?,?,?)', ('form:' + f, key, str(e)))
    # ---------------------------------------------------------------- B. the criteria at each form
    for n in list(forms.NAMED_ADEQUATE.values()) + list(forms.TYPING_CASE.values()):
        if not db.execute('SELECT 1 FROM statement WHERE id=?', ('lean:' + n,)).fetchone() and n in decls:
            f, ln = lean_line(n)
            stmt('lean:' + n, 'lean-aux', 'FJlt', 'mechanised', '%s:%s (a theorem of the Lean development)' % (f, ln), n, [], f, ln,
                 n + ' (not cited in the paper; a case of a cited theorem)')
    grid = {}
    CR = {'1': 'C1: the image is built from the images of the parts', '2': 'C2: a well-typed form has a well-typed image',
          '3': 'C3: execution of the form gives the value of its image'}
    for key, prod, alt, frag in forms.FORMS:
        fid = 'form:' + key
        mrow = db.execute('SELECT clause FROM meaning WHERE form=?', (fid,)).fetchone()
        trules = [r for (r,) in db.execute("SELECT p.conclusion FROM premise p WHERE p.antecedent=? AND p.how='rule-form' AND p.conclusion LIKE 'rule:%' AND substr(p.conclusion,6,1) IN ('T','Q','D')", (fid,))]
        erules = [r for (r,) in db.execute("SELECT p.conclusion FROM premise p WHERE p.antecedent=? AND p.how='rule-form' AND p.conclusion LIKE 'rule:E-%'", (fid,))]
        erows = sorted({r for e in erules for (r,) in db.execute("SELECT conclusion FROM premise WHERE antecedent=? AND how='row-rule'", (e,))})
        ev = {'1': [], '2': [], '3': []}
        if mrow:
            ev['1'].append((mrow[0], 'the clause of the form (table meaning)'))
        if trules:
            ev['2'] += [(r, 'typing rule of the form') for r in trules]
            if mrow:
                case = forms.TYPING_CASE.get(prod)
                ev['2'].append(('lem:fjlt:typing', 'a case of the lemma'))
                if case and db.execute('SELECT 1 FROM statement WHERE id=?', ('lean:' + case,)).fetchone():
                    ev['2'].append(('lean:' + case, 'a case of this theorem, not a lemma of its own'))
        ev['3'] += [(r, 'row of the evaluation rule (Proposition 1)') for r in erows]
        ff = forms.FFORM.get(key)
        if ff:
            ev['3'].append(('lean:Jlt.Criteria.fjlt_adequate', 'a case of it: FForm.' + ', FForm.'.join(ff)))
            if forms.NAMED_ADEQUATE.get(key):
                ev['3'].append(('lean:' + forms.NAMED_ADEQUATE[key], 'a named lemma for this form'))
            if erules:
                ev['3'].append(('thm:fjlt:agreement', 'a case of the theorem'))
        for c in '123':
            sid = 'C%s@%s' % (c, key)
            sup = {'1': 'paper', '2': 'mechanised', '3': 'paper'}[c] if ev[c] else 'argued'
            stmt(sid, 'criterion-at-form', 'FJlt', sup, 'evidence: %d edge(s)%s' % (len(ev[c]), '' if ev[c] else ' (EMPTY)'),
                 key, ['criteria'], S2, None, '%s, at the form %s' % (CR[c], key))
            edge(sid, 'crit:C' + c, 'evidence', jt.rel, None, 'the criterion')
            edge(sid, fid, 'evidence', S2, None, 'the form')
            for a, note in ev[c]:
                edge(sid, a, 'evidence', S2, None, note)
            grid[(key, c)] = ev[c]
    g['graph_grid'] = grid

    # ---------------------------------------------------------------- reach: input kinds among the antecedents
    direct = defaultdict(set)
    for (sid,) in db.execute("SELECT id FROM statement WHERE kind='posture'"):
        direct[sid].add('posture')
    for (sid,) in db.execute("SELECT id FROM statement WHERE kind='criterion'"):
        direct[sid].add('criterion')
    for (sid,) in db.execute("SELECT id FROM statement WHERE kind='form'"):
        direct[sid].add('form')
    for (sid,) in db.execute("SELECT id FROM statement WHERE kind='definition'"):
        direct[sid].add('definition')
    for (sid,) in db.execute("SELECT id FROM statement WHERE kind='result' AND support='cited'"):
        direct[sid].add('cited')
    std_of = defaultdict(set)
    for c, in db.execute('SELECT DISTINCT condition FROM condition_cites'):
        for (sid,) in db.execute("SELECT id FROM statement WHERE kind='condition' AND ref=?", (c,)):
            direct[sid].add('standard')
    for p_, in db.execute('SELECT DISTINCT plug FROM plug_cites'):
        direct['plug:P%02d' % p_].add('standard')
    for r_, in db.execute('SELECT DISTINCT row FROM row_cites'):
        direct[row_sid[r_]].add('standard')
    for lab, (rel, line, spans) in res_spans.items():
        if any(f == r and a <= pos <= b for (f, l, pos, nm, pa, ctx) in g['paper_std'] for (r, a, b) in spans):
            direct[lab].add('standard')
    for (sid, doc) in db.execute("SELECT id, text FROM statement WHERE kind='field'"):
        if re.search(r'\[[a-z][a-z0-9_.]*\]', doc):
            direct[sid].add('standard')
    reach = {sid: set(v) for sid, v in direct.items()}
    edges_all = db.execute('SELECT antecedent, conclusion FROM premise').fetchall()
    changed = True
    while changed:
        changed = False
        for a, c in edges_all:
            add = reach.get(a, set()) - reach.get(c, set())
            if add:
                reach.setdefault(c, set()).update(add)
                changed = True
    for sid, ks in reach.items():
        for k in ks:
            db.execute('INSERT INTO reach VALUES (?,?)', (sid, k))
    # ---------------------------------------------------------------- hypotheses of the cited theorems, and what discharges them
    for hid, thm, text, f, frag in forms.HYPS:
        ln = one_line(f, frag, hid)
        tier = db.execute('SELECT tier FROM statement WHERE id=?', (thm,)).fetchone()[0]
        stmt(hid, 'hypothesis', tier, 'cited', '%s:%s (a hypothesis of %s, as the paper words it)' % (f, ln, thm), thm, [], f, ln or 0, text)
        db.execute('INSERT INTO hypothesis VALUES (?,?,?,?,?)', (hid, thm, text, f, ln or 0))
        for (st,) in db.execute('SELECT site FROM statement_site WHERE statement=?', (thm,)).fetchall():
            db.execute('INSERT INTO statement_site VALUES (?,?)', (hid, st))
        db.execute("INSERT INTO reach VALUES (?, 'cited')", (hid,))
    for hid, tier, by, how, f, frag, note in forms.DISCHARGES:
        ln = one_line(f, frag, '%s by %s' % (hid, by)) if frag else None
        db.execute('INSERT INTO discharges VALUES (?,?,?,?,?,?,?)', (hid, tier, by, f, ln, how, note))
    db.executescript(VIEWS)
    db.commit()


# ====================================================================== checks
def checks(g):
    db = g['db']
    viol = g['viol']
    q = db.execute
    # keys resolve
    for row in q('PRAGMA foreign_key_check').fetchall():
        viol('G-key', str(row[0]), 'foreign key fails: %s' % (row,))
    # orphans: conditions and fields
    for sid, ref, f, l in q("SELECT id, ref, source_file, source_line FROM statement WHERE kind IN ('condition','field') ORDER BY id").fetchall():
        to_lean = q("SELECT count(*) FROM premise p JOIN statement s ON s.id=p.conclusion WHERE p.antecedent=? AND s.kind IN ('lean','lean-aux')", (sid,)).fetchone()[0]
        to_lean_cited = q("SELECT count(*) FROM premise p JOIN statement s ON s.id=p.conclusion WHERE p.antecedent=? AND s.kind='lean'", (sid,)).fetchone()[0]
        to_row = q("SELECT count(*) FROM premise p JOIN statement s ON s.id=p.conclusion WHERE p.antecedent=? AND s.kind='row' AND p.how<>'inferred'", (sid,)).fetchone()[0]
        to_row_inf = q("SELECT count(*) FROM premise p JOIN statement s ON s.id=p.conclusion WHERE p.antecedent=? AND s.kind='row' AND p.how='inferred'", (sid,)).fetchone()[0]
        to_res = q("SELECT count(*) FROM premise p JOIN statement s ON s.id=p.conclusion WHERE p.antecedent=? AND s.kind='result'", (sid,)).fetchone()[0]
        # a condition also reaches a Lean theorem through its field
        via = 0
        if sid.startswith('cond:'):
            via = q("SELECT count(*) FROM premise p JOIN premise p2 ON p2.antecedent=p.conclusion JOIN statement s ON s.id=p2.conclusion "
                    "WHERE p.antecedent=? AND p.how='lean-doc' AND p2.how='lean-uses' AND s.kind='lean'", (sid,)).fetchone()[0]
        cond_row = 0
        if sid.startswith('field:'):
            cond_row = q("SELECT count(*) FROM premise p JOIN premise p2 ON p2.antecedent=p.antecedent JOIN statement s ON s.id=p2.conclusion "
                         "WHERE p.conclusion=? AND p.how='lean-doc' AND s.kind='row' AND p2.how<>'inferred'", (sid,)).fetchone()[0]
        if to_lean == 0 and via == 0 and to_row == 0 and cond_row == 0:
            viol('G-orphan', '%s:%s' % (f, l), '%s: no edge to a Lean theorem%s and none to a rule row as said%s%s' % (
                sid, '' if sid.startswith('field:') else ' (nor through its field)',
                '; %d inferred row edge(s)' % to_row_inf if to_row_inf else '',
                '; %d edge(s) to a result' % to_res if to_res else ''))
        elif sid.startswith('field:') and to_lean_cited == 0:
            viol('G-orphan-lean', '%s:%s' % (f, l), '%s: used by no Lean theorem the paper cites (%d uncited)%s' % (
                sid, to_lean, '; its condition is a premise of %d rule row(s) of Proposition 1' % cond_row if cond_row else ''))
    # support cannot grow along an arrow
    for c, a, cs, as_, how, f, l in q('''SELECT p.conclusion, p.antecedent, s.support, t.support, p.how, p.source_file, p.source_line
            FROM premise p JOIN statement s ON s.id=p.conclusion JOIN statement t ON t.id=p.antecedent
            ORDER BY p.conclusion, p.antecedent''').fetchall():
        if cs in RANK and as_ in RANK and RANK[cs] > RANK[as_]:
            viol('G-support', '%s:%s' % (f, l), '%s (%s) <- %s (%s) [%s]' % (c, cs, a, as_, how))
    # results cited nowhere
    reffed = {r[0] for r in q('SELECT DISTINCT target FROM paper_ref')}
    for lab, kind_env, f, l in q("SELECT id, text, source_file, source_line FROM statement WHERE kind='result' ORDER BY source_file, source_line").fetchall():
        n = q('SELECT count(*) FROM premise WHERE antecedent=?', (lab,)).fetchone()[0]
        if n == 0 and not kind_env.startswith('definition'):
            viol('G-uncited', '%s:%s' % (f, l), '%s is the premise of no statement%s' % (lab, '' if lab in reffed else ', and \\ref\'d nowhere'))
    # cycles among results
    adj = defaultdict(set)
    for c, a in q("SELECT p.conclusion, p.antecedent FROM premise p JOIN statement s ON s.id=p.conclusion JOIN statement t ON t.id=p.antecedent WHERE s.kind='result' AND t.kind='result'"):
        adj[c].add(a)
    for cyc in _cycles(adj):
        viol('G-cycle', '', 'results: ' + ' <- '.join(cyc))
    adj = defaultdict(set)
    for c, a in q("SELECT p.conclusion, p.antecedent FROM premise p JOIN statement s ON s.id=p.conclusion JOIN statement t ON t.id=p.antecedent WHERE s.kind='row' AND t.kind='row'"):
        adj[c].add(a)
    for cyc in _cycles(adj):
        viol('G-cycle-rows', '', 'rows (mutual induction, listed not judged): ' + ' <- '.join(cyc))
    # (rule, variant) <-> constructor
    fw_rel = 'lean/Jlt/Featherweight.lean'
    for c, ind, line in q("SELECT ctor, inductive, doc_line FROM ctor_mark WHERE mark='unmarked'").fetchall():
        viol('G-ctor', '%s:%d' % (fw_rel, line), '%s of %s: its doc names no rule and does not say "Not in the figures"' % (c.split('Featherweight.')[-1], ind))
    keyed = {r for (r,) in q('SELECT DISTINCT rule FROM rule_key')}
    for r, (fig, line) in sorted(g['rules'].items()):
        if r not in keyed:
            viol('G-ctor', '%s:%d' % (g['fj'].rel, line), 'printed rule %s has no (rule, variant) key' % r)
    for r, v, c, line in q('SELECT rule, variant, ctor, doc_line FROM rule_key').fetchall():
        if r not in g['rules']:
            viol('G-ctor', '%s:%d' % (fw_rel, line), 'key (%s, %s) of %s: no figure prints %s' % (r, v, c, r))
        rows = [x for (x,) in q('SELECT row FROM row_key WHERE rule=? AND variant=?', (r, v))]
        if not rows:
            viol('G-ctor', '%s:%d' % (fw_rel, line), 'key (%s, %s) -> %s: no row of tab:transcription lists the constructor' % (r, v, c.split('Featherweight.')[-1]))
        else:
            named = {x for (x,) in q('SELECT rule FROM row_rule WHERE row IN (%s)' % ','.join(map(str, rows)))}
            if r not in named:
                viol('G-ctor', '%s:%d' % (fw_rel, line), 'key (%s, %s) -> %s: listed in the row(s) of %s, not of %s' % (
                    r, v, c.split('Featherweight.')[-1], ','.join(sorted(named)), r))
    for c, also, line in q("SELECT ctor, also, doc_line FROM ctor_mark WHERE also<>''").fetchall():
        viol('G-ctor-also', '%s:%d' % (fw_rel, line), '%s: its doc names also %s (not a key)' % (c.split('Featherweight.')[-1], also))
    # forms
    for fk, in q("SELECT id FROM statement WHERE kind='form' ORDER BY id").fetchall():
        kinds = {r for (r,) in q("SELECT substr(c.id, 6, 1) FROM premise p JOIN statement c ON c.id=p.conclusion WHERE p.antecedent=? AND p.how='rule-form' AND c.kind='rule'", (fk,))}
        nmean = q("SELECT count(*) FROM premise p JOIN statement c ON c.id=p.conclusion WHERE p.antecedent=? AND p.how='rule-form' AND c.kind='meaning'", (fk,)).fetchone()[0]
        miss = [w for w, ok in (('typing rule', kinds & set('TQD')), ('evaluation rule', 'E' in kinds), ('clause of meaning', nmean)) if not ok]
        if miss:
            viol('G-forms-gap', fk, 'no ' + ', no '.join(miss))
    for sid, why in g['graph_rule_noform']:
        viol('G-forms-gap', sid, 'rule whose form is not determined (%s)' % why)
    for k in g['graph_meaning_noform']:
        viol('G-forms-gap', k, 'clause of meaning whose form is not determined')
    for c in g['graph_cond_noform']:
        viol('G-forms-gap', 'cond:' + c, 'condition whose text names no form (judgement)')
    for c, a, how in q("SELECT p.conclusion, p.antecedent, p.how FROM premise p JOIN statement s ON s.id=p.conclusion WHERE s.kind='posture'").fetchall():
        viol('G-posture', c, 'a posture clause is the conclusion of %s (%s)' % (a, how))
    # definitions: provenance and use
    for sid, f, l in q("SELECT id, source_file, source_line FROM statement WHERE kind='definition' ORDER BY source_file, source_line").fetchall():
        if not q('SELECT 1 FROM provenance WHERE statement=?', (sid,)).fetchone():
            viol('D-noprov', '%s:%s' % (f, l), '%s cites nothing and refers to nothing' % sid)
        used = q('SELECT count(*) FROM premise WHERE antecedent=?', (sid,)).fetchone()[0] + \
            q('SELECT count(*) FROM provenance WHERE source=? AND statement<>?', (sid, sid)).fetchone()[0]
        if not used:
            viol('D-unused', '%s:%s' % (f, l), '%s: no result and no definition uses it' % sid)
    for sid, src, how, f, l in q('SELECT statement, source, how, file, line FROM provenance WHERE resolves=0').fetchall():
        viol('D-key', '%s:%s' % (f, l), '%s: source %s (%s) does not resolve' % (sid, src, how))
    # cited theorems
    anc = _ancestors(q)
    sysf = [r for (r,) in q("SELECT id FROM statement WHERE kind='result' AND support='cited' AND source_file='sections/a-fiter.tex'")]
    for sid, f, l in q("SELECT id, source_file, source_line FROM statement WHERE kind='result' AND support='cited' ORDER BY id").fetchall():
        if not q('SELECT 1 FROM premise WHERE antecedent=?', (sid,)).fetchone():
            viol('D-cited-unused', '%s:%s' % (f, l), '%s is the premise of no statement' % sid)
    for sid, kind, f, l in q("SELECT id, kind, source_file, source_line FROM statement WHERE kind IN ('result','aim','row','criterion-at-form') ORDER BY id").fetchall():
        a = anc.get(sid, set())
        used = sorted(set(sysf) & a)
        tier_ = q('SELECT tier FROM statement WHERE id=?', (sid,)).fetchone()[0]
        if used and sid not in sysf and tier_ != 'System F' and not (set(forms.IN_SYSTEM_F) & a):
            g.setdefault('graph_dhyp_adm', []).append((sid, 'def:admissible' in a))
            viol('D-hyp', '%s:%s' % (f, l), '%s rests on %s, and none of %s is among its antecedents' % (sid, ','.join(used), '/'.join(forms.IN_SYSTEM_F)))
    # unanchored sources
    for sid, kind, f, l in q('''SELECT id, kind, source_file, source_line FROM statement s
            WHERE NOT EXISTS (SELECT 1 FROM premise WHERE conclusion = s.id)
              AND NOT EXISTS (SELECT 1 FROM reach WHERE statement = s.id) AND kind NOT IN ('lean-aux') ORDER BY kind, id''').fetchall():
        viol('D-unanchored', '%s:%s' % (f, l), '%s (%s): no antecedent and no input kind' % (sid, kind))
    # sites
    for sid, kind, label in q("SELECT id, kind, label FROM site WHERE kind<>'object' ORDER BY kind, id").fetchall():
        n = q('SELECT count(*) FROM statement_site WHERE site=?', (sid,)).fetchone()[0]
        if n == 0:
            viol('G-site', '', '%s %s (%s) has no statement' % (kind, sid, label))
    for sid, kind in q("SELECT id, kind FROM statement WHERE id NOT IN (SELECT statement FROM statement_site) AND kind<>'lean-aux' ORDER BY id").fetchall():
        viol('G-nosite', '', '%s (%s) has no site' % (sid, kind))


def _ancestors(q):
    par = defaultdict(set)
    for c, a in q('SELECT conclusion, antecedent FROM premise'):
        par[c].add(a)
    memo = {}

    def go(u, seen):
        out = set()
        stack = [u]
        while stack:
            x = stack.pop()
            for y in par.get(x, ()):
                if y not in out:
                    out.add(y)
                    stack.append(y)
        return out
    return {u: go(u, None) for u in list(par)}


def _cycles(adj):
    color, stack, out = {}, [], []

    def dfs(u):
        color[u] = 1
        stack.append(u)
        for v in sorted(adj.get(u, ())):
            if color.get(v) == 1:
                out.append(stack[stack.index(v):] + [v])
            elif v not in color:
                dfs(v)
        stack.pop()
        color[u] = 2
    for u in sorted(adj):
        if u not in color:
            dfs(u)
    return out


def report(g, out):
    q = g['db'].execute
    out.append('STATEMENTS by kind')
    for k, n in q('SELECT kind, count(*) FROM statement GROUP BY kind ORDER BY kind'):
        out.append('  %-12s %4d' % (k, n))
    out.append('PREMISE edges by how')
    for k, n in q('SELECT how, count(*) FROM premise GROUP BY how ORDER BY how'):
        out.append('  %-20s %4d' % (k, n))
    out.append('  (second readings of an edge, premise_also: %d)' % q('SELECT count(*) FROM premise_also').fetchone()[0])
    out.append('')
    out.append('SITES with no single site: %d statements NULL in statement.site (%d of them with several sites, %d with none)' % (
        q('SELECT count(*) FROM statement WHERE site IS NULL').fetchone()[0],
        q('SELECT count(*) FROM statement s WHERE site IS NULL AND (SELECT count(*) FROM statement_site WHERE statement=s.id)>1').fetchone()[0],
        q('SELECT count(*) FROM statement s WHERE site IS NULL AND (SELECT count(*) FROM statement_site WHERE statement=s.id)=0').fetchone()[0]))
    out.append('  with none, by kind: ' + ', '.join('%s %d' % r for r in q(
        "SELECT kind, count(*) FROM statement s WHERE NOT EXISTS (SELECT 1 FROM statement_site WHERE statement=s.id) GROUP BY kind")))
    out.append('')
    out.append('EDGES by (site of antecedent -> site of conclusion), each site of a several-site statement counted')
    rows = q('''SELECT sa.site, sc.site, count(*) FROM premise p
                JOIN statement_site sa ON sa.statement = p.antecedent JOIN statement_site sc ON sc.statement = p.conclusion
                GROUP BY sa.site, sc.site ORDER BY 3 DESC''').fetchall()
    for a, c, n in rows:
        out.append('  %4d  %-15s -> %s' % (n, a, c))
    out.append('  edges with an end without site: %d' % q('''SELECT count(*) FROM premise p WHERE
        NOT EXISTS (SELECT 1 FROM statement_site WHERE statement=p.antecedent) OR NOT EXISTS (SELECT 1 FROM statement_site WHERE statement=p.conclusion)''').fetchone()[0])
    out.append('')
    out.append('REACH: declared tier x input kinds among the antecedents (s=standard p=posture c=criterion f=form d=definition x=cited theorem)')
    rs = {}
    for sid, tier, kind in q("SELECT id, tier, kind FROM statement").fetchall():
        ks = {k for (k,) in q('SELECT input_kind FROM reach WHERE statement=?', (sid,))}
        rs[sid] = (tier, kind, ''.join(L for x, L in (('standard', 's'), ('posture', 'p'), ('criterion', 'c'), ('form', 'f'), ('definition', 'd'), ('cited', 'x')) if x in ks) or '-')
    tab = defaultdict(int)
    for sid, (tier, kind, r) in rs.items():
        tab[(tier, r)] += 1
    cols = sorted({r for _, r in tab})
    out.append('  %-9s ' % 'tier' + ' '.join('%5s' % c for c in cols))
    for t in ('C++23', 'Posture', 'Jlt', 'FJlt', 'System F'):
        out.append('  %-9s ' % t + ' '.join('%5s' % (tab.get((t, c), '') or '.') for c in cols))
    out.append('  declared FJlt, no form reaches it (lean-aux left out):')
    for sid, (tier, kind, r) in sorted(rs.items()):
        if tier == 'FJlt' and 'f' not in r and kind != 'lean-aux':
            f, l = q('SELECT source_file, source_line FROM statement WHERE id=?', (sid,)).fetchone()
            out.append('    %-40s %-9s %-5s %s:%s' % (sid[:40], kind, r, f, l))
    out.append('  declared Jlt or Posture, a form reaches it:')
    for sid, (tier, kind, r) in sorted(rs.items()):
        if tier in ('Jlt', 'Posture') and 'f' in r:
            f, l = q('SELECT source_file, source_line FROM statement WHERE id=?', (sid,)).fetchone()
            out.append('    %-40s %-9s %-5s %s:%s' % (sid[:40], kind, r, f, l))
    out.append('')
    out.append('TABLE ROWS and forms (computed reach; "speaks of" is judgement, forms.py)')
    for sid, ref, l in q("SELECT id, ref, source_line FROM statement WHERE kind='condition' ORDER BY id"):
        words = '; '.join('%s "%s"' % (a[5:], n) for a, n in q("SELECT antecedent, note FROM premise WHERE conclusion=? AND how='mention'", (sid,)))
        out.append('  T1 %-6s l.%-4s reach %-5s speaks: %s' % (sid[5:], l, rs[sid][2], words or 'no'))
    for i, (fs, words) in sorted(forms.PLUG_SPEAK.items()):
        sid = 'plug:P%02d' % i
        out.append('  plugs %-3d l.%-4s reach %-5s speaks: %s "%s"' % (i, q('SELECT source_line FROM statement WHERE id=?', (sid,)).fetchone()[0], rs[sid][2], ','.join(fs) or 'no', words))
    for name, d, lab in (('absent', forms.ABSENT_SPEAK, 'tab:kernel-absent'), ('notyet', forms.NOTYET_SPEAK, 'tab:kernel-notyet')):
        rows = g['table_rows'](g['fa'], lab)
        if len(rows) != len(d):
            out.append('  %s: %d rows in the table, %d judged' % (lab, len(rows), len(d)))
        for i, (line, cells, group) in enumerate(rows, 1):
            fs, words = d.get(i, ([], '?'))
            out.append('  %-6s %-2d l.%-4s (not a statement)  speaks: %s "%s"' % (name, i, line, ','.join(fs) or 'no', words))
    out.append('')
    out.append('MEANING: form -> clause (a function, injective); violations and forms without a clause')
    for f, c, why in q('SELECT form, clause, reason FROM meaning_violations'):
        out.append('  violation: %s %s: %s' % (f, c, why))
    out.append('  forms with no clause: ' + ', '.join(f[5:] for (f,) in q("SELECT id FROM statement WHERE kind='form' AND id NOT IN (SELECT form FROM meaning) ORDER BY id")))
    out.append('  record_of: ' + ', '.join('%s->%s' % (f, c) for f, c in q('SELECT form, clause FROM record_of')))
    out.append('')
    out.append('CRITERIA x FORMS (evidence keys; EMPTY = none found)')
    grid = g['graph_grid']
    short = lambda k: k.replace('lean:Jlt.Criteria.', 'L.').replace('lean:Jlt.Featherweight.', 'L.').replace('rule:', '').replace('row:', 'row ')
    for key, prod, alt, frag in forms.FORMS:
        cells = []
        for c in '123':
            ev = grid[(key, c)]
            cells.append(', '.join(short(a) for a, n in ev) if ev else 'EMPTY')
        out.append('  %-18s C1: %s | C2: %s | C3: %s' % (key, cells[0][:40], cells[1][:70], cells[2][:110]))
    out.append('')
    out.append('DEFINITIONS: provenance (source kinds)')
    for sid, srcs in q("SELECT statement, group_concat(how || ':' || source, ' ') FROM provenance p JOIN statement s ON s.id=p.statement WHERE s.kind='definition' GROUP BY statement ORDER BY s.source_file, s.source_line"):
        out.append('  %-20s %s' % (sid, srcs[:150]))
    out.append('')
    out.append('CITED THEOREMS: provenance')
    for sid, srcs in q("SELECT statement, group_concat(source, ' ') FROM provenance p JOIN statement s ON s.id=p.statement WHERE s.kind='result' GROUP BY statement"):
        out.append('  %-16s %s' % (sid, srcs[:150]))
    out.append('')
    out.append('HYPOTHESES of cited theorems and what discharges them (FJlt | Jlt)')
    for hid, thm, text in q('SELECT id, theorem, text FROM hypothesis'):
        cols = []
        for t in ('FJlt', 'Jlt'):
            ds = q('SELECT by_statement, said_or_inferred, line FROM discharges WHERE hypothesis=? AND tier=?', (hid, t)).fetchall()
            cols.append(', '.join('%s(%s%s)' % (b or 'EMPTY', w, ':%s' % l if l else '') for b, w, l in ds) or 'EMPTY')
        out.append('  %-14s %-45s FJlt: %s | Jlt: %s' % (thm, text[:45], cols[0], cols[1]))
    out.append('')
    out.append('SINKS (antecedent of nothing) by kind')
    for k, n in q("SELECT kind, count(*) FROM statement s WHERE NOT EXISTS (SELECT 1 FROM premise WHERE antecedent=s.id) GROUP BY kind ORDER BY kind"):
        out.append('  %-18s %4d' % (k, n))
    out.append('  sinks that are a result, row, rule or condition:')
    for sid, kind, f, l in q("SELECT id, kind, source_file, source_line FROM statement s WHERE kind IN ('result','row','rule','condition') AND NOT EXISTS (SELECT 1 FROM premise WHERE antecedent=s.id) ORDER BY kind, id"):
        out.append('    %-30s %-9s %s:%s' % (sid, kind, f, l))
    out.append('')
    out.append('AIMS: input kinds that reach each cell')
    for sid, in q("SELECT id FROM statement WHERE kind='aim' ORDER BY id"):
        out.append('  %-12s %s' % (sid, rs[sid][2]))
    anc = _ancestors(q)
    aims = [a for (a,) in q("SELECT id FROM statement WHERE kind='aim'")]
    reach_aim = set().union(*(anc.get(a, set()) for a in aims))
    out.append('  named inputs reaching no aim: ' + ', '.join(sid for (sid,) in q(
        "SELECT id FROM statement WHERE kind IN ('posture','criterion') OR (kind='result' AND support='cited') ORDER BY id") if sid not in reach_aim))
    out.append('')
    out.append('PROPOSITION 1: conditions used per rule row (said = table-needs/prose; inferred kept apart)')
    for sid, line in q("SELECT id, source_line FROM statement WHERE kind='row' AND id NOT LIKE 'row:cond:%' ORDER BY source_line").fetchall():
        es = q('''SELECT p.antecedent, p.how, p.source_file, p.source_line FROM premise p WHERE p.conclusion=?
                  UNION ALL SELECT antecedent, how, source_file, source_line FROM premise_also WHERE conclusion=? ORDER BY 1''', (sid, sid)).fetchall()
        said = defaultdict(list)
        inf = []
        for a, how, f, l in es:
            if how == 'inferred':
                inf.append('%s(%s:%s)' % (a.split(':', 1)[1], os.path.basename(f), l))
            else:
                said[a.split(':', 1)[1] if ':' in a else a].append('%s%s' % ('T' if how == 'table-needs' else 'P', l))
        out.append('  %-22s said: %s' % (sid[4:], '; '.join('%s[%s]' % (k, ','.join(v)) for k, v in sorted(said.items())) or '-'))
        if inf:
            out.append('  %-22s inferred: %s' % ('', '; '.join(inf)))
    out.append('')
    out.append('RESULT SUPPORT (statement.support; where read)')
    for lab, sup, read in q("SELECT id, support, support_read FROM statement WHERE kind='result' AND support NOT IN ('definition') ORDER BY source_file, source_line"):
        out.append('  %-22s %-10s %s' % (lab, sup, read[:200]))
    out.append('')
    out.append('(RULE, VARIANT) KEYS')
    for r, v, c in q('SELECT rule, variant, ctor FROM rule_key ORDER BY rule, variant'):
        out.append('  %-10s %-48s %s' % (r, v[:48], c.split('Featherweight.')[-1]))
    out.append('  not in the figures: ' + ', '.join(c.split('Featherweight.')[-1] for (c,) in q("SELECT ctor FROM ctor_mark WHERE mark='not-in-figures'")))
    out.append('  judgement inductives: ' + ', '.join(sorted(g['graph_judg'])))
    out.append('  other inductives of Featherweight.lean with constructors, not judged: ' + ', '.join(sorted(
        {ind for _, ind, _, _, _, _, _ in g['graph_marks']} - g['graph_judg'])))
    out.append('')
