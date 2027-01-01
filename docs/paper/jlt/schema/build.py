#!/usr/bin/env python3
"""Rebuild jlt.db from the repository's LaTeX and Lean sources and run the checks.

usage: python3 -I build.py REPO_PAPER_DIR STD_SOURCE_DIR LEAN_DUMP_TSV OUT_DB REPORT_TXT

Everything below is extracted by pattern from the sources.  The only
hand-typed data are in vocab.py (phrases of the Needs column, a C++ stoplist,
and overrides of the fuzzy matcher), each reported in the report.
Exit code 1 if any check has a violation.
"""
import os
import re
import sqlite3
import sys
from collections import defaultdict

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import stdindex  # noqa: E402
import vocab     # noqa: E402
import graph     # noqa: E402
import posture   # noqa: E402

PAPER, STDSRC, DUMP, DB, REPORT = sys.argv[1:6]
LEANDIR = os.path.join(PAPER, 'lean', 'Jlt')

# ====================================================================== TeX helpers


class Tex:
    def __init__(self, path):
        self.path = path
        self.rel = os.path.relpath(path, PAPER)
        raw = open(path, encoding='utf-8').read()
        # strip comments, keeping line structure
        self.text = '\n'.join(re.sub(r'(?<!\\)%.*', '', ln) for ln in raw.split('\n'))
        self.starts = [0]
        for m in re.finditer('\n', self.text):
            self.starts.append(m.end())

    def line(self, pos):
        lo, hi = 0, len(self.starts) - 1
        while lo < hi:
            mid = (lo + hi + 1) // 2
            if self.starts[mid] <= pos:
                lo = mid
            else:
                hi = mid - 1
        return lo + 1


def balanced(text, i, open_='{', close='}'):
    """text[i] == open_; return index after the matching close."""
    depth = 0
    j = i
    while j < len(text):
        c = text[j]
        if c == '\\':
            j += 2
            continue
        if c == open_:
            depth += 1
        elif c == close:
            depth -= 1
            if depth == 0:
                return j + 1
        j += 1
    raise ValueError('unbalanced at %d' % i)


def split_top(text, sep):
    """Split at top-level occurrences of sep ('&' or '\\\\'), outside braces; yields (start, piece)."""
    out = []
    depth = 0
    start = 0
    j = 0
    while j < len(text):
        c = text[j]
        if sep == '\\\\' and text.startswith('\\\\', j) and depth == 0:
            out.append((start, text[start:j]))
            j += 2
            if j < len(text) and text[j] == '[':      # \\[4pt]
                j = text.index(']', j) + 1
            start = j
            continue
        if c == '\\':
            j += 2
            continue
        if c == '{':
            depth += 1
        elif c == '}':
            depth -= 1
        elif c == sep and depth == 0:
            out.append((start, text[start:j]))
            start = j + 1
        j += 1
    out.append((start, text[start:]))
    return out


def plain(s):
    s = re.sub(r'\\cite\[[^\]]*\]\{[^}]*\}|\\cite\{[^}]*\}', '', s)
    s = s.replace('\\_', '_').replace('\\allowbreak', '').replace('~', ' ')
    s = re.sub(r'\\(texttt|textsc|emph|cppinline|mathit)\{([^{}]*)\}', r'\2', s)
    s = re.sub(r'\\[a-zA-Z]+\*?', ' ', s)
    s = re.sub(r'[{}$]', '', s)
    return re.sub(r'\s+', ' ', s).strip()


def table_rows(tex, label):
    """Rows of the table with \\label{label}: list of (line, [cells raw], group)."""
    t = tex.text
    li = t.index('\\label{%s}' % label)
    # the tabular environment: the nearest begin before or after the label
    cands = [m for m in re.finditer(r'\\begin\{(tabularx|longtable|tabular)\}', t)]
    begin = None
    for m in cands:
        end = t.index('\\end{%s}' % m.group(1), m.end())
        if m.start() <= li <= end or (m.start() > li and begin is None and m.start() - li < 600
                                      and '\\begin{table}' not in t[li:m.start()]) \
                or (end < li and li - end < 400 and '\\end{table}' not in t[end:li]):
            begin = m
            if m.start() <= li <= end:
                break
    env = begin.group(1)
    end = t.index('\\end{%s}' % env, begin.end())
    body_start = begin.end()
    # skip column spec arguments
    j = body_start
    while j < len(t) and t[j] in ' \n{':
        if t[j] == '{':
            j = balanced(t, j)
        else:
            j += 1
    body = t[j:end]
    off = j
    if env == 'longtable':
        mm = list(re.finditer(r'\\end(?:last)?foot\b', body))[-1]
        off += mm.end()
        body = body[mm.end():]
    else:
        k = body.index('\\midrule')
        off += k + len('\\midrule')
        body = body[k + len('\\midrule'):]
    rows = []
    group = ''
    for start, piece in split_top(body, '\\\\'):
        p = piece
        lead = len(p) - len(p.lstrip())
        p2 = p.strip()
        while True:
            m = re.match(r'\\(toprule|midrule|bottomrule|hline)\s*', p2)
            if not m:
                break
            lead += m.end()
            p2 = p2[m.end():]
            lead += len(p2) - len(p2.lstrip())
            p2 = p2.strip()
        if not p2 or p2.startswith('\\caption') or p2.startswith('\\label'):
            continue
        if p2.startswith('\\multicolumn'):
            k = balanced(p2, p2.index('{'))
            k = balanced(p2, k)
            group = plain(p2[k + 1:balanced(p2, k) - 1])
            continue
        cells = [c.strip() for _, c in split_top(p2, '&')]
        rows.append((tex.line(off + start + lead), cells, group))
    return rows


# ====================================================================== load sources

texfiles = [os.path.join(PAPER, 'jlt.tex')] + sorted(
    os.path.join(PAPER, 'sections', f) for f in os.listdir(os.path.join(PAPER, 'sections'))
    if f.endswith('.tex'))
TEX = {os.path.relpath(p, PAPER): Tex(p) for p in texfiles}

std = stdindex.build(STDSRC)

decls = {}
fields = []
uses_rows = []
for ln in open(DUMP, encoding='utf-8'):
    parts = ln.rstrip('\n').split('\t')
    if parts[0] == 'DECL':
        name, mod, kind, parent, internal = parts[1:6]
        decls[name] = (mod.split('.', 1)[1] if '.' in mod else mod, kind, parent or None,
                       internal == 'true')
    elif parts[0] == 'FIELD':
        fields.append(parts[1])
    elif parts[0] == 'USES':
        uses_rows.append(tuple(parts[1:4]))
MODULES = sorted({d[0] for d in decls.values()})
CORE = set()
for ln in open(DUMP, encoding='utf-8'):
    if ln.startswith('CORE\t'):
        CORE.add(ln.split('\t')[1].strip())
MODULE_ALIAS = {'Machine': 'Objects', 'Temp': 'Objects', 'Record': 'Objects'}

# suffix index: last k components -> decl names
suffix = defaultdict(list)
AUX = {'below', 'brecOn', 'binductionOn', 'ibelow', 'casesOn', 'recOn', 'rec', 'noConfusion',
       'noConfusionType', 'ctorIdx', 'ctorElim', 'ctorElimType', 'sizeOf_spec', 'inj', 'injEq', '_flat_ctor'}


def auxiliary(n):
    return any(c in AUX or c.startswith('_') or c.startswith('match_') or c.startswith('proof_')
               for c in n.split('.')[2:])


for n, (mod, kind, parent, internal) in decls.items():
    if internal or auxiliary(n):
        continue
    comps = n.split('.')
    for k in range(1, len(comps) + 1):
        suffix['.'.join(comps[-k:])].append(n)


def resolve_lean(written):
    """(resolved full name or None, how)."""
    w = written
    comps = w.split('.')
    if w in MODULES or w in MODULE_ALIAS:
        return None, 'module'
    if w in CORE:
        return None, 'core'
    if len(comps) > 1 and (comps[0] in MODULES or comps[0] in MODULE_ALIAS):
        mod = MODULE_ALIAS.get(comps[0], comps[0])
        rest = '.'.join(comps[1:]) if comps[0] not in MODULE_ALIAS else w
        c = [n for n in suffix.get(rest, []) if decls[n][0] == mod]
        if len(c) == 1:
            return c[0], 'module-suffix'
        if len(c) > 1:
            c.sort(key=len)
            return c[0], 'ambiguous:%d' % len(c)
        other = suffix.get(rest, [])
        if other:
            return None, 'wrong-module:' + ','.join(sorted({decls[n][0] for n in other}))
        return None, 'unresolved'
    c = suffix.get(w, [])
    if len(c) == 1:
        return c[0], 'suffix'
    if len(c) > 1:
        c.sort(key=lambda n: (decls[n][0] != 'Featherweight', len(n)))
        return c[0], 'ambiguous:%d(%s)' % (len(c), ','.join(sorted(decls[n][0] for n in c)))
    return None, 'unresolved'


# ====================================================================== citations of the standard

NAME_RE = r'[a-z][a-z0-9_]*(?:\.[a-z0-9_]+)*'
PARA_RE = r'/\s*\d+(?:\.\d+)*(?:--\d+)?'
CONT_RE = re.compile(r'(?:\s*,\s*|\s+and~?\s*|\s*and~)(' + PARA_RE + r')')


def expand(p):
    p = p.replace('/', '').strip()
    if '--' in p:
        a, b = p.split('--')
        return [str(i) for i in range(int(a), int(b) + 1)]
    return [p]


def std_cites_in(text, base):
    """Yield (pos, name, para) for \\texttt{name}/p, /q in text (offset base)."""
    for m in re.finditer(r'\\texttt\{(' + NAME_RE + r')\}', text):
        name = m.group(1)
        if '.' not in name and name not in std:
            continue                     # a C++ word such as int or byte, not a clause
        j = m.end()
        paras = []
        pm = re.match(PARA_RE, text[j:])
        if pm:
            paras += expand(pm.group(0))
            j += pm.end()
            while True:
                cm = CONT_RE.match(text, j)
                if not cm:
                    break
                paras += expand(cm.group(1))
                j = cm.end()
        yield base + m.start(), name, paras


cite_spans = defaultdict(list)       # file -> [(start, end)] of \cite[...]{cpp23standard} optargs
paper_std = []                       # (file, line, pos, name, para, context)
for rel, tx in TEX.items():
    t = tx.text
    for m in re.finditer(r'\\cite\[', t):
        s = m.end() - 1
        e = balanced(t, s, '[', ']')
        if not t.startswith('{cpp23standard}', e):
            continue
        cite_spans[rel].append((s, e))
        for pos, name, paras in std_cites_in(t[s:e], s):
            for p in (paras or ['']):
                paper_std.append((rel, tx.line(pos), pos, name, p, 'cite'))
    # \texttt{name} outside citations that names a clause
    for pos, name, paras in std_cites_in(t, 0):
        if any(a <= pos < b for a, b in cite_spans[rel]):
            continue
        if '.' not in name and not paras:
            continue                     # a one-word name outside a citation, e.g. using: C++ text
        if '.' not in name and name not in std:
            continue
        if name not in std and not paras:
            # lowercase dotted that is not a clause: a file path or a C++ name, not a citation
            if not re.fullmatch(r'[a-z]+(\.[a-z0-9]+)+', name):
                continue
        for p in (paras or ['']):
            paper_std.append((rel, tx.line(pos), pos, name, p, 'texttt'))

lean_std = []
for fn in sorted(os.listdir(LEANDIR)):
    if not fn.endswith('.lean'):
        continue
    depth = 0
    for i, ln in enumerate(open(os.path.join(LEANDIR, fn), encoding='utf-8'), 1):
        # the comment part of the line: inside /- ... -/ or after --
        com = ''
        j = 0
        while j < len(ln):
            if ln.startswith('/-', j):
                depth += 1
                j += 2
                continue
            if depth and ln.startswith('-/', j):
                depth -= 1
                j += 2
                continue
            if not depth and ln.startswith('--', j):
                com += ln[j:]
                break
            if depth:
                com += ln[j]
            j += 1
        for m in re.finditer(r'\[(' + NAME_RE + r')\](' + PARA_RE + r')?', com):
            if '.' not in m.group(1) and m.group(1) not in std:
                continue
            for p in (expand(m.group(2)) if m.group(2) else ['']):
                lean_std.append(('lean/Jlt/' + fn, i, m.group(1), p))

# ====================================================================== Lean names in the paper

cpp_words = set(vocab.CPP_STOPLIST)
for tx in TEX.values():
    for m in re.finditer(r'\\cppinline\{([^{}]*)\}', tx.text):
        cpp_words.update(re.findall(r'[A-Za-z_][A-Za-z0-9_]*', m.group(1)))
    for m in re.finditer(r'\\begin\{cpp\}(.*?)\\end\{cpp\}', tx.text, re.S):
        cpp_words.update(re.findall(r'[A-Za-z_][A-Za-z0-9_]*', m.group(1)))

texttt_all = []   # (file, line, pos, written)
for rel, tx in TEX.items():
    for m in re.finditer(r'\\texttt\{', tx.text):
        s = m.end() - 1
        try:
            e = balanced(tx.text, s)
        except ValueError:
            continue
        inner = tx.text[s + 1:e - 1]
        w = re.sub(r'\\allowbreak|\\,|\s', '', inner).replace('\\_', '_')
        texttt_all.append((rel, tx.line(m.start()), m.start(), w))

# the Lean column of tab:transcription, to accept bare lowercase names there
trans_tex = TEX['sections/a-fjlt.tex']
trans_rows = table_rows(trans_tex, 'tab:transcription')
cond_col_lines = {line for line, cells, group in table_rows(trans_tex, 'tab:kernel-conditions')}
lean_col_lines = set()
for line, cells, group in trans_rows:
    if len(cells) >= 3:
        lean_col_lines.add(line)

IDENT = re.compile(r"[A-Za-z_][A-Za-z0-9_']*(?:\.[A-Za-z_][A-Za-z0-9_']*)*")
paper_lean = []    # (file, line, pos, written, resolved, how)
other_tt = []
std_names_seen = {(f, p) for f, _, p, _, _, _ in paper_std}
for rel, line, pos, w in texttt_all:
    if (rel, pos) in std_names_seen or any(a <= pos < b for a, b in cite_spans[rel]):
        continue
    if not IDENT.fullmatch(w):
        other_tt.append((rel, line, w))
        continue
    if re.fullmatch(NAME_RE, w) and '.' in w:      # lowercase dotted: a clause (checked in check 4)
        other_tt.append((rel, line, w))
        continue
    if w in vocab.LEAN_PLACEHOLDERS:            # the convention's own example, not a citation
        other_tt.append((rel, line, w))
        continue
    res, how = resolve_lean(w)
    if rel == 'sections/a-fjlt.tex' and line in cond_col_lines and '.' not in w:
        # the Lean column of tab:kernel-conditions names fields of Program.admitted
        res, how = resolve_lean('Program.admitted.' + w)
        how = 'field:' + how
    dotted = '.' in w
    lean_like = dotted or '_' in w or any(c.isupper() for c in w) or "'" in w
    if how in ('module', 'core'):
        paper_lean.append((rel, line, pos, w, None, how))
    elif w in cpp_words and not dotted:
        other_tt.append((rel, line, w))
    elif res:
        paper_lean.append((rel, line, pos, w, res, how))
    elif lean_like or (rel == 'sections/a-fjlt.tex' and line in lean_col_lines):
        paper_lean.append((rel, line, pos, w, None, how))
    else:
        other_tt.append((rel, line, w))

# ====================================================================== database

if os.path.exists(DB):
    os.remove(DB)
db = sqlite3.connect(DB)
db.execute('PRAGMA foreign_keys = ON')
db.executescript(open(os.path.join(HERE, 'schema.sql')).read())
db.execute('PRAGMA foreign_keys = ON')

violations = defaultdict(list)     # check id -> [(location, detail)]


def viol(cid, loc, detail):
    violations[cid].append((loc, detail))


def try_insert(sql, args, vtable=None, vargs=None, cid=None, loc=None):
    try:
        db.execute(sql, args)
        return True
    except sqlite3.IntegrityError as e:
        if vtable:
            db.execute('INSERT INTO %s VALUES (%s)' % (vtable, ','.join('?' * len(vargs))),
                       tuple(vargs[:-1]) + (str(vargs[-1]) + ' [' + str(e) + ']',))
        if cid:
            viol(cid, loc, '%s: %s' % (e, args))
        return False


for name, e in std.items():
    db.execute('INSERT INTO std_clause VALUES (?,?,?,?,?)',
               (name, e['file'], e['level'], e['parent'], e['paras']))
    for it in e['items']:
        db.execute('INSERT INTO std_item VALUES (?,?)', (name, it))
for n, (mod, kind, parent, internal) in decls.items():
    db.execute('INSERT INTO lean_decl VALUES (?,?,?,?,?)', (n, mod, kind, parent, int(internal)))

# labels
labels = {}
for rel, tx in TEX.items():
    for m in re.finditer(r'\\label\{([^}]+)\}', tx.text):
        lab = m.group(1)
        if lab in labels:
            db.execute('INSERT INTO label_violations VALUES (?,?,?,?)',
                       (lab, rel, tx.line(m.start()), 'duplicate of %s:%d' % labels[lab]))
            viol('6', '%s:%d' % (rel, tx.line(m.start())), 'duplicate \\label{%s}' % lab)
            continue
        labels[lab] = (rel, tx.line(m.start()))
        db.execute('INSERT INTO label VALUES (?,?,?)', (lab, rel, tx.line(m.start())))

# tables' spans for \ref context
table_spans = defaultdict(list)
for rel, tx in TEX.items():
    for m in re.finditer(r'\\begin\{(table|longtable)\}', tx.text):
        end = tx.text.index('\\end{%s}' % m.group(1), m.end())
        lm = re.search(r'\\label\{(tab:[^}]+)\}', tx.text[m.start():end])
        table_spans[rel].append((m.start(), end, lm.group(1) if lm else '?'))
for rel, tx in TEX.items():
    for m in re.finditer(r'\\(?:eq)?ref\{([^}]+)\}', tx.text):
        tgt = m.group(1)
        intab = next((lab for a, b, lab in table_spans[rel] if a <= m.start() <= b), None)
        ok = tgt in labels
        db.execute('INSERT INTO paper_ref VALUES (?,?,?,?,?)', (rel, tx.line(m.start()), tgt, intab, int(ok)))

# posture clauses
post = TEX['sections/2-posture.tex']
rule_of = {}
for m in re.finditer(r'\\paragraph\{Rule (\d)', post.text):
    rule_of[m.start()] = int(m.group(1))
for m in re.finditer(r'\\textbf\{\((\d[ab]?)\)\}~?(.*)', post.text):
    cid = m.group(1)
    rno = int(cid[0])
    db.execute('INSERT INTO posture_clause VALUES (?,?,?,?,?)',
               (cid, rno, plain(m.group(2)), post.rel, post.line(m.start())))
m3 = re.search(r'\\paragraph\{Rule 3[^}]*\}\s*\\phantomsection\\label\{def:rule3\}\s*(.*)', post.text)
db.execute('INSERT INTO posture_clause VALUES (?,?,?,?,?)',
           ('3', 3, plain(m3.group(1)), post.rel, post.line(m3.start(1))))

# ---------------------------------------------------------------- Table 1 (tab:kernel-conditions, Appendix D)
fj = TEX['sections/2-fjlt.tex']
ct = TEX['sections/a-fjlt.tex']          # the table of conditions is in Appendix D since 93908737c
t1 = table_rows(ct, 'tab:kernel-conditions')
conds = []   # (id, statement, clause, line, raw)
cond_group = {}
cond_leancol = {}
table_fields = {}
for i, (line, cells, group) in enumerate(t1, 1):
    cid = 'C%02d' % i
    while len(cells) < 3:
        cells.append('')
    clause = plain(cells[1])
    conds.append((cid, plain(cells[0]), clause or None, line, cells[0]))
    cond_group[cid] = group
    cond_leancol[cid] = plain(cells[2])
    table_fields[cid] = [w.replace('\\_', '_') for w in re.findall(r'\\texttt\{([^{}]*)\}', cells[2])]
    if not table_fields[cid] and cond_leancol[cid] not in ('in the resolved program', 'in the source', 'assumed'):   # assumed: a hypothesis no field states (caption)
        viol('3', '%s:%d' % (ct.rel, line), '%s: Lean column "%s" names no field and is no reading' % (cid, cond_leancol[cid]))


def stems(s):
    words = re.findall(r"[a-z]+", s.lower())
    return {w[:4] for w in words if len(w) >= 3 and w not in vocab.STOP}


def best_condition(text, want_clause=None, want_fields=None):
    st = stems(text)
    if not st:
        return None, 0.0
    scored = []
    for cid, stmt, clause, _, _ in conds:
        cs = stems(stmt)
        sc = len(st & cs) / len(st)
        if want_clause and clause == want_clause:
            sc += 0.15
        scored.append((sc, cid))
    scored.sort(reverse=True)
    if len(scored) > 1 and scored[0][0] - scored[1][0] < 0.05:
        # a tie of wordings (C06 and C21 differ in one word): the row whose Lean column gives the field
        tied = [c for sc, c in scored if scored[0][0] - sc < 0.05]
        if want_fields:
            byf = [c for c in tied if set(want_fields) & set(table_fields.get(c, []))]
            if len(byf) == 1:
                return byf[0], scored[0][0]
        return None, scored[0][0]
    return scored[0][1], scored[0][0]


def cover(cid, text):
    """share of the condition's word stems that occur in text"""
    cs = stems(next(c[1] for c in conds if c[0] == cid))
    return len(cs & stems(text)) / len(cs) if cs else 0.0


# ---------------------------------------------------------------- Program.admitted doc comment
inst_path = os.path.join(LEANDIR, 'Instances.lean')
inst = open(inst_path, encoding='utf-8').read()
si = inst.index('structure Program.admitted')
ds = inst.rindex('/--', 0, si)
doc = inst[ds:si]
doc_line0 = inst[:ds].count('\n') + 1
bullets = []   # (fields, text, line)
for m in re.finditer(r'^\* ((?:`[^`]+`(?:, )?)+):(.*?)(?=^\* |^\s*$|-/)', doc, re.M | re.S):
    fl = re.findall(r'`([^`]+)`', m.group(1))
    bullets.append((fl, re.sub(r'\s+', ' ', m.group(2)).strip(), doc_line0 + doc[:m.start()].count('\n')))
tail = re.search(r'\n\n(The integer-literal.*?)-/', doc, re.S)
tail_text = re.sub(r'\s+', ' ', tail.group(1)) if tail else ''
for f in fields:
    btxt = next((b[1] for b in bullets if f in b[0]), None)
    db.execute('INSERT INTO admitted_field VALUES (?,?)', (f, btxt or ''))
    if btxt is None:
        viol('3', 'lean/Jlt/Instances.lean', 'field %s has no bullet in the doc comment' % f)
for b in bullets:
    for f in b[0]:
        if f not in fields:
            viol('3', 'lean/Jlt/Instances.lean:%d' % b[2], 'doc comment names `%s`, which is no field' % f)

# fragments of the doc comment -> conditions
frag_rows = []   # (field(s), fragment, clause, line)
for fl, txt, line in bullets:
    body = txt
    if 'They hold the rows written in the rules:' in body:
        body = body.split('They hold the rows written in the rules:', 1)[1]
    for frag in re.split(r';', body):
        frag = frag.strip().rstrip('.')
        if not frag:
            continue
        cm = re.search(r'\((1a|1b|2a|2b|3)\b', frag)
        frag_rows.append((fl, frag, cm.group(1) if cm else None, line))

# kind: by the Lean column (a field: asked; "in the resolved program" / "in the source": a reading)
kind_of = {c[0]: ('asked' if table_fields[c[0]] else 'reading') for c in conds}

cond_field = defaultdict(list)   # the doc comment's reading: cid -> [(field, fragment, how, clause, line)]
for fl, frag, clause, line in frag_rows:
    if frag.startswith('no row of the table'):
        continue
    override = vocab.FRAGMENT_OVERRIDES.get(frag[:40])
    if override is not None:
        cid, how = override, 'hand'
    else:
        cid, sc = best_condition(frag, clause, fl)
        how = 'auto:%.2f' % sc
        if sc < 0.5:
            cid = None
    if cid is None and len(fl) > 1:
        # a fragment for several fields: each field reads as the row of the table whose words it covers best
        per = {}
        for f in fl:
            cands = [c for c in table_fields if f in table_fields[c]]
            if cands:
                c = max(cands, key=lambda c: cover(c, frag))
                if cover(c, frag) >= 0.5:
                    per[f] = c
        if len(per) == len(fl):
            for f, c in per.items():
                cond_field[c].append((f, frag, 'per-field:%.2f' % cover(c, frag), clause, line))
            continue
    if cid is None:
        viol('3', 'lean/Jlt/Instances.lean:%d' % line,
             'doc fragment of %s matches no row of Table 1: "%s"' % ('/'.join(fl), frag))
        continue
    for f in fl:
        cond_field[cid].append((f, frag, how, clause, line))
    if not set(fl) & set(table_fields[cid]):
        viol('3', 'lean/Jlt/Instances.lean:%d' % line,
             'doc fragment of `%s` reads as %s ("%s..."), whose Lean column in tab:kernel-conditions is "%s"' % (
                 '`, `'.join(fl), cid, conds[int(cid[1:]) - 1][1][:50], cond_leancol[cid]))

# the tail paragraph: readings and consequences
tail_map = {}
for m in re.finditer(r'The ([a-z-]+) row and the ([a-z-]+) row are readings', tail_text):
    tail_map[m.group(1)] = 'reading'
    tail_map[m.group(2)] = 'reading'
for nick, k in tail_map.items():
    cid, sc = best_condition(nick.replace('-', ' '))
    if nick in vocab.NICK_OVERRIDES:
        cid = vocab.NICK_OVERRIDES[nick]
    if cid is None or (sc < 0.5 and nick not in vocab.NICK_OVERRIDES):
        viol('3', 'lean/Jlt/Instances.lean (doc comment, last paragraph)',
             'the doc comment calls "the %s row" a %s; Table 1 has no such row' % (nick, k))
        continue
    if kind_of[cid] != k:
        viol('3', 'lean/Jlt/Instances.lean (doc comment, last paragraph)',
             'the doc comment calls "the %s row" (%s) a %s; its Lean column says "%s"' % (nick, cid, k, cond_leancol[cid]))

for cid, stmt, clause, line, raw in conds:
    try_insert('INSERT INTO condition VALUES (?,?,?,?,?,?,?,?,?)',
               (cid, 'FJlt', kind_of[cid], stmt, clause, cond_group[cid], cond_leancol[cid], ct.rel, line),
               cid='2-cond', loc='%s:%d' % (ct.rel, line))
    for pos, name, paras in std_cites_in(raw, 0):
        for p in (paras or ['']):
            try_insert('INSERT INTO condition_cites VALUES (?,?,?,?,?,?)',
                       (cid, name, p, 'table1', ct.rel, line), cid='4', loc='%s:%d' % (ct.rel, line))

# condition_field: the Lean column, checked against the doc comment of Program.admitted
for cid, stmt, clause, line, raw in conds:
    for f in table_fields[cid]:
        if f not in fields:
            viol('3', '%s:%d' % (ct.rel, line), '%s: Lean column names `%s`, which is no field of Program.admitted' % (cid, f))
            continue
        b = next((b for b in bullets if f in b[0]), None)
        frags = [fr for fl, fr, _, _ in frag_rows if f in fl]
        best = max(frags, key=lambda fr: cover(cid, fr), default='')
        docread = [m for m in cond_field.get(cid, []) if m[0] == f]
        if docread:
            best = docread[0][1]
        ok = bool(docread) or (best and cover(cid, best) >= 0.5 and not best.startswith('no row of the table'))
        db.execute('INSERT INTO condition_field VALUES (?,?,?,?)',
                   (cid, f, best if ok else '', ('table; doc agrees (%s)' % (docread[0][2] if docread else 'cover %.2f' % cover(cid, best))) if ok else 'table; doc silent'))
        if not ok:
            loc = 'lean/Jlt/Instances.lean:%d vs %s:%d' % (b[2] if b else 0, ct.rel, line)
            if best.startswith('no row of the table'):
                viol('3', loc, '%s ("%s...") gives field `%s`; the doc comment of `%s` says "%s"' % (
                    cid, stmt[:50], f, f, best[:80]))
            else:
                viol('3', loc, '%s ("%s...") gives field `%s`; no fragment of the doc of `%s` says it (best cover %.2f: "%s")' % (
                    cid, stmt[:50], f, f, cover(cid, best) if best else 0, best[:60]))
        for fl, frag, how, fclause, fline in cond_field.get(cid, []):
            if fclause and fclause != clause:
                viol('7', 'lean/Jlt/Instances.lean:%d vs %s:%d' % (fline, ct.rel, line),
                     '%s: doc comment gives clause %s, Table 1 gives %s' % (cid, fclause, clause or 'none'))
    if len(table_fields[cid]) > 1:
        viol('3-multi', '%s:%d' % (ct.rel, line), '%s: Lean column gives several fields: %s' % (cid, ', '.join(table_fields[cid])))
for f in fields:
    if not any(f in table_fields[c] for c in table_fields):
        viol('3', 'lean/Jlt/Instances.lean', 'field `%s` is in the Lean column of no row of tab:kernel-conditions' % f)

# ---------------------------------------------------------------- tab:plugs
fa = TEX['sections/a-fjlt.tex']
plugs = []
kind_count = defaultdict(int)
for i, (line, cells, group) in enumerate(table_rows(fa, 'tab:plugs'), 1):
    kind = plain(cells[0])
    kind_count[kind] += 1
    plugs.append((i, kind, kind_count[kind], cells, line))
    db.execute('INSERT INTO plug VALUES (?,?,?,?,?,?,?)',
               (i, kind, kind_count[kind], plain(cells[1]), plain(cells[2]), fa.rel, line))
    for c in cells[1:]:
        s = c
        for m in re.finditer(r'\\cite\[', s):
            e = balanced(s, m.end() - 1, '[', ']')
            for pos, name, paras in std_cites_in(s[m.end() - 1:e], 0):
                for p in (paras or ['']):
                    try_insert('INSERT INTO plug_cites VALUES (?,?,?)', (i, name, p), cid='4', loc='%s:%d' % (fa.rel, line))
        for m in re.finditer(r'\\texttt\{([^{}]*)\}', s):
            w = m.group(1).replace('\\_', '_')
            if IDENT.fullmatch(w) and any(ch.isupper() for ch in w):
                res, how = resolve_lean(w)
                if res:
                    db.execute('INSERT INTO plug_lean VALUES (?,?)', (i, res))


def plug_by(kind_word, ordinal):
    kinds = [k for k in kind_count if kind_word.lower() in k.lower()]
    # ordinal among all rows whose kind contains the word, in table order
    rows = [p for p in plugs if p[1] in kinds]
    return rows[ordinal - 1] if 0 < ordinal <= len(rows) else None


def plug_by_text(words):
    hits = [p for p in plugs if all(w.lower() in plain(p[3][1]).lower() for w in words)]
    return hits


# ---------------------------------------------------------------- rules from the figures
rules = {}   # name -> (figure, line)
rule_src = {}   # name -> 'printed' (\\rl in a figure) or 'caption' (named in a figure's caption only)
for m in re.finditer(r'\\begin\{figure\}', fj.text):
    end = fj.text.index('\\end{figure}', m.end())
    seg = fj.text[m.start():end]
    lab = re.search(r'\\label\{(fig:[^}]+)\}', seg).group(1)
    for r in re.finditer(r'\\rl\{([A-Z]-[A-Za-z]+)\}', seg):
        rules.setdefault(r.group(1), (lab, fj.line(m.start() + r.start())))
        rule_src.setdefault(r.group(1), 'printed')
    # a rule the caption defines in words ("\textsc{T-Div} types ... as ..."): in the figure, not printed
    cap = seg.find('\\caption')
    for r in re.finditer(r'\\textsc\{([A-Z]-[A-Za-z]+)\}', seg[cap:] if cap >= 0 else ''):
        if r.group(1) not in rules:
            rules[r.group(1)] = (lab, fj.line(m.start() + cap + r.start()))
            rule_src[r.group(1)] = 'caption'
for name, (fig, line) in rules.items():
    pass

# ---------------------------------------------------------------- tab:transcription
ORD = {'first': 1, 'second': 2, 'third': 3, 'fourth': 4}
row_info = {}
alias_rows = []
row_alias = []   # (row, rule) named in the Needs cell as a variant of the row's rule
variant_of = {}  # variant -> (printed rule it is said to be, line): "\textsc{T-ObjUse} is \textsc{T-Obj} at ..."
for rid, (line, cells, group) in enumerate(trans_rows, 1):
    while len(cells) < 4:
        cells.append('')
    head, cl, le, nd = cells
    loc = '%s:%d' % (fa.rel, line)
    rnames = re.findall(r'\\textsc\{([A-Z]-[A-Za-z]+)\}', head)
    head_plain = plain(head)
    if group.startswith('Conditions'):
        row_kind = 'condition'
    elif rnames and re.fullmatch(r'(\\textsc\{[A-Z]-[A-Za-z]+\}\s*,?\s*)+', head.strip()):
        row_kind = 'rule'
    elif rnames:
        row_kind = 'variant'
    else:
        row_kind = 'other'
    # a rule that the Needs cell defines as another at a struct template, at a body, ...:
    # "\textsc{T-ObjUse} is \textsc{T-Obj} at ..." names T-ObjUse as a rule of this row
    for mm in re.finditer(r'((?:\\textsc\{[A-Z]-[A-Za-z]+\}(?:,\s*|\s+and\s+)?)+)\s+(?:is|are)\s+\\textsc', nd):
        for a in re.findall(r'\\textsc\{([A-Z]-[A-Za-z]+)\}', mm.group(1)):
            if a not in rnames:
                rnames.append(a)
                row_alias.append((rid, a))
            base = re.match(r'\\textsc\{([A-Z]-[A-Za-z]+)\}', nd[mm.end() - len('\\textsc'):])
            if base:
                variant_of[a] = (base.group(1), line)
    if row_kind == 'other' and rnames:
        row_kind = 'variant'
    lean_plain = plain(le)
    if not plain(cl):
        db.execute('INSERT INTO transcription_row_violations VALUES (?,?,?,?,?)',
                   (rid, head_plain, fa.rel, line, 'empty clause list'))
        viol('5', loc, 'row "%s": empty Clauses' % head_plain)
    if not lean_plain:
        db.execute('INSERT INTO transcription_row_violations VALUES (?,?,?,?,?)',
                   (rid, head_plain, fa.rel, line, 'empty Lean column'))
        viol('5', loc, 'row "%s": empty Lean column' % head_plain)
    if not try_insert('INSERT INTO transcription_row VALUES (?,?,?,?,?,?,?,?,?)',
                      (rid, group, head_plain, plain(cl), lean_plain, plain(nd), row_kind, fa.rel, line)):
        continue
    for r in rnames:
        db.execute('INSERT INTO row_rule VALUES (?,?)', (rid, r))
    for colname, col in (('clauses', cl), ('needs', nd)):
        for pos, name, paras in std_cites_in(col, 0):
            for p in (paras or ['']):
                try_insert('INSERT INTO row_cites VALUES (?,?,?,?)', (rid, name, p, colname), cid='4', loc=loc)
        if colname == 'clauses':
            for m in re.finditer(r'\bas \\textsc\{([A-Z]-[A-Za-z]+)\}', col):
                db.execute('INSERT INTO row_cites_as VALUES (?,?)', (rid, m.group(1)))
    leans = []
    for colname, col in (('lean', le), ('needs', nd)):
        for m in re.finditer(r'\\texttt\{([^{}]*)\}', col):
            w = re.sub(r'\\allowbreak\s*|\s', '', m.group(1)).replace('\\_', '_')
            if not IDENT.fullmatch(w) or (re.fullmatch(NAME_RE, w) and '.' in w):
                continue
            if colname == 'needs' and not (any(ch.isupper() for ch in w) or '_' in w):
                continue
            if w in cpp_words and colname == 'needs':
                continue
            res, how = resolve_lean(w)
            if res:
                db.execute('INSERT INTO row_lean VALUES (?,?,?)', (rid, res, colname))
                if colname == 'lean':
                    leans.append((w, res))
            elif colname == 'lean' and how != 'module':
                leans.append((w, None))
    row_info[rid] = dict(line=line, head=head_plain, rules=rnames, kind=row_kind, leans=leans,
                         needs=nd, group=group, clauses=cl)
    # condition aliases of the last section
    if row_kind == 'condition':
        cm = re.search(r'\((1a|1b|2a|2b|3)\)', head_plain)
        nick = re.sub(r'\s*\((1a|1b|2a|2b|3)\)', '', head_plain)
        key = (nick, line)
        if nick in vocab.NICK_OVERRIDES or key in vocab.NICK_LINE_OVERRIDES:
            cid = vocab.NICK_LINE_OVERRIDES.get(key, vocab.NICK_OVERRIDES.get(nick))
            how = 'hand'
        else:
            cid, sc = best_condition(nick, cm.group(1) if cm else None)
            how = 'auto:%.2f' % sc
            if sc < 0.5:
                cid = None
        for c1 in (cid if isinstance(cid, list) else [cid]):
            alias_rows.append((nick, c1, cm.group(1) if cm else None, rid, line, how))
            db.execute('INSERT INTO condition_alias VALUES (?,?,?,?,?,?,?)',
                       (nick, c1, cm.group(1) if cm else None, 'transcription', how, fa.rel, line))
            if c1:
                for pos, name, paras in std_cites_in(cl, 0):
                    for p in (paras or ['']):
                        try_insert('INSERT OR IGNORE INTO condition_cites VALUES (?,?,?,?,?,?)',
                                   (c1, name, p, 'transcription', fa.rel, line))

# Needs column -> conditions / plugs / clauses (vocabulary of vocab.py)
for rid, ri in row_info.items():
    nd = ri['needs']
    loc = '%s:%d' % (fa.rel, ri['line'])
    if ri['kind'] == 'condition':
        continue
    found = False
    for pat, target in vocab.NEEDS_PHRASES:
        for m in re.finditer(pat, nd):
            found = True
            if target is None:
                viol('7', loc, 'row "%s": Needs names "%s", which is no row of Table 1' % (ri['head'], m.group(0)))
                db.execute('INSERT INTO condition_alias VALUES (?,?,?,?,?,?,?)',
                           (m.group(0), None, None, 'needs', 'hand', fa.rel, ri['line']))
                continue
            for t1_ in (target if isinstance(target, list) else [target]):
                db.execute('INSERT INTO row_needs VALUES (?,?,?,?,?)', (rid, t1_, None, None, m.group(0)))
    for m in re.finditer(r'[Cc]lause\s*~?(1a|1b|2a|2b|3)\b', nd):
        found = True
        db.execute('INSERT INTO row_needs VALUES (?,?,?,?,?)', (rid, None, None, m.group(1), m.group(0)))
    # ordinal references to tab:plugs
    for m in re.finditer(r'(first|second|third|fourth) (reading|boundary|choice) of Table~\\ref\{tab:plugs\}(\s*\(([^)]*)\))?', nd):
        found = True
        p = plug_by(m.group(2), ORD[m.group(1)])
        if p is None:
            viol('7', loc, 'row "%s": "%s" — tab:plugs has no such row' % (ri['head'], plain(m.group(0))))
            continue
        db.execute('INSERT INTO row_needs VALUES (?,?,?,?,?)', (rid, None, p[0], None, plain(m.group(0))))
        if m.group(4):
            desc = m.group(4).strip()
            if desc.lower() not in plain(p[3][1]).lower():
                hit = plug_by_text([desc])
                viol('7', loc, 'row "%s": "%s" picks plug row %d (%s: "%s..."), whose Place does not say "%s"%s' % (
                    ri['head'], plain(m.group(0)), p[0], p[1], plain(p[3][1])[:50], desc,
                    '; "%s" is plug row %s' % (desc, ','.join('%d (%s no. %d)' % (h[0], h[1], h[2]) for h in hit)) if hit else ''))
    for m in re.finditer(r'(?:[Tt]he )?boundary of Table~\\ref\{tab:plugs\} on ([^.\\]+)', nd):
        found = True
        desc = m.group(1).strip()
        words = vocab.BOUNDARY_WORDS.get(desc, desc.split())
        hit = [h for h in plug_by_text(words) if 'oundary' in h[1]]
        if len(hit) != 1:
            viol('7', loc, 'row "%s": "the boundary on %s" matches %d plug rows' % (ri['head'], desc, len(hit)))
        else:
            db.execute('INSERT INTO row_needs VALUES (?,?,?,?,?)', (rid, None, hit[0][0], None, plain(m.group(0))))
    for m in re.finditer(r'reading of Table~\\ref\{tab:plugs\} by \\texttt\{([^}]+)\}(' + PARA_RE + ')?', nd):
        found = True
        name = m.group(1)
        hit = [p for p in plugs if p[1].startswith('Reading') and ('\\texttt{%s}' % name) in p[3][1]]
        if len(hit) != 1:
            viol('7', loc, 'row "%s": "a reading by %s" matches %d plug rows' % (ri['head'], name, len(hit)))
        else:
            db.execute('INSERT INTO row_needs VALUES (?,?,?,?,?)', (rid, None, hit[0][0], None, plain(m.group(0))))
    for words, ph in vocab.PLUG_PHRASES:
        if re.search(ph, nd):
            found = True
            hit = plug_by_text(words)
            if len(hit) != 1:
                viol('7', loc, 'row "%s": "%s" matches %d plug rows' % (ri['head'], ph, len(hit)))
            else:
                db.execute('INSERT INTO row_needs VALUES (?,?,?,?,?)', (rid, None, hit[0][0], None, ph))
    for m in re.finditer(r'^\s*As \\textsc\{([A-Z]-[A-Za-z]+)\}|As \\textsc\{([A-Z]-[A-Za-z]+)\}', nd):
        found = True

# ---------------------------------------------------------------- rules: lean constructor
CTOR_INDUCTIVES = set()
for rid, ri in row_info.items():
    for w, res in ri['leans']:
        if res and decls[res][1] == 'constructor':
            CTOR_INDUCTIVES.add(decls[res][2])


def norm(s):
    return s.replace('-', '_')


rule_ctors = defaultdict(set)
rule_rows = defaultdict(list)
for rid, ri in row_info.items():
    if ri['kind'] not in ('rule',):
        continue
    ctors = [(w, res) for w, res in ri['leans'] if res and decls[res][1] == 'constructor']
    for r in ri['rules']:
        rule_rows[r].append(rid)
        if len(ri['rules']) == 1:
            mine = ctors
        else:
            mine = [c for c in ctors if c[1].split('.')[-1].startswith(norm(r))]
            if not mine:
                viol('2', '%s:%d' % (fa.rel, ri['line']),
                     'row "%s": no constructor of the row can be told to be %s\'s by its name' % (ri['head'], r))
                mine = ctors
        for c in mine:
            rule_ctors[r].add(c[1])
ctor_owner = defaultdict(set)
for r, cs in rule_ctors.items():
    for c in cs:
        ctor_owner[c].add(r)

for r, (fig, line) in sorted(rules.items()):
    cs = sorted(rule_ctors.get(r, []))
    loc = '%s:%d' % (fj.rel, line)
    if len(cs) != 1:
        reason = 'no constructor' if not cs else '%d constructors' % len(cs)
        db.execute('INSERT INTO rule_violations VALUES (?,?,?,?)', (r, fig, ','.join(cs), reason))
        viol('1-rule', loc, 'rule %s: %s (%s)' % (r, reason, ', '.join(c.split('Featherweight.')[-1] for c in cs)))
        continue
    ok = try_insert('INSERT INTO rule VALUES (?,?,?,?,?)', (r, fig, cs[0], fj.rel, line))
    if not ok:
        db.execute('INSERT INTO rule_violations VALUES (?,?,?,?)', (r, fig, cs[0], 'constructor shared with %s' %
                                                                      ','.join(sorted(ctor_owner[cs[0]] - {r}))))
        viol('1-rule', loc, 'rule %s: constructor %s shared with %s' % (r, cs[0], ','.join(sorted(ctor_owner[cs[0]] - {r}))))

# ---------------------------------------------------------------- the Lean's own labels of its constructors
fw_lines = open(os.path.join(LEANDIR, 'Featherweight.lean'), encoding='utf-8').read().split('\n')
ctor_doc = {}
ind = None
docbuf = None
pending = None
for i, ln in enumerate(fw_lines, 1):
    m = re.match(r'(?:mutual\s+)?inductive (\w+)', ln.strip())
    if m:
        ind = m.group(1)
    if docbuf is not None:
        docbuf += ' ' + ln
        if '-/' in ln:
            pending, docbuf = docbuf, None
        continue
    if re.match(r'\s*/--', ln):
        docbuf = ln
        if '-/' in ln:
            pending, docbuf = docbuf, None
        continue
    m = re.match(r'\s*\| (\w+)', ln)
    if m and ind:
        full = [n for n in suffix.get('%s.%s' % (ind, m.group(1)), []) if decls[n][1] == 'constructor']
        if full and pending is not None:
            bold = re.findall(r'\*\*([TEDQ]-[A-Za-z]+)\*\*', pending)
            add = '**Addition**' in pending
            like = re.findall(r'like ([TEDQ]-[A-Za-z]+)', pending)
            ctor_doc[full[0]] = (bold, add, like, i)
            db.execute('INSERT INTO lean_ctor_doc VALUES (?,?,?,?,?)',
                       (full[0], ','.join(bold), int(add), ','.join(like), i))
        pending = None
    elif ln.strip() and not ln.strip().startswith('--'):
        if not ln.startswith(' '):
            pending = None

# ---------------------------------------------------------------- results
ENV = r'theorem|lemma|proposition|corollary|definition|citedtheorem|assumption|conjecture|hypothesis|claim'
results = []
proof_of = {}
proof_ranges = []
for rel, tx in TEX.items():
    t = tx.text
    for m in re.finditer(r'\\begin\{proof\}\[Proof of [^\]]*?\\ref\{([^}]+)\}([^\]]*)\]', t):
        e = t.index('\\end{proof}', m.end())
        m_start = m.end()            # the body, not the title "Proof of ..." (its \refs are no premises)
        proof_of.setdefault(m.group(1), []).append((rel, m_start, e))
        # "Proof of Theorems~\ref{a} to~\ref{b}" / "and~\ref{b}": the proof serves every result from a to b
        for lab2 in re.findall(r'\\ref\{([^}]+)\}', m.group(2)):
            proof_of.setdefault(lab2, []).append((rel, m_start, e))
        rm = re.match(r'\s*to~?\\ref\{([^}]+)\}', m.group(2))
        if rm:
            proof_ranges.append((rel, m.group(1), rm.group(1), m_start, e))
for rel, tx in TEX.items():
    t = tx.text
    for m in re.finditer(r'\\begin\{(' + ENV + r')\}', t):
        env = m.group(1)
        j = m.end()
        title = None
        if t[j:j + 1] == '[':
            k = balanced(t, j, '[', ']')
            title = plain(t[j + 1:k - 1])
            j = k
        e = t.index('\\end{%s}' % env, j)
        lm = re.search(r'\\label\{([^}]+)\}', t[j:e])
        if not lm:
            viol('4-result', '%s:%d' % (rel, tx.line(m.start())), '%s without \\label' % env)
            continue
        lab = lm.group(1)
        spans = [(rel, m.start(), e)]
        after = t[e + len('\\end{%s}' % env):]
        pm = re.match(r'\s*\\begin\{proof\}(?!\[Proof of)', after)
        if pm:
            ps = e + len('\\end{%s}' % env) + pm.start()
            spans.append((rel, ps, t.index('\\end{proof}', ps)))
        spans += proof_of.get(lab, [])
        results.append((lab, env, title, rel, tx.line(m.start()), spans))
# results strictly between the two ends of a proof range get the proof too
for rel, a_, b_, ps, pe in proof_ranges:
    labs = [r[0] for r in results if r[3] == rel]
    if a_ in labs and b_ in labs:
        for lab in labs[labs.index(a_) + 1:labs.index(b_)]:
            for r in results:
                if r[0] == lab and (rel, ps, pe) not in r[5]:
                    r[5].append((rel, ps, pe))

support_worded = {}
for lab, env, title, rel, line, spans in results:
    txt = ' '.join(TEX[r].text[a:b] for r, a, b in spans)
    leans = {res for f, l, pos, w, res, how in paper_lean
             if res and any(f == r and a <= pos <= b for r, a, b in spans)}
    unres = [w for f, l, pos, w, res, how in paper_lean
             if not res and how != 'module' and any(f == r and a <= pos <= b for r, a, b in spans)]
    if env == 'definition':
        support = 'definition'
    elif env == 'citedtheorem':
        support = 'cited'
    elif 'Checked in Lean' in txt or leans or re.search(r'\b[Mm]echanised\b', txt):
        support = 'mechanised'
    elif len(spans) > 1:
        support = 'paper'
    else:
        support = 'cited'
    worded = []
    if re.search(r'Checked in Lean|\b[Mm]echanised\b', txt):
        worded.append('mechanised')
    if re.search(r'on paper', txt):
        worded.append('paper')
    if re.search(r'\bargued\b|\btested\b', txt):
        worded.append('argued')
    if env == 'citedtheorem' or re.search(r'Theorem~\d|\\cite\[[^\]]*(Theorem|p\.)', txt):
        worded.append('cited')
    support_worded[lab] = '+'.join(worded) or None
    try_insert('INSERT INTO result VALUES (?,?,?,?,?,?,?)', (lab, env, title, support, support_worded[lab], rel, line),
               cid='4-result', loc='%s:%d' % (rel, line))
    for n in sorted(leans):
        db.execute('INSERT OR IGNORE INTO result_cites_lean VALUES (?,?)', (lab, n))
    if support == 'mechanised' and not leans:
        db.execute('INSERT INTO result_violations VALUES (?,?,?,?)', (lab, env, support, 'mechanised, but cites no Lean declaration that resolves'))
        viol('4-result', '%s:%d' % (rel, line), '%s %s (%s): says mechanised, cites no Lean declaration that resolves%s' % (
            env, lab, title, (' (unresolved: %s)' % ', '.join(unres)) if unres else ''))
    if not lab.startswith({'theorem': 'thm:', 'lemma': 'lem:', 'proposition': 'prop:',
                           'corollary': 'cor:', 'definition': 'def:', 'citedtheorem': 'thm:'}.get(env, '')):
        viol('naming', '%s:%d' % (rel, line), '%s labelled %s' % (env, lab))

# ---------------------------------------------------------------- result -> result
result_labels = {r[0] for r in results}
rr_edges = defaultdict(set)
for lab, env, title, rel, line, spans in results:
    for r, a, b in spans:
        tx = TEX[r]
        for m in re.finditer(r'\\(?:eq)?ref\{([^}]+)\}', tx.text[a:b]):
            tgt = m.group(1)
            joint = (r, a, b) != spans[0] and any(x[0] == tgt and (r, a, b) in x[5] for x in results)
            if tgt in result_labels and tgt != lab and tgt not in rr_edges[lab] and not joint:
                rr_edges[lab].add(tgt)
                db.execute('INSERT INTO result_cites_result VALUES (?,?,?,?)', (lab, tgt, r, tx.line(a + m.start())))
for cid, fl in table_fields.items():
    for f in fl:
        if f in fields:
            db.execute('INSERT INTO condition_field_all VALUES (?,?)', (cid, f))
for r, cs in rule_ctors.items():
    for c in cs:
        db.execute('INSERT INTO rule_ctor_all VALUES (?,?)', (r, c))

# ---------------------------------------------------------------- uses
for thm, f, how in uses_rows:
    if decls.get(thm, ('', ''))[1] == 'projection':
        continue
    db.execute('INSERT OR IGNORE INTO uses VALUES (?,?,?)', (thm, f, how))

# ---------------------------------------------------------------- paper refs into tables
for rel, line, pos, w, res, how in paper_lean:
    db.execute('INSERT INTO paper_lean_ref VALUES (?,?,?,?,?)', (rel, line, w, res, how))
for rel, line, w in other_tt:
    db.execute('INSERT INTO other_texttt VALUES (?,?,?)', (rel, line, w))
for rel, line, pos, name, p, ctx in paper_std:
    db.execute('INSERT INTO paper_std_ref VALUES (?,?,?,?,?,?)', (rel, line, name, p, ctx, stdindex.check(std, name, p)))
for f, line, name, p in lean_std:
    db.execute('INSERT INTO lean_std_ref VALUES (?,?,?,?,?)', (f, line, name, p, stdindex.check(std, name, p)))
for line, cells, group in table_rows(TEX['sections/a-lean.tex'], 'tab:lean'):
    for m in re.finditer(r'\\texttt\{([A-Za-z]+)\}', cells[0]):
        db.execute('INSERT INTO lean_module_row VALUES (?,?,?,?)', (m.group(1), plain(cells[2]), 'sections/a-lean.tex', line))
db.commit()
graph.build(globals())
posture.build(globals())

# ====================================================================== checks
q = db.execute

# 1. Lean names resolve
for f, line, name, how in q("SELECT file,line,name,how FROM paper_lean_ref WHERE resolved IS NULL AND how NOT IN ('module','core') ORDER BY file,line"):
    viol('1', '%s:%d' % (f, line), '%s (%s)' % (name, how))
for f, line, name, how in q("SELECT file,line,name,how FROM paper_lean_ref WHERE how LIKE 'ambiguous%' ORDER BY file,line"):
    viol('1-ambiguous', '%s:%d' % (f, line), '%s (%s)' % (name, how))
for f, line, name in q("SELECT file,line,name FROM paper_lean_ref WHERE how='module'"):
    if name not in MODULES and name not in MODULE_ALIAS:
        viol('1', '%s:%d' % (f, line), 'module %s' % name)
mods_in_table = {r[0] for r in q('SELECT module FROM lean_module_row')}
for m in MODULES:
    if m not in mods_in_table:
        viol('1-tab:lean', 'sections/a-lean.tex', 'module %s is not in Table tab:lean' % m)
for m in mods_in_table:
    if m not in MODULES:
        viol('1-tab:lean', 'sections/a-lean.tex', 'tab:lean lists %s, no module of Jlt' % m)

# 2. rules in figures vs rows
named_rules = {r[0] for r in q('SELECT DISTINCT rule FROM row_rule')}
rule_row_rules = {r[0] for r in q("SELECT DISTINCT rr.rule FROM row_rule rr JOIN transcription_row t ON t.id=rr.row WHERE t.row_kind='rule'")}
for r, (fig, line) in sorted(rules.items()):
    if r not in rule_row_rules and not (rule_src.get(r) == 'caption' and r in named_rules):
        viol('2', '%s:%d' % (fj.rel, line), 'rule %s (%s) has no row of its own in tab:transcription%s' % (
            r, fig, ' (only in a variant row)' if r in named_rules else ''))
alias_of = {a: rid for rid, a in row_alias}
for r in sorted(named_rules - set(rules)):
    if r in variant_of and variant_of[r][0] in rules:
        viol('2-variant', '%s:%d' % (fa.rel, variant_of[r][1]), 'rule %s is in no figure; its row says it is %s, printed in %s (listed, not judged)' % (
            r, variant_of[r][0], rules[variant_of[r][0]][0]))
        continue
    viol('2', 'sections/a-fjlt.tex', 'tab:transcription names %s, which is in no figure%s' % (
        r, ' (defined only in the Needs cell of its row, as a variant)' if r in alias_of else ''))
for r in sorted(rule_src):
    if rule_src[r] == 'caption':
        viol('2-caption', '%s:%d' % (fj.rel, rules[r][1]), 'rule %s is named in the caption of %s, not printed' % (r, rules[r][0]))
for rid, ri in row_info.items():
    for w, res in ri['leans']:
        if res is None:
            viol('2', '%s:%d' % (fa.rel, ri['line']), 'row "%s": Lean name %s does not resolve' % (ri['head'], w))
    if ri['kind'] in ('rule', 'variant'):
        if not any(res and decls[res][1] == 'constructor' for w, res in ri['leans']):
            viol('2', '%s:%d' % (fa.rel, ri['line']), 'row "%s": no constructor among its Lean names (%s)' % (
                ri['head'], ', '.join(w for w, _ in ri['leans'])))
# constructors of the rule inductives that no row names
named_ctors = {r[0] for r in q("SELECT lean_decl FROM row_lean")}
for n, (mod, kind, parent, internal) in sorted(decls.items()):
    if kind == 'constructor' and parent in CTOR_INDUCTIVES and n not in named_ctors:
        viol('2-ctor', mod, 'constructor %s of %s is named by no row of tab:transcription' % (
            n.split('Featherweight.')[-1], parent.split('Featherweight.')[-1]))

# 3. conditions named by tab:transcription
named_conds = {r[0] for r in q('SELECT condition FROM condition_alias WHERE condition IS NOT NULL')} | \
              {r[0] for r in q('SELECT condition FROM row_needs WHERE condition IS NOT NULL')}
for cid, stmt, clause, line, raw in conds:
    if cid not in named_conds:
        viol('3', '%s:%d' % (ct.rel, line), '%s ("%s...") is named by no row of tab:transcription' % (cid, stmt[:70]))
for nick, cid, cl, rid, line, how in alias_rows:
    if cid is None:
        viol('3', '%s:%d' % (fa.rel, line), 'tab:transcription condition row "%s" matches no row of Table 1' % nick)
dup = defaultdict(list)
for nick, cid, cl, rid, line, how in alias_rows:
    if isinstance(vocab.NICK_OVERRIDES.get(nick), list):
        continue                     # one row of tab:transcription for two rows of Table 1, typed so in vocab.py
    dup[nick].append((cid, line))
for nick, xs in dup.items():
    if len(xs) > 1:
        viol('7', ', '.join('%s:%d' % (fa.rel, l) for _, l in xs),
             'the name "%s" is used for %d rows (%s)' % (nick, len(xs), ', '.join(str(c) for c, _ in xs)))

# 4. standard clauses resolve
for f, line, name, p, ctx, prob in q('SELECT file,line,name,para,context,problem FROM paper_std_ref WHERE problem IS NOT NULL ORDER BY file,line'):
    viol('4', '%s:%d' % (f, line), '%s%s: %s' % (name, '/' + p if p else '', prob))
for f, line, name, p, prob in q('SELECT file,line,name,para,problem FROM lean_std_ref WHERE problem IS NOT NULL ORDER BY file,line'):
    viol('4-lean', '%s:%d' % (f, line), '[%s]%s: %s' % (name, '/' + p if p else '', prob))

# 5. drift and weak citations (listed, not judged)
#  5a. a rule's sentences in the proof of prop:transcription cite clauses its row does not list
prf = proof_of.get('prop:transcription', [])
row_names = defaultdict(set)
for rid, ri in row_info.items():
    names = {(n, p) for _, n, ps in std_cites_in(ri['clauses'], 0) for p in (ps or [''])}
    for m in re.finditer(r'\bas \\textsc\{([A-Z]-[A-Za-z]+)\}', ri['clauses']):
        for rid2, ri2 in row_info.items():
            if m.group(1) in ri2['rules'] and ri2['kind'] == 'rule':
                names |= {(n, p) for _, n, ps in std_cites_in(ri2['clauses'], 0) for p in (ps or [''])}
    for r in ri['rules']:
        row_names[r] |= names
for rel, a, b in prf:
    tx = TEX[rel]
    seg = tx.text[a:b]
    for k, ln in enumerate(seg.split('\n')):
        rs = re.findall(r'\\textsc\{([A-Z]-[A-Za-z]+)\}', ln)
        if not rs:
            continue
        line = tx.line(a) + k
        for _, name, ps in std_cites_in(ln, 0):
            for p in (ps or ['']):
                if not any((name, p) in row_names[r] for r in rs):
                    same = sorted({pp for r in rs for (nn, pp) in row_names[r] if nn == name})
                    viol('5a', '%s:%d' % (rel, line), '%s cites %s%s, which the row%s of %s %s' % (
                        '/'.join(rs), name, '/' + p if p else '', 's' if len(rs) > 1 else '', ', '.join(rs),
                        ('lists only at /' + ', /'.join(x or '(none)' for x in same)) if same else 'does not list'))
#  5b. a clause cited both with and without a paragraph; names cited with several paragraph sets
by_name = defaultdict(list)
for f, line, name, p, ctx, prob in q('SELECT file,line,name,para,context,problem FROM paper_std_ref'):
    by_name[name].append((f, line, p))
for name, xs in sorted(by_name.items()):
    ps = {p for _, _, p in xs}
    if '' in ps and len(ps) > 1:
        viol('5b', '; '.join('%s:%d' % (f, l) for f, l, p in xs if p == ''),
             '%s cited without a paragraph here, elsewhere at /%s' % (name, ', /'.join(sorted(p for p in ps if p))))
#  5c. weak: cited once, without a paragraph
for name, xs in sorted(by_name.items()):
    locs = {(f, l) for f, l, _ in xs}
    if len(locs) == 1 and all(p == '' for _, _, p in xs):
        f, l, _ = xs[0]
        viol('5c', '%s:%d' % (f, l), '%s cited once, without a paragraph' % name)
#  5d. the Lean comments and the paper cite one clause at different paragraphs
lean_by = defaultdict(set)
for f, line, name, p in lean_std:
    lean_by[name].add((p, '%s:%d' % (f, line)))
for name in sorted(set(lean_by) & set(by_name)):
    lp = {p for p, _ in lean_by[name] if p}
    pp = {p for _, _, p in by_name[name] if p}
    if lp and pp and not (lp & pp):
        viol('5d', ', '.join(sorted(l for p, l in lean_by[name] if p)),
             '[%s] at /%s in the Lean, at /%s in the paper' % (name, ', /'.join(sorted(lp)), ', /'.join(sorted(pp))))
#  5e. Table 1 and its tab:transcription row cite different clauses for one condition
t1c = defaultdict(set)
trc = defaultdict(set)
for c, n, p, s in q('SELECT condition,std_clause,para,source FROM condition_cites'):
    (t1c if s == 'table1' else trc)[c].add(n)
for c in sorted(t1c):
    miss = t1c[c] - trc.get(c, set())
    if miss and c in trc:
        viol('5e', c, 'Table 1 cites %s, its row in tab:transcription does not' % ', '.join(sorted(miss)))

# 6. \ref targets in tables resolve; \ref anywhere
for f, line, tgt, intab in q('SELECT file,line,target,in_table FROM paper_ref WHERE resolves=0'):
    viol('6', '%s:%d' % (f, line), '\\ref{%s}%s does not resolve' % (tgt, ' in ' + intab if intab else ''))

# 7. posture clauses: Table 1 vs tab:transcription condition rows
cl_of = {c[0]: c[2] for c in conds}
for nick, cid, cl, rid, line, how in alias_rows:
    if cid and (cl or None) != (cl_of[cid] or None):
        viol('7', '%s:%d' % (fa.rel, line), 'row "%s" gives clause %s, Table 1 row %s gives %s' % (
            nick, cl or 'none', cid, cl_of[cid] or 'none'))
# rules' Lean names in other places of the paper
for f, line, name, res, how in q("SELECT file,line,name,resolved,how FROM paper_lean_ref WHERE resolved IS NOT NULL"):
    if decls[res][1] == 'constructor' and decls[res][2] in CTOR_INDUCTIVES and res not in named_ctors:
        viol('7', '%s:%d' % (f, line), 'constructor %s cited here is in no row of tab:transcription' % name)

# the Lean's labels of the constructors against the figures and tab:transcription
for r, cs in sorted(rule_ctors.items()):
    for c in sorted(cs):
        d = ctor_doc.get(c)
        short = c.split('Featherweight.')[-1]
        if d is None:
            continue
        bold, add, like, line = d
        if r not in bold:
            viol('7-leandoc', 'lean/Jlt/Featherweight.lean:%d' % line,
                 'tab:transcription gives %s for %s; its doc comment says %s' % (
                     short, r, ('**%s**' % ', '.join(bold)) if bold else ('**Addition**, like %s' % ', '.join(like) if add else 'nothing')))
for c, (bold, add, like, line) in sorted(ctor_doc.items()):
    for b in bold:
        if b not in rules:
            viol('7-leandoc', 'lean/Jlt/Featherweight.lean:%d' % line, 'doc comment of %s names rule %s, in no figure' % (c.split('Featherweight.')[-1], b))
        elif c not in rule_ctors.get(b, set()):
            viol('7-leandoc', 'lean/Jlt/Featherweight.lean:%d' % line, 'doc comment of %s names %s, whose row in tab:transcription does not give it' % (
                c.split('Featherweight.')[-1], b))

# results' claims of the conditions used vs uses
# (reported in the report, not a violation)

graph.checks(globals())
posture.checks(globals())

# 1-tab:lean-stmt. a result that cites a Lean name of module M is among the statements the row of M in tab:lean names
labels_in_order = [r[0] for r in q("SELECT id FROM statement WHERE kind IN ('result','definition') ORDER BY source_file, source_line")]
def row_labels(cell):
    labs = re.findall(r'(?:thm|cor|lem|prop|def):[\w:-]+', cell)
    out = set(labs)
    # "Theorems A to B": the statements between, in the order of the file
    for a, b in re.findall(r'((?:thm|cor|lem|prop|def):[\w:-]+) to ((?:thm|cor|lem|prop|def):[\w:-]+)', cell):
        if a in labels_in_order and b in labels_in_order:
            i, j = labels_in_order.index(a), labels_in_order.index(b)
            out |= set(labels_in_order[min(i, j):max(i, j) + 1])
    return out
def sections_before(sid):
    # the section and paragraph labels before a statement in its file (a permissive reading of "in Section X")
    r = q('SELECT source_file, source_line FROM statement WHERE id=?', (sid,)).fetchone()
    if not r or r[0] not in TEX:
        return set()
    t = TEX[r[0]]
    return {m.group(1) for m in re.finditer(r'\\label\{((?:sec|app):[^}]+)\}', t.text) if t.line(m.start()) <= (r[1] or 0)}
mod_rows = defaultdict(set)
mod_sects = defaultdict(set)
for mod, cell in q('SELECT module, cited_by FROM lean_module_row').fetchall():
    mod_rows[mod] |= row_labels(cell)
    mod_sects[mod] |= set(re.findall(r'(?:sec|app|tab):[\w:-]+', cell))
for concl, ante, how in q("""SELECT p.conclusion, p.antecedent, p.how FROM premise p JOIN statement s ON s.id=p.conclusion
                             WHERE p.how IN ('lean-in-proof','lean-in-statement') AND s.kind='result' ORDER BY 1, 2""").fetchall():
    full = ante[len('lean:'):]
    mod = decls.get(full, (None,))[0] if full in decls else None
    mod = (mod or '').split('.')[-1]
    if not mod:
        continue
    if mod not in mod_rows and mod not in mod_sects:
        viol('1-tab:lean-stmt', concl, 'cites %s of module %s, which has no row in tab:lean' % (full, mod))
    elif concl not in mod_rows[mod] and not (mod_sects[mod] & sections_before(concl)):
        viol('1-tab:lean-stmt', concl, 'cites %s; the row of %s in tab:lean names %s' % (
            full.replace('Jlt.', '', 1), mod, ', '.join(sorted(mod_rows[mod] | mod_sects[mod])) or '(nothing)'))

# ---------------------------------------------------------------- catalogues of forms and entities (catalogue.py)
import catalogue  # noqa: E402
stdcheck = stdindex.check
catalogue.build(globals())
catalogue.checks(globals())
# superseded by G-ctor over the (rule, variant) keys: a rule may have several constructors, one per variant
violations.pop('1-rule', None)
violations.pop('7-leandoc', None)

checks = [
    ('1', 'Lean names cited in the paper resolve (module convention)'),
    ('1-ambiguous', 'Lean names that resolve to several declarations (first taken)'),
    ('1-tab:lean', 'modules of the Lean development vs tab:lean'),
    ('1-tab:lean-stmt', 'a result cites a Lean name of a module whose row in tab:lean does not name the result'),
    ('2', 'rules of the figures vs rows of tab:transcription'),
    ('2-variant', 'rules a row of tab:transcription defines as a printed rule at a struct template (listed, not judged)'),
    ('2-caption', 'rules a figure defines in its caption only (listed, not judged)'),
    ('2-ctor', 'constructors of the rule inductives that no row names'),
    ('2-cond', 'constraint (2): condition id/statement'),
    ('3', 'conditions of Table 1 vs Program.admitted and tab:transcription'),
    ('3-multi', 'a condition whose Lean column gives several fields (listed, not judged)'),
    ('4', 'clauses of the standard cited in the paper resolve in N4950'),
    ('4-lean', 'clauses cited in the Lean comments resolve in N4950'),
    ('4-result', 'constraint (4): results, labels and mechanised support'),
    ('5a', 'drift: proof of prop:transcription cites for a rule a clause its row does not list'),
    ('5b', 'drift: a clause cited without a paragraph where elsewhere with one'),
    ('5c', 'weak: a clause cited once, without a paragraph'),
    ('5d', 'drift: Lean comment and paper cite one clause at disjoint paragraphs'),
    ('5e', 'drift: Table 1 cites a clause for a condition that its tab:transcription row does not'),
    ('6', '\\ref / \\eqref targets resolve; duplicate labels'),
    ('7', 'contradictions between tables'),
    ('naming', 'label prefix vs environment'),
    ('G-key', 'premise: every key resolves (foreign keys; PRAGMA foreign_key_check)'),
    ('G-split', 'two-fact rows of Table 1 split as expected'),
    ('G-orphan', 'condition or field with no edge to a Lean theorem and none (said) to a rule row of Proposition 1'),
    ('G-orphan-lean', 'field used by no Lean theorem that the paper cites'),
    ('G-support', 'support grows along an arrow (conclusion stronger than an antecedent)'),
    ('G-uncited', 'result that is the premise of no statement'),
    ('G-cycle', 'cycles in premise restricted to results'),
    ('G-cycle-rows', 'cycles in premise among rows of tab:transcription (listed)'),
    ('G-ctor', '(rule, variant) <-> constructor'),
    ('G-ctor-also', 'a constructor doc that names a second rule in bold'),
    ('G-prop1', 'hand-read edges of Proposition 1 still match the text'),
    ('G-forms', 'forms, clauses of meaning, mentions: fragments still match'),
    ('G-forms-gap', 'forms without a typing rule, an evaluation rule or a clause of meaning; undetermined forms'),
    ('G-posture', 'a posture clause as the conclusion of an edge'),
    ('D-noprov', 'definition that cites nothing and refers to nothing'),
    ('D-unused', 'definition that no result and no later definition uses'),
    ('D-key', 'provenance source that does not resolve'),
    ('D-cited-unused', 'cited theorem that no statement uses'),
    ('D-hyp', 'rests on a cited theorem of System F without the statement that puts the image in System F (System F tier exempt)'),
    ('D-unanchored', 'source statement (no antecedent) of no input kind'),
    ('G-site', 'arrow or cell of Figure 1 with no statement'),
    ('G-nosite', 'statement with no site (Lean theorems not cited in the paper left out)'),
]
checks += catalogue.CHECKS
checks += posture.CHECKS
hard = {'1', '2', '3', '4', '4-result', '6', '7', '2-cond', '1-tab:lean', 'G-key', 'G-ctor', 'G-orphan', 'G-support', 'G-prop1', 'G-cycle', 'G-forms', 'G-posture'}
known = {c for c, _ in checks}
for c in violations:
    if c not in known:
        checks.append((c, c))
for cid, title in checks:
    db.execute('INSERT INTO check_result VALUES (?,?,?)', (cid, title, len(violations.get(cid, []))))
    for loc, det in violations.get(cid, []):
        db.execute('INSERT INTO violation VALUES (?,?,?)', (cid, loc, det))
db.commit()

# ====================================================================== report
out = []
out.append('Jlt tables as a relational database: report')
out.append('paper: %s' % os.path.abspath(PAPER))
out.append('')
out.append('ROW COUNTS')
for (tname,) in q("SELECT name FROM sqlite_master WHERE type='table' ORDER BY name"):
    out.append('  %-32s %6d' % (tname, q('SELECT count(*) FROM "%s"' % tname).fetchone()[0]))
out.append('')
import triage  # noqa: E402
out.append('CHECKS  (class: (i) paper, (ii) Lean comments, (iii) limit of the check, list = a listing; triage.py)')
for cid, title in checks:
    n = len(violations.get(cid, []))
    cls = triage.TRIAGE.get(cid, ('untriaged', ''))[0] if n else ''
    out.append('  %-15s %4d %-9s %s' % (cid, n, cls, title))
out.append('')
out.append('TRIAGE (read by hand at the head named in triage.py)')
for cid, title in checks:
    if violations.get(cid):
        cls, note = triage.TRIAGE.get(cid, ('untriaged', 'no entry in triage.py'))
        out.append('  %-15s %-9s %s' % (cid, cls, note))
out.append('')
for cid, title in checks:
    vs = violations.get(cid, [])
    if not vs:
        continue
    out.append('== %s: %s (%d)' % (cid, title, len(vs)))
    for loc, det in vs:
        out.append('  %s  %s' % (loc, det))
    out.append('')

graph.report(globals(), out)
posture.report(globals(), out)
catalogue.report(globals(), out)
out.append('FLOW (distinct edges per type, from the views over premise)')
for t, sql in [
    ('std_clause -> condition', 'SELECT count(*) FROM (SELECT DISTINCT condition, std_clause FROM condition_cites)'),
    ('std_clause -> rule', 'SELECT count(*) FROM (SELECT DISTINCT rule, std_clause FROM rule_cites)'),
    ('condition -> rule', 'SELECT count(*) FROM (SELECT DISTINCT rule, condition FROM rule_needs WHERE condition IS NOT NULL)'),
    ('plug (reading/choice/boundary) -> rule', 'SELECT count(*) FROM (SELECT DISTINCT rule, plug FROM rule_needs WHERE plug IS NOT NULL)'),
    ('posture clause -> rule', 'SELECT count(*) FROM (SELECT DISTINCT rule, posture_clause FROM rule_needs WHERE posture_clause IS NOT NULL)'),
    ('condition -> Lean field', 'SELECT count(*) FROM condition_field_all'),
    ('Lean field -> Lean theorem (uses, all)', 'SELECT count(*) FROM uses'),
    ('Lean field -> Lean theorem (uses, theorems the paper cites)', 'SELECT count(*) FROM uses WHERE lean_theorem IN (SELECT resolved FROM paper_lean_ref)'),
    ('rule -> Lean constructor', 'SELECT count(*) FROM rule_ctor_all'),
    ('Lean declaration -> paper result', 'SELECT count(*) FROM result_cites_lean'),
    ('Lean theorem -> paper result', "SELECT count(*) FROM result_cites_lean r JOIN lean_decl d ON d.name=r.lean_decl WHERE d.kind='theorem'"),
    ('result -> result', 'SELECT count(*) FROM result_cites_result'),
    ('result -> result (cited is not a definition)', "SELECT count(*) FROM result_cites_result c JOIN result r ON r.label=c.cited WHERE r.kind<>'definition'"),
]:
    out.append('  %5d  %s' % (q(sql).fetchone()[0], t))
out.append('')
out.append('STRICT CONSTRAINTS (as written in schema.sql; violators in the *_violations tables)')
def cnt(sql):
    return q(sql).fetchone()[0]
cons = [
    ('(1) rule.name PK NOT NULL', cnt('SELECT count(*) FROM rule_violations WHERE rule IS NULL')),
    ('(1) rule.lean_ctor NOT NULL: exactly one constructor', cnt("SELECT count(*) FROM rule_violations WHERE reason LIKE '%constructor%' AND reason NOT LIKE 'constructor shared%'")),
    ('(1) rule.lean_ctor UNIQUE: a constructor serves one rule', cnt("SELECT count(*) FROM rule_violations WHERE reason LIKE 'constructor shared%'")),
    ('(2) condition.id PK NOT NULL, statement NOT NULL UNIQUE, one posture clause', len(violations.get('2-cond', []))),
    ('(3) condition_field: each asked condition exactly one field', cnt("SELECT count(*) FROM condition_field_violations WHERE condition IS NOT NULL")),
    ('(3) condition_field: each field at least one condition', cnt("SELECT count(*) FROM condition_field_violations WHERE condition IS NULL")),
    ('(4) result.label PK NOT NULL (each result has a label)', len([v for v in violations.get('4-result', []) if 'without' in v[1]])),
    ('(4) mechanised result cites >= 1 resolving Lean declaration', cnt('SELECT count(*) FROM result_violations')),
    ('(5) transcription_row.clauses and .lean non-empty', cnt('SELECT count(*) FROM transcription_row_violations')),
    ('(6) \\ref/\\eqref inside tables resolve (of %d)' % cnt('SELECT count(*) FROM paper_ref WHERE in_table IS NOT NULL'),
     cnt('SELECT count(*) FROM paper_ref WHERE in_table IS NOT NULL AND resolves=0')),
    ('(6) \\ref/\\eqref anywhere resolve (of %d)' % cnt('SELECT count(*) FROM paper_ref'), cnt('SELECT count(*) FROM paper_ref WHERE resolves=0')),
    ('    labels unique', cnt('SELECT count(*) FROM label_violations')),
]
for t, n in cons:
    out.append('  %4d  %s' % (n, t))
out.append('')

# uses matrix for theorems the paper cites
cited = {r[0] for r in q('SELECT resolved FROM paper_lean_ref WHERE resolved IS NOT NULL')}
thms = sorted({r[0] for r in q('SELECT lean_theorem FROM uses')} & cited)
abbrev = {f: f for f in fields}
out.append('USES (fields of Program.admitted reached by the proof term, transitively; over-approximation)')
out.append('  %-44s %s' % ('theorem', ' '.join('%-9s' % f[:9] for f in fields)))
ufull = defaultdict(set)
for t, f in q('SELECT lean_theorem, admitted_field FROM uses'):
    ufull[t].add(f)
for t in thms:
    out.append('  %-44s %s' % (t.replace('Jlt.Featherweight.', ''), ' '.join('%-9s' % ('x' if f in ufull[t] else '.') for f in fields)))
nouse = sorted({r[0] for r in q("SELECT resolved FROM paper_lean_ref WHERE resolved IS NOT NULL")} &
               {n for n, (m, k, p, i) in decls.items() if k == 'theorem'} - set(ufull))
out.append('')
out.append('CONDITIONS of tab:kernel-conditions (Appendix D): id clause kind | Lean column | doc comment reads as | statement')
lastg = None
for cid, stmt, clause, line, raw in conds:
    if cond_group[cid] != lastg:
        lastg = cond_group[cid]
        out.append('  [%s]' % lastg)
    ms = cond_field.get(cid, [])
    out.append('  %s %-4s %-8s %-24s %-18s %s' % (cid, clause or '', kind_of[cid], cond_leancol[cid][:24],
                                              ','.join(sorted({m[0] for m in ms})) or '-', stmt[:60]))
out.append('')
out.append('CONDITION ALIASES of tab:transcription')
for nick, cid, cl, rid, line, how in alias_rows:
    out.append('  %-45s -> %-4s %-4s %s (a-fjlt.tex:%d)' % (nick, cid or '-', cl or '', how, line))
out.append('')
out.append('OTHER \\texttt (not classified as Lean or as a clause; audit list, distinct)')
seen = sorted({w for _, _, w in other_tt})
out.append('  ' + ' | '.join(seen))
out.append('')
out.append('HAND-TYPED DATA (vocab.py)')
out.append('  NEEDS_PHRASES: %d patterns; PLUG_PHRASES: %d; BOUNDARY_WORDS: %d; CPP_STOPLIST: %d words; '
           'FRAGMENT_OVERRIDES: %d; NICK_OVERRIDES: %d; NICK_LINE_OVERRIDES: %d' % (
               len(vocab.NEEDS_PHRASES), len(vocab.PLUG_PHRASES), len(vocab.BOUNDARY_WORDS), len(vocab.CPP_STOPLIST),
               len(vocab.FRAGMENT_OVERRIDES), len(vocab.NICK_OVERRIDES), len(vocab.NICK_LINE_OVERRIDES)))
open(REPORT, 'w').write('\n'.join(out) + '\n')
print('\n'.join(out[:60]))
nhard = sum(len(violations.get(c, [])) for c in hard)
sys.exit(1 if nhard else 0)
