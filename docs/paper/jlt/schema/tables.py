"""Two LaTeX table drafts from jlt.db: the kinds of entity that FJlt covers (entities.tex) and the
forms of FJlt (forms.tex), each also as TSV.  Every cell is a query of the database; the only text
typed here is the column headings, the rendering of names, the conversion of the ASCII images of
entity_clause to math (IMG_SUBST), and the cells listed in BY_READING (reported on stdout).

usage: python3 -I tables.py jlt.db OUTDIR
"""
import os
import re
import sqlite3
import sys

DB, OUT = sys.argv[1], sys.argv[2]
os.makedirs(OUT, exist_ok=True)
db = sqlite3.connect(DB)
q = db.execute

BY_READING = []   # (table, row, column, why): cells that the database does not give


# ---------------------------------------------------------------- rendering
def tt(name):
    """A Lean or C++ name in \\texttt, with a break after each dot."""
    s = name.replace('\\', '\\textbackslash{}').replace('_', '\\_').replace('{', '\\{').replace('}', '\\}')
    return '\\texttt{%s}' % s.replace('.', '.\\allowbreak ').replace('\\_', '\\_\\allowbreak{}')


def lean_short(full):
    for pre in ('Jlt.Featherweight.Objects.', 'Jlt.Featherweight.', 'Jlt.'):
        if full.startswith(pre):
            return full[len(pre):] if pre != 'Jlt.Featherweight.Objects.' else 'Objects.' + full[len(pre):]
    return full


def module_of(full):
    r = q('SELECT module FROM lean_decl WHERE name=?', (full,)).fetchone()
    return r[0] if r else ''


def lean_cite(full):
    """Module.name as the paper writes it (Member.fjlt_one_value, Instances.functions_total)."""
    mod = module_of(full).split('.')[-1]
    last = full.split('.')[-1]
    # keep a namespace below the module (Machine., Temp., Record., Posture., Listings.)
    inner = full
    for pre in ('Jlt.Featherweight.Objects.', 'Jlt.Featherweight.', 'Jlt.%s.' % mod, 'Jlt.'):
        if inner.startswith(pre):
            inner = inner[len(pre):]
            break
    if inner.split('.')[0] in ('Machine', 'Temp', 'Record', 'Posture', 'Listings'):
        return inner
    return '%s.%s' % (mod, last) if mod else inner


def sc(rule):
    head, _, tail = rule.partition('-')
    if len(tail) > 9:                                  # StructTemplate: a break inside the camel case
        tail = re.sub(r'(?<=[a-z])(?=[A-Z])', '\\\\allowbreak{}', tail)
    return '\\textsc{%s-\\allowbreak %s}' % (head, tail)


def tex_text(s):
    s = s.replace('\\', '\\textbackslash{}').replace('&', '\\&').replace('%', '\\%').replace('#', '\\#')
    s = s.replace('{', '\\{').replace('}', '\\}').replace('_', '\\_\\allowbreak{}')
    s = s.replace('(r[', '(\\allowbreak r[')
    return s.replace(';', ',')       # no semicolons in prose cells


IMG_SUBST = [   # ASCII of entity_clause.image -> math
    (r'\[\[\[sigma\]\]/alpha\]', r'[\\llbracket\\overline{\\sigma}\\rrbracket/\\overline{\\alpha}]'),
    (r'\[\[([^\]]+)\]\]', r'\\llbracket \1\\rrbracket'),
    (r'\bLambda alpha\.', r'\\Lambda\\overline{\\alpha}.\\,'), (r'\blambda q\.', r'\\lambda\\overline{q}.\\,'),
    (r'\blambda x\.', r'\\lambda\\overline{x}.\\,'), (r'\blambda y\.', r'\\lambda\\overline{y}.\\,'),
    (r'\bf sigma q ', r'f\\,\\overline{\\sigma}\\,\\overline{q}\\,'),
    (r'call_O', r'\\mathit{call}_O'), (r'Bits\^w', r'\\mathit{Bits}^{w}'), (r'Q_i', r'Q_i'),
    (r'\[\[e\]\]', r'\\overline{\\llbracket e\\rrbracket}'),
]
MATHY = re.compile(r'\blambda \w\.|\bLambda \w+\.|\[\[|call_O|Bits\^|^\(\)$|\bf sigma\b')


def math_of(s):
    for a, b in IMG_SUBST:
        s = re.sub(a, b, s)
    return '$%s$' % s


def image_tex(img):
    """'lambda x. [[B]]' -> $\\lambda\\overline{x}.\\,\\llbracket B\\rrbracket$, words stay words."""
    if img == '()':
        return '$()$'
    if not MATHY.search(img):
        return tex_text(img)
    pre, post = '', ''
    m = re.match(r'([a-z ]+):\s*(.*)$', img)            # "record type: product of [[Q_i]]"
    if m:
        pre, img = tex_text(m.group(1)) + ': ', m.group(2)
    m = re.match(r'(.*?)\s*(\([a-z ]+\))$', img)       # "... (projection)"
    if m:
        img, post = m.group(1), ' ' + tex_text(m.group(2))
    m = re.match(r'(.*?)\s+under (\w+)$', img)         # "call_O under Lambda"
    if m:
        img, post = m.group(1), ' under $\\Lambda$' + post
    m = re.match(r'product of (.*)$', img)
    if m:
        return pre + 'product of ' + math_of(m.group(1)) + post
    return pre + math_of(img) + post


def env_ref(label):
    r = q('SELECT kind FROM result WHERE label=?', (label,)).fetchone()
    kind = (r[0] if r else 'statement').capitalize()
    return '%s~\\ref{%s}' % (kind, label)


def cond_keys(rows):
    return ', '.join(sorted({c for (c,) in rows if c}))


def cell_join(items):
    return '\\newline '.join(i for i in items if i)


RULE_ORDER = [r for (r,) in q('SELECT rule FROM rule_key ORDER BY doc_line')]
RANK = {'T': 0, 'Q': 1, 'D': 2, 'E': 3}


def rules_of(forms, judgement=None):
    if not forms:
        return []
    sql = 'SELECT DISTINCT rule FROM form_rule WHERE rule IS NOT NULL AND form IN (%s)' % ','.join('?' * len(forms))
    args = list(forms)
    if judgement:
        sql += ' AND judgement=?'
        args.append(judgement)
    got = {r for (r,) in q(sql, args)}
    return sorted(got, key=lambda r: (RANK.get(r[0], 9), RULE_ORDER.index(r) if r in RULE_ORDER else 999))


def write(name, head, colspec, rows_tex, rows_tsv, caption, label):
    with open(os.path.join(OUT, name + '.tsv'), 'w', encoding='utf-8') as f:
        f.write('\t'.join(head) + '\n')
        for r in rows_tsv:
            f.write('\t'.join(c.replace('\t', ' ').replace('\n', ' | ') for c in r) + '\n')
    hd = ' & '.join(head) + ' \\\\'
    lines = ['% generated by tables.py from jlt.db: do not edit by hand',
             '\\begin{longtable}{@{}%s@{}}' % colspec,
             '\\caption{%s}' % caption, '\\label{%s}\\\\' % label,
             '\\toprule', hd, '\\midrule', '\\endfirsthead',
             '\\toprule', hd, '\\midrule', '\\endhead',
             '\\bottomrule', '\\endfoot']
    for r in rows_tex:
        lines.append(' & '.join(r) + ' \\\\')
    lines.append('\\end{longtable}')
    with open(os.path.join(OUT, name + '.tex'), 'w', encoding='utf-8') as f:
        f.write('\n'.join(lines) + '\n')


def plain_tsv(s):
    s = s.replace('\\allowbreak{}', '').replace('\\allowbreak ', '')
    s = re.sub(r'\\textsc\{([^}]*)\}', r'\1', s)
    s = re.sub(r'\\texttt\{([^}]*)\}', r'\1', s)
    s = s.replace('\\allowbreak ', '').replace('\\newline ', ' | ').replace('\\_', '_').replace('~', ' ')
    s = re.sub(r'\\ref\{([^}]*)\}', r'\1', s)
    return s


# ---------------------------------------------------------------- B1: entities
PLUG_KIND = {pid: kind for pid, kind in q('SELECT id, kind FROM plug')}


def fixes_tex(kind):
    out = []
    for by, plug, post, std, note in q('SELECT by, plug, posture_clause, std_clause, note FROM entity_fixes WHERE kind=? ORDER BY rowid', (kind,)):
        note = tex_text(note) if note else ''
        if plug:
            k = PLUG_KIND.get(plug, 'row').lower()
            if note.startswith(k + ': '):
                note = note[len(k) + 2:]
            out.append('%s, Table~\\ref{tab:plugs} row %d%s' % (k, plug, (': ' + note) if note else ''))
        elif by == 'restriction':
            out.append('restriction, clause (%s)%s' % (post, (': ' + note) if note else ''))
        elif std:
            out.append('standard, %s%s' % (tt(std), (': ' + note) if note else ''))
        else:
            out.append('%s%s' % (by, (': ' + note) if note else ''))
    return out


def lean_tex(kind):
    out = []
    for st, ln, what in q('SELECT statement, lean_name, what FROM entity_result WHERE kind=? ORDER BY rowid', (kind,)):
        parts = []
        if st:
            parts.append(env_ref(st))
        if ln:
            parts.append(tt(lean_cite(ln)))
        out.append(', '.join(parts))
    return out


ent_tex, ent_tsv = [], []
HEAD_E = ['Entity', 'Image in System F', 'Conditions, declared / used', 'Rules of FJlt', 'Meaning fixed by', 'Results']
kinds = [k for (k,) in q('SELECT kind FROM entity_kind ORDER BY rowid')]
skipped = []
for k in kinds:
    decl = [f for (f,) in q("SELECT form FROM entity_form WHERE kind=? AND role='declares' ORDER BY rowid", (k,))]
    use = [f for (f,) in q("SELECT form FROM entity_form WHERE kind=? AND role='uses' ORDER BY rowid", (k,))]
    if not decl and not use:
        skipped.append(k)      # FJlt has no form that declares or uses it (the namespace: resolved away)
        continue
    term, clause, para = q('SELECT standard_term, clause, para FROM entity_kind WHERE kind=?', (k,)).fetchone()
    label = k.replace('specialization (', 'specialisation (')      # British spelling outside the standard's term
    ent = '%s (%s, %s/%s)' % (tex_text(label), tex_text(term), tt(clause), para)
    imgs = [image_tex(i) for (i,) in q('SELECT image FROM entity_clause WHERE kind=? ORDER BY rowid', (k,))]
    cd = cond_keys(q('SELECT condition FROM form_needs WHERE form IN (%s)' % ','.join('?' * len(decl)), decl).fetchall()) if decl else ''
    cu = cond_keys(q('SELECT condition FROM form_needs WHERE form IN (%s)' % ','.join('?' * len(use)), use).fetchall()) if use else ''
    nof = q('SELECT reason FROM entity_noform WHERE kind=?', (k,)).fetchone()
    nodecl = tex_text(re.sub(r'^no form: ', 'no form, ', nof[0])) if nof and not decl else 'no form declares it'
    conds = 'declared: %s\\newline used: %s' % (cd or ('none' if decl else nodecl), cu or ('none' if use else 'no form uses it'))
    rules = ', '.join(sc(r) for r in rules_of(decl + use))
    fixes = cell_join(fixes_tex(k))
    lean = cell_join(lean_tex(k))
    row = [ent, cell_join(imgs), conds, rules, fixes, lean]
    ent_tex.append(row)
    ent_tsv.append([plain_tsv(c) for c in row])

# the call of a function at run time: the machine of objects (Objects.lean)
USE = 'call of a function'
uf = [f for (f,) in q('SELECT form FROM use_form WHERE use=?', (USE,))]
cu = cond_keys(q('SELECT condition FROM form_needs WHERE form IN (%s)' % ','.join('?' * len(uf)), uf).fetchall())
models = []
for ln, in q('SELECT DISTINCT lean_name FROM use_support WHERE use=? ORDER BY rowid', (USE,)):
    cls = ['%s/%s' % (tt(c), p) if p else tt(c) for c, p in q('SELECT std_clause, para FROM lean_models WHERE lean_name=? ORDER BY rowid', (ln,))]
    if cls:
        models.append('%s models %s' % (tt(lean_cite(ln)), ', '.join(cls)))
supp = [tt(lean_cite(ln)) for (ln,) in q('SELECT lean_name FROM use_support WHERE use=? ORDER BY rowid', (USE,))]
fun_img = q("SELECT image FROM entity_clause WHERE kind='function' ORDER BY rowid").fetchone()[0]
BY_READING.append(('entities', USE, 'Image in System F',
                   'the application of the image of the function (mean:call); the database has only the Lean rhs of FForm.cl, case call'))
call_img = '$f\\,\\overline{\\llbracket e\\rrbracket}$ (application of %s)' % image_tex(fun_img)
row = ['%s, at run time (the machine of objects)' % tex_text(USE), call_img,
       'used: %s' % (cu or 'none'), ', '.join(sc(r) for r in rules_of(uf)),
       cell_join(models), cell_join(supp)]
ent_tex.append(row)
ent_tsv.append([plain_tsv(c) for c in row])

write('entities', HEAD_E,
      '>{\\raggedright\\arraybackslash}p{0.15\\linewidth}''>{\\raggedright\\arraybackslash}p{0.14\\linewidth}''>{\\raggedright\\arraybackslash}p{0.12\\linewidth}''>{\\raggedright\\arraybackslash}p{0.13\\linewidth}''>{\\raggedright\\arraybackslash}p{0.18\\linewidth}''>{\\raggedright\\arraybackslash}p{0.15\\linewidth}',
      ent_tex, ent_tsv,
      'The kinds of entity of the standard that FJlt covers, each with its image, the conditions of admission at the forms '
      'that declare and use it (keys of Table~\\ref{tab:kernel-conditions} in their order), the rules of its forms, what fixes its meaning, '
      'and the results that support it.',
      'tab:entities')


# ---------------------------------------------------------------- B2: forms
def production_tex(form):
    r = q('SELECT production, reason FROM form_production WHERE form=?', (form,)).fetchone()
    if not r:
        return 'none'
    prod, reason = r
    if prod is None:
        return 'none: ' + tex_text(reason)
    prod = prod[len('form:'):] if prod.startswith('form:') else prod
    txt = q('SELECT text FROM statement WHERE id=?', ('form:' + prod,)).fetchone()
    if not txt:
        return tt(prod)
    nt, _, alt = txt[0].partition(' ::= ... ')
    nt = {'tau': '\\tau'}.get(nt, nt)
    return '$%s$: %s' % (nt, tex_text(alt))


def rule_cell(form, judgement):
    rs = q('SELECT rule, ctor, reason FROM form_rule WHERE form=? AND judgement=? ORDER BY rowid', (form, judgement)).fetchall()
    named = [sc(r) for r, c, why in rs if r]
    if named:
        return ', '.join(dict.fromkeys(named))
    ctors = [tt(lean_short(c)) for r, c, why in rs if c]
    reasons = ['no value of its own (\\texttt{FSort.Val} is \\texttt{Unit})' if why.startswith('no value of its own') else tex_text(why)
               for r, c, why in rs if why]
    if ctors:
        return 'no rule of the figures: %s' % ', '.join(ctors)
    return 'none: ' + '\\newline '.join(dict.fromkeys(reasons)) if reasons else 'none'


def lemma_cell(form, crit):
    r = q('SELECT lean_name, how, via, line FROM form_lemma WHERE form=? AND criterion=?', (form, crit)).fetchone()
    if not r:
        return 'none'
    ln, how, via, line = r
    last = tt(ln.split('.')[-1])
    if how == 'own lemma':
        return last
    if how == 'catch-all':
        return 'catch-all of %s' % last
    if how == 'case of a theorem':
        s = 'case of %s' % last
        return s + (', by %s' % tt(via) if via else '')
    return '%s (%s)' % (last, tex_text(how))


frm_tex, frm_tsv = [], []
HEAD_F = ['Form', 'Production', 'Typing', 'Evaluation', 'One value (C3)', 'A value (C3)', 'Agreement (C4)', 'Conditions']
for f, srt in q('SELECT form, sort FROM form ORDER BY line'):
    cd = cond_keys(q('SELECT condition FROM form_needs WHERE form=?', (f,)).fetchall())
    row = [tt(f), production_tex(f), rule_cell(f, 'typing'), rule_cell(f, 'value'),
           lemma_cell(f, 'C3_one'), lemma_cell(f, 'C3_value'), lemma_cell(f, 'C4'), cd or 'none']
    frm_tex.append(row)
    frm_tsv.append([plain_tsv(c) for c in row])

write('forms', HEAD_F,
      '>{\\raggedright\\arraybackslash}p{0.07\\linewidth}''>{\\raggedright\\arraybackslash}p{0.14\\linewidth}''>{\\raggedright\\arraybackslash}p{0.11\\linewidth}''>{\\raggedright\\arraybackslash}p{0.11\\linewidth}''>{\\raggedright\\arraybackslash}p{0.12\\linewidth}''>{\\raggedright\\arraybackslash}p{0.07\\linewidth}''>{\\raggedright\\arraybackslash}p{0.12\\linewidth}''>{\\raggedright\\arraybackslash}p{0.06\\linewidth}',
      frm_tex, frm_tsv,
      'The forms of FJlt (\\texttt{FForm}), each with its production of Figure~\\ref{fig:kernel-syntax}, its rules, '
      'the lemmas by which it meets (C3) and (C4), and the conditions of admission of Table~\\ref{tab:kernel-conditions} it needs.',
      'tab:forms')

print('entities: %d rows (%s left out: no form declares or uses it), forms: %d rows' % (len(ent_tex), ', '.join(skipped), len(frm_tex)))
for t, r, c, why in BY_READING:
    print('by reading: %s / %s / %s: %s' % (t, r, c, why))
