-- Normalised schema of the tables of the Jlt paper.
-- Constraints are written as the paper's claims imply them; rows that
-- violate one are loaded into the matching *_violations table instead.
PRAGMA foreign_keys = ON;

-- ---------------------------------------------------------------- sources
CREATE TABLE std_clause (            -- every stable name of N4950 (\rSec, annexes)
  name        TEXT PRIMARY KEY,
  file        TEXT NOT NULL,
  level       INTEGER NOT NULL,
  parent      TEXT,
  paras       INTEGER NOT NULL       -- number of \pnum
);
CREATE TABLE std_item (              -- list items below a paragraph, as 16.6.1
  name        TEXT NOT NULL REFERENCES std_clause(name),
  path        TEXT NOT NULL,
  PRIMARY KEY (name, path)
);
CREATE TABLE lean_decl (             -- every declaration of a Jlt module, from Lean's environment
  name        TEXT PRIMARY KEY,      -- full name, e.g. Jlt.Featherweight.Typed.T_Var
  module      TEXT NOT NULL,         -- e.g. Instances (Jlt/Instances.lean)
  kind        TEXT NOT NULL CHECK (kind IN ('theorem','def','structure','inductive','constructor',
                                            'projection','recursor','axiom','opaque','quot')),
  inductive   TEXT,                  -- for a constructor: its inductive
  internal    INTEGER NOT NULL
);
CREATE TABLE label (                 -- every \label of the .tex
  label       TEXT PRIMARY KEY,
  file        TEXT NOT NULL,
  line        INTEGER NOT NULL
);
CREATE TABLE label_violations (label TEXT, file TEXT, line INTEGER, reason TEXT);

-- ---------------------------------------------------------------- the posture
CREATE TABLE posture_clause (
  id          TEXT PRIMARY KEY CHECK (id IN ('1a','1b','2a','2b','3')),
  rule_no     INTEGER NOT NULL,
  statement   TEXT NOT NULL,
  file        TEXT NOT NULL,
  line        INTEGER NOT NULL
);

-- ---------------------------------------------------------------- Table 1
CREATE TABLE condition (
  id            TEXT PRIMARY KEY NOT NULL,          -- C01..C22, by order of the rows of tab:kernel-conditions (Appendix D)
  tier          TEXT NOT NULL CHECK (tier IN ('Jlt','FJlt')),
  kind          TEXT NOT NULL CHECK (kind IN ('asked','consequence','reading','choice','boundary')),
  statement     TEXT NOT NULL UNIQUE,
  posture_clause TEXT REFERENCES posture_clause(id),  -- at most one: a column, not a relation
  grp           TEXT NOT NULL,                      -- the \multicolumn group heading the row
  lean_col      TEXT NOT NULL,                      -- the Lean column as written
  file          TEXT NOT NULL,
  line          INTEGER NOT NULL
);
CREATE TABLE condition_cites (
  condition   TEXT NOT NULL REFERENCES condition(id),
  std_clause  TEXT NOT NULL REFERENCES std_clause(name),
  para        TEXT NOT NULL DEFAULT '',               -- '' = no paragraph given
  source      TEXT NOT NULL,                          -- table1 | transcription
  file TEXT NOT NULL, line INTEGER NOT NULL,
  PRIMARY KEY (condition, std_clause, para, source)
);
-- the short names by which tab:transcription and its Needs column name a condition
CREATE TABLE condition_alias (
  alias       TEXT NOT NULL,
  condition   TEXT REFERENCES condition(id),          -- NULL: names no row of Table 1
  posture_clause TEXT REFERENCES posture_clause(id),  -- clause written in the alias, e.g. (2a)
  source      TEXT NOT NULL,                          -- transcription | needs | doc
  how         TEXT NOT NULL,                          -- auto:<score> | hand
  file TEXT NOT NULL, line INTEGER NOT NULL
);

-- ---------------------------------------------------------------- Program.admitted
CREATE TABLE admitted_field (
  field       TEXT PRIMARY KEY,
  doc         TEXT NOT NULL                           -- its bullet of the doc comment
);
-- (3) each field maps to >= 1 condition; each condition of kind 'asked' to exactly one field
CREATE TABLE condition_field (                        -- from the Lean column of tab:kernel-conditions
  condition   TEXT NOT NULL REFERENCES condition(id),
  field       TEXT NOT NULL REFERENCES admitted_field(field),
  fragment    TEXT NOT NULL,                          -- the part of the doc comment that agrees ('' if none)
  how         TEXT NOT NULL,
  PRIMARY KEY (condition, field)
);
CREATE TABLE condition_field_violations (condition TEXT, field TEXT, fragment TEXT, reason TEXT);

-- ---------------------------------------------------------------- tab:plugs
CREATE TABLE plug (
  id          INTEGER PRIMARY KEY,                    -- order in the table
  kind        TEXT NOT NULL,                          -- Reading supplied | Choice left open | ...
  ordinal     INTEGER NOT NULL,                       -- n-th of its kind
  place       TEXT NOT NULL,
  treatment   TEXT NOT NULL,
  file TEXT NOT NULL, line INTEGER NOT NULL,
  UNIQUE (kind, ordinal)
);
CREATE TABLE plug_cites (
  plug INTEGER NOT NULL REFERENCES plug(id),
  std_clause TEXT NOT NULL REFERENCES std_clause(name),
  para TEXT NOT NULL DEFAULT ''
);
CREATE TABLE plug_lean (
  plug INTEGER NOT NULL REFERENCES plug(id),
  lean_decl TEXT NOT NULL REFERENCES lean_decl(name)
);

-- ---------------------------------------------------------------- rules
CREATE TABLE rule (
  name        TEXT PRIMARY KEY NOT NULL,              -- T-Agg, E-Call, ...
  figure      TEXT NOT NULL,                          -- fig:fjlt-static, ...
  lean_ctor   TEXT NOT NULL UNIQUE REFERENCES lean_decl(name),  -- (1) exactly one, serving one rule
  file TEXT NOT NULL, line INTEGER NOT NULL
);
CREATE TABLE rule_violations (rule TEXT, figure TEXT, ctors TEXT, reason TEXT);

-- a row of tab:transcription; a row may cover several rules, a variant, or a condition
CREATE TABLE transcription_row (
  id          INTEGER PRIMARY KEY,
  section     TEXT NOT NULL,                          -- Expressions | Bodies and steps | ...
  head        TEXT NOT NULL,                          -- the first column as written
  clauses     TEXT NOT NULL CHECK (clauses <> ''),    -- (5) non-empty or 'no clause'
  lean        TEXT NOT NULL CHECK (lean <> ''),       -- (5) non-empty or a marker
  needs       TEXT NOT NULL,                          -- free prose
  row_kind    TEXT NOT NULL CHECK (row_kind IN ('rule','variant','condition','other')),
  file TEXT NOT NULL, line INTEGER NOT NULL
);
CREATE TABLE transcription_row_violations (id INTEGER, head TEXT, file TEXT, line INTEGER, reason TEXT);
CREATE TABLE lean_ctor_doc (                          -- the doc comment of a constructor of Featherweight.lean
  ctor TEXT NOT NULL REFERENCES lean_decl(name),
  bold TEXT NOT NULL,                                 -- the rules it names in bold, e.g. T-Var; '' if none
  addition INTEGER NOT NULL,                          -- marked **Addition**
  like TEXT NOT NULL,                                 -- 'like X' of an addition
  line INTEGER NOT NULL
);
CREATE TABLE row_rule (                               -- rules a row names in its first column
  row INTEGER NOT NULL REFERENCES transcription_row(id),
  rule TEXT NOT NULL,                                 -- not an FK: a row may name a rule of no figure (reported)
  PRIMARY KEY (row, rule)
);
CREATE TABLE row_cites (
  row INTEGER NOT NULL REFERENCES transcription_row(id),
  std_clause TEXT NOT NULL REFERENCES std_clause(name),
  para TEXT NOT NULL DEFAULT '',
  col  TEXT NOT NULL                                  -- clauses | needs
);
CREATE TABLE row_cites_as (                           -- "as T-Op": inherits that row's clauses
  row INTEGER NOT NULL REFERENCES transcription_row(id),
  rule TEXT NOT NULL
);
CREATE TABLE row_lean (
  row INTEGER NOT NULL REFERENCES transcription_row(id),
  lean_decl TEXT NOT NULL REFERENCES lean_decl(name),
  col TEXT NOT NULL                                   -- lean | needs
);
CREATE TABLE row_needs (                              -- what the Needs column names
  row INTEGER NOT NULL REFERENCES transcription_row(id),
  condition TEXT REFERENCES condition(id),
  plug INTEGER REFERENCES plug(id),
  posture_clause TEXT REFERENCES posture_clause(id),
  phrase TEXT NOT NULL,
  CHECK ((condition IS NOT NULL) + (plug IS NOT NULL) + (posture_clause IS NOT NULL) = 1)
);
-- the schema's rule_cites / rule_needs, as views over the rows
CREATE VIEW rule_cites AS
  SELECT DISTINCT rr.rule, rc.std_clause, rc.para FROM row_rule rr JOIN row_cites rc ON rc.row = rr.row
  WHERE rc.col = 'clauses';
CREATE VIEW rule_needs AS
  SELECT DISTINCT rr.rule, n.condition, n.plug, n.posture_clause FROM row_rule rr JOIN row_needs n ON n.row = rr.row;

-- ---------------------------------------------------------------- results
CREATE TABLE result (
  label       TEXT PRIMARY KEY NOT NULL,
  kind        TEXT NOT NULL,                          -- environment: theorem, lemma, ...
  title       TEXT,
  support     TEXT NOT NULL CHECK (support IN ('mechanised','paper','cited','definition')),  -- inferred
  support_worded TEXT,                                -- as the text words it: mechanised|paper|argued|cited, '+'-joined; NULL if it does not say
  file TEXT NOT NULL, line INTEGER NOT NULL
);
CREATE TABLE result_cites_lean (
  result TEXT NOT NULL REFERENCES result(label),
  lean_decl TEXT NOT NULL REFERENCES lean_decl(name),
  PRIMARY KEY (result, lean_decl)
);
CREATE TABLE result_cites_result (                   -- \ref from a result's statement or proof to another result
  result TEXT NOT NULL REFERENCES result(label),
  cited  TEXT NOT NULL REFERENCES result(label),
  file TEXT NOT NULL, line INTEGER NOT NULL,
  PRIMARY KEY (result, cited)
);
CREATE TABLE condition_field_all (                    -- every condition-field pair the doc comment gives (relation, not function)
  condition TEXT NOT NULL REFERENCES condition(id),
  field TEXT NOT NULL REFERENCES admitted_field(field),
  PRIMARY KEY (condition, field)
);
CREATE TABLE rule_ctor_all (                          -- every rule-constructor pair tab:transcription gives
  rule TEXT NOT NULL,
  ctor TEXT NOT NULL REFERENCES lean_decl(name),
  PRIMARY KEY (rule, ctor)
);
CREATE TABLE result_violations (label TEXT, kind TEXT, support TEXT, reason TEXT);

-- ---------------------------------------------------------------- uses
CREATE TABLE uses (
  lean_theorem TEXT NOT NULL REFERENCES lean_decl(name),
  admitted_field TEXT NOT NULL REFERENCES admitted_field(field),
  how TEXT NOT NULL,
  PRIMARY KEY (lean_theorem, admitted_field)
);

-- ---------------------------------------------------------------- citations anywhere
CREATE TABLE paper_lean_ref (                         -- every Lean name cited in the .tex
  file TEXT NOT NULL, line INTEGER NOT NULL,
  name TEXT NOT NULL,                                 -- as written
  resolved TEXT REFERENCES lean_decl(name),           -- NULL: unresolved
  how TEXT NOT NULL                                   -- exact | suffix | module | ambiguous:<n> | unresolved
);
CREATE TABLE paper_std_ref (                          -- every clause of the standard cited in the .tex
  file TEXT NOT NULL, line INTEGER NOT NULL,
  name TEXT NOT NULL,
  para TEXT NOT NULL DEFAULT '',
  context TEXT NOT NULL,                              -- cite | texttt
  problem TEXT                                        -- NULL if it resolves in N4950
);
CREATE TABLE lean_std_ref (                           -- clauses cited in the Lean comments, [name]/n
  file TEXT NOT NULL, line INTEGER NOT NULL,
  name TEXT NOT NULL, para TEXT NOT NULL DEFAULT '',
  problem TEXT
);
CREATE TABLE paper_ref (                              -- \ref / \eqref
  file TEXT NOT NULL, line INTEGER NOT NULL,
  target TEXT NOT NULL,
  in_table TEXT,                                      -- the table's label, if inside one
  resolves INTEGER NOT NULL
);
CREATE TABLE other_texttt (                           -- \texttt not classified as Lean or standard (audit)
  file TEXT NOT NULL, line INTEGER NOT NULL, text TEXT NOT NULL
);
CREATE TABLE lean_module_row (                        -- tab:lean
  module TEXT NOT NULL, cited_by TEXT NOT NULL, file TEXT NOT NULL, line INTEGER NOT NULL
);
CREATE TABLE check_result (                           -- one line per check, with its count
  check_id TEXT NOT NULL, title TEXT NOT NULL, violations INTEGER NOT NULL
);
CREATE TABLE violation (                              -- every violation found, by check
  check_id TEXT NOT NULL, location TEXT, detail TEXT NOT NULL
);

-- ================================================================ catalogues (catalogue.py)
-- Forms of FJlt: the constructors of `FForm` (lean/Jlt/Criteria.lean), read from the Lean source.
-- Foreign keys into statement(id) are declared in catalogue.py (statement is made by graph.py).
CREATE TABLE form (
  form        TEXT PRIMARY KEY,                       -- FForm constructor, e.g. var, call, psnoc
  sort        TEXT NOT NULL CHECK (sort IN ('expr','args','ent','ents','reqs','step','body','dcl','prog')),
  arity       INTEGER NOT NULL,                       -- FForm.arity
  val_unit    INTEGER NOT NULL,                       -- 1 if FSort.Val of its sort is Unit (no value of its own)
  lean_ctor   TEXT NOT NULL REFERENCES lean_decl(name),
  line        INTEGER NOT NULL                        -- Criteria.lean
);
CREATE TABLE form_part (                              -- FForm.part
  form TEXT NOT NULL REFERENCES form(form), position INTEGER NOT NULL, sort TEXT NOT NULL,
  PRIMARY KEY (form, position)
);
CREATE TABLE form_image (                             -- FForm.cl, and the clause of the paper's meaning
  form   TEXT NOT NULL REFERENCES form(form),
  lean_rhs TEXT NOT NULL, line INTEGER NOT NULL,      -- the case of FForm.cl as written
  clause TEXT,                                        -- statement id mean:* (NULL: no clause of its own)
  reason TEXT,                                        -- why NULL
  CHECK (clause IS NOT NULL OR reason IS NOT NULL)
);
CREATE TABLE production_noform (                      -- alternatives of fig:kernel-syntax with no form, and why
  production TEXT PRIMARY KEY, reason TEXT NOT NULL
);
CREATE TABLE form_production (                        -- form -> alternative of fig:kernel-syntax (statement form:*)
  form TEXT NOT NULL REFERENCES form(form),
  production TEXT,                                    -- NULL: none, with a reason
  reason TEXT,
  CHECK (production IS NOT NULL OR reason IS NOT NULL)
);
CREATE TABLE form_rule (                              -- the judgements the form transcribes
  form      TEXT NOT NULL REFERENCES form(form),
  judgement TEXT NOT NULL CHECK (judgement IN ('typing','value')),
  ctor      TEXT REFERENCES lean_decl(name),          -- NULL: none, with a reason
  rule      TEXT, variant TEXT,                       -- (rule, variant) of rule_key; NULL: the constructor has no rule of the figures
  reason    TEXT,
  FOREIGN KEY (rule, variant) REFERENCES rule_key(rule, variant),
  CHECK (ctor IS NOT NULL OR reason IS NOT NULL)
);
CREATE TABLE form_lemma (                             -- what proves a criterion at the form
  form      TEXT NOT NULL REFERENCES form(form),
  criterion TEXT NOT NULL CHECK (criterion IN ('C1','C2','C3_one','C3_value','C4')),
  lean_name TEXT NOT NULL REFERENCES lean_decl(name), -- the lemma, or the theorem of which it is a case
  how       TEXT NOT NULL CHECK (how IN ('own lemma','case of a theorem','catch-all','whole-program lemma')),
  via       TEXT,                                     -- a helper lemma the case applies (strict_sv, cond_sv, ...)
  line      INTEGER,                                  -- line of the case or lemma
  note      TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (form, criterion)
);
CREATE TABLE form_needs (
  form      TEXT NOT NULL REFERENCES form(form),
  need_kind TEXT NOT NULL CHECK (need_kind IN ('part','definition','condition','guard','reading','side')),
  need      TEXT NOT NULL,                            -- as named (a Lean name, a condition, a phrase)
  condition TEXT REFERENCES condition(id),
  plug      INTEGER REFERENCES plug(id),
  posture_clause TEXT REFERENCES posture_clause(id),
  lean_name TEXT REFERENCES lean_decl(name),
  source    TEXT NOT NULL                             -- tab:transcription row <id> | catalogue
);

-- Kinds of entity in the sense of [basic.pre]/3
CREATE TABLE entity_kind (
  kind TEXT PRIMARY KEY,
  standard_term TEXT NOT NULL,                        -- the word of [basic.pre]/3 (or of the clause given)
  clause TEXT NOT NULL REFERENCES std_clause(name), para TEXT NOT NULL DEFAULT '',
  term_found INTEGER NOT NULL                         -- 1 if the term is in the text of that paragraph
);
CREATE TABLE entity_noform (kind TEXT NOT NULL REFERENCES entity_kind(kind), reason TEXT NOT NULL);
CREATE TABLE entity_form (
  kind TEXT NOT NULL REFERENCES entity_kind(kind), form TEXT NOT NULL REFERENCES form(form),
  role TEXT NOT NULL CHECK (role IN ('declares','uses')),
  PRIMARY KEY (kind, form, role)
);
CREATE TABLE entity_clause (                          -- the image of the kind; image = 'none' if it has none
  kind TEXT NOT NULL REFERENCES entity_kind(kind),
  image TEXT NOT NULL,
  clause TEXT,                                        -- statement id (mean:* or def:*)
  lean_name TEXT REFERENCES lean_decl(name)
);
CREATE TABLE entity_condition (                       -- the "subject to" column
  kind TEXT NOT NULL REFERENCES entity_kind(kind),
  condition TEXT REFERENCES condition(id),            -- NULL: not a condition of admission (phrase says what)
  phrase TEXT NOT NULL
);
CREATE TABLE entity_fixes (                           -- what fixes the meaning of the kind
  kind TEXT NOT NULL REFERENCES entity_kind(kind),
  by   TEXT NOT NULL CHECK (by IN ('standard','reading','restriction')),
  plug INTEGER REFERENCES plug(id),                   -- a row of tab:plugs
  posture_clause TEXT REFERENCES posture_clause(id),
  std_clause TEXT REFERENCES std_clause(name),
  note TEXT NOT NULL DEFAULT ''
);
CREATE TABLE entity_result (                          -- what is proved of the kind in general
  kind TEXT NOT NULL REFERENCES entity_kind(kind),
  statement TEXT,                                     -- a result of the paper (statement id)
  lean_name TEXT REFERENCES lean_decl(name),
  what TEXT NOT NULL,
  CHECK (statement IS NOT NULL OR lean_name IS NOT NULL)
);
CREATE TABLE entity_gap (kind TEXT NOT NULL REFERENCES entity_kind(kind), gap TEXT NOT NULL);
CREATE TABLE entity_equivalence (
  kind TEXT NOT NULL REFERENCES entity_kind(kind),
  equivalence TEXT NOT NULL,
  source_clause TEXT,                                 -- clause of N4950 (checked against std_clause by check K7)
  para TEXT NOT NULL DEFAULT '',
  source_statement TEXT,                              -- a statement of the paper, where the paper states it
  quote TEXT,                                         -- words of the clause, checked against its text
  quote_found INTEGER,
  lean_invariance TEXT REFERENCES lean_decl(name),    -- NULL: no Lean statement of invariance
  note TEXT NOT NULL DEFAULT ''
);

-- Uses that matter on their own
CREATE TABLE use_site (
  use  TEXT PRIMARY KEY,
  form TEXT NOT NULL REFERENCES form(form),           -- the form of the use
  is_call INTEGER NOT NULL
);
CREATE TABLE use_form (use TEXT NOT NULL REFERENCES use_site(use), form TEXT NOT NULL REFERENCES form(form),
  PRIMARY KEY (use, form));
CREATE TABLE lean_models (                            -- a theorem of Objects.lean and the sentence of the standard it models
  lean_name TEXT NOT NULL REFERENCES lean_decl(name),
  std_clause TEXT NOT NULL REFERENCES std_clause(name), para TEXT NOT NULL DEFAULT '',
  in_header INTEGER NOT NULL,                         -- 1 if the header of Objects.lean cites the clause so
  sentence TEXT NOT NULL
);
CREATE TABLE use_support (
  use TEXT NOT NULL REFERENCES use_site(use),
  lean_name TEXT NOT NULL REFERENCES lean_decl(name),
  what TEXT NOT NULL,
  PRIMARY KEY (use, lean_name)
);
CREATE VIEW use_support_cited AS                      -- the rows of tab:plugs and tab:transcription that cite a supporting theorem
  SELECT u.use, u.lean_name, 'tab:plugs' AS tab, CAST(pl.plug AS TEXT) AS row FROM use_support u JOIN plug_lean pl ON pl.lean_decl = u.lean_name
  UNION ALL
  SELECT u.use, u.lean_name, 'tab:transcription', CAST(rl.row AS TEXT) FROM use_support u JOIN row_lean rl ON rl.lean_decl = u.lean_name;

-- What the catalogues (forms.tsv, entities.tsv) claim, verified against the sources
CREATE TABLE catalogue_claim (
  tsv TEXT NOT NULL, row TEXT NOT NULL, col TEXT NOT NULL,
  name TEXT, file TEXT, line INTEGER,
  status TEXT NOT NULL                                -- ok | line-only | not-at-line | no-file | no-decl | mismatch
);
