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
  id            TEXT PRIMARY KEY NOT NULL,          -- C01..C18, by order of Table 1
  tier          TEXT NOT NULL CHECK (tier IN ('Jlt','FJlt')),
  kind          TEXT NOT NULL CHECK (kind IN ('asked','consequence','reading','choice','boundary')),
  statement     TEXT NOT NULL UNIQUE,
  posture_clause TEXT REFERENCES posture_clause(id),  -- at most one: a column, not a relation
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
CREATE TABLE condition_field (
  condition   TEXT NOT NULL UNIQUE REFERENCES condition(id),
  field       TEXT NOT NULL REFERENCES admitted_field(field),
  fragment    TEXT NOT NULL,                          -- the part of the doc comment that says it
  how         TEXT NOT NULL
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
