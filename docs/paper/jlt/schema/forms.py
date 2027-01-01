"""Hand-typed data for the inputs of kind `form` (Figure 2, fig:kernel-syntax), the clauses
of the meaning (fig:fjlt-image-types, fig:fjlt-image), and their edges.  Read by graph.py.
Every entry carries a fragment of one line of sections/2-fjlt.tex; graph.py finds the line
and reports the entry (check G-forms) if the fragment is not on exactly one line.
"""

# key, production, alternative as the figure labels it, fragment of its line
FORMS = [
    ('P.program', 'P', 'program', 'P &::=& \\overline{D \\mid t \\mid N}'),
    ('N.namespace', 'N', 'namespace', 'N &::=& \\texttt{namespace }'),
    ('D.concept', 'D', 'concept', '> concept } C \\texttt{ = }'),
    ('D.function', 'D', 'function (no template header)', '& \\text{function, template}'),
    ('D.template', 'D', 'template (header present)', '& \\text{function, template}'),
    ('D.struct', 'D', 'struct (no template header)', '& \\text{struct, its call}'),
    ('D.struct-template', 'D', 'struct template (header present)', '& \\text{struct, its call}'),
    ('D.call-operator', 'D', 'the optional call operator of a struct', 'operator()(}\\overline{p}\\texttt{) const'),
    ('Q.concept-id', 'Q', 'constraint: concept-id', 'Q &::=& C\\texttt{<}'),
    ('Q.requires', 'Q', 'constraint: requires', 'Q &::=& C\\texttt{<}'),
    ('R.same_as', 'R', 'required result same_as', 'R &::=& \\texttt{same\\_as}'),
    ('R.convertible_to', 'R', 'required result convertible_to', 'R &::=& \\texttt{same\\_as}'),
    ('p.value', 'p', 'parameter by value', 'p &::=& \\tau\\; x'),
    ('p.const-value', 'p', 'parameter const by value', 'p &::=& \\tau\\; x'),
    ('p.const-ref', 'p', 'parameter by reference to const', 'p &::=& \\tau\\; x'),
    ('B.decl', 'B', 'local declaration (the overbar prefix of every body)', '& \\text{body} \\\\'),
    ('B.return', 'B', 'body', '& \\text{body} \\\\'),
    ('B.branch', 'B', 'body with a branch', '& \\text{body with a branch}'),
    ('B.loop', 'B', 'body with a bound', '& \\text{body with a bound}'),
    ('s.assign', 's', 'step: assignment', 's &::=& x \\texttt{ = }'),
    ('s.branch', 's', 'step with a branch', 's &::=& x \\texttt{ = }'),
    ('e.var', 'e', 'variable', 'e &::=& x \\;\\mid\\; c'),
    ('e.const', 'e', 'constant', 'e &::=& x \\;\\mid\\; c'),
    ('e.unop', 'e', 'unary operator', 'e &::=& x \\;\\mid\\; c'),
    ('e.binop', 'e', 'binary operator', 'e &::=& x \\;\\mid\\; c'),
    ('e.pop', 'e', 'operator with no value at a zero divisor', 'e &::=& x \\;\\mid\\; c'),
    ('e.choice', 'e', 'choice', 'e &::=& x \\;\\mid\\; c'),
    ('e.call', 'e', 'call of a function or template', '& \\text{calls, structs, cast}'),
    ('e.ocall', 'e', 'call of an object', '& \\text{calls, structs, cast}'),
    ('e.agg', 'e', 'aggregate', '& \\text{calls, structs, cast}'),
    ('e.mem', 'e', 'member access', '& \\text{calls, structs, cast}'),
    ('e.cast', 'e', 'cast', '& \\text{calls, structs, cast}'),
    ('e.cid', 'e', 'concept, as a truth value', '& \\text{concept, as a truth value}'),
    ('t.test', 't', 'test', 't &::=& \\texttt{static\\_assert('),
    ('ty.var', 'tau', 'type variable', '\\tau &::=& \\alpha'),
    ('ty.atom', 'tau', 'atom', '\\tau &::=& \\alpha'),
    ('ty.struct', 'tau', 'struct', '\\tau &::=& \\alpha'),
    ('ty.app', 'tau', 'struct template applied', '\\tau &::=& \\alpha'),
    ('b.byte', 'b', 'byte', 'b &::=& \\texttt{byte}'),
    ('b.fundamental', 'b', 'a fundamental arithmetic type', 'b &::=& \\texttt{byte}'),
]

# (rule, variant) key -> form of its conclusion; None = could not determine one form
RULE_FORM = {
    'T-Var|plain': 'e.var', 'E-Var|plain': 'e.var',
    'T-Const|plain': 'e.const', 'E-Const|plain': 'e.const',
    'T-Un|plain': 'e.unop', 'E-Un|plain': 'e.unop',
    'T-Op|plain': 'e.binop', 'E-Op|plain': 'e.binop',
    'T-Div|plain': 'e.pop', 'E-Div|plain': 'e.pop',
    'T-Choice|plain': 'e.choice', 'E-True|plain': 'e.choice', 'E-False|plain': 'e.choice',
    'T-Cast|plain': 'e.cast', 'E-Cast|plain': 'e.cast',
    'T-Call|plain': 'e.call', 'E-Call|plain': 'e.call', 'T-Use|plain': 'e.call', 'E-Use|plain': 'e.call',
    'T-Obj|plain': 'e.ocall', 'T-ObjUse|plain': 'e.ocall',
    'E-Obj|plain': 'e.ocall', 'E-ObjUse|plain': 'e.ocall',
    'T-Req|plain': None,      # r[ē/ā]: a required expression, an operator or a call, at abstract types
    'T-Conv|plain': 'e.cast', # static_cast<τ>(r[ē/ā])
    'T-Agg|plain': 'e.agg', 'T-AggUse|plain': 'e.agg', 'E-Agg|with a tuple for `O{v̄}`': 'e.agg',
    'T-Mem|plain': 'e.mem', 'T-MemUse|plain': 'e.mem', 'E-Mem|plain': 'e.mem',
    'T-Cid|plain': 'e.cid', 'E-Cid|plain': 'e.cid',
    'T-Decl|plain': 'B.decl', 'E-Decl|plain': 'B.decl',
    'T-Return|plain': 'B.return', 'E-Return|plain': 'B.return',
    'T-Branch|plain': 'B.branch', 'E-BranchTrue|plain': 'B.branch', 'E-BranchFalse|plain': 'B.branch',
    'T-Loop|for both forms of the step': 'B.loop', 'E-Loop|plain': 'B.loop',
    'T-Assign|plain': 's.assign', 'E-Assign|plain': 's.assign',
    'T-StepIf|plain': 's.branch', 'E-StepTrue|plain': 's.branch', 'E-StepFalse|plain': 's.branch',
    'Q-Named|plain': None,    # any constraint that Δ names
    'Q-Concept|plain': 'Q.concept-id',
    'Q-Req|with **Q-Conv**': 'Q.requires',
    'Q-Req|one requirement': 'R.same_as',
    'Q-Conv|plain': 'R.convertible_to',
    'D-Fun|plain': 'D.function', 'D-Template|plain': 'D.template',
    'D-Struct|plain': 'D.struct', 'D-StructTemplate|plain': 'D.struct-template',
    'D-Concept|not in the figures': 'D.concept',
}

# clauses of the meaning: key, form (None = none determined), fragment of its line
MEANING = [
    ('mean:atom', 'ty.atom', '\\llbracket b \\rrbracket & \\mathit{Bits}^{w}'),
    ('mean:tyvar', 'ty.var', '\\llbracket \\alpha \\rrbracket & \\alpha'),
    ('mean:struct', 'ty.struct', '\\llbracket b \\rrbracket & \\mathit{Bits}^{w} & \\llbracket O \\rrbracket'),
    ('mean:tyapp', 'ty.app', '\\llbracket O\\tc{<}\\overline{\\sigma}\\tc{>} \\rrbracket & \\llbracket O\\rrbracket['),
    ('mean:concept-id', 'Q.concept-id', '\\llbracket C\\tc{<}\\overline{\\sigma}\\tc{>} \\rrbracket & (\\llbracket Q_1'),
    ('mean:requires', 'Q.requires', '\\llbracket \\tc{requires (}\\overline{\\tau\\; a}\\tc{) \\{}\\ldots\\tc{\\}} \\rrbracket &'),
    ('mean:rec-named', None, '\\mathit{rec}(Q) & q \\text{ or its component'),
    ('mean:rec-concept-id', 'Q.concept-id', '\\mathit{rec}(C\\tc{<}\\overline{\\sigma}\\tc{>}) &'),
    ('mean:rec-requires', 'Q.requires', '\\mathit{rec}(\\tc{requires (}'),
    ('mean:var', 'e.var', '\\llbracket x \\rrbracket & x & \\llbracket c \\rrbracket'),
    ('mean:const', 'e.const', '\\llbracket x \\rrbracket & x & \\llbracket c \\rrbracket'),
    ('mean:unop', 'e.unop', '\\llbracket \\ominus e \\rrbracket & \\mathit{op}_{\\ominus}'),
    ('mean:binop', 'e.binop', '\\llbracket \\ominus e \\rrbracket & \\mathit{op}_{\\ominus}'),
    ('mean:pop', 'e.pop', 'At a zero divisor $\\mathit{op}_{\\oslash}$ is any value'),
    ('mean:cast', 'e.cast', '\\llbracket \\tc{static\\_cast<}\\tau\\tc{>(}e\\tc{)} \\rrbracket & \\mathit{cast}_{\\tau}'),
    ('mean:choice', 'e.choice', '\\llbracket \\tc{static\\_cast<}\\tau\\tc{>(}e\\tc{)} \\rrbracket & \\mathit{cast}_{\\tau}'),
    ('mean:agg', 'e.agg', '\\llbracket O\\tc{\\{}\\overline{e}\\tc{\\}} \\rrbracket'),
    ('mean:mem', 'e.mem', '\\llbracket O\\tc{\\{}\\overline{e}\\tc{\\}} \\rrbracket'),
    ('mean:call', 'e.call', '\\llbracket f\\tc{(}\\overline{e}\\tc{)} \\rrbracket & f\\;\\overline{\\llbracket e\\rrbracket} &'),
    ('mean:use', 'e.call', '\\llbracket f\\tc{(}\\overline{e}\\tc{)} \\rrbracket & f\\;\\overline{\\llbracket e\\rrbracket} &'),
    ('mean:required', None, '\\llbracket r[\\overline{e}/\\overline{a}] \\rrbracket & q.r'),
    ('mean:ocall', 'e.ocall', '\\llbracket r[\\overline{e}/\\overline{a}] \\rrbracket & q.r'),
    ('mean:cid', 'e.cid', 'As an expression $C\\tc{<}\\overline{\\sigma}\\tc{>}$ has the image'),
    ('mean:decl', 'B.decl', '\\llbracket \\tau\\; x \\tc{ = } e\\tc{; } B \\rrbracket &'),
    ('mean:return', 'B.return', '\\llbracket \\tc{return } e\\tc{;} \\rrbracket \\;=\\; \\llbracket x \\tc{ = } e\\tc{;} \\rrbracket'),
    ('mean:assign', 's.assign', '\\llbracket \\tc{return } e\\tc{;} \\rrbracket \\;=\\; \\llbracket x \\tc{ = } e\\tc{;} \\rrbracket'),
    ('mean:branch', 'B.branch', '\\llbracket \\tc{if (}e_0\\tc{) return } e_1'),
    ('mean:step-branch', 's.branch', 'A step with a branch has the image of the branch of a body'),
    ('mean:loop', 'B.loop', '\\llbracket \\text{loop with step } s \\rrbracket'),
    ('mean:function', 'D.function', '\\llbracket \\tau\\; f\\tc{(}\\overline{\\tau\\; x}\\tc{) \\{ } B \\tc{ \\}} \\rrbracket & \\lambda'),
    ('mean:template', 'D.template', '\\llbracket \\tc{template<}\\overline{\\alpha}\\tc{> requires }'),
    ('mean:call-operator', 'D.call-operator', '\\mathit{call}_O & \\lambda'),
    ('mean:struct-template', 'D.struct-template', 'A struct template has its $\\mathit{call}_O$ under'),
    ('mean:unit', 'D.concept', 'and a concept and a struct without a call have the image $()$'),
    ('mean:program', 'P.program', '\\llbracket D_0 \\ldots D_k\\;\\; t \\rrbracket'),
]
# further forms a clause of the meaning also covers (one clause, two forms)
MEANING_ALSO = {'mean:unit': ['D.struct'], 'mean:program': ['t.test']}

# conditions of Table 1 -> forms their text names, with the words (judgement, not computed)
COND_MENTION = {
    'C11': [('B.decl', 'An initialiser'), ('s.assign', 'an assignment'), ('e.call', 'an argument'), ('B.return', 'a returned value')],
    'C12': [('e.const', 'An integer literal')],
    'C13': [('B.decl', 'A local that a body declares')],
    'C01': [('s.assign', 'assigns only to'), ('p.value', 'parameters passed by value')],
    'C02': [('D.template', "A template's body"), ('e.call', 'a template it calls')],
    'C03': [('e.call', 'A function called at an argument'), ('N.namespace', 'a qualified name')],
    'C04': [('Q.requires', 'A required expression of a function template'), ('D.template', "the template's own name")],
    'C14': [('D.template', 'a function template')],
    'C05': [('Q.requires', 'A required expression'), ('e.unop', 'one operator $\\ominus$'), ('e.binop', 'or $\\oplus$'), ('e.call', 'or one function, applied')],
    'C20': [],   # "the definitions of a name": a relation among declarations, no one form
    'C21': [],  # "two definitions of a name"
    'C06': [('Q.requires', 'two requirements of a declaration')],
    'C22': [],   # "Two definitions of a name"
    'C07': [('Q.concept-id', 'The constraints of a declaration'), ('Q.requires', 'The constraints of a declaration')],
    'C08': [('B.loop', 'In a loop')],
    'C09': [('e.call', 'A definition calls')],
    'C10': [('Q.requires', 'A required expression calls')],
    'C15': [('e.pop', 'An operator that has no value at a zero divisor'), ('e.choice', 'the branch of a choice')],
    'C16': [('e.cast', 'A cast is from a type')],
    'C17': [('e.cid', 'A concept that stands as an expression')],
    'C18': [('e.call', 'At each use of a name')],
    'C19': [('D.struct', 'Two definitions of a struct'), ('D.concept', 'likewise of a concept')],
}

# rows of tab:plugs, tab:kernel-absent, tab:kernel-notyet: does the row speak of a form of the grammar
# (judgement): row ordinal -> (forms, deciding words)
PLUG_SPEAK = {
    1: (['D.template', 'e.call'], 'the instantiation of a template'),
    2: (['D.template'], "a template's body against its constraints"),
    3: (['e.call'], 'the arguments of a call'),
    4: (['p.value', 'p.const-value', 'p.const-ref'], 'the lifetime of a parameter'),
    5: (['p.const-ref'], 'A temporary bound to a reference parameter'),
    6: (['e.mem'], 'Member access'),
    7: (['s.assign', 'ty.struct'], 'Assignment at a class type'),
    8: (['e.const', 'b.byte'], '\\texttt{byte\\{c\\}} ... \\texttt{0\\_b}'),
    9: (['D.function', 'D.template'], 'agreement of no two definitions'),
    10: (['b.fundamental'], 'The widths of the atoms and the signedness of char'),
}
# tab:posture-excludes (a-posture.tex) and tab:kernel-absent (a-fjlt.tex): keyed by a fragment of the
# row's first cell, not by order (the first eight rows of tab:kernel-absent moved to tab:posture-excludes
# at f492a599b); graph.report and check P-speak match each key to exactly one row
EXCLUDES_SPEAK = {
    'where an object is stored': ([], 'comparing the addresses of distinct objects'),
    'Reading a mutable global': ([], 'a mutable global'),
    'Writing through a parameter': (['p.value', 'p.const-ref'], 'Writing through a parameter: a reference not to const (the grammar has only the other parameter forms)'),
    'A function returning': ([], 'returning void'),
    'Input and output': ([], 'Input and output, an exception'),
    'whose body uses what its constraints do not name': (['D.template', 'e.call'], 'A template of the program whose body uses what its constraints do not name, a call of a library template'),
    'differ only in a parameter by value': (['p.value', 'p.const-ref'], 'a parameter by value against one by reference to const'),
    'Two definitions of a name that differ': (['D.function', 'D.template'], 'Two definitions of a name that differ'),
    'A loop on a condition': (['B.loop'], 'A loop on a condition (the grammar has the loop with a bound)'),
}
ABSENT_SPEAK = {
    'Arithmetic at a signed or a floating type': (['b.fundamental'], 'Arithmetic at a signed or a floating type'),
    'Division and remainder by a variable': (['e.pop'], 'Division and remainder ... behind the guard are in the grammar'),
    'The bits of a struct': (['ty.struct', 'b.byte'], 'The bits of a struct, the bytes of an atom'),
}
NOTYET_SPEAK = {   # tab:kernel-notyet, by order of its rows
    1: ([], 'Taking an address'), 2: (['s.assign', 'e.mem'], 'Assignment to a field'), 3: (['B.loop'], 'Nested loops'),
    4: ([], 'Recursion with a bound'), 5: (['e.pop'], 'Division and remainder by a constant without a guard'),
    6: (['B.branch'], '\\texttt{if} without \\texttt{else}, an early return'), 7: (['e.cast'], 'Implicit conversions ..., casts at floating types and from byte'),
    8: (['Q.concept-id', 'Q.requires'], 'Disjunction and negation of constraints'), 9: (['D.struct'], 'Type members of a struct'),
    10: (['ty.app'], 'A struct template named without its arguments'), 11: (['D.struct'], 'Private members, a specialisation with other fields'),
    12: (['D.struct'], 'Other member functions, constructors'), 13: ([], 'Dynamic allocation'), 14: ([], 'Threads'),
    15: (['N.namespace'], 'A using directive, an unnamed or an inline namespace'),
    16: (['B.loop', 'p.value'], 'The general for loop, the range-based for, a lambda, a constrained or auto parameter'),
}

# aims (tab:aims, column FJlt) <- conditions and rules, where the paper says so
AIM_EDGES = [
    ('aim:2:FJlt', 'cond:C22', 'prose', 'sections/2-fjlt.tex', 'and clause~(2b) is a condition of admission, which is proved of the listings', 'clause 2b is the condition on the value'),
    ('aim:2:FJlt', 'rule:D-Template|plain', 'prose', 'sections/2-fjlt.tex', 'clause~(2a) is the typing judgement', 'clause 2a is the typing judgement (D-Template, 2-fjlt: "D-Template checks a body once ... (clause~2a)")'),
]

# The Lean's forms of the criteria (Criteria.lean, inductive FForm), per form of Figure 2.
# fjlt_adequate (Criteria.lean:746) is one theorem, proved by `cases φ`; a form's (C3) is a case of it.
FFORM = {
    'e.var': ['var'], 'e.const': ['const'], 'e.unop': ['un'], 'e.binop': ['bin'], 'e.pop': ['div'],
    'e.choice': ['cond'], 'e.cast': ['cast'], 'e.call': ['call', 'use'], 'e.ocall': ['obj', 'objUse'],
    'e.agg': ['agg'], 'e.mem': ['mem', 'memUse'],
    'e.cid': ['const'],          # cover_e maps .cid to the form .const (Criteria.lean:1117)
    'Q.concept-id': ['concept'], 'Q.requires': ['ereq'], 'R.same_as': ['rcons'], 'R.convertible_to': ['rconv'],
    's.assign': ['assign'], 's.branch': ['sIte'],
    'B.decl': ['decl'], 'B.return': ['ret'], 'B.branch': ['branch'], 'B.loop': ['loop'],
    'D.function': ['fn'], 'D.template': ['tmpl'], 'D.struct': ['strct', 'struct0'],
    'D.struct-template': ['strctT', 'struct0'], 'D.call-operator': ['strct', 'strctT'], 'D.concept': ['dconcept'],
    'P.program': ['pnil', 'psnoc'],
}
# FForm constructors with no form of Figure 2: named, anil, acons, enil, econs, rnil, req, conv
FFORM_NO_FORM = ['named', 'anil', 'acons', 'enil', 'econs', 'rnil', 'req', 'conv']
# named Lean lemmas, one per form, that the case of fjlt_adequate calls
NAMED_ADEQUATE = {'e.unop': 'Jlt.Criteria.un_adequate', 'e.binop': 'Jlt.Criteria.bin_adequate',
                  'e.pop': 'Jlt.Criteria.pbin_adequate'}
# the case theorem of the typing of the image (Typing.lean), by sort; lem:fjlt:typing cites expr_typed, decls_typed, ty_decl, dImg_closed
TYPING_CASE = {'e': 'Jlt.Featherweight.ty_e', 's': 'Jlt.Featherweight.ty_step', 'B': 'Jlt.Featherweight.ty_body',
               'Q': 'Jlt.Featherweight.ty_ent', 'R': 'Jlt.Featherweight.ty_reqs', 'D': 'Jlt.Featherweight.ty_decl'}
# the statements that put an image in System F (check D-hyp)
IN_SYSTEM_F = ['lem:fjlt:typing', 'lem:fjlt:primitive', 'lem:bits', 'def:translation']

R_ = 'sections/a-rules.tex'
F_ = 'sections/a-fiter.tex'
S_ = 'sections/2-fjlt.tex'
M_ = 'sections/a-meaning.tex'
# hypotheses of the cited theorems, as the paper words them: id, theorem, text, file, fragment
HYPS = [
    ('hyp:replacement:operation', 'thm:replacement', 'f is an operation of an algebra', R_, 'For every operation $f$ of an algebra'),
    ('hyp:homalg:term', 'thm:homalg', 'p is a term over a signature', R_, 'For a term $p$ over a signature and a homomorphism'),
    ('hyp:homalg:hom', 'thm:homalg', 'h : A -> B is a homomorphism between two algebras of that signature', R_, 'For a term $p$ over a signature and a homomorphism'),
    ('hyp:initial:algebra', 'thm:initial', 'A is an algebra of the signature (the terms over it are its initial algebra)', R_, 'to every algebra $A$ of the signature there is exactly one homomorphism'),
    ('hyp:sn:typed', 'thm:sn', 'a well-typed term of System F', F_, 'Every well-typed term of System~F is strongly normalisable'),
    ('hyp:canonical:closed', 'thm:canonical', 'a closed normal term of a data type', F_, 'A closed normal term of a data type is a constructor term'),
    ('hyp:param:closed', 'thm:param', 'a closed term of System F', F_, 'Every closed term of System~F is related to itself'),
    ('hyp:param:betaeta', 'thm:param', 'relations closed under beta-eta-conversion', F_, 'for relations closed under $\\beta\\eta$-conversion'),
]
# hypothesis, tier, discharging statement (None = the paper names nothing), said/inferred/none, file, fragment, note
DISCHARGES = [
    ('hyp:replacement:operation', 'FJlt', 'lean:Jlt.Featherweight.Posture.rule1a_function', 'said', R_, 'Mechanised: a call has one value, which depends on its arguments alone', 'tab:aims row 1'),
    ('hyp:replacement:operation', 'FJlt', 'lean:Jlt.Featherweight.Posture.rule1a_template', 'said', R_, 'Mechanised: a call has one value, which depends on its arguments alone', 'tab:aims row 1'),
    ('hyp:replacement:operation', 'Jlt', 'thm:jlt:onevalue', 'said', R_, '1 & \\ref{thm:replacement}, replacement & Theorem~\\ref{thm:jlt:onevalue}', 'tab:aims row 1 (since 93908737c); the theorem does not state the hypothesis'),
    ('hyp:homalg:term', 'FJlt', 'thm:homomorphism', 'said', S_, 'the image $t$ of a template of FJlt is a closed term of System~F at the type of Definition', 'the image of a template, a term of System F (not a term over a first-order signature)'),
    ('hyp:homalg:term', 'FJlt', 'lem:fjlt:typing', 'said', R_, 'The image is well typed, mechanised (Lemma~\\ref{lem:fjlt:typing})', 'tab:aims row 2'),
    ('hyp:homalg:term', 'Jlt', 'thm:jlt:sufficient', 'said', R_, '2 & \\ref{thm:homalg}, homomorphism, and', 'tab:aims row 2: Theorem thm:jlt:sufficient, and Corollary cor:meaning by (C2)'),
    ('hyp:homalg:hom', 'FJlt', 'cor:signature', 'said', S_, 'So Lemma~\\ref{cor:signature} holds of it', 'kept as a hypothesis of the conclusion: h the graph of a closed term (Equation eq:homomorphism)'),
    ('hyp:homalg:hom', 'Jlt', 'thm:jlt:sufficient', 'said', R_, '2 & \\ref{thm:homalg}, homomorphism, and', 'tab:aims row 2; the theorem says "with h the image of a value"'),
    ('hyp:param:closed', 'FJlt', 'thm:homomorphism', 'said', S_, 'the image $t$ of a template of FJlt is a closed term of System~F at the type of Definition', ''),
    ('hyp:param:closed', 'Jlt', 'cor:meaning', 'said', R_, '2 & \\ref{thm:homalg}, homomorphism, and', 'tab:aims row 2: Corollary cor:meaning by (C2)'),
    ('hyp:param:closed', 'Jlt', 'def:check', 'inferred', M_, None, 'check keeps a term only where it is closed (2-jlt.tex, def:check); no sentence says it for Theorem param'),
    ('hyp:param:betaeta', 'FJlt', 'cor:signature', 'said', F_, 'restricted to terms $\\beta\\eta$-equal to closed ones', 'in the Lemma, at graphs of closed terms'),
    ('hyp:param:betaeta', 'Jlt', None, 'none', None, None, ''),
    ('hyp:initial:algebra', 'FJlt', 'thm:fjlt:functions', 'said', R_, 'Mechanised: every call has a value (Theorems', 'tab:aims row 3: the operations are defined'),
    ('hyp:initial:algebra', 'FJlt', 'thm:fjlt:templates', 'said', R_, 'Mechanised: every call has a value (Theorems', 'tab:aims row 3'),
    ('hyp:initial:algebra', 'Jlt', 'thm:compositional', 'said', R_, '3 & \\ref{thm:initial}, initiality, and', 'tab:aims row 3: Lemma thm:compositional and Theorem cor:stddefined'),
    ('hyp:initial:algebra', 'Jlt', 'cor:stddefined', 'said', R_, '3 & \\ref{thm:initial}, initiality, and', 'tab:aims row 3'),
    ('hyp:sn:typed', 'FJlt', 'lem:fjlt:primitive', 'said', S_, 'That the terms have the types of Figure~\\ref{fig:fiter} is on paper', 'with Lemma bits; used at 2-fjlt.tex "A typed term has one normal form"'),
    ('hyp:sn:typed', 'FJlt', 'lem:bits', 'said', S_, 'That the terms have the types of Figure~\\ref{fig:fiter} is on paper', ''),
    ('hyp:sn:typed', 'FJlt', 'lem:fjlt:typing', 'inferred', S_, None, 'cor:decidable uses Theorem sn (a-rules.tex) without naming Lemma typing'),
    ('hyp:sn:typed', 'Jlt', 'def:admissible', 'said', M_, 'The image is well typed, by (C2) of Definition~\\ref{def:admissible}', 'in the proof of cor:meaning'),
    ('hyp:canonical:closed', 'FJlt', None, 'none', None, None, 'no sentence applies Theorem canonical to FJlt; lem:fjlt:primitive gives the value directly'),
    ('hyp:canonical:closed', 'Jlt', 'cor:meaning', 'said', M_, 'as the image of a test is closed and of type $\\mathit{Bool}$', ''),
]
