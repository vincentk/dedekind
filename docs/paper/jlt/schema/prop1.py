"""Hand-read premises of Proposition 1 (prop:transcription), rule row by rule row,
and a few hand-read premises of other results.  Read by graph.py.

Each entry: (row head as in tab:transcription, antecedent statement id, how, file, fragment, note)
  how = 'prose'    : the sentence names the condition/reading/clause, or restates its content
                     (note says 'by content' where it restates without naming)
        'inferred' : the text does not say it; the argument plainly needs it (note says why)
  fragment         : an exact substring of one line of `file`; graph.py finds the line and
                     reports the entry if the fragment is no longer there.
The Needs column is read by build.py (vocab.NEEDS_PHRASES etc.) as how='table-needs'; only
the splits of the two-fact rows of Table 1 are fixed here, in NEEDS_SPLIT.
"""
A = 'sections/a-fjlt.tex'
S2 = 'sections/2-fjlt.tex'

# a Needs phrase that names a two-fact row of Table 1 -> the parts it names
NEEDS_SPLIT = {}   # 12-31: Table 1 has one fact per row; no splits

EDGES = [
    # ---------------------------------------------------------------- types of expressions
    ('T-Var', 'cond:C13', 'prose', A, "because a local's name is not in scope where it is declared", ''),
    ('T-Const', 'cond:C12', 'prose', A, 'Where the standard converts a literal of type \\texttt{int} to the type asked for', 'by content'),
    ('T-Const', 'plug:P08', 'prose', A, 'and Table~\\ref{tab:plugs} reads it as a constant', ''),
    ('T-Cast', 'cond:C16', 'prose', A, 'and the cast condition admits no other', ''),
    ('T-Call', 'cond:C11', 'prose', A, 'Under exact types, the definition the standard selects', ''),
    ('T-Use', 'cond:C11', 'prose', A, 'Under exact types, the definition the standard selects', 'paragraph on T-Call and T-Use'),
    ('T-Call', 'cond:C18', 'prose', A, 'which is the condition on constraints (Table~\\ref{tab:kernel-conditions})', 'named "the condition on constraints", a name Table 1 does not use'),
    ('T-Use', 'cond:C18', 'prose', A, 'which is the condition on constraints (Table~\\ref{tab:kernel-conditions})', 'as T-Call'),
    ('T-Call', 'row:Q-Req', 'prose', A, 'which is the paragraph on \\textsc{Q-Req} below', ''),
    ('T-Use', 'row:Q-Req', 'prose', A, 'which is the paragraph on \\textsc{Q-Req} below', ''),
    ('T-Call', 'cond:C20', 'prose', A, 'The condition on the definitions of a name (Table~\\ref{tab:kernel-conditions}) asks', ''),
    ('T-Use', 'cond:C20', 'prose', A, 'The condition on the definitions of a name (Table~\\ref{tab:kernel-conditions}) asks', ''),
    ('T-Call', 'post:2b', 'prose', A, 'Clause~2b (\\texttt{Instances.Coherent}) gives the two the same value', ''),
    ('T-Use', 'post:2b', 'prose', A, 'Clause~2b (\\texttt{Instances.Coherent}) gives the two the same value', ''),
    ('T-Call', 'cond:C22', 'prose', A, 'Clause~2b (\\texttt{Instances.Coherent}) gives the two the same value', 'by the Lean name of field coherent'),
    ('T-Use', 'cond:C22', 'prose', A, 'Clause~2b (\\texttt{Instances.Coherent}) gives the two the same value', 'by the Lean name of field coherent'),
    ('T-Call', 'cond:C21', 'prose', A, 'by the condition on result types (Lemma~\\ref{lem:erasure})', ''),
    ('T-Use', 'cond:C21', 'prose', A, 'by the condition on result types (Lemma~\\ref{lem:erasure})', ''),
    ('T-Call', 'lem:erasure', 'prose', A, 'by the condition on result types (Lemma~\\ref{lem:erasure})', ''),
    ('T-Use', 'lem:erasure', 'prose', A, 'by the condition on result types (Lemma~\\ref{lem:erasure})', ''),
    ('T-Use', 'cond:C14', 'prose', A, 'every $\\alpha$ can be deduced (Table~\\ref{tab:kernel-conditions})', ''),
    ('T-Cid, E-Cid', 'cond:C17', 'prose', A, 'types a concept at closed types as a \\texttt{bool}', 'by content (T-Cid)'),
    ('T-Agg', 'cond:C11', 'prose', A, 'which under exact types is no conversion', ''),
    ('T-Agg', 'cond:C12', 'prose', A, 'neither a literal that fits nor a value whose type the field', 'by content'),
    ('T-Req', 'plug:P02', 'prose', A, 'and Table~\\ref{tab:plugs} reads the check once, at the archetype', ''),
    ('T-Conv', 'plug:P02', 'prose', A, 'and Table~\\ref{tab:plugs} reads the check once, at the archetype', 'paragraph on T-Req and T-Conv'),
    ('T-Req', 'cond:C05', 'prose', A, 'The required-expression condition makes $E$ an operator', ''),
    ('T-Conv', 'cond:C05', 'prose', A, 'The required-expression condition makes $E$ an operator', 'paragraph on T-Req and T-Conv'),
    ('T-Req', 'thm:fjlt:templates', 'prose', A, 'and Theorem~\\ref{thm:fjlt:templates} is that the instance is typed', ''),
    ('T-Conv', 'thm:fjlt:templates', 'prose', A, 'and Theorem~\\ref{thm:fjlt:templates} is that the instance is typed', ''),
    # ---------------------------------------------------------------- bodies and steps
    ('T-Decl', 'cond:C11', 'prose', A, 'are copy-initialisation at exactly the declared type', 'by content'),
    ('T-Return', 'cond:C11', 'prose', A, 'are copy-initialisation at exactly the declared type', 'by content'),
    ('T-Decl', 'cond:C13', 'prose', A, "The local's name is fresh, so the initialiser is typed without it", ''),
    ('T-Assign', 'post:1b', 'prose', A, 'and clause~1b excludes the others', ''),
    # ---------------------------------------------------------------- constraints and declarations
    ('Q-Req', 'cond:C14', 'prose', A, 'For a call of a template they agree because every $\\alpha$ can be deduced', ''),
    ('Q-Req', 'row:T-Op', 'prose', A, 'by the paragraphs on types of expressions', 'which rows is not said; T-Op and T-Call taken'),
    ('Q-Req', 'row:T-Call', 'prose', A, 'by the paragraphs on types of expressions', 'which rows is not said; T-Op and T-Call taken'),
    ('Q-Conv', 'cond:C18', 'prose', A, 'is refused by the condition on constraints', 'named "the condition on constraints"'),
    ('Q-Named', 'plug:P02', 'prose', A, 'and this is the second reading of Table~\\ref{tab:plugs}', ''),
    ('D-Fun', 'cond:C09', 'prose', A, 'check a definition among those before it', 'by content'),
    ('D-Struct', 'cond:C09', 'prose', A, 'check a definition among those before it', 'by content'),
    ('D-Fun', 'cond:C10', 'prose', A, 'so the condition that a definition calls only definitions before it is also asked of the definitions that a required expression names', ''),
    ('D-Struct', 'cond:C10', 'prose', A, 'so the condition that a definition calls only definitions before it is also asked of the definitions that a required expression names', ''),
    ('D-Template', 'plug:P02', 'prose', A, '\\textsc{D-Template} is the second reading of Table~\\ref{tab:plugs}', ''),
    # ---------------------------------------------------------------- evaluation
    ('E-Var', 'post:1b', 'prose', A, 'By clause~1b nothing writes it while a callee runs', 'the sentence follows the E-Cid sentence, but is about E-Var'),
    ('T-Cid, E-Cid', 'cond:C18', 'prose', A, 'which by its condition is the standard', 'E-Cid'),
    ('T-Div, E-Div', 'cond:C15', 'prose', A, 'only in the branch of a choice that tests its divisor against zero', 'by content'),
    ('E-Cast', 'plug:P10', 'prose', A, "The widths are the implementation's", 'by content'),
    ('E-Call', 'plug:P03', 'prose', A, "The order of the arguments and the end of a parameter's lifetime are choices", ''),
    ('E-Call', 'plug:P04', 'prose', A, "The order of the arguments and the end of a parameter's lifetime are choices", ''),
    ('E-Use', 'plug:P03', 'prose', A, "The order of the arguments and the end of a parameter's lifetime are choices", 'paragraph on E-Call, E-Use, E-Obj'),
    ('E-Use', 'plug:P04', 'prose', A, "The order of the arguments and the end of a parameter's lifetime are choices", 'paragraph on E-Call, E-Use, E-Obj'),
    ('E-Obj', 'plug:P03', 'prose', A, "The order of the arguments and the end of a parameter's lifetime are choices", 'paragraph on E-Call, E-Use, E-Obj'),
    ('E-Obj', 'plug:P04', 'prose', A, "The order of the arguments and the end of a parameter's lifetime are choices", 'paragraph on E-Call, E-Use, E-Obj'),
    ('E-Use', 'plug:P01', 'prose', A, 'evaluates the instance, which is the first reading of Table~\\ref{tab:plugs}', ''),
    ('E-Use', 'post:2b', 'prose', A, 'clause~2b gives the same value', ''),
    ('E-Mem', 'plug:P06', 'prose', A, 'a boundary of Table~\\ref{tab:plugs}', ''),
    ('E-Assign', 'plug:P07', 'prose', A, 'at a struct the standard assigns member by member', 'by content'),
    ('E-Loop', 'cond:C08', 'prose', A, 'and $n$ is neither $x$ nor $i$', 'by content'),

    # ---------------------------------------------------------------- inferred (the text does not say it)
    ('E-Un', 'plug:P10', 'inferred', A, 'modulo $2^N$ at an unsigned atom', 'the value modulo 2^N is at the implementation\'s width N; the plug is not named'),
    ('E-Op', 'plug:P10', 'inferred', A, 'modulo $2^N$ at an unsigned atom', 'as E-Un'),
    ('E-Call', 'plug:P05', 'inferred', A, 'a temporary that lives through the call', 'the "choice added" of tab:plugs (release at the full expression or the return) is not named'),
    ('E-Use', 'plug:P05', 'inferred', A, 'a temporary that lives through the call', 'as E-Call'),
    ('E-Obj', 'plug:P05', 'inferred', A, 'a temporary that lives through the call', 'as E-Call'),
    ('E-Obj', 'plug:P06', 'inferred', A, 'The callee sees only its parameters and, in a call operator, the fields of its object', 'the field values are read as components; Needs names the boundary, the prose does not'),
    ('Q-Req', 'cond:C05', 'inferred', A, 'and \\texttt{decltype((E))} is that type', 'that decltype((E)) is the type without reference rests on the required-expression condition, said at T-Req only'),
    ('Q-Conv', 'plug:P09', 'inferred', A, 'Holds only where \\Cpp{} holds, not conversely', 'Needs: "clause 2b read over every definition with the call\'s parameter types" is the reading of tab:plugs row 9, not named'),
    ('D-Template', 'post:2a', 'inferred', S2, 'checks a body once, against its constraints alone (clause~2a)', 'said in Section 2, not in the proof of Proposition 1'),
    ('D-Template', 'cond:C02', 'inferred', A, 'A body that passes it has a valid specialisation', 'the condition "body through constraints" (C02) is held in the rules (field ok); the proof does not name it'),
    ('D-Template', 'thm:fjlt:templates', 'inferred', A, 'A body that passes it has a valid specialisation', 'the sentence is the content of Theorem thm:fjlt:templates, not cited'),
    ('T-Loop', 'cond:C08', 'inferred', A, 'with $i$ in a scope of its own', 'Needs names the loop condition; the prose on T-Loop does not'),
    ('Q-Concept', 'cond:C07', 'inferred', A, 'the conjunction of its constraints at its arguments', 'Needs names the conjunction condition; the prose does not'),
    ('a test', 'cond:C15', 'inferred', A, 'no operation has undefined behaviour~\\cite[{\\texttt{expr.const}/5.8}]', 'a test has no UB only behind the guard (field guarded is for tests); not named'),
]

# premises of results other than Proposition 1, read by hand
RESULT_EDGES = [
    ('thm:fjlt:agreement', 'cond:C15', 'ref-in-statement', A, 'meeting the condition on divisors of Table~\\ref{tab:kernel-conditions}', ''),
    ('thm:fjlt:functions', 'cond:C22', 'ref-in-proof', A, 'Of the conditions of admission the proof uses clause~2b on the value, as Definition~\\ref{def:coherent} asks it (\\texttt{Coherent})', ''),
    ('thm:fjlt:functions', 'field:unique', 'ref-in-proof', A, 'and of \\Cpp{23} that a struct and a concept are declared once', 'field unique, no row of Table 1'),
    ('lem:erasure', 'cond:C21', 'ref-in-statement', A, 'Where the definitions of a name and the requirements of a declaration give one result type', ''),
    ('lem:erasure', 'cond:C06', 'ref-in-statement', A, 'Where the definitions of a name and the requirements of a declaration give one result type', ''),
]

# where each result's support is read, when the words of its statement and proof do not settle it
SUPPORT_NOTE = {
    'prop:transcription': ('sections/1-introduction.tex', 'is proved on paper against the clauses',
                           'outside the proof, the introduction says "proved on paper" and "argued and tested"'),
}

# Figure 1 site(s) of each result; more than one = a composite path or several cells
RESULT_SITES = {
    'thm:fjlt:functions': ['execute_FJlt'],
    'thm:fjlt:forms-total': ['criteria', 'execute_FJlt'],
    'cor:fjlt:total': ['execute_FJlt'],
    'thm:fjlt:forms-agree': ['criteria', 'clauses'],
    'def:transcribe': ['rules'],
    'prop:jlt:transcription': ['rules', 'criteria'],
    'thm:fjlt:templates': ['translate_FJlt', 'execute_FJlt'],
    'prop:transcription': ['readings'],
    'thm:fjlt:agreement': ['Lean'],
    'lem:fjlt:primitive': ['Lean'],
    'lem:fjlt:typing': ['tree_term', 'clauses'],
    'thm:homomorphism': ['tree_term', 'clauses'],
    'def:program': ['resolved'],
    'def:domain': ['criteria'],
    'def:syntax': ['resolved'],
    'def:form': ['parse'],
    'def:clause': ['clauses'],
    'def:parse': ['parse'],
    'def:clauses': ['clauses'],
    'def:check': ['clauses'],
    'def:translation': ['parse', 'clauses'],
    'thm:compositional': ['clauses'],
    'def:value': ['value'],
    'def:formvalue': ['execute'],
    'def:adequate': ['execute', 'parse', 'clauses', 'eval'],
    'def:sugar': ['jlt_term'],
    'def:admissible': ['criteria'],
    'def:jlt:criteria': ['criteria'],
    'thm:jlt:sufficient': ['jlt_term', 'clauses', 'eval', 'execute'],
    'cor:stddefined': ['execute', 'clauses'],
    'thm:jlt:onevalue': ['execute'],
    'cor:jlt:total': ['execute'],
    'cor:jlt:decidable': ['clauses', 'eval'],
    'prop:lower': ['admitted', 'execute_FJlt'],
    'thm:fjlt:member': ['criteria'],
    'def:posture': ['rules'],
    'lem:bits': ['clauses'],
    'def:fiter': ['SystemF'],
    'def:datatype': ['SystemF'],
    'cor:signature': ['SystemF'],
    'thm:sn': ['eval'],
    'thm:canonical': ['eval'],
    'thm:param': ['SystemF'],
    'def:eval': ['eval'],
    'def:named': ['SystemF'],
    'lem:erasure': ['translate_FJlt', 'execute_FJlt'],
    'def:atom': ['clauses'],
    'def:structural': ['clauses'],
    'def:dictionary': ['clauses'],
    'def:use': ['clauses'],
    'def:choice': ['translate'],
    'def:agreement': ['rules'],
    'def:coherent': ['rules'],
    'def:desugar': ['jlt_term'],
    'def:adequatereading': ['jlt_term'],
    'cor:meaning': ['jlt_term', 'clauses', 'eval'],
    'cor:functions': ['jlt_term', 'clauses', 'eval', 'execute'],
    'def:total': ['rules'],
    'thm:replacement': ['rules'],
    'thm:homalg': ['rules'],
    'thm:initial': ['rules'],
    'cor:decidable': ['rules', 'execute_FJlt'],
}

# Figure 1 site(s) of a cited Lean theorem that no result cites (the others inherit the sites of their results)
LEAN_SITES = {
    'Jlt.Criteria.fjlt_adequate': ['criteria'],
    'Jlt.Featherweight.prog3_e': ['execute_FJlt'],
    'Jlt.Featherweight.Listings.coherent4': ['rules'],
    'Jlt.Featherweight.Listings.listing4_both': ['rules'],
    'Jlt.Featherweight.Listings.gcd_eq': ['rules'],
    'Jlt.Featherweight.Listings.listing1_admitted': ['admitted'],
    'Jlt.Featherweight.Listings.listing2_admitted': ['admitted'],
    'Jlt.Featherweight.Listings.listing3_admitted': ['admitted'],
    'Jlt.Featherweight.Listings.listing4_admitted': ['admitted'],
    'Jlt.Featherweight.Listings.undeducible_not_admitted': ['admitted'],
    'Jlt.Featherweight.use_unique': ['admitted'],
    'Jlt.Featherweight.tests_ordered': ['admitted'],
    'Jlt.Featherweight.Program.admitted.written_applied': ['admitted'],
    'Jlt.Featherweight.Objects.Record.field_read': ['readings'],
    'Jlt.Featherweight.Objects.Temp.full_iff': ['readings'],
    'Jlt.Featherweight.udl_iff': ['readings'],
    'Jlt.Featherweight.explicit_eval': ['jlt_term'],
    'Jlt.Featherweight.fold_eval': ['jlt_term'],
    'Jlt.Featherweight.fold_unroll': ['jlt_term'],
    'Jlt.Featherweight.lambda_call_eval': ['jlt_term'],
    'Jlt.Featherweight.lambda_call_inv': ['jlt_term'],
    'Jlt.Featherweight.within_bound': ['execute_FJlt'],
    # 2-fjlt.tex "What the grammar reaches" and Appendix D (prose outside a result)
    'Jlt.Featherweight.Listings.tree_admitted': ['admitted'],
    'Jlt.Featherweight.Listings.tree_eval': ['execute_FJlt'],
    'Jlt.Featherweight.Listings.tree_depth': ['execute_FJlt'],
    'Jlt.Featherweight.Listings.tree_agreement': ['Lean'],
    # a-meaning.tex, the reading by steps (prose outside a result)
    'Jlt.Featherweight.Steps.fix_kernel': ['jlt_term'],
    'Jlt.Featherweight.Steps.fixed_point': ['jlt_term'],
}
