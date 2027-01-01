"""Catalogues of the forms of FJlt and of the kinds of entity, as tables, with checks K0-K9.

Called by build.py after graph.checks (catalogue.build(globals())) and, for the report,
catalogue.report(globals(), out).

What is read from the sources:
  * the forms, their sorts, arities and parts: `inductive FForm`, `FForm.arity`, `FForm.part`
    of lean/Jlt/Criteria.lean;
  * the image of each form: the cases of `FForm.cl`;
  * the lemma of each criterion: the cases of `Criteria.fjlt_singleValued` (C3, one value),
    `Defined.tjlt_defined` (C3, a value), `Criteria.fjlt_adequate` (C4);
  * the conditions a form needs through its rules: the Needs column of tab:transcription (row_needs).
What is typed here by hand (each entry checked against lean_decl, rule_key, condition, plug,
std_clause or statement, and reported where it does not resolve): the constructors of the
judgements per form, the production per form, the meaning clause per form, the needs beyond
tab:transcription, and the entity catalogue.  The two TSVs of the catalogue agent are read and
their file:line claims and lemma names are checked against the sources (table catalogue_claim).
"""
import os
import re
import csv

import stdtext

# forms renamed in the Lean since the TSVs were written (3596b6beb)
TSV_RENAMED = {'pbin': 'div', 'ocall': 'obj', 'ouse': 'objUse'}
TSV_LEMMA_RENAMED = {'df_pbin': 'df_div', 'sv_ocall': 'sv_obj', 'df_ocall': 'df_obj', 'sv_ouse': 'sv_objUse', 'df_ouse': 'df_objUse'}
CAT_DIR_DEFAULT = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'catalogue')

SORTS = ('expr', 'args', 'ent', 'ents', 'reqs', 'step', 'body', 'dcl', 'prog')
UNIT_SORTS = ('ent', 'ents', 'reqs', 'dcl', 'prog')      # FSort.Val = Unit (Criteria.lean, FSort.Val)
TYPING_BY_SORT = {'expr': 'ty_e', 'args': 'ty_args', 'ent': 'ty_ent', 'ents': 'ty_entall', 'reqs': 'ty_reqs',
                  'step': 'ty_step', 'body': 'ty_body', 'dcl': 'ty_decl', 'prog': 'ty_chain'}

# ---------------------------------------------------------------- hand data: forms
# form -> constructors of the judgements it transcribes (Featherweight.lean); a value judgement
# missing is given a reason in VALUE_REASON, a typing judgement missing in TYPING_REASON.
FORM_CTORS = {
    'var': ['Typed.T_Var', 'Eval.E_Var'],
    'const': ['Typed.T_Const', 'Eval.E_Const', 'Typed.T_Cid', 'Eval.E_Cid'],
    'un': ['Typed.T_Un', 'Eval.E_Un'],
    'bin': ['Typed.T_Op', 'Eval.E_Op'],
    'div': ['Typed.T_Div', 'Eval.E_Div'],
    'cond': ['Typed.T_Choice', 'Eval.E_True', 'Eval.E_False'],
    'cast': ['Typed.T_Cast', 'Eval.E_Cast'],
    'call': ['Typed.T_Call', 'Eval.E_Call'],
    'use': ['Typed.T_Use', 'Eval.E_Use'],
    'req': ['Typed.T_Req'],
    'conv': ['Typed.T_Conv'],
    'obj': ['Typed.T_Obj', 'Eval.E_Obj'],
    'objUse': ['Typed.T_ObjUse', 'Eval.E_ObjUse'],
    'agg': ['Typed.T_Agg', 'Typed.T_AggUse', 'Eval.E_Agg'],
    'mem': ['Typed.T_Mem', 'Eval.E_Mem'],
    'memUse': ['Typed.T_MemUse', 'Eval.E_Mem'],
    'anil': ['TArgs.nil', 'EArgs.nil'],
    'acons': ['TArgs.cons', 'EArgs.cons'],
    'named': ['Ent.Q_Named'],
    'concept': ['Ent.Q_Concept'],
    'ereq': ['Ent.Q_Req'],
    'enil': ['EntAll.nil'],
    'econs': ['EntAll.cons'],
    'rnil': ['ReqsOK.nil'],
    'rcons': ['ReqsOK.cons'],
    'rconv': ['ReqsOK.conv'],
    'assign': ['TStep.T_Assign', 'EStep.E_Assign'],
    'sIte': ['TStep.T_StepIf', 'EStep.E_StepTrue', 'EStep.E_StepFalse'],
    'decl': ['TBody.T_Decl', 'EBody.E_Decl'],
    'ret': ['TBody.T_Return', 'EBody.E_Return'],
    'branch': ['TBody.T_Branch', 'EBody.E_BranchTrue', 'EBody.E_BranchFalse'],
    'loop': ['TBody.T_Loop', 'EBody.E_Loop'],
    'fn': ['DeclOK.D_Fun'],
    'tmpl': ['DeclOK.D_Template'],
    'strct': ['DeclOK.D_Struct'],
    'strctT': ['DeclOK.D_StructTemplate'],
    'dconcept': ['DeclOK.D_Concept'],
    'struct0': ['DeclOK.D_Struct', 'DeclOK.D_StructTemplate'],
    'pnil': [],
    'psnoc': [],
}
TYPING_JUDGEMENTS = ('Typed', 'TArgs', 'Ent', 'EntAll', 'ReqsOK', 'TStep', 'TBody', 'DeclOK')
VALUE_JUDGEMENTS = ('Eval', 'EArgs', 'EStep', 'EBody')
UNIT_REASON = 'no value of its own (FSort.Val is Unit); its rule (FForm.rule) quantifies over the values of its parts'
VALUE_REASON = {
    'req': 'the value is Eval of the required expression at the instance (FForm.rule, case req); the figures name no E-rule',
    'conv': 'as req, converted (FForm.rule, case conv); the figures name no E-rule',
}
TYPING_REASON = {
    'pnil': 'a program is typed by DeclsOK / ItemsOK, definitions, not an inductive of rules',
    'psnoc': 'a program is typed by DeclsOK / ItemsOK, definitions, not an inductive of rules',
}

# form -> alternative of fig:kernel-syntax (forms.FORMS key) or None with a reason
FORM_PRODUCTION = {
    'var': 'e.var', 'const': 'e.const', 'un': 'e.unop', 'bin': 'e.binop', 'div': 'e.pop', 'cond': 'e.choice',
    'cast': 'e.cast', 'call': 'e.call', 'use': 'e.call',
    'req': (None, 'r[e/a] is an operator or a call of the grammar at abstract types, told apart by the typing (T-Req)'),
    'conv': (None, 'static_cast<tau>(r[e/a]): a cast of a required expression (T-Conv)'),
    'obj': 'e.ocall', 'objUse': 'e.ocall', 'agg': 'e.agg', 'mem': 'e.mem', 'memUse': 'e.mem',
    'anil': (None, 'an overbar of the grammar (list of arguments)'),
    'acons': (None, 'an overbar of the grammar (list of arguments)'),
    'named': (None, 'Q-Named is a rule on the constraints in scope, not syntax'),
    'concept': 'Q.concept-id', 'ereq': 'Q.requires',
    'enil': (None, 'an overbar of the grammar (constraints joined by &&)'),
    'econs': (None, 'an overbar of the grammar (constraints joined by &&)'),
    'rnil': (None, 'an overbar of the grammar (requirements of a requires)'),
    'rcons': 'R.same_as', 'rconv': 'R.convertible_to',
    'assign': 's.assign', 'sIte': 's.branch',
    'decl': 'B.decl', 'ret': 'B.return', 'branch': 'B.branch', 'loop': 'B.loop',
    'fn': 'D.function', 'tmpl': 'D.template', 'strct': 'D.struct', 'strctT': 'D.struct-template',
    'dconcept': 'D.concept', 'struct0': 'D.struct',
    'pnil': 'P.program', 'psnoc': 'P.program',
}
# alternatives with no form (checked: each production key is in forms.FORMS)
PRODUCTION_NOFORM = {
    'N.namespace': 'resolved away: the names of the resolved program are qualified (condition C03, a reading)',
    'D.call-operator': 'part of the struct forms strct / strctT, no form of its own',
    'p.value': 'the mode of a parameter is data of the declaration forms (Param), no form',
    'p.const-value': 'the mode of a parameter is data of the declaration forms (Param), no form',
    'p.const-ref': 'the mode of a parameter is data of the declaration forms (Param), no form',
    't.test': 'a test is an Item of the program, outside FSort.prog; ItemsOK / TestOK',
    'e.cid': 'absorbed by the form const (Defined.Ok, case const; Criteria.cover_e)',
    'ty.var': 'a type is an index of the sorts (Ty), no form', 'ty.atom': 'a type is an index of the sorts (Ty), no form',
    'ty.struct': 'a type is an index of the sorts (Ty), no form', 'ty.app': 'a type is an index of the sorts (Ty), no form',
    'b.byte': 'an atom of the signature S, no form', 'b.fundamental': 'an atom of the signature S, no form',
}

# form -> clause of the meaning (statement mean:*), or None with a reason
FORM_CLAUSE = {
    'var': ['mean:var'], 'const': ['mean:const', 'mean:cid'], 'un': ['mean:unop'], 'bin': ['mean:binop'],
    'div': ['mean:pop'], 'cond': ['mean:choice'], 'cast': ['mean:cast'], 'call': ['mean:call'], 'use': ['mean:use'],
    'req': ['mean:required'], 'conv': ['mean:required'], 'obj': ['mean:ocall'], 'objUse': ['mean:ocall'],
    'agg': ['mean:agg'], 'mem': ['mean:mem'], 'memUse': ['mean:mem'],
    'anil': (None, 'the list of the images of the arguments'), 'acons': (None, 'the list of the images of the arguments'),
    'named': ['mean:rec-named'], 'concept': ['mean:concept-id', 'mean:rec-concept-id'],
    'ereq': ['mean:requires', 'mean:rec-requires'],
    'enil': (None, 'the list of the records of the constraints'), 'econs': (None, 'the list of the records of the constraints'),
    'rnil': (None, 'part of the clause of a requires (mean:requires)'), 'rcons': (None, 'part of the clause of a requires (mean:requires)'),
    'rconv': (None, 'part of the clause of a requires (mean:requires), converted'),
    'assign': ['mean:assign'], 'sIte': ['mean:step-branch'], 'decl': ['mean:decl'], 'ret': ['mean:return'],
    'branch': ['mean:branch'], 'loop': ['mean:loop'], 'fn': ['mean:function'], 'tmpl': ['mean:template'],
    'strct': ['mean:call-operator'], 'strctT': ['mean:struct-template'], 'dconcept': ['mean:unit'], 'struct0': ['mean:unit'],
    'pnil': ['mean:program'], 'psnoc': ['mean:program'],
}

# needs beyond the Needs column of tab:transcription: (kind, need as named, lean name, condition, plug, posture)
# read from forms.tsv (column needs) and checked against the Lean (Defined.dom / Ok / the lemma's hypotheses)
N = lambda kind, need, lean=None, cond=None, plug=None, post=None: (kind, need, lean, cond, plug, post)
FORM_NEEDS = {
    'var': [N('part', 'the values agree with the context', 'Agree')],
    'const': [],
    'div': [N('guard', 'the divisor is made safe by a guard', 'GOK3')],
    'cond': [N('guard', 'the guard of the condition is passed to the branches', 'GOK3')],
    'cast': [N('side', 'the cast is allowed', 'Casts')],
    'call': [N('definition', 'the callee is total', 'Hyp.total'), N('definition', 'well-formed declarations', 'Hyp.wf'),
             N('definition', 'coherence of the definitions of the name', 'Coherent', 'C22', None, '2b'),
             N('definition', 'the image of the callee agrees (GA)', 'GA')],
    'use': [N('definition', 'the template is total at its instances', 'Hyp.total'), N('definition', 'well-formed declarations', 'Hyp.wf'),
            N('definition', 'coherence of the definitions of the name', 'Coherent', 'C22', None, '2b'),
            N('definition', 'the image of the template agrees (GA)', 'GA'),
            N('part', 'the constraints at the arguments hold (Sem), from part 0', 'Sem'),
            N('reading', 'instantiation is substitution', None, None, 1),
            N('condition', 'oneReq (forms.tsv: Conditions of use)', 'OneReq', 'C06', None, '2b')],
    'req': [N('definition', 'what the records in scope name holds', 'names_sem'), N('definition', 'a concept is defined once', 'Unique3.concept', 'C19'),
            N('side', 'the required expression has its shape', 'ReqShape', 'C05', None, '2a'),
            N('condition', 'req: calls only functions declared before it', None, 'C10'),
            N('condition', 'noSelf: does not call its own template', None, 'C04', None, '2a'),
            N('condition', 'oneReq', 'OneReq', 'C06', None, '2b'),
            N('reading', 'the body is checked at the archetype', None, None, 2)],
    'conv': [N('definition', 'what the records in scope name holds', 'names_sem'), N('definition', 'a concept is defined once', 'Unique3.concept', 'C19'),
             N('side', 'the required expression has its shape', 'ReqShape', 'C05', None, '2a'),
            N('condition', 'req: calls only functions declared before it', None, 'C10'),
            N('condition', 'noSelf: does not call its own template', None, 'C04', None, '2a'),
            N('condition', 'oneReq', 'OneReq', 'C06', None, '2b'),
             N('reading', 'the body is checked at the archetype', None, None, 2)],
    'obj': [N('definition', 'the call operator is total', 'Hyp.total'), N('definition', 'a struct is defined once', 'Unique3.struct', 'C19'),
              N('definition', 'well-formed declarations', 'Hyp.wf'), N('definition', 'the image of the callee agrees (GA)', 'GA')],
    'objUse': [N('definition', 'the call operator is total at its instances', 'Hyp.total'), N('definition', 'a struct is defined once', 'Unique3.struct', 'C19'),
             N('definition', 'well-formed declarations', 'Hyp.wf'), N('definition', 'the image of the callee agrees (GA)', 'GA'),
             N('part', 'the constraints at the arguments hold (Sem), from part 1', 'Sem'),
             N('reading', 'instantiation is substitution', None, None, 1)],
    'agg': [N('definition', 'the struct is declared', 'WF'),
            N('side', 'the type arguments are formed (TyOK.app): not a condition, so the struct template is written with its arguments (tab:transcription)', 'TyOK.app')],
    'mem': [N('definition', 'a struct is defined once', 'Unique3.struct', 'C19')],
    'memUse': [N('definition', 'a struct is defined once', 'Unique3.struct', 'C19')],
    'named': [N('definition', 'what the records in scope name holds', 'names_sem'), N('definition', 'a concept is defined once', 'Unique3.concept', 'C19'),
              N('reading', 'the body is checked at the archetype', None, None, 2)],
    'concept': [N('definition', 'the concept is declared', 'WF')],
    'rconv': [N('side', 'the conversion is allowed', 'Converts')],
    'sIte': [N('guard', 'the guard of the condition is passed to the branches', 'GOK3')],
    'branch': [N('guard', 'the guard of the condition is passed to the branches', 'GOK3')],
    'loop': [N('part', 'the values of n and x agree with the context', 'Agree')],
    'fn': [N('definition', 'the declarations before it meet the hypotheses', 'hyp_prefix')],
    'tmpl': [N('side', 'the constraints are shaped', 'Constr.Shaped'), N('definition', 'the declarations before it meet the hypotheses', 'hyp_prefix'),
             N('condition', 'deducible', None, 'C14'), N('condition', 'noSelf', None, 'C04', None, '2a'),
             N('condition', 'req', None, 'C10'), N('condition', 'oneReq', 'OneReq', 'C06', None, '2b'),
             N('reading', 'the body is checked at the archetype', None, None, 2)],
    'strct': [N('definition', 'the declarations before it meet the hypotheses', 'hyp_prefix')],
    'strctT': [N('side', 'the constraints are shaped', 'Constr.Shaped'), N('definition', 'the declarations before it meet the hypotheses', 'hyp_prefix')],
    'psnoc': [N('definition', 'the prefix meets the hypotheses (totality of the declarations before)', 'program_hyp_closure'),
              N('definition', 'structs and concepts defined once', 'Unique3', 'C19'),
              N('definition', 'coherence', 'Coherent', 'C22', None, '2b')],
}

# ---------------------------------------------------------------- hand data: entities
# kind: (standard term, clause, para)
ENTITY_KIND = [
    ('function', 'function', 'basic.pre', '3'),
    ('function template', 'template', 'basic.pre', '3'),
    ('template specialization (instance of a function template)', 'template specialization', 'basic.pre', '3'),
    ('struct (class type)', 'type', 'basic.pre', '3'),
    ('struct template and its instances', 'template', 'basic.pre', '3'),
    ('call operator (member function)', 'class member', 'basic.pre', '3'),
    ('field (non-static data member)', 'class member', 'basic.pre', '3'),
    ('concept', 'concept is a template', 'temp.concept', '1'),
    ('value', 'value', 'basic.pre', '3'),
    ('parameter or local (object or reference)', 'object', 'basic.pre', '3'),
    ('namespace', 'namespace', 'basic.pre', '3'),
    ('atom (fundamental type)', 'type', 'basic.pre', '3'),
]
K_FUN, K_TMPL, K_INST, K_STRUCT, K_STMPL, K_CALLOP, K_FIELD, K_CONCEPT, K_VALUE, K_PARAM, K_NS, K_ATOM = [k[0] for k in ENTITY_KIND]
EXPR_FORMS = ['var', 'const', 'un', 'bin', 'div', 'cond', 'cast', 'call', 'use', 'req', 'conv', 'obj', 'objUse', 'agg', 'mem', 'memUse']

ENTITY_FORM = {
    K_FUN: (['fn'], ['call']),
    K_TMPL: (['tmpl'], ['use']),
    K_INST: ([], ['use']),
    K_STRUCT: (['strct', 'struct0'], ['agg', 'mem', 'obj']),
    K_STMPL: (['strctT', 'struct0'], ['objUse', 'agg', 'memUse']),
    K_CALLOP: ([], ['obj', 'objUse']),
    K_FIELD: ([], ['mem', 'memUse', 'agg']),
    K_CONCEPT: (['dconcept'], ['concept', 'named', 'const']),
    K_VALUE: ([], EXPR_FORMS),
    K_PARAM: (['decl', 'loop'], ['var', 'assign']),   # parameters: data (Param) of fn/tmpl/strct/strctT, not a form of their own
    K_NS: ([], []),
    K_ATOM: ([], ['const', 'un', 'bin', 'div', 'cast']),
}
ENTITY_NOFORM = {
    K_INST: 'no form: Decl.inst computes the instance inside E-Use and TotalT',
    K_CALLOP: 'no form: part of the struct forms strct / strctT (CallOp)',
    K_FIELD: 'no form: data of the struct forms (fs : List (Ty x Name))',
    K_VALUE: 'no form: Value (atom or tuple)',
    K_NS: 'no form and no use: resolved away (qualified names, C03)',
    K_ATOM: 'no form: the atoms are the parameter S of the development',
}
# kind -> [(image, clause statement, lean name)]
ENTITY_CLAUSE = {
    K_FUN: [('lambda x. [[B]]', 'mean:function', 'DTr.fn')],
    K_TMPL: [('Lambda alpha. lambda q. lambda x. [[B]]', 'mean:template', 'DTr.tmpl')],
    K_INST: [('f sigma q [[e]] (type and record application)', 'mean:use', 'Tr.use')],
    K_STRUCT: [('product of the field images', 'mean:struct', 'tyImg'), ('call_O', 'mean:call-operator', 'DTr.strct'),
               ('()', 'mean:unit', 'DTr.struct0')],
    K_STMPL: [('[[O]][[[sigma]]/alpha]', 'mean:tyapp', 'tyImg'), ('call_O under Lambda', 'mean:struct-template', 'DTr.strctT')],
    K_CALLOP: [('call_O = lambda x. lambda y. [[B]]', 'mean:call-operator', 'DTr.strct')],
    K_FIELD: [('[[e]].y (projection)', 'mean:mem', 'Tr.mem')],
    K_CONCEPT: [('record type: product of [[Q_i]]', 'mean:concept-id', 'cImg'), ('()', 'mean:unit', 'DTr.concept')],
    K_VALUE: [('bits at an atom, the record of the images of the fields', 'def:value', 'vimg')],
    K_PARAM: [('a lambda-bound variable', 'mean:var', 'Tr.var'), ('(lambda x. [[B]]) [[e]]', 'mean:decl', 'TrBody.decl')],
    K_NS: [('none', None, None)],
    K_ATOM: [('Bits^w', 'mean:atom', None)],
}
# kind -> [(condition id or None, phrase)]  -- the "subject to" column of entities.tsv (standard_suffices)
ENTITY_CONDITION = {
    K_FUN: [('C11', 'exact types (ok)'), ('C09', 'definitions before (ok)'), ('C22', 'coherent (2b)'), ('C20', 'oneBest (2b)'), ('C21', 'oneType (2b)')],
    K_TMPL: [('C14', 'deducible'), ('C04', 'noSelf'), ('C10', 'req'), ('C06', 'oneReq'), ('C02', 'body through constraints (2a)'),
             ('C22', 'coherent (2b)')],
    K_INST: [],
    K_STRUCT: [('C19', 'unique'), ('C11', 'exact types (T-Agg)')],
    K_STMPL: [('C19', 'unique')],   # written_applied: "Not a condition" (tab:transcription), the typing forms the arguments
    K_CALLOP: [('C19', 'unique')],
    K_FIELD: [],
    K_CONCEPT: [('C07', 'conjunction'), ('C17', 'sat (T-Cid)'), ('C18', 'sat (T-Cid)'), ('C19', 'unique')],
    K_VALUE: [],
    K_PARAM: [('C13', 'fresh (T-Var, T-Decl)'), ('C01', 'cond, clause 1b (E-Var)')],
    K_NS: [('C03', 'a function called at a dependent argument is named by a qualified name')],
    K_ATOM: [('C12', 'integer literal'), ('C15', 'guard'), ('C16', 'cast')],
}
# kind -> [(by, plug, posture clause, std clause, note)]
ENTITY_FIXES = {
    K_FUN: [('standard', None, None, 'expr.call', 'T-Call, E-Call, D-Fun'), ('reading', 9, None, None, 'agreement of no two definitions: clause 2b asked'),
            ('restriction', None, '2b', None, 'coherent, oneBest, oneType'), ('standard', 3, None, None, 'order of the arguments: a choice proved not to matter'),
            ('standard', 4, None, None, 'lifetime of a parameter: a choice proved not to matter')],
    K_TMPL: [('reading', 1, None, None, 'instantiation is substitution'), ('reading', 2, None, None, 'the body is checked at the archetype'),
             ('restriction', None, '2a', None, ''), ('restriction', None, '2b', None, '')],
    K_INST: [('reading', 1, None, 'temp.spec.general', 'the standard has no closed statement of instantiation')],
    K_STRUCT: [('standard', None, None, 'dcl.init.aggr', 'T-Agg, E-Agg, T-Mem, D-Struct'), ('standard', 6, None, None, 'boundary: member access'),
               ('standard', 7, None, None, 'boundary: assignment at a class type')],
    K_STMPL: [('reading', 1, None, None, 'instance'), ('standard', 6, None, None, 'boundary: member access')],
    K_CALLOP: [('standard', None, None, 'over.call.object', 'T-Obj, E-Obj'), ('standard', 6, None, None, 'boundary: fields read as (*this).y')],
    K_FIELD: [('standard', 6, None, None, 'boundary: member access')],
    K_CONCEPT: [('standard', None, None, 'temp.constr.normal', 'Q-Concept'), ('reading', 2, None, None, 'Q-Named'),
                ('restriction', None, '2a', None, 'Q-Conv: a restriction')],
    K_VALUE: [('standard', 10, None, None, 'widths of the atoms: the implementation\'s'), ('reading', 8, None, None, 'byte{c}: a constant of byte')],
    K_PARAM: [('restriction', None, '1b', None, 'E-Var'), ('standard', 3, None, None, 'order'), ('standard', 4, None, None, 'lifetime'),
              ('standard', 5, None, None, 'temporaries')],
    K_NS: [('reading', None, None, None, 'a reading of the source (the resolved program), no row of tab:plugs')],
    K_ATOM: [('standard', 10, None, 'basic.fundamental', 'widths and signedness: the implementation\'s, a parameter')],
}
# kind -> [(statement or None, lean name or None, what)]
ENTITY_RESULT = {
    K_FUN: [('cor:fjlt:total', 'Jlt.Member.fjlt_functions_total', 'every function has exactly one value at values of its parameter types'),
            ('thm:fjlt:functions', 'functions_total', 'the same, proved directly (Appendix D)'),
            (None, 'Posture.rule1a_function', 'one value, depending on the arguments alone'),
            (None, 'Posture.rule3_function', 'clause 3 at a function'), (None, 'Posture.call_value', 'any coherent pick gives the value')],
    K_TMPL: [('cor:fjlt:total', 'Jlt.Member.fjlt_templates_total', 'every template at closed formed types meeting its constraints has exactly one value'),
             ('thm:fjlt:templates', 'templates_total', 'the same, proved directly (Appendix D)'),
             (None, 'instance_typed', 'the instance of a template is typed'), (None, 'Posture.rule1a_template', ''),
             (None, 'Posture.rule2a_instance', ''), (None, 'Posture.rule3_template', '')],
    K_INST: [(None, 'Posture.inst_eq', 'the instance is the substitution'), (None, 'templates_total', 'total at each instance')],
    K_STRUCT: [(None, 'call_operators_total', 'the call operator is total'), (None, 'ty_value', 'a value of the type has the image type'),
               (None, 'Record.field_read', 'reading a field reads the subobject')],
    K_STMPL: [(None, 'struct_templates_total', 'the call operator of an instance is total')],
    K_CALLOP: [(None, 'call_operators_total', ''), (None, 'struct_templates_total', '')],
    K_FIELD: [(None, 'Record.field_read', 'the boundary of member access, for a member of a variable')],
    K_CONCEPT: [(None, 'sem_of_ent', 'an entailed closed constraint holds by its meaning'), (None, 'names_sem', 'what the records in scope name holds')],
    K_VALUE: [('thm:fjlt:member', 'Jlt.Member.fjlt_one_value', 'at most one value (Theorem thm:jlt:onevalue at FJlt)'), ('cor:stddefined', 'Jlt.Defined.typed_value', 'a value'),
              ('cor:jlt:total', 'Jlt.Closure.total_all', 'exactly one value')],
    K_PARAM: [(None, 'Machine.args_any_order', 'the order and lifetimes do not matter'), (None, 'Temp.full_iff', 'temporaries'),
              (None, 'machine_eval', 'the machine of objects and Eval agree'), (None, 'Posture.rule1b_eval', 'clause 1b')],
    K_NS: [],
    K_ATOM: [('lem:fjlt:primitive', None, 'the atoms have primitive types'), ('lem:bits', None, 'the clauses on bits')],
}
ENTITY_GAP = {
    K_FUN: ['same entity ([basic.link]/8) has no Lean counterpart; two func none of one name are two list members, made harmless by Coherent/OneBest',
            'restriction (def:restriction, a-meaning.tex) has no Lean statement'],
    K_TMPL: ['no Lean statement of [temp.over.link]/7 (functional equivalence)', 'eq:coherent (re-resolution at the instance): paper argument only'],
    K_INST: ['no entity-level statement; the instance exists only inside E_Use and TotalT'],
    K_STRUCT: ['values carry no struct name (erasure): two structs with equal field values have equal values'],
    K_FIELD: ['nothing general is stated of fields (no lemma that field names are distinct)'],
    K_CONCEPT: ['no Lean equivalence of constraints (normal form, Sem) and no interchange lemma'],
    K_NS: ['no form, no Lean: a reading of the source'],
}
# kind -> [(equivalence, clause, para, source statement, quote, lean invariance, note)]
ENTITY_EQUIVALENCE = {
    K_FUN: [('two declarations declare the same entity', 'basic.link', '8', None, 'declare the same entity if', None, 'correspondence [basic.scope.scope]/4'),
            ('two declarations correspond (same parameter-type-list)', 'basic.scope.scope', '4', None, 'both declare functions with the same non-object-parameter-type-list', None, ''),
            ('two declarations of an entity: of the same type', 'basic.link', '11', None, 'the other shall declare', None, ''),
            ('coherence: two definitions of a name give the same result where both accept the arguments', None, '', 'def:coherent', None, 'call_unique', 'clause 2b; Posture.call_value')],
    K_TMPL: [('functionally equivalent but not equivalent: ill-formed, no diagnostic required', 'temp.over.link', '7', None, 'functionally equivalent but not equivalent', None, ''),
             ('corresponding signatures and equivalent template-heads', 'basic.scope.scope', '4', None, 'corresponding signatures and equivalent template-heads', None, ''),
             ('coherence at an annotated call (instances among the picks)', None, '', 'def:coherent', None, 'call_unique', '')],
    K_INST: [('same template-id, same entity', 'temp.type', '1', None, 'that are the same refer to the same class, function, or variable', None, 'Lean equality of Decl.inst, no theorem names it'),
             ('specializations of different templates with the same type are distinct functions', 'temp.over.link', '2', None, 'are distinct functions', 'call_unique', 'made harmless by Coherent')],
    K_STRUCT: [('one definition', 'basic.def.odr', '2', None, 'more than one definition of any definable item', None, 'Unique3 is assumed (Program.admitted.unique), no invariance theorem')],
    K_STMPL: [('same template-id, same class', 'temp.type', '1', None, 'that are the same refer to the same class, function, or variable', None, 'Ty.app compared by Lean equality')],
    K_CONCEPT: [('equivalent template-heads, with equivalent constraint-expressions', 'temp.over.link', '6', None, 'are equivalent', None, ''),
                ('normal form of a constraint', 'temp.constr.normal', '1', None, 'normal form', None, '')],
    K_VALUE: [('equal values: replacement', None, '', 'thm:replacement', None, 'Posture.rule1a_function', 'equal arguments give a call equal values')],
}

# ---------------------------------------------------------------- hand data: uses
USES = [
    # use, primary form, all forms, is_call
    ('call of a function', 'call', ['call'], 1),
    ('call of an instance of a function template', 'use', ['use'], 1),
    ('call of a function object', 'obj', ['obj'], 1),
    ("call of an instance of a struct template's call operator", 'objUse', ['objUse'], 1),
    ('member access', 'mem', ['mem', 'memUse'], 0),
    ('aggregate initialisation', 'agg', ['agg'], 0),
]
# theorem of Objects.lean -> [(clause, para, sentence)], from the header's citations
LEAN_MODELS = {
    'machine_eval': [('expr.call', '6', 'each parameter is initialized with its corresponding argument'),
                     ('dcl.init.ref', '5.1', 'a const& parameter binds to the object of an lvalue argument'),
                     ('conv.lval', '3.4', 'the value contained in the object is the prvalue result')],
    'run_sound': [('expr.call', '6', 'each parameter is initialized with its corresponding argument'),
                  ('conv.lval', '3.4', 'the value contained in the object is the prvalue result')],
    'eval_complete': [('expr.call', '6', 'each parameter is initialized with its corresponding argument'),
                      ('dcl.init.ref', '5.3', 'a temporary materialised from the value of any other argument'),
                      ('dcl.init.ref', '5.4.2', 'one that needs a conversion')],
    'machine_admitted': [('expr.call', '6', 'each parameter is initialized with its corresponding argument')],
    'Machine.args_any_order': [('expr.call', '7', 'the initialisations of the parameters are indeterminately sequenced'),
                               ('expr.call', '6', 'implementation-defined whether the lifetime of a parameter ends at the return or at the end of the full-expression')],
    'Machine.run_store': [('basic.stc.auto', '1', 'locals released when the block is left'),
                          ('class.temporary', '4', 'temporaries released at the end of the full-expression')],
    'run_prefix': [('basic.stc.auto', '1', 'objects with automatic storage duration (a write goes to an object the call obtained: a condition, cb <= a)')],
    'Temp.full_iff': [('class.temporary', '6.9', 'a temporary bound to a reference parameter persists until the completion of the full-expression'),
                      ('class.temporary', '4', 'temporaries released at the end of the full-expression')],
    'Record.field_read': [('conv.lval', '3.4', 'the object indicated by the glvalue is read'),
                          ('intro.object', '2', 'a member subobject')],
}
# use -> [(theorem, what)]
CALL_THEOREMS = [('machine_eval', 'the machine of objects and Eval agree on a test, at every choice'),
                 ('run_sound', 'a run of the machine is an Eval derivation'),
                 ('eval_complete', 'an Eval derivation is a run of the machine'),
                 ('machine_admitted', 'the same in an admitted program'),
                 ('Machine.args_any_order', 'the order of the arguments and the lifetimes do not matter'),
                 ('Machine.run_store', 'at the earliest choices a run leaves the store as it found it'),
                 ('run_prefix', 'an expression leaves the objects it found as they were'),
                 ('Temp.full_iff', 'releasing a temporary at the return or at the end of the full-expression cannot be observed')]
USE_SUPPORT = {
    'call of a function': CALL_THEOREMS,
    'call of an instance of a function template': CALL_THEOREMS,
    'call of a function object': CALL_THEOREMS,
    "call of an instance of a struct template's call operator": CALL_THEOREMS,
    'member access': [('Record.field_read', 'reading a field of a variable reads its object and takes the component')],
}
# names the header of Objects.lean lists as its theorems
# the theorems the header of Objects.lean lists: read from its "The theorems ..." bullets (header_theorems below);
# this list is only the fallback if that paragraph is not found
HEADER_THEOREMS = ['run_prefix', 'Machine.run_store', 'run_sound', 'eval_complete', 'machine_eval', 'machine_admitted',
                   'Machine.args_any_order', 'Temp.full_iff', 'Record.field_read', 'Count.counter']


def header_theorems(leandir):
    txt = open(os.path.join(leandir, 'Objects.lean'), encoding='utf-8').read()
    m = re.search(r'The theorems, at every choice.*?-/', txt, re.S)
    if not m:
        return HEADER_THEOREMS
    names = []
    for ln in m.group(0).split('\n'):
        b = re.match(r'\*\s+(.*?):', ln)
        if b:
            names += re.findall(r'`([A-Za-z_][\w.]*)`', b.group(1))
    return names or HEADER_THEOREMS

ABBR = {'C': 'Criteria', 'D': 'Defined', 'A': 'Agreement', 'F': 'Featherweight', 'Ty': 'Typing'}


# ====================================================================== build
def build(g):
    db, decls, viol, PAPER, LEANDIR = g['db'], g['decls'], g['viol'], g['PAPER'], g['LEANDIR']
    STD = g['STDSRC']
    q = db.execute
    catdir = os.environ.get('JLT_CATALOGUE', CAT_DIR_DEFAULT)
    g['cat_dir'] = catdir
    leansrc = {}

    def lean_lines(mod):
        if mod not in leansrc:
            p = os.path.join(LEANDIR, mod + '.lean')
            leansrc[mod] = open(p, encoding='utf-8').read().split('\n') if os.path.exists(p) else None
        return leansrc[mod]

    def L(name, cid='K0', where=''):
        """resolve a Lean name as the paper would cite it; None (and a K0 violation) if it does not."""
        if name is None:
            return None
        if name in decls:
            return name
        for pre in ('Jlt.Featherweight.', 'Jlt.Featherweight.Objects.', 'Jlt.Criteria.', 'Jlt.Defined.'):
            if pre + name in decls:
                return pre + name
        res, how = g['resolve_lean'](name)
        if res:
            return res
        viol(cid, where, 'Lean name %s does not resolve (%s)' % (name, how))
        return None

    def stmt_exists(sid):
        return q('SELECT 1 FROM statement WHERE id=?', (sid,)).fetchone() is not None

    # ------------------------------------------------------------ the forms, from Criteria.lean
    crit = lean_lines('Criteria')
    ctext = '\n'.join(crit)
    m0 = re.search(r'^inductive FForm : FSort S → Type where\n', ctext, re.M)
    end = ctext.index('\n\n', m0.end())
    forms = []          # (form, sort, line)
    cur = None
    for i in range(ctext[:m0.end()].count('\n'), ctext[:end].count('\n') + 1):
        ln = crit[i]
        mm = re.match(r'  \| (\w+)\b', ln)
        if mm:
            cur = [mm.group(1), None, i + 1]
            forms.append(cur)
        if cur is not None and cur[1] is None:
            ms = re.search(r'FForm \(\.(\w+)', ln)
            if ms:
                cur[1] = ms.group(1)
    arity = {}
    for mm in re.finditer(r'^  \| \.(\w+)(?: \.\.)? => (\d+)$', ctext[ctext.index('def FForm.arity'):ctext.index('def two')], re.M):
        arity[mm.group(1)] = int(mm.group(2))
    part_txt = ctext[ctext.index('def FForm.part'):ctext.index('def fsig')]
    parts = {}
    for mm in re.finditer(r'^  \| \.(\w+) [^,]*, \.(\w+)[^=]*=>\s*(.*?)(?=^  \| |\Z)', part_txt, re.M | re.S):
        body = ' '.join(mm.group(3).split())
        srts = re.findall(r'\((?:\.)(\w+) ', body) if re.match(r'(two|three) ', body) else [re.match(r'\.(\w+)', body).group(1)]
        parts[mm.group(2)] = srts
    fsorts = {}
    for f, srt, line in forms:
        ctor = 'Jlt.Criteria.FForm.' + f
        if ctor not in decls:
            viol('K0', 'lean/Jlt/Criteria.lean:%d' % line, 'FForm.%s is not in the Lean dump' % f)
            continue
        if srt not in SORTS:
            viol('K0', 'lean/Jlt/Criteria.lean:%d' % line, 'FForm.%s: sort %s not read' % (f, srt))
            continue
        fsorts[f] = srt
        q('INSERT INTO form VALUES (?,?,?,?,?,?)', (f, srt, arity.get(f, -1), int(srt in UNIT_SORTS), ctor, line))
        ps = parts.get(f, [])
        n = arity.get(f, 0)
        if len(ps) == 1 and n > 1:
            ps = ps * n
        if n and len(ps) != n:
            viol('K0', 'lean/Jlt/Criteria.lean', 'FForm.part of %s gives %d sorts for arity %d' % (f, len(ps), n))
        for k, s in enumerate(ps):
            q('INSERT INTO form_part VALUES (?,?,?)', (f, k, s))
    g['cat_forms'] = [f[0] for f in forms]

    # ------------------------------------------------------------ images (FForm.cl)
    cl_start = ctext.index('def FForm.cl')
    cl_txt = ctext[cl_start:ctext.index('def fcl', cl_start)]
    base = ctext[:cl_start].count('\n')
    cl_case = {}
    for mm in re.finditer(r'^  \| _, \.(\w+)[^=]*=>\s*(.*?)(?=^  \| |\n\n|\Z)', cl_txt, re.M | re.S):
        cl_case[mm.group(1)] = (' '.join(mm.group(2).split()), base + cl_txt[:mm.start()].count('\n') + 1)
    for f in fsorts:
        rhs, line = cl_case.get(f, (None, None))
        if rhs is None:
            viol('K1', 'lean/Jlt/Criteria.lean', 'form %s has no case of FForm.cl' % f)
            continue
        cls = FORM_CLAUSE.get(f)
        if isinstance(cls, tuple):
            q('INSERT INTO form_image VALUES (?,?,?,?,?)', (f, rhs, line, None, cls[1]))
        else:
            for c in cls or []:
                if not stmt_exists(c):
                    viol('K1', 'forms', 'form %s: clause %s is no statement of the meaning' % (f, c))
                q('INSERT INTO form_image VALUES (?,?,?,?,?)', (f, rhs, line, c if stmt_exists(c) else None,
                                                                None if stmt_exists(c) else 'clause %s not found' % c))

    # ------------------------------------------------------------ productions
    import forms as gforms
    prods = {k for k, *_ in gforms.FORMS}
    for p, why in PRODUCTION_NOFORM.items():
        if p not in prods:
            viol('K3', 'forms.py', 'PRODUCTION_NOFORM names %s, no alternative of fig:kernel-syntax' % p)
        q('INSERT INTO production_noform VALUES (?,?)', (p, why))
    for f in fsorts:
        pr = FORM_PRODUCTION.get(f)
        if isinstance(pr, tuple):
            q('INSERT INTO form_production VALUES (?,?,?)', (f, None, pr[1]))
        elif pr:
            if pr not in prods:
                viol('K3', 'catalogue', 'form %s: production %s is no alternative of fig:kernel-syntax' % (f, pr))
            q('INSERT INTO form_production VALUES (?,?,?)', (f, 'form:' + pr, None))

    # ------------------------------------------------------------ rules
    rk = {c: (r, v) for r, v, c in q('SELECT rule, variant, ctor FROM rule_key')}
    for f in fsorts:
        have = {'typing': False, 'value': False}
        for c in FORM_CTORS.get(f, []):
            full = L(c, 'K2', 'form %s' % f)
            ind = c.split('.')[0]
            j = 'typing' if ind in TYPING_JUDGEMENTS else 'value'
            if not full:
                continue
            have[j] = True
            r, v = rk.get(full, (None, None))
            q('INSERT INTO form_rule VALUES (?,?,?,?,?,?)', (f, j, full, r, v, None if r else 'the constructor has no rule of the figures'))
        if not have['typing']:
            q('INSERT INTO form_rule VALUES (?,?,?,?,?,?)', (f, 'typing', None, None, None, TYPING_REASON.get(f)))
        if not have['value']:
            why = VALUE_REASON.get(f) or (UNIT_REASON if fsorts[f] in UNIT_SORTS else None)
            q('INSERT INTO form_rule VALUES (?,?,?,?,?,?)', (f, 'value', None, None, None, why))

    # ------------------------------------------------------------ lemmas: cases of the three theorems
    def cases_of(mod, thm):
        lines = lean_lines(mod)
        txt = '\n'.join(lines)
        s = re.search(r'^theorem %s\b' % re.escape(thm), txt, re.M)
        e = re.search(r'^(?:theorem|def|/--|/-!|abbrev|end)\b', txt[s.end():], re.M)
        body = txt[s.start():s.end() + (e.start() if e else len(txt))]
        b0 = txt[:s.start()].count('\n')
        out = {}
        for mm in re.finditer(r'^  \| (\w+|_)\b[^\n]*=>(.*?)(?=^  \| |\Z)', body, re.M | re.S):
            out[mm.group(1)] = (' '.join(mm.group(2).split()), b0 + body[:mm.start()].count('\n') + 1)
        return out, b0 + 1
    HELPERS = {'strict_sv', 'cond_sv', 'memRule_sv', 'req_sv', 'un_adequate', 'bin_adequate', 'pbin_adequate', 'convTm_ev',
               'ereq_impl', 'psnoc_out', 'rcons_out'}
    for crit_id, mod, thm, full in (('C3_one', 'Criteria', 'fjlt_singleValued', 'Jlt.Criteria.fjlt_singleValued'),
                                    ('C3_value', 'Defined', 'tjlt_defined', 'Jlt.Defined.tjlt_defined'),
                                    ('C4', 'Criteria', 'fjlt_adequate', 'Jlt.Criteria.fjlt_adequate')):
        cs, tline = cases_of(mod, thm)
        prefix = {'C3_one': 'sv_', 'C3_value': 'df_', 'C4': None}[crit_id]
        for f in fsorts:
            if f in cs:
                body, line = cs[f]
                idents = re.findall(r"[A-Za-z_][\w.']*", body)
                own = [x for x in idents if (prefix and x == prefix + f) or x in (f + '_sv', f + '_adequate') or
                       (crit_id == 'C4' and x == f + '_adequate')]
                via = [x for x in idents if x in HELPERS]
                if own:
                    ln = L(own[0], 'K1', '%s case %s' % (thm, f))
                    if ln:
                        q('INSERT INTO form_lemma VALUES (?,?,?,?,?,?,?)', (f, crit_id, ln, 'own lemma', via[0] if via else None, line, ''))
                        continue
                q('INSERT INTO form_lemma VALUES (?,?,?,?,?,?,?)', (f, crit_id, full, 'case of a theorem', via[0] if via else None, line,
                                                                     'inline' if not via else ''))
            elif '_' in cs:
                note = 'vacuous: FSort.Val is Unit' if fsorts[f] in UNIT_SORTS else 'catch-all at a sort with a value'
                q('INSERT INTO form_lemma VALUES (?,?,?,?,?,?,?)', (f, crit_id, full, 'catch-all', None, cs['_'][1], note))
    # C2: whole-program induction of Typing.lean, by sort; C1: by construction (FForm.cl, a clause of fcl)
    for f, srt in fsorts.items():
        tn = L(TYPING_BY_SORT[srt], 'K1', 'C2 of %s' % f)
        if tn:
            q('INSERT INTO form_lemma VALUES (?,?,?,?,?,?,?)', (f, 'C2', tn, 'whole-program lemma', None, None,
                                                                 'induction on the translation (Tr/TrBody/DTr), not on FForm'))
        q('INSERT INTO form_lemma VALUES (?,?,?,?,?,?,?)', (f, 'C1', 'Jlt.Criteria.FForm.cl', 'case of a theorem', None,
                                                             cl_case.get(f, (None, None))[1], 'by construction: a clause of fcl'))

    # ------------------------------------------------------------ needs
    for f in fsorts:
        for row, cond, plug, post in q('''SELECT DISTINCT rk.row, n.condition, n.plug, n.posture_clause FROM form_rule fr
                JOIN row_key rk ON rk.rule = fr.rule AND rk.variant = fr.variant JOIN row_needs n ON n.row = rk.row
                WHERE fr.form = ?''', (f,)).fetchall():
            if not (cond or plug or post):
                continue        # an edge of the Needs column to something else (a row, a result)
            kind = 'condition' if cond else ('reading' if plug else 'condition')
            need = cond or ('P%02d' % plug if plug else 'clause ' + str(post))
            q('INSERT INTO form_needs VALUES (?,?,?,?,?,?,?,?)', (f, kind, need, cond, plug, post, None, 'tab:transcription row %d' % row))
        # rows that list the form's constructor without a rule key (D_Concept)
        for (row,) in q('''SELECT DISTINCT rl.row FROM form_rule fr JOIN row_lean rl ON rl.lean_decl = fr.ctor
                WHERE fr.form = ? AND fr.rule IS NULL''', (f,)).fetchall():
            for cond, plug, post in q('SELECT condition, plug, posture_clause FROM row_needs WHERE row=? AND '
                                      '(condition IS NOT NULL OR plug IS NOT NULL OR posture_clause IS NOT NULL)', (row,)).fetchall():
                q('INSERT INTO form_needs VALUES (?,?,?,?,?,?,?,?)', (f, 'condition' if cond or post else 'reading',
                                                                      cond or ('P%02d' % plug if plug else str(post)), cond, plug, post, None,
                                                                      'tab:transcription row %d' % row))
        for kind, need, lean, cond, plug, post in FORM_NEEDS.get(f, []):
            ln = L(lean, 'K4', 'form %s needs' % f) if lean else None
            if cond and not q('SELECT 1 FROM condition WHERE id=?', (cond,)).fetchone():
                cond = None
            q('INSERT INTO form_needs VALUES (?,?,?,?,?,?,?,?)', (f, kind, need, cond, plug, post, ln, 'catalogue'))

    # ------------------------------------------------------------ entities
    for kind, term, clause, para in ENTITY_KIND:
        txt = stdtext.para(STD, clause, para) or ''
        found = int(term.lower() in txt.lower())
        q('INSERT INTO entity_kind VALUES (?,?,?,?,?)', (kind, term, clause, para, found))
        if not found:
            viol('K5', '[%s]/%s' % (clause, para), 'kind "%s": the term "%s" is not in the text of the paragraph' % (kind, term))
    for kind, (decl_fs, use_fs) in ENTITY_FORM.items():
        for f in decl_fs:
            q('INSERT INTO entity_form VALUES (?,?,?)', (kind, f, 'declares'))
        for f in use_fs:
            q('INSERT INTO entity_form VALUES (?,?,?)', (kind, f, 'uses'))
    for kind, why in ENTITY_NOFORM.items():
        q('INSERT INTO entity_noform VALUES (?,?)', (kind, why))
    for kind, rows in ENTITY_CLAUSE.items():
        for image, cl, lean in rows:
            if cl and not stmt_exists(cl):
                viol('K5', kind, 'image clause %s is no statement' % cl)
                cl = None
            q('INSERT INTO entity_clause VALUES (?,?,?,?)', (kind, image, cl, L(lean, 'K5', kind) if lean else None))
    for kind, rows in ENTITY_CONDITION.items():
        for c, phrase in rows:
            q('INSERT INTO entity_condition VALUES (?,?,?)', (kind, c, phrase))
    for kind, rows in ENTITY_FIXES.items():
        for by, plug, post, stdc, note in rows:
            q('INSERT INTO entity_fixes VALUES (?,?,?,?,?,?)', (kind, by, plug, post, stdc, note))
    for kind, rows in ENTITY_RESULT.items():
        for st, lean, what in rows:
            if st and not stmt_exists(st):
                viol('K5', kind, 'result %s is no statement' % st)
                st = None
            ln = L(lean, 'K5', kind) if lean else None
            if st or ln:
                q('INSERT INTO entity_result VALUES (?,?,?,?)', (kind, st, ln, what))
    for kind, gaps in ENTITY_GAP.items():
        for gp in gaps:
            q('INSERT INTO entity_gap VALUES (?,?)', (kind, gp))
    for kind, rows in ENTITY_EQUIVALENCE.items():
        for eq, cl, para, st, quote, inv, note in rows:
            found = None
            if cl and quote:
                txt = stdtext.para(STD, cl, para) or ''
                found = int(' '.join(quote.lower().split()) in ' '.join(txt.lower().split()))
            if st and not stmt_exists(st):
                viol('K7', kind, 'equivalence "%s": statement %s does not exist' % (eq, st))
                st = None
            q('INSERT INTO entity_equivalence VALUES (?,?,?,?,?,?,?,?,?)',
              (kind, eq, cl, para, st, quote, found, L(inv, 'K7', kind) if inv else None, note))

    # ------------------------------------------------------------ uses and the machine of objects
    obj = '\n'.join(lean_lines('Objects'))
    header = obj[:obj.index('-/')]
    g['cat_header_missing'] = [n for n in header_theorems(g['LEANDIR']) if not (n in decls or any(
        x.endswith('.Objects.' + n) for x in decls))]
    for use, form, fl, is_call in USES:
        q('INSERT INTO use_site VALUES (?,?,?)', (use, form, is_call))
        for f in fl:
            q('INSERT INTO use_form VALUES (?,?)', (use, f))
        for lean, what in USE_SUPPORT.get(use, []):
            ln = L(lean, 'K8', use)
            if ln:
                q('INSERT OR IGNORE INTO use_support VALUES (?,?,?)', (use, ln, what))
    for lean, rows in LEAN_MODELS.items():
        ln = L(lean, 'K8', 'LEAN_MODELS')
        if not ln:
            continue
        for cl, para, sentence in rows:
            inh = int(re.search(r'\[%s\]/%s\b' % (re.escape(cl), re.escape(para)), header) is not None)
            if not q('SELECT 1 FROM std_clause WHERE name=?', (cl,)).fetchone():
                viol('K8', 'Objects.lean', '%s models [%s], no clause of N4950' % (lean, cl))
                continue
            q('INSERT INTO lean_models VALUES (?,?,?,?,?)', (ln, cl, para, inh, sentence))

    # ------------------------------------------------------------ the TSVs, verified
    verify_tsvs(g, catdir, lean_lines)
    db.commit()


# ---------------------------------------------------------------- verification of the TSVs
LOC_RE = re.compile(r"(?:([A-Za-z_][\w.']*)\s+\(?)?\b([0-9a-z][\w-]*\.tex|C|D|A|F|Ty|Instances|Posture|Objects|Agreement|Typing|OneType|Closure|Criteria|Defined|Featherweight):(\d+)")
DECL_RE = re.compile(r"^(?:private |protected |noncomputable |@\[[^\]]*\] )*(?:theorem|lemma|def|abbrev|structure|inductive|instance|class)\s+([^\s:({\[]+)")
WORDS = {'case', 'via', 'rule', 'and', 'or', 'of', 'at', 'in', 'is', 'the', 'own', 'trivial', 'inline', 'then', 'also', 'mentions',
         'strict', 'catch', 'all', 'none', 'used', 'see', 'cases', 'with', 'by', 'from', 'header', 'adds', 'yes', 'S', 'laws',
         'args', 'records'}   # words of the TSVs' prose and terms, not Lean names


def verify_tsvs(g, catdir, lean_lines):
    db, decls, viol = g['db'], g['decls'], g['viol']
    PAPER, STD = g['PAPER'], g['STDSRC']
    q = db.execute
    std_files = {}

    def file_lines(f):
        if f in ABBR or f[0].isupper():
            mod = ABBR.get(f, f)
            return 'lean/Jlt/%s.lean' % mod, lean_lines(mod)
        if f.endswith('.tex'):
            for base, rel in ((os.path.join(PAPER, 'sections'), 'sections/'), (STD, 'n4950/')):
                p = os.path.join(base, f)
                if os.path.exists(p):
                    if p not in std_files:
                        std_files[p] = open(p, encoding='utf-8').read().split('\n')
                    return rel + f, std_files[p]
        return f, None

    for tsv in ('forms.tsv', 'entities.tsv'):
        path = os.path.join(catdir, tsv)
        if not os.path.exists(path):
            viol('K0', tsv, 'catalogue file not found')
            continue
        rows = list(csv.reader(open(path, encoding='utf-8'), delimiter='\t'))
        head = rows[0]
        for r in rows[1:]:
            rid = r[0].split(' [')[0]
            for col, cell in zip(head, r):
                for m in LOC_RE.finditer(cell):
                    name, f, line = m.group(1), m.group(2), int(m.group(3))
                    rel, lines = file_lines(f)
                    if lines is None:
                        st = 'no-file'
                    elif line > len(lines):
                        st = 'not-at-line'
                        if not name or name in WORDS:
                            st = 'moved'      # a line past the end of a file that has shrunk since the snapshot
                            viol('K0-moved', '%s %s' % (tsv, rid), 'column "%s": line %s:%d past the end of the file' % (col, f, line))
                    elif not name or name in WORDS or (name.islower() and '_' not in name and name.split('.')[-1] not in g['suffix']):
                        st = 'line-only'
                    else:
                        last = name.split('.')[-1]
                        window = '\n'.join(lines[max(0, line - 4):line + 3])
                        if re.search(r'(?<![\w])%s(?![\w])' % re.escape(last), window):
                            st = 'ok'
                        else:
                            # a case line: inside the declaration of that name
                            enc = next((DECL_RE.match(lines[i]).group(1) for i in range(line - 1, -1, -1) if DECL_RE.match(lines[i])), '')
                            if enc.split('.')[-1] == last:
                                st = 'ok'
                            elif last[:6].lower() in enc.lower():
                                st = 'line-only'      # "adequacy C:693": a case of fjlt_adequate, named by a word
                            elif last not in g['suffix'] and not rel.startswith('lean/'):
                                st = 'line-only'
                            elif last not in g['suffix']:
                                st = 'unknown-name'
                            else:
                                st = 'not-at-line'
                    if st == 'not-at-line' and name and lines is not None:
                        # the TSV is a snapshot: a name declared elsewhere in the same file has moved
                        last = name.split('.')[-1]
                        last = TSV_RENAMED.get(last, last)
                        at = [i + 1 for i, ln in enumerate(lines) if DECL_RE.match(ln) and DECL_RE.match(ln).group(1).split('.')[-1] == last]
                        if at or re.search(r'(?<![\w])%s(?![\w])' % re.escape(last), '\n'.join(lines)):
                            st = 'moved'
                            viol('K0-moved', '%s %s' % (tsv, rid), 'column "%s": %s at %s:%d, now at %s' % (
                                col, name, f, line, ','.join(map(str, at[:3])) or 'a case line'))
                    q('INSERT INTO catalogue_claim VALUES (?,?,?,?,?,?,?)', (tsv, rid, col, name, rel, line, st))
                    if st in ('not-at-line', 'no-file'):
                        viol('K0', '%s %s' % (tsv, rid), 'column "%s": %s at %s:%d: %s' % (col, name or '(line)', f, line, st))
    # the lemma names the forms.tsv gives, against form_lemma
    path = os.path.join(catdir, 'forms.tsv')
    if os.path.exists(path):
        rows = list(csv.reader(open(path, encoding='utf-8'), delimiter='\t'))
        head = rows[0]
        idx = {h.split(' (')[0]: i for i, h in enumerate(head)}
        for r in rows[1:]:
            f = r[0].split(' [')[0]
            if f in TSV_RENAMED:
                viol('K0-moved', 'forms.tsv %s' % f, 'an old name of the form FForm.%s' % TSV_RENAMED[f])
                f = TSV_RENAMED[f]
            if not q('SELECT 1 FROM form WHERE form=?', (f,)).fetchone():
                viol('K0', 'forms.tsv %s' % f, 'no constructor FForm.%s' % f)
                continue
            for col, crit_id, pat in (('one_value', 'C3_one', r'\bsv_\w+|\b\w+_sv\b'), ('a_value', 'C3_value', r'\bdf_\w+')):
                names = set(re.findall(pat, r[idx[col]])) - {'sv_all', 'sv_admitted', 'strict_sv'}
                for nm in sorted(names & set(TSV_LEMMA_RENAMED)):
                    viol('K0-moved', 'forms.tsv %s' % f, 'column "%s": %s renamed %s' % (col, nm, TSV_LEMMA_RENAMED[nm]))
                names = {TSV_LEMMA_RENAMED.get(nm, nm) for nm in names}
                got = q('SELECT lean_name, how FROM form_lemma WHERE form=? AND criterion=?', (f, crit_id)).fetchone()
                for nm in names:
                    if L_exists(decls, nm) is None:
                        q('INSERT INTO catalogue_claim VALUES (?,?,?,?,?,?,?)', ('forms.tsv', f, col, nm, None, None, 'no-decl'))
                        viol('K0', 'forms.tsv %s' % f, 'column "%s": %s is no declaration' % (col, nm))
                own = got and got[1] == 'own lemma'
                want = {'sv_' + f, 'df_' + f} & names
                if own and not names & {got[0].split('.')[-1]}:
                    viol('K0', 'forms.tsv %s' % f, 'column "%s" names %s; the case of the theorem applies %s' % (
                        col, ','.join(sorted(names)) or '(none)', got[0].split('.')[-1]))
                elif want and not own:
                    viol('K0', 'forms.tsv %s' % f, 'column "%s" names %s, which the case does not apply (%s)' % (
                        col, ','.join(sorted(want)), got[1] if got else 'no case'))
            # catch-all claims
            cv = r[idx['one_value']]
            got = q("SELECT how FROM form_lemma WHERE form=? AND criterion='C3_one'", (f,)).fetchone()
            if ('catch-all' in cv) != (got is not None and got[0] == 'catch-all'):
                viol('K0', 'forms.tsv %s' % f, 'column "one_value" says %s catch-all; the Lean says %s' % (
                    'a' if 'catch-all' in cv else 'no', got[0] if got else 'no case'))


def L_exists(decls, nm):
    for pre in ('Jlt.Criteria.', 'Jlt.Defined.', 'Jlt.Featherweight.'):
        if pre + nm in decls:
            return pre + nm
    return None


# ====================================================================== checks
CHECKS = [
    ('K0', 'catalogues: TSV claims and hand data that do not resolve in the sources'),
    ('K0-moved', 'catalogues: TSV claims whose name has moved or been renamed since the snapshot (listed)'),
    ('K1', 'forms: typing rule, value rule (or reason), image, and a lemma for C2, C3 (one), C3 (value), C4'),
    ('K1-catchall', 'forms whose criterion is met by a catch-all case (listed)'),
    ('K2', 'rules of tab:transcription reached by no form; rules of a form with no row there'),
    ('K3', 'productions of fig:kernel-syntax with no form (and no reason); forms with no production and no reason'),
    ('K4', 'needs of a form that name no condition of admission; conditions "at a form" needed by no form'),
    ('K5', 'kinds of entity: a declaring form or a reason, an image or none, a result or a gap'),
    ('K6', 'entity conditions and readings that do not resolve'),
    ('K7', 'equivalences with no source clause in N4950 or a quote not found there'),
    ('K7-nolean', 'equivalences with no Lean invariance (listed)'),
    ('K8', 'calls without machine support; theorems of Objects.lean cited by the paper attached to no use'),
    ('K9', 'per kind of entity: conditions of its forms vs its "subject to" column'),
]


def checks(g):
    db, viol = g['db'], g['viol']
    q = db.execute
    # K1
    for (f,) in q('SELECT form FROM form ORDER BY line'):
        for j in ('typing', 'value'):
            ok = q('SELECT 1 FROM form_rule WHERE form=? AND judgement=? AND (ctor IS NOT NULL OR reason IS NOT NULL)', (f, j)).fetchone()
            if not ok:
                viol('K1', f, 'no %s rule and no reason' % j)
        if not q('SELECT 1 FROM form_image WHERE form=?', (f,)).fetchone():
            viol('K1', f, 'no image (case of FForm.cl)')
        for c in ('C2', 'C3_one', 'C3_value', 'C4'):
            if not q('SELECT 1 FROM form_lemma WHERE form=? AND criterion=?', (f, c)).fetchone():
                viol('K1', f, 'no lemma for %s' % c)
    for f, c, note in q("SELECT form, criterion, note FROM form_lemma WHERE how='catch-all' ORDER BY form, criterion"):
        viol('K1-catchall', f, '%s by the catch-all of %s (%s)' % (c, 'fjlt_singleValued', note))
    # K2
    for row, rule, variant in q('''SELECT rk.row, rk.rule, rk.variant FROM row_key rk
            WHERE NOT EXISTS (SELECT 1 FROM form_rule fr WHERE fr.rule = rk.rule AND fr.variant = rk.variant) ORDER BY rk.row'''):
        viol('K2', 'tab:transcription row %d' % row, 'rule %s (%s) is reached by no form' % (rule, variant))
    for f, ctor, rule in q('''SELECT fr.form, fr.ctor, fr.rule FROM form_rule fr WHERE fr.ctor IS NOT NULL
            AND NOT EXISTS (SELECT 1 FROM row_lean rl WHERE rl.lean_decl = fr.ctor)
            AND NOT EXISTS (SELECT 1 FROM row_key rk WHERE rk.rule = fr.rule AND rk.variant = fr.variant) ORDER BY fr.form'''):
        viol('K2', f, 'constructor %s%s has no row in tab:transcription' % (ctor.replace('Jlt.Featherweight.', ''), ' (%s)' % rule if rule else ''))
    for f, ctor in q("SELECT form, ctor FROM form_rule WHERE ctor IS NOT NULL AND rule IS NULL ORDER BY form"):
        if q('SELECT 1 FROM row_lean WHERE lean_decl=?', (ctor,)).fetchone():
            viol('K2', f, 'constructor %s has a row in tab:transcription but no rule of the figures' % ctor.replace('Jlt.Featherweight.', ''))
    # K3
    for (p,) in q('''SELECT substr(id, 6) FROM statement s WHERE kind='form'
            AND NOT EXISTS (SELECT 1 FROM form_production fp WHERE fp.production = s.id)
            AND NOT EXISTS (SELECT 1 FROM production_noform pn WHERE 'form:' || pn.production = s.id) ORDER BY id'''):
        viol('K3', 'fig:kernel-syntax', 'alternative %s has no form and no reason' % p)
    for (f,) in q('SELECT form FROM form f WHERE NOT EXISTS (SELECT 1 FROM form_production fp WHERE fp.form = f.form)'):
        viol('K3', f, 'form with no production and no reason')
    # K4
    for f, need, src in q("SELECT form, need, source FROM form_needs WHERE need_kind='condition' AND condition IS NULL AND posture_clause IS NULL ORDER BY form"):
        viol('K4', f, 'needs "%s" (%s), which is no row of tab:kernel-conditions' % (need, src))
    for cid, st in q('''SELECT id, substr(statement, 1, 70) FROM condition c WHERE grp LIKE 'What a clause of the posture asks at a form%'
            AND NOT EXISTS (SELECT 1 FROM form_needs n WHERE n.condition = c.id) ORDER BY id'''):
        viol('K4', cid, 'condition of the first group needed by no form: "%s..."' % st)
    # K5
    for (k,) in q('''SELECT kind FROM entity_kind e WHERE NOT EXISTS (SELECT 1 FROM entity_form ef WHERE ef.kind=e.kind AND role='declares')
            AND NOT EXISTS (SELECT 1 FROM entity_noform n WHERE n.kind=e.kind)'''):
        viol('K5', k, 'no declaring form and no reason')
    for (k,) in q('SELECT kind FROM entity_kind e WHERE NOT EXISTS (SELECT 1 FROM entity_clause c WHERE c.kind=e.kind)'):
        viol('K5', k, 'no image and not "none"')
    for (k,) in q('''SELECT kind FROM entity_kind e WHERE NOT EXISTS (SELECT 1 FROM entity_result r WHERE r.kind=e.kind)'''):
        gaps = [x for (x,) in q('SELECT gap FROM entity_gap WHERE kind=?', (k,))]
        viol('K5', k, 'no result in general%s' % ('; listed as a gap: ' + '; '.join(gaps) if gaps else ', and not listed as a gap'))
    # K6
    for k, ph in q('SELECT kind, phrase FROM entity_condition WHERE condition IS NULL'):
        viol('K6', k, 'condition "%s" is no row of tab:kernel-conditions' % ph)
    for k, plug, note in q("SELECT kind, plug, note FROM entity_fixes WHERE by='reading' AND (plug IS NULL OR plug NOT IN (SELECT id FROM plug WHERE kind LIKE 'Reading%'))"):
        viol('K6', k, 'reading %s (%s) is no "Reading supplied" row of tab:plugs' % (plug or '-', note))
    # K7
    for k, eq, cl, para, st, found in q('SELECT kind, equivalence, source_clause, para, source_statement, quote_found FROM entity_equivalence'):
        if not cl:
            viol('K7', k, '"%s": no source clause of the standard (the paper\'s: %s)' % (eq, st or '-'))
        elif not q('SELECT 1 FROM std_clause WHERE name=?', (cl,)).fetchone():
            viol('K7', k, '"%s": [%s] is no clause of N4950' % (eq, cl))
        elif g['std'] and para and g['stdcheck'](g['std'], cl, para):
            viol('K7', k, '"%s": [%s]/%s: %s' % (eq, cl, para, g['stdcheck'](g['std'], cl, para)))
        elif found == 0:
            viol('K7', k, '"%s": the quote is not in [%s]/%s' % (eq, cl, para))
    for k, eq, cl, para in q('SELECT kind, equivalence, source_clause, para FROM entity_equivalence WHERE lean_invariance IS NULL'):
        viol('K7-nolean', k, '"%s" [%s%s]' % (eq, cl or '-', '/' + para if para else ''))
    # K8
    for (u,) in q('SELECT use FROM use_site s WHERE is_call=1 AND NOT EXISTS (SELECT 1 FROM use_support x WHERE x.use=s.use)'):
        viol('K8', u, 'a call with no theorem of the machine of objects')
    for n in g.get('cat_header_missing', []):
        viol('K8', 'lean/Jlt/Objects.lean header', 'lists %s as a theorem; no such declaration' % n)
    for name, f, l in q('''SELECT DISTINCT resolved, file, line FROM paper_lean_ref p JOIN lean_decl d ON d.name = p.resolved
            WHERE d.module = 'Objects' AND d.kind = 'theorem'
            AND NOT EXISTS (SELECT 1 FROM use_support u WHERE u.lean_name = p.resolved) ORDER BY resolved'''):
        viol('K8', '%s:%d' % (f, l), 'the paper cites %s, attached to no use' % name)
    for name, cl, para in q('SELECT lean_name, std_clause, para FROM lean_models WHERE in_header=0'):
        viol('K8', 'lean/Jlt/Objects.lean header', '%s: [%s]/%s is not cited so in the header' % (name.split('Objects.')[-1], cl, para))
    # K9
    g['cat_k9'] = []
    for (k,) in q('SELECT kind FROM entity_kind ORDER BY rowid'):
        have = {c for (c,) in q('''SELECT DISTINCT n.condition FROM entity_form ef JOIN form_needs n ON n.form = ef.form
                WHERE ef.kind = ? AND n.condition IS NOT NULL''', (k,))}
        said = {c for (c,) in q('SELECT condition FROM entity_condition WHERE kind=? AND condition IS NOT NULL', (k,))}
        missing, extra = sorted(have - said), sorted(said - have)
        g['cat_k9'].append((k, missing, extra))
        if missing:
            viol('K9', k, 'needed by its forms, not in its "subject to": %s' % ' '.join(missing))
        if extra:
            viol('K9', k, 'in its "subject to", needed by none of its forms: %s' % ' '.join(extra))


def report(g, out):
    q = g['db'].execute
    out.append('CATALOGUES (catalogue.py): forms of FJlt and kinds of entity')
    out.append('  catalogue TSVs read from: %s' % os.path.relpath(os.path.abspath(g['cat_dir']), os.path.dirname(os.path.abspath(__file__))))
    for t in ('form', 'form_part', 'form_image', 'form_production', 'production_noform', 'form_rule', 'form_lemma', 'form_needs',
              'entity_kind', 'entity_form', 'entity_clause', 'entity_condition', 'entity_fixes', 'entity_result', 'entity_gap',
              'entity_equivalence', 'use_site', 'use_form', 'use_support', 'lean_models', 'catalogue_claim'):
        out.append('  %-20s %4d' % (t, q('SELECT count(*) FROM "%s"' % t).fetchone()[0]))
    out.append('  TSV claims by status: ' + ', '.join('%s %d' % r for r in q('SELECT status, count(*) FROM catalogue_claim GROUP BY status')))
    out.append('')
    out.append('FORMS: form sort arity | typing / value | C3 one / C3 value / C4 (o = own lemma, c = case, * = catch-all) | production | needs')
    ab = {'own lemma': 'o', 'case of a theorem': 'c', 'catch-all': '*', 'whole-program lemma': 'w'}
    for f, srt, ar in q('SELECT form, sort, arity FROM form ORDER BY line').fetchall():
        rules = lambda j: ','.join(sorted({(r or c.split('.')[-1] if c else '-') for r, c in q(
            'SELECT rule, ctor FROM form_rule WHERE form=? AND judgement=?', (f, j))})) or '-'
        lem = '/'.join(ab.get((q('SELECT how FROM form_lemma WHERE form=? AND criterion=?', (f, c)).fetchone() or ['-'])[0], '-')
                       for c in ('C3_one', 'C3_value', 'C4'))
        pr = q('SELECT production FROM form_production WHERE form=?', (f,)).fetchone()
        nd = ' '.join(sorted({(c or (('P%02d' % p) if p else (l or '').split('.')[-1] or n)) for n, c, p, l in q(
            'SELECT need, condition, plug, lean_name FROM form_needs WHERE form=?', (f,))}))
        out.append('  %-8s %-4s %d | %-22s / %-28s | %s | %-16s | %s' % (f, srt, ar, rules('typing')[:22], rules('value')[:28], lem,
                                                                       (pr[0] or '-')[5:] if pr and pr[0] else '-', nd[:90]))
    out.append('')
    out.append('ENTITIES: kind | declares / uses | image | results | conditions (subject to)')
    for (k,) in q('SELECT kind FROM entity_kind ORDER BY rowid').fetchall():
        d = ','.join(f for (f,) in q("SELECT form FROM entity_form WHERE kind=? AND role='declares'", (k,))) or '-'
        u = ','.join(f for (f,) in q("SELECT form FROM entity_form WHERE kind=? AND role='uses'", (k,))) or '-'
        im = ','.join(c or 'none' for (c,) in q('SELECT clause FROM entity_clause WHERE kind=?', (k,)))
        rs = ','.join((s or l.split('.')[-1]) for s, l in q('SELECT statement, lean_name FROM entity_result WHERE kind=?', (k,))) or 'GAP'
        cs = ' '.join(c or '(' + p + ')' for c, p in q('SELECT condition, phrase FROM entity_condition WHERE kind=?', (k,))) or '-'
        out.append('  %-28s | %s / %s | %s | %s | %s' % (k[:28], d, u[:40], im, rs[:70], cs))
    out.append('')
    out.append('K9 per entity: missing (needed by its forms, not said) / extra (said, needed by none)')
    for k, miss, extra in g.get('cat_k9', []):
        out.append('  %-28s missing: %-30s extra: %s' % (k[:28], ' '.join(miss) or '-', ' '.join(extra) or '-'))
    out.append('')
    out.append('USES and the machine of objects: use | theorem | cited in | models')
    for u, ln in q('SELECT use, lean_name FROM use_support ORDER BY use, lean_name').fetchall():
        cited = ','.join('%s:%s' % (t, r) for t, r in q('SELECT tab, row FROM use_support_cited WHERE use=? AND lean_name=?', (u, ln))) or '-'
        mod = ','.join('[%s]/%s' % (c, p) for c, p in q('SELECT std_clause, para FROM lean_models WHERE lean_name=?', (ln,))) or '-'
        out.append('  %-34s %-32s %-28s %s' % (u[:34], ln.replace('Jlt.Featherweight.Objects.', ''), cited, mod))
    out.append('')
