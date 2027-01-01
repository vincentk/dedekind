"""Hand triage of the checks, read at 4da1db1ca (2027-01-01): for each check with violations, the
class of its violations and why.  Classes:
  (i)   a defect of the paper      (ii) a defect of the Lean comments      (iii) a limit of the check
  list  a listing, not a judgement
A check whose items differ in class has ITEMS: (substring of the item, class, note), first match wins.
build.py prints the class beside each count and a TRIAGE section; a check with violations and no
entry here is printed as 'untriaged'.
"""

TRIAGE = {
    '1-tab:lean-stmt': ('(i)', 'cor:decidable (a-rules.tex) cites Posture, Instances and Bound names, and the rows of those modules in tab:lean do not name it'),
    '2': ('(i)', 'a rule of tab:transcription that no figure prints and whose row does not say which printed rule it is'),
    '2-variant': ('list', 'T-ObjUse, E-ObjUse, T-AggUse, T-MemUse: their rows say they are T-Obj, E-Obj, T-Agg, T-Mem at a struct template; '
                          'fig:fjlt-static could name them in its caption as it names D-StructTemplate (a body change, proposed)'),
    '2-caption': ('list', 'rules a caption defines in words; the check accepts them as rules of the figure'),
    '2-ctor': ('(iii)', 'ReqsOK.nil and TyOK.* are auxiliary constructors (an empty requires, well-formed types); '
                        'ReqsOK.nil says "Not in the figures" in its doc'),
    '3': ('(i)', 'a condition of Table 1 with no row of tab:transcription, or a condition row there that is no row of Table 1'),
    '3-multi': ('list', 'C15 is stated by two fields, cond and guarded'),
    '5a': ('(i)', 'the paragraph on T-Use cites temp.deduct.type/4 and expr.prim.req.general/5, which the row of T-Use leaves to the row "deducible type parameters"'),
    '5b': ('(i)', 'a clause cited without a paragraph where elsewhere with one: drift of precision, cosmetic, unchanged since the last run'),
    '5c': ('(i)', 'a clause cited once without a paragraph: weak, cosmetic'),
    '5d': ('(ii)', 'Bound.lean cites [implimits]/2.38, /2.39, the paper /2 only'),
    '5e': ('(i)', 'Table 1 cites temp.dep for C03, its tab:transcription row temp.dep.general/2 (a subclause): cosmetic'),
    'naming': ('(i)', 'labels whose prefix is not the environment: thm:fjlt:member and thm:homomorphism are corollaries now, '
                      'thm:compositional and cor:signature lemmas, cor:stddefined a theorem; cosmetic'),
    'G-orphan': ('(iii)', 'C03 is stated "in the resolved program" (no field), and the Lean name of its tab:transcription row '
                          '(Ordered.tests_ordered) is not linked to the condition by the check; C06 reaches only lem:erasure'),
    'G-orphan-lean': ('(iii)', 'fields used only by Lean theorems that the paper does not cite, or by none: not a defect unless the paper claims them mechanised'),
    'G-support': ('(i)', 'two new arrows: thm:fjlt:member (paper) rests on prop:transcription (argued by the weakest word of its proof, '
                         '"argued" for the claim that no other clause bears), and cor:decidable (mechanised) on thm:fjlt:member (paper); '
                         'the rest (plugs "argued" under rows "paper", Jlt results "mechanised" over paper lemmas) as before'),
    'G-uncited': ('(i)', 'lem:fjlt:primitive is cited by no statement (only by tab:lean), cor:functions by nothing; '
                         'prop:lower is cited in prose (2-fjlt.tex, What the grammar reaches) as a terminal result, which the check cannot tell (iii)'),
    'G-cycle-rows': ('list', 'T-Call and Q-Req refer to each other: a mutual induction'),
    'G-ctor': ('(i)', 'a constructor whose rule no figure prints and no row of tab:transcription defines as a printed rule'),
    'G-ctor-also': ('list', 'Ent.Q_Req names Q-Conv in its doc (with ReqsOK.conv): by design'),
    'G-forms-gap': ('(iii)', 'declarations, types, parameters and the program have no evaluation rule by design; '
                             'rules and clauses of no single form (T-Req, Q-Named, mean:required, mean:rec-named, C20-C22) are listed'),
    'D-noprov': ('(iii)', 'def:transcribe, def:check, def:formvalue are definitions in words that need no citation'),
    'D-unused': ('(iii)', 'definitions that no result or later definition uses by label; several are used from tables and prose '
                          '(def:coherent heads the coherence group of tab:kernel-conditions), which the check does not count'),
    'D-hyp': ('(iii)', 'inherited through the Jlt theorems, which rest on Theorems sn and canonical with the image in System F by (C2), '
                       'an antecedent the check does not follow; cor:fjlt:total and prop:transcription are new members of the same pattern'),
    'D-unanchored': ('(iii)', 'source statements with no antecedent: Lean theorems for any signature (Closure.transcription, formOK_std, ...) '
                              'use no field of Program.admitted, as intended'),
    'G-site': ('list', 'arrows and cells of Figure 1 with no statement: clang, run, assumed'),
    'K0': ('(iii)', 'the catalogue TSV (a snapshot of 12-31) names Criteria.fjlt_sv_admitted, deleted at 5b43c43bd'),
    'K0-moved': ('list', 'TSV claims whose line has moved or whose name was renamed (pbin, ocall, ouse)'),
    'K1-catchall': ('list', 'forms whose (C3, one value) is the catch-all of fjlt_singleValued: their sort has no value (Unit)'),
    'K2': ('(iii)', 'TArgs, EArgs and EntAll are the overbars of the figures and ReqsOK.nil the empty requires: no rule of their own, '
                    'which the check does not know; the paper could say so in the caption of tab:transcription'),
    'K4': ('(i)', 'C03 (qualified name, group "at a form") is needed by no form: no Needs cell of T-Call/T-Use names it, '
                  'and the form call has no Lean hypothesis for it (it is a property of the resolved program)'),
    'K5': ('list', 'the namespace: no form, no result, a reading of the source'),
    'K6': ('(iii)', 'the namespace is a reading of the source with no row of tab:plugs: hand data says so'),
    'K7': ('list', 'equivalences that are the paper\'s own (coherence, replacement), with no clause of the standard'),
    'K7-nolean': ('list', 'equivalences with no Lean invariance'),
    'K9': ('(iii)', 'the "subject to" column of the entity catalogue (hand data, 12-31) is narrower than the union over the forms; '
                    'the generated entities.tex uses the union'),
    'P-through': ('list', 'FJlt relations to a clause with no path through Jlt: the grammar (it leaves out what breaks a clause), '
                          'the Lean theorems Posture.rule1a_*, the linter rows, and two sentences (2-fjlt.tex:337, a-fjlt.tex:141); soft'),
    'P-jlt-gap': ('list', 'clauses and rows of tab:posture-excludes with no Jlt statement at the clause itself; soft'),
    'P-lint': ('list', 'rows 7 and 8 of tab:posture-excludes (two overloads by mode, 2b) have no row name in the linter, '
                       'which reports 2b by its own findings; soft'),
}
