import Jlt.Defined

/-!
# FJlt is in Jlt: the corollaries from the generic inductions

The end statements of Corollary (FJlt is in Jlt) of the paper
(`thm:fjlt:member`), each from the per-form lemmas of `Jlt.Criteria` and
`Jlt.Defined` and the inductions of `Jlt.Closure` alone: the totality of the
declarations that each asks (`Hyp`) is that of `Defined.program_hyp_closure`
(Theorem `closure` on the sequence of declarations), not that of
`decls_total3`.  An admitted program of FJlt has one value at each term
(`fjlt_one_value`), agrees with its image (`fjlt_agreement`,
`fjlt_agreement_eq`, `fjlt_tests_agreement`), and its functions and templates
are total (`fjlt_functions_total`, `fjlt_templates_total`).  The direct
proofs, by induction on the derivation, are `Instances.functions_total`,
`Instances.templates_total` and the theorems of `Jlt.Agreement`.
-/

set_option autoImplicit false

namespace Jlt.Member

open Jlt.Featherweight Jlt.Closure Jlt.Criteria Jlt.Defined

variable {S : Atoms}

/-- **One value** (Theorem `thm:jlt:onevalue` at FJlt): a term of an
admitted program has at most one value where the constraints of the records
in scope hold, by Theorem `singleValued_all`, with the declarations total by
`program_hyp_closure`. -/
theorem fjlt_one_value (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {s : FSort S} (hs : ∀ d, d ∈ s.decls → d ∈ p.decls) (t : Term (fsig S) s) (E : FEnv S)
    (hR : ∀ Q a, (Q, a) ∈ s.recs → Sem p.decls (Q.subst E.1)) :
    ∀ v v', (fsrc p.decls).eval t E v → (fsrc p.decls).eval t E v' → v = v' :=
  have H := program_hyp_closure p had
  fjlt_sv_all t E ⟨⟨hs, H.uniq, H.coh, H.wf, fun d h => H.total d (hs d h)⟩, hR⟩

section Agree
variable (T : Target S)

/-- **Agreement** (Theorem `thm:jlt:sufficient` at FJlt): the statement of
`Agreement.agreement`, by Theorem `adequacy`, with the declarations total by
`program_hyp_closure`. -/
theorem fjlt_agreement (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr p.decls [] Γ e τ t)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) {v : Value S}
    (hv : Eval p.decls η e v) : T.ev (envImg η ++ genv tds) t (vimg v) := by
  have H := program_hyp_closure p had
  have hGA := (ga_criteria T had.unique had.coherent H.wf H.total hD (fun _ h => h)
    (items_decls p.items [] had.ok) had.cond).1
  exact agreement_at T H hGA h hA hg hv

/-- The statement of `Agreement.agreement_eq`: a typed expression has
an image, one value, and its image that value alone, with its value from
Theorem `defined_all` (`Defined.typed_value_closed`). -/
theorem fjlt_agreement_eq (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (h : Typed p.decls [] Γ e τ)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) :
    (∃ t, Tr p.decls [] Γ e τ t) ∧
    ∃ v, Eval p.decls η e v ∧ (∀ v', Eval p.decls η e v' → v' = v) ∧
      ∀ t, Tr p.decls [] Γ e τ t → ∀ w, T.ev (envImg η ++ genv tds) t w ↔ w = vimg v := by
  obtain ⟨v, hv, _, hu, _⟩ := typed_value_closed p had (fun _ h => h) h hg [] η
    (by rw [substC_nil]; exact hA) (gok3_nil _ _ _)
  rw [Expr.subst_nil] at hv hu
  refine ⟨Typed.tr (DR := []) (fun _ h => by cases h) h, v, hv, hu, fun t ht w => ⟨fun hw => ?_, ?_⟩⟩
  · exact T.det hw (fjlt_agreement T p had hD ht hA hg hv)
  · rintro rfl; exact fjlt_agreement T p had hD ht hA hg hv

/-- The tests of the items after the declarations `pre` agree: the
recursion of `Agreement.items_agree`, with the declarations before a
test total by `decls_hyp_closure`. -/
theorem items_agree_closure : ∀ (is : List (Item S)) (pre : List (Decl S)) (tds : List (Tm S)),
    DTrs pre tds → ItemsOK pre is → DeclsOK [] pre → (∀ d ∈ pre ++ Item.decls is, d.Cond) →
    (∀ t ∈ Item.tests is, t.Guarded []) → Unique3 (pre ++ Item.decls is) →
    Coherent (pre ++ Item.decls is) → ItemsWith (TestAgrees T) pre tds is
  | [], _, _, _, _, _, _, _, _, _ => trivial
  | .decl d :: is, pre, tds, hD, hok, hpre, hc, hg, hU, hC => by
    refine ⟨DTr.ex hok.1, fun td htd => ?_⟩
    exact items_agree_closure is (pre ++ [d]) (tds ++ [td]) (.snoc hD htd) hok.2
      (declsOK_append [] pre d hpre (by simpa using hok.1)) (by simpa [Item.decls] using hc)
      (by simpa [Item.tests] using hg) (by simpa [Item.decls] using hU)
      (hC.mono (fun x h => by simpa [Item.decls] using h))
  | .test t :: is, pre, tds, hD, hok, hpre, hc, hg, hU, hC => by
    simp only [Item.decls, Item.tests] at hc hg hU hC
    have hsub : ∀ d, d ∈ pre → d ∈ pre ++ Item.decls is := fun d h => List.mem_append_left _ h
    have hcp : ∀ d ∈ pre, d.Cond := fun d h => hc d (List.mem_append_left _ h)
    have H := decls_hyp_closure pre (hU.mono hsub) (hC.mono hsub) hpre hcp
    obtain ⟨hGA, hvals⟩ := ga_criteria T H.uniq H.coh H.wf H.total hD (fun _ h => h) hpre hcp
    have hgt : t.Guarded [] := hg t (List.mem_cons_self ..)
    refine ⟨⟨Typed.tr (DR := []) (fun _ h => by cases h) hok.1, fun c hv tt htr => ?_⟩,
      items_agree_closure is pre tds hD hok.2 hpre hc (fun t' h => hg t' (List.mem_cons_of_mem _ h))
        hU hC⟩
    have hev : T.ev (genv tds) tt (vimg (.atom c)) := by
      have := agreement_at T H hGA htr (agree_nil _ _) hgt hv
      simpa [envImg] using this
    exact ⟨fun w => ⟨fun hw => T.det hw hev, fun e => e ▸ hev⟩,
      letChain_ev T tds 0 [] _ _ hvals hev⟩

/-- **Every test agrees with its image** (Theorem `thm:jlt:sufficient` at the
tests of FJlt): the statement of `Agreement.tests_agreement`, with
the declarations before each test total by `decls_hyp_closure`. -/
theorem fjlt_tests_agreement (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ItemsWith (TestAgrees T) [] [] p.items :=
  items_agree_closure T p.items [] [] .nil had.ok trivial (by simpa [Program.decls] using had.cond)
    had.guarded (by simpa [Program.decls] using had.unique)
    (Coherent.mono (fun x h => by simpa [Program.decls] using h) had.coherent)

end Agree

/-- **Total functions** (Theorem `thm:fjlt:functions`, Corollary
`cor:jlt:total` at FJlt): the statement of `Instances.functions_total`, with
the declarations total by `program_hyp_closure`. -/
theorem fjlt_functions_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hd : Decl.func none τ f ps B ∈ p.decls) (vs : List (Value S))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs) B v' → v' = v :=
  (program_hyp_closure p had).total _ hd vs hvs

/-- **Total templates** (Theorem `thm:fjlt:templates` at FJlt): the statement
of `Instances.templates_total`, with the declarations total, and the
constraints of the instance holding by their meaning, by
`program_hyp_closure`. -/
theorem fjlt_templates_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {h : Header S} {τ : Ty S} {f : Name} {ps : List (Param S)}
    {B : Body S} (hd : Decl.func (some h) τ f ps B ∈ p.decls) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (vs : List (Value S))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v ∧ VTy p.decls v (τ.subst (TSubst.mk h.params σs)) ∧
      ∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v' → v' = v := by
  have H := program_hyp_closure p had
  obtain ⟨_, hQw, _, _⟩ := wf_template H.wf hd
  have hsem := sem_entall H (Δ := []) (θ := []) (fun _ h => nomatch h) (fun _ h => nomatch h) hQ
    (shaped_map _ hQw)
  exact H.total _ hd σs hlen
    (fun Q hQm => by
      have := hsem _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_nil] at this) vs hvs

end Jlt.Member
