import Jlt.OneType
import Jlt.Agreement
import Jlt.Typing
import Jlt.Bound

/-!
# What the better-function row and the rows of one result type give

`Program.admitted` (`Jlt.Instances`) holds every condition of Table
`tab:kernel-conditions`; the struct-template row is no field of it but a
theorem (`Program.admitted.written_applied`, in `Jlt.Instances`).  This module
proves what two of its rows give:

* the better-function row (`oneBest`): at each call typed under no
  constraint there is exactly one best viable candidate, and its body gives
  the value the rules derive (`best_call`); a pairwise ranking is weaker than
  a best one (`cycle_ambiguous`);
* the rows of one result type (`oneType`, `oneReq`): in an admitted program
  an expression has at most one type, under the constraints of a template
  and under none (`Program.admitted.typed_unique`);
* the rows of clause 2b on values (`coherent`, `coherentSq`): two
  definitions of a name whose parameter types are the same, or differ by an
  atom against another integral atom that its arguments convert to (a literal
  of type `int`, or a value where the conversion does not narrow), give the
  same value, converted, at the values both represent
  (`Program.admitted.clause2b`); two with different parameter types are never
  taken at one call (`Picks.same_tys`).
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## The better-function row

`IsBest`, `Viable`, `Ranking` and `OneBest` are in `Jlt.Instances`. -/

/-- Ambiguous: some element, and none better than every other one. -/
def IsAmbiguous {α : Type} (C : α → Prop) (r : α → α → Prop) : Prop :=
  (∃ c, C c) ∧ ∀ c, C c → ¬ ∀ c', C c' → c' ≠ c → r c c'

theorem isBest_unique {α : Type} {C : α → Prop} {r : α → α → Prop}
    (asymm : ∀ {a b}, r a b → ¬ r b a) {a b : α} (ha : IsBest C r a) (hb : IsBest C r b) :
    a = b :=
  Classical.byContradiction fun hne => asymm (hb.2 a ha.1 hne) (ha.2 b hb.1 (Ne.symm hne))

theorem isAmbiguous_iff {α : Type} {C : α → Prop} {r : α → α → Prop} :
    IsAmbiguous C r ↔ (∃ c, C c) ∧ ¬ ∃ c, IsBest C r c :=
  ⟨fun ⟨hne, h⟩ => ⟨hne, fun ⟨c, hc, hb⟩ => h c hc hb⟩,
   fun ⟨hne, h⟩ => ⟨hne, fun c hc hb => h ⟨c, hc, hb⟩⟩⟩

/-- The parameters and body of a candidate: of a function its own, of a
template its instance at `σ̄`.  Meaningful at a viable candidate only. -/
def candBody : Cand S → List (Param S) × Body S
  | (.func (some h) _ _ ps B, σs) =>
    (ps.map (Param.subst (TSubst.mk h.params σs)), B.subst (TSubst.mk h.params σs))
  | (.func none _ _ ps B, _) => (ps, B)
  | _ => ([], .ret (.var ""))

def Ranking.Ambiguous {P : List (Decl S)} (R : Ranking P) (f : Name) (ts : List (Ty S)) : Prop :=
  IsAmbiguous (Viable P f ts) (R.better f ts)

theorem Ranking.best_unique {P : List (Decl S)} (R : Ranking P) {f : Name} {ts : List (Ty S)}
    {a b : Cand S} (ha : R.Best f ts a) (hb : R.Best f ts b) : a = b :=
  isBest_unique R.asymm ha hb

theorem Ranking.ambiguous_iff {P : List (Decl S)} (R : Ranking P) {f : Name} {ts : List (Ty S)} :
    R.Ambiguous f ts ↔ (∃ c, Viable P f ts c) ∧ ¬ ∃ c, R.Best f ts c :=
  isAmbiguous_iff

theorem OneBest.not_ambiguous {P : List (Decl S)} {R : Ranking P} (h : OneBest R) (f : Name)
    (ts : List (Ty S)) : ¬ R.Ambiguous f ts := fun ha =>
  (R.ambiguous_iff.1 ha).2 (h f ts (R.ambiguous_iff.1 ha).1)

/-- **Pairwise is weaker than best.**  Three candidates ranked in a cycle are
pairwise ranked, by an asymmetric relation, and yet ambiguous: of two
definitions one is the better, but none is better than all others.  Without
transitivity, the row's pairwise wording is weaker than the standard's. -/
theorem cycle_ambiguous :
    let r : Fin 3 → Fin 3 → Prop := fun a b => b = a + 1
    (∀ a b, r a b → ¬ r b a) ∧ (∀ a b, a ≠ b → r a b ∨ r b a) ∧ IsAmbiguous (fun _ => True) r := by
  intro r
  refine ⟨by decide, by decide, ⟨⟨0, trivial⟩, ?_⟩⟩
  unfold r
  decide

/-! ## One type in an admitted program -/

namespace Program.admitted

variable {p : Program S} {R : Ranking p.decls}

/-- The declarations of an admitted program are each ok in some
declarations. -/
theorem wf (H : p.admitted R) : WF p.decls :=
  wf_decls _ [] (items_decls p.items [] H.ok)

/-- **One type** (Lemma `lem:erasure`, `typed_unique'`): in the body of a
template, under its constraints, and under no constraint, an expression has
at most one type. -/
theorem typed_unique (H : p.admitted R) {d : Decl S} (hd : d ∈ p.decls) {h : Header S}
    (hh : d.header = some h) {Γ : Ctx S} (e : Expr S) {τ τ' : Ty S}
    (h1 : Typed p.decls h.reqs Γ e τ) (h2 : Typed p.decls h.reqs Γ e τ') : τ = τ' := by
  have hsh : ∀ Q ∈ h.reqs, Q.Shaped := by
    cases d with
    | concept => simp [Decl.header] at hh
    | func h0 τ0 f0 ps0 B0 =>
      cases h0 with
      | none => simp [Decl.header] at hh
      | some h0 =>
        simp only [Decl.header, Option.some.injEq] at hh; subst hh
        obtain ⟨_, hQ, _⟩ := wf_template H.wf hd
        exact fun Q hq => (hQ Q hq).shaped
    | struct h0 O0 fs0 c0 =>
      cases h0 with
      | none => simp [Decl.header] at hh
      | some h0 =>
        simp only [Decl.header, Option.some.injEq] at hh; subst hh
        obtain ⟨_, hQ, _⟩ := wf_struct_t H.wf hd
        exact fun Q hq => (hQ Q hq).shaped
  exact typed_unique' H.unique H.oneType (shaped_of_wf H.wf hsh) (H.oneReq d hd h hh) e h1 h2

theorem typed_unique_nil (H : p.admitted R) {Γ : Ctx S} (e : Expr S) {τ τ' : Ty S}
    (h1 : Typed p.decls [] Γ e τ) (h2 : Typed p.decls [] Γ e τ') : τ = τ' :=
  typed_unique' H.unique H.oneType shaped_nil oneReq_nil e h1 h2

end Program.admitted

/-! ## The better function gives the value of the rules -/

/-- A viable candidate is one the rules can pick (`Picks`), at its body. -/
theorem Viable.picks {P : List (Decl S)} {f : Name} {ts : List (Ty S)} {c : Cand S}
    (h : Viable P f ts c) : Picks P f ts (candBody c).1 (candBody c).2 := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, hl, _, hts⟩⟩ := h
  · exact .inl ⟨τ, hm, hts⟩
  · refine .inr ⟨hd, τ, ps, B, σs, τ.subst (TSubst.mk hd.params σs), hm, ?_, hts⟩
    simp [Decl.inst, hl, Decl.subst, candBody]

/-- A call typed under no constraint has a viable candidate (T-Call, T-Use). -/
theorem viable_of_typed {P : List (Decl S)} {Γ : Ctx S} {f : Name} {ts : List (Ty S)}
    {es : List (Expr S)} {τ : Ty S} (h : Typed P [] Γ (.call f ts es) τ) :
    ∃ c, Viable P f ts c := by
  cases h with
  | T_Call hm hts _ => exact ⟨(_, []), hm, .inl ⟨_, _, _, rfl, rfl, hts⟩⟩
  | @T_Use _ _ _ _ _ _ αs Qs ps _ σs hm hl hQ hts _ _ =>
    refine ⟨(_, σs), hm, .inr ⟨⟨αs, Qs⟩, _, ps, _, rfl, hl, hQ, ?_⟩⟩
    rw [hts, List.map_map]; rfl
  | T_Req hn => exact (names_nil' hn).elim
  | T_Conv hn => exact (names_nil' hn).elim

/-- **Evaluation by the best function is evaluation by the rules.**  Let
`f(ē)` annotated `ts` be a call typed under no constraint in an admitted
program, whose arguments have values `v̄` of the types `ts`, and let the rules
(E-Call or E-Use) derive `v` for it, by any definition they pick.

(a) There is exactly one best viable candidate: `oneBest` and the asymmetry
of the ranking (and the typing, for a viable candidate).

(b) Its body at `v̄` evaluates to `v`: it is viable, so it is a function or
an instance whose constraints hold, which has a value by `functions_total` or
`templates_total`; and `coherent` makes
that value the one the rules derive. -/
theorem best_call {p : Program S} {R : Ranking p.decls} (H : p.admitted R) {Γ : Ctx S} {f : Name}
    {ts : List (Ty S)} {es : List (Expr S)} {τ : Ty S} (ht : Typed p.decls [] Γ (.call f ts es) τ)
    {vs : List (Value S)} (hV : VTys p.decls vs ts) {ps₁ : List (Param S)} {B₁ : Body S}
    {v : Value S} (hP : Picks p.decls f ts ps₁ B₁) (hv : EBody p.decls (bindParams ps₁ vs) B₁ v) :
    ∃ c, R.Best f ts c ∧ (∀ c', R.Best f ts c' → c' = c) ∧
      EBody p.decls (bindParams (candBody c).1 vs) (candBody c).2 v := by
  obtain ⟨c, hc⟩ := H.oneBest f ts (viable_of_typed ht)
  refine ⟨c, hc, fun c' hc' => R.best_unique hc' hc, ?_⟩
  -- the best candidate has a value
  have hw : ∃ w, EBody p.decls (bindParams (candBody c).1 vs) (candBody c).2 w := by
    obtain ⟨d, σs⟩ := c
    obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, hl, hQ, hts⟩⟩ := hc.1
    · subst hts
      obtain ⟨w, hw, _⟩ := functions_total p H hm vs hV
      exact ⟨w, hw⟩
    · subst hts
      obtain ⟨w, hw, _⟩ := templates_total p H hm hl hQ vs hV
      exact ⟨w, hw⟩
  obtain ⟨w, hw⟩ := hw
  by_cases heq : candBody c = (ps₁, B₁)
  · rw [heq]; exact hv
  · have := H.coherent hc.1.picks hP heq hV hw hv
    subst this; exact hw

/-! ## Clause 2b at a converted argument -/

/-- The converted arguments are of the parameter types of the definition
converted to. -/
theorem SqRel.vtys {Pf : List (Decl S)} {θ₁ θ₂ : TSubst S} :
    ∀ {ps qs : List (Param S)} {vs : List (Value S)}, SqRel θ₁ θ₂ ps qs →
      VTys Pf vs (instTys θ₁ ps) → VTys Pf (convs vs (instTys θ₂ qs)) (instTys θ₂ qs)
  | _, _, _, .nil, .nil => .nil
  | p :: _, q :: _, v :: _, .cons h hs, .cons hv hvs => by
    refine .cons ?_ (hs.vtys hvs)
    change VTy Pf (v.conv (q.ty.subst θ₂)) (q.ty.subst θ₂)
    change VTy Pf v (p.ty.subst θ₁) at hv
    rcases h with h | ⟨a, b, ha, hb, hc⟩
    · rw [← h, Value.conv_vty hv]; exact hv
    · rw [ha] at hv
      have hq : q.ty.subst θ₂ = .atom b := by rw [hb]; rfl
      rw [hq]
      obtain ⟨c, rfl, hc'⟩ := vty_atom hv
      exact .atom (S.cast_ok _ _ (by
        rw [hc']; exact S.castable_integral _ _ hc.integral.1 hc.integral.2))

/-- A definition is one the rules can pick at its own parameter types. -/
theorem Defines.picks {P : List (Decl S)} {f : Name} {θ : TSubst S} {ps : List (Param S)}
    {τ : Ty S} {B : Body S} :
    Defines P f θ ps τ B → Picks P f (instTys θ ps) (ps.map (Param.subst θ)) B := by
  rintro (⟨hm, rfl⟩ | ⟨αs, Qs, τ₀, B₀, σs, hm, hl, rfl, -, rfl⟩)
  · exact .inl ⟨τ, by rw [Param.subst_nil_map]; exact hm, by simp [Param.subst, Function.comp_def]⟩
  · exact .inr ⟨⟨αs, Qs⟩, τ₀, ps, B₀, σs, τ₀.subst (TSubst.mk αs σs), hm,
      by simp [Decl.inst, hl, Decl.subst], by simp [Param.subst, Function.comp_def]⟩

theorem bindParams_subst (θ : TSubst S) (ps : List (Param S)) (vs : List (Value S)) :
    bindParams (ps.map (Param.subst θ)) vs = bindParams ps vs := by
  simp [bindParams, Param.subst, Function.comp_def]

/-- Values of the types `ts`, converted to them, are themselves. -/
theorem convs_self {Pf : List (Decl S)} :
    ∀ {vs : List (Value S)} {ts : List (Ty S)}, VTys Pf vs ts → convs vs ts = vs
  | _, _, .nil => rfl
  | _, _, .cons hv hvs => by
    simp only [convs, List.zipWith, Value.conv_vty hv, List.cons.injEq, true_and]
    exact convs_self hvs

/-- Two definitions the rules can pick at one call have the same parameter
types: definitions with different parameter types are never both taken at
exact argument types, so only `coherentSq` compares them. -/
theorem Picks.same_tys {P : List (Decl S)} {f : Name} {ts : List (Ty S)}
    {ps₁ ps₂ : List (Param S)} {B₁ B₂ : Body S} :
    Picks P f ts ps₁ B₁ → Picks P f ts ps₂ B₂ → ps₁.map Param.ty = ps₂.map Param.ty := by
  have h : ∀ {ps B}, Picks P f ts ps B → ts = ps.map Param.ty := fun
    | .inl ⟨_, _, h⟩ => h
    | .inr ⟨_, _, _, _, _, _, _, _, h⟩ => h
  exact fun h1 h2 => (h h1).symm.trans (h h2)

namespace Program.admitted

variable {p : Program S} {R : Ranking p.decls}

/-- **Clause 2b**, "At a use where two definitions of a name both apply, they
give the same result."  In an admitted program, where two definitions of a
name differ, and their parameter types are, position by position, the same,
or an atom in the first whose argument converts to another integral atom in
the second (`Param.ConvTo`), then at any
values `vs` of the first's parameter types that the second's represent: at
the same parameter types both give the same value (by `coherent`), and
otherwise the result type of the first converts injectively to that of the
second, and the second at the converted arguments gives the value of the
first, converted (by `coherentSq`); whether or not their constraints hold
there.  So the two definitions that apply at a call with a literal, or a
value, converted give one result up to the conversion. -/
theorem clause2b (H : p.admitted R) {f : Name} {θ₁ θ₂ : TSubst S} {ps₁ ps₂ : List (Param S)}
    {τ₁ τ₂ : Ty S} {B₁ B₂ : Body S} {vs : List (Value S)} {v₁ v₂ : Value S}
    (h1 : Defines p.decls f θ₁ ps₁ τ₁ B₁) (h2 : Defines p.decls f θ₂ ps₂ τ₂ B₂)
    (hr : SqRel θ₁ θ₂ ps₁ ps₂)
    (hne : (ps₁.map (Param.subst θ₁), B₁) ≠ (ps₂.map (Param.subst θ₂), B₂))
    (hvs : VTys p.decls vs (instTys θ₁ ps₁)) (hrep : Value.Reps vs (instTys θ₂ ps₂))
    (hb1 : EBody p.decls (bindParams ps₁ vs) B₁ v₁)
    (hb2 : EBody p.decls (bindParams ps₂ (convs vs (instTys θ₂ ps₂))) B₂ v₂) :
    (instTys θ₁ ps₁ = instTys θ₂ ps₂ ∧ v₂ = v₁) ∨ (ResConv τ₁ τ₂ ∧ v₂ = v₁.conv τ₂) := by
  by_cases ht : instTys θ₁ ps₁ = instTys θ₂ ps₂
  · refine .inl ⟨ht, ?_⟩
    rw [← ht, convs_self hvs] at hb2
    have hp2 := h2.picks
    rw [← ht] at hp2
    exact (H.coherent h1.picks hp2 hne hvs (by rwa [bindParams_subst])
      (by rwa [bindParams_subst])).symm
  · obtain ⟨hτ, hsq⟩ := H.coherentSq h1 h2 hr ht
    exact .inr ⟨hτ, hsq hvs hrep hb1 hb2⟩

end Program.admitted

end Jlt.Featherweight
