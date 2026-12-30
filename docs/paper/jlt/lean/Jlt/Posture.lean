import Jlt.Objects

/-!
# An admitted program of FJlt keeps the three rules

The five clauses of the three rules of the posture (`sections/2-posture.tex`),
each read off what the other modules prove of an admitted program, under the
hypotheses its main theorems carry: `Unique3` (no struct and no concept
declared twice) and `Coherent` (clause 2b).

* 1a, `rule1a_function`, `rule1a_template`: a call at given argument values
  has one value, the same for every caller.
* 1b, `rule1b`, `rule1b_eval`, `rule1b_early`: in the machine of
  `Jlt.Objects`, a run leaves every object of the caller as it was.
* 2a, `rule2a_un`, `rule2a_bin`, `rule2a_instance`: an operator is typed at
  atoms or as the constraints name it; an instance is typed.  This is the
  typing judgement itself, not a theorem about it.
* 2b, `rule2b_listings`: the hypothesis `Coherent`, proved of the listings.
* 3, `rule3_function`, `rule3_template`, `rule3_loop`: every call ends, and a
  loop runs exactly as many steps as its bound had on entry.

Each is a thin corollary; where a clause is a hypothesis or a definition the
doc comment says so.
-/

set_option autoImplicit false

namespace Jlt.Featherweight.Posture

open Jlt.Featherweight

variable {S : Atoms}

/-! ## Rule 1a -/

/-- At a call whose arguments have exactly the values `vs`, a definition that
applies and has exactly one value `v` there gives the call that value and no
other: another definition that applies agrees with it by clause 2b. -/
theorem call_value {P : List (Decl S)} (hC : Coherent P) {f : Name} {ts : List (Ty S)}
    {ps : List (Param S)} {B : Body S} {vs : List (Value S)} {v : Value S}
    (hpick : Picks P f ts ps B) (hvs : VTys P vs ts) (hb : EBody P (bindParams ps vs) B v)
    (hu : ∀ v', EBody P (bindParams ps vs) B v' → v' = v)
    {η : Env S} {es : List (Expr S)} (hes : EArgs P η es vs)
    (hesu : ∀ vs', EArgs P η es vs' → vs' = vs) :
    ∀ w, Eval P η (.call f ts es) w ↔ w = v := by
  intro w
  constructor
  · intro h
    have key : ∀ ps' B' vs', Picks P f ts ps' B' → EArgs P η es vs' →
        EBody P (bindParams ps' vs') B' w → w = v := by
      intro ps' B' vs' hp ha hb'
      obtain rfl := hesu _ ha
      by_cases e : (ps', B') = (ps, B)
      · injection e with e1 e2; subst e1 e2; exact hu _ hb'
      · exact (hC hpick hp (Ne.symm e) hvs hb hb').symm
    cases h with
    | E_Call hm hts ha hb' => exact key _ _ _ (.inl ⟨_, hm, hts⟩) ha hb'
    | E_Use hm hi hts ha hb' => exact key _ _ _ (.inr ⟨_, _, _, _, _, _, hm, hi, hts⟩) ha hb'
  · intro h
    subst h
    rcases hpick with ⟨_, hm, hts⟩ | ⟨_, _, _, _, _, _, hm, hi, hts⟩
    · exact .E_Call hm hts hes hb
    · exact .E_Use hm hi hts hes hb

/-- **Clause 1a**, "Equal arguments give equal results", for a function.

Let `f` be a function of an admitted program.  At any values `vs` of the types
of its parameters there is one value `v`, of the type `f` returns, such that
every call of `f`, in any environment `η` of the caller and with any argument
expressions `es` whose values are exactly `vs`, has the value `v` and no
other.  So the value of a call depends on the values of its arguments only,
not on the caller's environment beyond them, nor on which definition of `f`
the dynamic rules take (by `Coherent`, clause 2b; a call annotated with the
parameter types of `f` may also reach the instance of a template, as in
`listing4_both`).  That each argument has exactly one value is a hypothesis
here (`hesu`); for a typed argument the totality theorems give it. -/
theorem rule1a_function (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hd : Decl.func none τ f ps B ∈ p.decls) (vs : List (Value S))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, VTy p.decls v τ ∧
      ∀ (η : Env S) (es : List (Expr S)), EArgs p.decls η es vs →
        (∀ vs', EArgs p.decls η es vs' → vs' = vs) →
        ∀ w, Eval p.decls η (.call f (ps.map Param.ty) es) w ↔ w = v := by
  obtain ⟨v, hb, hvt, hu⟩ := functions_total p had hU hC hd vs hvs
  exact ⟨v, hvt, fun η es hes hesu =>
    call_value hC (.inl ⟨τ, hd, rfl⟩) hvs hb hu hes hesu⟩

/-- The instance of a template, as `Decl.inst` gives it. -/
theorem inst_eq {h : Header S} {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    {σs : List (Ty S)} (hlen : σs.length = h.params.length) :
    (Decl.func (some h) τ f ps B).inst σs =
      some (.func none (τ.subst (TSubst.mk h.params σs)) f
        (ps.map (Param.subst (TSubst.mk h.params σs))) (B.subst (TSubst.mk h.params σs))) := by
  simp [Decl.inst, hlen, Decl.subst]

/-- **Clause 1a** for a template, at types `σ̄` whose constraints are
entailed: as `rule1a_function`, for the call annotated with the parameter
types of the instance at `σ̄`. -/
theorem rule1a_template (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {h : Header S} {τ : Ty S} {f : Name} {ps : List (Param S)}
    {B : Body S} (hd : Decl.func (some h) τ f ps B ∈ p.decls) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (vs : List (Value S))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, VTy p.decls v (τ.subst (TSubst.mk h.params σs)) ∧
      ∀ (η : Env S) (es : List (Expr S)), EArgs p.decls η es vs →
        (∀ vs', EArgs p.decls η es vs' → vs' = vs) →
        ∀ w, Eval p.decls η
          (.call f ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty) es) w ↔ w = v := by
  obtain ⟨v, hb, hvt, hu⟩ := templates_total p had hU hC hd hlen hQ vs hvs
  exact ⟨v, hvt, fun η es hes hesu =>
    call_value hC (.inr ⟨h, τ, ps, B, σs, _, hd, inst_eq hlen, rfl⟩) hvs hb hu hes hesu⟩

/-! ## Rule 1b -/

/-- **Clause 1b**, "A call changes nothing that outlives it", in the machine
of `Jlt.Objects`.

Every run of an expression, a call in particular, from a store `σ`, at every
choice the standard leaves open (`Choice`), ends in a store whose first
`σ.length` cells, the objects that existed before the call, are those of `σ`
exactly (`run_prefix`).  Cells above them are objects the call obtained
itself, a parameter or a temporary whose lifetime the choice ends only at the
end of the full-expression; the caller names none of them.  This holds of
every run of the machine, admitted or not: the machine writes only an object
that the call obtained (the condition `cb ≤ a` of an assignment), and
`rule1b_eval` says that for an admitted program these runs are the
evaluations of the dynamic rules. -/
theorem rule1b {C : Objects.Choice S} {lt : S.V → S.V → Bool} {P : List (Decl S)}
    {ρ : Objects.Frame} {cb : Nat} {σ σ' : Objects.Store S} {e : Expr S} {v : Value S}
    (h : Objects.Run C lt P ρ cb σ e v σ') : σ'.take σ.length = σ :=
  Objects.take_of_prefix (Objects.run_prefix h)

/-- **Clause 1b**, with the dynamic rules: in an admitted program, from any
frame and store that hold the caller's environment, an expression has a value
by `Eval` exactly when the machine runs it to that value and leaves the
caller's objects as they were (`Objects.run_iff`, `rule1b`). -/
theorem rule1b_eval (C : Objects.Choice S) {lt : S.V → S.V → Bool} {p : Program S}
    (had : p.admitted) (hlt : Objects.Counter S lt) {ρ : Objects.Frame} {cb : Nat}
    {σ : Objects.Store S} {η : Env S} (hh : Objects.Holds ρ σ η)
    (hl : Objects.Live ρ σ.length) (e : Expr S) (v : Value S) :
    Eval p.decls η e v ↔
      ∃ σ', Objects.Run C lt p.decls ρ cb σ e v σ' ∧ σ'.take σ.length = σ := by
  rw [Objects.run_iff C (Objects.admitted_conds had) hlt hh hl e v]
  exact ⟨fun ⟨σ', r⟩ => ⟨σ', r, rule1b r⟩, fun ⟨σ', r, _⟩ => ⟨σ', r⟩⟩

/-- **Clause 1b** at the earliest choices of lifetime (a parameter and a
temporary released at the return): the store after the run is the store
before it (`Objects.Machine.run_store`). -/
theorem rule1b_early {C : Objects.Choice S} {lt : S.V → S.V → Bool} {P : List (Decl S)}
    (hp : C.parLate = false) (ht : C.tmpLate = false) {ρ : Objects.Frame} {cb : Nat}
    {σ σ' : Objects.Store S} {e : Expr S} {v : Value S}
    (h : Objects.Run C lt P ρ cb σ e v σ') : σ' = σ :=
  Objects.Machine.run_store hp ht h

/-! ## Rule 2a -/

/-- **Clause 2a**, "A template's body uses a type parameter, and a value of
that type, only in the ways its constraints name, and to pass the value on,
copy or move it and return it, where the copy or the moved value equals the
value it was made from", for a unary operator.

This is the typing judgement itself, read by inversion: `⊖ e` is typed
either by T-Un, at atoms, or by T-Req, as an instance of a required
expression that the constraints `Δ` name.  No rule types an operator at a
type parameter.  The rest of the clause is not a theorem here: the rules pass
a value on and return it as a value, and have no copy or move that could
differ from it. -/
theorem rule2a_un {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} {u : S.USym}
    {e : Expr S} {τ : Ty S} (h : Typed P Δ Γ (.un u e) τ) :
    (∃ b₁ b, S.unTy u b₁ = some b ∧ τ = .atom b ∧ Typed P Δ Γ e (.atom b₁)) ∨
    (∃ (ps : List (Param S)) (rs : List (Req S)) (r : Expr S) (es : List (Expr S)),
      Names P Δ (.requires ps rs) ∧ (⟨r, .sameAs, τ⟩ : Req S) ∈ rs ∧
      Expr.un u e = r.substVars ((ps.map Param.name).zip es)) := by
  cases h with
  | T_Un hu he => exact .inl ⟨_, _, hu, rfl, he⟩
  | T_Req hn hr _ he => exact .inr ⟨_, _, _, _, hn, hr, he⟩
  | T_Conv _ _ _ he => cases he

/-- **Clause 2a** for a binary operator: `e₁ ⊕ e₂` is typed by T-Op, at
atoms, or by T-Req, as a required expression the constraints name.  As
`rule2a_un`, this is the typing judgement itself. -/
theorem rule2a_bin {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} {o : S.BSym}
    {e₁ e₂ : Expr S} {τ : Ty S} (h : Typed P Δ Γ (.bin o e₁ e₂) τ) :
    (∃ b₁ b₂ b, S.binTy o b₁ b₂ = some b ∧ τ = .atom b ∧ Typed P Δ Γ e₁ (.atom b₁) ∧
      Typed P Δ Γ e₂ (.atom b₂)) ∨
    (∃ (ps : List (Param S)) (rs : List (Req S)) (r : Expr S) (es : List (Expr S)),
      Names P Δ (.requires ps rs) ∧ (⟨r, .sameAs, τ⟩ : Req S) ∈ rs ∧
      Expr.bin o e₁ e₂ = r.substVars ((ps.map Param.name).zip es)) := by
  cases h with
  | T_Op ho h1 h2 => exact .inl ⟨_, _, _, ho, rfl, h1, h2⟩
  | T_Req hn hr _ he => exact .inr ⟨_, _, _, _, hn, hr, he⟩
  | T_Conv _ _ _ he => cases he

/-- At a type parameter an operator is typed only as the constraints name it:
the first case of `rule2a_bin` asks for an atom. -/
theorem rule2a_bin_var {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} {o : S.BSym}
    {e₁ e₂ : Expr S} {α : Name} (h : Typed P Δ Γ (.bin o e₁ e₂) (.var α)) :
    ∃ (ps : List (Param S)) (rs : List (Req S)) (r : Expr S) (es : List (Expr S)),
      Names P Δ (.requires ps rs) ∧ (⟨r, .sameAs, .var α⟩ : Req S) ∈ rs ∧
      Expr.bin o e₁ e₂ = r.substVars ((ps.map Param.name).zip es) := by
  rcases rule2a_bin h with ⟨_, _, _, _, he, _⟩ | h'
  · cases he
  · exact h'

/-- Each declaration of a list that is ok in order is ok in declarations
among those before it. -/
theorem declsOK_mem : ∀ (ds pre : List (Decl S)), DeclsOK pre ds → ∀ d ∈ ds,
    ∃ P, (∀ x, x ∈ P → x ∈ pre ++ ds) ∧ DeclOK P d
  | [], _, _, _, h => nomatch h
  | d :: ds, pre, h, e, he => by
    rcases List.mem_cons.1 he with rfl | he
    · exact ⟨pre, fun x hx => List.mem_append_left _ hx, h.1⟩
    · obtain ⟨P, hP, hd⟩ := declsOK_mem ds (pre ++ [d]) h.2 e he
      exact ⟨P, fun x hx => by simpa using hP x hx, hd⟩

/-- **Clause 2a**, its consequence in Table `tab:rule-clauses`, "Instantiating
a template is substituting its arguments, and cannot fail": in an admitted
program, the instance of a template at types `σ̄` whose constraints are
entailed is typed as a function, under no constraint
(`Instances.instance_typed`).  The body was typed once, with its type
parameters abstract (D-Template); the clause is that judgement. -/
theorem rule2a_instance (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    {αs : List Name} {Qs : List (Constr S)} {τ : Ty S} {f : Name} {ps : List (Param S)}
    {B : Body S} (hd : Decl.func (some ⟨αs, Qs⟩) τ f ps B ∈ p.decls) {σs : List (Ty S)}
    (hQ : EntAll p.decls [] (Qs.map (Constr.subst (TSubst.mk αs σs)))) :
    TBody p.decls [] (ctx (ps.map (Param.subst (TSubst.mk αs σs)))) (B.subst (TSubst.mk αs σs))
      (τ.subst (TSubst.mk αs σs)) := by
  have hok := items_decls p.items [] had.1
  obtain ⟨P, hP, hdP⟩ := declsOK_mem _ [] hok _ hd
  exact instance_typed (fun x hx => by simpa [Program.decls] using hP x hx) hU (wf_decls _ [] hok) hdP hQ

/-! ## Rule 2b -/

/-- **Clause 2b**, "At a use where two definitions of a name both apply, they
give the same result", is not a theorem of FJlt: it is the hypothesis
`Coherent` of the theorems above and of `Instances`, an obligation on the
program that the rules do not check (Table `tab:kernel-conditions`).  What is
proved is that it holds of each admitted program of the listings: Listings 1
to 4, `sum_below`, the predicate `holds` and the conversions of `int`
(`Instances.Listings.coherent1` and the others).  Of these, Listing 4 is the
one where two definitions apply at one call (`coherent4`). -/
theorem rule2b_listings :
    Coherent Listings.listing1.decls ∧ Coherent Listings.listing2.decls ∧
    Coherent Listings.listing3.decls ∧ Coherent Listings.listing4.decls ∧
    Coherent Listings.sumProg.decls ∧ Coherent Listings.predProg.decls ∧
    Coherent Listings.intProg.decls :=
  ⟨Listings.coherent1, Listings.coherent2, Listings.coherent3, Listings.coherent4,
    Listings.coherent_func, Listings.coherentP, Listings.coherentI⟩

/-! ## Rule 3 -/

/-- **Rule 3**, "Every loop or recursion has an explicit bound, stated before
its first step", its consequence that every call ends: a function of an
admitted program has a value at any values of its parameters
(`Instances.functions_total`).  The grammar has no recursion (a definition
calls only definitions before it), and its only loop is counted. -/
theorem rule3_function (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hd : Decl.func none τ f ps B ∈ p.decls) (vs : List (Value S))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs) B v := by
  obtain ⟨v, hb, _⟩ := functions_total p had hU hC hd vs hvs
  exact ⟨v, hb⟩

/-- **Rule 3** for a template, at types whose constraints are entailed
(`Instances.templates_total`). -/
theorem rule3_template (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {h : Header S} {τ : Ty S} {f : Name} {ps : List (Param S)}
    {B : Body S} (hd : Decl.func (some h) τ f ps B ∈ p.decls) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (vs : List (Value S))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
      (B.subst (TSubst.mk h.params σs)) v := by
  obtain ⟨v, hb, _⟩ := templates_total p had hU hC hd hlen hQ vs hvs
  exact ⟨v, hb⟩

/-- **Rule 3**, the bound: by the dynamic rules a loop takes exactly
`count c` steps, where `c` is the value of `n` on entry, read before the
first step; no step changes it, since the steps are evaluated with `n` as it
was.  This is E-Loop read by inversion, for any declarations. -/
theorem rule3_loop {P : List (Decl S)} {η : Env S} {i n x : Name} {s : Step S} {v : Value S}
    (h : EBody P η (.loop i n s x) v) :
    ∃ (c : S.V) (w : Nat → Value S), η.lookup n = some (.atom c) ∧ η.lookup x = some (w 0) ∧
      (∀ k, k < S.count c → EStep P ((i, .atom (S.index k)) :: (x, w k) :: η) s (w (k + 1))) ∧
      v = w (S.count c) := by
  cases h with
  | E_Loop hn hx hs hv => exact ⟨_, _, hn, hx, hs, hv⟩

end Jlt.Featherweight.Posture
