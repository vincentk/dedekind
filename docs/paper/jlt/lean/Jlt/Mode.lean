import Jlt.Admitted
import Jlt.Objects

/-!
# A parameter by value and one by reference to const have the same meaning

The paper (Section 2, the paragraph on Rule 1): "A parameter by value and one
by reference to const then have the same meaning, and either may be written
for the other."  This module proves it of FJlt, layer by layer.

How each layer uses the mode of a parameter (`Param.mode`, one of `τ x`,
`const τ x`, `const τ& x`):

* The static rules (`Typed`, `TBody`, `DeclOK`, `Program.ok`) read a
  parameter only through its type and its name (`Param.ty`, `Param.name`,
  `ctx`): never its mode.
* The dynamic rules (`Eval`, `EBody`) bind a parameter by its name
  (`bindParams`): never its mode.
* The image in System F (`Tr`, `TrBody`, `DTr`, `DTrs`) and the image of
  types (`dImg`, `ienv`) read the names and the types: never the mode.
* One condition of Table `tab:kernel-conditions` reads it: clause 1b, "a body
  assigns only to its own locals and to its parameters passed by value"
  (`Decl.Cond`, through `readOnly`).  A parameter `const τ x` or `const τ& x`
  may not be assigned; `τ x` may.
* The machine of `Jlt.Objects` reads it: a parameter `const τ& x` binds to the
  object of an lvalue argument, any other to an object of its own
  (`RArg`, `modeAt`).  It gives the values of `Eval` (`Objects.run_iff`).
* Overload resolution (`Viable`, `Ranking`, `OneBest`, `Picks`, `Coherent`)
  compares parameter types, `Param.ty`: two definitions that differ only in a
  mode are two candidates at the same argument types.  The standard counts
  `τ` and `const τ&` as different parameter types, so both may be declared,
  and a call of them is ambiguous: a reference bound directly to the argument
  and a copy of an argument of the parameter's type are both the identity
  conversion ([over.ics.ref], [over.best.ics.general]), and neither ranks better.  The
  Lean leaves "better" to the parameter `Ranking`, any asymmetric relation, so
  no field of `Program.admitted` rejects such a pair where their bodies agree
  (`Coherent`); nothing below uses that.

The theorems:

* `ModeEq`: two lists of declarations that are the same once every mode is
  forgotten (`Decl.erase`).  Under it the static rules, the dynamic rules and
  the image are the same: `typed_iff`, `eval_iff`, `ebody_iff`, `tr_iff`,
  `dtr_iff`, `dtrs_iff`, `ienv_eq`, `dImg_erase`; for programs
  `Program.ok_iff`, `Program.holds_iff`, `Program.eval_iff`.
* `Decl.swap`: the program with the modes of some parameters changed between
  by value and by reference to const (`Mode.swap`), chosen by the name of
  the definition and of the parameter.  It is admitted exactly when the
  program is, at the ranking carried over (`Ranking.swap`), where its bodies
  meet clause 1b (`Program.admitted_swap`, `Program.admitted_swap_iff`).
  Writing `τ x` for `const τ& x` always meets it (`cond_swap_of_cref`);
  writing `const τ& x` for `τ x` meets it where the body does not assign `x`
  (`cond_swap`), and `times` of Listing 3 is an instance where it does not
  (`Listings.times_cref_not_cond`).
* `Objects.run_iff_modeEq`, `Objects.run_swap`: the machine gives the same
  values in both, though it binds the parameters differently.
* `Listings.listing1Val_ok`, `listing1Val_holds`, `listing1Val_admitted`:
  `flip` of Listing 1 with `byte x` is ok, admitted, and its test holds.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## Forgetting the modes -/

/-- A parameter with its mode forgotten (written by value). -/
def Param.erase (p : Param S) : Param S := ⟨.val, p.ty, p.name⟩

/-- A call operator with the modes of its parameters forgotten. -/
def CallOp.erase (c : CallOp S) : CallOp S := ⟨c.ret, c.params.map Param.erase, c.body⟩

/-- A declaration with the modes of the parameters of its definition
forgotten.  The parameters of a `requires` in a constraint are left as they
are: they are no parameters of a definition. -/
def Decl.erase : Decl S → Decl S
  | .func h τ f ps B => .func h τ f (ps.map Param.erase) B
  | .struct h O fs c => .struct h O fs (c.map CallOp.erase)
  | .concept αs C Qs => .concept αs C Qs

def Item.erase : Item S → Item S
  | .decl d => .decl d.erase
  | .test t => .test t

/-- Two lists of parameters that differ at most in their modes. -/
def PEq (ps ps' : List (Param S)) : Prop := ps.map Param.erase = ps'.map Param.erase

/-- **Two lists of declarations that differ at most in the modes of the
parameters of their definitions**, place by place. -/
def ModeEq (P P' : List (Decl S)) : Prop := P.map Decl.erase = P'.map Decl.erase

/-- Two programs that differ at most in the modes of parameters. -/
def Program.ModeEq (p p' : Program S) : Prop := p.items.map Item.erase = p'.items.map Item.erase

namespace PEq
variable {ps ps' : List (Param S)}

theorem symm (h : PEq ps ps') : PEq ps' ps := Eq.symm h

theorem ty (h : PEq ps ps') : ps.map Param.ty = ps'.map Param.ty := by
  have := congrArg (List.map Param.ty) h
  simpa [List.map_map, Function.comp_def, Param.erase] using this

theorem name (h : PEq ps ps') : ps.map Param.name = ps'.map Param.name := by
  have := congrArg (List.map Param.name) h
  simpa [List.map_map, Function.comp_def, Param.erase] using this

theorem ctx (h : PEq ps ps') : Featherweight.ctx ps = Featherweight.ctx ps' := by
  have := congrArg (List.map fun p => (Param.name p, Param.ty p)) h
  simpa [Featherweight.ctx, List.map_map, Function.comp_def, Param.erase] using this

theorem locs (h : PEq ps ps') : Featherweight.locs ps = Featherweight.locs ps' := by
  simp [Featherweight.locs, h.name]

theorem bind (h : PEq ps ps') (vs : List (Value S)) : bindParams ps vs = bindParams ps' vs := by
  simp [bindParams, h.name]

theorem tySubst (h : PEq ps ps') (θ : TSubst S) :
    ps.map (fun p => p.ty.subst θ) = ps'.map (fun p => p.ty.subst θ) := by
  have := congrArg (List.map (Ty.subst θ)) h.ty
  simpa [List.map_map, Function.comp_def] using this

theorem subst (h : PEq ps ps') (θ : TSubst S) :
    PEq (ps.map (Param.subst θ)) (ps'.map (Param.subst θ)) := by
  have := congrArg (List.map fun p : Param S => (Param.erase (Param.subst θ p))) h
  simpa [PEq, List.map_map, Function.comp_def, Param.erase, Param.subst] using this

theorem forall_ty {Q : Ty S → Prop} (h : PEq ps ps') (H : ∀ p ∈ ps, Q p.ty) : ∀ p ∈ ps', Q p.ty := by
  intro p hp
  have : p.ty ∈ ps.map Param.ty := by rw [h.ty]; exact List.mem_map_of_mem hp
  obtain ⟨q, hq, e⟩ := List.mem_map.1 this
  exact e ▸ H q hq

end PEq

theorem Param.erase_subst (θ : TSubst S) (p : Param S) :
    (p.subst θ).erase = p.erase.subst θ := rfl

theorem Decl.erase_subst (θ : TSubst S) (d : Decl S) : (d.subst θ).erase = d.erase.subst θ := by
  cases d with
  | concept => rfl
  | func h τ f ps B => simp [Decl.subst, Decl.erase, List.map_map, Function.comp_def, Param.erase_subst]
  | struct h O fs c =>
    cases c <;> simp [Decl.subst, Decl.erase, CallOp.subst, CallOp.erase, List.map_map,
      Function.comp_def, Param.erase_subst]

/-- Forgetting the modes commutes with taking an instance. -/
theorem Decl.inst_erase (σs : List (Ty S)) (d : Decl S) : (d.inst σs).map Decl.erase = d.erase.inst σs := by
  cases d with
  | concept => rfl
  | func h τ f ps B =>
    cases h with
    | none => rfl
    | some h =>
      show _ = Decl.inst σs (Decl.func (some h) τ f (ps.map Param.erase) B)
      by_cases hl : σs.length = h.params.length
      · simp only [Decl.inst, hl, ite_true, Option.map_some]
        exact congrArg some (Decl.erase_subst _ (.func none τ f ps B))
      · simp only [Decl.inst, hl, ite_false, Option.map_none]
  | struct h O fs c =>
    cases h with
    | none => rfl
    | some h =>
      show _ = Decl.inst σs (Decl.struct (some h) O fs (c.map CallOp.erase))
      by_cases hl : σs.length = h.params.length
      · simp only [Decl.inst, hl, ite_true, Option.map_some]
        exact congrArg some (Decl.erase_subst _ (.struct none O fs c))
      · simp only [Decl.inst, hl, ite_false, Option.map_none]

/-! ### Inversions -/

theorem erase_func {d : Decl S} {h : Option (Header S)} {τ : Ty S} {f : Name} {ps : List (Param S)}
    {B : Body S} (he : d.erase = (Decl.func h τ f ps B).erase) :
    ∃ ps', d = .func h τ f ps' B ∧ PEq ps' ps := by
  cases d with
  | func h' τ' f' ps' B' =>
    simp only [Decl.erase, Decl.func.injEq] at he
    obtain ⟨rfl, rfl, rfl, hp, rfl⟩ := he
    exact ⟨ps', rfl, hp⟩
  | struct => simp [Decl.erase] at he
  | concept => simp [Decl.erase] at he

theorem erase_struct {d : Decl S} {h : Option (Header S)} {O : Name} {fs : List (Ty S × Name)}
    {c : Option (CallOp S)} (he : d.erase = (Decl.struct h O fs c).erase) :
    ∃ c', d = .struct h O fs c' ∧ c'.map CallOp.erase = c.map CallOp.erase := by
  cases d with
  | struct h' O' fs' c' =>
    simp only [Decl.erase, Decl.struct.injEq] at he
    obtain ⟨rfl, rfl, rfl, hc⟩ := he
    exact ⟨c', rfl, hc⟩
  | func => simp [Decl.erase] at he
  | concept => simp [Decl.erase] at he

theorem erase_callop {c : Option (CallOp S)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
    (he : c.map CallOp.erase = (some ⟨τ, ps, B⟩ : Option (CallOp S)).map CallOp.erase) :
    ∃ ps', c = some ⟨τ, ps', B⟩ ∧ PEq ps' ps := by
  cases c with
  | none => simp at he
  | some c =>
    obtain ⟨τ', ps', B'⟩ := c
    simp only [Option.map_some, Option.some.injEq, CallOp.erase, CallOp.mk.injEq] at he
    obtain ⟨rfl, hp, rfl⟩ := he
    exact ⟨ps', rfl, hp⟩

theorem erase_concept {d : Decl S} {αs : List Name} {C : Name} {Qs : List (Constr S)}
    (he : d.erase = .concept αs C Qs) : d = .concept αs C Qs := by
  cases d <;> simp_all [Decl.erase]

theorem erase_func_eq {h : Option (Header S)} {τ : Ty S} {f : Name} {ps ps' : List (Param S)}
    {B : Body S} (hq : PEq ps' ps) : (Decl.func h τ f ps' B).erase = (Decl.func h τ f ps B).erase := by
  simp only [Decl.erase]; rw [show ps'.map Param.erase = ps.map Param.erase from hq]

/-- Related declarations have related instances. -/
theorem inst_rel {d d' e : Decl S} {σs : List (Ty S)} (he : d'.erase = d.erase)
    (hi : d.inst σs = some e) : ∃ e', d'.inst σs = some e' ∧ e'.erase = e.erase := by
  have h1 := Decl.inst_erase σs d'
  rw [he, ← Decl.inst_erase σs d, hi] at h1
  cases h2 : d'.inst σs with
  | none => rw [h2] at h1; cases h1
  | some e' => rw [h2] at h1; exact ⟨e', rfl, Option.some.inj h1⟩

/-! ### Lookups -/

namespace ModeEq
variable {P P' : List (Decl S)}

theorem symm (h : ModeEq P P') : ModeEq P' P := Eq.symm h

theorem get (hP : ModeEq P P') {i : Nat} {d : Decl S} (hi : P[i]? = some d) :
    ∃ d', P'[i]? = some d' ∧ d'.erase = d.erase := by
  have := congrArg (·[i]?) hP
  simp only [List.getElem?_map, hi, Option.map_some] at this
  cases h' : P'[i]? with
  | none => rw [h'] at this; cases this
  | some d' => rw [h'] at this; exact ⟨d', rfl, (Option.some.inj this).symm⟩

theorem mem (hP : ModeEq P P') {d : Decl S} (hm : d ∈ P) : ∃ d' ∈ P', d'.erase = d.erase := by
  obtain ⟨i, hi⟩ := List.mem_iff_getElem?.1 hm
  obtain ⟨d', h', he⟩ := hP.get hi
  exact ⟨d', List.mem_of_getElem? h', he⟩

theorem func (hP : ModeEq P P') {h : Option (Header S)} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S} (hm : Decl.func h τ f ps B ∈ P) :
    ∃ ps', Decl.func h τ f ps' B ∈ P' ∧ PEq ps' ps := by
  obtain ⟨d', h', he⟩ := hP.mem hm
  obtain ⟨ps', rfl, hq⟩ := erase_func he
  exact ⟨ps', h', hq⟩

theorem struct (hP : ModeEq P P') {h : Option (Header S)} {O : Name} {fs : List (Ty S × Name)}
    {c : Option (CallOp S)} (hm : Decl.struct h O fs c ∈ P) :
    ∃ c', Decl.struct h O fs c' ∈ P' ∧ c'.map CallOp.erase = c.map CallOp.erase := by
  obtain ⟨d', h', he⟩ := hP.mem hm
  obtain ⟨c', rfl, hq⟩ := erase_struct he
  exact ⟨c', h', hq⟩

theorem callop (hP : ModeEq P P') {h : Option (Header S)} {O : Name} {fs : List (Ty S × Name)}
    {τ : Ty S} {ps : List (Param S)} {B : Body S} (hm : Decl.struct h O fs (some ⟨τ, ps, B⟩) ∈ P) :
    ∃ ps', Decl.struct h O fs (some ⟨τ, ps', B⟩) ∈ P' ∧ PEq ps' ps := by
  obtain ⟨c', h', hc⟩ := hP.struct hm
  obtain ⟨ps', rfl, hq⟩ := erase_callop hc
  exact ⟨ps', h', hq⟩

theorem concept (hP : ModeEq P P') {αs : List Name} {C : Name} {Qs : List (Constr S)}
    (hm : Decl.concept αs C Qs ∈ P) : Decl.concept αs C Qs ∈ P' := by
  obtain ⟨d', h', he⟩ := hP.mem hm
  rw [erase_concept he] at h'; exact h'

theorem get_func (hP : ModeEq P P') {i : Nat} {h : Option (Header S)} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S} (hi : P[i]? = some (.func h τ f ps B)) :
    ∃ ps', P'[i]? = some (.func h τ f ps' B) ∧ PEq ps' ps := by
  obtain ⟨d', h', he⟩ := hP.get hi
  obtain ⟨ps', rfl, hq⟩ := erase_func he
  exact ⟨ps', h', hq⟩

theorem get_callop (hP : ModeEq P P') {i : Nat} {h : Option (Header S)} {O : Name}
    {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
    (hi : P[i]? = some (.struct h O fs (some ⟨τ, ps, B⟩))) :
    ∃ ps', P'[i]? = some (.struct h O fs (some ⟨τ, ps', B⟩)) ∧ PEq ps' ps := by
  obtain ⟨d', h', he⟩ := hP.get hi
  obtain ⟨c', rfl, hc⟩ := erase_struct he
  obtain ⟨ps', rfl, hq⟩ := erase_callop hc
  exact ⟨ps', h', hq⟩

theorem snoc (hP : ModeEq P P') {d d' : Decl S} (hd : d'.erase = d.erase) :
    ModeEq (P ++ [d]) (P' ++ [d']) := by
  unfold ModeEq at hP ⊢
  simp [List.map_append, hP, hd]

end ModeEq

theorem Item.decls_erase : ∀ is : List (Item S),
    (Item.decls is).map Decl.erase = Item.decls (is.map Item.erase)
  | [] => rfl
  | .decl d :: is => by simp [Item.decls, Item.erase, Item.decls_erase is]
  | .test _ :: is => by simp [Item.decls, Item.erase, Item.decls_erase is]

theorem Program.ModeEq.decls {p p' : Program S} (h : p.ModeEq p') : Featherweight.ModeEq p.decls p'.decls := by
  simp only [Featherweight.ModeEq, Program.decls, Item.decls_erase]
  exact congrArg Item.decls h

/-! ## The static rules do not read the modes -/

section Static
variable {P P' : List (Decl S)} {Δ : List (Constr S)}

theorem Names.mode (hP : ModeEq P P') {Q : Constr S} (h : Names P Δ Q) : Names P' Δ Q := by
  induction h with
  | here h => exact .here h
  | unfold _ hc hq hQ ih => exact .unfold ih (hP.concept hc) hq hQ

theorem TyOK.mode (hP : ModeEq P P') {αs : List Name} {τ : Ty S} (h : TyOK P αs τ) : TyOK P' αs τ := by
  induction h with
  | var h => exact .var h
  | atom => exact .atom
  | str hm => obtain ⟨_, hm', _⟩ := hP.struct hm; exact .str hm'
  | app hm hl _ ih => obtain ⟨_, hm', _⟩ := hP.struct hm; exact .app hm' hl ih

mutual
theorem Typed.mode (hP : ModeEq P P') {Γ : Ctx S} {e : Expr S} {τ : Ty S}
    (h : Typed P Δ Γ e τ) : Typed P' Δ Γ e τ :=
  match h with
  | .T_Var hl => .T_Var hl
  | .T_Const hc => .T_Const hc
  | .T_Un hu he => .T_Un hu (Typed.mode hP he)
  | .T_Op hb h₁ h₂ => .T_Op hb (Typed.mode hP h₁) (Typed.mode hP h₂)
  | .T_Div hb h₁ h₂ => .T_Div hb (Typed.mode hP h₁) (Typed.mode hP h₂)
  | .T_Choice h₀ h₁ h₂ => .T_Choice (Typed.mode hP h₀) (Typed.mode hP h₁) (Typed.mode hP h₂)
  | .T_Cast he hc => .T_Cast (Typed.mode hP he) hc
  | .T_Call hm hts ha =>
    let ⟨_, hm', hq⟩ := hP.func hm
    .T_Call hm' (hts.trans hq.ty.symm) (TArgs.mode hP ha)
  | .T_Use hm hl hQ hts ha hτ =>
    let ⟨_, hm', hq⟩ := hP.func hm
    .T_Use hm' hl (EntAll.mode hP hQ) (hts.trans (hq.tySubst _).symm) (TArgs.mode hP ha) hτ
  | .T_Req hN hr ha he => .T_Req (hN.mode hP) hr (TArgs.mode hP ha) he
  | .T_Conv hN hr ha he => .T_Conv (hN.mode hP) hr (TArgs.mode hP ha) he
  | .T_Obj he hm ha =>
    let ⟨_, hm', hq⟩ := hP.callop hm
    .T_Obj (Typed.mode hP he) hm' (hq.ty ▸ TArgs.mode hP ha)
  | .T_ObjUse he hm hl hQ ha hτ =>
    let ⟨_, hm', hq⟩ := hP.callop hm
    .T_ObjUse (Typed.mode hP he) hm' hl (EntAll.mode hP hQ) (hq.tySubst _ ▸ TArgs.mode hP ha) hτ
  | .T_Agg hm ha => let ⟨_, hm', _⟩ := hP.struct hm; .T_Agg hm' (TArgs.mode hP ha)
  | .T_AggUse hm hl hσ hQ ha =>
    let ⟨_, hm', _⟩ := hP.struct hm
    .T_AggUse hm' hl (fun σ hs => let ⟨βs, hb⟩ := hσ σ hs; ⟨βs, hb.mode hP⟩) (EntAll.mode hP hQ)
      (TArgs.mode hP ha)
  | .T_Mem he hm hf => let ⟨_, hm', _⟩ := hP.struct hm; .T_Mem (Typed.mode hP he) hm' hf
  | .T_MemUse he hm hl hf hτ =>
    let ⟨_, hm', _⟩ := hP.struct hm; .T_MemUse (Typed.mode hP he) hm' hl hf hτ
  | .T_Cid hm hl => .T_Cid (hP.concept hm) hl
termination_by structural h

theorem TArgs.mode (hP : ModeEq P P') {Γ : Ctx S} {es : List (Expr S)} {τs : List (Ty S)}
    (h : TArgs P Δ Γ es τs) : TArgs P' Δ Γ es τs :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (Typed.mode hP he) (TArgs.mode hP hs)
termination_by structural h

theorem Ent.mode (hP : ModeEq P P') {Q : Constr S} (h : Ent P Δ Q) : Ent P' Δ Q :=
  match h with
  | .Q_Named hN => .Q_Named (hN.mode hP)
  | .Q_Concept hc hl hQ => .Q_Concept (hP.concept hc) hl (EntAll.mode hP hQ)
  | .Q_Req hr => .Q_Req (ReqsOK.mode hP hr)
termination_by structural h

theorem EntAll.mode (hP : ModeEq P P') {Qs : List (Constr S)} (h : EntAll P Δ Qs) : EntAll P' Δ Qs :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (Ent.mode hP he) (EntAll.mode hP hs)
termination_by structural h

theorem ReqsOK.mode (hP : ModeEq P P') {Γ : Ctx S} {rs : List (Req S)} (h : ReqsOK P Δ Γ rs) :
    ReqsOK P' Δ Γ rs :=
  match h with
  | .nil => .nil
  | .cons hr hs => .cons (Typed.mode hP hr) (ReqsOK.mode hP hs)
  | .conv hr hc hs => .conv (Typed.mode hP hr) hc (ReqsOK.mode hP hs)
termination_by structural h
end

theorem TStep.mode (hP : ModeEq P P') {Γ : Ctx S} {x : Name} {s : Step S} {τ : Ty S} :
    TStep P Δ Γ x s τ → TStep P' Δ Γ x s τ
  | .T_Assign he => .T_Assign (he.mode hP)
  | .T_StepIf h₀ h₁ h₂ => .T_StepIf (h₀.mode hP) (h₁.mode hP) (h₂.mode hP)

theorem TBody.mode (hP : ModeEq P P') {Γ : Ctx S} {B : Body S} {τ : Ty S}
    (h : TBody P Δ Γ B τ) : TBody P' Δ Γ B τ := by
  induction h with
  | T_Decl he _ ih => exact .T_Decl (he.mode hP) ih
  | T_Return he => exact .T_Return (he.mode hP)
  | T_Branch h₀ h₁ h₂ => exact .T_Branch (h₀.mode hP) (h₁.mode hP) (h₂.mode hP)
  | T_Loop hn hx hs => exact .T_Loop hn hx (hs.mode hP)

theorem QOK.mode (hP : ModeEq P P') {αs : List Name} {Q : Constr S} :
    QOK P αs Q → QOK P' αs Q
  | .concept hc hl hσ => .concept (hP.concept hc) hl (fun σ hs => (hσ σ hs).mode hP)
  | .requires hn hp hr => .requires hn (fun p hq => (hp p hq).mode hP)
      (fun r hq => ⟨((hr r hq).1).mode hP, (hr r hq).2⟩)

theorem CallOK.mode (hP : ModeEq P P') {αs : List Name} {fs : List (Ty S × Name)}
    {c c' : Option (CallOp S)} (hc : c'.map CallOp.erase = c.map CallOp.erase) :
    CallOK P αs Δ fs c → CallOK P' αs Δ fs c'
  | .none => by
    cases c' with
    | none => exact .none
    | some => simp at hc
  | .some hp hτ hB => by
    obtain ⟨ps', rfl, hq⟩ := erase_callop hc
    exact .some (hq.symm.forall_ty fun p h => (hp p h).mode hP) (hτ.mode hP)
      (by rw [hq.ctx]; exact hB.mode hP)

/-- **A declaration is ok exactly when it is with other modes**, among
declarations that differ only in modes. -/
theorem DeclOK.mode (hP : ModeEq P P') {d d' : Decl S} (hd : d'.erase = d.erase) :
    DeclOK P d → DeclOK P' d'
  | .D_Concept hn hQ => by
    rw [erase_concept hd]; exact .D_Concept hn (fun Q h => (hQ Q h).mode hP)
  | .D_Fun hp hτ hB => by
    obtain ⟨ps', rfl, hq⟩ := erase_func hd
    exact .D_Fun (hq.symm.forall_ty fun p h => (hp p h).mode hP) (hτ.mode hP)
      (by rw [hq.ctx]; exact hB.mode hP)
  | .D_Template hn hQ hp hτ hB => by
    obtain ⟨ps', rfl, hq⟩ := erase_func hd
    exact .D_Template hn (fun Q h => (hQ Q h).mode hP)
      (hq.symm.forall_ty fun p h => (hp p h).mode hP) (hτ.mode hP) (by rw [hq.ctx]; exact hB.mode hP)
  | .D_Struct hf hc => by
    obtain ⟨c', rfl, hq⟩ := erase_struct hd
    exact .D_Struct (fun f h => (hf f h).mode hP) (hc.mode hP hq)
  | .D_StructTemplate hn hQ hf hc => by
    obtain ⟨c', rfl, hq⟩ := erase_struct hd
    exact .D_StructTemplate hn (fun Q h => (hQ Q h).mode hP) (fun f h => (hf f h).mode hP)
      (hc.mode hP hq)

end Static

theorem typed_iff {P P' : List (Decl S)} (hP : ModeEq P P') {Δ : List (Constr S)} {Γ : Ctx S}
    {e : Expr S} {τ : Ty S} : Typed P Δ Γ e τ ↔ Typed P' Δ Γ e τ :=
  ⟨Typed.mode hP, Typed.mode hP.symm⟩

theorem ItemsOK.mode : ∀ {is is' : List (Item S)} {pre pre' : List (Decl S)}, ModeEq pre pre' →
    is.map Item.erase = is'.map Item.erase → ItemsOK pre is → ItemsOK pre' is'
  | [], [], _, _, _, _, _ => trivial
  | [], _ :: _, _, _, _, h, _ => by simp at h
  | _ :: _, [], _, _, _, h, _ => by simp at h
  | .decl d :: is, .decl d' :: is', _, _, hP, h, ⟨hd, hr⟩ => by
    simp only [List.map_cons, Item.erase, List.cons.injEq, Item.decl.injEq] at h
    exact ⟨hd.mode hP h.1.symm, ItemsOK.mode (hP.snoc h.1.symm) h.2 hr⟩
  | .test t :: is, .test t' :: is', _, _, hP, h, ⟨ht, hr⟩ => by
    simp only [List.map_cons, Item.erase, List.cons.injEq, Item.test.injEq] at h
    obtain ⟨rfl, h⟩ := h
    exact ⟨ht.mode hP, ItemsOK.mode hP h hr⟩
  | .decl _ :: _, .test _ :: _, _, _, _, h, _ => by simp [Item.erase] at h
  | .test _ :: _, .decl _ :: _, _, _, _, h, _ => by simp [Item.erase] at h

/-- **The static rules of a program do not read the modes.** -/
theorem Program.ok_iff {p p' : Program S} (h : p.ModeEq p') : p.ok ↔ p'.ok :=
  ⟨ItemsOK.mode rfl h, ItemsOK.mode rfl h.symm⟩

/-! ## The dynamic rules do not read the modes -/

section Dynamic
variable {P P' : List (Decl S)}

mutual
theorem Eval.mode (hP : ModeEq P P') {η : Env S} {e : Expr S} {v : Value S}
    (h : Eval P η e v) : Eval P' η e v :=
  match h with
  | .E_Var hl => .E_Var hl
  | .E_Const => .E_Const
  | .E_Un he hw => .E_Un (Eval.mode hP he) hw
  | .E_Op h₁ h₂ hv => .E_Op (Eval.mode hP h₁) (Eval.mode hP h₂) hv
  | .E_Div h₁ h₂ hv => .E_Div (Eval.mode hP h₁) (Eval.mode hP h₂) hv
  | .E_True h₀ h₁ => .E_True (Eval.mode hP h₀) (Eval.mode hP h₁)
  | .E_False h₀ h₂ => .E_False (Eval.mode hP h₀) (Eval.mode hP h₂)
  | .E_Call hm hts ha hb =>
    let ⟨_, hm', hq⟩ := hP.func hm
    .E_Call hm' (hts.trans hq.ty.symm) (EArgs.mode hP ha) (hq.bind _ ▸ EBody.mode hP hb)
  | .E_Use hm hi hts ha hb =>
    let ⟨_, hm', hq⟩ := hP.func hm
    let ⟨_, hi', he'⟩ := inst_rel (erase_func_eq hq) hi
    let ⟨_, he₁, hq'⟩ := erase_func he'
    .E_Use hm' (he₁ ▸ hi') (hts.trans hq'.ty.symm) (EArgs.mode hP ha) (hq'.bind _ ▸ EBody.mode hP hb)
  | .E_Obj he hm ha hb =>
    let ⟨_, hm', hq⟩ := hP.callop hm
    .E_Obj (Eval.mode hP he) hm' (EArgs.mode hP ha) (hq.bind _ ▸ EBody.mode hP hb)
  | .E_ObjUse he hm hi ha hb =>
    let ⟨_, hm', hc⟩ := hP.struct hm
    let ⟨_, hi', he'⟩ := inst_rel (by simp [Decl.erase, hc]) hi
    let ⟨_, he₁, hc'⟩ := erase_struct he'
    let ⟨_, he₂, hq⟩ := erase_callop hc'
    .E_ObjUse (Eval.mode hP he) hm' (he₂ ▸ he₁ ▸ hi') (EArgs.mode hP ha) (hq.bind _ ▸ EBody.mode hP hb)
  | .E_Agg ha => .E_Agg (EArgs.mode hP ha)
  | .E_Mem he hO hm hk hv => let ⟨_, hm', _⟩ := hP.struct hm; .E_Mem (Eval.mode hP he) hO hm' hk hv
  | .E_Cast he hw => .E_Cast (Eval.mode hP he) hw
  | .E_Cid => .E_Cid
termination_by structural h

theorem EArgs.mode (hP : ModeEq P P') {η : Env S} {es : List (Expr S)} {vs : List (Value S)}
    (h : EArgs P η es vs) : EArgs P' η es vs :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (Eval.mode hP he) (EArgs.mode hP hs)
termination_by structural h

theorem EStep.mode (hP : ModeEq P P') {η : Env S} {s : Step S} {v : Value S}
    (h : EStep P η s v) : EStep P' η s v :=
  match h with
  | .E_Assign he => .E_Assign (Eval.mode hP he)
  | .E_StepTrue h₀ h₁ => .E_StepTrue (Eval.mode hP h₀) (Eval.mode hP h₁)
  | .E_StepFalse h₀ h₂ => .E_StepFalse (Eval.mode hP h₀) (Eval.mode hP h₂)
termination_by structural h

theorem EBody.mode (hP : ModeEq P P') {η : Env S} {B : Body S} {v : Value S}
    (h : EBody P η B v) : EBody P' η B v :=
  match h with
  | .E_Decl he hB => .E_Decl (Eval.mode hP he) (EBody.mode hP hB)
  | .E_Return he => .E_Return (Eval.mode hP he)
  | .E_BranchTrue h₀ h₁ => .E_BranchTrue (Eval.mode hP h₀) (Eval.mode hP h₁)
  | .E_BranchFalse h₀ h₂ => .E_BranchFalse (Eval.mode hP h₀) (Eval.mode hP h₂)
  | .E_Loop hn hx hs hv => .E_Loop hn hx (fun k hk => EStep.mode hP (hs k hk)) hv
termination_by structural h
end

end Dynamic

theorem eval_iff {P P' : List (Decl S)} (hP : ModeEq P P') {η : Env S} {e : Expr S} {v : Value S} :
    Eval P η e v ↔ Eval P' η e v :=
  ⟨Eval.mode hP, Eval.mode hP.symm⟩

theorem ebody_iff {P P' : List (Decl S)} (hP : ModeEq P P') {η : Env S} {B : Body S} {v : Value S} :
    EBody P η B v ↔ EBody P' η B v :=
  ⟨EBody.mode hP, EBody.mode hP.symm⟩

/-- **A call has the same values** in declarations that differ in modes:
the call `f(ē)` of a definition is evaluated in the same environment, built
by `bindParams` from the names alone. -/
theorem Program.eval_iff {p p' : Program S} (h : p.ModeEq p') {η : Env S} {e : Expr S}
    {v : Value S} : Eval p.decls η e v ↔ Eval p'.decls η e v :=
  Featherweight.eval_iff h.decls

theorem ItemsHold.mode : ∀ {is is' : List (Item S)} {pre pre' : List (Decl S)}, ModeEq pre pre' →
    is.map Item.erase = is'.map Item.erase → ItemsHold pre is → ItemsHold pre' is'
  | [], [], _, _, _, _, _ => trivial
  | [], _ :: _, _, _, _, h, _ => by simp at h
  | _ :: _, [], _, _, _, h, _ => by simp at h
  | .decl d :: is, .decl d' :: is', _, _, hP, h, hr => by
    simp only [List.map_cons, Item.erase, List.cons.injEq, Item.decl.injEq] at h
    exact ItemsHold.mode (is := is) (is' := is') (hP.snoc h.1.symm) h.2 hr
  | .test t :: is, .test t' :: is', _, _, hP, h, ⟨ht, hr⟩ => by
    simp only [List.map_cons, Item.erase, List.cons.injEq, Item.test.injEq] at h
    obtain ⟨rfl, h⟩ := h
    exact ⟨Eval.mode hP ht, ItemsHold.mode hP h hr⟩
  | .decl _ :: _, .test _ :: _, _, _, _, h, _ => by simp [Item.erase] at h
  | .test _ :: _, .decl _ :: _, _, _, _, h, _ => by simp [Item.erase] at h

/-- **Every test holds exactly when it holds with other modes.** -/
theorem Program.holds_iff {p p' : Program S} (h : p.ModeEq p') : p.holds ↔ p'.holds :=
  ⟨ItemsHold.mode rfl h, ItemsHold.mode rfl h.symm⟩

/-! ## The image does not read the modes -/

section Image
variable {P P' : List (Decl S)} {DR : List (Constr S × TVar)}

theorem NTr.mode (hP : ModeEq P P') {Q : Constr S} {t : Tm S} (h : NTr P DR Q t) : NTr P' DR Q t := by
  induction h with
  | here h => exact .here h
  | unfold _ hc hk hQ ih => exact .unfold ih (hP.concept hc) hk hQ

mutual
theorem Tr.mode (hP : ModeEq P P') {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S}
    (h : Tr P DR Γ e τ t) : Tr P' DR Γ e τ t :=
  match h with
  | .var hl => .var hl
  | .const hc => .const hc
  | .un hu he => .un hu (Tr.mode hP he)
  | .bin hb h₁ h₂ => .bin hb (Tr.mode hP h₁) (Tr.mode hP h₂)
  | .div hb h₁ h₂ => .div hb (Tr.mode hP h₁) (Tr.mode hP h₂)
  | .cond h₀ h₁ h₂ => .cond (Tr.mode hP h₀) (Tr.mode hP h₁) (Tr.mode hP h₂)
  | .cast he hc => .cast (Tr.mode hP he) hc
  | .call hi hts ha =>
    let ⟨_, hi', hq⟩ := hP.get_func hi
    .call hi' (hts.trans hq.ty.symm) (TrArgs.mode hP ha)
  | .use hi hl hQ hts ha hτ =>
    let ⟨_, hi', hq⟩ := hP.get_func hi
    .use hi' hl (TrEntAll.mode hP hQ) (hts.trans (hq.tySubst _).symm) (TrArgs.mode hP ha) hτ
  | .req hN hj ha he => .req (hN.mode hP) hj (TrArgs.mode hP ha) he
  | .conv hN hj ha he => .conv (hN.mode hP) hj (TrArgs.mode hP ha) he
  | .obj he hi ha =>
    let ⟨_, hi', hq⟩ := hP.get_callop hi
    .obj (Tr.mode hP he) hi' (hq.ty ▸ TrArgs.mode hP ha)
  | .objUse he hi hl hQ ha hτ =>
    let ⟨_, hi', hq⟩ := hP.get_callop hi
    .objUse (Tr.mode hP he) hi' hl (TrEntAll.mode hP hQ) (hq.tySubst _ ▸ TrArgs.mode hP ha) hτ
  | .agg hm ha => let ⟨_, hm', _⟩ := hP.struct hm; .agg hm' (TrArgs.mode hP ha)
  | .aggUse hm hl hσ hQ ha =>
    let ⟨_, hm', _⟩ := hP.struct hm
    .aggUse hm' hl (fun σ hs => let ⟨βs, hb⟩ := hσ σ hs; ⟨βs, hb.mode hP⟩) (TrEntAll.mode hP hQ)
      (TrArgs.mode hP ha)
  | .mem he hm hf hk => let ⟨_, hm', _⟩ := hP.struct hm; .mem (Tr.mode hP he) hm' hf hk
  | .memUse he hm hl hf hk hτ =>
    let ⟨_, hm', _⟩ := hP.struct hm; .memUse (Tr.mode hP he) hm' hl hf hk hτ
  | .cid hm hl => .cid (hP.concept hm) hl
termination_by structural h

theorem TrArgs.mode (hP : ModeEq P P') {Γ : Ctx S} {es : List (Expr S)} {τs : List (Ty S)}
    {ts : List (Tm S)} (h : TrArgs P DR Γ es τs ts) : TrArgs P' DR Γ es τs ts :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (Tr.mode hP he) (TrArgs.mode hP hs)
termination_by structural h

theorem TrEnt.mode (hP : ModeEq P P') {Q : Constr S} {t : Tm S} (h : TrEnt P DR Q t) :
    TrEnt P' DR Q t :=
  match h with
  | .named hN => .named (hN.mode hP)
  | .concept hc hl hQ => .concept (hP.concept hc) hl (TrEntAll.mode hP hQ)
  | .req hr => .req (TrReqs.mode hP hr)
termination_by structural h

theorem TrEntAll.mode (hP : ModeEq P P') {Qs : List (Constr S)} {ts : List (Tm S)}
    (h : TrEntAll P DR Qs ts) : TrEntAll P' DR Qs ts :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (TrEnt.mode hP he) (TrEntAll.mode hP hs)
termination_by structural h

theorem TrReqs.mode (hP : ModeEq P P') {Γ : Ctx S} {rs : List (Req S)} {Fs : List (Tm S)}
    (h : TrReqs P DR Γ rs Fs) : TrReqs P' DR Γ rs Fs :=
  match h with
  | .nil => .nil
  | .cons hr hs => .cons (Tr.mode hP hr) (TrReqs.mode hP hs)
  | .conv hr hc hs => .conv (Tr.mode hP hr) hc (TrReqs.mode hP hs)
termination_by structural h
end

theorem TrStep.mode (hP : ModeEq P P') {Γ : Ctx S} {x : Name} {s : Step S} {τ : Ty S} {t : Tm S} :
    TrStep P DR Γ x s τ t → TrStep P' DR Γ x s τ t
  | .assign he => .assign (he.mode hP)
  | .ite h₀ h₁ h₂ => .ite (h₀.mode hP) (h₁.mode hP) (h₂.mode hP)

theorem TrBody.mode (hP : ModeEq P P') {Γ : Ctx S} {B : Body S} {τ : Ty S} {t : Tm S}
    (h : TrBody P DR Γ B τ t) : TrBody P' DR Γ B τ t := by
  induction h with
  | decl he _ ih => exact .decl (he.mode hP) ih
  | ret he => exact .ret (he.mode hP)
  | branch h₀ h₁ h₂ => exact .branch (h₀.mode hP) (h₁.mode hP) (h₂.mode hP)
  | loop hn hx hs => exact .loop hn hx (hs.mode hP)

/-- **The image of a declaration is the same term with other modes**: the
abstraction `λ x̄. ⟦B⟧` reads the names of the parameters and, through the
context, their types. -/
theorem DTr.mode (hP : ModeEq P P') {d d' : Decl S} {t : Tm S} (hd : d'.erase = d.erase) :
    DTr P d t → DTr P' d' t
  | .fn hB => by
    obtain ⟨ps', rfl, hq⟩ := erase_func hd
    rw [← hq.locs]; exact .fn (by rw [hq.ctx]; exact hB.mode hP)
  | .tmpl hB => by
    obtain ⟨ps', rfl, hq⟩ := erase_func hd
    rw [← hq.locs]; exact .tmpl (by rw [hq.ctx]; exact hB.mode hP)
  | .strct hB => by
    obtain ⟨c', rfl, hc⟩ := erase_struct hd
    obtain ⟨ps', rfl, hq⟩ := erase_callop hc
    rw [← hq.locs]; exact .strct (by rw [hq.ctx]; exact hB.mode hP)
  | .strctT hB => by
    obtain ⟨c', rfl, hc⟩ := erase_struct hd
    obtain ⟨ps', rfl, hq⟩ := erase_callop hc
    rw [← hq.locs]; exact .strctT (by rw [hq.ctx]; exact hB.mode hP)
  | .concept => by rw [erase_concept hd]; exact .concept
  | .struct0 => by
    obtain ⟨c', rfl, hc⟩ := erase_struct hd
    cases c' with
    | none => exact .struct0
    | some => simp at hc

theorem tr_iff (hP : ModeEq P P') {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} :
    Tr P DR Γ e τ t ↔ Tr P' DR Γ e τ t :=
  ⟨Tr.mode hP, Tr.mode hP.symm⟩

/-- **(a) The image of a declaration does not depend on the modes.** -/
theorem dtr_iff (hP : ModeEq P P') {d d' : Decl S} (hd : d'.erase = d.erase) {t : Tm S} :
    DTr P d t ↔ DTr P' d' t :=
  ⟨DTr.mode hP hd, DTr.mode hP.symm hd.symm⟩

end Image

theorem DTrs.mode {P P' : List (Decl S)} {tds : List (Tm S)} (hP : ModeEq P P') (h : DTrs P tds) :
    DTrs P' tds := by
  induction h generalizing P' with
  | nil =>
    cases P' with
    | nil => exact .nil
    | cons => simp [ModeEq] at hP
  | @snoc P₀ _ d _ hs hd ih =>
    have h1 : P'.map Decl.erase = P₀.map Decl.erase ++ [d.erase] := by
      unfold ModeEq at hP; rw [← hP]; simp
    obtain ⟨P₁, l, rfl, h₁, h₂⟩ := List.map_eq_append_iff.1 h1
    obtain ⟨d', rfl, h₃⟩ := List.map_eq_singleton_iff.1 h₂
    exact .snoc (ih h₁.symm) (DTr.mode h₁.symm h₃ hd)

/-- **(a) The images of the declarations of a program, each in those before
it, do not depend on the modes.** -/
theorem dtrs_iff {P P' : List (Decl S)} (hP : ModeEq P P') {tds : List (Tm S)} :
    DTrs P tds ↔ DTrs P' tds :=
  ⟨DTrs.mode hP, DTrs.mode hP.symm⟩

/-- The type of the image of a declaration does not read the modes. -/
theorem dImg_erase (E : IEnv S) (d : Decl S) : dImg E d.erase = dImg E d := by
  cases d with
  | concept => rfl
  | func h τ f ps B =>
    cases h <;> simp [Decl.erase, dImg, List.map_map, Function.comp_def, Param.erase]
  | struct h O fs c =>
    cases h <;> cases c <;> simp [Decl.erase, dImg, CallOp.erase, List.map_map, Function.comp_def,
      Param.erase]

theorem IEnv.add_erase (E : IEnv S) (d : Decl S) : E.add d.erase = E.add d := by
  cases d <;> rfl

theorem foldl_erase : ∀ (P : List (Decl S)) (E : IEnv S),
    (P.map Decl.erase).foldl IEnv.add E = P.foldl IEnv.add E
  | [], _ => rfl
  | d :: P, E => by simp only [List.map_cons, List.foldl_cons, IEnv.add_erase]; exact foldl_erase P _

theorem ienv_erase (P : List (Decl S)) : ienv (P.map Decl.erase) = ienv P := foldl_erase P _

/-- **(a) The types of the image are the same**: the environment of the
image of types, and so the type of the image of each declaration. -/
theorem ienv_eq {P P' : List (Decl S)} (hP : ModeEq P P') : ienv P = ienv P' := by
  rw [← ienv_erase P, ← ienv_erase P', hP]

theorem dImg_eq {P P' : List (Decl S)} (hP : ModeEq P P') {d d' : Decl S} (hd : d'.erase = d.erase) :
    dImg (ienv P') d' = dImg (ienv P) d := by
  rw [ienv_eq hP, ← dImg_erase _ d', hd, dImg_erase]

/-! ## The conditions of the table that do not read the modes -/

section Conds
variable {P P' : List (Decl S)}

mutual
theorem Expr.Sat.mode (hP : ModeEq P P') : ∀ e : Expr S, e.Sat P → e.Sat P'
  | .var _, h => h
  | .const _, h => h
  | .un _ e, h => Expr.Sat.mode hP e h
  | .bin _ a b, h => ⟨Expr.Sat.mode hP a h.1, Expr.Sat.mode hP b h.2⟩
  | .pbin _ a b, h => ⟨Expr.Sat.mode hP a h.1, Expr.Sat.mode hP b h.2⟩
  | .cond c a b, h => ⟨Expr.Sat.mode hP c h.1, Expr.Sat.mode hP a h.2.1, Expr.Sat.mode hP b h.2.2⟩
  | .call _ _ es, h => Expr.SatL.mode hP es h
  | .ocall _ e es, h => ⟨Expr.Sat.mode hP e h.1, Expr.SatL.mode hP es h.2⟩
  | .agg _ es, h => Expr.SatL.mode hP es h
  | .mem _ e _, h => Expr.Sat.mode hP e h
  | .cast _ e, h => Expr.Sat.mode hP e h
  | .cid _ _ _, h => ⟨fun σ hs => (h.1 σ hs).mode hP,
      ⟨fun hb => (h.2.1 hb).mode hP, fun he => h.2.2 (he.mode hP.symm)⟩⟩

theorem Expr.SatL.mode (hP : ModeEq P P') : ∀ es : List (Expr S), Expr.SatL P es → Expr.SatL P' es
  | [], h => h
  | e :: es, h => ⟨Expr.Sat.mode hP e h.1, Expr.SatL.mode hP es h.2⟩
end

theorem Body.Sat.mode (hP : ModeEq P P') : ∀ B : Body S, B.Sat P → B.Sat P'
  | .decl _ _ e B, h => ⟨Expr.Sat.mode hP e h.1, Body.Sat.mode hP B h.2⟩
  | .ret e, h => Expr.Sat.mode hP e h
  | .ite c a b, h => ⟨Expr.Sat.mode hP c h.1, Expr.Sat.mode hP a h.2.1, Expr.Sat.mode hP b h.2.2⟩
  | .loop _ _ (.assign _ e) _, h => Expr.Sat.mode hP e h
  | .loop _ _ (.ite c _ a _ b) _, h =>
    ⟨Expr.Sat.mode hP c h.1, Expr.Sat.mode hP a h.2.1, Expr.Sat.mode hP b h.2.2⟩

theorem Decl.Sat.mode (hP : ModeEq P P') {d d' : Decl S} (hd : d'.erase = d.erase) :
    d.Sat P → d'.Sat P' := by
  cases d with
  | concept => rw [erase_concept hd]; exact id
  | func h τ f ps B =>
    obtain ⟨_, rfl, _⟩ := erase_func hd; exact Body.Sat.mode hP B
  | struct h O fs c =>
    obtain ⟨c', rfl, hc⟩ := erase_struct hd
    cases c with
    | none => cases c' with
      | none => exact id
      | some => simp at hc
    | some c =>
      obtain ⟨τ, ps, B⟩ := c
      obtain ⟨_, rfl, _⟩ := erase_callop hc; exact Body.Sat.mode hP B

theorem ItemsSat.mode : ∀ {is is' : List (Item S)} {pre pre' : List (Decl S)}, ModeEq pre pre' →
    is.map Item.erase = is'.map Item.erase → ItemsSat pre is → ItemsSat pre' is'
  | [], [], _, _, _, _, _ => trivial
  | [], _ :: _, _, _, _, h, _ => by simp at h
  | _ :: _, [], _, _, _, h, _ => by simp at h
  | .decl d :: is, .decl d' :: is', _, _, hP, h, ⟨hd, hr⟩ => by
    simp only [List.map_cons, Item.erase, List.cons.injEq, Item.decl.injEq] at h
    exact ⟨hd.mode hP h.1.symm, ItemsSat.mode (hP.snoc h.1.symm) h.2 hr⟩
  | .test t :: is, .test t' :: is', _, _, hP, h, ⟨ht, hr⟩ => by
    simp only [List.map_cons, Item.erase, List.cons.injEq, Item.test.injEq] at h
    obtain ⟨rfl, h⟩ := h
    exact ⟨Expr.Sat.mode hP t ht, ItemsSat.mode hP h hr⟩
  | .decl _ :: _, .test _ :: _, _, _, _, h, _ => by simp [Item.erase] at h
  | .test _ :: _, .decl _ :: _, _, _, _, h, _ => by simp [Item.erase] at h

theorem Decl.fresh_erase (d : Decl S) : d.erase.Fresh ↔ d.Fresh := by
  cases d with
  | concept => exact Iff.rfl
  | func h τ f ps B =>
    simp [Decl.erase, Decl.Fresh, List.map_map, Function.comp_def, Param.erase]
  | struct h O fs c =>
    cases c <;> simp [Decl.erase, Decl.Fresh, CallOp.erase, List.map_map, Function.comp_def,
      Param.erase]

theorem Decl.deducible_erase (d : Decl S) : d.erase.Deducible ↔ d.Deducible := by
  cases d with
  | func h τ f ps B =>
    cases h with
    | none => exact Iff.rfl
    | some h =>
      simp only [Decl.erase, Decl.Deducible]
      refine forall_congr' fun α => imp_congr_right fun _ => ⟨?_, ?_⟩
      · rintro ⟨p, hp, ho⟩
        obtain ⟨q, hq, rfl⟩ := List.mem_map.1 hp
        exact ⟨q, hq, ho⟩
      · rintro ⟨p, hp, ho⟩
        exact ⟨p.erase, List.mem_map_of_mem hp, ho⟩
  | _ => exact Iff.rfl

theorem Decl.reqCalls_erase (d : Decl S) : d.erase.reqCalls = d.reqCalls := by
  cases d with
  | func h => cases h <;> rfl
  | struct h => cases h <;> rfl
  | concept => rfl

theorem Decl.fname_erase (d : Decl S) : d.erase.fname = d.fname := by cases d <;> rfl

theorem Decl.header_erase (d : Decl S) : d.erase.header = d.header := by cases d <;> rfl

theorem ItemsReq.mode : ∀ {is is' : List (Item S)} {pre pre' : List (Decl S)}, ModeEq pre pre' →
    is.map Item.erase = is'.map Item.erase → ItemsReq pre is → ItemsReq pre' is'
  | [], [], _, _, _, _, _ => trivial
  | [], _ :: _, _, _, _, h, _ => by simp at h
  | _ :: _, [], _, _, _, h, _ => by simp at h
  | .decl d :: is, .decl d' :: is', _, _, hP, h, ⟨h₁, h₂, hr⟩ => by
    simp only [List.map_cons, Item.erase, List.cons.injEq, Item.decl.injEq] at h
    have hc : d'.reqCalls = d.reqCalls := by rw [← Decl.reqCalls_erase d', ← h.1, Decl.reqCalls_erase]
    have hf : d'.fname = d.fname := by rw [← Decl.fname_erase d', ← h.1, Decl.fname_erase]
    refine ⟨fun g hg => ?_, fun g hg e he => ?_, ItemsReq.mode (hP.snoc h.1.symm) h.2 hr⟩
    · obtain ⟨e, he, hef⟩ := h₁ g (hc ▸ hg)
      obtain ⟨e', he', hee⟩ := hP.mem he
      exact ⟨e', he', by rw [← Decl.fname_erase e', hee, Decl.fname_erase]; exact hef⟩
    · obtain ⟨e₀, he₀, hee⟩ := hP.symm.mem he
      rw [← Decl.reqCalls_erase e, ← hee, Decl.reqCalls_erase]
      exact h₂ g (hf ▸ hg) e₀ he₀
  | .test t :: is, .test t' :: is', _, _, hP, h, hr => by
    simp only [List.map_cons, Item.erase, List.cons.injEq, Item.test.injEq] at h
    exact ItemsReq.mode (is := is) (is' := is') hP h.2 hr
  | .decl _ :: _, .test _ :: _, _, _, _, h, _ => by simp [Item.erase] at h
  | .test _ :: _, .decl _ :: _, _, _, _, h, _ => by simp [Item.erase] at h

theorem Item.tests_erase : ∀ is : List (Item S), Item.tests (is.map Item.erase) = Item.tests is
  | [] => rfl
  | .decl _ :: is => by simp [Item.tests, Item.erase, Item.tests_erase is]
  | .test _ :: is => by simp [Item.tests, Item.erase, Item.tests_erase is]

mutual
theorem VTy.mode (hP : ModeEq P P') {v : Value S} {τ : Ty S} (h : VTy P v τ) : VTy P' v τ :=
  match h with
  | .atom hc => .atom hc
  | .tuple hm hs => let ⟨_, hm', _⟩ := hP.struct hm; .tuple hm' (VTys.mode hP hs)
  | .tupleApp hm hl hs => let ⟨_, hm', _⟩ := hP.struct hm; .tupleApp hm' hl (VTys.mode hP hs)
termination_by structural h

theorem VTys.mode (hP : ModeEq P P') {vs : List (Value S)} {τs : List (Ty S)} (h : VTys P vs τs) :
    VTys P' vs τs :=
  match h with
  | .nil => .nil
  | .cons hv hs => .cons (VTy.mode hP hv) (VTys.mode hP hs)
termination_by structural h
end

theorem Returns.mode (hP : ModeEq P P') {f : Name} {ts : List (Ty S)} {τ : Ty S} :
    Returns P f ts τ → Returns P' f ts τ
  | .inl ⟨_, B, hm, h⟩ => let ⟨_, hm', hq⟩ := hP.func hm; .inl ⟨_, B, hm', h.trans hq.ty.symm⟩
  | .inr ⟨αs, Qs, τ₀, _, B, σs, hm, hl, h, hτ⟩ =>
    let ⟨_, hm', hq⟩ := hP.func hm
    .inr ⟨αs, Qs, τ₀, _, B, σs, hm', hl, h.trans (hq.tySubst _).symm, hτ⟩

theorem ObjReturns.mode (hP : ModeEq P P') {σ : Ty S} {ts : List (Ty S)} {τ : Ty S} :
    ObjReturns P σ ts τ → ObjReturns P' σ ts τ
  | .inl ⟨O, fs, _, B, hσ, hm, h⟩ =>
    let ⟨_, hm', hq⟩ := hP.callop hm; .inl ⟨O, fs, _, B, hσ, hm', h.trans hq.ty.symm⟩
  | .inr ⟨O, σs, αs, Qs, fs, τ₀, _, B, hσ, hm, hl, h, hτ⟩ =>
    let ⟨_, hm', hq⟩ := hP.callop hm
    .inr ⟨O, σs, αs, Qs, fs, τ₀, _, B, hσ, hm', hl, h.trans (hq.tySubst _).symm, hτ⟩

theorem OneReq.mode (hP : ModeEq P P') {Δ : List (Constr S)} (h : OneReq P Δ) : OneReq P' Δ where
  req h₁ hr h₂ hr' := h.req (h₁.mode hP.symm) hr (h₂.mode hP.symm) hr'
  un h₁ hr := h.un (h₁.mode hP.symm) hr
  bin h₁ hr := h.bin (h₁.mode hP.symm) hr
  call h₁ hr hR := h.call (h₁.mode hP.symm) hr (hR.mode hP.symm)
  obj h₁ hr hts hR := h.obj (h₁.mode hP.symm) hr hts (hR.mode hP.symm)

theorem OneType.mode (hP : ModeEq P P') (h : OneType P) : OneType P' :=
  fun h₁ h₂ => h (h₁.mode hP.symm) (h₂.mode hP.symm)

end Conds

theorem Defines.mode {P P' : List (Decl S)} (hP : ModeEq P P') {f : Name} {θ : TSubst S}
    {ps : List (Param S)} {τ : Ty S} {B : Body S} :
    Defines P f θ ps τ B → ∃ ps', Defines P' f θ ps' τ B ∧ PEq ps' ps
  | .inl ⟨hm, hθ⟩ => let ⟨ps', hm', hq⟩ := hP.func hm; ⟨ps', .inl ⟨hm', hθ⟩, hq⟩
  | .inr ⟨αs, Qs, τ₀, B₀, σs, hm, hl, hθ, hτ, hB⟩ =>
    let ⟨ps', hm', hq⟩ := hP.func hm; ⟨ps', .inr ⟨αs, Qs, τ₀, B₀, σs, hm', hl, hθ, hτ, hB⟩, hq⟩

theorem Param.erase_ty {p p' : Param S} (h : p.erase = p'.erase) : p.ty = p'.ty :=
  (congrArg Param.ty h : p.erase.ty = p'.erase.ty)

theorem SqRel.mode {θ₁ θ₂ : TSubst S} {ps qs : List (Param S)} (h : SqRel θ₁ θ₂ ps qs) :
    ∀ {ps' qs' : List (Param S)}, PEq ps ps' → PEq qs qs' → SqRel θ₁ θ₂ ps' qs' := by
  induction h with
  | nil =>
    intro ps' qs' hp hq
    cases ps' <;> cases qs' <;> simp_all [PEq]
    exact .nil
  | @cons p q ps qs hh _ ih =>
    intro ps' qs' hp hq
    cases ps' with
    | nil => simp [PEq] at hp
    | cons p' ps' =>
      cases qs' with
      | nil => simp [PEq] at hq
      | cons q' qs' =>
        simp only [PEq, List.map_cons, List.cons.injEq] at hp hq
        have e₁ := Param.erase_ty hp.1
        have e₂ := Param.erase_ty hq.1
        refine .cons ?_ (ih hp.2 hq.2)
        rcases hh with hh | ⟨a, b, ha, hb, hc⟩
        · exact .inl (e₁ ▸ e₂ ▸ hh)
        · exact .inr ⟨a, b, e₁ ▸ ha, e₂ ▸ hb, hc⟩

theorem CoherentSq.mode {P P' : List (Decl S)} (hP : ModeEq P P') (h : CoherentSq P) :
    CoherentSq P' := by
  intro f θ₁ ps₁ τ₁ B₁ θ₂ ps₂ τ₂ B₂ hd₁ hd₂ hsq hne
  obtain ⟨qs₁, hd₁', hq₁⟩ := Defines.mode hP.symm hd₁
  obtain ⟨qs₂, hd₂', hq₂⟩ := Defines.mode hP.symm hd₂
  have e₁ : instTys θ₁ qs₁ = instTys θ₁ ps₁ := hq₁.tySubst θ₁
  have e₂ : instTys θ₂ qs₂ = instTys θ₂ ps₂ := hq₂.tySubst θ₂
  obtain ⟨hr, hv⟩ := h hd₁' hd₂' (hsq.mode hq₁.symm hq₂.symm) (by rw [e₁, e₂]; exact hne)
  refine ⟨hr, fun {vs v₁ v₂} hV hRp hb₁ hb₂ => ?_⟩
  have := @hv vs v₁ v₂
  rw [e₁, e₂, hq₁.bind, hq₂.bind] at this
  exact this (hV.mode hP.symm) hRp (hb₁.mode hP.symm) (hb₂.mode hP.symm)

/-! ## Writing a parameter by reference to const for one by value, or back -/

/-- `τ x` and `const τ& x` exchanged; `const τ x` kept. -/
def Mode.swap : Mode → Mode
  | .val => .cref
  | .cref => .val
  | .const => .const

/-- The mode of a parameter exchanged where `s` selects its name. -/
def Param.swapIf (s : Name → Bool) (p : Param S) : Param S :=
  if s p.name then ⟨p.mode.swap, p.ty, p.name⟩ else p

def CallOp.swap (s : Name → Bool) (c : CallOp S) : CallOp S :=
  ⟨c.ret, c.params.map (Param.swapIf s), c.body⟩

/-- **The declaration with the modes of some parameters exchanged**: of
parameter `x` of the function (template) `f` where `sel f x`, and of
parameter `x` of the call operator of the struct (template) `O` where
`sel O x`.  The choice reads only names, so that every declaration of `f`,
and every instance of it, is changed alike. -/
def Decl.swap (sel : Name → Name → Bool) : Decl S → Decl S
  | .func h τ f ps B => .func h τ f (ps.map (Param.swapIf (sel f))) B
  | .struct h O fs c => .struct h O fs (c.map (CallOp.swap (sel O)))
  | .concept αs C Qs => .concept αs C Qs

def Item.swap (sel : Name → Name → Bool) : Item S → Item S
  | .decl d => .decl (d.swap sel)
  | .test t => .test t

/-- The program with those modes exchanged. -/
def Program.swap (sel : Name → Name → Bool) (p : Program S) : Program S :=
  ⟨p.items.map (Item.swap sel)⟩

section Swap
variable (sel : Name → Name → Bool)

theorem Mode.swap_swap (m : Mode) : m.swap.swap = m := by cases m <;> rfl

theorem Param.swapIf_swapIf (s : Name → Bool) (p : Param S) : (p.swapIf s).swapIf s = p := by
  unfold Param.swapIf
  by_cases h : s p.name = true
  · simp [h, Mode.swap_swap]
  · simp [h]

theorem Param.map_swapIf_swapIf (s : Name → Bool) (ps : List (Param S)) :
    (ps.map (Param.swapIf s)).map (Param.swapIf s) = ps := by
  simp [List.map_map, Function.comp_def, Param.swapIf_swapIf]

theorem Param.erase_swapIf (s : Name → Bool) (p : Param S) : (p.swapIf s).erase = p.erase := by
  unfold Param.swapIf; split <;> rfl

theorem PEq.swap (s : Name → Bool) (ps : List (Param S)) : PEq (ps.map (Param.swapIf s)) ps := by
  simp [PEq, List.map_map, Function.comp_def, Param.erase_swapIf]

theorem Param.swapIf_subst (s : Name → Bool) (θ : TSubst S) (p : Param S) :
    (p.subst θ).swapIf s = (p.swapIf s).subst θ := by
  unfold Param.swapIf Param.subst; split <;> rfl

theorem CallOp.swap_swap (s : Name → Bool) (c : CallOp S) : (c.swap s).swap s = c := by
  simp [CallOp.swap, Function.comp_def, Param.swapIf_swapIf]

theorem Decl.swap_swap (d : Decl S) : (d.swap sel).swap sel = d := by
  cases d with
  | func => simp [Decl.swap, Function.comp_def, Param.swapIf_swapIf]
  | struct h O fs c => cases c <;> simp [Decl.swap, CallOp.swap_swap]
  | concept => rfl

theorem Decl.erase_swap (d : Decl S) : (d.swap sel).erase = d.erase := by
  cases d with
  | func => simp [Decl.swap, Decl.erase, List.map_map, Function.comp_def, Param.erase_swapIf]
  | struct h O fs c =>
    cases c <;> simp [Decl.swap, Decl.erase, CallOp.swap, CallOp.erase, List.map_map,
      Function.comp_def, Param.erase_swapIf]
  | concept => rfl

theorem Decl.swap_subst (θ : TSubst S) (d : Decl S) : (d.subst θ).swap sel = (d.swap sel).subst θ := by
  cases d with
  | func => simp [Decl.swap, Decl.subst, List.map_map, Function.comp_def, Param.swapIf_subst]
  | struct h O fs c =>
    cases c <;> simp [Decl.swap, Decl.subst, CallOp.swap, CallOp.subst, List.map_map,
      Function.comp_def, Param.swapIf_subst]
  | concept => rfl

/-- Exchanging the modes commutes with taking an instance. -/
theorem Decl.inst_swap (σs : List (Ty S)) (d : Decl S) :
    (d.inst σs).map (Decl.swap sel) = (d.swap sel).inst σs := by
  cases d with
  | concept => rfl
  | func h τ f ps B =>
    cases h with
    | none => rfl
    | some h =>
      show _ = Decl.inst σs (Decl.func (some h) τ f (ps.map (Param.swapIf (sel f))) B)
      by_cases hl : σs.length = h.params.length
      · simp only [Decl.inst, hl, ite_true, Option.map_some]
        exact congrArg some (Decl.swap_subst sel _ (.func none τ f ps B))
      · simp only [Decl.inst, hl, ite_false, Option.map_none]
  | struct h O fs c =>
    cases h with
    | none => rfl
    | some h =>
      show _ = Decl.inst σs (Decl.struct (some h) O fs (c.map (CallOp.swap (sel O))))
      by_cases hl : σs.length = h.params.length
      · simp only [Decl.inst, hl, ite_true, Option.map_some]
        exact congrArg some (Decl.swap_subst sel _ (.struct none O fs c))
      · simp only [Decl.inst, hl, ite_false, Option.map_none]

theorem map_swap_swap (P : List (Decl S)) : (P.map (Decl.swap sel)).map (Decl.swap sel) = P := by
  simp [List.map_map, Function.comp_def, Decl.swap_swap]

theorem mem_swap {P : List (Decl S)} {d : Decl S} : d ∈ P.map (Decl.swap sel) ↔ d.swap sel ∈ P := by
  constructor
  · intro h; obtain ⟨d₀, h₀, rfl⟩ := List.mem_map.1 h; rw [Decl.swap_swap]; exact h₀
  · intro h; have := List.mem_map_of_mem (f := Decl.swap sel) h; rwa [Decl.swap_swap] at this

theorem modeEq_swap (P : List (Decl S)) : ModeEq (P.map (Decl.swap sel)) P := by
  simp [ModeEq, List.map_map, Function.comp_def, Decl.erase_swap]

theorem Item.decls_swap : ∀ is : List (Item S),
    Item.decls (is.map (Item.swap sel)) = (Item.decls is).map (Decl.swap sel)
  | [] => rfl
  | .decl d :: is => by simp [Item.decls, Item.swap, Item.decls_swap is]
  | .test _ :: is => by simp [Item.decls, Item.swap, Item.decls_swap is]

theorem Item.tests_swap : ∀ is : List (Item S), Item.tests (is.map (Item.swap sel)) = Item.tests is
  | [] => rfl
  | .decl _ :: is => by simp [Item.tests, Item.swap, Item.tests_swap is]
  | .test _ :: is => by simp [Item.tests, Item.swap, Item.tests_swap is]

theorem Program.decls_swap (p : Program S) : (p.swap sel).decls = p.decls.map (Decl.swap sel) :=
  Item.decls_swap sel p.items

theorem Program.modeEq_swap (p : Program S) : p.ModeEq (p.swap sel) := by
  simp only [Program.ModeEq, Program.swap, List.map_map]
  congr 1; funext i; cases i <;> simp [Item.swap, Item.erase, Decl.erase_swap]

theorem Program.swap_swap (p : Program S) : (p.swap sel).swap sel = p := by
  obtain ⟨is⟩ := p
  simp only [Program.swap, List.map_map, Program.mk.injEq]
  conv => rhs; rw [← List.map_id is]
  congr 1; funext i; cases i <;> simp [Item.swap, Decl.swap_swap]

/-! ### The conditions on overloads -/

variable {sel}

theorem Picks.swap {P : List (Decl S)} {f : Name} {ts : List (Ty S)} {ps : List (Param S)} {B : Body S}
    (h : Picks (P.map (Decl.swap sel)) f ts ps B) : Picks P f ts (ps.map (Param.swapIf (sel f))) B := by
  rcases h with ⟨τ, hm, hts⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, hts⟩
  · exact .inl ⟨τ, (mem_swap sel).1 hm, hts.trans (PEq.swap _ ps).ty.symm⟩
  · refine .inr ⟨h, τ₀, ps₀.map (Param.swapIf (sel f)), B₀, σs, τ, (mem_swap sel).1 hm, ?_,
      hts.trans (PEq.swap _ ps).ty.symm⟩
    have := Decl.inst_swap sel σs (.func (some h) τ₀ f ps₀ B₀)
    rw [hi] at this
    exact this.symm

theorem Coherent.swap {P : List (Decl S)} (hC : Coherent P) : Coherent (P.map (Decl.swap sel)) := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h₁ h₂ hne hV hb₁ hb₂
  refine hC h₁.swap h₂.swap ?_ (hV.mode (modeEq_swap sel P)) ?_ ?_
  · intro heq
    apply hne
    simp only [Prod.mk.injEq] at heq ⊢
    refine ⟨?_, heq.2⟩
    have := congrArg (List.map (Param.swapIf (sel f))) heq.1
    simpa [Function.comp_def, Param.swapIf_swapIf] using this
  · rw [(PEq.swap _ ps₁).bind]; exact hb₁.mode (modeEq_swap sel P)
  · rw [(PEq.swap _ ps₂).bind]; exact hb₂.mode (modeEq_swap sel P)

theorem Unique3.swap {P : List (Decl S)} (hU : Unique3 P) : Unique3 (P.map (Decl.swap sel)) where
  struct {h h' O fs fs' c c'} h₁ h₂ := by
    obtain ⟨e₁, e₂, e₃⟩ := hU.struct ((mem_swap sel).1 h₁) ((mem_swap sel).1 h₂)
    refine ⟨e₁, e₂, ?_⟩
    have := congrArg (Option.map (CallOp.swap (sel O))) e₃
    simpa [Option.map_map, Function.comp_def, CallOp.swap_swap] using this
  concept h₁ h₂ := hU.concept ((mem_swap sel).1 h₁) ((mem_swap sel).1 h₂)

theorem Viable.swap {P : List (Decl S)} {f : Name} {ts : List (Ty S)} {c : Cand S}
    (h : Viable P f ts c) : Viable (P.map (Decl.swap sel)) f ts (c.1.swap sel, c.2) := by
  obtain ⟨hm, hc⟩ := h
  refine ⟨(mem_swap sel).2 (by rw [Decl.swap_swap]; exact hm), ?_⟩
  rcases hc with ⟨τ, ps, B, h₁, h₂, h₃⟩ | ⟨h, τ, ps, B, h₁, h₂, h₃, h₄⟩
  · exact .inl ⟨τ, ps.map (Param.swapIf (sel f)), B, by rw [h₁]; rfl, h₂,
      h₃.trans (PEq.swap _ ps).ty.symm⟩
  · refine .inr ⟨h, τ, ps.map (Param.swapIf (sel f)), B, by rw [h₁]; rfl, h₂,
      h₃.mode (modeEq_swap sel P).symm, h₄.trans ((PEq.swap _ ps).subst _).ty.symm⟩

/-- **The ranking carried over**: a candidate of the new program is ranked as
the candidate of the program it comes from. -/
def Ranking.swap (sel : Name → Name → Bool) {P P' : List (Decl S)} (R : Ranking P) : Ranking P' where
  better f ts a b := R.better f ts (a.1.swap sel, a.2) (b.1.swap sel, b.2)
  asymm h := R.asymm h

theorem OneBest.swap {P P' : List (Decl S)} (hP' : P' = P.map (Decl.swap sel)) {R : Ranking P}
    {R' : Ranking P'}
    (hR : ∀ f ts a b, R'.better f ts a b ↔ R.better f ts (a.1.swap sel, a.2) (b.1.swap sel, b.2))
    (hB : OneBest R) : OneBest R' := by
  subst hP'
  intro f ts ⟨c, hc⟩
  have hc' := hc.swap (sel := sel)
  rw [map_swap_swap] at hc'
  obtain ⟨c₀, hv₀, hb₀⟩ := hB f ts ⟨_, hc'⟩
  refine ⟨(c₀.1.swap sel, c₀.2), hv₀.swap, fun c' hc'' hne => ?_⟩
  rw [hR, Decl.swap_swap]
  have hv := hc''.swap (sel := sel)
  rw [map_swap_swap] at hv
  refine hb₀ _ hv fun heq => hne ?_
  rw [← heq]; simp [Decl.swap_swap]

end Swap

/-! ## Clause 1b: the one condition that reads the modes -/

section Cond

theorem Body.Cond.mono : ∀ (B : Body S) {ro ro' : List Name}, (∀ x ∈ ro', x ∈ ro) →
    B.Cond ro → B.Cond ro'
  | .decl _ _ _ B, _, _, hs, h =>
    ⟨h.1, Body.Cond.mono B (fun y hy => by
      simp only [List.mem_filter, decide_eq_true_eq] at hy ⊢; exact ⟨hs y hy.1, hy.2⟩) h.2⟩
  | .ret _, _, _, _, h => h
  | .ite _ _ _, _, _, _, h => h
  | .loop _ _ _ x, _, _, hs, h => ⟨fun hx => h.1 (hs x hx), h.2⟩

theorem Body.Cond.union : ∀ (B : Body S) {ro₁ ro₂ : List Name}, B.Cond ro₁ → B.Cond ro₂ →
    B.Cond (ro₁ ++ ro₂)
  | .decl _ _ _ B, _, _, h₁, h₂ => ⟨h₁.1, by rw [List.filter_append]; exact Body.Cond.union B h₁.2 h₂.2⟩
  | .ret _, _, _, h, _ => h
  | .ite _ _ _, _, _, h, _ => h
  | .loop _ _ _ _, _, _, h₁, h₂ => ⟨by simp only [List.mem_append, not_or]; exact ⟨h₁.1, h₂.1⟩, h₁.2⟩

theorem mem_readOnly {ps : List (Param S)} {x : Name} :
    x ∈ readOnly ps ↔ ∃ p ∈ ps, p.mode ≠ .val ∧ p.name = x := by
  simp only [readOnly, List.mem_map, List.mem_filter, decide_eq_true_eq, and_assoc]

theorem swapIf_mode_of {s : Name → Bool} {p : Param S} (hs : ¬ s p.name = true) :
    p.swapIf s = p := by simp [Param.swapIf, hs]

theorem readOnly_swap_sub (s : Name → Bool) (ps : List (Param S)) :
    ∀ x ∈ readOnly (ps.map (Param.swapIf s)), x ∈ readOnly ps ++ (ps.map Param.name).filter s := by
  intro x hx
  obtain ⟨q, hq, hm, rfl⟩ := mem_readOnly.1 hx
  obtain ⟨p, hp, rfl⟩ := List.mem_map.1 hq
  rw [List.mem_append, mem_readOnly]
  by_cases hs : s p.name = true
  · have hn : (p.swapIf s).name = p.name := by unfold Param.swapIf; split <;> rfl
    rw [hn]
    exact .inr (List.mem_filter.2 ⟨List.mem_map_of_mem hp, hs⟩)
  · rw [swapIf_mode_of hs] at hm ⊢
    exact .inl ⟨p, hp, hm, rfl⟩

theorem readOnly_swap_of_ro (s : Name → Bool) (ps : List (Param S))
    (hv : ∀ p ∈ ps, s p.name = true → p.mode ≠ .val) :
    ∀ x ∈ readOnly (ps.map (Param.swapIf s)), x ∈ readOnly ps := by
  intro x hx
  obtain ⟨q, hq, hm, rfl⟩ := mem_readOnly.1 hx
  obtain ⟨p, hp, rfl⟩ := List.mem_map.1 hq
  rw [mem_readOnly]
  by_cases hs : s p.name = true
  · exact ⟨p, hp, hv p hp hs, by simp [Param.swapIf, hs]⟩
  · rw [swapIf_mode_of hs] at hm ⊢
    exact ⟨p, hp, hm, rfl⟩

/-- The body of a declaration assigns no parameter that `sel` selects, as
clause 1b reads "assign": it meets the clause with those names read only. -/
def Decl.Keeps (sel : Name → Name → Bool) : Decl S → Prop
  | .func _ _ f ps B => B.Cond ((ps.map Param.name).filter (sel f))
  | .struct _ O _ (some c) => c.body.Cond ((c.params.map Param.name).filter (sel O))
  | _ => True

/-- The parameters of a declaration that `sel` selects. -/
def Decl.selected (sel : Name → Name → Bool) : Decl S → List (Param S)
  | .func _ _ f ps _ => ps.filter fun p => sel f p.name
  | .struct _ O _ (some c) => c.params.filter fun p => sel O p.name
  | _ => []

/-- **Writing `const τ& x` for `τ x` meets clause 1b where the body does not
assign `x`.** -/
theorem Decl.cond_swap (sel : Name → Name → Bool) {d : Decl S} (hC : d.Cond) (hK : d.Keeps sel) :
    (d.swap sel).Cond := by
  cases d with
  | func h τ f ps B =>
    exact Body.Cond.mono B (readOnly_swap_sub _ ps) (Body.Cond.union B hC hK)
  | struct h O fs c =>
    cases c with
    | none => trivial
    | some c =>
      show c.body.Cond (readOnly (c.params.map (Param.swapIf (sel O))) ++ fs.map Prod.snd)
      refine Body.Cond.mono c.body (ro := (readOnly c.params ++ fs.map Prod.snd) ++
        (c.params.map Param.name).filter (sel O)) ?_ (Body.Cond.union c.body hC hK)
      intro x hx
      rcases List.mem_append.1 hx with hx | hx
      · rcases List.mem_append.1 (readOnly_swap_sub _ c.params x hx) with hx | hx <;> simp [hx]
      · simp [hx]
  | concept => trivial

/-- **Writing `τ x` for `const τ& x` always meets clause 1b**: where no
selected parameter is by value, the parameters read only after the change are
among those before. -/
theorem Decl.cond_swap_of_ro (sel : Name → Name → Bool) {d : Decl S} (hC : d.Cond)
    (hv : ∀ p ∈ d.selected sel, p.mode ≠ .val) : (d.swap sel).Cond := by
  cases d with
  | func h τ f ps B =>
    refine Body.Cond.mono B (readOnly_swap_of_ro _ ps fun p hp hs => hv p ?_) hC
    simp [Decl.selected, hp, hs]
  | struct h O fs c =>
    cases c with
    | none => trivial
    | some c =>
      show c.body.Cond (readOnly (c.params.map (Param.swapIf (sel O))) ++ fs.map Prod.snd)
      refine Body.Cond.mono c.body ?_ hC
      have hr := readOnly_swap_of_ro (sel O) c.params fun p hp hs => hv p (by
        simp [Decl.selected, hp, hs])
      intro x hx
      rcases List.mem_append.1 hx with hx | hx
      · exact List.mem_append_left _ (hr x hx)
      · exact List.mem_append_right _ hx
  | concept => trivial

end Cond

/-! ## Admission -/

/-- **An admitted program stays admitted with the modes of some parameters
exchanged**, at the ranking carried over, where its bodies meet clause 1b:
every other condition of Table `tab:kernel-conditions` reads the parameters
only by their types and names.  Stated for any `p'` and `R'` that are the
exchanged program and ranking, so that it also gives the way back. -/
theorem Program.admitted_swap (sel : Name → Name → Bool) {p p' : Program S} (hp : p' = p.swap sel)
    {R : Ranking p.decls} {R' : Ranking p'.decls}
    (hR : ∀ f ts a b, R'.better f ts a b ↔ R.better f ts (a.1.swap sel, a.2) (b.1.swap sel, b.2))
    (H : p.admitted R) (hC : ∀ d ∈ p'.decls, d.Cond) : p'.admitted R' := by
  subst hp
  have hE := Program.modeEq_swap sel p
  have hD := Program.decls_swap sel p
  have hM : Featherweight.ModeEq (p.swap sel).decls p.decls := hD ▸ Featherweight.modeEq_swap sel p.decls
  refine ⟨(Program.ok_iff hE).1 H.ok, hC, ?_, ?_, ItemsSat.mode rfl hE H.sat, ?_,
    ItemsReq.mode rfl hE H.req, ?_, hD ▸ H.unique.swap, OneBest.swap hD hR H.oneBest,
    OneType.mode hM.symm H.oneType, ?_, hD ▸ Coherent.swap H.coherent,
    CoherentSq.mode hM.symm H.coherentSq⟩
  · show ∀ t ∈ Item.tests (p.items.map (Item.swap sel)), t.Guarded []
    rw [Item.tests_swap]; exact H.guarded
  · intro d hd
    obtain ⟨d₀, hd₀, he⟩ := hM.mem hd
    rw [← Decl.fresh_erase, ← he, Decl.fresh_erase]; exact H.fresh d₀ hd₀
  · intro d hd
    obtain ⟨d₀, hd₀, he⟩ := hM.mem hd
    rw [← Decl.deducible_erase, ← he, Decl.deducible_erase]; exact H.deducible d₀ hd₀
  · intro d hd g hg
    obtain ⟨d₀, hd₀, he⟩ := hM.mem hd
    rw [← Decl.reqCalls_erase, ← he, Decl.reqCalls_erase]
    rw [← Decl.fname_erase, ← he, Decl.fname_erase] at hg
    exact H.noSelf d₀ hd₀ g hg
  · intro d hd h hh
    obtain ⟨d₀, hd₀, he⟩ := hM.mem hd
    rw [← Decl.header_erase, ← he, Decl.header_erase] at hh
    exact (H.oneReq d₀ hd₀ h hh).mode hM.symm

/-- **Admitted exactly when the program with the modes exchanged is**, where
both meet clause 1b. -/
theorem Program.admitted_swap_iff (sel : Name → Name → Bool) {p : Program S} {R : Ranking p.decls}
    (hC : ∀ d ∈ p.decls, d.Cond) (hC' : ∀ d ∈ (p.swap sel).decls, d.Cond) :
    (p.swap sel).admitted (R.swap sel) ↔ p.admitted R :=
  ⟨fun H => Program.admitted_swap sel (Program.swap_swap sel p).symm
      (fun _ _ a b => by show _ ↔ R.better _ _ _ _; rw [Decl.swap_swap, Decl.swap_swap]) H hC,
   fun H => Program.admitted_swap sel rfl (fun _ _ _ _ => Iff.rfl) H hC'⟩

/-! ## The machine -/

namespace Objects

/-- **The machine gives the same values** in declarations that differ in
modes, from any frame and store that hold the environment, at every choice:
a reference parameter binds to the object of an lvalue argument and a value
parameter to a copy (`RArg`), and either way the value read is the
argument's (`run_iff` with `eval_iff`). -/
theorem run_iff_modeEq (C : Choice S) {lt : S.V → S.V → Bool} {P P' : List (Decl S)}
    (hP : ModeEq P P') (hc : ∀ d ∈ P, d.Cond ∧ declNamed d) (hc' : ∀ d ∈ P', d.Cond ∧ declNamed d)
    (hlt : Counter S lt) {ρ : Frame} {cb : Nat} {σ : Store S} {η : Env S} (hh : Holds ρ σ η)
    (hl : Live ρ σ.length) (e : Expr S) (v : Value S) :
    (∃ σ', Run C lt P ρ cb σ e v σ') ↔ (∃ σ', Run C lt P' ρ cb σ e v σ') :=
  (run_iff C hc hlt hh hl e v).symm.trans ((eval_iff hP).trans (run_iff C hc' hlt hh hl e v))

/-- **In two admitted programs that differ in the modes exchanged**, a test
has the same values in the machine. -/
theorem run_swap (C : Choice S) {lt : S.V → S.V → Bool} (sel : Name → Name → Bool) {p : Program S}
    {R : Ranking p.decls} {R' : Ranking (p.swap sel).decls} (H : p.admitted R)
    (H' : (p.swap sel).admitted R') (hlt : Counter S lt) (e : Expr S) (v : Value S) :
    (∃ σ', Run C lt p.decls [] 0 [] e v σ') ↔ (∃ σ', Run C lt (p.swap sel).decls [] 0 [] e v σ') :=
  (machine_admitted C H (fun _ h => h) hlt e v).symm.trans
    ((Program.eval_iff (Program.modeEq_swap sel p)).trans (machine_admitted C H' (fun _ h => h) hlt e v))

end Objects

/-! ## Listings 1 and 3 -/

namespace Listings
open Four

/-- `flip` of Listing 1 with `byte x`:
`constexpr byte flip(byte x) { return ~x; }`. -/
def flipValD : Decl S4 := .func none tByte "flip" [val tByte "x"] (.ret (.un .compl (var "x")))
abbrev listing1Val : Program S4 := ⟨[.decl litD, .decl flipValD, .test flipTest]⟩

/-- The choice of parameter `x` of `flip`. -/
def selFlip (f x : Name) : Bool := f == "flip" && x == "x"

theorem listing1_swap : listing1.swap selFlip = listing1Val := by
  simp [Program.swap, Item.swap, Decl.swap, flipD, flipValD, litD, Param.swapIf, selFlip, Mode.swap]

theorem listing1Val_ok : listing1Val.ok :=
  listing1_swap ▸ (Program.ok_iff (Program.modeEq_swap selFlip listing1)).1 listing1_ok

theorem listing1Val_holds : listing1Val.holds :=
  listing1_swap ▸ (Program.holds_iff (Program.modeEq_swap selFlip listing1)).1 listing1_holds

/-- **`flip` with `byte x` is admitted**, at the ranking carried over from
Listing 1, and gives the same values as `flip` with `const byte& x`. -/
theorem listing1Val_admitted : listing1Val.admitted (Ranking.swap selFlip (funFirst listing1.decls)) :=
  Program.admitted_swap selFlip listing1_swap.symm (fun _ _ _ _ => Iff.rfl) listing1_admitted (by
    simp only [Program.decls, Item.decls]
    refine fa_cons ?_ (fa_cons ?_ fa_nil)
    · simp [Decl.Cond, Body.Cond, Expr.Guarded, litD]
    · simp [Decl.Cond, Body.Cond, Expr.Guarded, flipValD])

theorem listing1Val_eval (e : Expr S4) (v : Value S4) :
    Eval listing1.decls [] e v ↔ Eval listing1Val.decls [] e v :=
  listing1_swap ▸ Program.eval_iff (Program.modeEq_swap selFlip listing1)

/-- The choice of parameter `x` of `times`. -/
def selTimes (f x : Name) : Bool := f == "times" && x == "x"

/-- **`times` of Listing 3 with `const T& x` does not meet clause 1b**: its
loop assigns `x`.  So Listing 3 with that parameter is admitted at no
ranking; in C++ the assignment to a reference to const is ill-formed
([expr.ass]/1, "a modifiable lvalue"). -/
theorem times_cref_not_cond : ¬ (timesD.swap selTimes).Cond := by
  simp [Decl.swap, Decl.Cond, timesD, Body.Cond, readOnly, Param.swapIf, selTimes, Mode.swap]

theorem listing3_cref_not_admitted (R : Ranking (listing3.swap selTimes).decls) :
    ¬ (listing3.swap selTimes).admitted R := fun H =>
  times_cref_not_cond (H.cond _ (by
    rw [Program.decls_swap]; exact List.mem_map_of_mem (by simp [Program.decls, Item.decls])))

end Listings

end Jlt.Featherweight
