import Jlt.Featherweight

/-!
# Total functions, for programs without templates

Theorem `thm:fjlt:functions` of the paper (`sections/2-fjlt.tex`), for the
calculus of `Jlt.Featherweight`, restricted to programs with no template: no
function template, no struct template and no concept (`TemplateFree`).  The
restriction is a predicate on the program; the calculus is unchanged.

* `VTy P v τ`: the value `v` has the type `τ`, relative to the declarations
  `P`; `Agree P η Γ`: every variable of `Γ` has a value of its type in `η`.
* `det_body`: evaluation is deterministic, given `Unique` (no two functions
  of one name and one list of parameter types, no two structs of one name).
* `prog_e`, `prog_body`: a typed expression or body in an agreeing
  environment has a value of its type.  The guard of an operator with no value
  at zero enters through `GOK`, which says that each divisor the guards name
  has a value at which the test said "not zero".
* `decls_total`: by induction over the declarations, each function and each
  call operator is total, since a definition calls only the definitions
  before it.
* `total_functions`, `total_call_operators`, `tests_total`: the theorems.

Evaluation and the values are taken in the whole list of declarations `Pf`;
typing in the declarations `P` before a definition.  `Unique Pf` makes the
declaration that E-Call or E-Mem finds in `Pf` the one that T-Call or T-Mem
found in `P`.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## The restriction and the hypotheses -/

/-- A declaration that is no template and no concept. -/
def Decl.TemplateFree : Decl S → Prop
  | .func none _ _ _ _ => True
  | .struct none _ _ _ => True
  | _ => False

/-- No template, no struct template, no concept. -/
def TemplateFree (P : List (Decl S)) : Prop := ∀ d ∈ P, d.TemplateFree

theorem TemplateFree.no_func {P : List (Decl S)} (hF : TemplateFree P) {h : Header S} {τ : Ty S}
    {f : Name} {ps : List (Param S)} {B : Body S} (hm : Decl.func (some h) τ f ps B ∈ P) : False :=
  hF _ hm

theorem TemplateFree.no_struct {P : List (Decl S)} (hF : TemplateFree P) {h : Header S} {O : Name}
    {fs : List (Ty S × Name)} {c : Option (CallOp S)} (hm : Decl.struct (some h) O fs c ∈ P) : False :=
  hF _ hm

theorem TemplateFree.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) (hF : TemplateFree Q) :
    TemplateFree P := fun d hd => hF d (hs d hd)

/-- C++ forbids defining one function twice, or one class twice
([basic.def.odr]/1): two functions of one name and one list of parameter
types are one declaration, and so are two structs of one name. -/
structure Unique (P : List (Decl S)) : Prop where
  func : ∀ {τ τ' : Ty S} {f : Name} {ps ps' : List (Param S)} {B B' : Body S},
    Decl.func none τ f ps B ∈ P → Decl.func none τ' f ps' B' ∈ P →
    ps.map Param.ty = ps'.map Param.ty → τ = τ' ∧ ps = ps' ∧ B = B'
  struct : ∀ {h h' : Option (Header S)} {O : Name} {fs fs' : List (Ty S × Name)}
    {c c' : Option (CallOp S)},
    Decl.struct h O fs c ∈ P → Decl.struct h' O fs' c' ∈ P → h = h' ∧ fs = fs' ∧ c = c'

theorem Unique.mono {P Q : List (Decl S)} (hs : ∀ d, d ∈ P → d ∈ Q) (hU : Unique Q) : Unique P :=
  ⟨fun h1 h2 he => hU.func (hs _ h1) (hs _ h2) he, fun h1 h2 => hU.struct (hs _ h1) (hs _ h2)⟩

/-- A list of one declaration has no two. -/
theorem unique_single (d : Decl S) : Unique [d] := by
  constructor
  · intro τ τ' f ps ps' B B' h1 h2 _
    simp only [List.mem_singleton] at h1 h2
    have h := h1.trans h2.symm
    injection h with _ hτ _ hps hB
    exact ⟨hτ, hps, hB⟩
  · intro h h' O fs fs' c c' h1 h2
    simp only [List.mem_singleton] at h1 h2
    have e := h1.trans h2.symm
    injection e with hh _ hfs hc
    exact ⟨hh, hfs, hc⟩

/-- Under no constraint nothing is named. -/
theorem names_nil' {P : List (Decl S)} {Q : Constr S} (h : Names P [] Q) : False := by
  induction h with
  | here h => exact nomatch h
  | unfold _ _ _ _ ih => exact ih

/-- The cases a template-free program does not have: T-Req under no
constraint, and a template found among the declarations. -/
macro "tf_elim" : tactic => `(tactic| first
  | (exfalso; exact names_nil' (by assumption))
  | (exfalso; exact TemplateFree.no_func ‹TemplateFree _› (by assumption))
  | (exfalso; exact TemplateFree.no_struct ‹TemplateFree _› (by assumption)))

/-! ## Values at a type -/

mutual
/-- `v : τ`: an atom's value at its atom, a tuple at a struct whose fields it
fills. -/
inductive VTy (P : List (Decl S)) : Value S → Ty S → Prop
  | atom {c : S.V} {b : S.A} : S.atomOf c = b → VTy P (.atom c) (.atom b)
  | tuple {vs : List (Value S)} {O : Name} {fs : List (Ty S × Name)} {c : Option (CallOp S)} :
      Decl.struct none O fs c ∈ P → VTys P vs (fs.map Prod.fst) → VTy P (.tuple vs) (.str O)
/-- `vᵢ : τᵢ` for each `i`. -/
inductive VTys (P : List (Decl S)) : List (Value S) → List (Ty S) → Prop
  | nil : VTys P [] []
  | cons {v : Value S} {vs : List (Value S)} {τ : Ty S} {τs : List (Ty S)} :
      VTy P v τ → VTys P vs τs → VTys P (v :: vs) (τ :: τs)
end

/-- The environment `η` agrees with the context `Γ`. -/
def Agree (P : List (Decl S)) (η : Env S) (Γ : Ctx S) : Prop :=
  ∀ x τ, Γ.lookup x = some τ → ∃ v, η.lookup x = some v ∧ VTy P v τ

theorem vty_atom {P : List (Decl S)} {v : Value S} {b : S.A} (h : VTy P v (.atom b)) :
    ∃ c, v = .atom c ∧ S.atomOf c = b := by
  cases h with
  | atom hc => exact ⟨_, rfl, hc⟩

theorem vty_str {P : List (Decl S)} {v : Value S} {O : Name} (h : VTy P v (.str O)) :
    ∃ vs fs c, v = .tuple vs ∧ Decl.struct none O fs c ∈ P ∧ VTys P vs (fs.map Prod.fst) := by
  cases h with
  | tuple hm hvs => exact ⟨_, _, _, rfl, hm, hvs⟩

theorem lookup_cons {β : Type} (x k : Name) (b : β) (l : List (Name × β)) :
    ((k, b) :: l).lookup x = if x = k then some b else l.lookup x := by
  simp only [List.lookup]
  cases h : (x == k) <;> simp_all

theorem agree_nil (P : List (Decl S)) (η : Env S) : Agree P η [] := fun _ _ h => nomatch h

theorem agree_cons {P : List (Decl S)} {η : Env S} {Γ : Ctx S} {x : Name} {v : Value S} {τ : Ty S}
    (hA : Agree P η Γ) (hv : VTy P v τ) : Agree P ((x, v) :: η) ((x, τ) :: Γ) := by
  intro y σ hy
  rw [lookup_cons] at hy ⊢
  by_cases e : y = x
  · simp only [e, ite_true, Option.some.injEq] at hy ⊢
    exact ⟨v, rfl, hy ▸ hv⟩
  · simp only [e, ite_false] at hy ⊢
    exact hA y σ hy

theorem agree_set {P : List (Decl S)} {η : Env S} {Γ : Ctx S} {x : Name} {v : Value S} {τ : Ty S}
    (hA : Agree P η Γ) (hx : Γ.lookup x = some τ) (hv : VTy P v τ) : Agree P ((x, v) :: η) Γ := by
  intro y σ hy
  rw [lookup_cons]
  by_cases e : y = x
  · subst e
    rw [hx] at hy
    simp only [ite_true]
    exact ⟨v, rfl, Option.some.inj hy ▸ hv⟩
  · simp only [e, ite_false]
    exact hA y σ hy

theorem agree_zip {P : List (Decl S)} {η : Env S} {Γ : Ctx S} (xs : List Name) :
    ∀ {vs : List (Value S)} {ts : List (Ty S)}, VTys P vs ts → Agree P η Γ →
      Agree P (xs.zip vs ++ η) (xs.zip ts ++ Γ) := by
  induction xs with
  | nil => intro vs ts _ hA; simpa using hA
  | cons x xs ih =>
    intro vs ts hv hA
    cases hv with
    | nil => simpa using hA
    | cons hv hvs => exact agree_cons (ih hvs hA) hv

theorem ctx_eq (ps : List (Param S)) : ctx ps = (ps.map Param.name).zip (ps.map Param.ty) := by
  induction ps with
  | nil => rfl
  | cons p ps ih => simp [ctx] at ih ⊢; exact ih

theorem fieldCtx_eq (fs : List (Ty S × Name)) :
    fieldCtx fs = (fs.map Prod.snd).zip (fs.map Prod.fst) := by
  induction fs with
  | nil => rfl
  | cons f fs ih => simp [fieldCtx] at ih ⊢; exact ih

theorem agree_params {P : List (Decl S)} {ps : List (Param S)} {vs : List (Value S)}
    (hv : VTys P vs (ps.map Param.ty)) : Agree P (bindParams ps vs) (ctx ps) := by
  have h := agree_zip (ps.map Param.name) hv (agree_nil P [])
  rw [ctx_eq]
  simpa [bindParams] using h

theorem agree_call {P : List (Decl S)} {ps : List (Param S)} {vs : List (Value S)}
    {fs : List (Ty S × Name)} {ws : List (Value S)}
    (hv : VTys P vs (ps.map Param.ty)) (hw : VTys P ws (fs.map Prod.fst)) :
    Agree P (bindParams ps vs ++ bindFields fs ws) (ctx ps ++ fieldCtx fs) := by
  have hf := agree_zip (fs.map Prod.snd) hw (agree_nil P [])
  simp only [List.append_nil] at hf
  rw [ctx_eq, fieldCtx_eq]
  exact agree_zip (ps.map Param.name) hv hf

/-- The field `y` of a tuple of the struct's field types. -/
theorem field_val {P : List (Decl S)} {y : Name} {τ : Ty S} :
    ∀ {fs : List (Ty S × Name)} {vs : List (Value S)}, fieldTy fs y = some τ →
      VTys P vs (fs.map Prod.fst) → ∃ k v, fieldIdx fs y = some k ∧ vs[k]? = some v ∧ VTy P v τ
  | [], _, hf, _ => nomatch hf
  | f :: fs, _, hf, hv => by
    cases hv with
    | cons hv0 hvs =>
      by_cases e : f.2 = y
      · simp only [fieldTy, e, ite_true, Option.some.injEq] at hf
        subst hf
        exact ⟨0, _, by simp [fieldIdx, e], rfl, hv0⟩
      · simp only [fieldTy, e, ite_false] at hf
        obtain ⟨k, v, hk, hvk, hvt⟩ := field_val hf hvs
        exact ⟨k + 1, v, by simp [fieldIdx, e, hk], by simpa using hvk, hvt⟩

/-- The counter is a `size_t`. -/
theorem index_size (k : Nat) : S.atomOf (S.index k) = S.size := by
  induction k with
  | zero => exact S.zero_size
  | succ k ih => exact S.inc_size _ ih

/-- A sequence built one step at a time: the values of a loop. -/
theorem seq_exists {α : Type} {Q : α → Prop} {R : Nat → α → α → Prop} (a : α) (ha : Q a)
    (h : ∀ k x, Q x → ∃ y, R k x y ∧ Q y) :
    ∃ w : Nat → α, w 0 = a ∧ ∀ k, Q (w k) ∧ R k (w k) (w (k + 1)) := by
  let f : Nat → {x // Q x} := fun n =>
    Nat.rec ⟨a, ha⟩ (fun k x => ⟨Classical.choose (h k x.1 x.2), (Classical.choose_spec (h k x.1 x.2)).2⟩) n
  refine ⟨fun n => (f n).1, rfl, fun k => ⟨(f k).2, ?_⟩⟩
  exact (Classical.choose_spec (h k (f k).1 (f k).2)).1

/-! ## Determinism -/

mutual
theorem det_e {Pf : List (Decl S)} (hU : Unique Pf) (hF : TemplateFree Pf) {η : Env S} {e : Expr S}
    {v v' : Value S} (h1 : Eval Pf η e v) (h2 : Eval Pf η e v') : v = v' :=
  match h1 with
  | .E_Var hl => by
    cases h2 with
    | E_Var hl' => rw [hl] at hl'; exact Option.some.inj hl'
  | .E_Const => by cases h2; rfl
  | .E_Un he hw => by
    cases h2 with
    | E_Un he' hw' =>
      have e := det_e hU hF he he'
      injection e with e; subst e hw hw'; rfl
  | .E_Op h₁ h₂ hv => by
    cases h2 with
    | E_Op h₁' h₂' hv' =>
      have e₁ := det_e hU hF h₁ h₁'
      have e₂ := det_e hU hF h₂ h₂'
      injection e₁ with e₁; injection e₂ with e₂; subst e₁ e₂ hv hv'; rfl
  | .E_POp h₁ h₂ hv => by
    cases h2 with
    | E_POp h₁' h₂' hv' =>
      have e₁ := det_e hU hF h₁ h₁'
      have e₂ := det_e hU hF h₂ h₂'
      injection e₁ with e₁; injection e₂ with e₂; subst e₁ e₂
      rw [hv] at hv'; cases hv'; rfl
  | .E_True h₀ h₁ => by
    cases h2 with
    | E_True _ h₁' => exact det_e hU hF h₁ h₁'
    | E_False h₀' _ =>
      have e := det_e hU hF h₀ h₀'
      injection e with e; exact absurd e S.tt_ne_ff
  | .E_False h₀ h₂ => by
    cases h2 with
    | E_True h₀' _ =>
      have e := det_e hU hF h₀ h₀'
      injection e with e; exact absurd e.symm S.tt_ne_ff
    | E_False _ h₂' => exact det_e hU hF h₂ h₂'
  | .E_Call hm hts ha hb => by
    cases h2 with
    | E_Call hm' hts' ha' hb' =>
      obtain ⟨rfl, rfl, rfl⟩ := hU.func hm hm' (hts.symm.trans hts')
      have e := det_args hU hF ha ha'
      subst e
      exact det_body hU hF hb hb'
    | E_Use hm' _ _ _ _ => tf_elim
  | .E_Use hm _ _ _ _ => by tf_elim
  | .E_ObjCall he hm ha hb => by
    cases h2 with
    | E_ObjCall he' hm' ha' hb' =>
      obtain ⟨_, rfl, hc⟩ := hU.struct hm hm'
      injection hc with hc
      injection hc with _ hps hB
      subst hps hB
      have e := det_e hU hF he he'
      injection e with e
      subst e
      have e := det_args hU hF ha ha'
      subst e
      exact det_body hU hF hb hb'
  | .E_ObjUse _ hm _ _ _ => by tf_elim
  | .E_Agg ha => by
    cases h2 with
    | E_Agg ha' => rw [det_args hU hF ha ha']
  | .E_Mem he hO hm hk hv => by
    cases h2 with
    | E_Mem he' hO' hm' hk' hv' =>
      rw [hO] at hO'; cases hO'
      obtain ⟨_, rfl, _⟩ := hU.struct hm hm'
      have e := det_e hU hF he he'
      injection e with e
      subst e
      rw [hk] at hk'; cases hk'
      rw [hv] at hv'; exact Option.some.inj hv'
  | .E_Cast he hw => by
    cases h2 with
    | E_Cast he' hw' =>
      have e := det_e hU hF he he'
      injection e with e; subst e hw hw'; rfl
termination_by structural h1

theorem det_args {Pf : List (Decl S)} (hU : Unique Pf) (hF : TemplateFree Pf) {η : Env S}
    {es : List (Expr S)} {vs vs' : List (Value S)} (h1 : EArgs Pf η es vs) (h2 : EArgs Pf η es vs') :
    vs = vs' :=
  match h1 with
  | .nil => by cases h2; rfl
  | .cons he hs => by
    cases h2 with
    | cons he' hs' => rw [det_e hU hF he he', det_args hU hF hs hs']
termination_by structural h1

theorem det_step {Pf : List (Decl S)} (hU : Unique Pf) (hF : TemplateFree Pf) {η : Env S}
    {s : Step S} {v v' : Value S} (h1 : EStep Pf η s v) (h2 : EStep Pf η s v') : v = v' :=
  match h1 with
  | .E_Assign he => by
    cases h2 with
    | E_Assign he' => exact det_e hU hF he he'
  | .E_StepTrue h₀ h₁ => by
    cases h2 with
    | E_StepTrue _ h₁' => exact det_e hU hF h₁ h₁'
    | E_StepFalse h₀' _ =>
      have e := det_e hU hF h₀ h₀'
      injection e with e; exact absurd e S.tt_ne_ff
  | .E_StepFalse h₀ h₂ => by
    cases h2 with
    | E_StepTrue h₀' _ =>
      have e := det_e hU hF h₀ h₀'
      injection e with e; exact absurd e.symm S.tt_ne_ff
    | E_StepFalse _ h₂' => exact det_e hU hF h₂ h₂'
termination_by structural h1

theorem det_body {Pf : List (Decl S)} (hU : Unique Pf) (hF : TemplateFree Pf) {η : Env S}
    {B : Body S} {v v' : Value S} (h1 : EBody Pf η B v) (h2 : EBody Pf η B v') : v = v' :=
  match h1 with
  | .E_Decl he hB => by
    cases h2 with
    | E_Decl he' hB' =>
      have e := det_e hU hF he he'
      subst e
      exact det_body hU hF hB hB'
  | .E_Return he => by
    cases h2 with
    | E_Return he' => exact det_e hU hF he he'
  | .E_BranchTrue h₀ h₁ => by
    cases h2 with
    | E_BranchTrue _ h₁' => exact det_e hU hF h₁ h₁'
    | E_BranchFalse h₀' _ =>
      have e := det_e hU hF h₀ h₀'
      injection e with e; exact absurd e S.tt_ne_ff
  | .E_BranchFalse h₀ h₂ => by
    cases h2 with
    | E_BranchTrue h₀' _ =>
      have e := det_e hU hF h₀ h₀'
      injection e with e; exact absurd e.symm S.tt_ne_ff
    | E_BranchFalse _ h₂' => exact det_e hU hF h₂ h₂'
  | .E_Loop (c := c) (w := w) hn hx hs hv => by
    cases h2 with
    | E_Loop hn' hx' hs' hv' =>
      rename_i c' w'
      rw [hn] at hn'; cases hn'
      have key : ∀ k, k ≤ S.count c → w k = w' k := fun k hk => by
        induction k with
        | zero => rw [hx] at hx'; exact Option.some.inj hx'
        | succ k ih =>
          have e := ih (Nat.le_of_succ_le hk)
          have h2 := hs' k hk
          rw [← e] at h2
          exact det_step hU hF (hs k hk) h2
      subst hv hv'; exact key _ (Nat.le_refl _)
termination_by structural h1

end

/-! ## Uniqueness of types -/

mutual
theorem ty_unique {P : List (Decl S)} (hU : Unique P) (hF : TemplateFree P) {Γ : Ctx S}
    {e : Expr S} {τ τ' : Ty S} (h1 : Typed P [] Γ e τ) (h2 : Typed P [] Γ e τ') : τ = τ' :=
  match h1 with
  | .T_Var hl => by
    cases h2 with
    | T_Var hl' => rw [hl] at hl'; exact Option.some.inj hl'
    | T_Req => tf_elim
  | .T_Const hc => by
    cases h2 with
    | T_Const hc' => rw [← hc, ← hc']
    | T_Req => tf_elim
  | .T_Un hu he => by
    cases h2 with
    | T_Un hu' he' =>
      have e := ty_unique hU hF he he'
      injection e with e; subst e; rw [hu] at hu'; exact congrArg _ (Option.some.inj hu')
    | T_Req => tf_elim
  | .T_Op hb h₁ h₂ => by
    cases h2 with
    | T_Op hb' h₁' h₂' =>
      have e₁ := ty_unique hU hF h₁ h₁'
      have e₂ := ty_unique hU hF h₂ h₂'
      injection e₁ with e₁; injection e₂ with e₂; subst e₁ e₂
      rw [hb] at hb'; exact congrArg _ (Option.some.inj hb')
    | T_Req => tf_elim
  | .T_POp hb h₁ h₂ => by
    cases h2 with
    | T_POp hb' h₁' h₂' =>
      have e₁ := ty_unique hU hF h₁ h₁'
      have e₂ := ty_unique hU hF h₂ h₂'
      injection e₁ with e₁; injection e₂ with e₂; subst e₁ e₂
      rw [hb] at hb'; exact congrArg _ (Option.some.inj hb')
    | T_Req => tf_elim
  | .T_Choice _ h₁ _ => by
    cases h2 with
    | T_Choice _ h₁' _ => exact ty_unique hU hF h₁ h₁'
    | T_Req => tf_elim
  | .T_Cast _ _ => by
    cases h2 with
    | T_Cast _ _ => rfl
    | T_Req => tf_elim
  | .T_Call hm hts _ => by
    cases h2 with
    | T_Call hm' hts' _ => exact (hU.func hm hm' (hts.symm.trans hts')).1
    | T_Use => tf_elim
    | T_Req => tf_elim
  | .T_Use hm .. => by tf_elim
  | .T_Req hN .. => by exact (names_nil' hN).elim
  | .T_ObjCall _ hm _ => by
    cases h2 with
    | T_ObjCall _ hm' _ =>
      obtain ⟨_, _, hc⟩ := hU.struct hm hm'
      injection hc with hc; injection hc
    | T_Req => tf_elim
  | .T_ObjUse _ hm .. => by tf_elim
  | .T_Agg _ _ => by
    cases h2 with
    | T_Agg _ _ => rfl
    | T_Req => tf_elim
  | .T_AggUse hm .. => by tf_elim
  | .T_Mem _ hm hf => by
    cases h2 with
    | T_Mem _ hm' hf' =>
      obtain ⟨_, rfl, _⟩ := hU.struct hm hm'
      rw [hf] at hf'; exact Option.some.inj hf'
    | T_Req => tf_elim
  | .T_MemUse _ hm .. => by tf_elim
termination_by structural h1

theorem ty_unique_args {P : List (Decl S)} (hU : Unique P) (hF : TemplateFree P) {Γ : Ctx S}
    {es : List (Expr S)} {ts ts' : List (Ty S)} (h1 : TArgs P [] Γ es ts) (h2 : TArgs P [] Γ es ts') :
    ts = ts' :=
  match h1 with
  | .nil => by cases h2; rfl
  | .cons he hs => by
    cases h2 with
    | cons he' hs' => rw [ty_unique hU hF he he', ty_unique_args hU hF hs hs']
termination_by structural h1

end

/-! ## Progress with preservation -/

/-- A function or call operator that has a value of its type at all values of
the types of its parameters (and fields). -/
def Total (Pf : List (Decl S)) : Decl S → Prop
  | .func none τ _ ps B =>
    ∀ vs, VTys Pf vs (ps.map Param.ty) → ∃ v, EBody Pf (bindParams ps vs) B v ∧ VTy Pf v τ
  | .struct none _ fs (some ⟨τ, ps, B⟩) =>
    ∀ ws vs, VTys Pf ws (fs.map Prod.fst) → VTys Pf vs (ps.map Param.ty) →
      ∃ v, EBody Pf (bindParams ps vs ++ bindFields fs ws) B v ∧ VTy Pf v τ
  | _ => True

/-- The divisors in `G` are safe: each has a value at which the test of it
against zero said "not zero", and the test is typed. -/
def GOK (Pf P : List (Decl S)) (Γ : Ctx S) (η : Env S) (G : List (Expr S)) : Prop :=
  ∀ d ∈ G, ∃ (t : S.BSym) (z y : S.V) (g : Bool) (b : S.A), S.zeroTest t z = some g ∧
    Eval Pf η d (.atom y) ∧ S.binFn t y z = (if g then S.ff else S.tt) ∧
    Typed P [] Γ d (.atom b) ∧ S.binTy t b (S.atomOf z) = some S.bool

theorem gok_nil (Pf P : List (Decl S)) (Γ : Ctx S) (η : Env S) : GOK Pf P Γ η [] :=
  fun _ h => nomatch h

theorem guards_then {c d : Expr S} (h : d ∈ (guards c).1) :
    ∃ o z, c = .bin o d (.const z) ∧ S.zeroTest o z = some false := by
  unfold guards at h
  split at h
  · rename_i o d' z
    split at h
    · simp at h
    · rename_i hz; simp at h; subst h; exact ⟨o, z, rfl, hz⟩
    · simp at h
  · simp at h

theorem guards_else {c d : Expr S} (h : d ∈ (guards c).2) :
    ∃ o z, c = .bin o d (.const z) ∧ S.zeroTest o z = some true := by
  unfold guards at h
  split at h
  · rename_i o d' z
    split at h
    · rename_i hz; simp at h; subst h; exact ⟨o, z, rfl, hz⟩
    · simp at h
    · simp at h
  · simp at h

/-- What a test that holds or fails tells of its divisor. -/
theorem gok_test {Pf P : List (Decl S)} {Γ : Ctx S} {η : Env S} {o : S.BSym} {d : Expr S} {z : S.V}
    {g : Bool} (hz : S.zeroTest o z = some g)
    (hc : Typed P [] Γ (.bin o d (.const z)) (.atom S.bool))
    (hev : Eval Pf η (.bin o d (.const z)) (.atom (if g then S.ff else S.tt))) :
    ∃ (t : S.BSym) (z y : S.V) (g : Bool) (b : S.A), S.zeroTest t z = some g ∧
      Eval Pf η d (.atom y) ∧ S.binFn t y z = (if g then S.ff else S.tt) ∧
      Typed P [] Γ d (.atom b) ∧ S.binTy t b (S.atomOf z) = some S.bool := by
  cases hev with
  | E_Op hd hz' hv =>
    cases hz'
    cases hc with
    | T_Op hb htd htz =>
      cases htz with
      | T_Const hzz => subst hzz; exact ⟨o, z, _, g, _, hz, hd, hv.symm, htd, hb⟩
      | T_Req hN => exact (names_nil' hN).elim
    | T_Req hN => exact (names_nil' hN).elim

theorem gok_then {Pf P : List (Decl S)} {Γ : Ctx S} {η : Env S} {G : List (Expr S)} {c : Expr S}
    (hc : Typed P [] Γ c (.atom S.bool)) (hev : Eval Pf η c (.atom S.tt)) (hG : GOK Pf P Γ η G) :
    GOK Pf P Γ η ((guards c).1 ++ G) := by
  intro d hd
  rcases List.mem_append.1 hd with hd | hd
  · obtain ⟨o, z, rfl, hz⟩ := guards_then hd
    exact gok_test hz hc hev
  · exact hG d hd

theorem gok_else {Pf P : List (Decl S)} {Γ : Ctx S} {η : Env S} {G : List (Expr S)} {c : Expr S}
    (hc : Typed P [] Γ c (.atom S.bool)) (hev : Eval Pf η c (.atom S.ff)) (hG : GOK Pf P Γ η G) :
    GOK Pf P Γ η ((guards c).2 ++ G) := by
  intro d hd
  rcases List.mem_append.1 hd with hd | hd
  · obtain ⟨o, z, rfl, hz⟩ := guards_else hd
    exact gok_test hz hc hev
  · exact hG d hd

/-- The hypotheses of progress: `P` are declarations before the point, all of
them in `Pf`, each total. -/
structure Ctx2 (Pf P : List (Decl S)) : Prop where
  sub : ∀ d, d ∈ P → d ∈ Pf
  uniq : Unique Pf
  free : TemplateFree Pf
  total : ∀ d ∈ P, Total Pf d

mutual
/-- **Progress and preservation**: a typed expression, in an environment that
agrees with its context and under guards that hold, has a value of its
type. -/
theorem prog_e {Pf P : List (Decl S)} (H : Ctx2 Pf P) {Γ : Ctx S} {η : Env S}
    {G : List (Expr S)} {e : Expr S} {τ : Ty S} (h : Typed P [] Γ e τ) (hA : Agree Pf η Γ)
    (hg : e.Guarded G) (hG : GOK Pf P Γ η G) : ∃ v, Eval Pf η e v ∧ VTy Pf v τ :=
  match h with
  | .T_Var hl => by
    obtain ⟨v, hv, hvt⟩ := hA _ _ hl
    exact ⟨v, .E_Var hv, hvt⟩
  | .T_Const hc => ⟨_, .E_Const, .atom hc⟩
  | .T_Un hu he => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v, hv, hvt⟩ := prog_e H he hA hg hG
    obtain ⟨c, rfl, hc⟩ := vty_atom hvt
    exact ⟨_, .E_Un hv rfl, .atom (S.unTy_ok _ _ _ (hc ▸ hu))⟩
  | .T_Op hb h₁ h₂ => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v₁, hv₁, hvt₁⟩ := prog_e H h₁ hA hg.1 hG
    obtain ⟨v₂, hv₂, hvt₂⟩ := prog_e H h₂ hA hg.2 hG
    obtain ⟨c₁, rfl, hc₁⟩ := vty_atom hvt₁
    obtain ⟨c₂, rfl, hc₂⟩ := vty_atom hvt₂
    exact ⟨_, .E_Op hv₁ hv₂ rfl, .atom (S.binTy_ok _ _ _ _ (hc₁ ▸ hc₂ ▸ hb))⟩
  | .T_POp hb h₁ h₂ => by
    simp only [Expr.Guarded] at hg
    obtain ⟨hg₁, hg₂, hdG⟩ := hg
    obtain ⟨v₁, hv₁, hvt₁⟩ := prog_e H h₁ hA hg₁ hG
    obtain ⟨v₂, hv₂, hvt₂⟩ := prog_e H h₂ hA hg₂ hG
    obtain ⟨c₁, rfl, hc₁⟩ := vty_atom hvt₁
    obtain ⟨c₂, rfl, hc₂⟩ := vty_atom hvt₂
    obtain ⟨t, z, y, g, b, hz, hy, hbin, htd, hbt⟩ := hG _ hdG
    have hU := H.uniq.mono H.sub
    have hF := H.free.mono H.sub
    have eb := ty_unique hU hF htd h₂
    injection eb with eb
    have ey := det_e H.uniq H.free hy hv₂
    injection ey with ey
    subst eb ey
    have hs := S.pbin_guard _ t z g c₁ y _ hz hbin (hc₂ ▸ hbt) (hc₁ ▸ hc₂ ▸ hb)
    obtain ⟨r, hr⟩ := Option.isSome_iff_exists.1 hs
    exact ⟨_, .E_POp hv₁ hv₂ hr, .atom (S.pbinTy_ok _ _ _ _ _ (hc₁ ▸ hc₂ ▸ hb) hr)⟩
  | .T_Choice h₀ h₁ h₂ => by
    simp only [Expr.Guarded] at hg
    obtain ⟨hg₀, hg₁, hg₂⟩ := hg
    obtain ⟨v₀, hv₀, hvt₀⟩ := prog_e H h₀ hA hg₀ hG
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · obtain ⟨v, hv, hvt⟩ := prog_e H h₁ hA hg₁ (gok_then h₀ hv₀ hG)
      exact ⟨v, .E_True hv₀ hv, hvt⟩
    · obtain ⟨v, hv, hvt⟩ := prog_e H h₂ hA hg₂ (gok_else h₀ hv₀ hG)
      exact ⟨v, .E_False hv₀ hv, hvt⟩
  | .T_Cast he hcast => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v, hv, hvt⟩ := prog_e H he hA hg hG
    obtain ⟨c, rfl, hc⟩ := vty_atom hvt
    exact ⟨_, .E_Cast hv rfl, .atom (S.cast_ok _ _ (hc ▸ hcast))⟩
  | .T_Call hm hts ha => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hvs, hvts⟩ := prog_args H ha hA hg hG
    subst hts
    obtain ⟨v, hb, hvt⟩ := H.total _ hm vs hvts
    exact ⟨v, .E_Call (H.sub _ hm) rfl hvs hb, hvt⟩
  | .T_Use hm .. => (H.free _ (H.sub _ hm)).elim
  | .T_Req hN .. => (names_nil' hN).elim
  | .T_ObjCall he hm ha => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v, hv, hvt⟩ := prog_e H he hA hg.1 hG
    obtain ⟨ws, fs', c', rfl, hm', hws⟩ := vty_str hvt
    obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
    obtain ⟨vs, hvs, hvts⟩ := prog_args H ha hA hg.2 hG
    obtain ⟨v, hb, hvt⟩ := H.total _ hm ws vs hws hvts
    exact ⟨v, .E_ObjCall hv (H.sub _ hm) hvs hb, hvt⟩
  | .T_ObjUse _ hm .. => (H.free _ (H.sub _ hm)).elim
  | .T_Agg hm ha => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hvs, hvts⟩ := prog_args H ha hA hg hG
    exact ⟨_, .E_Agg hvs, .tuple (H.sub _ hm) hvts⟩
  | .T_AggUse hm .. => (H.free _ (H.sub _ hm)).elim
  | .T_Mem he hm hf => by
    simp only [Expr.Guarded] at hg
    obtain ⟨v, hv, hvt⟩ := prog_e H he hA hg hG
    obtain ⟨vs, fs', c', rfl, hm', hvs⟩ := vty_str hvt
    obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
    obtain ⟨k, w, hk, hw, hwt⟩ := field_val hf hvs
    exact ⟨w, .E_Mem hv rfl (H.sub _ hm) hk hw, hwt⟩
  | .T_MemUse _ hm .. => (H.free _ (H.sub _ hm)).elim
termination_by structural h

theorem prog_args {Pf P : List (Decl S)} (H : Ctx2 Pf P) {Γ : Ctx S} {η : Env S}
    {G : List (Expr S)} {es : List (Expr S)} {ts : List (Ty S)} (h : TArgs P [] Γ es ts)
    (hA : Agree Pf η Γ) (hg : Expr.GuardedL G es) (hG : GOK Pf P Γ η G) :
    ∃ vs, EArgs Pf η es vs ∧ VTys Pf vs ts :=
  match h with
  | .nil => ⟨[], .nil, .nil⟩
  | .cons he hs => by
    simp only [Expr.GuardedL] at hg
    obtain ⟨v, hv, hvt⟩ := prog_e H he hA hg.1 hG
    obtain ⟨vs, hvs, hvts⟩ := prog_args H hs hA hg.2 hG
    exact ⟨v :: vs, .cons hv hvs, .cons hvt hvts⟩
termination_by structural h

end

/-- Progress for a step of a loop. -/
theorem prog_step {Pf P : List (Decl S)} (H : Ctx2 Pf P) {Γ : Ctx S} {η : Env S} {x : Name}
    {s : Step S} {τ : Ty S} (h : TStep P [] Γ x s τ) (hA : Agree Pf η Γ) (hg : s.Guarded) :
    ∃ v, EStep Pf η s v ∧ VTy Pf v τ := by
  cases h with
  | T_Assign he =>
    obtain ⟨v, hv, hvt⟩ := prog_e H he hA hg (gok_nil _ _ _ _)
    exact ⟨v, .E_Assign hv, hvt⟩
  | T_StepIf h₀ h₁ h₂ =>
    simp only [Step.Guarded] at hg
    obtain ⟨hg₀, hg₁, hg₂⟩ := hg
    obtain ⟨v₀, hv₀, hvt₀⟩ := prog_e H h₀ hA hg₀ (gok_nil _ _ _ _)
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · have hG := gok_then h₀ hv₀ (gok_nil _ _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv, hvt⟩ := prog_e H h₁ hA hg₁ hG
      exact ⟨v, .E_StepTrue hv₀ hv, hvt⟩
    · have hG := gok_else h₀ hv₀ (gok_nil _ _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv, hvt⟩ := prog_e H h₂ hA hg₂ hG
      exact ⟨v, .E_StepFalse hv₀ hv, hvt⟩

/-- **Progress for a body**: a typed body that meets the conditions, in an
agreeing environment, has a value of its type.  The loop is built step by
step, `S.count c` steps (`seq_exists`). -/
theorem prog_body {Pf P : List (Decl S)} (H : Ctx2 Pf P) {Γ : Ctx S} {B : Body S} {τ : Ty S}
    (h : TBody P [] Γ B τ) : ∀ {η : Env S} {ro : List Name}, Agree Pf η Γ → B.Cond ro →
      ∃ v, EBody Pf η B v ∧ VTy Pf v τ := by
  induction h with
  | T_Decl he _ ih =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨v, hv, hvt⟩ := prog_e H he hA hc.1 (gok_nil _ _ _ _)
    obtain ⟨w, hw, hwt⟩ := ih (agree_cons hA hvt) hc.2
    exact ⟨w, .E_Decl hv hw, hwt⟩
  | T_Return he =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨v, hv, hvt⟩ := prog_e H he hA hc (gok_nil _ _ _ _)
    exact ⟨v, .E_Return hv, hvt⟩
  | T_Branch h₀ h₁ h₂ =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨hg₀, hg₁, hg₂⟩ := hc
    obtain ⟨v₀, hv₀, hvt₀⟩ := prog_e H h₀ hA hg₀ (gok_nil _ _ _ _)
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · have hG := gok_then h₀ hv₀ (gok_nil _ _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv, hvt⟩ := prog_e H h₁ hA hg₁ hG
      exact ⟨v, .E_BranchTrue hv₀ hv, hvt⟩
    · have hG := gok_else h₀ hv₀ (gok_nil _ _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv, hvt⟩ := prog_e H h₂ hA hg₂ hG
      exact ⟨v, .E_BranchFalse hv₀ hv, hvt⟩
  | @T_Loop Γ i n x s τ hn hx hs =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨_, _, _, _, hgs⟩ := hc
    obtain ⟨vn, hvn, hvnt⟩ := hA _ _ hn
    obtain ⟨c, rfl, _⟩ := vty_atom hvnt
    obtain ⟨v₀, hv₀, hvt₀⟩ := hA _ _ hx
    have step : ∀ k (v : Value S), VTy Pf v τ →
        ∃ v', EStep Pf ((i, .atom (S.index k)) :: (x, v) :: η) s v' ∧ VTy Pf v' τ :=
      fun k v hv => prog_step H hs (agree_cons (agree_set hA hx hv) (.atom (index_size k))) hgs
    obtain ⟨w, hw0, hw⟩ := seq_exists (Q := fun v => VTy Pf v τ) v₀ hvt₀ step
    refine ⟨w (S.count c), .E_Loop hvn (hw0 ▸ hv₀) (fun k _ => (hw k).2) rfl, (hw _).1⟩

/-! ## Induction over the declarations -/

/-- Each declaration ok in those before it. -/
def DeclsOK : List (Decl S) → List (Decl S) → Prop
  | _, [] => True
  | pre, d :: ds => DeclOK pre d ∧ DeclsOK (pre ++ [d]) ds

/-- A declaration that is ok, and meets the conditions, in declarations that
are total, is total. -/
theorem decl_total {Pf P : List (Decl S)} (H : Ctx2 Pf P) {d : Decl S} (hd : DeclOK P d)
    (hc : d.Cond) : Total Pf d := by
  cases hd with
  | D_Concept _ _ => trivial
  | D_Fun _ _ hB =>
    intro vs hvs
    exact prog_body H hB (agree_params hvs) hc
  | D_Template => trivial
  | D_Struct _ hcall =>
    cases hcall with
    | none => trivial
    | some _ _ hB =>
      intro ws vs hws hvs
      exact prog_body H hB (agree_call hvs hws) hc
  | D_StructTemplate => trivial

/-- By induction over the declarations: each is total. -/
theorem decls_total {Pf : List (Decl S)} (hU : Unique Pf) (hF : TemplateFree Pf) :
    ∀ (ds pre : List (Decl S)), (∀ d, d ∈ pre ++ ds → d ∈ Pf) → DeclsOK pre ds →
      (∀ d ∈ ds, d.Cond) → (∀ d ∈ pre, Total Pf d) → ∀ d ∈ pre ++ ds, Total Pf d := by
  intro ds
  induction ds with
  | nil => intro pre _ _ _ hT; simpa using hT
  | cons d ds ih =>
    intro pre hsub hok hc hT
    have hd : Total Pf d :=
      decl_total ⟨fun e he => hsub e (List.mem_append_left _ he), hU, hF, hT⟩ hok.1
        (hc d (List.mem_cons_self ..))
    have h := ih (pre ++ [d]) (by simpa using hsub) hok.2 (fun e he => hc e (List.mem_cons_of_mem _ he))
      (by
        intro e he
        rcases List.mem_append.1 he with he | he
        · exact hT e he
        · simp at he; subst he; exact hd)
    simpa using h

theorem items_decls : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsOK pre is →
    DeclsOK pre (Item.decls is)
  | [], _, _ => trivial
  | .decl _ :: is, _, h => ⟨h.1, items_decls is _ h.2⟩
  | .test _ :: is, pre, h => items_decls is pre h.2

/-! ## The theorems -/

/-- Every declaration of an admitted, template-free program without two
definitions of one function or struct is total. -/
theorem program_total (p : Program S) (had : p.admitted) (hF : TemplateFree p.decls)
    (hU : Unique p.decls) : ∀ d ∈ p.decls, Total p.decls d := by
  have h := decls_total hU hF p.decls [] (by simp) (items_decls p.items [] had.1) had.2.1
    (fun _ h => nomatch h)
  simpa using h

/-- **Theorem `thm:fjlt:functions`, total functions, without templates.**
Let `f` be a function of an admitted program, without templates, in which no
function and no struct is defined twice.  At any values `v̄` of the types of
its parameters there is exactly one `v` with `[x̄ ↦ v̄] ⊢ B ⇓ v`, and `v` has
the type that `f` returns. -/
theorem total_functions (p : Program S) (had : p.admitted) (hF : TemplateFree p.decls)
    (hU : Unique p.decls) {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hd : Decl.func none τ f ps B ∈ p.decls) (vs : List (Value S))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs) B v' → v' = v := by
  obtain ⟨v, hv, hvt⟩ := program_total p had hF hU _ hd vs hvs
  exact ⟨v, hv, hvt, fun v' hv' => det_body hU hF hv' hv⟩

/-- The same for the call operator of a struct, at any values of its fields
and of its parameters. -/
theorem total_call_operators (p : Program S) (had : p.admitted) (hF : TemplateFree p.decls)
    (hU : Unique p.decls) {O : Name} {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)}
    {B : Body S} (hd : Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ p.decls) (ws vs : List (Value S))
    (hws : VTys p.decls ws (fs.map Prod.fst)) (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs ++ bindFields fs ws) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs ++ bindFields fs ws) B v' → v' = v := by
  obtain ⟨v, hv, hvt⟩ := program_total p had hF hU _ hd ws vs hws hvs
  exact ⟨v, hv, hvt, fun v' hv' => det_body hU hF hv' hv⟩

/-- Each test has a value `true` or `false`, among the declarations before it,
and no other. -/
def ItemsBool : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => ItemsBool (pre ++ [d]) is
  | pre, .test t :: is =>
    (∃ c, Eval pre [] t (.atom c) ∧ (c = S.tt ∨ c = S.ff) ∧
      ∀ v, Eval pre [] t v → v = .atom c) ∧ ItemsBool pre is

theorem items_bool : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsOK pre is →
    DeclsOK [] pre → (∀ d ∈ pre ++ Item.decls is, d.Cond) →
    (∀ t ∈ Item.tests is, t.Guarded []) → Unique (pre ++ Item.decls is) →
    TemplateFree (pre ++ Item.decls is) → ItemsBool pre is
  | [], _, _, _, _, _, _, _ => trivial
  | .decl d :: is, pre, hok, hpre, hc, hg, hU, hF => by
    have hpre' : DeclsOK [] (pre ++ [d]) := by
      have key : ∀ (a b : List (Decl S)), DeclsOK a b → DeclOK (a ++ b) d → DeclsOK a (b ++ [d]) := by
        intro a b
        induction b generalizing a with
        | nil => intro _ h; simpa [DeclsOK] using h
        | cons e b ih => intro h hd; exact ⟨h.1, ih _ h.2 (by simpa using hd)⟩
      exact key [] pre hpre (by simpa using hok.1)
    exact items_bool is (pre ++ [d]) hok.2 hpre' (by simpa [Item.decls] using hc)
      (by simpa [Item.tests] using hg) (by simpa [Item.decls] using hU)
      (by simpa [Item.decls] using hF)
  | .test t :: is, pre, hok, hpre, hc, hg, hU, hF => by
    simp only [Item.decls, Item.tests] at hc hg hU hF
    have hsub : ∀ d, d ∈ pre → d ∈ pre ++ Item.decls is := fun d h => List.mem_append_left _ h
    have hU' := hU.mono hsub
    have hF' := hF.mono hsub
    have hT := decls_total hU' hF' pre [] (by simp) hpre
      (fun d h => hc d (List.mem_append_left _ h)) (fun _ h => nomatch h)
    have H : Ctx2 pre pre := ⟨fun _ h => h, hU', hF', by simpa using hT⟩
    obtain ⟨v, hv, hvt⟩ := prog_e H hok.1 (agree_nil _ _) (hg t (List.mem_cons_self ..))
      (gok_nil _ _ _ _)
    obtain ⟨c, rfl, hcb⟩ := vty_atom hvt
    refine ⟨⟨c, hv, S.bool_cases c hcb, fun v' hv' => det_e hU' hF' hv' hv⟩, ?_⟩
    exact items_bool is pre hok.2 hpre hc (fun t' h => hg t' (List.mem_cons_of_mem _ h)) hU hF

/-- **Corollary**: every test of an admitted, template-free program without
two definitions of one function or struct evaluates, among the declarations
before it, to exactly one value, `true` or `false`. -/
theorem tests_total (p : Program S) (had : p.admitted) (hF : TemplateFree p.decls)
    (hU : Unique p.decls) : ItemsBool [] p.items :=
  items_bool p.items [] had.1 trivial (by simpa [Program.decls] using had.2.1) had.2.2
    (by simpa [Program.decls] using hU) (by simpa [Program.decls] using hF)

/-! ## The listings without templates -/

namespace Listings

theorem listing1_admitted : listing1.admitted := by
  refine ⟨listing1_ok, ?_, ?_⟩
  · simp only [Program.decls, Item.decls]
    refine fa_cons ?_ fa_nil
    simp [Decl.Cond, Body.Cond, Expr.Guarded, flipD]
  · simp only [Item.tests]
    refine fa_cons ?_ fa_nil
    simp [Expr.Guarded, Expr.GuardedL, flipTest]

theorem free_single (d : Decl S4) (h : d.TemplateFree) : TemplateFree [d] := by
  intro e he; simp only [List.mem_singleton] at he; subst he; exact h

/-- Listing 1's `flip` is total. -/
theorem flip_total (vs : List (Value S4)) (hvs : VTys [flipD] vs [tByte]) :
    ∃ v, EBody [flipD] (bindParams [cref tByte "x"] vs) (.ret (.un .compl (var "x"))) v ∧
      VTy [flipD] v tByte ∧ ∀ v', EBody [flipD] (bindParams [cref tByte "x"] vs) (.ret (.un .compl (var "x"))) v' → v' = v :=
  total_functions listing1 listing1_admitted (free_single _ trivial) (unique_single _) (List.Mem.head _) vs hvs

/-- `sum_below` is total. -/
theorem sum_below_total (vs : List (Value S4)) (hvs : VTys [sumBelowD] vs [tSize]) :
    ∃ v, EBody [sumBelowD] (bindParams [val tSize "n"] vs)
      (.decl tSize "x" (uz 0) (.loop "i" "n" (.assign "x" (.bin .add (var "x") (var "i"))) "x")) v ∧
      VTy [sumBelowD] v tSize ∧ ∀ v', EBody [sumBelowD] (bindParams [val tSize "n"] vs)
        (.decl tSize "x" (uz 0) (.loop "i" "n" (.assign "x" (.bin .add (var "x") (var "i"))) "x")) v' → v' = v :=
  total_functions sumProg sum_admitted (free_single _ trivial) (unique_single _) (List.Mem.head _) vs hvs

/-- The tests of Listing 1 and of `sum_below` each have exactly one truth value. -/
theorem listing1_tests : ItemsBool [] listing1.items :=
  tests_total listing1 listing1_admitted (free_single _ trivial) (unique_single _)

theorem sum_tests : ItemsBool [] sumProg.items :=
  tests_total sumProg sum_admitted (free_single _ trivial) (unique_single _)

end Listings

end Jlt.Featherweight
