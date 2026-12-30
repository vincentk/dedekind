import Jlt.Agreement

/-!
# The criteria, and FJlt's forms without calls as forms that meet them

The generic statement of Definitions (Form), (clauses), (Translation), Lemma
(Compositional) and Definition (Adequate) of `sections/3-meaning.tex`, against
the target of `Jlt.Agreement`: terms over a signature of forms, the source's
evaluation given form by form, a clause per form, and Theorem `adequacy`: where
every clause is adequate, the compositional translation agrees with the
source's evaluation.  Forms have sorts, so a form may bind: the environment
of a part may differ from that of the form.

Then the instance: the forms of FJlt's expressions without calls, of its steps
and of its bodies, with the clauses of `Tr`, `TrStep` and `TrBody`; each clause
adequate (`fjlt_adequate`); every image of an expression without a call and
with no constraint in scope is the translation of a term (`cover_e`,
`cover_body`); and so `Agreement.agreement`, on that fragment, from the generic
theorem (`agreement_callfree`, `agreement_body_callfree`).  The calls of a
function, a template and a call operator, the required expressions, and the
declarations are not forms here.
-/

set_option autoImplicit false

namespace Jlt.Criteria

open Jlt.Featherweight

/-! ## The generic statement -/

/-- A signature: sorts, the forms of each sort, and of a form its number of
parts and the sort of each part. -/
structure Sig where
  Srt : Type
  Form : Srt → Type
  arity : {s : Srt} → Form s → Nat
  part : {s : Srt} → (φ : Form s) → Fin (arity φ) → Srt

variable {Sg : Sig}

/-- The terms over a signature, its free algebra: a form with a term of the
right sort for each of its parts. -/
inductive Term (Sg : Sig) : Sg.Srt → Type where
  | node {s : Sg.Srt} (φ : Sg.Form s) (args : (j : Fin (Sg.arity φ)) → Term Sg (Sg.part φ j)) :
      Term Sg s

/-- The source's evaluation, form by form: `rule φ ms η v` says that at the
environment `η` the form `φ` has the value `v`, where `ms j` is the evaluation
of its part `j`.  A rule may evaluate a part at another environment (a binder),
or not at all (a branch not taken). -/
structure Source (Sg : Sig) where
  Env : Type
  Val : Type
  rule : {s : Sg.Srt} → (φ : Sg.Form s) → (Fin (Sg.arity φ) → Env → Val → Prop) → Env → Val → Prop

/-- The evaluation of a term, from those of its parts. -/
def Source.eval (Src : Source Sg) : {s : Sg.Srt} → Term Sg s → Src.Env → Src.Val → Prop
  | _, .node φ args => Src.rule φ (fun j => Src.eval (args j))

variable {S : Atoms}

/-- A clause for each form: a term of the target with a hole for each part. -/
structure Clauses (Sg : Sig) (S : Atoms) where
  cl : {s : Sg.Srt} → (φ : Sg.Form s) → (Fin (Sg.arity φ) → Tm S) → Tm S

/-- The translation that the clauses give: each form's clause with the
translations of its parts in the holes. -/
def Clauses.tr (C : Clauses Sg S) : {s : Sg.Srt} → Term Sg s → Tm S
  | _, .node φ args => C.cl φ (fun j => C.tr (args j))

/-- **Lemma Compositional.**  The translation is the only map from the terms
that commutes with the clauses. -/
theorem Clauses.tr_unique (C : Clauses Sg S) (f : {s : Sg.Srt} → Term Sg s → Tm S)
    (hf : ∀ {s : Sg.Srt} (φ : Sg.Form s) (args : (j : Fin (Sg.arity φ)) → Term Sg (Sg.part φ j)),
      f (.node φ args) = C.cl φ (fun j => f (args j))) :
    ∀ {s : Sg.Srt} (t : Term Sg s), f t = C.tr t
  | _, .node φ args => by
    rw [hf]
    simp only [Clauses.tr]
    exact congrArg (C.cl φ) (funext fun j => Clauses.tr_unique C f hf (args j))

/-- How the target reads the source: the target environments that stand for a
source environment at a sort, and the image of a value. -/
structure Reading (Src : Source Sg) (S : Atoms) where
  env : Sg.Srt → Src.Env → TEnv S → Prop
  img : Src.Val → TVal S

section Generic
variable (T : Target S) {Src : Source Sg} (C : Clauses Sg S) (R : Reading Src S)

/-- An evaluation `m` and a term `t` agree at a sort: at environments that the
reading relates, every value of `m` is, through its image, the value of `t`. -/
def Agrees (s : Sg.Srt) (m : Src.Env → Src.Val → Prop) (t : Tm S) : Prop :=
  ∀ η ρ, R.env s η ρ → ∀ v, m η v → T.ev ρ t (R.img v)

/-- **Definition Adequate**, relative to environments: the clause of `φ`, with
terms in its holes that agree with the evaluations of the parts, agrees with
the form's evaluation. -/
def Adequate {s : Sg.Srt} (φ : Sg.Form s) : Prop :=
  ∀ (ms : Fin (Sg.arity φ) → Src.Env → Src.Val → Prop) (ts : Fin (Sg.arity φ) → Tm S),
    (∀ j, Agrees T R (Sg.part φ j) (ms j) (ts j)) → Agrees T R s (Src.rule φ ms) (C.cl φ ts)

/-- **Theorem Adequacy.**  If every clause is adequate, the translation of
every term agrees with its evaluation. -/
theorem adequacy (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), Adequate T C R φ) :
    ∀ {s : Sg.Srt} (t : Term Sg s), Agrees T R s (Src.eval t) (C.tr t)
  | _, .node φ args => h φ _ _ (fun j => adequacy h (args j))

/-- **Theorem Adequacy, equation form.**  Where a term has the value `v`, the
target's evaluation of its translation is `img v` and nothing else; and where
the image is injective, `v` is the term's only value. -/
theorem adequacy_eq (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), Adequate T C R φ)
    {s : Sg.Srt} (t : Term Sg s) {η : Src.Env} {ρ : TEnv S} (hr : R.env s η ρ) {v : Src.Val}
    (hv : Src.eval t η v) :
    (∀ w, T.ev ρ (C.tr t) w ↔ w = R.img v) ∧
    ((∀ u u', R.img u = R.img u' → u = u') → ∀ u, Src.eval t η u → u = v) := by
  have ha := adequacy T C R h t η ρ hr
  refine ⟨fun w => ⟨fun hw => T.det hw (ha v hv), fun e => e ▸ ha v hv⟩, fun hi u hu => ?_⟩
  exact hi u v (T.det (ha u hu) (ha v hv))

/-! ### Strict forms: adequacy at values

A strict form evaluates its parts at its own environment and has a value that
is a function of theirs, `none` where the standard gives it none.  For it
Definition Adequate reads at values, as `Jlt.Templates.Adequate` does. -/

/-- The evaluation of a strict form with the operation `op`. -/
def strict {Env Val : Type} {n : Nat} (op : (Fin n → Val) → Option Val)
    (ms : Fin n → Env → Val → Prop) : Env → Val → Prop :=
  fun η v => ∃ vs, (∀ j, ms j η (vs j)) ∧ op vs = some v

/-- **Definition Adequate, at values.**  Where `op` gives the value `v` at
`vs`, the clause with terms of the images of `vs` in its holes evaluates to
the image of `v`. -/
def AdequateOp {Val : Type} (img : Val → TVal S) {n : Nat} (op : (Fin n → Val) → Option Val)
    (cl : (Fin n → Tm S) → Tm S) : Prop :=
  ∀ vs v, op vs = some v → ∀ (ρ : TEnv S) (ts : Fin n → Tm S),
    (∀ j, T.ev ρ (ts j) (img (vs j))) → T.ev ρ (cl ts) (img v)

/-- A strict form whose parts are read at the form's environment, adequate
at values, is adequate. -/
theorem adequate_strict {s : Sg.Srt} (φ : Sg.Form s)
    (op : (Fin (Sg.arity φ) → Src.Val) → Option Src.Val)
    (hrule : ∀ ms, Src.rule φ ms = strict op ms)
    (henv : ∀ η ρ, R.env s η ρ → ∀ j, R.env (Sg.part φ j) η ρ)
    (hop : AdequateOp T R.img op (C.cl φ)) : Adequate T C R φ := by
  intro ms ts hag η ρ hr v hv
  rw [hrule] at hv
  obtain ⟨vs, hvs, hop'⟩ := hv
  exact hop vs v hop' ρ ts (fun j => hag j η ρ (henv η ρ hr j) (vs j) (hvs j))

end Generic

/-! ## The instance: FJlt's forms without calls -/

/-- The sorts: an expression, a step or a body, each in a context of
variables. -/
inductive FSort (S : Atoms) where
  | expr : Ctx S → FSort S
  | step : Ctx S → FSort S
  | body : Ctx S → FSort S

/-- The context of a sort. -/
def FSort.ctx : FSort S → Ctx S
  | .expr Γ => Γ
  | .step Γ => Γ
  | .body Γ => Γ

/-- The forms, each a rule of `Tr`, `TrStep` or `TrBody` with the side
conditions of that rule and the choices it makes: the field index of a
member, the struct of an aggregate. -/
inductive FForm (P : List (Decl S)) (DR : List (Constr S × TVar)) : FSort S → Type where
  | var {Γ : Ctx S} {τ : Ty S} (x : Name) : Γ.lookup x = some τ → FForm P DR (.expr Γ)
  | const {Γ : Ctx S} (c : S.V) : FForm P DR (.expr Γ)
  | un {Γ : Ctx S} (u : S.USym) (b₁ b : S.A) : S.unTy u b₁ = some b → FForm P DR (.expr Γ)
  | bin {Γ : Ctx S} (o : S.BSym) (b₁ b₂ b : S.A) : S.binTy o b₁ b₂ = some b → FForm P DR (.expr Γ)
  | pbin {Γ : Ctx S} (o : S.PSym) (b₁ b₂ b : S.A) : S.pbinTy o b₁ b₂ = some b → FForm P DR (.expr Γ)
  | cond {Γ : Ctx S} : FForm P DR (.expr Γ)
  | cast {Γ : Ctx S} (b b' : S.A) : S.castable b' b = true → FForm P DR (.expr Γ)
  | agg {Γ : Ctx S} (O : Name) (fs : List (Ty S × Name)) (c : Option (CallOp S)) :
      Decl.struct none O fs c ∈ P → FForm P DR (.expr Γ)
  | aggUse {Γ : Ctx S} (O : Name) (σs : List (Ty S)) (αs : List Name) (Qs : List (Constr S))
      (fs : List (Ty S × Name)) (c : Option (CallOp S)) (Rs : List (Tm S)) :
      Decl.struct (some ⟨αs, Qs⟩) O fs c ∈ P → σs.length = αs.length →
      TrEntAll P DR (Qs.map (Constr.subst (TSubst.mk αs σs))) Rs → FForm P DR (.expr Γ)
  | mem {Γ : Ctx S} (O : Name) (fs : List (Ty S × Name)) (c : Option (CallOp S)) (y : Name)
      (τ : Ty S) (k : Nat) :
      Decl.struct none O fs c ∈ P → fieldTy fs y = some τ → fieldIdx fs y = some k →
      FForm P DR (.expr Γ)
  | memUse {Γ : Ctx S} (O : Name) (σs : List (Ty S)) (h : Header S) (fs : List (Ty S × Name))
      (c : Option (CallOp S)) (y : Name) (τ : Ty S) (k : Nat) :
      Decl.struct (some h) O fs c ∈ P → σs.length = h.params.length → fieldTy fs y = some τ →
      fieldIdx fs y = some k → FForm P DR (.expr Γ)
  | assign {Γ : Ctx S} : FForm P DR (.step Γ)
  | sIte {Γ : Ctx S} : FForm P DR (.step Γ)
  | decl {Γ : Ctx S} (σ : Ty S) (x : Name) : FForm P DR (.body Γ)
  | ret {Γ : Ctx S} : FForm P DR (.body Γ)
  | branch {Γ : Ctx S} : FForm P DR (.body Γ)
  | loop {Γ : Ctx S} {τ : Ty S} (i n x : Name) :
      Γ.lookup n = some (.atom S.size) → Γ.lookup x = some τ → FForm P DR (.body Γ)

variable {P : List (Decl S)} {DR : List (Constr S × TVar)}

/-- The number of parts of a form. -/
def FForm.arity {s : FSort S} : FForm P DR s → Nat
  | .var .. => 0
  | .const .. => 0
  | .un .. => 1
  | .bin .. => 2
  | .pbin .. => 2
  | .cond => 3
  | .cast .. => 1
  | .agg _ fs _ _ => fs.length
  | .aggUse _ _ _ _ fs _ _ _ _ _ => fs.length
  | .mem .. => 1
  | .memUse .. => 1
  | .assign => 1
  | .sIte => 3
  | .decl .. => 2
  | .ret => 1
  | .branch => 3
  | .loop .. => 1

/-- Two things, at `0` and `1`. -/
def two {α : Type} (a b : α) : Fin 2 → α
  | ⟨0, _⟩ => a
  | _ => b

@[simp] theorem two_zero {α : Type} (a b : α) : two a b 0 = a := rfl
@[simp] theorem two_one {α : Type} (a b : α) : two a b 1 = b := rfl

theorem lt0 {n : Nat} : 0 < n + 1 := Nat.zero_lt_succ n
theorem lt1 {n : Nat} : 1 < n + 2 := by omega
theorem lt2 {n : Nat} : 2 < n + 3 := by omega

/-- The sort of each part: an expression in the form's context, except the
body after a declaration, in the context with the declared variable, and the
step of a loop, in the context with its index. -/
def FForm.part : {s : FSort S} → (φ : FForm P DR s) → Fin φ.arity → FSort S
  | _, .decl (Γ := Γ) σ x, j => two (.expr Γ) (.body ((x, σ) :: Γ)) j
  | _, .loop (Γ := Γ) i _ _ _ _, _ => .step ((i, .atom S.size) :: Γ)
  | s, _, _ => .expr s.ctx

/-- The signature of FJlt's forms without calls. -/
def fsig (P : List (Decl S)) (DR : List (Constr S × TVar)) : Sig where
  Srt := FSort S
  Form := FForm P DR
  arity := FForm.arity
  part := FForm.part

/-! ### The standard's evaluation, form by form

Each rule is the dynamic rule of `Eval`, `EStep` or `EBody` for the form, with
the evaluations of the parts in place of those of the subexpressions. -/

/-- `⊖`, at an atom. -/
def unOp (u : S.USym) (vs : Fin 1 → Value S) : Option (Value S) :=
  match vs 0 with
  | .atom a => some (.atom (S.unFn u a))
  | _ => none

/-- `⊕`, at two atoms. -/
def binOp (o : S.BSym) (vs : Fin 2 → Value S) : Option (Value S) :=
  match vs 0, vs 1 with
  | .atom a, .atom b => some (.atom (S.binFn o a b))
  | _, _ => none

/-- `⊘`, at two atoms, where it has a value. -/
def pbinOp (o : S.PSym) (vs : Fin 2 → Value S) : Option (Value S) :=
  match vs 0, vs 1 with
  | .atom a, .atom b => (S.pbinFn o a b).map .atom
  | _, _ => none

/-- `static_cast<b>`, at an atom. -/
def castOp (b : S.A) (vs : Fin 1 → Value S) : Option (Value S) :=
  match vs 0 with
  | .atom a => some (.atom (S.castFn b a))
  | _ => none

/-- An aggregate: the tuple of the values. -/
def aggOp {n : Nat} (vs : Fin n → Value S) : Option (Value S) := some (.tuple (List.ofFn vs))

/-- A choice: the condition, then only the branch it selects. -/
def condRule (m₀ m₁ m₂ : Env S → Value S → Prop) : Env S → Value S → Prop :=
  fun η v => (m₀ η (.atom S.tt) ∧ m₁ η v) ∨ (m₀ η (.atom S.ff) ∧ m₂ η v)

/-- A member `e.y` annotated `τ`: the component at the index that the
declarations give `y` in the struct `τ` names (E-Mem). -/
def memRule (P : List (Decl S)) (τ : Ty S) (y : Name) (m : Env S → Value S → Prop) :
    Env S → Value S → Prop :=
  fun η v => ∃ vs O h fs c k, m η (.tuple vs) ∧ τ.head = some O ∧ Decl.struct h O fs c ∈ P ∧
    fieldIdx fs y = some k ∧ vs[k]? = some v

/-- A loop: the count at `n`, the start at `x`, and the step once for each
index below the count (E-Loop). -/
def loopRule (i n x : Name) (m : Env S → Value S → Prop) : Env S → Value S → Prop :=
  fun η v => ∃ (c : S.V) (w : Nat → Value S), η.lookup n = some (.atom c) ∧ η.lookup x = some (w 0) ∧
    (∀ k, k < S.count c → m ((i, .atom (S.index k)) :: (x, w k) :: η) (w (k + 1))) ∧
    v = w (S.count c)

/-- The rule of each form. -/
def FForm.rule : {s : FSort S} → (φ : FForm P DR s) → (Fin φ.arity → Env S → Value S → Prop) →
    Env S → Value S → Prop
  | _, .var x _, _ => fun η v => η.lookup x = some v
  | _, .const c, ms => strict (fun _ => some (.atom c)) ms
  | _, .un u _ _ _, ms => strict (unOp u) ms
  | _, .bin o _ _ _ _, ms => strict (binOp o) ms
  | _, .pbin o _ _ _ _, ms => strict (pbinOp o) ms
  | _, .cond, ms => condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)
  | _, .cast b _ _, ms => strict (castOp b) ms
  | _, .agg .., ms => strict aggOp ms
  | _, .aggUse .., ms => strict aggOp ms
  | _, .mem O _ _ y _ _ _ _ _, ms => memRule P (.str O) y (ms ⟨0, lt0⟩)
  | _, .memUse O σs _ _ _ y _ _ _ _ _ _, ms => memRule P (.app O σs) y (ms ⟨0, lt0⟩)
  | _, .assign, ms => ms ⟨0, lt0⟩
  | _, .sIte, ms => condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)
  | _, .decl _ x, ms => fun η w => ∃ v, ms ⟨0, lt0⟩ η v ∧ ms ⟨1, lt1⟩ ((x, v) :: η) w
  | _, .ret, ms => ms ⟨0, lt0⟩
  | _, .branch, ms => condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)
  | _, .loop i n x _ _, ms => loopRule i n x (ms ⟨0, lt0⟩)

/-- The standard's evaluation of FJlt's forms. -/
def fsrc (P : List (Decl S)) (DR : List (Constr S × TVar)) : Source (fsig P DR) where
  Env := Env S
  Val := Value S
  rule := FForm.rule

/-! ### The clauses -/

/-- The clause of each form: the term that `Tr`, `TrStep` or `TrBody` gives it,
with holes for the parts. -/
def FForm.cl : {s : FSort S} → (φ : FForm P DR s) → (Fin φ.arity → Tm S) → Tm S
  | _, .var x _, _ => .var (.loc x)
  | _, .const c, _ => .const c
  | _, .un u _ _ _, ts => .un u (ts ⟨0, lt0⟩)
  | _, .bin o _ _ _ _, ts => .bin o (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩)
  | _, .pbin o _ _ _ _, ts => .pbin o (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩)
  | _, .cond, ts => .ite (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩) (ts ⟨2, lt2⟩)
  | _, .cast b _ _, ts => .cast b (ts ⟨0, lt0⟩)
  | _, .agg .., ts => .tuple (List.ofFn ts)
  | _, .aggUse .., ts => .tuple (List.ofFn ts)
  | _, .mem _ _ _ _ _ k _ _ _, ts => .proj k (ts ⟨0, lt0⟩)
  | _, .memUse _ _ _ _ _ _ _ k _ _ _ _, ts => .proj k (ts ⟨0, lt0⟩)
  | _, .assign, ts => ts ⟨0, lt0⟩
  | _, .sIte, ts => .ite (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩) (ts ⟨2, lt2⟩)
  | _, .decl _ x, ts => .app (.lam [.loc x] (ts ⟨1, lt1⟩)) [ts ⟨0, lt0⟩]
  | _, .ret, ts => ts ⟨0, lt0⟩
  | _, .branch, ts => .ite (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩) (ts ⟨2, lt2⟩)
  | _, .loop i n x _ _, ts => .iter (.var (.loc n)) (.var (.loc x)) (.lam [.loc i, .loc x] (ts ⟨0, lt0⟩))

/-- FJlt's clauses. -/
def fcl (P : List (Decl S)) (DR : List (Constr S × TVar)) : Clauses (fsig P DR) S where
  cl := FForm.cl

/-- The reading: the variables of the sort's context hold in the target the
images of their values (`VA`), and a value is read by `vimg`. -/
def frd (P : List (Decl S)) (DR : List (Constr S × TVar)) : Reading (fsrc P DR) S where
  env s η ρ := VA ρ η s.ctx
  img := vimg

/-! ### Each clause is adequate -/

section Adequacy
variable (T : Target S)

theorem evl_ofFn {ρ : TEnv S} : ∀ {n : Nat} (ts : Fin n → Tm S) (ws : Fin n → TVal S),
    (∀ j, T.ev ρ (ts j) (ws j)) → EvL T.ev ρ (List.ofFn ts) (List.ofFn ws)
  | 0, _, _, _ => by simp only [List.ofFn_zero]; exact .nil
  | _ + 1, ts, ws, h => by
    rw [List.ofFn_succ, List.ofFn_succ]
    exact .cons (h 0) (evl_ofFn _ _ (fun j => h j.succ))

/-! The strict forms, adequate at values. -/

theorem un_adequate (u : S.USym) :
    AdequateOp T vimg (unOp u) (fun ts => .un u (ts 0)) := by
  intro vs v hop ρ ts hts
  have h0 := hts 0
  cases h : vs 0 with
  | atom a =>
    simp only [unOp, h, Option.some.injEq] at hop
    subst hop
    rw [h] at h0
    exact T.un h0
  | tuple _ => simp [unOp, h] at hop

theorem bin_adequate (o : S.BSym) :
    AdequateOp T vimg (binOp o) (fun ts => .bin o (ts 0) (ts 1)) := by
  intro vs v hop ρ ts hts
  have h0 := hts 0
  have h1 := hts 1
  cases ha : vs 0 <;> cases hb : vs 1 <;> simp only [binOp, ha, hb, Option.some.injEq, reduceCtorEq] at hop
  subst hop
  rw [ha] at h0
  rw [hb] at h1
  exact T.bin h0 h1

theorem pbin_adequate (o : S.PSym) :
    AdequateOp T vimg (pbinOp o) (fun ts => .pbin o (ts 0) (ts 1)) := by
  intro vs v hop ρ ts hts
  have h0 := hts 0
  have h1 := hts 1
  cases ha : vs 0 <;> cases hb : vs 1 <;> simp only [pbinOp, ha, hb, reduceCtorEq] at hop
  obtain ⟨c, hc, rfl⟩ := Option.map_eq_some_iff.1 hop
  rw [ha] at h0
  rw [hb] at h1
  exact T.pbin h0 h1 hc

theorem cast_adequate (b : S.A) :
    AdequateOp T vimg (castOp b) (fun ts => .cast b (ts 0)) := by
  intro vs v hop ρ ts hts
  have h0 := hts 0
  cases h : vs 0 with
  | atom a =>
    simp only [castOp, h, Option.some.injEq] at hop
    subst hop
    rw [h] at h0
    exact T.cast h0
  | tuple _ => simp [castOp, h] at hop

theorem agg_adequate {n : Nat} :
    AdequateOp T vimg (aggOp (n := n)) (fun ts => .tuple (List.ofFn ts)) := by
  intro vs v hop ρ ts hts
  cases hop
  rw [vimg_tuple, List.map_ofFn]
  exact T.tuple (evl_ofFn T ts _ hts)

theorem cond_agrees {Γ : Ctx S} {m₀ m₁ m₂ : Env S → Value S → Prop} {t₀ t₁ t₂ : Tm S}
    (h₀ : Agrees T (frd P DR) (.expr Γ) m₀ t₀) (h₁ : Agrees T (frd P DR) (.expr Γ) m₁ t₁)
    (h₂ : Agrees T (frd P DR) (.expr Γ) m₂ t₂) (s : FSort S) (hs : s.ctx = Γ) :
    Agrees T (frd P DR) s (condRule m₀ m₁ m₂) (.ite t₀ t₁ t₂) := by
  intro η ρ hr v hv
  have hr' : VA ρ η Γ := hs ▸ hr
  rcases hv with ⟨e0, e1⟩ | ⟨e0, e2⟩
  · exact T.if_true (h₀ η ρ hr' _ e0) (h₁ η ρ hr' _ e1)
  · exact T.if_false (h₀ η ρ hr' _ e0) (h₂ η ρ hr' _ e2)

theorem mem_agrees (hU : Unique3 P) {Γ : Ctx S} {τ : Ty S} {O : Name} {h : Option (Header S)}
    {fs : List (Ty S × Name)} {c : Option (CallOp S)} {y : Name} {k : Nat}
    (hO : τ.head = some O) (hm : Decl.struct h O fs c ∈ P) (hk : fieldIdx fs y = some k)
    {m : Env S → Value S → Prop} {t : Tm S} (h₀ : Agrees T (frd P DR) (.expr Γ) m t) :
    Agrees T (frd P DR) (.expr Γ) (memRule P τ y m) (.proj k t) := by
  intro η ρ hr v ⟨vs, O', h', fs', c', k', e0, hO', hm', hk', hw⟩
  rw [hO] at hO'
  cases hO'
  obtain ⟨_, rfl, _⟩ := hU.struct hm' hm
  rw [hk] at hk'
  cases hk'
  have ht := h₀ η ρ hr _ e0
  simp only [frd] at ht ⊢
  rw [vimg_tuple] at ht
  exact T.proj ht (by rw [List.getElem?_map, hw]; rfl)

/-- **Each clause of FJlt's forms without calls is adequate**, where no two
structs share a name. -/
theorem fjlt_adequate (hU : Unique3 P) :
    ∀ {s : FSort S} (φ : FForm P DR s), Adequate T (fcl P DR) (frd P DR) (Sg := fsig P DR) φ := by
  intro s φ
  cases φ with
  | var x hl =>
    intro _ _ _ η ρ hr v hv
    exact T.var (hr _ _ _ hl hv)
  | const c =>
    refine adequate_strict T (fcl P DR) (frd P DR) (Sg := fsig P DR) _ (fun _ => some (.atom c))
      (fun _ => rfl) (fun _ _ h _ => h) ?_
    intro vs v hop ρ ts _
    cases hop
    exact T.const
  | un u b₁ b hu =>
    exact adequate_strict T (fcl P DR) (frd P DR) (Sg := fsig P DR) _ (unOp u)
      (fun _ => rfl) (fun _ _ h _ => h) (un_adequate T u)
  | bin o b₁ b₂ b hb =>
    exact adequate_strict T (fcl P DR) (frd P DR) (Sg := fsig P DR) _ (binOp o)
      (fun _ => rfl) (fun _ _ h _ => h) (bin_adequate T o)
  | pbin o b₁ b₂ b hb =>
    exact adequate_strict T (fcl P DR) (frd P DR) (Sg := fsig P DR) _ (pbinOp o)
      (fun _ => rfl) (fun _ _ h _ => h) (pbin_adequate T o)
  | cond =>
    intro ms ts hag
    exact cond_agrees T (hag ⟨0, lt0⟩) (hag ⟨1, lt1⟩) (hag ⟨2, lt2⟩) _ rfl
  | cast b b' hc =>
    exact adequate_strict T (fcl P DR) (frd P DR) (Sg := fsig P DR) _ (castOp b)
      (fun _ => rfl) (fun _ _ h _ => h) (cast_adequate T b)
  | agg O fs c hm =>
    exact adequate_strict T (fcl P DR) (frd P DR) (Sg := fsig P DR) _ aggOp
      (fun _ => rfl) (fun _ _ h _ => h) (agg_adequate T)
  | aggUse O σs αs Qs fs c Rs hm hl hQ =>
    exact adequate_strict T (fcl P DR) (frd P DR) (Sg := fsig P DR) _ aggOp
      (fun _ => rfl) (fun _ _ h _ => h) (agg_adequate T)
  | mem O fs c y τ k hm hf hk =>
    intro ms ts hag
    exact mem_agrees T hU rfl hm hk (hag ⟨0, lt0⟩)
  | memUse O σs h fs c y τ k hm hl hf hk =>
    intro ms ts hag
    exact mem_agrees T hU rfl hm hk (hag ⟨0, lt0⟩)
  | assign =>
    intro ms ts hag η ρ hr v hv
    exact hag ⟨0, lt0⟩ η ρ hr v hv
  | sIte =>
    intro ms ts hag
    exact cond_agrees T (hag ⟨0, lt0⟩) (hag ⟨1, lt1⟩) (hag ⟨2, lt2⟩) _ rfl
  | decl σ x =>
    rename_i Γ
    intro ms ts hag η ρ hr w ⟨v, h0, h1⟩
    have hr : VA ρ η Γ := hr
    have hte := hag ⟨0, lt0⟩ η ρ hr v h0
    have hV' : VA ((.loc x, vimg v) :: ρ) ((x, v) :: η) ((x, σ) :: Γ) := by
      refine va_cons (fun y τ' hy hl => ?_) hr
      have hyx : (y == x) = false := by simpa using hy
      simpa [List.lookup, hyx] using hl
    exact T.app T.lam (.cons hte .nil) rfl (hag ⟨1, lt1⟩ _ _ hV' w h1)
  | ret =>
    intro ms ts hag η ρ hr v hv
    exact hag ⟨0, lt0⟩ η ρ hr v hv
  | branch =>
    intro ms ts hag
    exact cond_agrees T (hag ⟨0, lt0⟩) (hag ⟨1, lt1⟩) (hag ⟨2, lt2⟩) _ rfl
  | loop i n x hn hx =>
    rename_i Γ τ
    intro ms ts hag η ρ hr v ⟨c, w, hn', hx', hs', hv'⟩
    have hr : VA ρ η Γ := hr
    have hcn : ρ.lookup (.loc n) = some (.const c) := hr _ _ _ hn hn'
    have hcx : ρ.lookup (.loc x) = some (vimg (w 0)) := hr _ _ _ hx hx'
    subst hv'
    refine T.iter (ws := fun k => vimg (w k)) (T.var hcn) (T.var hcx) T.lam rfl
      (fun k hk => ?_) rfl
    have hV1 : VA ((.loc x, vimg (w k)) :: ρ) ((x, w k) :: η) Γ :=
      va_cons (fun _ _ _ h => h) hr
    have hV2 : VA ((.loc i, vimg (.atom (S.index k))) :: (.loc x, vimg (w k)) :: ρ)
        ((i, .atom (S.index k)) :: (x, w k) :: η) ((i, .atom S.size) :: Γ) := by
      refine va_cons (fun y τ' hy hl => ?_) hV1
      have hyi : (y == i) = false := by simpa using hy
      simpa [List.lookup, hyi] using hl
    exact hag ⟨0, lt0⟩ _ _ hV2 _ (hs' k hk)

end Adequacy

/-! ### Every image without a call is a translation

With no constraint in scope (`DR = []`) no required expression has an image,
so an expression without a call has its image by the rules that are forms
here. -/

end Jlt.Criteria

namespace Jlt.Featherweight
variable {S : Atoms}

mutual
/-- An expression without a call `f(ē)` or `e(ē)`. -/
def Expr.CallFree : Expr S → Prop
  | .var _ => True
  | .const _ => True
  | .un _ e => e.CallFree
  | .bin _ a b => a.CallFree ∧ b.CallFree
  | .pbin _ a b => a.CallFree ∧ b.CallFree
  | .cond c a b => c.CallFree ∧ a.CallFree ∧ b.CallFree
  | .call .. => False
  | .ocall .. => False
  | .agg _ es => Expr.CallFreeL es
  | .mem _ e _ => e.CallFree
  | .cast _ e => e.CallFree
def Expr.CallFreeL : List (Expr S) → Prop
  | [] => True
  | e :: es => e.CallFree ∧ Expr.CallFreeL es
end

/-- A step without a call. -/
def Step.CallFree : Step S → Prop
  | .assign _ e => e.CallFree
  | .ite c _ a _ b => c.CallFree ∧ a.CallFree ∧ b.CallFree

/-- A body without a call. -/
def Body.CallFree : Body S → Prop
  | .decl _ _ e B => e.CallFree ∧ B.CallFree
  | .ret e => e.CallFree
  | .ite c a b => c.CallFree ∧ a.CallFree ∧ b.CallFree
  | .loop _ _ s _ => s.CallFree

end Jlt.Featherweight

namespace Jlt.Criteria
open Jlt.Featherweight
variable {S : Atoms} {P : List (Decl S)} {DR : List (Constr S × TVar)}

theorem ntr_nil {Q : Constr S} {t : Tm S} (h : NTr P [] Q t) : False := by
  induction h with
  | here hm => cases hm
  | unfold _ _ _ _ ih => exact ih

/-- Three things, at `0`, `1` and `2`. -/
def three {α : Type} (a b c : α) : Fin 3 → α
  | ⟨0, _⟩ => a
  | ⟨1, _⟩ => b
  | _ => c

theorem fin2_all {p : Fin 2 → Prop} (h0 : p ⟨0, lt0⟩) (h1 : p ⟨1, lt1⟩) : ∀ j, p j
  | ⟨0, _⟩ => h0
  | ⟨1, _⟩ => h1

theorem fin3_all {p : Fin 3 → Prop} (h0 : p ⟨0, lt0⟩) (h1 : p ⟨1, lt1⟩)
    (h2 : p ⟨2, lt2⟩) : ∀ j, p j
  | ⟨0, _⟩ => h0
  | ⟨1, _⟩ => h1
  | ⟨2, _⟩ => h2

/-- The parts of a declaration: an expression and a body. -/
def declArgs {Γ : Ctx S} {σ : Ty S} {x : Name} (u : Term (fsig P DR) (.expr Γ))
    (b : Term (fsig P DR) (.body ((x, σ) :: Γ))) :
    (j : Fin 2) → Term (fsig P DR) (two (.expr Γ) (.body ((x, σ) :: Γ)) j)
  | ⟨0, _⟩ => u
  | ⟨1, _⟩ => b

/-- The terms of an argument list, read as the parts of an aggregate. -/
def argsOf {Γ : Ctx S} (us : List (Term (fsig P DR) (.expr Γ))) {n : Nat} (hl : us.length = n) :
    Fin n → Term (fsig P DR) (.expr Γ) :=
  fun j => us[j.val]'(hl ▸ j.isLt)

theorem ofFn_argsOf {Γ : Ctx S} (us : List (Term (fsig P DR) (.expr Γ))) {n : Nat}
    (hl : us.length = n) :
    List.ofFn (fun j => (fcl P DR).tr (argsOf us hl j)) = us.map (fcl P DR).tr := by
  subst hl
  apply List.ext_getElem <;> simp [argsOf]

mutual
/-- **An image without a call is a translation.**  A term whose translation is
the image, and whose evaluation holds wherever the expression's does. -/
theorem cover_e {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr P [] Γ e τ t) :
    e.CallFree → ∃ u : Term (fsig P []) (.expr Γ), (fcl P []).tr u = t ∧
      ∀ η v, Eval P η e v → (fsrc P []).eval u η v :=
  match h with
  | .var hl => fun _ =>
    ⟨.node (Sg := fsig P []) (.var _ hl) (fun j => j.elim0), rfl, fun η v hv => by
      cases hv with
      | E_Var hl' => exact hl'⟩
  | .const (c := c) _ => fun _ =>
    ⟨.node (Sg := fsig P []) (.const c) (fun j => j.elim0), rfl, fun η v hv => by
      cases hv
      exact ⟨fun j => j.elim0, fun j => j.elim0, rfl⟩⟩
  | .un (u := uo) (b₁ := b₁) (b := b) hu he => fun hc => by
    obtain ⟨u, rfl, hu'⟩ := cover_e he hc
    refine ⟨.node (Sg := fsig P []) (.un uo b₁ b hu) (fun _ => u), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_Un h1 hw =>
      subst hw
      exact ⟨fun _ => .atom _, fun _ => hu' η _ h1, rfl⟩
  | .bin (o := o) (b₁ := b₁) (b₂ := b₂) (b := b) hb h₁ h₂ => fun hc => by
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e h₁ hc.1
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e h₂ hc.2
    refine ⟨.node (Sg := fsig P []) (.bin o b₁ b₂ b hb) (two u₁ u₂), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_Op e1 e2 hw =>
      subst hw
      exact ⟨two (.atom _) (.atom _), fin2_all (hu₁ η _ e1) (hu₂ η _ e2), rfl⟩
  | .pbin (o := o) (b₁ := b₁) (b₂ := b₂) (b := b) hb h₁ h₂ => fun hc => by
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e h₁ hc.1
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e h₂ hc.2
    refine ⟨.node (Sg := fsig P []) (.pbin o b₁ b₂ b hb) (two u₁ u₂), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_POp e1 e2 hp =>
      exact ⟨two (.atom _) (.atom _), fin2_all (hu₁ η _ e1) (hu₂ η _ e2),
        congrArg (Option.map Value.atom) hp⟩
  | .cond h₀ h₁ h₂ => fun hc => by
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e h₀ hc.1
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e h₁ hc.2.1
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e h₂ hc.2.2
    refine ⟨.node (Sg := fsig P []) .cond (three u₀ u₁ u₂), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_True e0 e1 => exact .inl ⟨hu₀ η _ e0, hu₁ η _ e1⟩
    | E_False e0 e2 => exact .inr ⟨hu₀ η _ e0, hu₂ η _ e2⟩
  | .cast (b := b) (b' := b') he hc' => fun hc => by
    obtain ⟨u, rfl, hu'⟩ := cover_e he hc
    refine ⟨.node (Sg := fsig P []) (.cast b b' hc') (fun _ => u), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_Cast h1 hw =>
      subst hw
      exact ⟨fun _ => .atom _, fun _ => hu' η _ h1, rfl⟩
  | .call .. => fun hc => hc.elim
  | .use .. => fun hc => hc.elim
  | .req hN _ _ _ => fun _ => (ntr_nil hN).elim
  | .ocall .. => fun hc => hc.elim
  | .ouse .. => fun hc => hc.elim
  | .agg (O := O) (fs := fs) (c := c) hm ha => fun hc => by
    obtain ⟨us, rfl, hl, hus⟩ := cover_args ha hc
    have hl' : us.length = fs.length := by simpa using hl
    refine ⟨.node (Sg := fsig P []) (.agg O fs c hm) (argsOf us hl'), ?_, fun η v hv => ?_⟩
    · exact congrArg Tm.tuple (ofFn_argsOf us hl')
    · cases hv with
      | E_Agg ha' =>
        rename_i vs
        obtain ⟨hvl, hvs⟩ := hus η vs ha'
        refine ⟨fun j => vs[j.val]'(by rw [hvl, hl']; exact j.isLt),
          fun j => hvs j.val (by rw [hl']; exact j.isLt) _, ?_⟩
        show some (Value.tuple _) = _
        congr 2
        apply List.ext_getElem <;> simp [hvl, hl', FForm.arity]
  | .aggUse (O := O) (σs := σs) (αs := αs) (Qs := Qs) (fs := fs) (c := c) (Rs := Rs)
      hm hlen hQ ha => fun hc => by
    obtain ⟨us, rfl, hl, hus⟩ := cover_args ha hc
    have hl' : us.length = fs.length := by simpa using hl
    refine ⟨.node (Sg := fsig P []) (.aggUse O σs αs Qs fs c Rs hm hlen hQ) (argsOf us hl'), ?_,
      fun η v hv => ?_⟩
    · exact congrArg Tm.tuple (ofFn_argsOf us hl')
    · cases hv with
      | E_Agg ha' =>
        rename_i vs
        obtain ⟨hvl, hvs⟩ := hus η vs ha'
        refine ⟨fun j => vs[j.val]'(by rw [hvl, hl']; exact j.isLt),
          fun j => hvs j.val (by rw [hl']; exact j.isLt) _, ?_⟩
        show some (Value.tuple _) = _
        congr 2
        apply List.ext_getElem <;> simp [hvl, hl', FForm.arity]
  | .mem (O := O) (y := y) (fs := fs) (c := c) (τ := τ) (k := k) he hm hf hk => fun hc => by
    obtain ⟨u, rfl, hu'⟩ := cover_e he hc
    refine ⟨.node (Sg := fsig P []) (.mem O fs c y τ k hm hf hk) (fun _ => u), rfl,
      fun η v hv => ?_⟩
    cases hv with
    | E_Mem he' hO hm' hk' hw' => exact ⟨_, _, _, _, _, _, hu' η _ he', hO, hm', hk', hw'⟩
  | .memUse (O := O) (σs := σs) (y := y) (h := hh) (fs := fs) (c := c) (τ := τ) (k := k)
      he hm hl hf hk _ => fun hc => by
    obtain ⟨u, rfl, hu'⟩ := cover_e he hc
    refine ⟨.node (Sg := fsig P []) (.memUse O σs hh fs c y τ k hm hl hf hk) (fun _ => u), rfl,
      fun η v hv => ?_⟩
    cases hv with
    | E_Mem he' hO hm' hk' hw' => exact ⟨_, _, _, _, _, _, hu' η _ he', hO, hm', hk', hw'⟩
termination_by structural h

/-- The arguments: a list of terms, one for each, with the evaluations at
their places. -/
theorem cover_args {Γ : Ctx S} {es : List (Expr S)} {τs : List (Ty S)} {As : List (Tm S)}
    (h : TrArgs P [] Γ es τs As) :
    Expr.CallFreeL es → ∃ us : List (Term (fsig P []) (.expr Γ)), us.map (fcl P []).tr = As ∧
      us.length = τs.length ∧
      ∀ η vs, EArgs P η es vs → vs.length = us.length ∧
        ∀ (k : Nat) (h₁ : k < us.length) (h₂ : k < vs.length), (fsrc P []).eval us[k] η vs[k] :=
  match h with
  | .nil => fun _ => ⟨[], rfl, rfl, fun η vs hv => by
      cases hv
      exact ⟨rfl, fun k h₁ => absurd h₁ (Nat.not_lt_zero _)⟩⟩
  | .cons he hs => fun hc => by
    obtain ⟨u, rfl, hu⟩ := cover_e he hc.1
    obtain ⟨us, rfl, hl, hus⟩ := cover_args hs hc.2
    refine ⟨u :: us, rfl, by simp [hl], fun η vs hv => ?_⟩
    cases hv with
    | cons h1 h2 =>
      obtain ⟨hvl, hvs⟩ := hus η _ h2
      refine ⟨by simp [hvl], fun k h₁ h₂ => ?_⟩
      cases k with
      | zero => exact hu η _ h1
      | succ k => exact hvs k (by simpa using h₁) (by simpa using h₂)
termination_by structural h
end

theorem cover_step {Γ : Ctx S} {x : Name} {s : Step S} {τ : Ty S} {t : Tm S}
    (h : TrStep P [] Γ x s τ t) (hc : s.CallFree) :
    ∃ u : Term (fsig P []) (.step Γ), (fcl P []).tr u = t ∧
      ∀ η v, EStep P η s v → (fsrc P []).eval u η v := by
  cases h with
  | assign he =>
    obtain ⟨u, rfl, hu⟩ := cover_e he hc
    refine ⟨.node (Sg := fsig P []) .assign (fun _ => u), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_Assign h1 => exact hu η _ h1
  | ite h₀ h₁ h₂ =>
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e h₀ hc.1
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e h₁ hc.2.1
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e h₂ hc.2.2
    refine ⟨.node (Sg := fsig P []) .sIte (three u₀ u₁ u₂), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_StepTrue e0 e1 => exact .inl ⟨hu₀ η _ e0, hu₁ η _ e1⟩
    | E_StepFalse e0 e2 => exact .inr ⟨hu₀ η _ e0, hu₂ η _ e2⟩

/-- **A body's image without a call is a translation.** -/
theorem cover_body {Γ : Ctx S} {B : Body S} {τ : Ty S} {t : Tm S} (h : TrBody P [] Γ B τ t) :
    B.CallFree → ∃ u : Term (fsig P []) (.body Γ), (fcl P []).tr u = t ∧
      ∀ η v, EBody P η B v → (fsrc P []).eval u η v := by
  induction h with
  | @decl Γ σ x e B τ te tB he _ ih =>
    intro hc
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e he hc.1
    obtain ⟨u₁, rfl, hu₁⟩ := ih hc.2
    refine ⟨.node (Sg := fsig P []) (.decl σ x) (declArgs u₀ u₁), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_Decl h1 h2 => exact ⟨_, hu₀ η _ h1, hu₁ _ _ h2⟩
  | ret he =>
    intro hc
    obtain ⟨u, rfl, hu⟩ := cover_e he hc
    refine ⟨.node (Sg := fsig P []) .ret (fun _ => u), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_Return h1 => exact hu η _ h1
  | branch h₀ h₁ h₂ =>
    intro hc
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e h₀ hc.1
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e h₁ hc.2.1
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e h₂ hc.2.2
    refine ⟨.node (Sg := fsig P []) .branch (three u₀ u₁ u₂), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_BranchTrue e0 e1 => exact .inl ⟨hu₀ η _ e0, hu₁ η _ e1⟩
    | E_BranchFalse e0 e2 => exact .inr ⟨hu₀ η _ e0, hu₂ η _ e2⟩
  | @loop Γ i n x s τ ts hn hx hs =>
    intro hc
    obtain ⟨u, rfl, hu⟩ := cover_step hs hc
    refine ⟨.node (Sg := fsig P []) (.loop i n x hn hx) (fun _ => u), rfl, fun η v hv => ?_⟩
    cases hv with
    | E_Loop hn' hx' hs' hv' => exact ⟨_, _, hn', hx', fun k hk => hu _ _ (hs' k hk), hv'⟩

/-! ### Agreement on the fragment, from the generic theorem -/

section Fragment
variable (T : Target S)

/-- **Agreement for an expression without a call**, from Theorem `adequacy`:
typed with no constraint in scope, where no two structs share a name, at
target values `ρ` of the images of the values `η` of its variables. -/
theorem agreement_callfree (hU : Unique3 P) {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S}
    (h : Tr P [] Γ e τ t) (hc : e.CallFree) {ρ : TEnv S} {η : Env S} (hV : VA ρ η Γ)
    {v : Value S} (hv : Eval P η e v) : T.ev ρ t (vimg v) := by
  obtain ⟨u, rfl, hu⟩ := cover_e h hc
  exact adequacy T (fcl P []) (frd P []) (fun φ => fjlt_adequate T hU φ) u η ρ hV v (hu η v hv)

/-- **Agreement, equation form, for an expression without a call**, in the
environment of `Agreement.agreement` with any definitions `ρ` after the
images of `η`: the target's evaluation of the image is `vimg v` and nothing
else. -/
theorem agreement_callfree_eq (hU : Unique3 P) {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S}
    (h : Tr P [] Γ e τ t) (hc : e.CallFree) (η : Env S) (ρ : TEnv S) {v : Value S}
    (hv : Eval P η e v) : ∀ w, T.ev (envImg η ++ ρ) t w ↔ w = vimg v := by
  obtain ⟨u, rfl, hu⟩ := cover_e h hc
  exact (adequacy_eq T (fcl P []) (frd P []) (fun φ => fjlt_adequate T hU φ) u
    (va_envImg ρ η Γ) (hu η v hv)).1

/-- **Agreement for a body without a call**, from Theorem `adequacy`. -/
theorem agreement_body_callfree (hU : Unique3 P) {Γ : Ctx S} {B : Body S} {τ : Ty S} {t : Tm S}
    (h : TrBody P [] Γ B τ t) (hc : B.CallFree) {ρ : TEnv S} {η : Env S} (hV : VA ρ η Γ)
    {v : Value S} (hv : EBody P η B v) : T.ev ρ t (vimg v) := by
  obtain ⟨u, rfl, hu⟩ := cover_body h hc
  exact adequacy T (fcl P []) (frd P []) (fun φ => fjlt_adequate T hU φ) u η ρ hV v (hu η v hv)

/-- On its fragment, `Agreement.agreement` follows from the generic theorem:
its conclusion, with only the uniqueness of struct names of its hypotheses. -/
theorem agreement_of_criteria (p : Program S) (hU : Unique3 p.decls) {tds : List (Tm S)}
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr p.decls [] Γ e τ t) (hc : e.CallFree)
    {η : Env S} {v : Value S} (hv : Eval p.decls η e v) :
    T.ev (envImg η ++ genv tds) t (vimg v) :=
  agreement_callfree T hU h hc (va_envImg _ η Γ) hv

end Fragment

end Jlt.Criteria
