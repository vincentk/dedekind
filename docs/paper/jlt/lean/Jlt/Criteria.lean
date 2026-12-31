import Jlt.Agreement

/-!
# The criteria, and FJlt as forms that meet them

The generic statement of Definitions (Form), (clauses), (Translation), Lemma
(Compositional) and Definition (Adequate) of `sections/2-jlt.tex`: terms
over a signature of forms with sorts, the source's evaluation given form by
form, a clause per form, a reading of the target at each sort, and Theorem
`closure`: a property that every form preserves holds of every term, the
induction that the terms give as the free algebra.  Theorem `adequacy` is
its instance at agreement: where every clause is adequate, the compositional
translation agrees with the source's evaluation.  Its instances on the source
alone are that every term is defined, single-valued, and total (Definition
Total of `sections/a-rules.tex`) where every form is.  A form may bind: the environment of a
part may differ from that of the form.  The target enters through the
reading, which for FJlt is the evaluation of `Jlt.Agreement.Target`.

Then the instance, all of FJlt: the rules of the image (`Tr` with `TrArgs`,
`TrEnt`, `TrEntAll`, `TrReqs`; `TrStep`, `TrBody`, `DTr`, `DTrs`) as forms,
with the pick each rule makes (the definition a call names, the field a member
reads) and its side conditions; each form's rule the standard's evaluation at
that pick.  Each clause is adequate (`fjlt_adequate`).  Every image is the
translation of a term whose evaluation holds wherever the standard's does
(`cover_e`, `cover_body`, `cover_dcl`, `cover_prog`): this is where the
static facts of `Jlt.Instances` enter (subject reduction, coherence of the
picks, totality).  From the two, by Theorem `adequacy`, the theorems of
`Jlt.Agreement` again, with their hypotheses: `ga_criteria`,
`agreement_criteria`, `agreement_eq_criteria`, `tests_agreement_criteria`.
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

/-- The source's evaluation, form by form: environments, the values of each
sort, and `rule φ ms η v`: at the environment `η` the form `φ` has the value
`v`, where `ms j` is the evaluation of its part `j`.  A rule may evaluate a
part at another environment (a binder), or not at all (a branch not taken). -/
structure Source (Sg : Sig) where
  Env : Type
  Val : Sg.Srt → Type
  rule : {s : Sg.Srt} → (φ : Sg.Form s) →
    ((j : Fin (Sg.arity φ)) → Env → Val (Sg.part φ j) → Prop) → Env → Val s → Prop

/-- The evaluation of a term, from those of its parts. -/
def Source.eval (Src : Source Sg) : {s : Sg.Srt} → Term Sg s → Src.Env → Src.Val s → Prop
  | _, .node φ args => Src.rule φ (fun j => Src.eval (args j))

/-- A clause for each form: a target object of the form's sort with a hole
for each part. -/
structure Clauses (Sg : Sig) where
  Out : Sg.Srt → Type
  cl : {s : Sg.Srt} → (φ : Sg.Form s) → ((j : Fin (Sg.arity φ)) → Out (Sg.part φ j)) → Out s

/-- The translation that the clauses give: each form's clause with the
translations of its parts in the holes. -/
def Clauses.tr (C : Clauses Sg) : {s : Sg.Srt} → Term Sg s → C.Out s
  | _, .node φ args => C.cl φ (fun j => C.tr (args j))

/-- **Lemma Compositional.**  The translation is the only map from the terms
that commutes with the clauses. -/
theorem Clauses.tr_unique (C : Clauses Sg) (f : {s : Sg.Srt} → Term Sg s → C.Out s)
    (hf : ∀ {s : Sg.Srt} (φ : Sg.Form s) (args : (j : Fin (Sg.arity φ)) → Term Sg (Sg.part φ j)),
      f (.node φ args) = C.cl φ (fun j => f (args j))) :
    ∀ {s : Sg.Srt} (t : Term Sg s), f t = C.tr t
  | _, .node φ args => by
    rw [hf]
    simp only [Clauses.tr]
    exact congrArg (C.cl φ) (funext fun j => Clauses.tr_unique C f hf (args j))

variable {S : Atoms}

/-- How the target reads the source at each sort: the target environments
that stand for a source environment, and `out s η ρ o v`: at `ρ`, the target
object `o` stands for the value `v`. -/
structure Reading (Src : Source Sg) (C : Clauses Sg) (S : Atoms) where
  env : Sg.Srt → Src.Env → TEnv S → Prop
  out : (s : Sg.Srt) → Src.Env → TEnv S → C.Out s → Src.Val s → Prop

section Closure
variable {Src : Source Sg} {C : Clauses Sg}

/-- A property `P` of an evaluation and a target object at each sort
is preserved by the form `φ`: where it holds of the parts' evaluations and
objects, it holds of the form's rule and clause. -/
def Preserves (P : (s : Sg.Srt) → (Src.Env → Src.Val s → Prop) → C.Out s → Prop)
    {s : Sg.Srt} (φ : Sg.Form s) : Prop :=
  ∀ (ms : (j : Fin (Sg.arity φ)) → Src.Env → Src.Val (Sg.part φ j) → Prop)
    (ts : (j : Fin (Sg.arity φ)) → C.Out (Sg.part φ j)),
    (∀ j, P (Sg.part φ j) (ms j) (ts j)) → P s (Src.rule φ ms) (C.cl φ ts)

/-- **Closure.**  A property that every form preserves holds of every
term's evaluation and translation. -/
theorem closure (P : (s : Sg.Srt) → (Src.Env → Src.Val s → Prop) → C.Out s → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), Preserves P φ) :
    ∀ {s : Sg.Srt} (t : Term Sg s), P s (Src.eval t) (C.tr t)
  | _, .node φ args => h φ _ _ (fun j => closure P h (args j))

end Closure

section Generic
variable {Src : Source Sg} {C : Clauses Sg} (R : Reading Src C S)

/-- An evaluation `m` and a target object `o` agree at a sort: at
environments that the reading relates, `o` stands for every value of `m`. -/
def Agrees (s : Sg.Srt) (m : Src.Env → Src.Val s → Prop) (o : C.Out s) : Prop :=
  ∀ η ρ, R.env s η ρ → ∀ v, m η v → R.out s η ρ o v

/-- **Definition Adequate**, relative to the reading: the clause of `φ`, with
objects in its holes that agree with the evaluations of the parts, agrees
with the form's evaluation. -/
def Adequate {s : Sg.Srt} (φ : Sg.Form s) : Prop :=
  ∀ (ms : (j : Fin (Sg.arity φ)) → Src.Env → Src.Val (Sg.part φ j) → Prop)
    (ts : (j : Fin (Sg.arity φ)) → C.Out (Sg.part φ j)),
    (∀ j, Agrees R (Sg.part φ j) (ms j) (ts j)) → Agrees R s (Src.rule φ ms) (C.cl φ ts)

/-- **Theorem Adequacy.**  If every clause is adequate, the translation of
every term agrees with its evaluation. -/
theorem adequacy (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), Adequate R φ) :
    ∀ {s : Sg.Srt} (t : Term Sg s), Agrees R s (Src.eval t) (C.tr t) :=
  closure (Agrees R) h

end Generic

/-! ### Instances of `closure` on the source alone, and on the target alone -/

section Instances
variable {Src : Source Sg}

/-- No target: one object at each sort. -/
def Clauses.unit (Sg : Sig) : Clauses Sg := ⟨fun _ => Unit, fun _ _ => ()⟩

/-- No source: one value at each sort, every rule true. -/
def Source.unit (Sg : Sig) : Source Sg := ⟨Unit, fun _ => Unit, fun _ _ _ _ => True⟩

/-- A property `Q` of evaluations is preserved by the form `φ`. -/
def PreservesSrc (Q : (s : Sg.Srt) → (Src.Env → Src.Val s → Prop) → Prop) {s : Sg.Srt}
    (φ : Sg.Form s) : Prop :=
  ∀ ms : (j : Fin (Sg.arity φ)) → Src.Env → Src.Val (Sg.part φ j) → Prop,
    (∀ j, Q (Sg.part φ j) (ms j)) → Q s (Src.rule φ ms)

theorem closure_src (Q : (s : Sg.Srt) → (Src.Env → Src.Val s → Prop) → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), PreservesSrc Q φ) {s : Sg.Srt} (t : Term Sg s) :
    Q s (Src.eval t) :=
  closure (C := Clauses.unit Sg) (fun s m _ => Q s m) (fun φ ms _ hj => h φ ms hj) t

/-- (C2)'s shape: a property of target objects that every clause preserves
holds of every translation. -/
theorem closure_out {C : Clauses Sg} (Q : (s : Sg.Srt) → C.Out s → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s) (ts : (j : Fin (Sg.arity φ)) → C.Out (Sg.part φ j)),
      (∀ j, Q (Sg.part φ j) (ts j)) → Q s (C.cl φ ts))
    {s : Sg.Srt} (t : Term Sg s) : Q s (C.tr t) :=
  closure (Src := Source.unit Sg) (fun s _ o => Q s o) (fun φ _ ts hj => h φ ts hj) t

variable (D : (s : Sg.Srt) → Src.Env → Prop)

/-- Defined on the domain `D`, with a value in the range `Rg`. -/
def Defined (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop) (s : Sg.Srt)
    (m : Src.Env → Src.Val s → Prop) : Prop :=
  ∀ η, D s η → ∃ v, m η v ∧ Rg s η v

/-- At most one value at each environment of the domain. -/
def SingleValued (s : Sg.Srt) (m : Src.Env → Src.Val s → Prop) : Prop :=
  ∀ η, D s η → ∀ v v', m η v → m η v' → v = v'

/-- **Definition Total** (`def:total`): exactly one value at each
environment of the domain. -/
def Total (s : Sg.Srt) (m : Src.Env → Src.Val s → Prop) : Prop :=
  ∀ η, D s η → ∃ v, m η v ∧ ∀ v', m η v' → v' = v

theorem total_iff (s : Sg.Srt) (m : Src.Env → Src.Val s → Prop) :
    Total D s m ↔ Defined D (fun _ _ _ => True) s m ∧ SingleValued D s m := by
  unfold Total Defined SingleValued
  constructor
  · intro h
    exact ⟨fun η hη => let ⟨v, hv, _⟩ := h η hη; ⟨v, hv, trivial⟩,
      fun η hη v v' hv hv' => let ⟨_, _, hu⟩ := h η hη; (hu v hv).trans (hu v' hv').symm⟩
  · intro ⟨hd, hs⟩ η hη
    obtain ⟨v, hv, _⟩ := hd η hη
    exact ⟨v, hv, fun v' hv' => hs η hη v' v hv' hv⟩

theorem defined_all (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), PreservesSrc (Defined D Rg) φ) {s : Sg.Srt}
    (t : Term Sg s) : Defined D Rg s (Src.eval t) :=
  closure_src _ h t

theorem singleValued_all (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), PreservesSrc (SingleValued D) φ)
    {s : Sg.Srt} (t : Term Sg s) : SingleValued D s (Src.eval t) :=
  closure_src _ h t

theorem total_all (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), PreservesSrc (Total D) φ)
    {s : Sg.Srt} (t : Term Sg s) : Total D s (Src.eval t) :=
  closure_src _ h t

end Instances

/-! ## The instance: FJlt -/

/-- The sorts: the judgments of the image.  Each carries the declarations
`P` before the point and the records `DR` of the constraints in scope; an
expression, its arguments, a step and a body a context; a record its
constraint; the required expressions of a `requires` its parameters and
the expressions; a declaration itself; a program its declarations. -/
inductive FSort (S : Atoms) where
  | expr : List (Decl S) → List (Constr S × TVar) → Ctx S → FSort S
  | args : List (Decl S) → List (Constr S × TVar) → Ctx S → FSort S
  | ent : List (Decl S) → List (Constr S × TVar) → Constr S → FSort S
  | ents : List (Decl S) → List (Constr S × TVar) → List (Constr S) → FSort S
  | reqs : List (Decl S) → List (Constr S × TVar) → List (Param S) → List (Req S) → FSort S
  | step : List (Decl S) → List (Constr S × TVar) → Ctx S → FSort S
  | body : List (Decl S) → List (Constr S × TVar) → Ctx S → FSort S
  | dcl : List (Decl S) → Decl S → FSort S
  | prog : List (Decl S) → FSort S

/-- The source's values at a sort: a value, the values of the arguments, and
nothing for records, declarations and programs, whose evaluation is a
statement about the standard. -/
def FSort.Val : FSort S → Type
  | .expr .. => Value S
  | .args .. => List (Value S)
  | .step .. => Value S
  | .body .. => Value S
  | _ => Unit

/-- The target's objects at a sort: a term, or a list of terms. -/
def FSort.Out : FSort S → Type
  | .args .. => List (Tm S)
  | .ents .. => List (Tm S)
  | .reqs .. => List (Tm S)
  | .prog .. => List (Tm S)
  | _ => Tm S

/-- The forms: the rules of the image, each with the pick it makes and the
side conditions it asks. -/
inductive FForm : FSort S → Type where
  | var {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} {τ : Ty S} (x : Name) :
      Γ.lookup x = some τ → FForm (.expr P DR Γ)
  | const {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (c : S.V) :
      FForm (.expr P DR Γ)
  | un {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (u : S.USym) :
      FForm (.expr P DR Γ)
  | bin {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (o : S.BSym) :
      FForm (.expr P DR Γ)
  | pbin {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (o : S.PSym) :
      FForm (.expr P DR Γ)
  | cond {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} : FForm (.expr P DR Γ)
  /-- T-Cast: from `τ'` to `τ`. -/
  | cast {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (τ' τ : Ty S) :
      Casts τ' τ → FForm (.expr P DR Γ)
  /-- T-Call: the function at place `i`. -/
  | call {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (f : Name)
      (ps : List (Param S)) (B : Body S) (τ : Ty S) (i : Nat) :
      P[i]? = some (.func none τ f ps B) → FForm (.expr P DR Γ)
  /-- T-Use: the template at place `i`, at `σ̄`. -/
  | use {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (αs : List Name)
      (Qs : List (Constr S)) (ps : List (Param S)) (B : Body S) (τ : Ty S) (f : Name)
      (σs : List (Ty S)) (i : Nat) :
      P[i]? = some (.func (some ⟨αs, Qs⟩) τ f ps B) → σs.length = αs.length →
      FForm (.expr P DR Γ)
  /-- T-Req: the required expression `j` of the record `tq`. -/
  | req {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (ps : List (Param S))
      (rs : List (Req S)) (r : Expr S) (τ : Ty S) (j : Nat) (tq : Tm S) :
      NTr P DR (.requires ps rs) tq → rs[j]? = some ⟨r, .sameAs, τ⟩ → FForm (.expr P DR Γ)
  /-- T-Conv: the required expression `j` of the record `tq`, converted. -/
  | conv {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (ps : List (Param S))
      (rs : List (Req S)) (r : Expr S) (τ : Ty S) (j : Nat) (tq : Tm S) :
      NTr P DR (.requires ps rs) tq → rs[j]? = some ⟨r, .convertibleTo, τ⟩ → FForm (.expr P DR Γ)
  /-- A call of an object of the struct at place `i`. -/
  | ocall {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
      (fs : List (Ty S × Name)) (τ : Ty S) (ps : List (Param S)) (B : Body S) (i : Nat) :
      P[i]? = some (.struct none O fs (some ⟨τ, ps, B⟩)) → FForm (.expr P DR Γ)
  /-- A call of an object of the struct template at place `i`, at `σ̄`. -/
  | ouse {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
      (σs : List (Ty S)) (αs : List Name) (Qs : List (Constr S)) (fs : List (Ty S × Name))
      (τ : Ty S) (ps : List (Param S)) (B : Body S) (i : Nat) :
      P[i]? = some (.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)) → σs.length = αs.length →
      FForm (.expr P DR Γ)
  | agg {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} : FForm (.expr P DR Γ)
  /-- A member: the field `y` of `O`, read at index `k`. -/
  | mem {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
      (fs : List (Ty S × Name)) (c : Option (CallOp S)) (y : Name) (τ : Ty S) (k : Nat) :
      Decl.struct none O fs c ∈ P → fieldTy fs y = some τ → fieldIdx fs y = some k →
      FForm (.expr P DR Γ)
  | memUse {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
      (σs : List (Ty S)) (h : Header S) (fs : List (Ty S × Name)) (c : Option (CallOp S))
      (y : Name) (τ : Ty S) (k : Nat) :
      Decl.struct (some h) O fs c ∈ P → σs.length = h.params.length → fieldTy fs y = some τ →
      fieldIdx fs y = some k → FForm (.expr P DR Γ)
  | anil {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} : FForm (.args P DR Γ)
  | acons {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} : FForm (.args P DR Γ)
  /-- The record of a constraint in scope. -/
  | named {P : List (Decl S)} {DR : List (Constr S × TVar)} {Q : Constr S} (t : Tm S) :
      NTr P DR Q t → FForm (.ent P DR Q)
  | concept {P : List (Decl S)} {DR : List (Constr S × TVar)} (C : Name) (σs : List (Ty S))
      (αs : List Name) (Qs : List (Constr S)) :
      Decl.concept αs C Qs ∈ P → σs.length = αs.length → FForm (.ent P DR (.concept C σs))
  | ereq {P : List (Decl S)} {DR : List (Constr S × TVar)} (ps : List (Param S))
      (rs : List (Req S)) : FForm (.ent P DR (.requires ps rs))
  | enil {P : List (Decl S)} {DR : List (Constr S × TVar)} : FForm (.ents P DR [])
  | econs {P : List (Decl S)} {DR : List (Constr S × TVar)} (Q : Constr S) (Qs : List (Constr S)) :
      FForm (.ents P DR (Q :: Qs))
  | rnil {P : List (Decl S)} {DR : List (Constr S × TVar)} {ps : List (Param S)} :
      FForm (.reqs P DR ps [])
  | rcons {P : List (Decl S)} {DR : List (Constr S × TVar)} {ps : List (Param S)} (r : Expr S)
      (τ : Ty S) (rs : List (Req S)) : FForm (.reqs P DR ps (⟨r, .sameAs, τ⟩ :: rs))
  /-- A required expression with `convertible_to<τ>`, typed at `τ'`. -/
  | rconv {P : List (Decl S)} {DR : List (Constr S × TVar)} {ps : List (Param S)} (r : Expr S)
      (τ' τ : Ty S) (rs : List (Req S)) :
      Converts τ' τ → FForm (.reqs P DR ps (⟨r, .convertibleTo, τ⟩ :: rs))
  | assign {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} : FForm (.step P DR Γ)
  | sIte {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} : FForm (.step P DR Γ)
  | decl {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (σ : Ty S) (x : Name) :
      FForm (.body P DR Γ)
  | ret {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} : FForm (.body P DR Γ)
  | branch {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} : FForm (.body P DR Γ)
  | loop {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} {τ : Ty S} (i n x : Name) :
      Γ.lookup n = some (.atom S.size) → Γ.lookup x = some τ → FForm (.body P DR Γ)
  | fn {P : List (Decl S)} (τ : Ty S) (f : Name) (ps : List (Param S)) (B : Body S) :
      FForm (.dcl P (.func none τ f ps B))
  | tmpl {P : List (Decl S)} (αs : List Name) (Qs : List (Constr S)) (τ : Ty S) (f : Name)
      (ps : List (Param S)) (B : Body S) : FForm (.dcl P (.func (some ⟨αs, Qs⟩) τ f ps B))
  | strct {P : List (Decl S)} (O : Name) (fs : List (Ty S × Name)) (τ : Ty S)
      (ps : List (Param S)) (B : Body S) : FForm (.dcl P (.struct none O fs (some ⟨τ, ps, B⟩)))
  | strctT {P : List (Decl S)} (αs : List Name) (Qs : List (Constr S)) (O : Name)
      (fs : List (Ty S × Name)) (τ : Ty S) (ps : List (Param S)) (B : Body S) :
      FForm (.dcl P (.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)))
  | dconcept {P : List (Decl S)} (αs : List Name) (C : Name) (Qs : List (Constr S)) :
      FForm (.dcl P (.concept αs C Qs))
  | struct0 {P : List (Decl S)} (h : Option (Header S)) (O : Name) (fs : List (Ty S × Name)) :
      FForm (.dcl P (.struct h O fs none))
  | pnil : FForm (.prog [])
  | psnoc (P : List (Decl S)) (d : Decl S) : FForm (.prog (P ++ [d]))

/-- The number of parts of a form. -/
def FForm.arity {s : FSort S} : FForm s → Nat
  | .var .. => 0
  | .const .. => 0
  | .un .. => 1
  | .bin .. => 2
  | .pbin .. => 2
  | .cond => 3
  | .cast .. => 1
  | .call .. => 1
  | .use .. => 2
  | .req .. => 1
  | .conv .. => 1
  | .ocall .. => 2
  | .ouse .. => 3
  | .agg => 1
  | .mem .. => 1
  | .memUse .. => 1
  | .anil => 0
  | .acons => 2
  | .named .. => 0
  | .concept .. => 1
  | .ereq .. => 1
  | .enil => 0
  | .econs .. => 2
  | .rnil => 0
  | .rcons .. => 2
  | .rconv .. => 2
  | .assign => 1
  | .sIte => 3
  | .decl .. => 2
  | .ret => 1
  | .branch => 3
  | .loop .. => 1
  | .fn .. => 1
  | .tmpl .. => 1
  | .strct .. => 1
  | .strctT .. => 1
  | .dconcept .. => 0
  | .struct0 .. => 0
  | .pnil => 0
  | .psnoc .. => 2

/-- Two things, at `0` and `1`. -/
def two {α : Type} (a b : α) : Fin 2 → α
  | ⟨0, _⟩ => a
  | _ => b

/-- Three things, at `0`, `1` and `2`. -/
def three {α : Type} (a b c : α) : Fin 3 → α
  | ⟨0, _⟩ => a
  | ⟨1, _⟩ => b
  | _ => c

theorem lt0 {n : Nat} : 0 < n + 1 := Nat.zero_lt_succ n
theorem lt1 {n : Nat} : 1 < n + 2 := by omega
theorem lt2 {n : Nat} : 2 < n + 3 := by omega

/-- The sort of each part, as the premises of the rule have them. -/
def FForm.part : {s : FSort S} → (φ : FForm s) → Fin φ.arity → FSort S
  | .expr P DR Γ, .un _, _ => .expr P DR Γ
  | .expr P DR Γ, .bin _, _ => .expr P DR Γ
  | .expr P DR Γ, .pbin _, _ => .expr P DR Γ
  | .expr P DR Γ, .cond, _ => .expr P DR Γ
  | .expr P DR Γ, .cast .., _ => .expr P DR Γ
  | .expr P DR Γ, .call .., _ => .args P DR Γ
  | .expr P DR Γ, .use αs Qs _ _ _ _ σs _ _ _, j =>
      two (.ents P DR (Qs.map (Constr.subst (TSubst.mk αs σs)))) (.args P DR Γ) j
  | .expr P DR Γ, .req .., _ => .args P DR Γ
  | .expr P DR Γ, .conv .., _ => .args P DR Γ
  | .expr P DR Γ, .ocall .., j => two (.expr P DR Γ) (.args P DR Γ) j
  | .expr P DR Γ, .ouse _ σs αs Qs _ _ _ _ _ _ _, j =>
      three (.expr P DR Γ) (.ents P DR (Qs.map (Constr.subst (TSubst.mk αs σs)))) (.args P DR Γ) j
  | .expr P DR Γ, .agg, _ => .args P DR Γ
  | .expr P DR Γ, .mem .., _ => .expr P DR Γ
  | .expr P DR Γ, .memUse .., _ => .expr P DR Γ
  | .args P DR Γ, .acons, j => two (.expr P DR Γ) (.args P DR Γ) j
  | .ent P DR _, .concept _ σs αs Qs _ _, _ => .ents P DR (Qs.map (Constr.subst (TSubst.mk αs σs)))
  | .ent P DR _, .ereq ps rs, _ => .reqs P DR ps rs
  | .ents P DR _, .econs Q Qs, j => two (.ent P DR Q) (.ents P DR Qs) j
  | .reqs P DR ps _, .rcons _ _ rs, j => two (.expr P DR (ctx ps)) (.reqs P DR ps rs) j
  | .reqs P DR ps _, .rconv _ _ _ rs _, j => two (.expr P DR (ctx ps)) (.reqs P DR ps rs) j
  | .step P DR Γ, .assign, _ => .expr P DR Γ
  | .step P DR Γ, .sIte, _ => .expr P DR Γ
  | .body P DR Γ, .decl σ x, j => two (.expr P DR Γ) (.body P DR ((x, σ) :: Γ)) j
  | .body P DR Γ, .ret, _ => .expr P DR Γ
  | .body P DR Γ, .branch, _ => .expr P DR Γ
  | .body P DR Γ, .loop i _ _ _ _, _ => .step P DR ((i, .atom S.size) :: Γ)
  | .dcl P _, .fn _ _ ps _, _ => .body P [] (ctx ps)
  | .dcl P _, .tmpl _ Qs _ _ ps _, _ => .body P (Qs.zip (qvars 0 Qs)) (ctx ps)
  | .dcl P _, .strct _ fs _ ps _, _ => .body P [] (ctx ps ++ fieldCtx fs)
  | .dcl P _, .strctT _ Qs _ fs _ ps _, _ => .body P (Qs.zip (qvars 0 Qs)) (ctx ps ++ fieldCtx fs)
  | .prog _, .psnoc P d, j => two (.prog P) (.dcl P d) j

/-- The signature of FJlt's forms. -/
def fsig (S : Atoms) : Sig where
  Srt := FSort S
  Form := FForm
  arity := FForm.arity
  part := FForm.part

/-! ### The standard's evaluation, form by form

An environment is the types `θ` of the instance being evaluated and the
values `η` of the variables.  Each rule is the dynamic rule of the form at
`θ`, with the evaluations of the parts in place of those of the
subexpressions, and at the pick the form makes; for a declaration, its body
at every argument (and every instance), for a program, each declaration. -/

abbrev FEnv (S : Atoms) := TSubst S × Env S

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

/-- The evaluation of a strict form with the operation `op`: the parts at the
form's environment, and the value `op` gives theirs. -/
def strict {n : Nat} (op : (Fin n → Value S) → Option (Value S))
    (ms : Fin n → FEnv S → Value S → Prop) : FEnv S → Value S → Prop :=
  fun E v => ∃ vs, (∀ j, ms j E (vs j)) ∧ op vs = some v

/-- A choice: the condition, then only the branch it selects. -/
def condRule (m₀ m₁ m₂ : FEnv S → Value S → Prop) : FEnv S → Value S → Prop :=
  fun E v => (m₀ E (.atom S.tt) ∧ m₁ E v) ∨ (m₀ E (.atom S.ff) ∧ m₂ E v)

/-- A member annotated `τ`: the component at the index that the declarations
give `y` in the struct `τ` names (E-Mem). -/
def memRule (Pf : List (Decl S)) (τ : Ty S) (y : Name) (m : FEnv S → Value S → Prop) :
    FEnv S → Value S → Prop :=
  fun E v => ∃ vs O h fs c k, m E (.tuple vs) ∧ (τ.subst E.1).head = some O ∧
    Decl.struct h O fs c ∈ Pf ∧ fieldIdx fs y = some k ∧ vs[k]? = some v

/-- A loop: the count at `n`, the start at `x`, and the step once for each
index below the count (E-Loop). -/
def loopRule (i n x : Name) (m : FEnv S → Value S → Prop) : FEnv S → Value S → Prop :=
  fun E v => ∃ (c : S.V) (w : Nat → Value S), E.2.lookup n = some (.atom c) ∧
    E.2.lookup x = some (w 0) ∧
    (∀ k, k < S.count c → m (E.1, (i, .atom (S.index k)) :: (x, w k) :: E.2) (w (k + 1))) ∧
    v = w (S.count c)

/-- The rule of each form, in the program `Pf`. -/
def FForm.rule (Pf : List (Decl S)) : {s : FSort S} → (φ : FForm s) →
    ((j : Fin φ.arity) → FEnv S → (φ.part j).Val → Prop) → FEnv S → s.Val → Prop
  | _, .var x _, _ => fun E v => E.2.lookup x = some v
  | _, .const c, _ => fun _ v => v = .atom c
  | _, .un u, ms => strict (unOp u) ms
  | _, .bin o, ms => strict (binOp o) ms
  | _, .pbin o, ms => strict (pbinOp o) ms
  | _, .cond, ms => condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)
  | _, .cast τ' τ _, ms => fun E v =>
      ∃ v₀, ms ⟨0, lt0⟩ E v₀ ∧ VTy Pf v₀ (τ'.subst E.1) ∧ v = v₀.conv (τ.subst E.1)
  | _, .call _ ps B _ _ _, ms => fun E v =>
      ∃ vs, ms ⟨0, lt0⟩ E vs ∧ VTys Pf vs (ps.map Param.ty) ∧ EBody Pf (bindParams ps vs) B v
  | _, .use αs Qs ps B _ _ σs _ _ _, ms => fun E v =>
      ms ⟨0, lt0⟩ E () ∧ ∃ vs, ms ⟨1, lt1⟩ E vs ∧
        VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))).map Param.ty) ∧
        (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) ∧
        EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) vs)
          (B.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))) v
  | _, .req ps _ r _ _ _ _ _, ms => fun E v =>
      ∃ vs, ms ⟨0, lt0⟩ E vs ∧ VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) ∧
        Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v
  | _, .conv ps _ r τ _ _ _ _, ms => fun E v =>
      ∃ vs, ms ⟨0, lt0⟩ E vs ∧ VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) ∧
        ∃ v₀, Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v₀ ∧
          v = v₀.conv (τ.subst E.1)
  | _, .ocall _ fs _ ps B _ _, ms => fun E v =>
      ∃ ws vs, ms ⟨0, lt0⟩ E (.tuple ws) ∧ ms ⟨1, lt1⟩ E vs ∧ VTys Pf ws (fs.map Prod.fst) ∧
        VTys Pf vs (ps.map Param.ty) ∧ EBody Pf (bindParams ps vs ++ bindFields fs ws) B v
  | _, .ouse _ σs αs Qs fs _ ps B _ _ _, ms => fun E v =>
      ∃ ws vs, ms ⟨0, lt0⟩ E (.tuple ws) ∧ ms ⟨1, lt1⟩ E () ∧ ms ⟨2, lt2⟩ E vs ∧
        VTys Pf ws ((fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst E.1))), f.2)).map
          Prod.fst) ∧
        VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))).map Param.ty) ∧
        (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) ∧
        EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst E.1))))) vs ++
            bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst E.1))), f.2)) ws)
          (B.subst (TSubst.mk αs (σs.map (Ty.subst E.1)))) v
  | _, .agg, ms => fun E v => ∃ vs, ms ⟨0, lt0⟩ E vs ∧ v = .tuple vs
  | _, .mem O _ _ y _ _ _ _ _, ms => memRule Pf (.str O) y (ms ⟨0, lt0⟩)
  | _, .memUse O σs _ _ _ y _ _ _ _ _ _, ms => memRule Pf (.app O σs) y (ms ⟨0, lt0⟩)
  | _, .anil, _ => fun _ vs => vs = []
  | _, .acons, ms => fun E vs => ∃ v vs', ms ⟨0, lt0⟩ E v ∧ ms ⟨1, lt1⟩ E vs' ∧ vs = v :: vs'
  | _, .named .., _ => fun _ _ => True
  | _, .concept .., ms => fun E _ => ms ⟨0, lt0⟩ E ()
  | _, .ereq .., ms => fun E _ => ms ⟨0, lt0⟩ E ()
  | _, .enil, _ => fun _ _ => True
  | _, .econs .., ms => fun E _ => ms ⟨0, lt0⟩ E () ∧ ms ⟨1, lt1⟩ E ()
  | _, .rnil, _ => fun _ _ => True
  | .reqs _ _ ps _, .rcons r _ _, ms => fun E _ =>
      (∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) → ∀ v,
        Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v →
        ms ⟨0, lt0⟩ (E.1, bindParams (ps.map (Param.subst E.1)) vs) v) ∧ ms ⟨1, lt1⟩ E ()
  | .reqs _ _ ps _, .rconv r τ' _ _ _, ms => fun E _ =>
      (∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) → ∀ v,
        Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.subst E.1) v →
        ms ⟨0, lt0⟩ (E.1, bindParams (ps.map (Param.subst E.1)) vs) v ∧
          VTy Pf v (τ'.subst E.1)) ∧ ms ⟨1, lt1⟩ E ()
  | _, .assign, ms => ms ⟨0, lt0⟩
  | _, .sIte, ms => condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)
  | _, .decl _ x, ms => fun E w => ∃ v, ms ⟨0, lt0⟩ E v ∧ ms ⟨1, lt1⟩ (E.1, (x, v) :: E.2) w
  | _, .ret, ms => ms ⟨0, lt0⟩
  | _, .branch, ms => condRule (ms ⟨0, lt0⟩) (ms ⟨1, lt1⟩) (ms ⟨2, lt2⟩)
  | _, .loop i n x _ _, ms => loopRule i n x (ms ⟨0, lt0⟩)
  | _, .fn _ _ ps B, ms => fun _ _ => ∀ vs, VTys Pf vs (ps.map Param.ty) → ∀ v,
      EBody Pf (bindParams ps vs) B v → ms ⟨0, lt0⟩ ([], bindParams ps vs) v
  | _, .tmpl αs Qs _ _ ps B, ms => fun _ _ => ∀ σs, σs.length = αs.length →
      (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs σs))) →
      ∀ vs, VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty) → ∀ v,
      EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs) (B.subst (TSubst.mk αs σs)) v →
      ms ⟨0, lt0⟩ (TSubst.mk αs σs, bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs) v
  | _, .strct _ fs _ ps B, ms => fun _ _ => ∀ ws vs, VTys Pf ws (fs.map Prod.fst) →
      VTys Pf vs (ps.map Param.ty) → ∀ v, EBody Pf (bindParams ps vs ++ bindFields fs ws) B v →
      ms ⟨0, lt0⟩ ([], bindParams ps vs ++ bindFields fs ws) v
  | _, .strctT αs Qs _ fs _ ps B, ms => fun _ _ => ∀ σs, σs.length = αs.length →
      (∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs σs))) →
      ∀ ws vs, VTys Pf ws ((fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)).map Prod.fst) →
      VTys Pf vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty) → ∀ v,
      EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
        (B.subst (TSubst.mk αs σs)) v →
      ms ⟨0, lt0⟩ (TSubst.mk αs σs, bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws) v
  | _, .dconcept .., _ => fun _ _ => True
  | _, .struct0 .., _ => fun _ _ => True
  | _, .pnil, _ => fun _ _ => True
  | _, .psnoc .., ms => fun E _ => ms ⟨0, lt0⟩ E () ∧ ms ⟨1, lt1⟩ E ()

/-- The standard's evaluation of FJlt's forms, in the program `Pf`. -/
def fsrc (Pf : List (Decl S)) : Source (fsig S) where
  Env := FEnv S
  Val := FSort.Val
  rule := FForm.rule Pf

/-! ### The clauses -/

/-- The clause of each form: what the rule of the image gives it, with holes
for the parts. -/
def FForm.cl : {s : FSort S} → (φ : FForm s) → ((j : Fin φ.arity) → (φ.part j).Out) → s.Out
  | _, .var x _, _ => .var (.loc x)
  | _, .const c, _ => .const c
  | _, .un u, ts => .un u (ts ⟨0, lt0⟩)
  | _, .bin o, ts => .bin o (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩)
  | _, .pbin o, ts => .pbin o (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩)
  | _, .cond, ts => .ite (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩) (ts ⟨2, lt2⟩)
  | _, .cast _ τ _, ts => convTm τ (ts ⟨0, lt0⟩)
  | _, .call _ _ _ _ i _, ts => .app (.var (.glob i)) (ts ⟨0, lt0⟩)
  | _, .use _ _ _ _ _ _ _ i _ _, ts => .app (.app (.tapp (.var (.glob i))) (ts ⟨0, lt0⟩)) (ts ⟨1, lt1⟩)
  | _, .req _ _ _ _ j tq _ _, ts => .app (.proj j tq) (ts ⟨0, lt0⟩)
  | _, .conv _ _ _ _ j tq _ _, ts => .app (.proj j tq) (ts ⟨0, lt0⟩)
  | _, .ocall _ fs _ _ _ i _, ts =>
      .app (.var (.glob i)) (List.append (α := Tm S) (ts ⟨1, lt1⟩) (projs fs.length (ts ⟨0, lt0⟩)))
  | _, .ouse _ _ _ _ fs _ _ _ i _ _, ts =>
      .app (.app (.tapp (.var (.glob i))) (ts ⟨1, lt1⟩))
        (List.append (α := Tm S) (ts ⟨2, lt2⟩) (projs fs.length (ts ⟨0, lt0⟩)))
  | _, .agg, ts => .tuple (ts ⟨0, lt0⟩)
  | _, .mem _ _ _ _ _ k _ _ _, ts => .proj k (ts ⟨0, lt0⟩)
  | _, .memUse _ _ _ _ _ _ _ k _ _ _ _, ts => .proj k (ts ⟨0, lt0⟩)
  | _, .anil, _ => []
  | _, .acons, ts => ts ⟨0, lt0⟩ :: ts ⟨1, lt1⟩
  | _, .named t _, _ => t
  | _, .concept .., ts => .tuple (ts ⟨0, lt0⟩)
  | _, .ereq ps _, ts => .tuple ((ts ⟨0, lt0⟩).map (.lam (locs ps)))
  | _, .enil, _ => []
  | _, .econs .., ts => ts ⟨0, lt0⟩ :: ts ⟨1, lt1⟩
  | _, .rnil, _ => []
  | _, .rcons .., ts => ts ⟨0, lt0⟩ :: ts ⟨1, lt1⟩
  | _, .rconv _ _ τ _ _, ts => convTm τ (ts ⟨0, lt0⟩) :: ts ⟨1, lt1⟩
  | _, .assign, ts => ts ⟨0, lt0⟩
  | _, .sIte, ts => .ite (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩) (ts ⟨2, lt2⟩)
  | _, .decl _ x, ts => .app (.lam [.loc x] (ts ⟨1, lt1⟩)) [ts ⟨0, lt0⟩]
  | _, .ret, ts => ts ⟨0, lt0⟩
  | _, .branch, ts => .ite (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩) (ts ⟨2, lt2⟩)
  | _, .loop i n x _ _, ts => .iter (.var (.loc n)) (.var (.loc x)) (.lam [.loc i, .loc x] (ts ⟨0, lt0⟩))
  | _, .fn _ _ ps _, ts => .lam (locs ps) (ts ⟨0, lt0⟩)
  | _, .tmpl _ Qs _ _ ps _, ts => .tlam (.lam (qvars 0 Qs) (.lam (locs ps) (ts ⟨0, lt0⟩)))
  | _, .strct _ fs _ ps _, ts => .lam (locs ps ++ flocs fs) (ts ⟨0, lt0⟩)
  | _, .strctT _ Qs _ fs _ ps _, ts => .tlam (.lam (qvars 0 Qs) (.lam (locs ps ++ flocs fs) (ts ⟨0, lt0⟩)))
  | _, .dconcept .., _ => .tuple []
  | _, .struct0 .., _ => .tuple []
  | _, .pnil, _ => []
  | _, .psnoc .., ts => List.append (α := Tm S) (ts ⟨0, lt0⟩) [ts ⟨1, lt1⟩]

/-- FJlt's clauses. -/
def fcl (S : Atoms) : Clauses (fsig S) where
  Out := FSort.Out
  cl := FForm.cl

/-! ### The reading -/

/-- What a target environment holds at a point with the declarations `P`
before it and the records `DR` in scope, at the types `θ`: the declarations
are the program's (`Hyp`), the records are no variables of the source, they
implement their constraints at `θ` (`RA`), and the definitions before the
point implement them (`GA`). -/
structure At (T : Target S) (Pf P : List (Decl S)) (DR : List (Constr S × TVar)) (θ : TSubst S)
    (ρ : TEnv S) : Prop where
  hyp : Hyp Pf P
  dk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x
  ra : RA T Pf θ ρ DR
  ga : GA T Pf P ρ

/-- The environments that the reading relates: with a context, also the
variables (`VA`). -/
def fenv (T : Target S) (Pf : List (Decl S)) : FSort S → FEnv S → TEnv S → Prop
  | .expr P DR Γ, E, ρ => At T Pf P DR E.1 ρ ∧ VA ρ E.2 Γ
  | .args P DR Γ, E, ρ => At T Pf P DR E.1 ρ ∧ VA ρ E.2 Γ
  | .ent P DR _, E, ρ => At T Pf P DR E.1 ρ
  | .ents P DR _, E, ρ => At T Pf P DR E.1 ρ
  | .reqs P DR _ _, E, ρ => At T Pf P DR E.1 ρ
  | .step P DR Γ, E, ρ => At T Pf P DR E.1 ρ ∧ VA ρ E.2 Γ
  | .body P DR Γ, E, ρ => At T Pf P DR E.1 ρ ∧ VA ρ E.2 Γ
  | .dcl P _, _, ρ => Hyp Pf P ∧ GA T Pf P ρ
  | .prog P, _, _ => Hyp Pf P

/-- What a target object stands for: a value, through its image; the values
of the arguments; for a record, the implementation of its constraint at `θ`
(`RImpl`); for the required expressions, that each, applied, gives the value
of the expression; for a declaration, the implementation of it (`DImpl`); for
a program, the implementations of all its declarations (`GA`). -/
def fout (T : Target S) (Pf : List (Decl S)) : (s : FSort S) → FEnv S → TEnv S → s.Out → s.Val → Prop
  | .expr .., _, ρ, t, v => T.ev ρ t (vimg v)
  | .args .., _, ρ, As, vs => EvL T.ev ρ As (vs.map vimg)
  | .ent _ _ Q, E, ρ, t, _ => ∃ d, T.ev ρ t d ∧ RImpl T Pf (Q.subst E.1) d
  | .ents _ _ Qs, E, ρ, ts, _ => ∃ ds, EvL T.ev ρ ts ds ∧ RImplL T Pf (Qs.map (Constr.subst E.1)) ds
  | .reqs _ _ ps rs, E, ρ, Fs, _ => List.length (α := Tm S) Fs = rs.length ∧
      ∀ (j : Nat) (r : Req S) (F : Tm S), rs[j]? = some r → (@id (List (Tm S)) Fs)[j]? = some F →
      ∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) →
      ∀ v, Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r.expr.subst E.1) v →
      T.ev ((locs ps).zip (vs.map vimg) ++ ρ) F (vimg ((r.subst E.1).out v))
  | .step .., _, ρ, t, v => T.ev ρ t (vimg v)
  | .body .., _, ρ, t, v => T.ev ρ t (vimg v)
  | .dcl _ d, _, ρ, td, _ => DImpl T Pf d (gval ρ td) ∧ ∀ G, T.ev G td (gval G td)
  | .prog P, _, _, tds, _ => List.length (α := Tm S) tds = P.length ∧ GA T Pf P (genv tds) ∧
      ∀ td ∈ @id (List (Tm S)) tds, ∀ G, T.ev G td (gval G td)

/-- The reading of FJlt by the target `T`, in the program `Pf`. -/
def frd (T : Target S) (Pf : List (Decl S)) : Reading (fsrc Pf) (fcl S) S where
  env := fenv T Pf
  out := fout T Pf

/-! ### Each clause is adequate -/

section Adequacy
variable (T : Target S)

/-- **Definition Adequate, at values**, for a strict form. -/
def AdequateOp {n : Nat} (op : (Fin n → Value S) → Option (Value S)) (cl : (Fin n → Tm S) → Tm S) :
    Prop :=
  ∀ vs v, op vs = some v → ∀ (ρ : TEnv S) (ts : Fin n → Tm S),
    (∀ j, T.ev ρ (ts j) (vimg (vs j))) → T.ev ρ (cl ts) (vimg v)

theorem un_adequate (u : S.USym) : AdequateOp T (unOp u) (fun ts => .un u (ts 0)) := by
  intro vs v hop ρ ts hts
  have h0 := hts 0
  cases h : vs 0 with
  | atom a =>
    simp only [unOp, h, Option.some.injEq] at hop
    subst hop
    rw [h] at h0
    exact T.un h0
  | tuple _ => simp [unOp, h] at hop

theorem bin_adequate (o : S.BSym) : AdequateOp T (binOp o) (fun ts => .bin o (ts 0) (ts 1)) := by
  intro vs v hop ρ ts hts
  have h0 := hts 0
  have h1 := hts 1
  cases ha : vs 0 <;> cases hb : vs 1 <;>
    simp only [binOp, ha, hb, Option.some.injEq, reduceCtorEq] at hop
  subst hop
  rw [ha] at h0
  rw [hb] at h1
  exact T.bin h0 h1

theorem pbin_adequate (o : S.PSym) : AdequateOp T (pbinOp o) (fun ts => .pbin o (ts 0) (ts 1)) := by
  intro vs v hop ρ ts hts
  have h0 := hts 0
  have h1 := hts 1
  cases ha : vs 0 <;> cases hb : vs 1 <;> simp only [pbinOp, ha, hb, reduceCtorEq] at hop
  obtain ⟨c, hc, rfl⟩ := Option.map_eq_some_iff.1 hop
  rw [ha] at h0
  rw [hb] at h1
  exact T.pbin h0 h1 hc

variable {Pf : List (Decl S)}

/-- The invariant under a binder of local variables. -/
theorem At.zip {P : List (Decl S)} {DR : List (Constr S × TVar)} {θ : TSubst S} {ρ : TEnv S}
    (h : At T Pf P DR θ ρ) (ns : List Name) (ws : List (TVal S)) :
    At T Pf P DR θ ((ns.map TVar.loc).zip ws ++ ρ) :=
  ⟨h.hyp, h.dk, ra_zip h.dk h.ra ns ws, ga_zip h.ga _ (locs_glob ns) ws⟩

theorem va_cons' {ρ : TEnv S} {η : Env S} {Γ : Ctx S} {x : Name} {σ : Ty S} {v : Value S}
    (h : VA ρ η Γ) : VA ((.loc x, vimg v) :: ρ) ((x, v) :: η) ((x, σ) :: Γ) := by
  refine va_cons (fun y τ' hy hl => ?_) h
  have hyx : (y == x) = false := by simpa using hy
  simpa [List.lookup, hyx] using hl

theorem hyp_prefix {P : List (Decl S)} {d : Decl S} (H : Hyp Pf (P ++ [d])) : Hyp Pf P :=
  ⟨fun e h => H.sub e (List.mem_append_left _ h), H.uniq, H.coh, H.wf,
    fun e h => H.total e (List.mem_append_left _ h)⟩

/-- The record of a `requires` implements it, given the agreement of its
required expressions. -/
theorem ereq_impl {θ : TSubst S} {ρ : TEnv S} {ps : List (Param S)} {rs : List (Req S)}
    (Fs : List (Tm S)) (hlen : Fs.length = rs.length)
    (hall : ∀ (j : Nat) (r : Req S) (F : Tm S), rs[j]? = some r → Fs[j]? = some F →
      ∀ vs, VTys Pf vs ((ps.map (Param.subst θ)).map Param.ty) →
      ∀ v, Eval Pf (bindParams (ps.map (Param.subst θ)) vs) (r.expr.subst θ) v →
      T.ev ((locs ps).zip (vs.map vimg) ++ ρ) F (vimg ((r.subst θ).out v))) :
    RImpl T Pf ((Constr.requires ps rs).subst θ) (.tuple (Fs.map (TVal.clo ρ (locs ps)))) := by
  simp only [Constr.subst]
  refine .requires (by simp [hlen]) (fun j r f hj hf vs hvs v hv => ?_)
  rw [List.getElem?_map] at hj hf
  obtain ⟨r0, hr0, rfl⟩ := Option.map_eq_some_iff.1 hj
  obtain ⟨F, hF, rfl⟩ := Option.map_eq_some_iff.1 hf
  refine ⟨_, locs ps, F, rfl, ?_, hall j r0 F hr0 hF vs hvs v hv⟩
  have := hvs.length
  simp only [List.length_map] at this
  simp [locs, this]

/-- The required expressions of a list, from the first and the rest. -/
theorem rcons_out {P : List (Decl S)} {DR : List (Constr S × TVar)} {E : FEnv S} {ρ : TEnv S}
    {ps : List (Param S)} {r0 : Req S} {rs : List (Req S)}
    (F0 : Tm S) (Fs : List (Tm S))
    (h0 : ∀ vs, VTys Pf vs ((ps.map (Param.subst E.1)).map Param.ty) →
      ∀ v, Eval Pf (bindParams (ps.map (Param.subst E.1)) vs) (r0.expr.subst E.1) v →
      T.ev ((locs ps).zip (vs.map vimg) ++ ρ) F0 (vimg ((r0.subst E.1).out v)))
    (hrest : fout T Pf (.reqs P DR ps rs) E ρ Fs ()) :
    fout T Pf (.reqs P DR ps (r0 :: rs)) E ρ (F0 :: Fs) () := by
  obtain ⟨hlen, hrest⟩ := hrest
  refine ⟨by simp only [List.length_cons]; exact congrArg (· + 1) hlen,
    fun j r' F hj hF vs hvs v hv => ?_⟩
  cases j with
  | zero =>
    simp only [id, List.getElem?_cons_zero, Option.some.injEq] at hj hF
    subst hj hF
    exact h0 vs hvs v hv
  | succ j =>
    exact hrest j r' F (by simpa using hj) (by simpa using hF) vs hvs v hv

/-- The implementations of a program's declarations, from those of the
prefix and the last. -/
theorem psnoc_out {P : List (Decl S)} {d : Decl S} {E : FEnv S} {ρ : TEnv S}
    (tds : List (Tm S)) (td : Tm S) (hl : tds.length = P.length) (hGA : GA T Pf P (genv tds))
    (hvals : ∀ td ∈ tds, ∀ G, T.ev G td (gval G td)) (hD : DImpl T Pf d (gval (genv tds) td))
    (hev : ∀ G, T.ev G td (gval G td)) :
    fout T Pf (.prog (P ++ [d])) E ρ (tds ++ [td]) () := by
  refine ⟨by simp [hl], ?_, ?_⟩
  · intro i e hi
    show ∃ g, (genv (tds ++ [td])).lookup (.glob i) = some g ∧ _
    unfold genv
    rw [genvAux_snoc, Nat.zero_add]
    rcases Nat.lt_or_ge i P.length with h' | h'
    · rw [List.getElem?_append_left h'] at hi
      obtain ⟨g, hg, hDg⟩ := hGA i e hi
      refine ⟨g, ?_, hDg⟩
      rw [tlookup_cons_ne _ _ (fun e' => by injection e'; omega)]
      exact hg
    · rcases Nat.eq_or_lt_of_le h' with h'' | h''
      · subst h''
        rw [List.getElem?_append_right (Nat.le_refl _)] at hi
        simp at hi
        subst hi
        rw [hl]
        exact ⟨_, tlookup_cons_eq _ _ _, hD⟩
      · rw [List.getElem?_eq_none (by simp; omega)] at hi
        cases hi
  · intro td' h' G
    rcases List.mem_append.1 h' with h' | h'
    · exact hvals td' h' G
    · simp at h'; subst h'; exact hev G

/-- **Each clause of FJlt is adequate.** -/
theorem fjlt_adequate : ∀ {s : FSort S} (φ : FForm s), Adequate (frd T Pf) (Sg := fsig S) φ := by
  intro s φ
  cases φ with
  | var x hl =>
    intro _ _ _ E ρ hr v hv
    exact T.var (hr.2 _ _ _ hl hv)
  | const c =>
    intro _ _ _ E ρ _ v hv
    subst hv
    exact T.const
  | un u =>
    intro ms ts hag E ρ hr v ⟨vs, hvs, hop⟩
    exact un_adequate T u vs v hop ρ ts (fun j => hag j E ρ hr (vs j) (hvs j))
  | bin o =>
    intro ms ts hag E ρ hr v ⟨vs, hvs, hop⟩
    exact bin_adequate T o vs v hop ρ ts (fun j => hag j E ρ hr (vs j) (hvs j))
  | pbin o =>
    intro ms ts hag E ρ hr v ⟨vs, hvs, hop⟩
    exact pbin_adequate T o vs v hop ρ ts (fun j => hag j E ρ hr (vs j) (hvs j))
  | cast τ' τ hc =>
    intro ms ts hag E ρ hr v ⟨v₀, h0, hvt, hv⟩
    subst hv
    exact convTm_ev (T := T) hc hvt (hag ⟨0, lt0⟩ E ρ hr v₀ h0)
  | cond =>
    intro ms ts hag E ρ hr v hv
    rcases hv with ⟨e0, e1⟩ | ⟨e0, e2⟩
    · exact T.if_true (hag ⟨0, lt0⟩ E ρ hr _ e0) (hag ⟨1, lt1⟩ E ρ hr _ e1)
    · exact T.if_false (hag ⟨0, lt0⟩ E ρ hr _ e0) (hag ⟨2, lt2⟩ E ρ hr _ e2)
  | call f ps B τ i hi =>
    intro ms ts hag E ρ hr v ⟨vs, hargs, hvs, hb⟩
    have hA : EvL T.ev ρ (ts ⟨0, lt0⟩) (vs.map vimg) := hag ⟨0, lt0⟩ E ρ hr vs hargs
    obtain ⟨g, hgl, hD⟩ := hr.1.ga i _ hi
    obtain ⟨ρ', xs, b, rfl, hl, hb'⟩ := hD vs hvs _ hb
    exact T.app (T.var hgl) hA hl hb'
  | use αs Qs ps B τ f σs i hi hlen =>
    rename_i P DR Γ
    intro ms ts hag E ρ hr v ⟨hrec, vs, hargs, hvs, hsem, hb⟩
    have H := hr.1.hyp
    have hm := List.mem_of_getElem? hi
    obtain ⟨_, hQw, _, _⟩ := wf_template H.wf (H.sub _ hm)
    obtain ⟨ds, hds, hRI⟩ := hag ⟨0, lt0⟩ E ρ hr.1 () hrec
    have hA : EvL T.ev ρ (ts ⟨1, lt1⟩) (vs.map vimg) := hag ⟨1, lt1⟩ E ρ hr vs hargs
    rw [constrs_comp E.1 hlen hQw] at hRI
    have hlen' : (σs.map (Ty.subst E.1)).length = αs.length := by simpa using hlen
    obtain ⟨g, hgl, hD⟩ := hr.1.ga i _ hi
    obtain ⟨g₁, g₂, ⟨ρ₁, b₁, rfl, hb₁⟩, ⟨ρ₂, xs₂, b₂, rfl, hl₂, hb₂⟩, ⟨ρ₃, xs₃, b₃, rfl, hl₃, hb₃⟩⟩ :=
      hD (σs.map (Ty.subst E.1)) hlen' hsem ds hRI vs hvs _ hb
    exact T.app (T.app (T.tapp (T.var hgl) hb₁) hds hl₂ hb₂) hA hl₃ hb₃
  | req ps rs r τ j tq hN hj =>
    intro ms ts hag E ρ hr v ⟨vs, hargs, hvs, hv⟩
    have hA : EvL T.ev ρ (ts ⟨0, lt0⟩) (vs.map vimg) := hag ⟨0, lt0⟩ E ρ hr vs hargs
    obtain ⟨d, hd, hRd⟩ := agr_n T hr.1.hyp hr.1.ra hN
    simp only [Constr.subst] at hRd
    cases hRd with
    | requires hfl hf =>
      rename_i fs
      have hj' : (rs.map (Req.subst E.1))[j]? = some ((⟨r, .sameAs, τ⟩ : Req S).subst E.1) := by
        simp [List.getElem?_map, hj]
      have hjl : j < fs.length := by
        rw [hfl, List.length_map]
        rcases Nat.lt_or_ge j rs.length with h' | h'
        · exact h'
        · rw [List.getElem?_eq_none h'] at hj; cases hj
      obtain ⟨f, hfj⟩ : ∃ f, fs[j]? = some f := ⟨_, List.getElem?_eq_getElem hjl⟩
      obtain ⟨ρ', xs, b, rfl, hl, hb⟩ := hf j _ f hj' hfj vs hvs v hv
      exact T.app (T.proj hd hfj) hA hl hb
  | conv ps rs r τ j tq hN hj =>
    intro ms ts hag E ρ hr v ⟨vs, hargs, hvs, v₀, hv₀, hv⟩
    subst hv
    have hA : EvL T.ev ρ (ts ⟨0, lt0⟩) (vs.map vimg) := hag ⟨0, lt0⟩ E ρ hr vs hargs
    obtain ⟨d, hd, hRd⟩ := agr_n T hr.1.hyp hr.1.ra hN
    simp only [Constr.subst] at hRd
    cases hRd with
    | requires hfl hf =>
      rename_i fs
      have hj' : (rs.map (Req.subst E.1))[j]? =
          some ((⟨r, .convertibleTo, τ⟩ : Req S).subst E.1) := by
        simp [List.getElem?_map, hj]
      have hjl : j < fs.length := by
        rw [hfl, List.length_map]
        rcases Nat.lt_or_ge j rs.length with h' | h'
        · exact h'
        · rw [List.getElem?_eq_none h'] at hj; cases hj
      obtain ⟨f, hfj⟩ : ∃ f, fs[j]? = some f := ⟨_, List.getElem?_eq_getElem hjl⟩
      obtain ⟨ρ', xs, b, rfl, hl, hb⟩ := hf j _ f hj' hfj vs hvs v₀ hv₀
      exact T.app (T.proj hd hfj) hA hl hb
  | ocall O fs τ ps B i hi =>
    intro ms ts hag E ρ hr v ⟨ws, vs, h0, hargs, hws, hvs, hb⟩
    have ht0 : T.ev ρ (ts ⟨0, lt0⟩) (vimg (.tuple ws)) := hag ⟨0, lt0⟩ E ρ hr _ h0
    have hA : EvL T.ev ρ (ts ⟨1, lt1⟩) (vs.map vimg) := hag ⟨1, lt1⟩ E ρ hr vs hargs
    obtain ⟨g, hgl, hD⟩ := hr.1.ga i _ hi
    obtain ⟨ρ', xs, b, rfl, hl, hb'⟩ := hD ws vs hws hvs _ hb
    rw [vimg_tuple] at ht0
    have hpr := evl_projs ht0
    have hfl : (ws.map vimg).length = fs.length := by simpa using hws.length
    rw [hfl] at hpr
    exact T.app (T.var hgl) (evl_append hA hpr) hl hb'
  | ouse O σs αs Qs fs τ ps B i hi hlen =>
    intro ms ts hag E ρ hr v ⟨ws, vs, h0, hrec, hargs, hws, hvs, hsem, hb⟩
    have H := hr.1.hyp
    have hm := List.mem_of_getElem? hi
    obtain ⟨_, hQw, _, _⟩ := wf_struct_t H.wf (H.sub _ hm)
    have ht0 : T.ev ρ (ts ⟨0, lt0⟩) (vimg (.tuple ws)) := hag ⟨0, lt0⟩ E ρ hr _ h0
    obtain ⟨ds, hds, hRI⟩ := hag ⟨1, lt1⟩ E ρ hr.1 () hrec
    have hA : EvL T.ev ρ (ts ⟨2, lt2⟩) (vs.map vimg) := hag ⟨2, lt2⟩ E ρ hr vs hargs
    rw [constrs_comp E.1 hlen hQw] at hRI
    have hlen' : (σs.map (Ty.subst E.1)).length = αs.length := by simpa using hlen
    obtain ⟨g, hgl, hD⟩ := hr.1.ga i _ hi
    obtain ⟨g₁, g₂, ⟨ρ₁, b₁, rfl, hb₁⟩, ⟨ρ₂, xs₂, b₂, rfl, hl₂, hb₂⟩, ⟨ρ₃, xs₃, b₃, rfl, hl₃, hb₃⟩⟩ :=
      hD (σs.map (Ty.subst E.1)) hlen' hsem ds hRI _ vs hws hvs _ hb
    rw [vimg_tuple] at ht0
    have hpr := evl_projs ht0
    have hfl : (ws.map vimg).length = fs.length := by simpa using hws.length
    rw [hfl] at hpr
    exact T.app (T.app (T.tapp (T.var hgl) hb₁) hds hl₂ hb₂) (evl_append hA hpr) hl₃ hb₃
  | agg =>
    intro ms ts hag E ρ hr v ⟨vs, hargs, hv⟩
    subst hv
    have e : vimg (Value.tuple vs) = TVal.tuple (List.map vimg vs) := vimg_tuple vs
    show T.ev ρ (.tuple _) (vimg (.tuple vs))
    rw [e]
    exact T.tuple (hag ⟨0, lt0⟩ E ρ hr vs hargs)
  | mem O fs c y τ k hm hf hk =>
    intro ms ts hag E ρ hr v ⟨vs, O', h', fs', c', k', e0, hO, hm', hk', hw⟩
    simp only [Ty.subst, Ty.head, Option.some.injEq] at hO
    subst hO
    obtain ⟨_, rfl, _⟩ := hr.1.hyp.uniq.struct hm' (hr.1.hyp.sub _ hm)
    rw [hk] at hk'
    cases hk'
    have ht : T.ev ρ (ts ⟨0, lt0⟩) (vimg (.tuple vs)) := hag ⟨0, lt0⟩ E ρ hr _ e0
    rw [vimg_tuple] at ht
    exact T.proj ht (by rw [List.getElem?_map, hw]; rfl)
  | memUse O σs h fs c y τ k hm hl hf hk =>
    intro ms ts hag E ρ hr v ⟨vs, O', h', fs', c', k', e0, hO, hm', hk', hw⟩
    simp only [Ty.subst, Ty.head, Option.some.injEq] at hO
    subst hO
    obtain ⟨_, rfl, _⟩ := hr.1.hyp.uniq.struct hm' (hr.1.hyp.sub _ hm)
    rw [hk] at hk'
    cases hk'
    have ht : T.ev ρ (ts ⟨0, lt0⟩) (vimg (.tuple vs)) := hag ⟨0, lt0⟩ E ρ hr _ e0
    rw [vimg_tuple] at ht
    exact T.proj ht (by rw [List.getElem?_map, hw]; rfl)
  | anil =>
    intro _ _ _ E ρ _ vs hv
    subst hv
    exact .nil
  | acons =>
    intro ms ts hag E ρ hr vs ⟨v, vs', h0, h1, hv⟩
    subst hv
    exact .cons (hag ⟨0, lt0⟩ E ρ hr v h0) (hag ⟨1, lt1⟩ E ρ hr vs' h1)
  | named t hN =>
    intro _ _ _ E ρ hr _ _
    exact agr_n T hr.hyp hr.ra hN
  | concept C σs αs Qs hc hl =>
    intro ms ts hag E ρ hr _ h0
    obtain ⟨_, hQw⟩ := wf_concept hr.hyp.wf (hr.hyp.sub _ hc)
    obtain ⟨ds, hds, hRI⟩ := hag ⟨0, lt0⟩ E ρ hr () h0
    rw [constrs_comp E.1 hl hQw] at hRI
    refine ⟨_, T.tuple hds, ?_⟩
    simp only [Constr.subst, Ty.substL_eq]
    exact .concept (hr.hyp.sub _ hc) (by simpa using hl) hRI
  | ereq ps rs =>
    intro ms ts hag E ρ hr _ h0
    obtain ⟨hlen, hall⟩ := hag ⟨0, lt0⟩ E ρ hr () h0
    exact ⟨_, T.tuple (evl_lams (locs ps) _), ereq_impl T (ts ⟨0, lt0⟩) hlen hall⟩
  | enil =>
    intro _ _ _ E ρ _ _ _
    exact ⟨[], .nil, .nil⟩
  | econs Q Qs =>
    intro ms ts hag E ρ hr _ ⟨h0, h1⟩
    obtain ⟨d, hd, hRd⟩ := hag ⟨0, lt0⟩ E ρ hr () h0
    obtain ⟨ds, hds, hRds⟩ := hag ⟨1, lt1⟩ E ρ hr () h1
    exact ⟨d :: ds, .cons hd hds, .cons hRd hRds⟩
  | rnil =>
    intro _ _ _ E ρ _ _ _
    exact ⟨rfl, fun _ _ _ hj => by simp at hj⟩
  | rcons r τ rs =>
    rename_i P DR ps
    intro ms ts hag E ρ hr _ ⟨hall, h1⟩
    refine rcons_out T (P := P) (DR := DR) (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩) (fun vs hvs v hv => ?_) (hag ⟨1, lt1⟩ E ρ hr () h1)
    have hV : VA ((locs ps).zip (vs.map vimg) ++ ρ) (bindParams (ps.map (Param.subst E.1)) vs)
        (ctx ps) := by
      unfold bindParams
      rw [names_subst]
      exact va_zip (ps.map Param.name) vs ρ (ctx ps)
    exact hag ⟨0, lt0⟩ (E.1, bindParams (ps.map (Param.subst E.1)) vs) _
      ⟨hr.zip T (ps.map Param.name) _, hV⟩ v (hall vs hvs v hv)
  | rconv r τ' τ rs hc =>
    rename_i P DR ps
    intro ms ts hag E ρ hr _ ⟨hall, h1⟩
    refine rcons_out T (P := P) (DR := DR) (r0 := ⟨r, .convertibleTo, τ⟩) (convTm τ (ts ⟨0, lt0⟩))
      (ts ⟨1, lt1⟩) (fun vs hvs v hv => ?_) (hag ⟨1, lt1⟩ E ρ hr () h1)
    have hV : VA ((locs ps).zip (vs.map vimg) ++ ρ) (bindParams (ps.map (Param.subst E.1)) vs)
        (ctx ps) := by
      unfold bindParams
      rw [names_subst]
      exact va_zip (ps.map Param.name) vs ρ (ctx ps)
    obtain ⟨h0, hvt⟩ := hall vs hvs v hv
    exact convTm_ev (T := T) hc.casts hvt (hag ⟨0, lt0⟩ (E.1, bindParams (ps.map (Param.subst E.1)) vs) _
      ⟨hr.zip T (ps.map Param.name) _, hV⟩ v h0)
  | assign =>
    intro ms ts hag E ρ hr v hv
    exact hag ⟨0, lt0⟩ E ρ hr v hv
  | sIte =>
    intro ms ts hag E ρ hr v hv
    rcases hv with ⟨e0, e1⟩ | ⟨e0, e2⟩
    · exact T.if_true (hag ⟨0, lt0⟩ E ρ hr _ e0) (hag ⟨1, lt1⟩ E ρ hr _ e1)
    · exact T.if_false (hag ⟨0, lt0⟩ E ρ hr _ e0) (hag ⟨2, lt2⟩ E ρ hr _ e2)
  | decl σ x =>
    intro ms ts hag E ρ hr w ⟨v, h0, h1⟩
    have hte := hag ⟨0, lt0⟩ E ρ hr v h0
    exact T.app T.lam (.cons hte .nil) rfl
      (hag ⟨1, lt1⟩ (E.1, (x, v) :: E.2) ((.loc x, vimg v) :: ρ)
        ⟨hr.1.zip T [x] [vimg v], va_cons' hr.2⟩ w h1)
  | ret =>
    intro ms ts hag E ρ hr v hv
    exact hag ⟨0, lt0⟩ E ρ hr v hv
  | branch =>
    intro ms ts hag E ρ hr v hv
    rcases hv with ⟨e0, e1⟩ | ⟨e0, e2⟩
    · exact T.if_true (hag ⟨0, lt0⟩ E ρ hr _ e0) (hag ⟨1, lt1⟩ E ρ hr _ e1)
    · exact T.if_false (hag ⟨0, lt0⟩ E ρ hr _ e0) (hag ⟨2, lt2⟩ E ρ hr _ e2)
  | loop i n x hn hx =>
    rename_i P DR Γ τ
    intro ms ts hag E ρ hr v ⟨c, w, hn', hx', hs', hv'⟩
    have hcn : ρ.lookup (.loc n) = some (.const c) := hr.2 _ _ _ hn hn'
    have hcx : ρ.lookup (.loc x) = some (vimg (w 0)) := hr.2 _ _ _ hx hx'
    subst hv'
    refine T.iter (ws := fun k => vimg (w k)) (T.var hcn) (T.var hcx) T.lam rfl
      (fun k hk => ?_) rfl
    have hV1 : VA ((.loc x, vimg (w k)) :: ρ) ((x, w k) :: E.2) Γ :=
      va_cons (fun _ _ _ h => h) hr.2
    have hV2 : VA ((.loc i, vimg (.atom (S.index k))) :: (.loc x, vimg (w k)) :: ρ)
        ((i, .atom (S.index k)) :: (x, w k) :: E.2) ((i, .atom S.size) :: Γ) := va_cons' hV1
    exact hag ⟨0, lt0⟩ (E.1, (i, .atom (S.index k)) :: (x, w k) :: E.2) _
      ⟨hr.1.zip T [i, x] [vimg (.atom (S.index k)), vimg (w k)], hV2⟩ _
      (hs' k hk)
  | fn τ f ps B =>
    intro ms ts hag E ρ hr _ h0
    refine ⟨fun vs hvs v hb => ?_, fun G => T.lam⟩
    refine ⟨ρ, locs ps, _, rfl, by simp [locs, hvs.length], ?_⟩
    have hAt : At T Pf _ [] [] ((locs ps).zip (vs.map vimg) ++ ρ) :=
      ⟨hr.1, (fun _ _ h => nomatch h), (fun _ _ h => nomatch h), ga_zip hr.2 _ (locs_glob _) _⟩
    exact hag ⟨0, lt0⟩ ([], bindParams ps vs) _ ⟨hAt, va_zip _ _ ρ _⟩ v (h0 vs hvs v hb)
  | tmpl αs Qs τ f ps B =>
    intro ms ts hag E ρ hr _ h0
    refine ⟨fun σs hl hsem ds hds vs hvs v hb => ?_, fun G => T.tlam⟩
    have hdl : (qvars 0 Qs).length = ds.length := by
      rw [qvars_length, hds.length, List.length_map]
    refine ⟨_, _, ⟨ρ, _, rfl, T.lam⟩, ⟨ρ, qvars 0 Qs, _, rfl, hdl, T.lam⟩,
      ⟨_, locs ps, _, rfl, by simp [locs, hvs.length], ?_⟩⟩
    have hV : VA ((locs ps).zip (vs.map vimg) ++ ((qvars 0 Qs).zip ds ++ ρ))
        (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs) (ctx ps) := by
      unfold bindParams; rw [names_subst]; exact va_zip _ _ _ _
    have hAt : At T Pf _ (Qs.zip (qvars 0 Qs)) (TSubst.mk αs σs)
        ((locs ps).zip (vs.map vimg) ++ ((qvars 0 Qs).zip ds ++ ρ)) :=
      ⟨hr.1, qvars_notloc, ra_zip qvars_notloc (ra_qvars ρ 0 hds) _ _,
        ga_zip (ga_zip hr.2 _ qvars_glob ds) _ (locs_glob _) _⟩
    exact hag ⟨0, lt0⟩ (TSubst.mk αs σs, _) _ ⟨hAt, hV⟩ v (h0 σs hl hsem vs hvs v hb)
  | strct O fs τ ps B =>
    intro ms ts hag E ρ hr _ h0
    refine ⟨fun ws vs hws hvs v hb => ?_, fun G => T.lam⟩
    refine ⟨ρ, _, _, rfl, by simp [locs, flocs, hvs.length, hws.length], ?_⟩
    have hAt : At T Pf _ [] [] ((locs ps ++ flocs fs).zip (vs.map vimg ++ ws.map vimg) ++ ρ) :=
      ⟨hr.1, (fun _ _ h => nomatch h), (fun _ _ h => nomatch h), ga_zip hr.2 _ (by
        intro x hx i e
        rw [locs, flocs, ← List.map_append] at hx
        obtain ⟨n, _, rfl⟩ := List.mem_map.1 hx
        cases e) _⟩
    exact hag ⟨0, lt0⟩ _ _ ⟨hAt, va_call ps fs vs ws (by simpa using hvs.length) ρ _⟩ v
      (h0 ws vs hws hvs v hb)
  | strctT αs Qs O fs τ ps B =>
    intro ms ts hag E ρ hr _ h0
    refine ⟨fun σs hl hsem ds hds ws vs hws hvs v hb => ?_, fun G => T.tlam⟩
    have hdl : (qvars 0 Qs).length = ds.length := by
      rw [qvars_length, hds.length, List.length_map]
    refine ⟨_, _, ⟨ρ, _, rfl, T.lam⟩, ⟨ρ, qvars 0 Qs, _, rfl, hdl, T.lam⟩,
      ⟨_, locs ps ++ flocs fs, _, rfl, by simp [locs, flocs, hvs.length, hws.length], ?_⟩⟩
    have hV := va_call (ps.map (Param.subst (TSubst.mk αs σs)))
      (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) vs ws (by simpa using hvs.length)
      ((qvars 0 Qs).zip ds ++ ρ) (ctx ps ++ fieldCtx fs)
    have e1 : locs (ps.map (Param.subst (TSubst.mk αs σs))) = locs ps := by
      simp only [locs, names_subst]
    have e2 : flocs (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) = flocs fs := by
      simp only [flocs, List.map_map]; rfl
    rw [e1, e2] at hV
    have hlf : locs ps ++ flocs fs = (ps.map Param.name ++ fs.map Prod.snd).map TVar.loc := by
      simp only [locs, flocs, List.map_append]
    rw [hlf] at hV ⊢
    have hAt : At T Pf _ (Qs.zip (qvars 0 Qs)) (TSubst.mk αs σs)
        (((ps.map Param.name ++ fs.map Prod.snd).map TVar.loc).zip (vs.map vimg ++ ws.map vimg) ++
          ((qvars 0 Qs).zip ds ++ ρ)) :=
      ⟨hr.1, qvars_notloc, ra_zip qvars_notloc (ra_qvars ρ 0 hds) _ _,
        ga_zip (ga_zip hr.2 _ qvars_glob ds) _ (locs_glob _) _⟩
    exact hag ⟨0, lt0⟩ (TSubst.mk αs σs, _) _ ⟨hAt, hV⟩ v (h0 σs hl hsem ws vs hws hvs v hb)
  | dconcept αs C Qs =>
    intro _ _ _ E ρ _ _ _
    exact ⟨trivial, fun G => T.tuple .nil⟩
  | struct0 h O fs =>
    intro _ _ _ E ρ _ _ _
    exact ⟨by cases h <;> trivial, fun G => T.tuple .nil⟩
  | pnil =>
    intro _ _ _ E ρ _ _ _
    exact ⟨rfl, fun _ _ h => by simp at h, fun _ h => nomatch h⟩
  | psnoc P d =>
    intro ms ts hag E ρ hr _ ⟨h0, h1⟩
    have HP := hyp_prefix hr
    obtain ⟨hl, hGA, hvals⟩ := hag ⟨0, lt0⟩ E ρ HP () h0
    obtain ⟨hD, hev⟩ := hag ⟨1, lt1⟩ E (genv (ts ⟨0, lt0⟩)) ⟨HP, hGA⟩ () h1
    exact psnoc_out T (E := E) (ρ := ρ) (ts ⟨0, lt0⟩) (ts ⟨1, lt1⟩) hl hGA hvals hD hev

end Adequacy

/-! ### Every image is a translation

By recursion over the image: a term whose translation is the image, and
whose evaluation holds wherever the standard's evaluation does, under the
hypotheses of `Jlt.Agreement` (`Hyp`, `Agree`, the guards).  Here the static
facts enter: that the arguments have values of their types (`prog3_args`),
that the definition the typing picks gives the value the standard's
evaluation finds (`call_unique`), and that the constraints of a use hold
(`sem_entall`). -/

section Cover
variable {Pf : List (Decl S)}

/-- The parts of a form with two parts of two sorts. -/
def dtwo {a b : FSort S} (x : Term (fsig S) a) (y : Term (fsig S) b) :
    (j : Fin 2) → Term (fsig S) (two a b j)
  | ⟨0, _⟩ => x
  | ⟨1, _⟩ => y

/-- The parts of a form with three parts of three sorts. -/
def dthree {a b c : FSort S} (x : Term (fsig S) a) (y : Term (fsig S) b) (z : Term (fsig S) c) :
    (j : Fin 3) → Term (fsig S) (three a b c j)
  | ⟨0, _⟩ => x
  | ⟨1, _⟩ => y
  | ⟨2, _⟩ => z

/-- The parts of a form with three parts of one sort. -/
def tri {a : FSort S} (x y z : Term (fsig S) a) : Fin 3 → Term (fsig S) a
  | ⟨0, _⟩ => x
  | ⟨1, _⟩ => y
  | _ => z

theorem fin1_all {p : Fin 1 → Prop} (h0 : p 0) : ∀ j, p j
  | ⟨0, _⟩ => h0

theorem fin2_all {p : Fin 2 → Prop} (h0 : p 0) (h1 : p 1) : ∀ j, p j
  | ⟨0, _⟩ => h0
  | ⟨1, _⟩ => h1

mutual
theorem cover_e {P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)}
    (hΔs : ∀ Q ∈ Δ, Q.Shaped) {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr P DR Γ e τ t) :
    ∃ u : Term (fsig S) (.expr P DR Γ), (fcl S).tr u = t ∧
      ∀ (θ : TSubst S) (η : Env S) (G : List (Expr S)), (∀ Q ∈ Δ, Sem Pf (Q.subst θ)) →
        Agree Pf η (Γ.substC θ) → e.Guarded G → GOK3 Pf θ η G →
        ∀ v, Eval Pf η (e.subst θ) v → (fsrc Pf).eval u (θ, η) v :=
  match h with
  | .var hl => ⟨.node (Sg := fsig S) (.var _ hl) (fun j => j.elim0), rfl,
      fun θ η G _ _ _ _ v hv => by
        simp only [Expr.subst] at hv
        cases hv with
        | E_Var hl' => exact hl'⟩
  | .const (c := c) _ => ⟨.node (Sg := fsig S) (.const c) (fun j => j.elim0), rfl,
      fun θ η G _ _ _ _ v hv => by
        simp only [Expr.subst] at hv
        cases hv
        rfl⟩
  | .cid (b := b) _ _ => ⟨.node (Sg := fsig S) (.const (S.ofBool b)) (fun j => j.elim0), rfl,
      fun θ η G _ _ _ _ v hv => by
        simp only [Expr.subst] at hv
        cases hv
        rfl⟩
  | .un (u := uo) _ he => by
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR he
    refine ⟨.node (Sg := fsig S) (.un uo) (fun _ => u), rfl, fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_Un h1 hw =>
      subst hw
      exact ⟨fun _ => .atom _, fin1_all (hu θ η G hΔ hA hg hG _ h1), rfl⟩
  | .bin (o := o) _ h₁ h₂ => by
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e H hΔs hDR h₁
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e H hΔs hDR h₂
    refine ⟨.node (Sg := fsig S) (.bin o) (two u₁ u₂), rfl, fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_Op e1 e2 hw =>
      subst hw
      exact ⟨two (.atom _) (.atom _),
        fin2_all (hu₁ θ η G hΔ hA hg.1 hG _ e1) (hu₂ θ η G hΔ hA hg.2 hG _ e2), rfl⟩
  | .pbin (o := o) _ h₁ h₂ => by
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e H hΔs hDR h₁
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e H hΔs hDR h₂
    refine ⟨.node (Sg := fsig S) (.pbin o) (two u₁ u₂), rfl, fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_POp e1 e2 hp =>
      exact ⟨two (.atom _) (.atom _),
        fin2_all (hu₁ θ η G hΔ hA hg.1 hG _ e1) (hu₂ θ η G hΔ hA hg.2.1 hG _ e2),
        congrArg (Option.map Value.atom) hp⟩
  | .cond h₀ h₁ h₂ => by
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e H hΔs hDR h₀
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e H hΔs hDR h₁
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e H hΔs hDR h₂
    refine ⟨.node (Sg := fsig S) .cond (tri u₀ u₁ u₂), rfl, fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_True e0 e1 =>
      exact .inl ⟨hu₀ θ η G hΔ hA hg.1 hG _ e0, hu₁ θ η _ hΔ hA hg.2.1 (gok3_then e0 hG) _ e1⟩
    | E_False e0 e2 =>
      exact .inr ⟨hu₀ θ η G hΔ hA hg.1 hG _ e0, hu₂ θ η _ hΔ hA hg.2.2 (gok3_else e0 hG) _ e2⟩
  | .cast (τ := τ) (τ' := τ') he hc => by
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR he
    refine ⟨.node (Sg := fsig S) (.cast τ' τ hc) (fun _ => u), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_Cast h1 hw =>
      subst hw
      obtain ⟨v₀, _, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs (he.typed hDR) hA hg hG
      obtain rfl := hu₀ _ h1
      exact ⟨_, hu θ η G hΔ hA hg hG _ h1, hvt₀, rfl⟩
  | @Tr.call _ _ _ _ f ts es τ ps B i As hi hts ha => by
    obtain ⟨ua, rfl, hua⟩ := cover_args H hΔs hDR ha
    refine ⟨.node (Sg := fsig S) (.call f ps B τ i hi) (fun _ => ua), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    have hm := List.mem_of_getElem? hi
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hg hG
    have hargs := hua θ η G hΔ hA hg hG vs hE.args
    subst hts
    obtain ⟨_, hpc, _⟩ := wf_func H.wf (H.sub _ hm)
    have hts' : Ty.substL θ (ps.map Param.ty) = ps.map Param.ty := by
      rw [Ty.substL_eq]; exact closed_map θ hpc
    rw [hts'] at hvs
    obtain ⟨vd, hb, _, hu⟩ := H.total _ hm vs hvs
    simp only [Expr.subst] at hv
    rw [hts'] at hv
    have e := call_unique H.coh (.inl ⟨_, H.sub _ hm, rfl⟩) hE hvs hb hu v hv
    subst e
    exact ⟨vs, hargs, hvs, hb⟩
  | @Tr.use _ _ _ _ f ts es τ' τ αs Qs ps B σs i Rs As hi hlen hQ hts ha hτ => by
    obtain ⟨ur, rfl, hur⟩ := cover_entall H hΔs hDR hQ
    obtain ⟨ua, rfl, hua⟩ := cover_args H hΔs hDR ha
    refine ⟨.node (Sg := fsig S) (.use αs Qs ps B τ f σs i hi hlen) (dtwo ur ua), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    have hm := List.mem_of_getElem? hi
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hg hG
    have hargs := hua θ η G hΔ hA hg hG vs hE.args
    obtain ⟨_, hQw, hpw, _⟩ := wf_template H.wf (H.sub _ hm)
    have hrec := hur θ η hΔ (shaped_map _ hQw)
    subst hts hτ
    have hlen' : (σs.map (Ty.subst θ)).length = αs.length := by simpa using hlen
    rw [targs_comp θ hlen hpw] at hvs
    have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := sem_entall H hΔ hΔs ((TrEntAll.ent hDR hQ)) (shaped_map _ hQw) _
        (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_comp θ hlen (hQw Q hQm)] at this
    obtain ⟨vd, hb, _, hu⟩ := H.total _ hm (σs.map (Ty.subst θ)) hlen' hsem vs hvs
    have hi' : (Decl.func (some ⟨αs, Qs⟩) τ f ps B).inst (σs.map (Ty.subst θ)) =
        some (.func none (τ.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) f
          (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ)))))
          (B.subst (TSubst.mk αs (σs.map (Ty.subst θ))))) := by
      simp only [Decl.inst, Decl.subst]; simp only [hlen', ↓reduceIte]
    simp only [Expr.subst] at hv
    rw [targs_comp θ hlen hpw] at hv
    have e := call_unique H.coh (.inr ⟨_, _, _, _, _, _, H.sub _ hm, hi', rfl⟩) hE hvs hb hu v hv
    subst e
    exact ⟨hrec, vs, hargs, hvs, hsem, hb⟩
  | @Tr.req _ _ _ _ _ ps rs r τ es j tq As hN hj ha he => by
    obtain ⟨ua, rfl, hua⟩ := cover_args H hΔs hDR ha
    refine ⟨.node (Sg := fsig S) (.req ps rs r τ j tq hN hj) (fun _ => ua), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    subst he
    obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hΔs (hN.names hDR)
    have hrs : ReqShape ps r := hsh _ (List.mem_of_getElem? hj)
    have hlen : es.length = ps.length := by simpa using (ha.typed hDR).length
    have hgl := req_guard hrs hnd hlen hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hgl hG
    have hargs := hua θ η G hΔ hA hgl hG vs hE.args
    rw [Expr.substL_eq] at hE
    rw [Ty.substL_eq, ← tys_subst] at hvs
    exact ⟨vs, hargs, hvs, (req_eval hrs hnd hlen hE).2 hv⟩
  | @Tr.conv _ _ _ _ _ ps rs r τ es j tq As hN hj ha he => by
    obtain ⟨ua, rfl, hua⟩ := cover_args H hΔs hDR ha
    refine ⟨.node (Sg := fsig S) (.conv ps rs r τ j tq hN hj) (fun _ => ua), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    subst he
    simp only [Expr.Guarded] at hg
    obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hΔs (hN.names hDR)
    have hrs : ReqShape ps r := hsh _ (List.mem_of_getElem? hj)
    have hlen : es.length = ps.length := by simpa using (ha.typed hDR).length
    have hgl := req_guard hrs hnd hlen hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hgl hG
    have hargs := hua θ η G hΔ hA hgl hG vs hE.args
    rw [Expr.substL_eq] at hE
    rw [Ty.substL_eq, ← tys_subst] at hvs
    simp only [Expr.subst] at hv
    cases hv with
    | E_Cast h1 hw => exact ⟨vs, hargs, hvs, _, (req_eval hrs hnd hlen hE).2 h1, hw⟩
  | @Tr.ocall _ _ _ _ O e es fs τ ps B i t As he hi ha => by
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e H hΔs hDR he
    obtain ⟨ua, rfl, hua⟩ := cover_args H hΔs hDR ha
    refine ⟨.node (Sg := fsig S) (.ocall O fs τ ps B i hi) (dtwo u₀ ua), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    have hm := List.mem_of_getElem? hi
    obtain ⟨v₀, hv₀, hvt₀, hu₀'⟩ := prog3_e H hΔ hΔs (he.typed hDR) hA hg.1 hG
    have ht0 := hu₀ θ η G hΔ hA hg.1 hG v₀ hv₀
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hg.2 hG
    have hargs := hua θ η G hΔ hA hg.2 hG vs hE.args
    simp only [Ty.subst] at hvt₀
    obtain ⟨ws, fs', c', rfl, hm', hws⟩ := vty_str hvt₀
    obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
    obtain ⟨_, _, hcw⟩ := wf_struct H.wf (H.sub _ hm)
    obtain ⟨hpw, _⟩ := hcw _ _ _ rfl
    rw [Ty.substL_eq, closed_map θ hpw] at hvs
    simp only [Expr.subst, Ty.subst] at hv
    cases hv with
    | E_ObjCall he' hm'' ha' hb' =>
      have e1 := hu₀' _ he'
      injection e1 with e1
      obtain ⟨_, rfl, hc⟩ := H.uniq.struct (H.sub _ hm) hm''
      injection hc with hc
      injection hc with hτ' hps' hB'
      subst hτ' hps' hB'
      rw [hE.uniq ha', e1] at hb'
      exact ⟨ws, vs, ht0, hargs, hws, hvs, hb'⟩
  | @Tr.ouse _ _ _ _ O σs e es αs Qs fs τ τ' ps B i t Rs As he hi hlen hQ ha hτ => by
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e H hΔs hDR he
    obtain ⟨ur, rfl, hur⟩ := cover_entall H hΔs hDR hQ
    obtain ⟨ua, rfl, hua⟩ := cover_args H hΔs hDR ha
    refine ⟨.node (Sg := fsig S) (.ouse O σs αs Qs fs τ ps B i hi hlen) (dthree u₀ ur ua), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    have hm := List.mem_of_getElem? hi
    obtain ⟨v₀, hv₀, hvt₀, hu₀'⟩ := prog3_e H hΔ hΔs (he.typed hDR) hA hg.1 hG
    have ht0 := hu₀ θ η G hΔ hA hg.1 hG v₀ hv₀
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hg.2 hG
    have hargs := hua θ η G hΔ hA hg.2 hG vs hE.args
    obtain ⟨_, hQw, _, hcw⟩ := wf_struct_t H.wf (H.sub _ hm)
    have hrec := hur θ η hΔ (shaped_map _ hQw)
    subst hτ
    simp only [Ty.subst, Ty.substL_eq] at hvt₀
    obtain ⟨ws, hd', fs', c', rfl, hm', _, hws⟩ := vty_app hvt₀
    obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct (H.sub _ hm) hm'
    cases hh
    obtain ⟨hpw, _⟩ := hcw _ _ _ rfl
    rw [targs_comp θ hlen hpw] at hvs
    have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := sem_entall H hΔ hΔs ((TrEntAll.ent hDR hQ)) (shaped_map _ hQw) _
        (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_comp θ hlen (hQw Q hQm)] at this
    have hlen' : (σs.map (Ty.subst θ)).length = αs.length := by simpa using hlen
    have hi' : (Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)).inst (σs.map (Ty.subst θ)) =
        some (.struct none O (fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst θ))), f.2))
          (some ⟨τ.subst (TSubst.mk αs (σs.map (Ty.subst θ))),
            ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ)))),
            B.subst (TSubst.mk αs (σs.map (Ty.subst θ)))⟩)) := by
      simp only [Decl.inst, Decl.subst, Option.map, CallOp.subst]; simp only [hlen', ↓reduceIte]
    simp only [Expr.subst, Ty.subst, Ty.substL_eq] at hv
    cases hv with
    | E_ObjUse he' hm'' hi'' ha' hb' =>
      have e1 := hu₀' _ he'
      injection e1 with e1
      obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct (H.sub _ hm) hm''
      cases hh
      rw [hi'] at hi''
      simp only [Option.some.injEq, Decl.struct.injEq, CallOp.mk.injEq, true_and] at hi''
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hi''
      rw [hE.uniq ha', e1] at hb'
      exact ⟨ws, vs, ht0, hrec, hargs, hws, hvs, hsem, hb'⟩
  | .agg (O := O) (fs := fs) (c := c) hm ha => by
    obtain ⟨ua, rfl, hua⟩ := cover_args H hΔs hDR ha
    refine ⟨.node (Sg := fsig S) .agg (fun _ => ua), rfl, fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst, Ty.subst] at hv
    cases hv with
    | E_Agg ha' => exact ⟨_, hua θ η G hΔ hA hg hG _ ha', rfl⟩
  | .aggUse _ _ _ _ ha => by
    obtain ⟨ua, rfl, hua⟩ := cover_args H hΔs hDR ha
    refine ⟨.node (Sg := fsig S) .agg (fun _ => ua), rfl, fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst, Ty.subst] at hv
    cases hv with
    | E_Agg ha' => exact ⟨_, hua θ η G hΔ hA hg hG _ ha', rfl⟩
  | .mem (O := O) (y := y) (fs := fs) (c := c) (τ := τ) (k := k) he hm hf hk => by
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR he
    refine ⟨.node (Sg := fsig S) (.mem O fs c y τ k hm hf hk) (fun _ => u), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_Mem he' hO hm' hk' hw' =>
      exact ⟨_, _, _, _, _, _, hu θ η G hΔ hA hg hG _ he', hO, hm', hk', hw'⟩
  | .memUse (O := O) (σs := σs) (y := y) (h := hh) (fs := fs) (c := c) (τ := τ) (k := k)
      he hm hl hf hk _ => by
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR he
    refine ⟨.node (Sg := fsig S) (.memUse O σs hh fs c y τ k hm hl hf hk) (fun _ => u), rfl,
      fun θ η G hΔ hA hg hG v hv => ?_⟩
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_Mem he' hO hm' hk' hw' =>
      exact ⟨_, _, _, _, _, _, hu θ η G hΔ hA hg hG _ he', hO, hm', hk', hw'⟩
termination_by structural h

theorem cover_args {P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)}
    (hΔs : ∀ Q ∈ Δ, Q.Shaped) {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    {Γ : Ctx S} {es : List (Expr S)} {τs : List (Ty S)} {As : List (Tm S)}
    (h : TrArgs P DR Γ es τs As) :
    ∃ u : Term (fsig S) (.args P DR Γ), (fcl S).tr u = As ∧
      ∀ (θ : TSubst S) (η : Env S) (G : List (Expr S)), (∀ Q ∈ Δ, Sem Pf (Q.subst θ)) →
        Agree Pf η (Γ.substC θ) → Expr.GuardedL G es → GOK3 Pf θ η G →
        ∀ vs, EArgs Pf η (Expr.substL θ es) vs → (fsrc Pf).eval u (θ, η) vs :=
  match h with
  | .nil => ⟨.node (Sg := fsig S) .anil (fun j => j.elim0), rfl, fun θ η G _ _ _ _ vs hv => by
      simp only [Expr.substL] at hv
      cases hv
      rfl⟩
  | .cons he hs => by
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR he
    obtain ⟨us, rfl, hus⟩ := cover_args H hΔs hDR hs
    refine ⟨.node (Sg := fsig S) .acons (dtwo u us), rfl, fun θ η G hΔ hA hg hG vs hv => ?_⟩
    simp only [Expr.GuardedL] at hg
    simp only [Expr.substL] at hv
    cases hv with
    | cons h1 h2 => exact ⟨_, _, hu θ η G hΔ hA hg.1 hG _ h1, hus θ η G hΔ hA hg.2 hG _ h2, rfl⟩
termination_by structural h

theorem cover_ent {P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)}
    (hΔs : ∀ Q ∈ Δ, Q.Shaped) {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    {Q : Constr S} {t : Tm S} (h : TrEnt P DR Q t) :
    ∃ u : Term (fsig S) (.ent P DR Q), (fcl S).tr u = t ∧
      ∀ (θ : TSubst S) (η : Env S), (∀ Q ∈ Δ, Sem Pf (Q.subst θ)) → Q.Shaped →
        (fsrc Pf).eval u (θ, η) () :=
  match h with
  | .named (t := t) hN => ⟨.node (Sg := fsig S) (.named t hN) (fun j => j.elim0), rfl,
      fun _ _ _ _ => trivial⟩
  | .concept (C := C) (σs := σs) (αs := αs) (Qs := Qs) hc hl hQ => by
    obtain ⟨ur, rfl, hur⟩ := cover_entall H hΔs hDR hQ
    refine ⟨.node (Sg := fsig S) (.concept C σs αs Qs hc hl) (fun _ => ur), rfl,
      fun θ η hΔ _ => ?_⟩
    obtain ⟨_, hQw⟩ := wf_concept H.wf (H.sub _ hc)
    exact hur θ η hΔ (shaped_map _ hQw)
  | .req (ps := ps) (rs := rs) hr => by
    obtain ⟨ur, rfl, hur⟩ := cover_reqs H hΔs hDR hr ps rfl
    refine ⟨.node (Sg := fsig S) (.ereq ps rs) (fun _ => ur), rfl, fun θ η hΔ hsh => ?_⟩
    obtain ⟨_, hshape⟩ := hsh
    exact hur θ η hΔ (fun r hr => (hshape r hr).guarded)
termination_by structural h

theorem cover_entall {P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)}
    (hΔs : ∀ Q ∈ Δ, Q.Shaped) {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    {Qs : List (Constr S)} {ts : List (Tm S)} (h : TrEntAll P DR Qs ts) :
    ∃ u : Term (fsig S) (.ents P DR Qs), (fcl S).tr u = ts ∧
      ∀ (θ : TSubst S) (η : Env S), (∀ Q ∈ Δ, Sem Pf (Q.subst θ)) → (∀ Q ∈ Qs, Q.Shaped) →
        (fsrc Pf).eval u (θ, η) () :=
  match h with
  | .nil => ⟨.node (Sg := fsig S) .enil (fun j => j.elim0), rfl, fun _ _ _ _ => trivial⟩
  | .cons (Q := Q) (Qs := Qs) he hs => by
    obtain ⟨u, rfl, hu⟩ := cover_ent H hΔs hDR he
    obtain ⟨us, rfl, hus⟩ := cover_entall H hΔs hDR hs
    refine ⟨.node (Sg := fsig S) (.econs Q Qs) (dtwo u us), rfl, fun θ η hΔ hsh => ?_⟩
    exact ⟨hu θ η hΔ (hsh _ (List.mem_cons_self ..)),
      hus θ η hΔ (fun Q h => hsh Q (List.mem_cons_of_mem _ h))⟩
termination_by structural h

theorem cover_reqs {P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)}
    (hΔs : ∀ Q ∈ Δ, Q.Shaped) {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    {Γ : Ctx S} {rs : List (Req S)} {Fs : List (Tm S)} (h : TrReqs P DR Γ rs Fs) :
    ∀ (ps : List (Param S)), Γ = ctx ps →
    ∃ u : Term (fsig S) (.reqs P DR ps rs), (fcl S).tr u = Fs ∧
      ∀ (θ : TSubst S) (η : Env S), (∀ Q ∈ Δ, Sem Pf (Q.subst θ)) → (∀ r ∈ rs, r.expr.Guarded []) →
        (fsrc Pf).eval u (θ, η) () :=
  match h with
  | .nil => fun _ _ => ⟨.node (Sg := fsig S) .rnil (fun j => j.elim0), rfl, fun _ _ _ _ => trivial⟩
  | .cons (r := r) (τ := τ) (rs := rs) hr hs => fun ps hΓ => by
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR hr
    obtain ⟨us, rfl, hus⟩ := cover_reqs H hΔs hDR hs ps hΓ
    subst hΓ
    refine ⟨.node (Sg := fsig S) (.rcons r τ rs) (dtwo u us), rfl, fun θ η hΔ hg => ⟨?_, ?_⟩⟩
    · intro vs hvs v hv
      have hA : Agree Pf (bindParams (ps.map (Param.subst θ)) vs) ((ctx ps).substC θ) := by
        rw [← ctx_subst]; exact agree_params hvs
      exact hu θ _ [] hΔ hA (hg _ (List.mem_cons_self ..)) (gok3_nil _ _ _) v hv
    · exact hus θ η hΔ (fun r h => hg r (List.mem_cons_of_mem _ h))
  | .conv (r := r) (τ := τ) (τ' := τ') (rs := rs) hr hc hs => fun ps hΓ => by
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR hr
    obtain ⟨us, rfl, hus⟩ := cover_reqs H hΔs hDR hs ps hΓ
    subst hΓ
    refine ⟨.node (Sg := fsig S) (.rconv r τ' τ rs hc) (dtwo u us), rfl, fun θ η hΔ hg => ⟨?_, ?_⟩⟩
    · intro vs hvs v hv
      have hA : Agree Pf (bindParams (ps.map (Param.subst θ)) vs) ((ctx ps).substC θ) := by
        rw [← ctx_subst]; exact agree_params hvs
      have hg0 := hg _ (List.mem_cons_self ..)
      obtain ⟨v₀, _, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs (hr.typed hDR) hA hg0 (gok3_nil _ _ _)
      obtain rfl := hu₀ _ hv
      exact ⟨hu θ _ [] hΔ hA hg0 (gok3_nil _ _ _) _ hv, hvt₀⟩
    · exact hus θ η hΔ (fun r h => hg r (List.mem_cons_of_mem _ h))
termination_by structural h
end

theorem cover_step {P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)}
    (hΔs : ∀ Q ∈ Δ, Q.Shaped) {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    {Γ : Ctx S} {x : Name} {s : Step S} {τ : Ty S} {t : Tm S} (h : TrStep P DR Γ x s τ t) :
    ∃ u : Term (fsig S) (.step P DR Γ), (fcl S).tr u = t ∧
      ∀ (θ : TSubst S) (η : Env S), (∀ Q ∈ Δ, Sem Pf (Q.subst θ)) →
        Agree Pf η (Γ.substC θ) → s.Guarded →
        ∀ v, EStep Pf η (s.subst θ) v → (fsrc Pf).eval u (θ, η) v := by
  cases h with
  | assign he =>
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR he
    refine ⟨.node (Sg := fsig S) .assign (fun _ => u), rfl, fun θ η hΔ hA hg v hv => ?_⟩
    simp only [Step.subst] at hv
    cases hv with
    | E_Assign h1 => exact hu θ η [] hΔ hA hg (gok3_nil _ _ _) _ h1
  | ite h₀ h₁ h₂ =>
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e H hΔs hDR h₀
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e H hΔs hDR h₁
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e H hΔs hDR h₂
    refine ⟨.node (Sg := fsig S) .sIte (tri u₀ u₁ u₂), rfl, fun θ η hΔ hA hg v hv => ?_⟩
    simp only [Step.Guarded] at hg
    simp only [Step.subst] at hv
    cases hv with
    | E_StepTrue e0 e1 =>
      have hG := gok3_then e0 (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      exact .inl ⟨hu₀ θ η [] hΔ hA hg.1 (gok3_nil _ _ _) _ e0, hu₁ θ η _ hΔ hA hg.2.1 hG _ e1⟩
    | E_StepFalse e0 e2 =>
      have hG := gok3_else e0 (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      exact .inr ⟨hu₀ θ η [] hΔ hA hg.1 (gok3_nil _ _ _) _ e0, hu₂ θ η _ hΔ hA hg.2.2 hG _ e2⟩

theorem cover_body {P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)}
    (hΔs : ∀ Q ∈ Δ, Q.Shaped) {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    {Γ : Ctx S} {B : Body S} {τ : Ty S} {t : Tm S} (h : TrBody P DR Γ B τ t) :
    ∃ u : Term (fsig S) (.body P DR Γ), (fcl S).tr u = t ∧
      ∀ (θ : TSubst S) (η : Env S) (ro : List Name), (∀ Q ∈ Δ, Sem Pf (Q.subst θ)) →
        Agree Pf η (Γ.substC θ) → B.Cond ro →
        ∀ v, EBody Pf η (B.subst θ) v → (fsrc Pf).eval u (θ, η) v := by
  induction h with
  | @decl Γ σ x e B τ te tB he _ ih =>
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e H hΔs hDR he
    obtain ⟨u₁, rfl, hu₁⟩ := ih
    refine ⟨.node (Sg := fsig S) (.decl σ x) (dtwo u₀ u₁), rfl, fun θ η ro hΔ hA hc v hv => ?_⟩
    simp only [Body.Cond] at hc
    simp only [Body.subst] at hv
    cases hv with
    | E_Decl h1 h2 =>
      rename_i v₁
      obtain ⟨v₀, _, hvt₀, hu'⟩ := prog3_e H hΔ hΔs (he.typed hDR) hA hc.1 (gok3_nil _ _ _)
      obtain rfl := hu' _ h1
      exact ⟨_, hu₀ θ η [] hΔ hA hc.1 (gok3_nil _ _ _) _ h1,
        hu₁ θ _ _ hΔ (agree_cons hA hvt₀) hc.2 _ h2⟩
  | ret he =>
    obtain ⟨u, rfl, hu⟩ := cover_e H hΔs hDR he
    refine ⟨.node (Sg := fsig S) .ret (fun _ => u), rfl, fun θ η ro hΔ hA hc v hv => ?_⟩
    simp only [Body.Cond] at hc
    simp only [Body.subst] at hv
    cases hv with
    | E_Return h1 => exact hu θ η [] hΔ hA hc (gok3_nil _ _ _) _ h1
  | branch h₀ h₁ h₂ =>
    obtain ⟨u₀, rfl, hu₀⟩ := cover_e H hΔs hDR h₀
    obtain ⟨u₁, rfl, hu₁⟩ := cover_e H hΔs hDR h₁
    obtain ⟨u₂, rfl, hu₂⟩ := cover_e H hΔs hDR h₂
    refine ⟨.node (Sg := fsig S) .branch (tri u₀ u₁ u₂), rfl, fun θ η ro hΔ hA hc v hv => ?_⟩
    simp only [Body.Cond] at hc
    simp only [Body.subst] at hv
    cases hv with
    | E_BranchTrue e0 e1 =>
      have hG := gok3_then e0 (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      exact .inl ⟨hu₀ θ η [] hΔ hA hc.1 (gok3_nil _ _ _) _ e0, hu₁ θ η _ hΔ hA hc.2.1 hG _ e1⟩
    | E_BranchFalse e0 e2 =>
      have hG := gok3_else e0 (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      exact .inr ⟨hu₀ θ η [] hΔ hA hc.1 (gok3_nil _ _ _) _ e0, hu₂ θ η _ hΔ hA hc.2.2 hG _ e2⟩
  | @loop Γ i n x s τ ts hn hx hs =>
    obtain ⟨u, rfl, hu⟩ := cover_step H hΔs hDR hs
    refine ⟨.node (Sg := fsig S) (.loop i n x hn hx) (fun _ => u), rfl,
      fun θ η ro hΔ hA hc v hv => ?_⟩
    simp only [Body.Cond] at hc
    obtain ⟨_, _, _, _, hgs⟩ := hc
    simp only [Body.subst] at hv
    cases hv with
    | E_Loop hn' hx' hs' hv' =>
      rename_i c w
      have hxs := lookup_substC (θ := θ) hx
      obtain ⟨v₀, hv₀, hvt₀⟩ := hA _ _ hxs
      have hw0 : w 0 = v₀ := by rw [hv₀] at hx'; exact (Option.some.inj hx').symm
      have hty : ∀ k, k ≤ S.count c → VTy Pf (w k) (τ.subst θ) := by
        intro k
        induction k with
        | zero => intro _; rw [hw0]; exact hvt₀
        | succ k ih =>
          intro hk
          obtain ⟨v', _, hvt', hu'⟩ := prog3_step H hΔ hΔs (hs.typed hDR)
            (agree_cons (agree_set hA hxs (ih (by omega))) (.atom (index_size k))) hgs
          rw [hu' _ (hs' k hk)]
          exact hvt'
      exact ⟨c, w, hn', hx', fun k hk => hu θ _ hΔ
        (agree_cons (agree_set hA hxs (hty k (by omega))) (.atom (index_size k))) hgs _ (hs' k hk), hv'⟩

/-- **A declaration's image is a translation**, whose evaluation holds: the
body, at every argument of the types of the parameters and at every instance
whose constraints hold. -/
theorem cover_dcl {P : List (Decl S)} (H : Hyp Pf P) {d : Decl S} {td : Tm S} (hd : DTr P d td)
    (hok : DeclOK P d) (hc : d.Cond) :
    ∃ u : Term (fsig S) (.dcl P d), (fcl S).tr u = td ∧ ∀ E, (fsrc Pf).eval u E () := by
  cases hd with
  | @fn τ f ps B t hB =>
    obtain ⟨u, rfl, hu⟩ := cover_body H (Δ := []) (DR := []) (fun _ h => nomatch h) (fun _ _ h => nomatch h) hB
    refine ⟨.node (Sg := fsig S) (.fn τ f ps B) (fun _ => u), rfl, fun E vs hvs v hb => ?_⟩
    have hA : Agree Pf (bindParams ps vs) ((ctx ps).substC []) := by
      rw [substC_nil]; exact agree_params hvs
    exact hu [] _ _ (fun _ h => nomatch h) hA hc v (by rw [Body.subst_nil]; exact hb)
  | @tmpl αs Qs τ f ps B t hB =>
    cases hok with
    | D_Template _ hQ _ _ _ =>
      obtain ⟨u, rfl, hu⟩ := cover_body H (fun Q h => (hQ Q h).shaped)
        (fun Q _ hm => (List.of_mem_zip hm).1) hB
      refine ⟨.node (Sg := fsig S) (.tmpl αs Qs τ f ps B) (fun _ => u), rfl,
        fun E σs _ hsem vs hvs v hb => ?_⟩
      have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
          ((ctx ps).substC (TSubst.mk αs σs)) := by
        rw [← ctx_subst]; exact agree_params hvs
      exact hu _ _ _ hsem hA hc v hb
  | @strct O fs τ ps B t hB =>
    obtain ⟨u, rfl, hu⟩ := cover_body H (Δ := []) (DR := []) (fun _ h => nomatch h) (fun _ _ h => nomatch h) hB
    refine ⟨.node (Sg := fsig S) (.strct O fs τ ps B) (fun _ => u), rfl,
      fun E ws vs hws hvs v hb => ?_⟩
    have hA : Agree Pf (bindParams ps vs ++ bindFields fs ws) ((ctx ps ++ fieldCtx fs).substC []) := by
      rw [substC_nil]; exact agree_call hvs hws
    exact hu [] _ _ (fun _ h => nomatch h) hA hc v (by rw [Body.subst_nil]; exact hb)
  | @strctT αs Qs O fs τ ps B t hB =>
    cases hok with
    | D_StructTemplate _ hQ _ _ =>
      obtain ⟨u, rfl, hu⟩ := cover_body H (fun Q h => (hQ Q h).shaped)
        (fun Q _ hm => (List.of_mem_zip hm).1) hB
      refine ⟨.node (Sg := fsig S) (.strctT αs Qs O fs τ ps B) (fun _ => u), rfl,
        fun E σs _ hsem ws vs hws hvs v hb => ?_⟩
      have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
          ((ctx ps ++ fieldCtx fs).substC (TSubst.mk αs σs)) := by
        rw [substC_append, ← ctx_subst, ← fieldCtx_subst]; exact agree_call hvs hws
      exact hu _ _ _ hsem hA hc v hb
  | @concept αs C Qs =>
    exact ⟨.node (Sg := fsig S) (.dconcept αs C Qs) (fun j => j.elim0), rfl, fun _ => trivial⟩
  | @struct0 h O fs =>
    exact ⟨.node (Sg := fsig S) (.struct0 h O fs) (fun j => j.elim0), rfl, fun _ => trivial⟩

/-- **A program's image is a translation**: the declarations in order. -/
theorem cover_prog (hU : Unique3 Pf) (hC : Coherent Pf) (hW : WF Pf) (hT : ∀ d ∈ Pf, TotalT Pf d) :
    ∀ {P : List (Decl S)} {tds : List (Tm S)}, DTrs P tds → (∀ d, d ∈ P → d ∈ Pf) →
      DeclsOK [] P → (∀ d ∈ P, d.Cond) →
      ∃ u : Term (fsig S) (.prog P), (fcl S).tr u = tds ∧ ∀ E, (fsrc Pf).eval u E ()
  | _, _, .nil, _, _, _ => ⟨.node (Sg := fsig S) .pnil (fun j => j.elim0), rfl, fun _ => trivial⟩
  | _, _, @DTrs.snoc _ P tds d td hs hd, hsub, hok, hc => by
    have hsubP : ∀ e, e ∈ P → e ∈ Pf := fun e h => hsub e (List.mem_append_left _ h)
    obtain ⟨hok₁, hok₂⟩ := declsOK_snoc [] P d hok
    simp only [List.nil_append] at hok₂
    obtain ⟨u₀, rfl, hu₀⟩ := cover_prog hU hC hW hT hs hsubP hok₁
      (fun e h => hc e (List.mem_append_left _ h))
    have H : Hyp Pf P := ⟨hsubP, hU, hC, hW, fun e h => hT e (hsubP e h)⟩
    obtain ⟨u₁, rfl, hu₁⟩ := cover_dcl H hd hok₂ (hc d (by simp))
    exact ⟨.node (Sg := fsig S) (.psnoc P d) (dtwo u₀ u₁), rfl, fun E => ⟨hu₀ E, hu₁ E⟩⟩

end Cover

/-! ### The theorems of `Jlt.Agreement`, from Theorem `adequacy` -/

section Main
variable (T : Target S)

/-- **The definitions' images implement them**, in the environment `genv`
(`Agreement.ga_genv`), from Theorem `adequacy` at the program's term. -/
theorem ga_criteria {Pf : List (Decl S)} (hU : Unique3 Pf) (hC : Coherent Pf) (hW : WF Pf)
    (hT : ∀ d ∈ Pf, TotalT Pf d) {P : List (Decl S)} {tds : List (Tm S)} (hD : DTrs P tds)
    (hsub : ∀ d, d ∈ P → d ∈ Pf) (hok : DeclsOK [] P) (hc : ∀ d ∈ P, d.Cond) :
    GA T Pf P (genv tds) ∧ ∀ td ∈ tds, ∀ G, T.ev G td (gval G td) := by
  obtain ⟨u, rfl, hu⟩ := cover_prog hU hC hW hT hD hsub hok hc
  have H : Hyp Pf P := ⟨hsub, hU, hC, hW, fun e h => hT e (hsub e h)⟩
  exact (adequacy (frd T Pf) (fun φ => fjlt_adequate T φ) u ([], []) [] H () (hu _)).2

/-- An expression typed with no constraint in scope, from Theorem `adequacy`,
in the environment of the images of `η` after definitions that implement the
declarations `P`. -/
theorem agreement_at {Pf P : List (Decl S)} (H : Hyp Pf P) {ρ : TEnv S} (hGA : GA T Pf P ρ)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr P [] Γ e τ t)
    {η : Env S} (hA : Agree Pf η Γ) (hg : e.Guarded []) {v : Value S} (hv : Eval Pf η e v) :
    T.ev (envImg η ++ ρ) t (vimg v) := by
  obtain ⟨u, rfl, hu⟩ := cover_e H (Δ := []) (DR := []) (fun _ h => nomatch h) (fun _ _ h => nomatch h) h
  have hAt : At T Pf P [] [] (envImg η ++ ρ) :=
    ⟨H, (fun _ _ h => nomatch h), (fun _ _ h => nomatch h), ga_envImg T hGA η⟩
  exact adequacy (frd T Pf) (fun φ => fjlt_adequate T φ) u ([], η) _ ⟨hAt, va_envImg ρ η Γ⟩ v
    (hu [] η [] (fun _ h => nomatch h) (by rw [substC_nil]; exact hA) hg (gok3_nil _ _ _) v
      (by rw [Expr.subst_nil]; exact hv))

/-- **`Agreement.agreement`, from the criteria**, with its hypotheses. -/
theorem agreement_criteria (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr p.decls [] Γ e τ t)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) {v : Value S}
    (hv : Eval p.decls η e v) : T.ev (envImg η ++ genv tds) t (vimg v) := by
  have H := program_hyp p had
  have hGA := (ga_criteria T had.unique had.coherent H.wf H.total hD (fun _ h => h)
    (items_decls p.items [] had.ok) had.cond).1
  exact agreement_at T H hGA h hA hg hv

/-- **`Agreement.agreement_eq`, from the criteria**, with its hypotheses. -/
theorem agreement_eq_criteria (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (h : Typed p.decls [] Γ e τ)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) :
    (∃ t, Tr p.decls [] Γ e τ t) ∧
    ∃ v, Eval p.decls η e v ∧ (∀ v', Eval p.decls η e v' → v' = v) ∧
      ∀ t, Tr p.decls [] Γ e τ t → ∀ w, T.ev (envImg η ++ genv tds) t w ↔ w = vimg v := by
  have H := program_hyp p had
  obtain ⟨v, hv, _, hu⟩ := prog3_e H (Δ := []) (θ := []) (fun _ h => by cases h)
    (fun _ h => by cases h) h (by rw [substC_nil]; exact hA) hg (gok3_nil _ _ _)
  rw [Expr.subst_nil] at hv hu
  refine ⟨Typed.tr (DR := []) (fun _ h => by cases h) h, v, hv, hu, fun t ht w => ⟨fun hw => ?_, ?_⟩⟩
  · exact T.det hw (agreement_criteria T p had hD ht hA hg hv)
  · rintro rfl; exact agreement_criteria T p had hD ht hA hg hv

/-- `Agreement.items_agree`, from the criteria: the tests of the items after
the declarations `pre` agree. -/
theorem items_agree_criteria :∀ (is : List (Item S)) (pre : List (Decl S)) (tds : List (Tm S)),
    DTrs pre tds → ItemsOK pre is → DeclsOK [] pre → (∀ d ∈ pre ++ Item.decls is, d.Cond) →
    (∀ t ∈ Item.tests is, t.Guarded []) → Unique3 (pre ++ Item.decls is) →
    Coherent (pre ++ Item.decls is) → ItemsWith (TestAgrees T) pre tds is
  | [], _, _, _, _, _, _, _, _, _ => trivial
  | .decl d :: is, pre, tds, hD, hok, hpre, hc, hg, hU, hC => by
    refine ⟨DTr.ex hok.1, fun td htd => ?_⟩
    exact items_agree_criteria is (pre ++ [d]) (tds ++ [td]) (.snoc hD htd) hok.2
      (declsOK_append [] pre d hpre (by simpa using hok.1)) (by simpa [Item.decls] using hc)
      (by simpa [Item.tests] using hg) (by simpa [Item.decls] using hU)
      (hC.mono (fun x h => by simpa [Item.decls] using h))
  | .test t :: is, pre, tds, hD, hok, hpre, hc, hg, hU, hC => by
    simp only [Item.decls, Item.tests] at hc hg hU hC
    have hsub : ∀ d, d ∈ pre → d ∈ pre ++ Item.decls is := fun d h => List.mem_append_left _ h
    have hU' := hU.mono hsub
    have hC' : Coherent pre := hC.mono hsub
    have hW := wf_decls _ [] hpre
    have hcp : ∀ d ∈ pre, d.Cond := fun d h => hc d (List.mem_append_left _ h)
    have hT := decls_total3 hU' hC' hW pre [] (by simp) hpre hcp (fun _ h => by cases h)
    have hT' : ∀ d ∈ pre, TotalT pre d := by simpa using hT
    have H : Hyp pre pre := ⟨fun _ h => h, hU', hC', hW, hT'⟩
    obtain ⟨hGA, hvals⟩ := ga_criteria T hU' hC' hW hT' hD (fun _ h => h) hpre hcp
    have hgt : t.Guarded [] := hg t (List.mem_cons_self ..)
    refine ⟨⟨Typed.tr (DR := []) (fun _ h => by cases h) hok.1, fun c hv tt htr => ?_⟩,
      items_agree_criteria is pre tds hD hok.2 hpre hc (fun t' h => hg t' (List.mem_cons_of_mem _ h))
        hU hC⟩
    have hev : T.ev (genv tds) tt (vimg (.atom c)) := by
      have := agreement_at T H hGA htr (agree_nil _ _) hgt hv
      simpa [envImg] using this
    exact ⟨fun w => ⟨fun hw => T.det hw hev, fun e => e ▸ hev⟩,
      letChain_ev T tds 0 [] _ _ hvals hev⟩

/-- **`Agreement.tests_agreement`, from the criteria**, with its hypotheses. -/
theorem tests_agreement_criteria (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ItemsWith (TestAgrees T) [] [] p.items :=
  items_agree_criteria T p.items [] [] .nil had.ok trivial (by simpa [Program.decls] using had.cond)
    had.guarded (by simpa [Program.decls] using had.unique)
    (Coherent.mono (fun x h => by simpa [Program.decls] using h) had.coherent)

end Main

/-! ## Single-valuedness at FJlt, from Theorem `closure` -/

section SingleValuedF
variable {Pf : List (Decl S)}

/-- The declarations before the point of a sort. -/
def FSort.decls : FSort S → List (Decl S)
  | .expr P .. => P
  | .args P .. => P
  | .ent P .. => P
  | .ents P .. => P
  | .reqs P .. => P
  | .step P .. => P
  | .body P .. => P
  | .dcl P _ => P
  | .prog P => P

/-- The records in scope at a sort; none at a declaration and a program. -/
def FSort.recs : FSort S → List (Constr S × TVar)
  | .expr _ DR _ => DR
  | .args _ DR _ => DR
  | .ent _ DR _ => DR
  | .ents _ DR _ => DR
  | .reqs _ DR _ _ => DR
  | .step _ DR _ => DR
  | .body _ DR _ => DR
  | .dcl _ _ => []
  | .prog _ => []

/-- The domain of single-valuedness.  The declarations before the point are
the program's, with their totality (`Hyp`): a call has one value by the
uniqueness half of the totality of what it calls, a member by the uniqueness
of the struct of its name.  The constraints of the records in scope hold by
their meaning at the types of the environment: a required expression has one
value by the meaning of the `requires` that names it (`req`, `conv`), which
the declarations do not give.  Nothing is asked of the values of the
variables, so that a binder reaches the domain. -/
def svDom (Pf : List (Decl S)) : (fsig S).Srt → FEnv S → Prop :=
  fun s E => Hyp Pf (FSort.decls s) ∧ ∀ Q a, (Q, a) ∈ FSort.recs s → Sem Pf (Q.subst E.1)

abbrev SV (Pf : List (Decl S)) := SingleValued (Src := fsrc Pf) (svDom Pf)

theorem strict_sv {n : Nat} (op : (Fin n → Value S) → Option (Value S))
    (ms : Fin n → FEnv S → Value S → Prop) (E : FEnv S)
    (h : ∀ j v v', ms j E v → ms j E v' → v = v') :
    ∀ v v', strict op ms E v → strict op ms E v' → v = v' := by
  intro v v' ⟨vs, hvs, hop⟩ ⟨vs', hvs', hop'⟩
  have : vs = vs' := funext fun j => h j _ _ (hvs j) (hvs' j)
  subst this
  rw [hop] at hop'
  exact Option.some.inj hop'

theorem cond_sv (m₀ m₁ m₂ : FEnv S → Value S → Prop) (E : FEnv S)
    (h₀ : ∀ v v', m₀ E v → m₀ E v' → v = v') (h₁ : ∀ v v', m₁ E v → m₁ E v' → v = v')
    (h₂ : ∀ v v', m₂ E v → m₂ E v' → v = v') :
    ∀ v v', condRule m₀ m₁ m₂ E v → condRule m₀ m₁ m₂ E v' → v = v' := by
  have hne : Value.atom S.tt ≠ Value.atom S.ff := fun e => S.tt_ne_ff (by injection e)
  intro v v' hv hv'
  rcases hv with ⟨a0, a1⟩ | ⟨a0, a2⟩ <;> rcases hv' with ⟨b0, b1⟩ | ⟨b0, b2⟩
  · exact h₁ _ _ a1 b1
  · exact absurd (h₀ _ _ a0 b0) hne
  · exact absurd (h₀ _ _ b0 a0) hne
  · exact h₂ _ _ a2 b2

/-- A member: the struct of its name is unique (`Unique3`), so is its field. -/
theorem memRule_sv (hU : Unique3 Pf) (τ : Ty S) (y : Name) (m : FEnv S → Value S → Prop)
    (E : FEnv S) (h : ∀ v v', m E v → m E v' → v = v') :
    ∀ v v', memRule Pf τ y m E v → memRule Pf τ y m E v' → v = v' := by
  intro v v' ⟨vs, O, _, fs, _, k, h0, hO, hd, hk, hv⟩ ⟨vs', O', _, fs', _, k', h0', hO', hd', hk', hv'⟩
  cases h _ _ h0 h0'
  rw [hO] at hO'
  cases hO'
  obtain ⟨_, rfl, _⟩ := hU.struct hd hd'
  rw [hk] at hk'
  cases hk'
  rw [hv] at hv'
  exact Option.some.inj hv'

/-- A required expression has at most one value where the records in scope
hold by their meaning: by the meaning of the `requires` that names it. -/
theorem req_sv {P : List (Decl S)} {DR : List (Constr S × TVar)} {θ : TSubst S}
    (H : Hyp Pf P) (hR : ∀ Q a, (Q, a) ∈ DR → Sem Pf (Q.subst θ))
    {ps : List (Param S)} {rs : List (Req S)} {tq : Tm S} (hN : NTr P DR (.requires ps rs) tq)
    {j : Nat} {r : Req S} (hj : rs[j]? = some r) {vs : List (Value S)}
    (hvs : VTys Pf vs ((ps.map (Param.subst θ)).map Param.ty)) {v v' : Value S}
    (hv : Eval Pf (bindParams (ps.map (Param.subst θ)) vs) (r.expr.subst θ) v)
    (hv' : Eval Pf (bindParams (ps.map (Param.subst θ)) vs) (r.expr.subst θ) v') : v = v' := by
  have hS := names_sem H.sub H.uniq H.wf (Δ := DR.map Prod.fst) (θ := θ)
    (fun Q hQ => by
      obtain ⟨⟨Q', a⟩, hm, rfl⟩ := List.mem_map.1 hQ
      exact hR Q' a hm)
    (NTr.names (fun Q a h => List.mem_map_of_mem (f := Prod.fst) h) hN)
  simp only [Constr.subst] at hS
  cases hS with
  | requires hall =>
    obtain ⟨w, _, _, hu⟩ := hall (r.subst θ) (List.mem_map_of_mem (List.mem_of_getElem? hj)) vs hvs
    exact (hu v hv).trans (hu v' hv').symm

theorem sv_var {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} {τ : Ty S}
    (x : Name) (hl : Γ.lookup x = some τ) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.var (P := P) (DR := DR) x hl) := by
  intro _ _ E _ v v' hv hv'
  change E.2.lookup x = some v at hv
  change E.2.lookup x = some v' at hv'
  rw [hv] at hv'
  exact Option.some.inj hv'

theorem sv_const {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (c : S.V) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.const (P := P) (DR := DR) (Γ := Γ) c) := by
  intro _ _ _ _ v v' hv hv'
  change v = .atom c at hv
  change v' = .atom c at hv'
  rw [hv, hv']

theorem sv_cast {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (τ' τ : Ty S)
    (hc : Casts τ' τ) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.cast (P := P) (DR := DR) (Γ := Γ) τ' τ hc) := by
  intro ms hms E hE v v' ⟨v₀, h0, _, hv⟩ ⟨v₀', h0', _, hv'⟩
  obtain rfl := hms ⟨0, lt0⟩ E hE _ _ h0 h0'
  rw [hv, hv']

/-- A call: the uniqueness half of the totality that `Hyp` carries. -/
theorem sv_call {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (f : Name)
    (ps : List (Param S)) (B : Body S) (τ : Ty S) (i : Nat)
    (hi : P[i]? = some (.func none τ f ps B)) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.call (DR := DR) (Γ := Γ) f ps B τ i hi) := by
  intro ms hms E hE v v' ⟨vs, ha, hvs, hb⟩ ⟨vs', ha', _, hb'⟩
  obtain rfl := hms ⟨0, lt0⟩ E hE vs vs' ha ha'
  have hT : TotalT Pf (.func none τ f ps B) := hE.1.total _ (List.mem_of_getElem? hi)
  obtain ⟨w, _, _, hu⟩ := (hT : BodyTotal Pf ps B τ) vs hvs
  rw [hu v hb, hu v' hb']

/-- A use: the same, at the instance whose constraints the rule asks. -/
theorem sv_use {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (αs : List Name)
    (Qs : List (Constr S)) (ps : List (Param S)) (B : Body S) (τ : Ty S) (f : Name)
    (σs : List (Ty S)) (i : Nat) (hi : P[i]? = some (.func (some ⟨αs, Qs⟩) τ f ps B))
    (hlen : σs.length = αs.length) :
    PreservesSrc (SV Pf) (Sg := fsig S)
      (FForm.use (DR := DR) (Γ := Γ) αs Qs ps B τ f σs i hi hlen) := by
  intro ms hms E hE v v' ⟨_, vs, ha, hvs, hsem, hb⟩ ⟨_, vs', ha', _, _, hb'⟩
  obtain rfl := hms ⟨1, lt1⟩ E hE vs vs' ha ha'
  have hT : TotalT Pf (.func (some ⟨αs, Qs⟩) τ f ps B) := hE.1.total _ (List.mem_of_getElem? hi)
  obtain ⟨w, _, _, hu⟩ := hT (σs.map (Ty.subst E.1)) (by simpa using hlen) hsem vs hvs
  rw [hu v hb, hu v' hb']

theorem sv_req {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (ps : List (Param S))
    (rs : List (Req S)) (r : Expr S) (τ : Ty S) (j : Nat) (tq : Tm S)
    (hN : NTr P DR (.requires ps rs) tq) (hj : rs[j]? = some ⟨r, .sameAs, τ⟩) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.req (Γ := Γ) ps rs r τ j tq hN hj) := by
  intro ms hms E hE v v' ⟨vs, ha, hvs, hv⟩ ⟨vs', ha', _, hv'⟩
  obtain rfl := hms ⟨0, lt0⟩ E hE vs vs' ha ha'
  exact req_sv hE.1 hE.2 hN hj hvs hv hv'

theorem sv_conv {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S}
    (ps : List (Param S)) (rs : List (Req S)) (r : Expr S) (τ : Ty S) (j : Nat) (tq : Tm S)
    (hN : NTr P DR (.requires ps rs) tq) (hj : rs[j]? = some ⟨r, .convertibleTo, τ⟩) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.conv (Γ := Γ) ps rs r τ j tq hN hj) := by
  intro ms hms E hE v v' ⟨vs, ha, hvs, v₀, hv, e⟩ ⟨vs', ha', _, v₀', hv', e'⟩
  obtain rfl := hms ⟨0, lt0⟩ E hE vs vs' ha ha'
  rw [e, e', req_sv hE.1 hE.2 hN hj hvs hv hv']

/-- A call of an object: its fields and arguments are unique, and so, by the
totality of the call operator, is its value. -/
theorem sv_ocall {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
    (fs : List (Ty S × Name)) (τ : Ty S) (ps : List (Param S)) (B : Body S) (i : Nat)
    (hi : P[i]? = some (.struct none O fs (some ⟨τ, ps, B⟩))) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.ocall (DR := DR) (Γ := Γ) O fs τ ps B i hi) := by
  intro ms hms E hE v v' ⟨ws, vs, h0, h1, hws, hvs, hb⟩ ⟨ws', vs', h0', h1', _, _, hb'⟩
  cases hms ⟨0, lt0⟩ E hE _ _ h0 h0'
  obtain rfl := hms ⟨1, lt1⟩ E hE vs vs' h1 h1'
  have hT : TotalT Pf (.struct none O fs (some ⟨τ, ps, B⟩)) :=
    hE.1.total _ (List.mem_of_getElem? hi)
  obtain ⟨w, _, _, hu⟩ := hT ws vs hws hvs
  rw [hu v hb, hu v' hb']

theorem sv_ouse {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (O : Name)
    (σs : List (Ty S)) (αs : List Name) (Qs : List (Constr S)) (fs : List (Ty S × Name))
    (τ : Ty S) (ps : List (Param S)) (B : Body S) (i : Nat)
    (hi : P[i]? = some (.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)))
    (hlen : σs.length = αs.length) :
    PreservesSrc (SV Pf) (Sg := fsig S)
      (FForm.ouse (DR := DR) (Γ := Γ) O σs αs Qs fs τ ps B i hi hlen) := by
  intro ms hms E hE v v' ⟨ws, vs, h0, _, h2, hws, hvs, hsem, hb⟩ ⟨ws', vs', h0', _, h2', _, _, _, hb'⟩
  cases hms ⟨0, lt0⟩ E hE _ _ h0 h0'
  obtain rfl := hms ⟨2, lt2⟩ E hE vs vs' h2 h2'
  have hT : TotalT Pf (.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)) :=
    hE.1.total _ (List.mem_of_getElem? hi)
  obtain ⟨w, _, _, hu⟩ := hT (σs.map (Ty.subst E.1)) (by simpa using hlen) hsem ws vs hws hvs
  rw [hu v hb, hu v' hb']

/-- A binder: the body's domain is reached, since it asks nothing of the
values of the variables. -/
theorem sv_decl {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} (σ : Ty S)
    (x : Name) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.decl (P := P) (DR := DR) (Γ := Γ) σ x) := by
  intro ms hms E hE w w' ⟨v, h0, h1⟩ ⟨v', h0', h1'⟩
  obtain rfl := hms ⟨0, lt0⟩ E hE v v' h0 h0'
  exact hms ⟨1, lt1⟩ (E.1, (x, v) :: E.2) hE w w' h1 h1'

/-- A loop: the values after each step agree, by induction on the steps. -/
theorem sv_loop {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} {τ : Ty S}
    (i n x : Name) (hn : Γ.lookup n = some (.atom S.size)) (hx : Γ.lookup x = some τ) :
    PreservesSrc (SV Pf) (Sg := fsig S) (FForm.loop (P := P) (DR := DR) i n x hn hx) := by
  intro ms hms E hE v v' ⟨c, w, hc, hw0, hs, hv⟩ ⟨c', w', hc', hw0', hs', hv'⟩
  rw [hc] at hc'
  cases hc'
  have hw : ∀ k, k ≤ S.count c → w k = w' k := by
    intro k
    induction k with
    | zero => intro _; rw [hw0] at hw0'; exact Option.some.inj hw0'
    | succ k ih =>
      intro hk
      have e := ih (by omega)
      have h1 := hs' k (by omega)
      rw [← e] at h1
      exact hms ⟨0, lt0⟩ (E.1, (i, .atom (S.index k)) :: (x, w k) :: E.2) hE _ _ (hs k (by omega)) h1
  rw [hv, hv', hw _ (Nat.le_refl _)]

/-- **Every form of FJlt preserves single-valuedness**, at the domain `svDom`. -/
theorem fjlt_singleValued : ∀ {s : FSort S} (φ : FForm s), PreservesSrc (SV Pf) (Sg := fsig S) φ := by
  intro s φ
  cases φ with
  | var x hl => exact sv_var x hl
  | const c => exact sv_const c
  | un u => exact fun ms hms E hE => strict_sv (unOp u) ms E (fun j => hms j E hE)
  | bin o => exact fun ms hms E hE => strict_sv (binOp o) ms E (fun j => hms j E hE)
  | pbin o => exact fun ms hms E hE => strict_sv (pbinOp o) ms E (fun j => hms j E hE)
  | cond =>
    intro _ hms E hE
    exact cond_sv _ _ _ E (hms ⟨0, lt0⟩ E hE) (hms ⟨1, lt1⟩ E hE) (hms ⟨2, lt2⟩ E hE)
  | cast τ' τ hc => exact sv_cast τ' τ hc
  | call f ps B τ i hi => exact sv_call f ps B τ i hi
  | use αs Qs ps B τ f σs i hi hlen => exact sv_use αs Qs ps B τ f σs i hi hlen
  | req ps rs r τ j tq hN hj => exact sv_req ps rs r τ j tq hN hj
  | conv ps rs r τ j tq hN hj => exact sv_conv ps rs r τ j tq hN hj
  | ocall O fs τ ps B i hi => exact sv_ocall O fs τ ps B i hi
  | ouse O σs αs Qs fs τ ps B i hi hlen => exact sv_ouse O σs αs Qs fs τ ps B i hi hlen
  | agg =>
    intro ms hms E hE v v' ⟨vs, h0, hv⟩ ⟨vs', h0', hv'⟩
    rw [hv, hv', hms ⟨0, lt0⟩ E hE _ _ h0 h0']
  | mem O fs c y τ k hd hτ hk =>
    exact fun ms hms E hE => memRule_sv hE.1.uniq _ y _ E (hms ⟨0, lt0⟩ E hE)
  | memUse O σs h fs c y τ k hd hlen hτ hk =>
    exact fun ms hms E hE => memRule_sv hE.1.uniq _ y _ E (hms ⟨0, lt0⟩ E hE)
  | anil =>
    intro _ _ _ _ v v' hv hv'
    exact (show v = [] from hv).trans (show v' = [] from hv').symm
  | acons =>
    intro ms hms E hE vs vs' ⟨v, us, h0, h1, hv⟩ ⟨v', us', h0', h1', hv'⟩
    rw [hv, hv', hms ⟨0, lt0⟩ E hE _ _ h0 h0', hms ⟨1, lt1⟩ E hE _ _ h1 h1']
  | assign => exact fun _ hms E hE => hms ⟨0, lt0⟩ E hE
  | sIte =>
    intro _ hms E hE
    exact cond_sv _ _ _ E (hms ⟨0, lt0⟩ E hE) (hms ⟨1, lt1⟩ E hE) (hms ⟨2, lt2⟩ E hE)
  | decl σ x => exact sv_decl σ x
  | ret => exact fun _ hms E hE => hms ⟨0, lt0⟩ E hE
  | branch =>
    intro _ hms E hE
    exact cond_sv _ _ _ E (hms ⟨0, lt0⟩ E hE) (hms ⟨1, lt1⟩ E hE) (hms ⟨2, lt2⟩ E hE)
  | loop i n x hn hx => exact sv_loop i n x hn hx
  | _ => exact fun _ _ _ _ _ _ _ _ => rfl

/-- **Every term of FJlt is single-valued** on the domain `svDom`, by
Theorem `closure`. -/
theorem fjlt_sv_all {s : FSort S} (t : Term (fsig S) s) : SV Pf s ((fsrc Pf).eval t) :=
  singleValued_all (Src := fsrc Pf) (svDom Pf) fjlt_singleValued t

/-- **Single-valuedness from admission.**  In an admitted program, a term at
a sort whose declarations are among the program's has at most one value at an
environment where the constraints of the records in scope hold by their
meaning. -/
theorem fjlt_sv_admitted (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {s : FSort S} (hs : ∀ d, d ∈ s.decls → d ∈ p.decls) (t : Term (fsig S) s) (E : FEnv S)
    (hR : ∀ Q a, (Q, a) ∈ s.recs → Sem p.decls (Q.subst E.1)) :
    ∀ v v', (fsrc p.decls).eval t E v → (fsrc p.decls).eval t E v' → v = v' :=
  have H := program_hyp p had
  fjlt_sv_all t E ⟨⟨hs, H.uniq, H.coh, H.wf, fun d h => H.total d (hs d h)⟩, hR⟩

/-! ### Definedness fails at the sorts of `fsig`

The sorts of `fsig` carry no type, so a part of a strict form may evaluate to
an object, where the operation has no value. -/

/-- Domain for definedness: the variables agree with the context. -/
def dDom (Pf : List (Decl S)) : (fsig S).Srt → FEnv S → Prop
  | .expr _ _ Γ, E => Agree Pf E.2 Γ
  | .args _ _ Γ, E => Agree Pf E.2 Γ
  | .step _ _ Γ, E => Agree Pf E.2 Γ
  | .body _ _ Γ, E => Agree Pf E.2 Γ
  | _, _ => True

abbrev DF (Pf : List (Decl S)) := Defined (Src := fsrc Pf) (dDom Pf) (fun _ _ _ => True)

/-- **The wrong shape at `un`.**  `Defined` is not preserved at `un`, at any
domain containing the empty environment at the empty context: a part whose
only value is an empty tuple meets it, and `⊖` has no value there. -/
theorem df_un_fails {P : List (Decl S)} {DR : List (Constr S × TVar)} (u : S.USym) :
    ¬ PreservesSrc (DF Pf) (Sg := fsig S) (FForm.un (P := P) (DR := DR) (Γ := []) u) := by
  intro h
  have hpart : ∀ j : Fin 1, DF Pf ((fsig S).part (FForm.un (P := P) (DR := DR) (Γ := []) u) j)
      (fun _ v => v = (.tuple [] : Value S)) :=
    fun _ _ _ => ⟨.tuple [], rfl, trivial⟩
  obtain ⟨v, ⟨vs, hvs, hop⟩, _⟩ := h (fun _ _ v => v = .tuple []) hpart ([], [])
    (show Agree Pf [] [] from fun _ _ hl => nomatch hl)
  have h0 : vs 0 = .tuple [] := hvs 0
  simp [unOp, h0] at hop

end SingleValuedF

end Jlt.Criteria
