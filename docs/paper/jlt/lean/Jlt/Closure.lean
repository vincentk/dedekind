/-!
# The criteria

The generic statement of Definitions (Form), (clauses), (Translation), Lemma
(Compositional) and Definition (Adequate) of `sections/2-jlt.tex`: terms
over a signature of forms with sorts, the source's evaluation given form by
form, a clause per form, a reading of the target at each sort, and Theorem
`closure`: a property that every form preserves holds of every term, the
induction that the terms give as the free algebra.  Theorem `adequacy` is
its instance at agreement: where every clause is adequate, the compositional
translation agrees with the source's evaluation.  Its instances on the source
alone are that every term is defined, single-valued, and total (Definition
Total of `sections/a-rules.tex`) where every form is.  A form may bind: the
environment of a part may differ from that of the form.  The target enters
only through the reading, whose environments are a parameter: this module
knows no grammar and no target, and imports nothing.
-/

set_option autoImplicit false

namespace Jlt.Closure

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

/-- How the target reads the source at each sort, with target environments
in `TE`: the target environments that stand for a source environment, and
`out s η ρ o v`: at `ρ`, the target object `o` stands for the value `v`. -/
structure Reading (Src : Source Sg) (C : Clauses Sg) (TE : Type) where
  env : Sg.Srt → Src.Env → TE → Prop
  out : (s : Sg.Srt) → Src.Env → TE → C.Out s → Src.Val s → Prop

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
term's evaluation and translation: the induction of Theorem C (Initiality) of
Appendix A (`thm:initial`, Equation `eq:induction`). -/
theorem closure (P : (s : Sg.Srt) → (Src.Env → Src.Val s → Prop) → C.Out s → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), Preserves P φ) :
    ∀ {s : Sg.Srt} (t : Term Sg s), P s (Src.eval t) (C.tr t)
  | _, .node φ args => h φ _ _ (fun j => closure P h (args j))

end Closure

section Generic
variable {Src : Source Sg} {C : Clauses Sg} {TE : Type} (R : Reading Src C TE)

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

/-- **Theorem (Meaning, Rule 2)** (`thm:jlt:sufficient`), as an induction:
if every clause is adequate, the translation of every term agrees with its
evaluation. -/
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

/-- **Theorem (Defined, Rule 3)** (`cor:stddefined`), as an induction: if
every form preserves being defined, every term is. -/
theorem defined_all (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), PreservesSrc (Defined D Rg) φ) {s : Sg.Srt}
    (t : Term Sg s) : Defined D Rg s (Src.eval t) :=
  closure_src _ h t

/-- **Theorem (One value, Rule 1)** (`thm:jlt:onevalue`), as an induction:
if every form preserves having at most one value, every term has. -/
theorem singleValued_all (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), PreservesSrc (SingleValued D) φ)
    {s : Sg.Srt} (t : Term Sg s) : SingleValued D s (Src.eval t) :=
  closure_src _ h t

/-- **Corollary (Total)** (`cor:jlt:total`), as an induction: if every form
preserves totality, every term is total. -/
theorem total_all (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), PreservesSrc (Total D) φ)
    {s : Sg.Srt} (t : Term Sg s) : Total D s (Src.eval t) :=
  closure_src _ h t

end Instances

/-! ### A refinement of a signature

Each sort with an annotation, each form with annotations of its parts that a
side condition admits; the rule of a form is that of the form it refines, so
the evaluation of a term is that of the term it erases to (`eval_erase`). -/

section Refine
variable (Ann : Sg.Srt → Type)
  (Ok : {s : Sg.Srt} → (φ : Sg.Form s) → Ann s → ((j : Fin (Sg.arity φ)) → Ann (Sg.part φ j)) → Prop)

/-- The refinement of `Sg` by the annotations `Ann` and the side condition
`Ok`. -/
def Sig.refine : Sig where
  Srt := (s : Sg.Srt) × Ann s
  Form := fun sa =>
    {p : (φ : Sg.Form sa.1) × ((j : Fin (Sg.arity φ)) → Ann (Sg.part φ j)) // Ok p.1 sa.2 p.2}
  arity := fun φ => Sg.arity φ.1.1
  part := fun φ j => ⟨Sg.part φ.1.1 j, φ.1.2 j⟩

/-- The source on the refinement: the rule of the form refined. -/
def Source.refine (Src : Source Sg) : Source (Sig.refine Ann Ok) where
  Env := Src.Env
  Val := fun sa => Src.Val sa.1
  rule := fun φ ms => Src.rule φ.1.1 ms

/-- A term of the refinement, its annotations forgotten. -/
def Term.erase : {sa : (Sig.refine Ann Ok).Srt} → Term (Sig.refine Ann Ok) sa → Term Sg sa.1
  | _, .node φ args => .node φ.1.1 (fun j => Term.erase (args j))

/-- The evaluation of a term of the refinement is that of its erasure. -/
theorem eval_erase (Src : Source Sg) :
    ∀ {sa : (Sig.refine Ann Ok).Srt} (t : Term (Sig.refine Ann Ok) sa),
      (Src.refine Ann Ok).eval t = Src.eval (Term.erase Ann Ok t)
  | _, .node φ args => by
    simp only [Source.eval, Term.erase]
    exact congrArg (Src.rule φ.1.1) (funext fun j => eval_erase Src (args j))

end Refine

end Jlt.Closure
