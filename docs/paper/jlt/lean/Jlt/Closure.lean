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
Total of `sections/a-rules.tex`) where every form is.  Theorem
`transcription` is its instance at a second source over the same values, the
standard: where every form transcribes it, the rules' values are the
standard's.  A form may bind: the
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

/-! ### A selection of forms

A grammar as a selection of the forms of a signature: the same sorts, the
forms that `keep` admits.  A term over the selection is a term over the
signature (`Term.embed`), with the same evaluation and translation; so each
instance of `closure` holds of the terms over the selection where every
selected form has the property, whatever the forms left out. -/

section Select
variable (keep : {s : Sg.Srt} → Sg.Form s → Prop)

/-- The signature of the forms that `keep` selects. -/
def Sig.select : Sig where
  Srt := Sg.Srt
  Form := fun s => {φ : Sg.Form s // keep φ}
  arity := fun φ => Sg.arity φ.1
  part := fun φ j => Sg.part φ.1 j

/-- The source on the selection: the rules of the selected forms. -/
def Source.select (Src : Source Sg) : Source (Sig.select keep) :=
  ⟨Src.Env, Src.Val, fun φ ms => Src.rule φ.1 ms⟩

/-- The clauses of the selected forms. -/
def Clauses.select (C : Clauses Sg) : Clauses (Sig.select keep) :=
  ⟨C.Out, fun φ ts => C.cl φ.1 ts⟩

/-- The reading of the selection: that of the signature. -/
def Reading.select {Src : Source Sg} {C : Clauses Sg} {TE : Type} (R : Reading Src C TE) :
    Reading (Src.select keep) (C.select keep) TE :=
  ⟨R.env, R.out⟩

/-- A term over the selection, as a term over the signature. -/
def Term.embed : {s : Sg.Srt} → Term (Sig.select keep) s → Term Sg s
  | _, .node φ args => .node φ.1 (fun j => Term.embed (args j))

theorem eval_embed (Src : Source Sg) :
    ∀ {s : Sg.Srt} (t : Term (Sig.select keep) s), (Src.select keep).eval t = Src.eval (t.embed keep)
  | _, .node φ args => by
    simp only [Source.eval, Term.embed]
    exact congrArg (Src.rule φ.1) (funext fun j => eval_embed Src (args j))

theorem tr_embed (C : Clauses Sg) :
    ∀ {s : Sg.Srt} (t : Term (Sig.select keep) s), (C.select keep).tr t = C.tr (t.embed keep)
  | _, .node φ args => by
    simp only [Clauses.tr, Term.embed]
    exact congrArg (C.cl φ.1) (funext fun j => tr_embed C (args j))

variable {keep}

/-- **Closure over a selection**: a property that every selected form
preserves holds of every term over the selection. -/
theorem closure_select {Src : Source Sg} {C : Clauses Sg}
    (P : (s : Sg.Srt) → (Src.Env → Src.Val s → Prop) → C.Out s → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → Preserves P φ)
    {s : Sg.Srt} (t : Term (Sig.select keep) s) : P s (Src.eval (t.embed keep)) (C.tr (t.embed keep)) := by
  rw [← eval_embed keep Src t, ← tr_embed keep C t]
  exact closure (Src := Src.select keep) (C := C.select keep) P (fun φ => h φ.1 φ.2) t

theorem closure_src_select {Src : Source Sg} (Q : (s : Sg.Srt) → (Src.Env → Src.Val s → Prop) → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → PreservesSrc Q φ) {s : Sg.Srt}
    (t : Term (Sig.select keep) s) : Q s (Src.eval (t.embed keep)) :=
  closure_select (C := Clauses.unit Sg) (fun s m _ => Q s m) (fun φ hk ms _ hj => h φ hk ms hj) t

theorem adequacy_select {Src : Source Sg} {C : Clauses Sg} {TE : Type} (R : Reading Src C TE)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → Adequate R φ) {s : Sg.Srt}
    (t : Term (Sig.select keep) s) : Agrees R s (Src.eval (t.embed keep)) (C.tr (t.embed keep)) :=
  closure_select (Agrees R) h t

theorem singleValued_select {Src : Source Sg} (D : (s : Sg.Srt) → Src.Env → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → PreservesSrc (SingleValued D) φ) {s : Sg.Srt}
    (t : Term (Sig.select keep) s) : SingleValued D s (Src.eval (t.embed keep)) :=
  closure_src_select _ h t

theorem defined_select {Src : Source Sg} (D : (s : Sg.Srt) → Src.Env → Prop)
    (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → PreservesSrc (Defined D Rg) φ) {s : Sg.Srt}
    (t : Term (Sig.select keep) s) : Defined D Rg s (Src.eval (t.embed keep)) :=
  closure_src_select _ h t

end Select

/-! ### What criteria (C3) and (C4) ask of one form

At most one value on the domain `D₁`, a value in the range `Rg` on the domain
`D₂`, and agreement with the clause.  Two domains, since a binder may need
less of an environment for one value than for a value. -/

section FormOK
variable {Src : Source Sg} {C : Clauses Sg} {TE : Type}

/-- The three per-form properties of criteria (C3) and (C4) at the form `φ`. -/
structure FormOK (R : Reading Src C TE) (D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop)
    (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop) {s : Sg.Srt} (φ : Sg.Form s) : Prop where
  one : PreservesSrc (SingleValued D₁) φ
  val : PreservesSrc (Defined D₂ Rg) φ
  agree : Adequate R φ

/-- What the three give a term: at most one value, a value, so exactly one
where the domain of a value is in that of one value, and agreement. -/
structure TermOK (R : Reading Src C TE) (D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop)
    (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop) (s : Sg.Srt)
    (m : Src.Env → Src.Val s → Prop) (o : C.Out s) : Prop where
  one : SingleValued D₁ s m
  val : Defined D₂ Rg s m
  total : Total D₂ s m
  agree : Agrees R s m o

theorem termOK_of {R : Reading Src C TE} {D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop}
    {Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop} (hD : ∀ s η, D₂ s η → D₁ s η) {s : Sg.Srt}
    {m : Src.Env → Src.Val s → Prop} {o : C.Out s} (h1 : SingleValued D₁ s m)
    (h2 : Defined D₂ Rg s m) (h3 : Agrees R s m o) : TermOK R D₁ D₂ Rg s m o :=
  ⟨h1, h2, fun η hη => let ⟨v, hv, _⟩ := h2 η hη; ⟨v, hv, fun v' hv' => h1 η (hD s η hη) v' v hv' hv⟩,
    h3⟩

/-- **Criteria (C3) and (C4), form by form, give every term**: if every form is
`FormOK`, every term has at most one value, a value, exactly one, and agrees
with its translation. -/
theorem formOK_all (R : Reading Src C TE) (D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop)
    (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop) (hD : ∀ s η, D₂ s η → D₁ s η)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), FormOK R D₁ D₂ Rg φ) {s : Sg.Srt} (t : Term Sg s) :
    TermOK R D₁ D₂ Rg s (Src.eval t) (C.tr t) :=
  termOK_of hD (singleValued_all D₁ (fun φ => (h φ).one) t) (defined_all D₂ Rg (fun φ => (h φ).val) t)
    (adequacy R (fun φ => (h φ).agree) t)

/-- The same over a selection: `FormOK` asked only of the selected forms. -/
theorem formOK_select {keep : {s : Sg.Srt} → Sg.Form s → Prop} (R : Reading Src C TE)
    (D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop) (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop)
    (hD : ∀ s η, D₂ s η → D₁ s η) (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → FormOK R D₁ D₂ Rg φ)
    {s : Sg.Srt} (t : Term (Sig.select keep) s) :
    TermOK R D₁ D₂ Rg s (Src.eval (t.embed keep)) (C.tr (t.embed keep)) :=
  termOK_of hD (singleValued_select D₁ (fun φ hk => (h φ hk).one) t)
    (defined_select D₂ Rg (fun φ hk => (h φ hk).val) t) (adequacy_select R (fun φ hk => (h φ hk).agree) t)

end FormOK

/-! ### Transcription

The rules and the standard as two sources over one signature, with the same
environments and values: `Src`, whose rule for a form is the rule written
down, and `Src.withRule std`, whose rule is the standard's `std`.  The
standard enters as an abstract source: that its value of a form is given from
the evaluations of its parts is the hypothesis, and that each form transcribes
(`Transcribes`) is argued on paper, form by form, not mechanised.  Where it
does, every value of the rules is the standard's (`transcription`), and where
the rules give a value and the standard at most one, the two are equal
(`transcription_agree`), and the standard is total (`transcription_total`).
Form by form, a form meets (C3) and (C4) by the standard where it does by
the rules (`formOK_std`), agreement on the domain of a value. -/

section Transcription
variable {Src : Source Sg}

/-- A rule for each form, over the environments and values of `Src`. -/
abbrev Source.Rules (Src : Source Sg) : Type :=
  {s : Sg.Srt} → (φ : Sg.Form s) →
    ((j : Fin (Sg.arity φ)) → Src.Env → Src.Val (Sg.part φ j) → Prop) → Src.Env → Src.Val s → Prop

/-- The source with the environments and values of `Src` and the rules `std`. -/
def Source.withRule (Src : Source Sg) (std : Src.Rules) : Source Sg := ⟨Src.Env, Src.Val, std⟩

/-- The form `φ` transcribes the standard `std`: its rule gives a value only
where the standard gives it, wherever the standard gives the parts the values
that the premises state. -/
def Transcribes (std : Src.Rules) {s : Sg.Srt} (φ : Sg.Form s) : Prop :=
  ∀ ms ms' : (j : Fin (Sg.arity φ)) → Src.Env → Src.Val (Sg.part φ j) → Prop,
    (∀ j η v, ms j η v → ms' j η v) → ∀ η v, Src.rule φ ms η v → std φ ms' η v

/-- The standard as clauses: the target object of a term is its standard
evaluation. -/
def Source.stdClauses (Src : Source Sg) (std : Src.Rules) : Clauses Sg :=
  ⟨fun s => Src.Env → Src.Val s → Prop, std⟩

/-- **Proposition (Transcription)** (`prop:jlt:transcription`), as an
induction: if every form transcribes the standard, every value of a term by
the rules is its value by the standard.  The induction is Theorem `closure`,
with the standard's evaluation as the clauses (Lemma Compositional). -/
theorem transcription (std : Src.Rules) (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), Transcribes std φ)
    {s : Sg.Srt} (t : Term Sg s) : ∀ η v, Src.eval t η v → (Src.withRule std).eval t η v := by
  rw [Clauses.tr_unique (Src.stdClauses std) (Src.withRule std).eval (fun _ _ => rfl) t]
  exact closure (Src := Src) (C := Src.stdClauses std) (fun _ m o => ∀ η v, m η v → o η v)
    (fun φ ms ts hj => h φ ms ts hj) t

/-- An evaluation `m` within an evaluation `m'` that has at most one value
is equal to it where `m` has a value. -/
theorem agree_of_sub (D : (s : Sg.Srt) → Src.Env → Prop) {s : Sg.Srt}
    {m m' : Src.Env → Src.Val s → Prop} (hsub : ∀ η v, m η v → m' η v)
    (hd : Defined D (fun _ _ _ => True) s m) (hs : SingleValued D s m') :
    ∀ η, D s η → ∀ v, m' η v ↔ m η v := by
  intro η hη v
  refine ⟨fun hv => ?_, hsub η v⟩
  obtain ⟨u, hu, _⟩ := hd η hη
  rw [hs η hη v u hv (hsub η u hu)]
  exact hu

/-- **Proposition (Transcription)** (`prop:jlt:transcription`), the
agreement: where moreover the rules give a term a value on the domain `D` and
the standard at most one, the two evaluations are equal on `D`. -/
theorem transcription_agree (std : Src.Rules)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), Transcribes std φ) (D : (s : Sg.Srt) → Src.Env → Prop)
    {s : Sg.Srt} (t : Term Sg s) (hd : Defined D (fun _ _ _ => True) s (Src.eval t))
    (hs : SingleValued D s ((Src.withRule std).eval t)) :
    ∀ η, D s η → ∀ v, (Src.withRule std).eval t η v ↔ Src.eval t η v :=
  agree_of_sub D (transcription std h t) hd hs

/-- An evaluation within one with at most one value, with a value, makes
the latter total. -/
theorem total_of_sub (D : (s : Sg.Srt) → Src.Env → Prop) {s : Sg.Srt}
    {m m' : Src.Env → Src.Val s → Prop} (hsub : ∀ η v, m η v → m' η v)
    (hd : Defined D (fun _ _ _ => True) s m) (hs : SingleValued D s m') : Total D s m' :=
  (total_iff D s m').2 ⟨fun η hη => let ⟨v, hv, _⟩ := hd η hη; ⟨v, hsub η v hv, trivial⟩, hs⟩

/-- The corollary: there the standard is total. -/
theorem transcription_total (std : Src.Rules)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), Transcribes std φ) (D : (s : Sg.Srt) → Src.Env → Prop)
    {s : Sg.Srt} (t : Term Sg s) (hd : Defined D (fun _ _ _ => True) s (Src.eval t))
    (hs : SingleValued D s ((Src.withRule std).eval t)) : Total D s ((Src.withRule std).eval t) :=
  total_of_sub D (transcription std h t) hd hs

variable {keep : {s : Sg.Srt} → Sg.Form s → Prop}

/-- **Transcription over a selection**: if every selected form transcribes
the standard, every value of a term over the selection by the rules is its
value by the standard. -/
theorem transcription_select (std : Src.Rules)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → Transcribes std φ) {s : Sg.Srt}
    (t : Term (Sig.select keep) s) :
    ∀ η v, Src.eval (t.embed keep) η v → (Src.withRule std).eval (t.embed keep) η v := by
  rw [← eval_embed keep Src t, ← eval_embed keep (Src.withRule std) t]
  exact transcription (Src := Src.select keep) (fun φ ms => std φ.1 ms)
    (fun φ ms ms' hj => h φ.1 φ.2 ms ms' hj) t

/-- The agreement over a selection. -/
theorem transcription_agree_select (std : Src.Rules)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → Transcribes std φ)
    (D : (s : Sg.Srt) → Src.Env → Prop) {s : Sg.Srt} (t : Term (Sig.select keep) s)
    (hd : Defined D (fun _ _ _ => True) s (Src.eval (t.embed keep)))
    (hs : SingleValued D s ((Src.withRule std).eval (t.embed keep))) :
    ∀ η, D s η → ∀ v, (Src.withRule std).eval (t.embed keep) η v ↔ Src.eval (t.embed keep) η v :=
  agree_of_sub D (transcription_select std h t) hd hs

/-- The totality of the standard over a selection. -/
theorem transcription_total_select (std : Src.Rules)
    (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → Transcribes std φ)
    (D : (s : Sg.Srt) → Src.Env → Prop) {s : Sg.Srt} (t : Term (Sig.select keep) s)
    (hd : Defined D (fun _ _ _ => True) s (Src.eval (t.embed keep)))
    (hs : SingleValued D s ((Src.withRule std).eval (t.embed keep))) :
    Total D s ((Src.withRule std).eval (t.embed keep)) :=
  total_of_sub D (transcription_select std h t) hd hs

/-! #### A form meets (C3) and (C4) where its rules do

The step of **Proposition (Transcription)** (`prop:jlt:transcription`) from
the rules to the standard, form by form.  Of the standard, two hypotheses,
both argued on paper: the form transcribes it (`Transcribes`), and it has at
most one value where the parts have (`PreservesSrc (SingleValued D₁)` of
`Src.withRule std`).  At most one value and a value carry over as they stand.
Agreement carries over only at environments of the domain `D₂` and where the
parts have at most one value and a value: elsewhere the standard may give a
value that the rules do not, and of such a value the clause says nothing.
Hence `AdequateOn` and `FormOKOn` in place of `Adequate` and `FormOK`. -/

variable {C : Clauses Sg} {TE : Type}

/-- The reading restricted to the domain `D`: it relates only environments
of `D`. -/
def Reading.on (R : Reading Src C TE) (D : (s : Sg.Srt) → Src.Env → Prop) : Reading Src C TE :=
  ⟨fun s η ρ => D s η ∧ R.env s η ρ, R.out⟩

/-- The reading of `Src` as one of `Src.withRule std`: it relates
environments, values and target objects, which the rules do not change. -/
def Reading.withRule (R : Reading Src C TE) (std : Src.Rules) : Reading (Src.withRule std) C TE :=
  ⟨R.env, R.out⟩

/-- **Definition Adequate** where the parts have at most one value on `D₁`
and a value in `Rg` on `D₂`, with agreement asked on `D₂` only. -/
def AdequateOn (R : Reading Src C TE) (D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop)
    (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop) {s : Sg.Srt} (φ : Sg.Form s) : Prop :=
  ∀ (ms : (j : Fin (Sg.arity φ)) → Src.Env → Src.Val (Sg.part φ j) → Prop)
    (ts : (j : Fin (Sg.arity φ)) → C.Out (Sg.part φ j)),
    (∀ j, SingleValued D₁ (Sg.part φ j) (ms j) ∧ Defined D₂ Rg (Sg.part φ j) (ms j) ∧
      Agrees R (Sg.part φ j) (ms j) (ts j)) →
    Agrees (R.on D₂) s (Src.rule φ ms) (C.cl φ ts)

/-- `FormOK` with `AdequateOn` for `Adequate`. -/
structure FormOKOn (R : Reading Src C TE) (D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop)
    (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop) {s : Sg.Srt} (φ : Sg.Form s) : Prop where
  one : PreservesSrc (SingleValued D₁) φ
  val : PreservesSrc (Defined D₂ Rg) φ
  agree : AdequateOn R D₁ D₂ Rg φ

/-- `FormOKOn` is weaker than `FormOK`. -/
theorem FormOK.on {R : Reading Src C TE} {D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop}
    {Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop} {s : Sg.Srt} {φ : Sg.Form s}
    (h : FormOK R D₁ D₂ Rg φ) : FormOKOn R D₁ D₂ Rg φ :=
  ⟨h.one, h.val, fun ms ts hj η ρ hρ => h.agree ms ts (fun j => (hj j).2.2) η ρ hρ.2⟩

/-- **Proposition (Transcription)** (`prop:jlt:transcription`), the step "a
form meets (C3) and (C4) where its rules do": a form `FormOK` by the rules,
that transcribes the standard (hypothesis `ht`, argued on paper), where the
standard has at most one value (hypothesis `hs`, argued on paper), is
`FormOKOn` by the standard. -/
theorem formOK_std {R : Reading Src C TE} {D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop}
    {Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop} (hD : ∀ s η, D₂ s η → D₁ s η)
    (std : Src.Rules) {s : Sg.Srt} {φ : Sg.Form s} (h : FormOK R D₁ D₂ Rg φ)
    (ht : Transcribes std φ) (hs : PreservesSrc (Src := Src.withRule std) (SingleValued D₁) φ) :
    FormOKOn (R.withRule std) D₁ D₂ Rg φ where
  one := hs
  val := fun ms hms η hη =>
    let ⟨v, hv, hr⟩ := h.val ms hms η hη
    ⟨v, ht ms ms (fun _ _ _ x => x) η v hv, hr⟩
  agree := fun ms ts hj η ρ ⟨hη, hρ⟩ v hv => by
    obtain ⟨u, hu, _⟩ := h.val ms (fun j => (hj j).2.1) η hη
    have hvu : v = u :=
      hs ms (fun j => (hj j).1) η (hD s η hη) v u hv (ht ms ms (fun _ _ _ x => x) η u hu)
    subst hvu
    exact h.agree ms ts (fun j => (hj j).2.2) η ρ hρ v hu

/-- The corollary at terms: if every form is `FormOK` by the rules,
transcribes the standard, and the standard has at most one value where the
parts have, every term by the standard has at most one value, a value,
exactly one, and agrees with its translation on `D₂`. -/
theorem formOK_std_all (R : Reading Src C TE) (D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop)
    (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop) (hD : ∀ s η, D₂ s η → D₁ s η)
    (std : Src.Rules) (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), FormOK R D₁ D₂ Rg φ)
    (ht : ∀ {s : Sg.Srt} (φ : Sg.Form s), Transcribes std φ)
    (hs : ∀ {s : Sg.Srt} (φ : Sg.Form s), PreservesSrc (Src := Src.withRule std) (SingleValued D₁) φ)
    {s : Sg.Srt} (t : Term Sg s) :
    TermOK ((R.withRule std).on D₂) D₁ D₂ Rg s ((Src.withRule std).eval t) (C.tr t) := by
  have h1 := singleValued_all (Src := Src.withRule std) D₁ hs t
  have h2 := defined_all (Src := Src.withRule std) D₂ Rg
    (fun φ => (formOK_std hD std (h φ) (ht φ) (hs φ)).val) t
  have hd := defined_all D₂ Rg (fun φ => (h φ).val) t
  refine termOK_of (R := (R.withRule std).on D₂) (o := C.tr _) hD h1 h2 fun η ρ ⟨hη, hρ⟩ v hv => ?_
  have he := transcription_agree std ht D₂ t
    (fun η hη => let ⟨v, hv, _⟩ := hd η hη; ⟨v, hv, trivial⟩)
    (fun η hη => h1 η (hD s η hη)) η hη v
  exact adequacy R (fun φ => (h φ).agree) t η ρ hρ v (he.1 hv)

/-- The same over a selection: the three hypotheses asked only of the
selected forms. -/
theorem formOK_std_select (R : Reading Src C TE) (D₁ D₂ : (s : Sg.Srt) → Src.Env → Prop)
    (Rg : (s : Sg.Srt) → Src.Env → Src.Val s → Prop) (hD : ∀ s η, D₂ s η → D₁ s η)
    (std : Src.Rules) (h : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → FormOK R D₁ D₂ Rg φ)
    (ht : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ → Transcribes std φ)
    (hs : ∀ {s : Sg.Srt} (φ : Sg.Form s), keep φ →
      PreservesSrc (Src := Src.withRule std) (SingleValued D₁) φ)
    {s : Sg.Srt} (t : Term (Sig.select keep) s) :
    TermOK ((R.withRule std).on D₂) D₁ D₂ Rg s ((Src.withRule std).eval (t.embed keep))
      (C.tr (t.embed keep)) := by
  have h1 := singleValued_select (Src := Src.withRule std) D₁ hs t
  have h2 := defined_select (Src := Src.withRule std) D₂ Rg
    (fun φ hk => (formOK_std hD std (h φ hk) (ht φ hk) (hs φ hk)).val) t
  have hd := defined_select D₂ Rg (fun φ hk => (h φ hk).val) t
  refine termOK_of (R := (R.withRule std).on D₂) (o := C.tr _) hD h1 h2 fun η ρ ⟨hη, hρ⟩ v hv => ?_
  have he := transcription_agree_select std ht D₂ t
    (fun η hη => let ⟨v, hv, _⟩ := hd η hη; ⟨v, hv, trivial⟩)
    (fun η hη => h1 η (hD s η hη)) η hη v
  exact adequacy_select R (fun φ hk => (h φ hk).agree) t η ρ hρ v (he.1 hv)

end Transcription

/-! ### Clauses and readings on a refinement

The clause and the reading of a refined form are those of the form it
refines, so a per-form property of the form transports to its refinements. -/

section RefineCl
variable (Ann : Sg.Srt → Type)
  (Ok : {s : Sg.Srt} → (φ : Sg.Form s) → Ann s → ((j : Fin (Sg.arity φ)) → Ann (Sg.part φ j)) → Prop)

/-- The clauses on the refinement: those of the forms refined. -/
def Clauses.refine (C : Clauses Sg) : Clauses (Sig.refine Ann Ok) :=
  ⟨fun sa => C.Out sa.1, fun φ ts => C.cl φ.1.1 ts⟩

/-- The reading on the refinement: that of the sorts refined. -/
def Reading.refine {Src : Source Sg} {C : Clauses Sg} {TE : Type} (R : Reading Src C TE) :
    Reading (Src.refine Ann Ok) (C.refine Ann Ok) TE :=
  ⟨fun sa => R.env sa.1, fun sa => R.out sa.1⟩

theorem tr_erase (C : Clauses Sg) :
    ∀ {sa : (Sig.refine Ann Ok).Srt} (t : Term (Sig.refine Ann Ok) sa),
      (C.refine Ann Ok).tr t = C.tr (Term.erase Ann Ok t)
  | _, .node φ args => by
    simp only [Clauses.tr, Term.erase]
    exact congrArg (C.cl φ.1.1) (funext fun j => tr_erase C (args j))

variable {Ann Ok}

/-- A property of evaluations preserved by a form is preserved by each of its
refinements, read at the sort refined. -/
theorem PreservesSrc.refine {Src : Source Sg} {Q : (s : Sg.Srt) → (Src.Env → Src.Val s → Prop) → Prop}
    {s : Sg.Srt} {φ : Sg.Form s} (h : PreservesSrc Q φ) {a : Ann s}
    (φ' : (Sig.refine Ann Ok).Form ⟨s, a⟩) (e : φ'.1.1 = φ) :
    PreservesSrc (Src := Src.refine Ann Ok) (fun sa m => Q sa.1 m) φ' := by
  subst e; exact h

/-- An adequate form has adequate refinements. -/
theorem Adequate.refine {Src : Source Sg} {C : Clauses Sg} {TE : Type} {R : Reading Src C TE}
    {s : Sg.Srt} {φ : Sg.Form s} (h : Adequate R φ) {a : Ann s}
    (φ' : (Sig.refine Ann Ok).Form ⟨s, a⟩) (e : φ'.1.1 = φ) : Adequate (R.refine Ann Ok) φ' := by
  subst e; exact h

end RefineCl

end Jlt.Closure
