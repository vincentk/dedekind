/-!
# Theorem Adequacy and Lemma Values, without templates

The C++ side: each form has the standard's value at values of its parts, or
none.  The System F side: terms are abstract, with the cited properties of
normal forms as hypotheses.  The clauses are arbitrary, so the theorems hold
for every adequate translation, and so for FJlt, their union.
-/

set_option autoImplicit false

namespace Jlt.Adequacy

/-- A signature: the forms that have a clause, each with its value parts. -/
structure Sig where
  Form : Type
  arity : Form → Nat

/-- A tree: a parameter of the enclosing definition, a call of a definition by
its place in the program, or a form with its value parts. -/
inductive Tree (S : Sig) : Type where
  | param : Nat → Tree S
  | call : Nat → (k : Nat) → (Fin k → Tree S) → Tree S
  | form : (φ : S.Form) → (Fin (S.arity φ) → Tree S) → Tree S

/-- A definition: its number of parameters and its body. -/
structure Defn (S : Sig) where
  params : Nat
  body : Tree S

/-- The standard's side: a value of a form at values of its value parts, or
`none` where the standard gives it no value or an effect. -/
structure Std (S : Sig) where
  Val : Type
  op : (φ : S.Form) → (Fin (S.arity φ) → Val) → Option Val

variable {S : Sig} {St : Std S}

/-- The value the standard gives a tree, at values `η` of the `p` parameters
of the enclosing definition, in the program `ds` (`[expr.call]`: a call
initialises the parameters with the arguments and evaluates the body). -/
inductive Eval (St : Std S) (ds : List (Defn S)) :
    (p : Nat) → (Fin p → St.Val) → Tree S → St.Val → Prop where
  | param {p : Nat} {η : Fin p → St.Val} {i : Nat} (h : i < p) :
      Eval St ds p η (.param i) (η ⟨i, h⟩)
  | form {p : Nat} {η : Fin p → St.Val} {φ : S.Form} {args : Fin (S.arity φ) → Tree S}
      {vs : Fin (S.arity φ) → St.Val} {v : St.Val} :
      (∀ j, Eval St ds p η (args j) (vs j)) → St.op φ vs = some v →
      Eval St ds p η (.form φ args) v
  | call {p : Nat} {η : Fin p → St.Val} {f k : Nat} {args : Fin k → Tree S}
      {vs : Fin k → St.Val} {d : Defn S} {v : St.Val} :
      (∀ j, Eval St ds p η (args j) (vs j)) → ds[f]? = some d →
      (h : d.params = k) → Eval St ds d.params (fun i => vs (Fin.cast h i)) d.body v →
      Eval St ds p η (.call f k args) v

/-- The side of System F, kept abstract.  `cl φ ts` is the clause of `φ` with
the terms `ts` in its holes; `call f k ts` is the name of definition `f`
applied to `ts`; `nf t` is the normal form of `t` (Theorem A); `img v` is the
image of a value, a constructor term. -/
structure Tgt (S : Sig) (St : Std S) where
  Tm : Type
  cl : (φ : S.Form) → (Fin (S.arity φ) → Tm) → Tm
  call : Nat → (k : Nat) → (Fin k → Tm) → Tm
  nf : Tm → Tm
  img : St.Val → Tm

/-- The image of a tree, with the terms `σ` for the parameters: by the
structural clauses, a parameter is its term, a call the definition's name
applied, a form its clause. -/
def image (T : Tgt S St) {p : Nat} (σ : Fin p → T.Tm) (dflt : T.Tm) : Tree S → T.Tm
  | .param i => if h : i < p then σ ⟨i, h⟩ else dflt
  | .call f k args => T.call f k (fun j => image T σ dflt (args j))
  | .form φ args => T.cl φ (fun j => image T σ dflt (args j))

/-- What System F gives, by the cited theorems; a name for these hypotheses
only, as terms here are abstract and untyped.
(C1) The normal form of a term is determined by the normal forms of the terms
in the holes of a clause, or the arguments of a call (Theorems A and B:
normalisation and confluence).
(C2) A definition's name, applied, has the normal form of its body with the
arguments for the parameters: the definition's clause is the abstraction over
its parameters (Definition Structural clauses), and β.
(C3) The image of a value is in normal form, and distinct values have
distinct images, their bits as constructor terms (Definition Atom, Theorem
Canonical forms). -/
structure NormalForms (T : Tgt S St) (ds : List (Defn S)) (dflt : T.Tm) : Prop where
  nf_cl : ∀ φ ts, T.nf (T.cl φ ts) = T.nf (T.cl φ (fun j => T.nf (ts j)))
  nf_call : ∀ f k ts, T.nf (T.call f k ts) = T.nf (T.call f k (fun j => T.nf (ts j)))
  beta : ∀ f d k ts, ds[f]? = some d → (h : d.params = k) →
    T.nf (T.call f k ts) = T.nf (image T (fun i => ts (Fin.cast h i)) dflt d.body)
  nf_img : ∀ v, T.nf (T.img v) = T.img v
  img_inj : ∀ v w, T.img v = T.img w → v = w

/-- (A) Each clause is adequate (Definition Adequate): at any values of its
value parts the standard gives the form a value, without effect, and the
clause at their images has the image of that value as its normal form. -/
structure Adequate (T : Tgt S St) : Prop where
  total : ∀ φ vs, ∃ v, St.op φ vs = some v
  agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v

/-- **Lemma Values.**  The image of a tree at the images of the parameters has
as its normal form the image of the value the standard gives the tree. -/
theorem values (T : Tgt S St) (ds : List (Defn S)) (dflt : T.Tm)
    (F : NormalForms T ds dflt)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    {p : Nat} {η : Fin p → St.Val} {t : Tree S} {v : St.Val}
    (e : Eval St ds p η t v) :
    T.nf (image T (fun i => T.img (η i)) dflt t) = T.img v := by
  induction e with
  | param h => simp [image, h, F.nf_img]
  | @form p η φ args vs v _ hop ih =>
    simp only [image]
    rw [F.nf_cl]
    simp only [ih]
    exact agrees φ vs v hop
  | @call p η f k args vs d v _ hd h _ ihargs ihbody =>
    simp only [image]
    rw [F.nf_call]
    simp only [ihargs]
    rw [F.beta f d k _ hd h]
    exact ihbody

/-- **Theorem Adequacy**, for a test: its operand is a tree without parameters,
and the meaning of the test is the image of the value the standard gives it. -/
theorem adequacy (T : Tgt S St) (ds : List (Defn S)) (dflt : T.Tm)
    (F : NormalForms T ds dflt) (A : Adequate T) {t : Tree S} {v : St.Val}
    (e : Eval St ds 0 Fin.elim0 t v) :
    T.nf (image T Fin.elim0 dflt t) = T.img v := by
  have := values T ds dflt F A.agrees e
  simpa [show (fun i : Fin 0 => T.img (Fin.elim0 i)) = Fin.elim0 from funext (fun i => i.elim0)] using this

/-! ## The standard gives a value: Corollary Defined on Jlt -/

/-- A tree of definition `n` of the program, with `p` parameters: a parameter
among them, and calls of definitions before `n`, with as many arguments as
they have parameters (Definition Program, Definition Clause). -/
def Tree.WF (ds : List (Defn S)) (n p : Nat) : Tree S → Prop
  | .param i => i < p
  | .call f k args => f < n ∧ (∃ d, ds[f]? = some d ∧ d.params = k) ∧ ∀ j, (args j).WF ds n p
  | .form _ args => ∀ j, (args j).WF ds n p

/-- Each definition's body uses only the definitions before it. -/
def WF (ds : List (Defn S)) : Prop :=
  ∀ (i : Nat) (d : Defn S), ds[i]? = some d → d.body.WF ds i d.params

theorem tree_total (ds : List (Defn S)) (total : ∀ φ vs, ∃ v, St.op φ vs = some v)
    (n : Nat)
    (ih : ∀ f < n, ∀ (d : Defn S), ds[f]? = some d → ∀ η, ∃ v, Eval St ds d.params η d.body v)
    (p : Nat) (η : Fin p → St.Val) :
    ∀ t : Tree S, t.WF ds n p → ∃ v, Eval St ds p η t v := by
  intro t
  induction t with
  | param i => intro h; exact ⟨_, .param h⟩
  | call f k args iha =>
    intro ⟨hf, ⟨d, hd, hk⟩, hargs⟩
    have hv := fun j => iha j (hargs j)
    let vs := fun j => Classical.choose (hv j)
    have hvs : ∀ j, Eval St ds p η (args j) (vs j) := fun j => Classical.choose_spec (hv j)
    obtain ⟨v, hb⟩ := ih f hf d hd (fun i => vs (Fin.cast hk i))
    exact ⟨v, .call hvs hd hk hb⟩
  | form φ args iha =>
    intro hargs
    have hv := fun j => iha j (hargs j)
    let vs := fun j => Classical.choose (hv j)
    have hvs : ∀ j, Eval St ds p η (args j) (vs j) := fun j => Classical.choose_spec (hv j)
    obtain ⟨v, hop⟩ := total φ vs
    exact ⟨v, .form hvs hop⟩

/-- **Corollary Defined**: in a program whose definitions use only earlier
ones, with every form's value given at every value of its parts, the
standard gives every definition a value at every argument. -/
theorem defined (ds : List (Defn S)) (W : WF ds)
    (total : ∀ φ vs, ∃ v, St.op φ vs = some v) :
    ∀ (i : Nat) (d : Defn S), ds[i]? = some d → ∀ η, ∃ v, Eval St ds d.params η d.body v := by
  intro i
  refine Nat.strongRecOn i ?_
  intro i ih d hd η
  exact tree_total ds total i (fun f hf => ih f hf) d.params η d.body (W i d hd)

/-- The standard gives a tree at most one value: the program is a function. -/
theorem deterministic {ds : List (Defn S)} {p : Nat} {η : Fin p → St.Val} {t : Tree S}
    {v : St.Val} (e : Eval St ds p η t v) : ∀ {w}, Eval St ds p η t w → v = w := by
  induction e with
  | param h => intro w e'; cases e'; rfl
  | @form p η φ args vs v _ hop ih =>
    intro w e'
    cases e' with
    | form hargs' hop' =>
      have : vs = _ := funext (fun j => ih j (hargs' j))
      subst this
      rw [hop] at hop'
      exact Option.some.inj hop'
  | @call p η f k args vs d v _ hd h _ ihargs ihbody =>
    intro w e'
    cases e' with
    | call hargs' hd' h' hb' =>
      have : vs = _ := funext (fun j => ihargs j (hargs' j))
      subst this
      rw [hd] at hd'
      cases hd'
      exact ihbody hb'

/-- **Theorem Adequacy**, whole: a test of a program whose definitions use only
earlier ones has exactly one value under the standard, and its meaning is the
image of that value. -/
theorem adequacy_test (T : Tgt S St) (ds : List (Defn S)) (dflt : T.Tm)
    (F : NormalForms T ds dflt) (A : Adequate T) (W : WF ds) (t : Tree S)
    (ht : t.WF ds ds.length 0) :
    ∃ v, Eval St ds 0 Fin.elim0 t v ∧ (∀ w, Eval St ds 0 Fin.elim0 t w → w = v) ∧
      T.nf (image T Fin.elim0 dflt t) = T.img v := by
  obtain ⟨v, e⟩ := tree_total ds A.total ds.length
    (fun f _ d hd η => defined ds W A.total f d hd η) 0 Fin.elim0 t ht
  exact ⟨v, e, fun w e' => (deterministic e e').symm, adequacy T ds dflt F A e⟩

/-- The meaning of a test determines the value the standard gives it: a value
whose image is the normal form of the test's image is that value. -/
theorem meaning_determines (T : Tgt S St) (ds : List (Defn S)) (dflt : T.Tm)
    (F : NormalForms T ds dflt) (A : Adequate T) (W : WF ds) (t : Tree S)
    (ht : t.WF ds ds.length 0) (u : St.Val)
    (hu : T.nf (image T Fin.elim0 dflt t) = T.img u) :
    Eval St ds 0 Fin.elim0 t u := by
  obtain ⟨v, e, _, hv⟩ := adequacy_test T ds dflt F A W t ht
  have : u = v := F.img_inj u v (hu.symm.trans hv)
  exact this ▸ e

end Jlt.Adequacy
