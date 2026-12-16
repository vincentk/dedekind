/-!
# Lemma Values and Theorem Adequacy, with templates

The model of `Jlt.Adequacy`, with trees indexed by their number of
parameters, and two more kinds of node: in a template's body a call that its
constraint names, a field of its record; and a use of a template, with the
required expression of each field at the types of the use.  The standard
evaluates a use through the instantiated body, the template's tree with the
required expressions put in for the named calls, as Definition Dictionary
asks.  System F stays abstract: β for a template at a record and for a field
applied are hypotheses with the others.  Not yet here: that the standard
gives every test a value (Corollary Defined), which `Jlt.Adequacy` proves
without templates.
-/

set_option autoImplicit false

namespace Jlt.Templates

/-- A signature: the forms that have a clause, each with its value parts. -/
structure Sig where
  Form : Type
  arity : Form → Nat

/-- A tree over `p` parameters: a parameter, a call of a definition by its
place in the program, a form with its value parts; in a template's body,
`field r k args`, a call that the constraint names, field `r` of its record at
`k` arguments; and `use f k fs args`, a use of the template `f`, where
`fs r m` is the required expression of field `r` at the types of this use, a
tree over the requirement's `m` parameters. -/
inductive Tree (S : Sig) : Nat → Type where
  | param {p : Nat} : Fin p → Tree S p
  | call {p : Nat} : Nat → (k : Nat) → (Fin k → Tree S p) → Tree S p
  | form {p : Nat} : (φ : S.Form) → (Fin (S.arity φ) → Tree S p) → Tree S p
  | field {p : Nat} : Nat → (k : Nat) → (Fin k → Tree S p) → Tree S p
  | use {p : Nat} : Nat → (k : Nat) → (Nat → (m : Nat) → Tree S m) → (Fin k → Tree S p) →
      Tree S p

variable {S : Sig}

/-- The parameters of a tree replaced by trees. -/
def Tree.subst {p q : Nat} (τ : Fin p → Tree S q) : Tree S p → Tree S q
  | .param i => τ i
  | .call f k args => .call f k (fun j => Tree.subst τ (args j))
  | .form φ args => .form φ (fun j => Tree.subst τ (args j))
  | .field r k args => .field r k (fun j => Tree.subst τ (args j))
  | .use f k fs args => .use f k fs (fun j => Tree.subst τ (args j))

/-- The instantiated tree (Definition Dictionary): each call the constraint
names replaced by the required expression at its arguments; the required
expressions of a nested use instantiated too. -/
def Tree.inst (fs : Nat → (m : Nat) → Tree S m) {p : Nat} : Tree S p → Tree S p
  | .param i => .param i
  | .call f k args => .call f k (fun j => Tree.inst fs (args j))
  | .form φ args => .form φ (fun j => Tree.inst fs (args j))
  | .field r k args => Tree.subst (fun j => Tree.inst fs (args j)) (fs r k)
  | .use f k gs args => .use f k (fun r m => Tree.inst fs (gs r m)) (fun j => Tree.inst fs (args j))

/-- A definition: its number of parameters and its body. -/
structure Defn (S : Sig) where
  params : Nat
  body : Tree S params

/-- The standard's side: a value of a form at values of its value parts, or
`none` where the standard gives it no value or an effect. -/
structure Std (S : Sig) where
  Val : Type
  op : (φ : S.Form) → (Fin (S.arity φ) → Val) → Option Val

variable {St : Std S}

/-- The value the standard gives a tree at values `η` of its parameters, in the
program `ds`.  A call initialises the parameters with the arguments and
evaluates the body (`[expr.call]`); a use of a template evaluates the
instantiated body (`[temp.point]`).  A call the constraint names has no rule:
it occurs only in a template's body, which is evaluated once instantiated. -/
inductive Eval (St : Std S) (ds : List (Defn S)) : {p : Nat} → (Fin p → St.Val) → Tree S p → St.Val → Prop where
  | param {p : Nat} {η : Fin p → St.Val} (i : Fin p) : Eval St ds η (.param i) (η i)
  | form {p : Nat} {η : Fin p → St.Val} {φ : S.Form} {args : Fin (S.arity φ) → Tree S p}
      {vs : Fin (S.arity φ) → St.Val} {v : St.Val} :
      (∀ j, Eval St ds η (args j) (vs j)) → St.op φ vs = some v →
      Eval St ds η (.form φ args) v
  | call {p : Nat} {η : Fin p → St.Val} {f k : Nat} {args : Fin k → Tree S p}
      {vs : Fin k → St.Val} {d : Defn S} {v : St.Val} :
      (∀ j, Eval St ds η (args j) (vs j)) → ds[f]? = some d →
      (h : d.params = k) → Eval St ds (fun i => vs (Fin.cast h i)) d.body v →
      Eval St ds η (.call f k args) v
  | use {p : Nat} {η : Fin p → St.Val} {f k : Nat} {fs : Nat → (m : Nat) → Tree S m}
      {args : Fin k → Tree S p} {vs : Fin k → St.Val} {d : Defn S} {v : St.Val} :
      (∀ j, Eval St ds η (args j) (vs j)) → ds[f]? = some d →
      (h : d.params = k) → Eval St ds (fun i => vs (Fin.cast h i)) (Tree.inst fs d.body) v →
      Eval St ds η (.use f k fs args) v

/-- The side of System F, kept abstract: the clause of a form with terms in its
holes; a definition's name applied; in a template's own image, the field `r`
of its record applied; an abstraction `lam F` over the arguments of a field,
and its application; a template applied to a record (its fields) and to
arguments; the normal form; the image of a value. -/
structure Tgt (S : Sig) (St : Std S) where
  Tm : Type
  cl : (φ : S.Form) → (Fin (S.arity φ) → Tm) → Tm
  call : Nat → (k : Nat) → (Fin k → Tm) → Tm
  fld : Nat → (k : Nat) → (Fin k → Tm) → Tm
  lam : ((m : Nat) → (Fin m → Tm) → Tm) → Tm
  app : Tm → (k : Nat) → (Fin k → Tm) → Tm
  use : Nat → (k : Nat) → (Nat → Tm) → (Fin k → Tm) → Tm
  nf : Tm → Tm
  img : St.Val → Tm

/-- The image of a tree, with the terms `σ` for its parameters and `fd` for the
calls its constraint names.  A use gives each field the abstraction of the
image of its required expression (Definition Dictionary). -/
def image (T : Tgt S St) (fd : Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm) :
    {p : Nat} → (Fin p → T.Tm) → Tree S p → T.Tm
  | _, σ, .param i => σ i
  | _, σ, .call f k args => T.call f k (fun j => image T fd σ (args j))
  | _, σ, .form φ args => T.cl φ (fun j => image T fd σ (args j))
  | _, σ, .field r k args => fd r k (fun j => image T fd σ (args j))
  | _, σ, .use f k fs args =>
      T.use f k (fun r => T.lam (fun m xs => image T fd xs (fs r m)))
        (fun j => image T fd σ (args j))

/-- In a template's image at a record `rs`, the call of field `r` is the
field applied. -/
def atRecord (T : Tgt S St) (rs : Nat → T.Tm) : Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm :=
  fun r k ts => T.app (rs r) k ts

/-- What System F gives, by the cited theorems; a name for these hypotheses
only, as terms here are abstract and untyped.
(C1) A normal form is a normal form, and that of a term is determined by the
normal forms of its parts, also under an abstraction (normalisation and
confluence).
(C2) β: a definition's name applied has the normal form of its body at the
arguments, a template's at a record that of its body with the record's
fields for the calls its constraint names, and an abstraction applied that
of its body at the arguments.
(C3) The image of a value is in normal form, and distinct values have
distinct images (Definition Atom, Theorem Canonical forms). -/
structure NormalForms (T : Tgt S St) (ds : List (Defn S)) : Prop where
  nf_idem : ∀ t, T.nf (T.nf t) = T.nf t
  nf_cl : ∀ φ ts, T.nf (T.cl φ ts) = T.nf (T.cl φ (fun j => T.nf (ts j)))
  nf_call : ∀ f k ts, T.nf (T.call f k ts) = T.nf (T.call f k (fun j => T.nf (ts j)))
  nf_app : ∀ t k ts, T.nf (T.app t k ts) = T.nf (T.app (T.nf t) k (fun j => T.nf (ts j)))
  nf_use : ∀ f k rs ts,
    T.nf (T.use f k rs ts) = T.nf (T.use f k (fun r => T.nf (rs r)) (fun j => T.nf (ts j)))
  nf_lam : ∀ F G, (∀ m xs, T.nf (F m xs) = T.nf (G m xs)) → T.nf (T.lam F) = T.nf (T.lam G)
  beta_call : ∀ f d k ts, ds[f]? = some d → (h : d.params = k) →
    T.nf (T.call f k ts) = T.nf (image T T.fld (fun i => ts (Fin.cast h i)) d.body)
  beta_use : ∀ f d k rs ts, ds[f]? = some d → (h : d.params = k) →
    T.nf (T.use f k rs ts) = T.nf (image T (atRecord T rs) (fun i => ts (Fin.cast h i)) d.body)
  beta_lam : ∀ F k ts, T.nf (T.app (T.lam F) k ts) = T.nf (F k ts)
  nf_img : ∀ v, T.nf (T.img v) = T.img v
  img_inj : ∀ v w, T.img v = T.img w → v = w

/-- (A) Each clause is adequate (Definition Adequate). -/
structure Adequate (T : Tgt S St) : Prop where
  total : ∀ φ vs, ∃ v, St.op φ vs = some v
  agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v

/-! ## Proofs -/

/-- The image of a substituted tree. -/
theorem image_subst (T : Tgt S St) (fd : Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm)
    {p q : Nat} (τ : Fin p → Tree S q) (σ : Fin q → T.Tm) (t : Tree S p) :
    image T fd σ (Tree.subst τ t) = image T fd (fun i => image T fd σ (τ i)) t := by
  induction t with
  | param i => rfl
  | call f k args ih => simp only [Tree.subst, image, ih]
  | form φ args ih => simp only [Tree.subst, image, ih]
  | field r k args ih => simp only [Tree.subst, image, ih]
  | use f k fs args _ ih => simp only [Tree.subst, image, ih]

/-- **Instantiation.**  A template's body, at the record whose fields are the
abstractions of the required expressions, has the normal form of the
instantiated body. -/
theorem inst_nf (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (fd : Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm) (fs : Nat → (m : Nat) → Tree S m)
    {p : Nat} (t : Tree S p) (σ : Fin p → T.Tm) :
    T.nf (image T (atRecord T (fun r => T.lam (fun m xs => image T fd xs (fs r m)))) σ t) =
      T.nf (image T fd σ (Tree.inst fs t)) := by
  induction t with
  | param i => rfl
  | call f k args ih =>
    simp only [image, Tree.inst]
    rw [F.nf_call, F.nf_call f k (fun j => image T fd σ (Tree.inst fs (args j)))]
    simp only [ih]
  | form φ args ih =>
    simp only [image, Tree.inst]
    rw [F.nf_cl, F.nf_cl φ (fun j => image T fd σ (Tree.inst fs (args j)))]
    simp only [ih]
  | field r k args ih =>
    simp only [image, Tree.inst, atRecord]
    rw [F.nf_app]
    simp only [ih]
    rw [← F.nf_app, F.beta_lam, image_subst]
  | use f k gs args ihg ih =>
    simp only [image, Tree.inst]
    rw [F.nf_use, F.nf_use f k _ (fun j => image T fd σ (Tree.inst fs (args j)))]
    simp only [ih]
    congr 2
    funext r
    exact F.nf_lam _ _ (fun m xs => ihg r m xs)

/-- **Lemma Values.**  The image of a tree at the images of the parameters has
as its normal form the image of the value the standard gives the tree; at a
use of a template, through its instantiated body. -/
theorem values (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    {p : Nat} {η : Fin p → St.Val} {t : Tree S p} {v : St.Val} (e : Eval St ds η t v) :
    ∀ fd, T.nf (image T fd (fun i => T.img (η i)) t) = T.img v := by
  induction e with
  | param i => intro fd; simp [image, F.nf_img]
  | @form p η φ args vs v _ hop ih =>
    intro fd
    simp only [image]
    rw [F.nf_cl]
    have ih' := fun j => ih j fd
    simp only [ih']
    exact agrees φ vs v hop
  | @call p η f k args vs d v _ hd h _ iha ihb =>
    intro fd
    simp only [image]
    rw [F.nf_call]
    have iha' := fun j => iha j fd
    simp only [iha']
    rw [F.beta_call f d k _ hd h]
    exact ihb T.fld
  | @use p η f k fs args vs d v _ hd h _ iha ihb =>
    intro fd
    simp only [image]
    rw [F.nf_use]
    have iha' := fun j => iha j fd
    simp only [iha']
    have hi : (fun j => T.img (vs j)) = (fun j => T.nf (T.img (vs j))) := by
      funext j; rw [F.nf_img]
    rw [hi, ← F.nf_use, F.beta_use f d k _ _ hd h, inst_nf T ds F fd fs]
    exact ihb fd

/-- The standard gives a tree at most one value. -/
theorem deterministic {ds : List (Defn S)} {p : Nat} {η : Fin p → St.Val} {t : Tree S p}
    {v : St.Val} (e : Eval St ds η t v) : ∀ {w}, Eval St ds η t w → v = w := by
  induction e with
  | param i => intro w e'; cases e'; rfl
  | @form p η φ args vs v _ hop ih =>
    intro w e'
    cases e' with
    | form hargs' hop' =>
      have : vs = _ := funext (fun j => ih j (hargs' j))
      subst this
      rw [hop] at hop'
      exact Option.some.inj hop'
  | @call p η f k args vs d v _ hd h _ iha ihb =>
    intro w e'
    cases e' with
    | call hargs' hd' h' hb' =>
      have : vs = _ := funext (fun j => iha j (hargs' j))
      subst this
      rw [hd] at hd'
      cases hd'
      exact ihb hb'
  | @use p η f k fs args vs d v _ hd h _ iha ihb =>
    intro w e'
    cases e' with
    | use hargs' hd' h' hb' =>
      have : vs = _ := funext (fun j => iha j (hargs' j))
      subst this
      rw [hd] at hd'
      cases hd'
      exact ihb hb'

/-- **Theorem Adequacy**, for a test with templates: where the standard gives
the test a value, that value is unique, and the meaning of the test, the
normal form of its image, is the image of that value; and a value whose image
is the meaning is that value. -/
theorem adequacy (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (A : Adequate T) {t : Tree S 0} {v : St.Val} (e : Eval St ds Fin.elim0 t v) :
    (∀ w, Eval St ds Fin.elim0 t w → w = v) ∧
    (∀ fd, T.nf (image T fd Fin.elim0 t) = T.img v) ∧
    (∀ u, T.nf (image T T.fld Fin.elim0 t) = T.img u → u = v) := by
  have hv : ∀ fd, T.nf (image T fd Fin.elim0 t) = T.img v := by
    intro fd
    have := values T ds F A.agrees e fd
    rwa [show (fun i : Fin 0 => T.img (Fin.elim0 i : St.Val)) = Fin.elim0 from
      funext (fun i => i.elim0)] at this
  refine ⟨fun w e' => (deterministic e e').symm, hv, fun u hu => ?_⟩
  exact F.img_inj u v (hu.symm.trans (hv T.fld))

end Jlt.Templates
