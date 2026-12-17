/-!
# Lemma Values and Theorem Adequacy, with templates

The model of `Jlt.Adequacy`, with trees indexed by their number of
parameters, and two more kinds of node: in a template's body a call that its
constraint names, a field of its record; and a use of a template, with the
required expression of each field at the types of the use.  The standard
evaluates a use through the instantiated body, the template's tree with the
required expressions put in for the named calls, as Definition Dictionary
asks.  System F stays abstract.  A record is data, the template's own or the
required expressions of a use, so that no constructor of terms takes a
function of terms; `Jlt.Model` shows that the hypotheses hold in a model with
two distinct values.  `defined` and `adequacy_test` give Corollary Defined and
the whole of Theorem Adequacy with templates.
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

/-- A record, as data: the template's own record, whose fields are its
constraint's; or the record of a use, the required expressions `fs` read
inside the record `R` of the tree that makes the use. -/
inductive Rec (S : Sig) : Type where
  | own : Rec S
  | read : Rec S → (Nat → (m : Nat) → Tree S m) → Rec S

/-- The side of System F, kept abstract: the clause of a form with terms in its
holes; a definition's name applied; the field `r` of the template's own record
applied; a template applied to a record and to arguments; the normal form; the
image of a value.  No constructor takes a function of terms. -/
structure Tgt (S : Sig) (St : Std S) where
  Tm : Type
  cl : (φ : S.Form) → (Fin (S.arity φ) → Tm) → Tm
  call : Nat → (k : Nat) → (Fin k → Tm) → Tm
  fld : Nat → (k : Nat) → (Fin k → Tm) → Tm
  use : Nat → (k : Nat) → Rec S → (Fin k → Tm) → Tm
  nf : Tm → Tm
  img : St.Val → Tm

/-- The image of a tree in the record `R`, with the terms `σ` for its
parameters and `fd` for the calls of a field. -/
def imageWith (T : Tgt S St) (R : Rec S) (fd : Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm) :
    {p : Nat} → (Fin p → T.Tm) → Tree S p → T.Tm
  | _, σ, .param i => σ i
  | _, σ, .call f k args => T.call f k (fun j => imageWith T R fd σ (args j))
  | _, σ, .form φ args => T.cl φ (fun j => imageWith T R fd σ (args j))
  | _, σ, .field r k args => fd r k (fun j => imageWith T R fd σ (args j))
  | _, σ, .use f k gs args => T.use f k (.read R gs) (fun j => imageWith T R fd σ (args j))

/-- A field of a record, applied: of the template's own record, its field; of
a use's, the image of the required expression at the arguments, β done. -/
def fieldImg (T : Tgt S St) : Rec S → Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm
  | .own => T.fld
  | .read R fs => fun r k ts => imageWith T R (fieldImg T R) ts (fs r k)

/-- The image of a tree in the record `R`. -/
def image (T : Tgt S St) (R : Rec S) {p : Nat} (σ : Fin p → T.Tm) (t : Tree S p) : T.Tm :=
  imageWith T R (fieldImg T R) σ t

/-- What System F gives, by the cited theorems; a name for these hypotheses
only, as terms here are abstract and untyped.
(C1) The normal form of a term is determined by the normal forms of its
parts; two records whose fields, applied, have the same
normal forms at all arguments make the same use (normalisation, confluence).
(C2) β: a definition's name applied has the normal form of its body at the
arguments, and a template applied to a record that of its body in that
record.
(C3) The image of a value is in normal form, and distinct values have
distinct images (Definition Atom, Theorem Canonical forms). -/
structure NormalForms (T : Tgt S St) (ds : List (Defn S)) : Prop where
  nf_cl : ∀ φ ts, T.nf (T.cl φ ts) = T.nf (T.cl φ (fun j => T.nf (ts j)))
  nf_call : ∀ f k ts, T.nf (T.call f k ts) = T.nf (T.call f k (fun j => T.nf (ts j)))
  nf_fld : ∀ r k ts, T.nf (T.fld r k ts) = T.nf (T.fld r k (fun j => T.nf (ts j)))
  nf_use : ∀ f k R ts, T.nf (T.use f k R ts) = T.nf (T.use f k R (fun j => T.nf (ts j)))
  nf_rec : ∀ f k R R' ts,
    (∀ r m (us : Fin m → T.Tm), T.nf (fieldImg T R r m us) = T.nf (fieldImg T R' r m us)) →
    T.nf (T.use f k R ts) = T.nf (T.use f k R' ts)
  beta_call : ∀ f d k ts, ds[f]? = some d → (h : d.params = k) →
    T.nf (T.call f k ts) = T.nf (image T .own (fun i => ts (Fin.cast h i)) d.body)
  beta_use : ∀ f d k R ts, ds[f]? = some d → (h : d.params = k) →
    T.nf (T.use f k R ts) = T.nf (image T R (fun i => ts (Fin.cast h i)) d.body)
  nf_img : ∀ v, T.nf (T.img v) = T.img v
  img_inj : ∀ v w, T.img v = T.img w → v = w

/-- (A) Each clause is adequate (Definition Adequate). -/
structure Adequate (T : Tgt S St) : Prop where
  total : ∀ φ vs, ∃ v, St.op φ vs = some v
  agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v

/-! ## Proofs -/

theorem imageWith_subst (T : Tgt S St) (R : Rec S) (fd : Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm)
    {p q : Nat} (τ : Fin p → Tree S q) (σ : Fin q → T.Tm) (t : Tree S p) :
    imageWith T R fd σ (Tree.subst τ t) = imageWith T R fd (fun i => imageWith T R fd σ (τ i)) t := by
  induction t with
  | param i => rfl
  | call f k args ih => simp only [Tree.subst, imageWith, ih]
  | form φ args ih => simp only [Tree.subst, imageWith, ih]
  | field r k args ih => simp only [Tree.subst, imageWith, ih]
  | use f k fs args _ ih => simp only [Tree.subst, imageWith, ih]

/-- The normal form of an image depends only on the normal forms of the terms
for the parameters. -/
theorem nf_image (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds) (R : Rec S) :
    ∀ {p : Nat} (t : Tree S p) (σ σ' : Fin p → T.Tm), (∀ i, T.nf (σ i) = T.nf (σ' i)) →
      T.nf (image T R σ t) = T.nf (image T R σ' t) := by
  induction R with
  | own =>
    intro p t
    induction t with
    | param i => intro σ σ' h; exact h i
    | call f k args ih =>
      intro σ σ' h; simp only [image, imageWith] at *
      rw [F.nf_call, F.nf_call f k (fun j => imageWith T .own (fieldImg T .own) σ' (args j))]
      simp only [fun j => ih j σ σ' h]
    | form φ args ih =>
      intro σ σ' h; simp only [image, imageWith] at *
      rw [F.nf_cl, F.nf_cl φ (fun j => imageWith T .own (fieldImg T .own) σ' (args j))]
      simp only [fun j => ih j σ σ' h]
    | field r k args ih =>
      intro σ σ' h; simp only [image, imageWith, fieldImg] at *
      rw [F.nf_fld, F.nf_fld r k (fun j => imageWith T .own T.fld σ' (args j))]
      simp only [fun j => ih j σ σ' h]
    | use f k gs args _ ih =>
      intro σ σ' h; simp only [image, imageWith] at *
      rw [F.nf_use, F.nf_use f k _ (fun j => imageWith T .own (fieldImg T .own) σ' (args j))]
      simp only [fun j => ih j σ σ' h]
  | read R fs ihR =>
    intro p t
    induction t with
    | param i => intro σ σ' h; exact h i
    | call f k args ih =>
      intro σ σ' h; simp only [image, imageWith] at *
      rw [F.nf_call, F.nf_call f k (fun j => imageWith T (.read R fs) (fieldImg T (.read R fs)) σ' (args j))]
      simp only [fun j => ih j σ σ' h]
    | form φ args ih =>
      intro σ σ' h; simp only [image, imageWith] at *
      rw [F.nf_cl, F.nf_cl φ (fun j => imageWith T (.read R fs) (fieldImg T (.read R fs)) σ' (args j))]
      simp only [fun j => ih j σ σ' h]
    | field r k args ih =>
      intro σ σ' h; simp only [image, imageWith, fieldImg] at *
      exact ihR (fs r k) _ _ (fun j => ih j σ σ' h)
    | use f k gs args _ ih =>
      intro σ σ' h; simp only [image, imageWith] at *
      rw [F.nf_use, F.nf_use f k _ (fun j => imageWith T (.read R fs) (fieldImg T (.read R fs)) σ' (args j))]
      simp only [fun j => ih j σ σ' h]

/-- **Instantiation.**  A tree in the record of a use, the required
expressions `fs` read in `R`, has the normal form of the instantiated tree in
`R`. -/
theorem inst_nf (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (R : Rec S) (fs : Nat → (m : Nat) → Tree S m)
    {p : Nat} (t : Tree S p) (σ : Fin p → T.Tm) :
    T.nf (image T (.read R fs) σ t) = T.nf (image T R σ (Tree.inst fs t)) := by
  induction t with
  | param i => rfl
  | call f k args ih =>
    simp only [image, imageWith, Tree.inst] at *
    rw [F.nf_call, F.nf_call f k (fun j => imageWith T R (fieldImg T R) σ (Tree.inst fs (args j)))]
    simp only [ih]
  | form φ args ih =>
    simp only [image, imageWith, Tree.inst] at *
    rw [F.nf_cl, F.nf_cl φ (fun j => imageWith T R (fieldImg T R) σ (Tree.inst fs (args j)))]
    simp only [ih]
  | field r k args ih =>
    simp only [image, imageWith, Tree.inst, fieldImg] at *
    rw [imageWith_subst]
    exact nf_image T ds F R (fs r k) _ _ (fun j => ih j σ)
  | use f k gs args ihg ih =>
    simp only [image, imageWith, Tree.inst] at *
    rw [F.nf_use, F.nf_use f k _ (fun j => imageWith T R (fieldImg T R) σ (Tree.inst fs (args j)))]
    simp only [ih]
    apply F.nf_rec
    intro r m us
    simp only [fieldImg]
    exact ihg r m us

/-- **Lemma Values.**  The image of a tree at the images of the parameters has
as its normal form the image of the value the standard gives the tree; at a
use of a template, through its instantiated body. -/
theorem values (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    {p : Nat} {η : Fin p → St.Val} {t : Tree S p} {v : St.Val} (e : Eval St ds η t v) :
    ∀ R, T.nf (image T R (fun i => T.img (η i)) t) = T.img v := by
  induction e with
  | param i => intro R; simp [image, imageWith, F.nf_img]
  | @form p η φ args vs v _ hop ih =>
    intro R
    simp only [image, imageWith] at *
    rw [F.nf_cl]
    have ih' := fun j => ih j R
    simp only [ih']
    exact agrees φ vs v hop
  | @call p η f k args vs d v _ hd h _ iha ihb =>
    intro R
    simp only [image, imageWith] at *
    rw [F.nf_call]
    have iha' := fun j => iha j R
    simp only [iha']
    rw [F.beta_call f d k _ hd h]
    exact ihb .own
  | @use p η f k fs args vs d v _ hd h _ iha ihb =>
    intro R
    simp only [image, imageWith] at *
    rw [F.nf_use]
    have iha' := fun j => iha j R
    simp only [iha']
    have hi : (fun j => T.img (vs j)) = (fun j => T.nf (T.img (vs j))) := by
      funext j; rw [F.nf_img]
    rw [hi, ← F.nf_use, F.beta_use f d k _ _ hd h]
    rw [inst_nf T ds F R fs d.body]
    exact ihb R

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
the test a value, that value is unique, the meaning of the test is the image
of that value, and a value whose image is the meaning is that value. -/
theorem adequacy (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    {t : Tree S 0} {v : St.Val} (e : Eval St ds Fin.elim0 t v) :
    (∀ w, Eval St ds Fin.elim0 t w → w = v) ∧
    T.nf (image T .own Fin.elim0 t) = T.img v ∧
    (∀ u, T.nf (image T .own Fin.elim0 t) = T.img u → u = v) := by
  have hv : T.nf (image T .own Fin.elim0 t) = T.img v := by
    have := values T ds F agrees e .own
    rwa [show (fun i : Fin 0 => T.img (Fin.elim0 i : St.Val)) = Fin.elim0 from
      funext (fun i => i.elim0)] at this
  exact ⟨fun w e' => (deterministic e e').symm, hv, fun u hu => F.img_inj u v (hu.symm.trans hv)⟩

/-! ## The standard gives every test a value: Corollary Defined, with templates -/

/-- Whether a tree has a call of field `r` at `m` arguments, also inside the
required expressions of a use it makes. -/
def Tree.Uses : {p : Nat} → Tree S p → Nat → Nat → Prop
  | _, .param _, _, _ => False
  | _, .call _ _ args, r, m => ∃ j, (args j).Uses r m
  | _, .form _ args, r, m => ∃ j, (args j).Uses r m
  | _, .field r' k args, r, m => (r' = r ∧ k = m) ∨ ∃ j, (args j).Uses r m
  | _, .use _ _ gs args, r, m => (∃ r' m', (gs r' m').Uses r m) ∨ ∃ j, (args j).Uses r m

/-- A tree with no call of a field is its own instance. -/
theorem inst_of_noUse (fs : Nat → (m : Nat) → Tree S m) {p : Nat} (t : Tree S p)
    (h : ∀ r m, ¬ t.Uses r m) : Tree.inst fs t = t := by
  induction t with
  | param i => rfl
  | call f k args ih =>
    simp only [Tree.inst]; congr; funext j
    exact ih j (fun r m hu => h r m ⟨j, hu⟩)
  | form φ args ih =>
    simp only [Tree.inst]; congr; funext j
    exact ih j (fun r m hu => h r m ⟨j, hu⟩)
  | field r k args _ => exact absurd (Or.inl ⟨rfl, rfl⟩) (h r k)
  | use f k gs args ihg ih =>
    simp only [Tree.inst]; congr
    · funext r m; exact ihg r m (fun r' m' hu => h r' m' (Or.inl ⟨r, m, hu⟩))
    · funext j; exact ih j (fun r m hu => h r m (Or.inr ⟨j, hu⟩))

/-- A tree of a definition before `n`'s place: calls of plain definitions and
uses of templates before it, with as many arguments as they have parameters,
every required expression of a use well formed (a record has entries beyond
the fields its constraint names only in this encoding, and those can be taken
to be constants); calls of a field only where `fields` (in a template's body). -/
def Tree.WF (ds : List (Defn S)) (n : Nat) (fields : Bool) : {p : Nat} → Tree S p → Prop
  | _, .param _ => True
  | _, .call f k args =>
      f < n ∧ (∃ d, ds[f]? = some d ∧ d.params = k ∧ ∀ r m, ¬ d.body.Uses r m) ∧
      ∀ j, (args j).WF ds n fields
  | _, .form _ args => ∀ j, (args j).WF ds n fields
  | _, .field _ _ args => fields = true ∧ ∀ j, (args j).WF ds n fields
  | _, .use f k gs args =>
      f < n ∧ (∃ d, ds[f]? = some d ∧ d.params = k) ∧ (∀ r m, (gs r m).WF ds n fields) ∧
      ∀ j, (args j).WF ds n fields

/-- Each definition's body uses only definitions before it. -/
def WF (ds : List (Defn S)) : Prop :=
  ∀ (i : Nat) (d : Defn S), ds[i]? = some d → d.body.WF ds i true

/-- Substituting evaluated trees for the parameters keeps the value. -/
theorem eval_subst {ds : List (Defn S)} {q : Nat} {η : Fin q → St.Val}
    {p : Nat} {w : Fin p → St.Val} {e : Tree S p} {v : St.Val} (he : Eval St ds w e v) :
    ∀ (τ : Fin p → Tree S q), (∀ i, Eval St ds η (τ i) (w i)) →
      Eval St ds η (Tree.subst τ e) v := by
  induction he with
  | param i => intro τ hτ; exact hτ i
  | form _ hop ih => intro τ hτ; exact .form (fun j => ih j τ hτ) hop
  | call _ hd h hb iha _ => intro τ hτ; exact .call (fun j => iha j τ hτ) hd h hb
  | use _ hd h hb iha _ => intro τ hτ; exact .use (fun j => iha j τ hτ) hd h hb

/-- What the induction over definitions carries: a definition's body,
instantiated with required expressions that have values where the body uses
them, has a value at every argument. -/
def Total (ds : List (Defn S)) (g : Nat) : Prop :=
  ∀ (d : Defn S), ds[g]? = some d → ∀ fs : Nat → (m : Nat) → Tree S m,
    (∀ r m, d.body.Uses r m → ∀ η' : Fin m → St.Val, ∃ v, Eval St ds η' (fs r m) v) →
    ∀ η, ∃ v, Eval St ds η (Tree.inst fs d.body) v

/-- Some required expressions, for a tree that has no call of a field. -/
def noFields : Nat → (m : Nat) → Tree S m := fun _ _ => .call 0 0 Fin.elim0

theorem tree_total (ds : List (Defn S)) (total : ∀ φ vs, ∃ v, St.op φ vs = some v)
    (n : Nat) (fields : Bool) (tot : ∀ g < n, Total (St := St) ds g)
    (fs : Nat → (m : Nat) → Tree S m) {p : Nat} (t : Tree S p) :
    t.WF ds n fields →
    (∀ r m, t.Uses r m → ∀ η' : Fin m → St.Val, ∃ v, Eval St ds η' (fs r m) v) →
    ∀ η, ∃ v, Eval St ds η (Tree.inst fs t) v := by
  induction t with
  | param i => intro _ _ η; exact ⟨η i, .param i⟩
  | form φ args ih =>
    intro hw hfs η
    have hv := fun j => ih j (hw j) (fun r m hu => hfs r m ⟨j, hu⟩) η
    obtain ⟨v, hop⟩ := total φ (fun j => Classical.choose (hv j))
    exact ⟨v, .form (fun j => Classical.choose_spec (hv j)) hop⟩
  | call g k args ih =>
    intro ⟨hg, ⟨d, hd, hk, hno⟩, hw⟩ hfs η
    have hv := fun j => ih j (hw j) (fun r m hu => hfs r m ⟨j, hu⟩) η
    let vs := fun j => Classical.choose (hv j)
    obtain ⟨v, hb⟩ := tot g hg d hd noFields (fun r m hu => absurd hu (hno r m))
      (fun i => vs (Fin.cast hk i))
    rw [inst_of_noUse noFields d.body hno] at hb
    exact ⟨v, .call (fun j => Classical.choose_spec (hv j)) hd hk hb⟩
  | field r k args ih =>
    intro ⟨_, hw⟩ hfs η
    have hv := fun j => ih j (hw j) (fun r m hu => hfs r m (Or.inr ⟨j, hu⟩)) η
    let ws := fun j => Classical.choose (hv j)
    obtain ⟨v, he⟩ := hfs r k (Or.inl ⟨rfl, rfl⟩) ws
    exact ⟨v, eval_subst he _ (fun j => Classical.choose_spec (hv j))⟩
  | use g k gs args ihg ih =>
    intro ⟨hg, ⟨d, hd, hk⟩, hgs, hw⟩ hfs η
    have hv := fun j => ih j (hw j) (fun r m hu => hfs r m (Or.inr ⟨j, hu⟩)) η
    let vs := fun j => Classical.choose (hv j)
    have hfs' : ∀ r m, d.body.Uses r m → ∀ η' : Fin m → St.Val,
        ∃ v, Eval St ds η' (Tree.inst fs (gs r m)) v :=
      fun r m _ η' => ihg r m (hgs r m)
        (fun r' m' hu' => hfs r' m' (Or.inl ⟨r, m, hu'⟩)) η'
    obtain ⟨v, hb⟩ := tot g hg d hd _ hfs' (fun i => vs (Fin.cast hk i))
    exact ⟨v, .use (fun j => Classical.choose_spec (hv j)) hd hk hb⟩

/-- **Corollary Defined**, with templates: in a program whose definitions use
only earlier ones, with every form's value given at every value of its parts,
every definition has a value at every argument, a template once instantiated
with required expressions that have values. -/
theorem defined (ds : List (Defn S)) (W : WF ds)
    (total : ∀ φ vs, ∃ v, St.op φ vs = some v) : ∀ g, Total (St := St) ds g := by
  intro g
  refine Nat.strongRecOn g ?_
  intro g ih d hd fs hfs η
  exact tree_total ds total g true (fun f hf => ih f hf) fs d.body (W g d hd) hfs η

/-- A tree well formed without fields calls no field, in required
expressions neither. -/
theorem noUse_of_WF (ds : List (Defn S)) (n : Nat) {p : Nat} (t : Tree S p) :
    t.WF ds n false → ∀ r m, ¬ t.Uses r m := by
  induction t with
  | param i => intro _ _ _ h; exact h
  | call f k args ih => intro ⟨_, _, hw⟩ r m ⟨j, hu⟩; exact ih j (hw j) r m hu
  | form φ args ih => intro hw r m ⟨j, hu⟩; exact ih j (hw j) r m hu
  | field r' k args _ => intro ⟨h, _⟩; exact absurd h Bool.false_ne_true
  | use f k gs args ihg ih =>
    intro ⟨_, _, hgs, hw⟩ r m hu
    rcases hu with ⟨r', m', hu⟩ | ⟨j, hu⟩
    · exact ihg r' m' (hgs r' m') r m hu
    · exact ih j (hw j) r m hu

/-- **Theorem Adequacy**, whole, with templates: a test of a program whose
definitions use only earlier ones has exactly one value under the standard,
and its meaning is the image of that value. -/
theorem adequacy_test (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (A : Adequate T) (W : WF ds) (t : Tree S 0) (ht : t.WF ds ds.length false) :
    ∃ v, Eval St ds Fin.elim0 t v ∧ (∀ w, Eval St ds Fin.elim0 t w → w = v) ∧
      T.nf (image T .own Fin.elim0 t) = T.img v := by
  have hno := noUse_of_WF ds ds.length t ht
  obtain ⟨v, e⟩ := tree_total ds A.total ds.length false
    (fun g _ => defined ds W A.total g) noFields t ht
    (fun r m hu => absurd hu (hno r m)) Fin.elim0
  rw [inst_of_noUse noFields t hno] at e
  obtain ⟨hu, hv, _⟩ := adequacy T ds F A.agrees e
  exact ⟨v, e, hu, hv⟩

end Jlt.Templates
