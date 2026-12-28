/-!
# Lemma Values and Theorem Adequacy, with templates

Trees are indexed by their number of parameters.  Beside a parameter, a call
and a form there are two more kinds of node: in a template's body a call that its
constraint names, a field of its record; and a use of a template, with the
required expression of each field at the types of the use.  The standard
evaluates a use through the instantiated body, the template's tree with the
required expressions put in for the named calls, as Definition Dictionary
asks.  System F stays abstract, and its laws speak of well-typed terms only
(`Tgt.ok`), as the cited theorems do.  A record is data, the template's own or the
required expressions of a use, so that no constructor of terms takes a
function of terms; `Jlt.Model` shows that the hypotheses hold in a model with
two distinct values.  A conditional evaluates only the branch it selects, a
loop repeats a step, used at a record as a template is and with the values it
captures, a counted number of times
(`iter` on the side of System F), and a form without a value somewhere, as `/`
at divisor `0`, has guards and occurs only where a condition in force, true or
false, is one of them (`Guards`).  Types, and with them Corollary Defined and
the whole of Theorem Adequacy with templates, are in `Jlt.Types`.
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
`k` arguments; `use f k fs args`, a use of the template `f`, where
`fs r m` is the required expression of field `r` at the types of this use, a
tree over the requirement's `m` parameters; `cond c a b`, a conditional; and
`loop f k gs n z cs`, a loop that starts at `z` and applies the step `f`, a
definition of `k + 2` parameters, the accumulator, the index and the values
`cs` it captures, as many times as `n` counts.  The step is used as a template
is, with the record `gs`: inside a template's body, `gs r m := field r m` at its
own parameters passes the body's own record on, so the step can call what the
constraint names.  A step that calls no field reads no entry of `gs`. -/
inductive Tree (S : Sig) : Nat → Type where
  | param {p : Nat} : Fin p → Tree S p
  | call {p : Nat} : Nat → (k : Nat) → (Fin k → Tree S p) → Tree S p
  | form {p : Nat} : (φ : S.Form) → (Fin (S.arity φ) → Tree S p) → Tree S p
  | field {p : Nat} : Nat → (k : Nat) → (Fin k → Tree S p) → Tree S p
  | use {p : Nat} : Nat → (k : Nat) → (Nat → (m : Nat) → Tree S m) → (Fin k → Tree S p) →
      Tree S p
  | cond {p : Nat} : Tree S p → Tree S p → Tree S p → Tree S p
  | loop {p : Nat} : Nat → (k : Nat) → (Nat → (m : Nat) → Tree S m) → Tree S p → Tree S p →
      (Fin k → Tree S p) → Tree S p

variable {S : Sig}

/-- The parameters of a tree replaced by trees. -/
def Tree.subst {p q : Nat} (τ : Fin p → Tree S q) : Tree S p → Tree S q
  | .param i => τ i
  | .call f k args => .call f k (fun j => Tree.subst τ (args j))
  | .form φ args => .form φ (fun j => Tree.subst τ (args j))
  | .field r k args => .field r k (fun j => Tree.subst τ (args j))
  | .use f k fs args => .use f k fs (fun j => Tree.subst τ (args j))
  | .cond c a b => .cond (Tree.subst τ c) (Tree.subst τ a) (Tree.subst τ b)
  | .loop f k gs n z cs =>
      .loop f k gs (Tree.subst τ n) (Tree.subst τ z) (fun j => Tree.subst τ (cs j))

/-- The instantiated tree (Definition Dictionary): each call the constraint
names replaced by the required expression at its arguments; the required
expressions of a nested use instantiated too. -/
def Tree.inst (fs : Nat → (m : Nat) → Tree S m) {p : Nat} : Tree S p → Tree S p
  | .param i => .param i
  | .call f k args => .call f k (fun j => Tree.inst fs (args j))
  | .form φ args => .form φ (fun j => Tree.inst fs (args j))
  | .field r k args => Tree.subst (fun j => Tree.inst fs (args j)) (fs r k)
  | .use f k gs args => .use f k (fun r m => Tree.inst fs (gs r m)) (fun j => Tree.inst fs (args j))
  | .cond c a b => .cond (Tree.inst fs c) (Tree.inst fs a) (Tree.inst fs b)
  | .loop f k gs n z cs => .loop f k (fun r m => Tree.inst fs (gs r m)) (Tree.inst fs n) (Tree.inst fs z)
      (fun j => Tree.inst fs (cs j))

/-- A definition: its number of parameters and its body. -/
structure Defn (S : Sig) where
  params : Nat
  body : Tree S params

/-- The standard's side: a value of a form at values of its value parts, or
`none` where the standard gives it no value or an effect; the truth of a
value, as a condition reads it, and the number a loop's bound counts, each
`none` at a value of another type, as a byte is no condition; and the value of
an index.  Values here are what the images tell apart (`NormalForms.img_inj`),
bit patterns and records of them: `char` 97 and `unsigned char` 97 are one
value. -/
structure Std (S : Sig) where
  Val : Type
  op : (φ : S.Form) → (Fin (S.arity φ) → Val) → Option Val
  truth : Val → Option Bool
  count : Val → Option Nat
  index : Nat → Val

/-- The arguments of a loop's step: the accumulator, the index, and the
values it captures. -/
def stepArgs {α : Type} {k : Nat} (a b : α) (ws : Fin k → α) : Fin (k + 2) → α :=
  fun j => if h0 : j.val = 0 then a else if h1 : j.val = 1 then b else ws ⟨j.val - 2, by omega⟩

theorem stepArgs_map {α β : Type} {k : Nat} (g : α → β) (a b : α) (ws : Fin k → α) :
    (fun j => g (stepArgs a b ws j)) = stepArgs (g a) (g b) (fun j => g (ws j)) := by
  funext j; simp only [stepArgs]; split
  · rfl
  · split <;> rfl

variable {St : Std S}

/-- The compiler's choice at a use of a template: the definition it calls there
and the required expressions it puts in, for the template and those of the use.
Where the compiler prefers an overload or a specialisation, the choice is that
one, and the translation reads the template all the same. -/
abbrev Pick (S : Sig) := Nat → (Nat → (m : Nat) → Tree S m) → Nat × (Nat → (m : Nat) → Tree S m)

/-- The choice without overloads: the template itself. -/
def own : Pick S := fun f fs => (f, fs)

/-- The value the standard gives a tree at values `η` of its parameters, in the
program `ds`.  A call initialises the parameters with the arguments and
evaluates the body (`[expr.call]`); a use of a template evaluates the
instantiated body (`[temp.point]`) of the definition the compiler chooses, `pk`.  A call the constraint names has no rule:
it occurs only in a template's body, which is evaluated once instantiated.  A
conditional evaluates its condition and then only the branch it selects
(`[expr.cond]`, `[stmt.if]`); a loop evaluates its bound, its start and the values
it captures, then the step's body, instantiated at the loop's record as at a
use, once for each index below the count, in order.  The step is a definition
of the translation, not one the compiler chooses among overloads, so the loop
reads it at its place and not through `pk`. -/
inductive Eval (St : Std S) (pk : Pick S) (ds : List (Defn S)) : {p : Nat} → (Fin p → St.Val) → Tree S p → St.Val → Prop where
  | param {p : Nat} {η : Fin p → St.Val} (i : Fin p) : Eval St pk ds η (.param i) (η i)
  | form {p : Nat} {η : Fin p → St.Val} {φ : S.Form} {args : Fin (S.arity φ) → Tree S p}
      {vs : Fin (S.arity φ) → St.Val} {v : St.Val} :
      (∀ j, Eval St pk ds η (args j) (vs j)) → St.op φ vs = some v →
      Eval St pk ds η (.form φ args) v
  | call {p : Nat} {η : Fin p → St.Val} {f k : Nat} {args : Fin k → Tree S p}
      {vs : Fin k → St.Val} {d : Defn S} {v : St.Val} :
      (∀ j, Eval St pk ds η (args j) (vs j)) → ds[f]? = some d →
      (h : d.params = k) → Eval St pk ds (fun i => vs (Fin.cast h i)) d.body v →
      Eval St pk ds η (.call f k args) v
  | use {p : Nat} {η : Fin p → St.Val} {f k : Nat} {fs : Nat → (m : Nat) → Tree S m}
      {args : Fin k → Tree S p} {vs : Fin k → St.Val} {d : Defn S} {v : St.Val} :
      (∀ j, Eval St pk ds η (args j) (vs j)) → ds[(pk f fs).1]? = some d →
      (h : d.params = k) →
      Eval St pk ds (fun i => vs (Fin.cast h i)) (Tree.inst (pk f fs).2 d.body) v →
      Eval St pk ds η (.use f k fs args) v
  | cond_t {p : Nat} {η : Fin p → St.Val} {c a b : Tree S p} {v w : St.Val} :
      Eval St pk ds η c v → St.truth v = some true → Eval St pk ds η a w → Eval St pk ds η (.cond c a b) w
  | cond_f {p : Nat} {η : Fin p → St.Val} {c a b : Tree S p} {v w : St.Val} :
      Eval St pk ds η c v → St.truth v = some false → Eval St pk ds η b w → Eval St pk ds η (.cond c a b) w
  | loop {p : Nat} {η : Fin p → St.Val} {f k : Nat} {gs : Nat → (m : Nat) → Tree S m} {n z : Tree S p}
      {cs : Fin k → Tree S p} {c v₀ : St.Val} {m : Nat} {ws : Fin k → St.Val} {d : Defn S}
      {vs : Nat → St.Val} :
      Eval St pk ds η n c → St.count c = some m → Eval St pk ds η z v₀ → (∀ j, Eval St pk ds η (cs j) (ws j)) →
      ds[f]? = some d → (h : d.params = k + 2) → vs 0 = v₀ →
      (∀ i, i < m →
        Eval St pk ds (fun j => stepArgs (vs i) (St.index i) ws (Fin.cast h j)) (Tree.inst gs d.body)
          (vs (i + 1))) →
      Eval St pk ds η (.loop f k gs n z cs) (vs m)

/-- A record, as data: the template's own record, whose fields are its
constraint's; or the record of a use, the required expressions `fs` read
inside the record `R` of the tree that makes the use. -/
inductive Rec (S : Sig) : Type where
  | own : Rec S
  | read : Rec S → (Nat → (m : Nat) → Tree S m) → Rec S

/-- The side of System F, kept abstract: the clause of a form with terms in its
holes; a definition's name applied; the field `r` of the template's own record
applied; a template applied to a record and to arguments; a conditional; an
iteration of a definition used at a record; the normal form; the image of a
value; and `ok`, the terms that are well typed, to which the cited theorems on
normal forms apply.  No constructor takes a function of terms. -/
structure Tgt (S : Sig) (St : Std S) where
  Tm : Type
  cl : (φ : S.Form) → (Fin (S.arity φ) → Tm) → Tm
  call : Nat → (k : Nat) → (Fin k → Tm) → Tm
  fld : Nat → (k : Nat) → (Fin k → Tm) → Tm
  use : Nat → (k : Nat) → Rec S → (Fin k → Tm) → Tm
  cond : Tm → Tm → Tm → Tm
  loop : Nat → (k : Nat) → Rec S → Tm → Tm → (Fin k → Tm) → Tm
  nf : Tm → Tm
  img : St.Val → Tm
  ok : Tm → Prop

/-- The image of a tree in the record `R`, with the terms `σ` for its
parameters and `fd` for the calls of a field. -/
def imageWith (T : Tgt S St) (R : Rec S) (fd : Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm) :
    {p : Nat} → (Fin p → T.Tm) → Tree S p → T.Tm
  | _, σ, .param i => σ i
  | _, σ, .call f k args => T.call f k (fun j => imageWith T R fd σ (args j))
  | _, σ, .form φ args => T.cl φ (fun j => imageWith T R fd σ (args j))
  | _, σ, .field r k args => fd r k (fun j => imageWith T R fd σ (args j))
  | _, σ, .use f k gs args => T.use f k (.read R gs) (fun j => imageWith T R fd σ (args j))
  | _, σ, .cond c a b => T.cond (imageWith T R fd σ c) (imageWith T R fd σ a) (imageWith T R fd σ b)
  | _, σ, .loop f k gs n z cs =>
      T.loop f k (.read R gs) (imageWith T R fd σ n) (imageWith T R fd σ z)
        (fun j => imageWith T R fd σ (cs j))

/-- A field of a record, applied: of the template's own record, its field; of
a use's, the image of the required expression at the arguments, β done. -/
def fieldImg (T : Tgt S St) : Rec S → Nat → (k : Nat) → (Fin k → T.Tm) → T.Tm
  | .own => T.fld
  | .read R fs => fun r k ts => imageWith T R (fieldImg T R) ts (fs r k)

/-- The image of a tree in the record `R`. -/
def image (T : Tgt S St) (R : Rec S) {p : Nat} (σ : Fin p → T.Tm) (t : Tree S p) : T.Tm :=
  imageWith T R (fieldImg T R) σ t

/-- `m` steps of the definition `f` from `z`, each a use of `f` at the record
`R`, with the images of the indices and the captured terms `ws`. -/
def stepN (T : Tgt S St) (f : Nat) (R : Rec S) {k : Nat} (ws : Fin k → T.Tm) (z : T.Tm) : Nat → T.Tm
  | 0 => z
  | m + 1 => T.use f (k + 2) R (stepArgs (stepN T f R ws z m) (T.img (St.index m)) ws)

/-- What the laws need of `ok`, each a textbook fact about System F, where `ok`
is being typable in the program's context of names.
(T1) Generation: the parts of a well-typed term are well typed (Barendregt
1992, Lemma 5.2.13).  The proofs apply a law, or the induction, to a part.
(T2) Subject reduction: a term to which a well-typed term reduces is well
typed (Barendregt 1992, Theorem 5.2.15).  The proofs follow two kinds of
reduction: parts to their normal forms (`ok_call`, `ok_use`, `ok_cond`,
`ok_loop`), as the congruences of `NormalForms` do, and a β step
(`ok_beta_call`, `ok_beta_use`), as `beta_call` and `beta_use` do.
`ok_beta_loop` is subject reduction for the paper's fold clause, and like
`beta_loop` it rests on that clause being correct.
A part of a form or of a field call is never reduced alone here, so neither
has a law of the second kind.  Nothing here says that a particular term is well
typed: that the image of a typed test is, is the one statement that no
citation supplies (`Jlt.Types.ImageOK`). -/
structure Typing (T : Tgt S St) (ds : List (Defn S)) : Prop where
  sub_cl : ∀ φ ts, T.ok (T.cl φ ts) → ∀ j, T.ok (ts j)
  sub_call : ∀ f k ts, T.ok (T.call f k ts) → ∀ j, T.ok (ts j)
  sub_fld : ∀ r k ts, T.ok (T.fld r k ts) → ∀ j, T.ok (ts j)
  sub_use : ∀ f k R ts, T.ok (T.use f k R ts) → ∀ j, T.ok (ts j)
  sub_cond : ∀ c a b, T.ok (T.cond c a b) → T.ok c ∧ T.ok a ∧ T.ok b
  sub_loop : ∀ f k R n z ws, T.ok (T.loop f k R n z ws) → T.ok n ∧ T.ok z ∧ ∀ j, T.ok (ws j)
  ok_call : ∀ f k ts, T.ok (T.call f k ts) → T.ok (T.call f k (fun j => T.nf (ts j)))
  ok_use : ∀ f k R ts, T.ok (T.use f k R ts) → T.ok (T.use f k R (fun j => T.nf (ts j)))
  ok_cond : ∀ c a b, T.ok (T.cond c a b) → T.ok (T.cond (T.nf c) a b)
  ok_loop : ∀ f k R n z ws, T.ok (T.loop f k R n z ws) →
    T.ok (T.loop f k R (T.nf n) (T.nf z) (fun j => T.nf (ws j)))
  ok_beta_call : ∀ f d k ts, T.ok (T.call f k ts) → ds[f]? = some d → (h : d.params = k) →
    T.ok (image T .own (fun i => ts (Fin.cast h i)) d.body)
  ok_beta_use : ∀ f d k R ts, T.ok (T.use f k R ts) → ds[f]? = some d → (h : d.params = k) →
    T.ok (image T R (fun i => ts (Fin.cast h i)) d.body)
  ok_beta_loop : ∀ f k R c m z ws, T.ok (T.loop f k R (T.img c) z ws) → St.count c = some m →
    T.ok (stepN T f R ws z m)

/-- What is taken from System F, as hypotheses.  Each law of normal forms
speaks only of a well-typed term, the compound term on its left, as the cited
theorems do: strong normalisation gives every well-typed term a normal form
(Girard, Lafont and Taylor 1989, Chapter 14; Barendregt 1992, Theorem 5.3.33),
and confluence makes it unique (Czajka 2022, Corollary 5.3).  `nf` is that
normal form, and a law says nothing of a term that is not well typed.  The
device is MetaCoq's, which states normalisation for well-typed terms only
(Sozeau et al. 2020).  What the laws need of `ok` is `Typing`.
(C1) The normal form of a term is determined by the normal forms of its
parts.  `nf_cond_br` asks both conditionals to be well typed, since the
branches it exchanges are not reducts of each other.
(C2) β: a definition's name applied has the normal form of its body at the
arguments, and a template applied to a record that of its body in that record; a
conditional on the image of a truth value has that of the branch it selects, and
says nothing at an image of another type, where the paper's term reduces to
neither branch.
(C2') `beta_loop`: an iteration whose bound is the image of a count has the normal
form of as many steps, each the step used at the iteration's record: Girard's recursion from iteration (Proofs and Types,
Section 11.5.1), with the index kept in `Bits^w` as in the paper's fold clause.
Part of it is no theorem of System F but the correctness of that clause, which
the paper argues: that its `nat` of a bit sequence counts as the standard does,
and that `k` increments from `0` normalise to the image of `k`.
(C3) The image of a value is in normal form, and distinct values have
distinct images (Definition Atom, Theorem Canonical forms).  Both hold of the
image as a term, typed or not, and ask for no `ok`.
(C4) A use and an iteration see their record only through its fields
applied: the record of the image is the tuple of the clauses of its fields,
each abstracted over its parameters (Definition Dictionary).  This is a
structural clause of the translation, not a theorem of System F.  With it
instantiation is substitution on the nose (`image_read`), so no congruence
under the abstractions is assumed. -/
structure NormalForms (T : Tgt S St) (ds : List (Defn S)) : Prop extends Typing T ds where
  nf_cl : ∀ φ ts, T.ok (T.cl φ ts) → T.nf (T.cl φ ts) = T.nf (T.cl φ (fun j => T.nf (ts j)))
  nf_call : ∀ f k ts, T.ok (T.call f k ts) →
    T.nf (T.call f k ts) = T.nf (T.call f k (fun j => T.nf (ts j)))
  nf_fld : ∀ r k ts, T.ok (T.fld r k ts) →
    T.nf (T.fld r k ts) = T.nf (T.fld r k (fun j => T.nf (ts j)))
  nf_use : ∀ f k R ts, T.ok (T.use f k R ts) →
    T.nf (T.use f k R ts) = T.nf (T.use f k R (fun j => T.nf (ts j)))
  nf_cond : ∀ c a b, T.ok (T.cond c a b) → T.nf (T.cond c a b) = T.nf (T.cond (T.nf c) a b)
  nf_cond_br : ∀ c a a' b b', T.ok (T.cond c a b) → T.ok (T.cond c a' b') →
    T.nf a = T.nf a' → T.nf b = T.nf b' → T.nf (T.cond c a b) = T.nf (T.cond c a' b')
  nf_loop : ∀ f k R n z ws, T.ok (T.loop f k R n z ws) →
    T.nf (T.loop f k R n z ws) = T.nf (T.loop f k R (T.nf n) (T.nf z) (fun j => T.nf (ws j)))
  use_fields : ∀ f k R R' ts, (∀ r m (us : Fin m → T.Tm), fieldImg T R r m us = fieldImg T R' r m us) →
    T.use f k R ts = T.use f k R' ts
  loop_fields : ∀ f k R R' n z ws,
    (∀ r m (us : Fin m → T.Tm), fieldImg T R r m us = fieldImg T R' r m us) →
    T.loop f k R n z ws = T.loop f k R' n z ws
  beta_call : ∀ f d k ts, T.ok (T.call f k ts) → ds[f]? = some d → (h : d.params = k) →
    T.nf (T.call f k ts) = T.nf (image T .own (fun i => ts (Fin.cast h i)) d.body)
  beta_use : ∀ f d k R ts, T.ok (T.use f k R ts) → ds[f]? = some d → (h : d.params = k) →
    T.nf (T.use f k R ts) = T.nf (image T R (fun i => ts (Fin.cast h i)) d.body)
  beta_cond_t : ∀ v a b, T.ok (T.cond (T.img v) a b) → St.truth v = some true →
    T.nf (T.cond (T.img v) a b) = T.nf a
  beta_cond_f : ∀ v a b, T.ok (T.cond (T.img v) a b) → St.truth v = some false →
    T.nf (T.cond (T.img v) a b) = T.nf b
  beta_loop : ∀ f k R c m z ws, T.ok (T.loop f k R (T.img c) z ws) → St.count c = some m →
    T.nf (T.loop f k R (T.img c) z ws) = T.nf (stepN T f R ws z m)
  nf_img : ∀ v, T.nf (T.img v) = T.img v
  img_inj : ∀ v w, T.img v = T.img w → v = w

/-- (A) Each clause is adequate (Definition Adequate). -/
structure Adequate (T : Tgt S St) : Prop where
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
  | cond c a b ihc iha ihb => simp only [Tree.subst, imageWith, ihc, iha, ihb]
  | loop f k gs n z cs _ ihn ihz ihc => simp only [Tree.subst, imageWith, ihn, ihz, ihc]

/-- **Instantiation is substitution.**  A tree in the record of a use, the
required expressions `fs` read in `R`, has as image the instantiated tree in
`R`.  The two records of a nested use have the same fields, and by (C4) that
is enough. -/
theorem image_read (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (R : Rec S) (fs : Nat → (m : Nat) → Tree S m)
    {p : Nat} (t : Tree S p) (σ : Fin p → T.Tm) :
    image T (.read R fs) σ t = image T R σ (Tree.inst fs t) := by
  induction t with
  | param i => rfl
  | call f k args ih =>
    simp only [image, imageWith, Tree.inst] at *
    simp only [ih]
  | form φ args ih =>
    simp only [image, imageWith, Tree.inst] at *
    simp only [ih]
  | field r k args ih =>
    simp only [image, imageWith, Tree.inst, fieldImg] at *
    rw [imageWith_subst]
    simp only [ih]
  | use f k gs args ihg ih =>
    simp only [image, imageWith, Tree.inst] at *
    rw [F.use_fields f k _ (.read R (fun r m => Tree.inst fs (gs r m)))]
    · simp only [ih]
    · intro r m us
      exact ihg r m us
  | cond c a b ihc iha ihb =>
    simp only [image, imageWith, Tree.inst] at *
    simp only [ihc, iha, ihb]
  | loop f k gs n z cs ihg ihn ihz ihc =>
    simp only [image, imageWith, Tree.inst] at *
    rw [F.loop_fields f k _ (.read R (fun r m => Tree.inst fs (gs r m)))]
    · simp only [ihn, ihz, ihc]
    · intro r m us
      exact ihg r m us

/-- **Instantiation.**  A tree in the record of a use, the required
expressions `fs` read in `R`, has the normal form of the instantiated tree in
`R`. -/
theorem inst_nf (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (R : Rec S) (fs : Nat → (m : Nat) → Tree S m)
    {p : Nat} (t : Tree S p) (σ : Fin p → T.Tm) :
    T.nf (image T (.read R fs) σ t) = T.nf (image T R σ (Tree.inst fs t)) := by
  rw [image_read T ds F R fs t σ]

/-- Normal forms of a well-typed conditional and of a well-typed iteration
depend only on those of their parts. -/
theorem cond_congr (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds) (c a b c' a' b' : T.Tm)
    (ho : T.ok (T.cond c a b)) (ho' : T.ok (T.cond c' a' b'))
    (hc : T.nf c = T.nf c') (ha : T.nf a = T.nf a') (hb : T.nf b = T.nf b') :
    T.nf (T.cond c a b) = T.nf (T.cond c' a' b') := by
  have h1 := F.ok_cond c a b ho
  have h2 := F.ok_cond c' a' b' ho'
  rw [hc] at h1
  rw [F.nf_cond c a b ho, hc, F.nf_cond c' a' b' ho']
  exact F.nf_cond_br _ a a' b b' h1 h2 ha hb

theorem loop_congr (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds) (f k : Nat) (R : Rec S)
    (n z n' z' : T.Tm) (ws ws' : Fin k → T.Tm)
    (ho : T.ok (T.loop f k R n z ws)) (ho' : T.ok (T.loop f k R n' z' ws'))
    (hn : T.nf n = T.nf n') (hz : T.nf z = T.nf z') (hw : ∀ j, T.nf (ws j) = T.nf (ws' j)) :
    T.nf (T.loop f k R n z ws) = T.nf (T.loop f k R n' z' ws') := by
  rw [F.nf_loop f k R n z ws ho, hn, hz, F.nf_loop f k R n' z' ws' ho']; simp only [hw]

/-- The normal form of a well-typed image depends only on the normal forms of
the terms for the parameters, where the other image is well typed too. -/
theorem nf_image (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds) (R : Rec S) :
    ∀ {p : Nat} (t : Tree S p) (σ σ' : Fin p → T.Tm), (∀ i, T.nf (σ i) = T.nf (σ' i)) →
      T.ok (image T R σ t) → T.ok (image T R σ' t) →
      T.nf (image T R σ t) = T.nf (image T R σ' t) := by
  induction R with
  | own =>
    intro p t
    induction t with
    | param i => intro σ σ' h _ _; exact h i
    | call f k args ih =>
      intro σ σ' h ho ho'; simp only [image, imageWith] at *
      rw [F.nf_call _ _ _ ho, F.nf_call _ _ _ ho']
      simp only [fun j => ih j σ σ' h (F.sub_call _ _ _ ho j) (F.sub_call _ _ _ ho' j)]
    | form φ args ih =>
      intro σ σ' h ho ho'; simp only [image, imageWith] at *
      rw [F.nf_cl _ _ ho, F.nf_cl _ _ ho']
      simp only [fun j => ih j σ σ' h (F.sub_cl _ _ ho j) (F.sub_cl _ _ ho' j)]
    | field r k args ih =>
      intro σ σ' h ho ho'; simp only [image, imageWith, fieldImg] at *
      rw [F.nf_fld _ _ _ ho, F.nf_fld _ _ _ ho']
      simp only [fun j => ih j σ σ' h (F.sub_fld _ _ _ ho j) (F.sub_fld _ _ _ ho' j)]
    | use f k gs args _ ih =>
      intro σ σ' h ho ho'; simp only [image, imageWith] at *
      rw [F.nf_use _ _ _ _ ho, F.nf_use _ _ _ _ ho']
      simp only [fun j => ih j σ σ' h (F.sub_use _ _ _ _ ho j) (F.sub_use _ _ _ _ ho' j)]
    | cond c a b ihc iha ihb =>
      intro σ σ' h ho ho'; simp only [image, imageWith] at *
      have s := F.sub_cond _ _ _ ho
      have s' := F.sub_cond _ _ _ ho'
      exact cond_congr T ds F _ _ _ _ _ _ ho ho' (ihc σ σ' h s.1 s'.1) (iha σ σ' h s.2.1 s'.2.1)
        (ihb σ σ' h s.2.2 s'.2.2)
    | loop f k gs n z cs _ ihn ihz ihc =>
      intro σ σ' h ho ho'; simp only [image, imageWith] at *
      have s := F.sub_loop _ _ _ _ _ _ ho
      have s' := F.sub_loop _ _ _ _ _ _ ho'
      exact loop_congr T ds F f k _ _ _ _ _ _ _ ho ho' (ihn σ σ' h s.1 s'.1) (ihz σ σ' h s.2.1 s'.2.1)
        (fun j => ihc j σ σ' h (s.2.2 j) (s'.2.2 j))
  | read R fs ihR =>
    intro p t σ σ' h ho ho'
    rw [image_read T ds F R fs t σ] at ho ⊢
    rw [image_read T ds F R fs t σ'] at ho' ⊢
    exact ihR (Tree.inst fs t) σ σ' h ho ho'

/-- The steps of a well-typed iteration's unfolding are well typed: each step
is a part of the next. -/
theorem ok_stepN (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds) (f : Nat) (R : Rec S)
    {k : Nat} (ws : Fin k → T.Tm) (z : T.Tm) :
    ∀ m₀, T.ok (stepN T f R ws z m₀) → ∀ m, m ≤ m₀ → T.ok (stepN T f R ws z m) := by
  intro m₀
  induction m₀ with
  | zero => intro h m hm; rw [Nat.le_zero.mp hm]; exact h
  | succ m₀ ih =>
    intro h m hm
    rcases Nat.lt_or_eq_of_le hm with hlt | heq
    · refine ih ?_ m (Nat.le_of_lt_succ hlt)
      have := F.sub_use _ _ _ _ h ⟨0, by omega⟩
      simpa [stepArgs] using this
    · rw [heq]; exact h

/-- **Lemma Values.**  The image of a tree at the images of the parameters,
where it is well typed, has as its normal form the image of the value the
standard gives the tree; at a use of a template, through its instantiated body.
Here every use calls the template itself; `Jlt.Types.adequacy_test` adds the
overloads. -/
theorem values (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    {p : Nat} {η : Fin p → St.Val} {t : Tree S p} {v : St.Val} (e : Eval St own ds η t v) :
    ∀ R, T.ok (image T R (fun i => T.img (η i)) t) →
      T.nf (image T R (fun i => T.img (η i)) t) = T.img v := by
  induction e with
  | param i => intro R _; simp [image, imageWith, F.nf_img]
  | @form p η φ args vs v _ hop ih =>
    intro R ho
    simp only [image, imageWith] at *
    rw [F.nf_cl _ _ ho]
    have ih' := fun j => ih j R (F.sub_cl _ _ ho j)
    simp only [ih']
    exact agrees φ vs v hop
  | @call p η f k args vs d v _ hd h _ iha ihb =>
    intro R ho
    simp only [image, imageWith] at *
    have ho' := F.ok_call _ _ _ ho
    have iha' := fun j => iha j R (F.sub_call _ _ _ ho j)
    rw [F.nf_call _ _ _ ho]
    simp only [iha'] at ho' ⊢
    rw [F.beta_call f d k _ ho' hd h]
    exact ihb .own (F.ok_beta_call f d k _ ho' hd h)
  | @use p η f k fs args vs d v _ hd h _ iha ihb =>
    intro R ho
    simp only [image, imageWith] at *
    have ho' := F.ok_use _ _ _ _ ho
    have iha' := fun j => iha j R (F.sub_use _ _ _ _ ho j)
    rw [F.nf_use _ _ _ _ ho]
    simp only [iha'] at ho' ⊢
    have hb := F.ok_beta_use f d k _ _ ho' hd h
    rw [F.beta_use f d k _ _ ho' hd h, image_read T ds F R fs d.body]
    rw [image_read T ds F R fs d.body] at hb
    exact ihb R hb
  | @cond_t p η c a b v w _ ht _ ihc iha =>
    intro R ho
    simp only [image, imageWith] at *
    have s := F.sub_cond _ _ _ ho
    have hc := ihc R s.1
    have ho' := F.ok_cond _ _ _ ho
    rw [hc] at ho'
    rw [F.nf_cond _ _ _ ho, hc, F.beta_cond_t v _ _ ho' ht]
    exact iha R s.2.1
  | @cond_f p η c a b v w _ hf _ ihc ihb =>
    intro R ho
    simp only [image, imageWith] at *
    have s := F.sub_cond _ _ _ ho
    have hc := ihc R s.1
    have ho' := F.ok_cond _ _ _ ho
    rw [hc] at ho'
    rw [F.nf_cond _ _ _ ho, hc, F.beta_cond_f v _ _ ho' hf]
    exact ihb R s.2.2
  | @loop p η f k gs n z cs c v₀ m₀ ws d vs _ hm _ _ hd h h0 _ ihn ihz ihc ihs =>
    intro R ho
    simp only [image, imageWith] at *
    have s := F.sub_loop _ _ _ _ _ _ ho
    have hn := ihn R s.1
    have hz := ihz R s.2.1
    have hc : (fun j => T.nf (imageWith T R (fieldImg T R) (fun i => T.img (η i)) (cs j))) =
        (fun j => T.img (ws j)) := funext (fun j => ihc j R (s.2.2 j))
    have ho' := F.ok_loop _ _ _ _ _ _ ho
    rw [hn, hz, hc] at ho'
    rw [F.nf_loop _ _ _ _ _ _ ho, hn, hz, hc, F.beta_loop f k _ c m₀ _ _ ho' hm]
    have okS := ok_stepN T ds F f _ _ _ m₀ (F.ok_beta_loop f k _ c m₀ _ _ ho' hm)
    have key : ∀ m, m ≤ m₀ →
        T.nf (stepN T f (.read R gs) (fun j => T.img (ws j)) (T.img v₀) m) = T.img (vs m) := by
      intro m
      induction m with
      | zero => intro _; rw [stepN, F.nf_img, h0]
      | succ m ihm =>
        intro hm
        have hs := okS (m + 1) hm
        rw [stepN] at hs ⊢
        have hs' := F.ok_use _ _ _ _ hs
        rw [F.nf_use _ _ _ _ hs]
        rw [stepArgs_map, ihm (Nat.le_of_succ_le hm), F.nf_img] at hs' ⊢
        simp only [F.nf_img] at hs' ⊢
        have hb := F.ok_beta_use f d (k + 2) _ _ hs' hd h
        rw [F.beta_use f d (k + 2) _ _ hs' hd h]
        have e2 : (fun i => stepArgs (T.img (vs m)) (T.img (St.index m)) (fun j => T.img (ws j))
              (Fin.cast h i)) = (fun i => T.img (stepArgs (vs m) (St.index m) ws (Fin.cast h i))) := by
          funext i; rw [← stepArgs_map]
        rw [e2, image_read T ds F R gs d.body] at hb ⊢
        exact ihs m hm R hb
    exact key _ (Nat.le_refl _)

/-- The standard gives a tree at most one value. -/
theorem deterministic {pk : Pick S} {ds : List (Defn S)} {p : Nat} {η : Fin p → St.Val} {t : Tree S p}
    {v : St.Val} (e : Eval St pk ds η t v) : ∀ {w}, Eval St pk ds η t w → v = w := by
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
  | @cond_t p η c a b v w _ ht _ ihc iha =>
    intro w' e'
    cases e' with
    | cond_t hc' _ ha' => exact iha ha'
    | cond_f hc' hf' _ => rw [← ihc hc'] at hf'; rw [ht] at hf'; cases hf'
  | @cond_f p η c a b v w _ hf _ ihc ihb =>
    intro w' e'
    cases e' with
    | cond_t hc' ht' _ => rw [← ihc hc'] at ht'; rw [hf] at ht'; cases ht'
    | cond_f hc' _ hb' => exact ihb hb'
  | @loop p η f k gs n z cs c v₀ m₀ ws d vs _ hm _ _ hd h h0 _ ihn ihz ihc ihs =>
    intro w e'
    cases e' with
    | @loop _ _ _ _ _ _ _ _ c' v₀' m₀' ws' d' vs' hn' hm' hz' hc' hd' h' h0' hs' =>
      have ec : c = c' := ihn hn'
      subst ec
      rw [hm] at hm'
      cases hm'
      have ev : v₀ = v₀' := ihz hz'
      have ew : ws = ws' := funext (fun j => ihc j (hc' j))
      subst ew
      rw [hd] at hd'
      cases hd'
      have key : ∀ m, m ≤ m₀ → vs m = vs' m := by
        intro m
        induction m with
        | zero => intro _; rw [h0, h0', ev]
        | succ m ihm =>
          intro hm
          have e1 := hs' m hm
          rw [← ihm (Nat.le_of_succ_le hm)] at e1
          exact ihs m hm e1
      exact key _ (Nat.le_refl _)

/-- **Theorem Adequacy**, for a test with templates: where the standard gives
the test a value and the test's image is well typed, that value is unique, the
meaning of the test is the image of that value, and a value whose image is the
meaning is that value.  That the image is well typed is the hypothesis `hok`,
for which no citation stands (`Jlt.Types.ImageOK`); every other term the proof
meets is well typed by `Typing`. -/
theorem adequacy (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    {t : Tree S 0} {v : St.Val} (e : Eval St own ds Fin.elim0 t v)
    (hok : T.ok (image T .own Fin.elim0 t)) :
    (∀ w, Eval St own ds Fin.elim0 t w → w = v) ∧
    T.nf (image T .own Fin.elim0 t) = T.img v ∧
    (∀ u, T.nf (image T .own Fin.elim0 t) = T.img u → u = v) := by
  have hf : (fun i : Fin 0 => T.img (Fin.elim0 i : St.Val)) = Fin.elim0 := funext (fun i => i.elim0)
  have hv : T.nf (image T .own Fin.elim0 t) = T.img v := by
    have := values T ds F agrees e .own (by rw [hf]; exact hok)
    rwa [hf] at this
  exact ⟨fun w e' => (deterministic e e').symm, hv, fun u hu => F.img_inj u v (hu.symm.trans hv)⟩

/-! ## Well-formed programs -/

/-- Whether a tree has a call of field `r` at `m` arguments, also inside the
required expressions of a use it makes. -/
def Tree.Uses : {p : Nat} → Tree S p → Nat → Nat → Prop
  | _, .param _, _, _ => False
  | _, .call _ _ args, r, m => ∃ j, (args j).Uses r m
  | _, .form _ args, r, m => ∃ j, (args j).Uses r m
  | _, .field r' k args, r, m => (r' = r ∧ k = m) ∨ ∃ j, (args j).Uses r m
  | _, .use _ _ gs args, r, m => (∃ r' m', (gs r' m').Uses r m) ∨ ∃ j, (args j).Uses r m
  | _, .cond c a b, r, m => c.Uses r m ∨ a.Uses r m ∨ b.Uses r m
  | _, .loop _ _ gs n z cs, r, m =>
      (∃ r' m', (gs r' m').Uses r m) ∨ n.Uses r m ∨ z.Uses r m ∨ ∃ j, (cs j).Uses r m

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
  | cond c a b ihc iha ihb =>
    simp only [Tree.inst]
    rw [ihc (fun r m hu => h r m (Or.inl hu)), iha (fun r m hu => h r m (Or.inr (Or.inl hu))),
      ihb (fun r m hu => h r m (Or.inr (Or.inr hu)))]
  | loop f k gs n z cs ihg ihn ihz ihc =>
    simp only [Tree.inst]
    rw [ihn (fun r m hu => h r m (Or.inr (Or.inl hu))),
      ihz (fun r m hu => h r m (Or.inr (Or.inr (Or.inl hu))))]
    congr
    · funext r m; exact ihg r m (fun r' m' hu => h r' m' (Or.inl ⟨r, m, hu⟩))
    · funext j; exact ihc j (fun r m hu => h r m (Or.inr (Or.inr (Or.inr ⟨j, hu⟩))))

/-- Which forms have a value everywhere (`free`), and for the others the
guards: a form at some of the parts, with its truth.  A guard of `/` is a test
that its divisor is not `0`, true; another, that it is `0`, false.  These are
data that a check reads; `Jlt.Types.Domains` states what they promise. -/
structure Guards (S : Sig) where
  free : S.Form → Prop
  guards : (φ g : S.Form) → (Fin (S.arity g) → Fin (S.arity φ)) → Bool → Prop

/-- A tree of a definition before `n`'s place: calls of plain definitions and
uses of templates before it, with as many arguments as they have parameters,
every required expression of a use well formed (a record has entries beyond
the fields its constraint names only in this encoding, and those can be taken
to be constants); calls of a field only where `fields` (in a template's body);
a form that is not free only where a condition in force, with its truth, is
one of its guards at its parts (a conditional's condition is in force, true
in the first branch and false in the second); a loop's step a definition
before it, with two parameters more than the values it captures, and the
loop's record well formed as a use's is. -/
def Tree.WF (D : Guards S) (ds : List (Defn S)) (n : Nat) (fields : Bool) :
    {p : Nat} → List (Tree S p × Bool) → Tree S p → Prop
  | _, _, .param _ => True
  | _, G, .call f k args =>
      f < n ∧ (∃ d, ds[f]? = some d ∧ d.params = k ∧ ∀ r m, ¬ d.body.Uses r m) ∧
      ∀ j, (args j).WF D ds n fields G
  | _, G, .form φ args =>
      (D.free φ ∨ ∃ g sel b, D.guards φ g sel b ∧ (.form g (fun j => args (sel j)), b) ∈ G) ∧
      ∀ j, (args j).WF D ds n fields G
  | _, G, .field _ _ args => fields = true ∧ ∀ j, (args j).WF D ds n fields G
  | _, G, .use f k gs args =>
      f < n ∧ (∃ d, ds[f]? = some d ∧ d.params = k) ∧ (∀ r m, (gs r m).WF D ds n fields []) ∧
      ∀ j, (args j).WF D ds n fields G
  | _, G, .cond c a b =>
      c.WF D ds n fields G ∧ a.WF D ds n fields ((c, true) :: G) ∧
      b.WF D ds n fields ((c, false) :: G)
  | _, G, .loop f k gs m z cs =>
      f < n ∧ (∃ d, ds[f]? = some d ∧ d.params = k + 2) ∧ (∀ r m', (gs r m').WF D ds n fields []) ∧
      m.WF D ds n fields G ∧ z.WF D ds n fields G ∧ ∀ j, (cs j).WF D ds n fields G

/-- Each definition's body uses only definitions before it. -/
def WF (D : Guards S) (ds : List (Defn S)) : Prop :=
  ∀ (i : Nat) (d : Defn S), ds[i]? = some d → d.body.WF D ds i true []

/-- A tree well formed without fields calls no field, in required
expressions neither. -/
theorem noUse_of_WF (D : Guards S) (ds : List (Defn S)) (n : Nat) {p : Nat} (t : Tree S p) :
    ∀ G, t.WF D ds n false G → ∀ r m, ¬ t.Uses r m := by
  induction t with
  | param i => intro _ _ _ _ h; exact h
  | call f k args ih => intro G ⟨_, _, hw⟩ r m ⟨j, hu⟩; exact ih j G (hw j) r m hu
  | form φ args ih => intro G ⟨_, hw⟩ r m ⟨j, hu⟩; exact ih j G (hw j) r m hu
  | field r' k args _ => intro G ⟨h, _⟩; exact absurd h Bool.false_ne_true
  | use f k gs args ihg ih =>
    intro G ⟨_, _, hgs, hw⟩ r m hu
    rcases hu with ⟨r', m', hu⟩ | ⟨j, hu⟩
    · exact ihg r' m' [] (hgs r' m') r m hu
    · exact ih j G (hw j) r m hu
  | cond c a b ihc iha ihb =>
    intro G ⟨hc, ha, hb⟩ r m hu
    rcases hu with hu | hu | hu
    · exact ihc G hc r m hu
    · exact iha _ ha r m hu
    · exact ihb _ hb r m hu
  | loop f k gs n z cs ihg ihn ihz ihc =>
    intro G ⟨_, _, hgs, hn, hz, hc⟩ r m hu
    rcases hu with ⟨r', m', hu⟩ | hu | hu | ⟨j, hu⟩
    · exact ihg r' m' [] (hgs r' m') r m hu
    · exact ihn G hn r m hu
    · exact ihz G hz r m hu
    · exact ihc j G (hc j) r m hu

/-- Substituting evaluated trees for the parameters keeps the value. -/
theorem eval_subst {pk : Pick S} {ds : List (Defn S)} {q : Nat} {η : Fin q → St.Val}
    {p : Nat} {w : Fin p → St.Val} {e : Tree S p} {v : St.Val} (he : Eval St pk ds w e v) :
    ∀ (τ : Fin p → Tree S q), (∀ i, Eval St pk ds η (τ i) (w i)) →
      Eval St pk ds η (Tree.subst τ e) v := by
  induction he with
  | param i => intro τ hτ; exact hτ i
  | form _ hop ih => intro τ hτ; exact .form (fun j => ih j τ hτ) hop
  | call _ hd h hb iha _ => intro τ hτ; exact .call (fun j => iha j τ hτ) hd h hb
  | use _ hd h hb iha _ => intro τ hτ; exact .use (fun j => iha j τ hτ) hd h hb
  | cond_t _ ht _ ihc iha => intro τ hτ; exact .cond_t (ihc τ hτ) ht (iha τ hτ)
  | cond_f _ hf _ ihc ihb => intro τ hτ; exact .cond_f (ihc τ hτ) hf (ihb τ hτ)
  | loop _ hm _ _ hd h h0 hs ihn ihz ihc _ =>
    intro τ hτ; exact .loop (ihn τ hτ) hm (ihz τ hτ) (fun j => ihc j τ hτ) hd h h0 hs

end Jlt.Templates
