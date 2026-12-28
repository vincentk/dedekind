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
iteration of a definition used at a record; the normal form; the image of a value.  No constructor takes a function of terms. -/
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

/-- What is taken from System F, as hypotheses; the cited theorems and the
paper's structural clauses give them.  Terms here are abstract and untyped, and
some are images of no typed term.  `nf` is read as a choice of one term from each
class of β-equal terms, the normal form where there is one; that such classes of
normal forms are single is confluence, which holds of untyped terms too.
(C1) The normal form of a term is determined by the normal forms of its
parts; two records whose fields, applied, have the same normal forms at all
arguments, variables among them, make the same use, as both are functions of
those arguments (`nf_rec`: congruence under the abstractions, no η); the same
holds of the record of an iteration's step (`nf_loop_rec`).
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
distinct images (Definition Atom, Theorem Canonical forms). -/
structure NormalForms (T : Tgt S St) (ds : List (Defn S)) : Prop where
  nf_cl : ∀ φ ts, T.nf (T.cl φ ts) = T.nf (T.cl φ (fun j => T.nf (ts j)))
  nf_call : ∀ f k ts, T.nf (T.call f k ts) = T.nf (T.call f k (fun j => T.nf (ts j)))
  nf_fld : ∀ r k ts, T.nf (T.fld r k ts) = T.nf (T.fld r k (fun j => T.nf (ts j)))
  nf_use : ∀ f k R ts, T.nf (T.use f k R ts) = T.nf (T.use f k R (fun j => T.nf (ts j)))
  nf_cond : ∀ c a b, T.nf (T.cond c a b) = T.nf (T.cond (T.nf c) a b)
  nf_cond_br : ∀ c a a' b b', T.nf a = T.nf a' → T.nf b = T.nf b' →
    T.nf (T.cond c a b) = T.nf (T.cond c a' b')
  nf_loop : ∀ f k R n z ws,
    T.nf (T.loop f k R n z ws) = T.nf (T.loop f k R (T.nf n) (T.nf z) (fun j => T.nf (ws j)))
  nf_loop_rec : ∀ f k R R' n z ws,
    (∀ r m (us : Fin m → T.Tm), T.nf (fieldImg T R r m us) = T.nf (fieldImg T R' r m us)) →
    T.nf (T.loop f k R n z ws) = T.nf (T.loop f k R' n z ws)
  nf_rec : ∀ f k R R' ts,
    (∀ r m (us : Fin m → T.Tm), T.nf (fieldImg T R r m us) = T.nf (fieldImg T R' r m us)) →
    T.nf (T.use f k R ts) = T.nf (T.use f k R' ts)
  beta_call : ∀ f d k ts, ds[f]? = some d → (h : d.params = k) →
    T.nf (T.call f k ts) = T.nf (image T .own (fun i => ts (Fin.cast h i)) d.body)
  beta_use : ∀ f d k R ts, ds[f]? = some d → (h : d.params = k) →
    T.nf (T.use f k R ts) = T.nf (image T R (fun i => ts (Fin.cast h i)) d.body)
  beta_cond_t : ∀ v a b, St.truth v = some true → T.nf (T.cond (T.img v) a b) = T.nf a
  beta_cond_f : ∀ v a b, St.truth v = some false → T.nf (T.cond (T.img v) a b) = T.nf b
  beta_loop : ∀ f k R c m z ws, St.count c = some m →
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

/-- Normal forms of a conditional and of an iteration depend only on those of
their parts. -/
theorem cond_congr (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds) (c a b c' a' b' : T.Tm)
    (hc : T.nf c = T.nf c') (ha : T.nf a = T.nf a') (hb : T.nf b = T.nf b') :
    T.nf (T.cond c a b) = T.nf (T.cond c' a' b') := by
  rw [F.nf_cond, hc, ← F.nf_cond, F.nf_cond_br c' a a' b b' ha hb]

theorem loop_congr (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds) (f k : Nat) (R : Rec S)
    (n z n' z' : T.Tm) (ws ws' : Fin k → T.Tm)
    (hn : T.nf n = T.nf n') (hz : T.nf z = T.nf z') (hw : ∀ j, T.nf (ws j) = T.nf (ws' j)) :
    T.nf (T.loop f k R n z ws) = T.nf (T.loop f k R n' z' ws') := by
  rw [F.nf_loop, hn, hz, F.nf_loop f k R n' z' ws']; simp only [hw]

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
    | cond c a b ihc iha ihb =>
      intro σ σ' h; simp only [image, imageWith] at *
      exact cond_congr T ds F _ _ _ _ _ _ (ihc σ σ' h) (iha σ σ' h) (ihb σ σ' h)
    | loop f k gs n z cs _ ihn ihz ihc =>
      intro σ σ' h; simp only [image, imageWith] at *
      exact loop_congr T ds F f k _ _ _ _ _ _ _ (ihn σ σ' h) (ihz σ σ' h) (fun j => ihc j σ σ' h)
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
    | cond c a b ihc iha ihb =>
      intro σ σ' h; simp only [image, imageWith] at *
      exact cond_congr T ds F _ _ _ _ _ _ (ihc σ σ' h) (iha σ σ' h) (ihb σ σ' h)
    | loop f k gs n z cs _ ihn ihz ihc =>
      intro σ σ' h; simp only [image, imageWith] at *
      exact loop_congr T ds F f k _ _ _ _ _ _ _ (ihn σ σ' h) (ihz σ σ' h) (fun j => ihc j σ σ' h)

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
  | cond c a b ihc iha ihb =>
    simp only [image, imageWith, Tree.inst] at *
    exact cond_congr T ds F _ _ _ _ _ _ (ihc σ) (iha σ) (ihb σ)
  | loop f k gs n z cs ihg ihn ihz ihc =>
    simp only [image, imageWith, Tree.inst] at *
    rw [loop_congr T ds F f k _ _ _ _ _ _ _ (ihn σ) (ihz σ) (fun j => ihc j σ)]
    apply F.nf_loop_rec
    intro r m us
    simp only [fieldImg]
    exact ihg r m us

/-- **Lemma Values.**  The image of a tree at the images of the parameters has
as its normal form the image of the value the standard gives the tree; at a
use of a template, through its instantiated body.  Here every use calls the
template itself; `Jlt.Types.adequacy_test` adds the overloads. -/
theorem values (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    {p : Nat} {η : Fin p → St.Val} {t : Tree S p} {v : St.Val} (e : Eval St own ds η t v) :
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
  | @cond_t p η c a b v w _ ht _ ihc iha =>
    intro R
    simp only [image, imageWith] at *
    rw [F.nf_cond, ihc R, F.beta_cond_t v _ _ ht]
    exact iha R
  | @cond_f p η c a b v w _ hf _ ihc ihb =>
    intro R
    simp only [image, imageWith] at *
    rw [F.nf_cond, ihc R, F.beta_cond_f v _ _ hf]
    exact ihb R
  | @loop p η f k gs n z cs c v₀ m₀ ws d vs _ hm _ _ hd h h0 _ ihn ihz ihc ihs =>
    intro R
    simp only [image, imageWith] at *
    rw [F.nf_loop, ihn R, ihz R]
    have hc : (fun j => T.nf (imageWith T R (fieldImg T R) (fun i => T.img (η i)) (cs j))) =
        (fun j => T.img (ws j)) := funext (fun j => ihc j R)
    rw [hc, F.beta_loop f k _ c m₀ _ _ hm]
    have key : ∀ m, m ≤ m₀ →
        T.nf (stepN T f (.read R gs) (fun j => T.img (ws j)) (T.img v₀) m) = T.img (vs m) := by
      intro m
      induction m with
      | zero => intro _; rw [stepN, F.nf_img, h0]
      | succ m ihm =>
        intro hm
        rw [stepN, F.nf_use, stepArgs_map, ihm (Nat.le_of_succ_le hm), F.nf_img]
        simp only [F.nf_img]
        rw [F.beta_use f d (k + 2) _ _ hd h]
        have e2 : (fun i => stepArgs (T.img (vs m)) (T.img (St.index m)) (fun j => T.img (ws j))
              (Fin.cast h i)) = (fun i => T.img (stepArgs (vs m) (St.index m) ws (Fin.cast h i))) := by
          funext i; rw [← stepArgs_map]
        rw [e2, inst_nf T ds F R gs d.body]
        exact ihs m hm R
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
the test a value, that value is unique, the meaning of the test is the image
of that value, and a value whose image is the meaning is that value. -/
theorem adequacy (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (agrees : ∀ φ vs v, St.op φ vs = some v → T.nf (T.cl φ (fun j => T.img (vs j))) = T.img v)
    {t : Tree S 0} {v : St.Val} (e : Eval St own ds Fin.elim0 t v) :
    (∀ w, Eval St own ds Fin.elim0 t w → w = v) ∧
    T.nf (image T .own Fin.elim0 t) = T.img v ∧
    (∀ u, T.nf (image T .own Fin.elim0 t) = T.img u → u = v) := by
  have hv : T.nf (image T .own Fin.elim0 t) = T.img v := by
    have := values T ds F agrees e .own
    rwa [show (fun i : Fin 0 => T.img (Fin.elim0 i : St.Val)) = Fin.elim0 from
      funext (fun i => i.elim0)] at this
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
