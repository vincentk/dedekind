import Jlt.Templates

/-!
# The hypotheses of `Jlt.Templates` have a model, with definitions and templates

A check that `NormalForms` and `Adequate` hold together, for programs with
definitions and templates, with distinct values kept distinct.  It is not a
model of System F: a term is a meaning, a value of the standard or none, and
the normal form is the identity.  A call means the body of its definition at
the arguments, a use the body read through the use's record, and a field of
a record the required expression in the record that makes the use.
Meanings are defined in program order, so the two β hypotheses hold for every
program whose bodies, required expressions included, name only earlier
definitions (`Ordered`).  At the end, `example_program` and `example2` apply
`adequacy_test` to programs with templates: a use, and a template that uses
a template and passes its own field on.
-/

set_option autoImplicit false

namespace Jlt.Model
open Jlt.Templates

variable {S : Sig} {St : Std S}

/-- All parts have a value: then their values. -/
def allSome {α : Type} {n : Nat} (f : Fin n → Option α) : Option (Fin n → α) :=
  if h : ∀ j, (f j).isSome = true then some (fun j => (f j).get (h j)) else none

theorem allSome_some {α : Type} {n : Nat} (vs : Fin n → α) :
    allSome (fun j => some (vs j)) = some vs := by
  simp [allSome]

/-- The meaning of a record's field at the meanings of its arguments. -/
abbrev Oracle (St : Std S) := Nat → (m : Nat) → (Fin m → Option St.Val) → Option St.Val

/-- The meaning of each definition, given a record and arguments. -/
abbrev Env (St : Std S) := Nat → (k : Nat) → Oracle St → (Fin k → Option St.Val) → Option St.Val

/-- The record of a definition that is no template: no field has a meaning. -/
def noFields : Oracle St := fun _ _ _ => none

/-- The meaning of a tree in the meanings `env` of the definitions, with the
record `fo` and the meanings `σ` of its parameters. -/
def den (env : Env St) (fo : Oracle St) : {p : Nat} → (Fin p → Option St.Val) → Tree S p → Option St.Val
  | _, σ, .param i => σ i
  | _, σ, .call f k args => env f k noFields (fun j => den env fo σ (args j))
  | _, σ, .form φ args => (allSome (fun j => den env fo σ (args j))).bind (St.op φ)
  | _, σ, .field r k args => fo r k (fun j => den env fo σ (args j))
  | _, σ, .use f k gs args =>
      env f k (fun r m us => den env fo us (gs r m)) (fun j => den env fo σ (args j))

/-- The meaning of definition `g`: its body, in the meanings of the
definitions before it. -/
def meaning (ds : List (Defn S)) (g : Nat) : (k : Nat) → Oracle St → (Fin k → Option St.Val) → Option St.Val :=
  fun k fo ts =>
    match ds[g]? with
    | none => none
    | some d =>
      if h : d.params = k then
        den (fun f => if f < g then meaning ds f else fun _ _ _ => none) fo
          (fun i => ts (Fin.cast h i)) d.body
      else none
termination_by g
decreasing_by all_goals simp_wf; assumption

/-- The meaning of a record. -/
def recO (ds : List (Defn S)) : Rec S → Oracle St
  | .own => noFields
  | .read R fs => fun r m us => den (meaning ds) (recO ds R) us (fs r m)

/-- The model: terms are meanings, the normal form is the identity. -/
@[reducible] def T (ds : List (Defn S)) : Tgt S St where
  Tm := Option St.Val
  cl := fun φ ts => (allSome ts).bind (St.op φ)
  call := fun f k ts => meaning ds f k noFields ts
  fld := noFields
  use := fun f k R ts => meaning ds f k (recO ds R) ts
  nf := id
  img := some

theorem imageWith_den (ds : List (Defn S)) (R : Rec S)
    (fd : Nat → (k : Nat) → (Fin k → Option St.Val) → Option St.Val) (hfd : fd = recO ds R)
    {p : Nat} (σ : Fin p → Option St.Val) (t : Tree S p) :
    imageWith (T (St := St) ds) R fd σ t = den (meaning ds) (recO ds R) σ t := by
  subst hfd
  induction t with
  | param i => rfl
  | call f k args ih =>
    show meaning ds f k noFields _ = _
    simp only [den]; congr 1; funext j; exact ih j σ
  | form φ args ih =>
    show (allSome _).bind (St.op φ) = _
    simp only [den]; congr 2; funext j; exact ih j σ
  | field r k args ih =>
    show recO ds R r k _ = _
    simp only [den]; congr 1; funext j; exact ih j σ
  | use f k gs args ihg ih =>
    show meaning ds f k (recO ds (.read R gs)) _ = _
    simp only [den, recO]; congr 1; funext j; exact ih j σ

theorem fieldImg_recO (ds : List (Defn S)) (R : Rec S) :
    fieldImg (T (St := St) ds) R = recO ds R := by
  induction R with
  | own => rfl
  | read R fs ih =>
    funext r m us
    simp only [fieldImg, recO]
    exact imageWith_den ds R _ ih us (fs r m)

theorem image_den (ds : List (Defn S)) (R : Rec S) {p : Nat} (σ : Fin p → Option St.Val)
    (t : Tree S p) : image (T (St := St) ds) R σ t = den (meaning ds) (recO ds R) σ t :=
  imageWith_den ds R _ (fieldImg_recO ds R) σ t

/-- Every definition a tree names, required expressions included, comes
before `g`. -/
def Tree.Below (g : Nat) : {p : Nat} → Tree S p → Prop
  | _, .param _ => True
  | _, .call f _ args => f < g ∧ ∀ j, Tree.Below g (args j)
  | _, .form _ args => ∀ j, Tree.Below g (args j)
  | _, .field _ _ args => ∀ j, Tree.Below g (args j)
  | _, .use f _ gs args => f < g ∧ (∀ r m, Tree.Below g (gs r m)) ∧ ∀ j, Tree.Below g (args j)

/-- Each body names only earlier definitions. -/
def Ordered (ds : List (Defn S)) : Prop :=
  ∀ g d, ds[g]? = some d → Tree.Below g d.body

/-- A well-formed program is ordered: the model covers every program the
theorems of `Jlt.Templates` apply to. -/
theorem below_of_WF (ds : List (Defn S)) (n : Nat) (b : Bool) {p : Nat} (t : Tree S p) :
    t.WF ds n b → Tree.Below n t := by
  induction t with
  | param _ => intro _; trivial
  | call f k args ih => intro ⟨hf, _, hw⟩; exact ⟨hf, fun j => ih j (hw j)⟩
  | form _ args ih => intro hw; exact fun j => ih j (hw j)
  | field _ _ args ih => intro ⟨_, hw⟩; exact fun j => ih j (hw j)
  | use f k gs args ihg ih =>
    intro ⟨hf, _, hg, hw⟩; exact ⟨hf, fun r m => ihg r m (hg r m), fun j => ih j (hw j)⟩

theorem ordered_of_WF (ds : List (Defn S)) (W : WF ds) : Ordered ds :=
  fun g d hd => below_of_WF ds g true d.body (W g d hd)

theorem den_below (ds : List (Defn S)) (g : Nat) {p : Nat} (t : Tree S p) (hb : Tree.Below g t) :
    ∀ (fo : Oracle St) (σ : Fin p → Option St.Val),
      den (fun f => if f < g then meaning ds f else fun _ _ _ => none) fo σ t =
        den (meaning ds) fo σ t := by
  induction t with
  | param i => intro fo σ; rfl
  | call f k args ih =>
    intro fo σ; obtain ⟨hf, ha⟩ := hb
    simp only [den, hf, ↓reduceIte]; congr 1; funext j; exact ih j (ha j) fo σ
  | form φ args ih =>
    intro fo σ; simp only [den]; congr 2; funext j; exact ih j (hb j) fo σ
  | field r k args ih =>
    intro fo σ; simp only [den]; congr 1; funext j; exact ih j (hb j) fo σ
  | use f k gs args ihg ih =>
    intro fo σ; obtain ⟨hf, hg, ha⟩ := hb
    simp only [den, hf, ↓reduceIte]; congr 1
    · funext r m us; exact ihg r m (hg r m) fo us
    · funext j; exact ih j (ha j) fo σ

theorem meaning_eq (ds : List (Defn S)) (O : Ordered ds) (g : Nat) (d : Defn S)
    (hd : ds[g]? = some d) (k : Nat) (h : d.params = k) (fo : Oracle St)
    (ts : Fin k → Option St.Val) :
    meaning ds g k fo ts = den (meaning ds) fo (fun i => ts (Fin.cast h i)) d.body := by
  rw [meaning]; simp only [hd, h, ↓reduceDIte]
  exact den_below ds g d.body (O g d hd) fo _

theorem normalForms (ds : List (Defn S)) (O : Ordered ds) : NormalForms (T (St := St) ds) ds where
  nf_cl := fun _ _ => rfl
  nf_call := fun _ _ _ => rfl
  nf_fld := fun _ _ _ => rfl
  nf_use := fun _ _ _ _ => rfl
  nf_rec := fun f k R R' ts h => by
    have e : recO (St := St) ds R = recO ds R' := by
      rw [← fieldImg_recO, ← fieldImg_recO]; funext r m us; exact h r m us
    show meaning ds f k (recO ds R) ts = meaning ds f k (recO ds R') ts
    rw [e]
  beta_call := fun f d k ts hd h => by
    show meaning ds f k noFields ts = image (T (St := St) ds) .own (fun i => ts (Fin.cast h i)) d.body
    rw [meaning_eq ds O f d hd k h]; exact (image_den ds .own _ d.body).symm
  beta_use := fun f d k R ts hd h => by
    show meaning ds f k (recO ds R) ts = image (T (St := St) ds) R (fun i => ts (Fin.cast h i)) d.body
    rw [meaning_eq ds O f d hd k h]; exact (image_den ds R _ d.body).symm
  nf_img := fun _ => rfl
  img_inj := fun _ _ h => Option.some.inj h

theorem adequate (ds : List (Defn S)) (total : ∀ φ vs, ∃ v, St.op φ vs = some v) :
    Adequate (T (St := St) ds) where
  total := total
  agrees := fun φ vs v h => by
    show (allSome (fun j => some (vs j))).bind (St.op φ) = some v
    rw [allSome_some]; exact h

/-! ## An example: a template and a use -/

/-- Truth constants, without parts, and negation, with one. -/
inductive F where
  | tt | ff | neg

def SB : Sig := { Form := F, arity := fun | .neg => 1 | _ => 0 }

def StB : Std SB where
  Val := Bool
  op := fun
    | .tt, _ => some true
    | .ff, _ => some false
    | .neg, vs => some (!(vs ⟨0, by show 0 < 1; decide⟩))

/-- The required expression of field `0` at one argument: its negation. -/
def negReq : Nat → (m : Nat) → Tree SB m
  | _, 1 => .form .neg (fun _ => .param 0)
  | _, _ => .form .tt Fin.elim0

/-- `apply(x)`, a template whose body calls field `0` of its record at `x`;
`flip(x)`, a use of it with the negation for that field. -/
def prog : List (Defn SB) :=
  [ { params := 1, body := .field 0 1 (fun _ => .param 0) },
    { params := 1, body := .use 0 1 negReq (fun _ => .param 0) } ]

/-- The test `flip(true)`. -/
def test : Tree SB 0 := .call 1 1 (fun _ => .form .tt Fin.elim0)

theorem total : ∀ φ vs, ∃ v, StB.op φ vs = some v := by
  intro φ vs; cases φ <;> exact ⟨_, rfl⟩

theorem negReq_noUse (r m r' m' : Nat) : ¬ (negReq r m).Uses r' m' := by
  match m with
  | 1 => intro ⟨_, h⟩; exact h
  | 0 => intro ⟨j, _⟩; exact j.elim0
  | _ + 2 => intro ⟨j, _⟩; exact j.elim0

theorem negReq_wf (n : Nat) (b : Bool) (r m : Nat) : (negReq r m).WF prog n b := by
  match m with
  | 1 => intro _; trivial
  | 0 => intro j; exact j.elim0
  | _ + 2 => intro j; exact j.elim0

theorem wf : WF prog := by
  intro i d hd
  match i, hd with
  | 0, hd => cases hd; exact ⟨rfl, fun _ => trivial⟩
  | 1, hd =>
    cases hd
    exact ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => negReq_wf 1 true r m, fun _ => trivial⟩

theorem test_den : den (St := StB) (meaning prog) noFields Fin.elim0 test = some false := by
  simp only [test, den]
  rw [meaning_eq prog (ordered_of_WF prog wf) 1 _ rfl 1 rfl]
  dsimp only [den]
  rw [meaning_eq prog (ordered_of_WF prog wf) 0 _ rfl 1 rfl]
  simp [den, negReq, allSome, StB, SB]

theorem test_wf : test.WF prog prog.length false := by
  refine ⟨by decide, ⟨_, rfl, rfl, ?_⟩, fun _ => fun j => j.elim0⟩
  intro r m h
  rcases h with ⟨r', m', h⟩ | ⟨_, h⟩
  · exact negReq_noUse r' m' r m h
  · exact h

/-- The theorem applies, and the test's value is `false`: the two values are
kept apart. -/
theorem example_program :
    ∃ v, Eval StB prog Fin.elim0 test v ∧ (∀ w, Eval StB prog Fin.elim0 test w → w = v) ∧
      v = false := by
  obtain ⟨v, hv, hu, hn⟩ :=
    adequacy_test (T prog) prog (normalForms prog (ordered_of_WF prog wf)) (adequate prog total) wf test test_wf
  refine ⟨v, hv, hu, ?_⟩
  have e : (T (St := StB) prog).nf (image (T prog) .own Fin.elim0 test) = some false :=
    (image_den prog .own Fin.elim0 test).trans test_den
  rw [e] at hn
  exact (Option.some.inj hn).symm

/-! ## A deeper example: a template that uses a template and forwards its own field,
a form around a use.  0: apply(x) = fld0(x); 1: twice(x) = apply[fld0 := fld0](fld0(x));
2: main(x) = neg(twice[fld0 := neg](x)).  Test main(false) = neg(neg(neg false)) = true. -/
def fwd : Nat → (m : Nat) → Tree SB m := fun r m => .field r m (fun j => .param j)
def prog2 : List (Defn SB) :=
  [ { params := 1, body := .field 0 1 (fun _ => .param 0) },
    { params := 1, body := .use 0 1 fwd (fun _ => .field 0 1 (fun _ => .param 0)) },
    { params := 1, body := .form F.neg (fun _ => .use 1 1 negReq (fun _ => .param 0)) } ]
def test2 : Tree SB 0 := .call 2 1 (fun _ => .form .ff Fin.elim0)

theorem negReq_wf2 (r m : Nat) : (negReq r m).WF prog2 2 true := by
  match m with
  | 1 => intro _; trivial
  | 0 => intro j; exact j.elim0
  | _ + 2 => intro j; exact j.elim0

theorem wf2 : WF prog2 := by
  intro i d hd
  match i, hd with
  | 0, hd => cases hd; exact ⟨rfl, fun _ => trivial⟩
  | 1, hd => cases hd; exact ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => ⟨rfl, fun _ => trivial⟩,
      fun _ => ⟨rfl, fun _ => trivial⟩⟩
  | 2, hd => cases hd; exact fun _ => ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => negReq_wf2 r m, fun _ => trivial⟩

theorem test2_wf : test2.WF prog2 prog2.length false := by
  refine ⟨by decide, ⟨_, rfl, rfl, ?_⟩, fun _ => fun j => j.elim0⟩
  intro r m ⟨_, h⟩
  rcases h with ⟨r', m', h⟩ | ⟨_, h⟩
  · exact negReq_noUse r' m' r m h
  · exact h

theorem test2_den : den (St := StB) (meaning prog2) noFields Fin.elim0 test2 = some true := by
  have O := ordered_of_WF prog2 wf2
  simp only [test2, den]
  rw [meaning_eq prog2 O 2 _ rfl 1 rfl]; dsimp only [den]
  rw [meaning_eq prog2 O 1 _ rfl 1 rfl]; dsimp only [den]
  rw [meaning_eq prog2 O 0 _ rfl 1 rfl]
  simp [den, negReq, fwd, allSome, StB, SB]

theorem example2 : ∃ v, Eval StB prog2 Fin.elim0 test2 v ∧ v = true := by
  obtain ⟨v, hv, _, hn⟩ := adequacy_test (T prog2) prog2
    (normalForms prog2 (ordered_of_WF prog2 wf2)) (adequate prog2 total) wf2 test2 test2_wf
  refine ⟨v, hv, ?_⟩
  have e := (image_den (St := StB) prog2 .own Fin.elim0 test2).trans test2_den
  rw [e] at hn; exact (Option.some.inj hn).symm

end Jlt.Model
