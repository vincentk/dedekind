import Jlt.Templates

/-!
# The hypotheses of `Jlt.Templates` have a model, with definitions and templates

A check that `NormalForms` and `Adequate` hold together, for programs with
definitions and templates, with distinct values kept distinct.  It is not a
model of System F: a term is a meaning, a value of the standard or none, and
the normal form is the identity.  A call means the body of its definition at
the arguments, a use the body read through the use's record, a field of a
record the required expression in the record that makes the use, a
conditional the branch its condition selects, and a loop as many steps as its
bound counts.
Meanings are defined in program order, so the two β hypotheses hold for every
program whose bodies, required expressions included, name only earlier
definitions (`Ordered`).  At the end, `example_program` and `example2` apply
`adequacy_test` to programs with templates: a use, and a template that uses
a template and passes its own field on; `example3` to a loop whose step
divides only where a test of the divisor holds.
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

/-- A conditional's meaning: the branch the condition's truth selects. -/
def condO (c a b : Option St.Val) : Option St.Val :=
  match c with
  | some v => if St.truth v then a else b
  | none => none

/-- `k` steps of a loop from `z`, with `call` the meaning of the step. -/
def iterO (call : (Fin 2 → Option St.Val) → Option St.Val) (z : Option St.Val) : Nat → Option St.Val
  | 0 => z
  | k + 1 => call (pair (iterO call z k) (some (St.index k)))

/-- A loop's meaning: as many steps as its bound counts. -/
def loopO (call : (Fin 2 → Option St.Val) → Option St.Val) (n z : Option St.Val) : Option St.Val :=
  match n with
  | some c => iterO call z (St.count c)
  | none => none

/-- The meaning of a tree in the meanings `env` of the definitions, with the
record `fo` and the meanings `σ` of its parameters. -/
def den (env : Env St) (fo : Oracle St) : {p : Nat} → (Fin p → Option St.Val) → Tree S p → Option St.Val
  | _, σ, .param i => σ i
  | _, σ, .call f k args => env f k noFields (fun j => den env fo σ (args j))
  | _, σ, .form φ args => (allSome (fun j => den env fo σ (args j))).bind (St.op φ)
  | _, σ, .field r k args => fo r k (fun j => den env fo σ (args j))
  | _, σ, .use f k gs args =>
      env f k (fun r m us => den env fo us (gs r m)) (fun j => den env fo σ (args j))
  | _, σ, .cond c a b => condO (den env fo σ c) (den env fo σ a) (den env fo σ b)
  | _, σ, .loop f n z => loopO (env f 2 noFields) (den env fo σ n) (den env fo σ z)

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
  cond := condO
  loop := fun f n z => loopO (meaning ds f 2 noFields) n z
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
  | cond c a b ihc iha ihb =>
    show condO _ _ _ = _
    simp only [den]; rw [ihc σ, iha σ, ihb σ]
  | loop f n z ihn ihz =>
    show loopO (meaning ds f 2 noFields) _ _ = _
    simp only [den]; rw [ihn σ, ihz σ]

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
  | _, .cond c a b => Tree.Below g c ∧ Tree.Below g a ∧ Tree.Below g b
  | _, .loop f n z => f < g ∧ Tree.Below g n ∧ Tree.Below g z

/-- Each body names only earlier definitions. -/
def Ordered (ds : List (Defn S)) : Prop :=
  ∀ g d, ds[g]? = some d → Tree.Below g d.body

/-- A well-formed program is ordered: the model covers every program the
theorems of `Jlt.Templates` apply to. -/
theorem below_of_WF (D : Domains St) (ds : List (Defn S)) (n : Nat) (b : Bool) {p : Nat} (t : Tree S p) :
    ∀ G, t.WF D ds n b G → Tree.Below n t := by
  induction t with
  | param _ => intro _ _; trivial
  | call f k args ih => intro G ⟨hf, _, hw⟩; exact ⟨hf, fun j => ih j G (hw j)⟩
  | form _ args ih => intro G ⟨_, hw⟩; exact fun j => ih j G (hw j)
  | field _ _ args ih => intro G ⟨_, hw⟩; exact fun j => ih j G (hw j)
  | use f k gs args ihg ih =>
    intro G ⟨hf, _, hg, hw⟩; exact ⟨hf, fun r m => ihg r m [] (hg r m), fun j => ih j G (hw j)⟩
  | cond c a b' ihc iha ihb => intro G ⟨hc, ha, hb⟩; exact ⟨ihc G hc, iha _ ha, ihb G hb⟩
  | loop f m z ihn ihz => intro G ⟨hf, _, hn, hz⟩; exact ⟨hf, ihn G hn, ihz G hz⟩

theorem ordered_of_WF (D : Domains St) (ds : List (Defn S)) (W : WF D ds) : Ordered ds :=
  fun g d hd => below_of_WF D ds g true d.body [] (W g d hd)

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
  | cond c a b ihc iha ihb =>
    intro fo σ; obtain ⟨hc, ha, hb'⟩ := hb
    simp only [den]; rw [ihc hc fo σ, iha ha fo σ, ihb hb' fo σ]
  | loop f n z ihn ihz =>
    intro fo σ; obtain ⟨hf, hn, hz⟩ := hb
    simp only [den, hf, ↓reduceIte]; rw [ihn hn fo σ, ihz hz fo σ]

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
  nf_cond := fun _ _ _ => rfl
  nf_cond_br := fun c a a' b b' ha hb => by
    show condO c a b = condO c a' b'
    have ha' : a = a' := ha
    have hb' : b = b' := hb
    rw [ha', hb']
  nf_loop := fun _ _ _ => rfl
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
  beta_cond_t := fun v a b h => by
    show condO (some v) a b = a
    simp [condO, h]
  beta_cond_f := fun v a b h => by
    show condO (some v) a b = b
    simp [condO, h]
  beta_loop := fun f c z => by
    show iterO (meaning ds f 2 noFields) z (St.count c) = stepN (T ds) f z (St.count c)
    generalize St.count c = k
    induction k with
    | zero => rfl
    | succ k ih => show meaning ds f 2 noFields _ = meaning ds f 2 noFields _; rw [ih]
  nf_img := fun _ => rfl
  img_inj := fun _ _ h => Option.some.inj h

theorem adequate (ds : List (Defn S)) : Adequate (T (St := St) ds) where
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
  truth := id
  count := fun _ => 0
  index := fun _ => false

theorem total : ∀ φ vs, ∃ v, StB.op φ vs = some v := by
  intro φ vs; cases φ <;> exact ⟨_, rfl⟩

/-- No form of `StB` has a guard. -/
def DB : Domains StB where
  guard := fun _ => none
  free := fun φ _ vs => total φ vs
  sound := fun _ _ _ h => by cases h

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

theorem negReq_noUse (r m r' m' : Nat) : ¬ (negReq r m).Uses r' m' := by
  match m with
  | 1 => intro ⟨_, h⟩; exact h
  | 0 => intro ⟨j, _⟩; exact j.elim0
  | _ + 2 => intro ⟨j, _⟩; exact j.elim0

theorem negReq_wf (ds : List (Defn SB)) (n : Nat) (b : Bool) (r m : Nat) :
    Tree.WF DB ds n b [] (negReq r m) := by
  match m with
  | 1 => exact ⟨(fun _ _ h => by cases h), fun _ => trivial⟩
  | 0 => exact ⟨(fun _ _ h => by cases h), fun j => j.elim0⟩
  | _ + 2 => exact ⟨(fun _ _ h => by cases h), fun j => j.elim0⟩

theorem wf : WF DB prog := by
  intro i d hd
  match i, hd with
  | 0, hd => cases hd; exact ⟨rfl, fun _ => trivial⟩
  | 1, hd =>
    cases hd
    exact ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => negReq_wf prog 1 true r m, fun _ => trivial⟩

theorem test_den : den (St := StB) (meaning prog) noFields Fin.elim0 test = some false := by
  simp only [test, den]
  rw [meaning_eq prog (ordered_of_WF DB prog wf) 1 _ rfl 1 rfl]
  dsimp only [den]
  rw [meaning_eq prog (ordered_of_WF DB prog wf) 0 _ rfl 1 rfl]
  simp [den, negReq, allSome, StB, SB]

theorem test_wf : Tree.WF DB prog prog.length false [] test := by
  refine ⟨by decide, ⟨_, rfl, rfl, ?_⟩, fun _ => ⟨(fun _ _ h => by cases h), fun j => j.elim0⟩⟩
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
    adequacy_test (T prog) prog (normalForms prog (ordered_of_WF DB prog wf)) (adequate prog) DB wf
      test test_wf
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

theorem wf2 : WF DB prog2 := by
  intro i d hd
  match i, hd with
  | 0, hd => cases hd; exact ⟨rfl, fun _ => trivial⟩
  | 1, hd => cases hd; exact ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => ⟨rfl, fun _ => trivial⟩,
      fun _ => ⟨rfl, fun _ => trivial⟩⟩
  | 2, hd =>
    cases hd
    exact ⟨(fun _ _ h => by cases h),
      fun _ => ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => negReq_wf prog2 2 true r m, fun _ => trivial⟩⟩

theorem test2_wf : Tree.WF DB prog2 prog2.length false [] test2 := by
  refine ⟨by decide, ⟨_, rfl, rfl, ?_⟩, fun _ => ⟨(fun _ _ h => by cases h), fun j => j.elim0⟩⟩
  intro r m ⟨_, h⟩
  rcases h with ⟨r', m', h⟩ | ⟨_, h⟩
  · exact negReq_noUse r' m' r m h
  · exact h

theorem test2_den : den (St := StB) (meaning prog2) noFields Fin.elim0 test2 = some true := by
  have O := ordered_of_WF DB prog2 wf2
  simp only [test2, den]
  rw [meaning_eq prog2 O 2 _ rfl 1 rfl]; dsimp only [den]
  rw [meaning_eq prog2 O 1 _ rfl 1 rfl]; dsimp only [den]
  rw [meaning_eq prog2 O 0 _ rfl 1 rfl]
  simp [den, negReq, fwd, allSome, StB, SB]

theorem example2 : ∃ v, Eval StB prog2 Fin.elim0 test2 v ∧ v = true := by
  obtain ⟨v, hv, _, hn⟩ := adequacy_test (T prog2) prog2
    (normalForms prog2 (ordered_of_WF DB prog2 wf2)) (adequate prog2) DB wf2 test2 test2_wf
  refine ⟨v, hv, ?_⟩
  have e := (image_den (St := StB) prog2 .own Fin.elim0 test2).trans test2_den
  rw [e] at hn; exact (Option.some.inj hn).symm

/-! ## A loop whose step divides behind a test of its divisor

Values are numbers; `/` has no value at divisor `0`, and its guard `nz` tests
the divisor.  The step `step(acc, i) = nz(i) ? acc / i : acc` is iterated
`3` times from `12`: at `i = 0` the guard fails and the step keeps `12`, then
`12 / 1 = 12` and `12 / 2 = 6`. -/

inductive FN where
  | lit (k : Nat) | div | nz

@[reducible] def SN : Sig := { Form := FN, arity := fun | .lit _ => 0 | .div => 2 | .nz => 1 }

@[reducible] def StN : Std SN where
  Val := Nat
  op := fun
    | .lit k, _ => some k
    | .div, vs =>
      if vs ⟨1, by show 1 < 2; decide⟩ = 0 then none
      else some (vs ⟨0, by show 0 < 2; decide⟩ / vs ⟨1, by show 1 < 2; decide⟩)
    | .nz, vs => some (if vs ⟨0, by show 0 < 1; decide⟩ = 0 then 0 else 1)
  truth := fun v => v != 0
  count := id
  index := id

/-- `/` is guarded by `nz` at its divisor. -/
def divisor : Fin (SN.arity .nz) → Fin (SN.arity .div) := fun _ => ⟨1, by show 1 < 2; decide⟩

def DN : Domains StN where
  guard := fun
    | .div => some ⟨.nz, divisor⟩
    | _ => none
  free := fun φ h vs => by
    cases φ with
    | lit k => exact ⟨_, rfl⟩
    | div => cases h
    | nz => exact ⟨_, rfl⟩
  sound := fun φ g sel h vs v hop ht => by
    cases φ with
    | lit k => cases h
    | nz => cases h
    | div =>
      cases h
      simp only [StN, divisor] at hop ht ⊢
      cases hop
      by_cases hz : vs ⟨1, by show 1 < 2; decide⟩ = 0
      · simp only [hz, ↓reduceIte] at ht; exact absurd ht (by decide)
      · simp only [hz, ↓reduceIte]; exact ⟨_, rfl⟩

def stepBody : Tree SN 2 :=
  .cond (.form .nz (fun j => pair (.param 0) (.param 1) (divisor j)))
    (.form .div (pair (.param 0) (.param 1)))
    (.param 0)

def prog3 : List (Defn SN) := [ { params := 2, body := stepBody } ]

def test3 : Tree SN 0 := .loop 0 (.form (.lit 3) Fin.elim0) (.form (.lit 12) Fin.elim0)

theorem stepBody_noUse : ∀ r m, ¬ stepBody.Uses r m := by
  intro r m h
  rcases h with ⟨j, h⟩ | ⟨j, h⟩ | h
  · simp only [pair] at h; split at h <;> exact h
  · simp only [pair] at h; split at h <;> exact h
  · exact h

theorem wf3 : WF DN prog3 := by
  intro i d hd
  match i, hd with
  | 0, hd =>
    cases hd
    refine ⟨⟨(fun _ _ h => by cases h), fun _ => trivial⟩, ⟨?_, ?_⟩, trivial⟩
    · intro g sel h
      cases h
      exact List.mem_cons_self
    · intro j; simp only [pair]; split <;> trivial

theorem test3_wf : Tree.WF DN prog3 prog3.length false [] test3 :=
  ⟨by decide, ⟨_, rfl, rfl, stepBody_noUse⟩, ⟨(fun _ _ h => by cases h), fun j => j.elim0⟩,
    ⟨(fun _ _ h => by cases h), fun j => j.elim0⟩⟩

theorem step_eq (ts : Fin 2 → Option Nat) :
    meaning (St := StN) prog3 0 2 noFields ts = den (meaning prog3) noFields ts stepBody := by
  rw [meaning_eq prog3 (ordered_of_WF DN prog3 wf3) 0 _ rfl 2 rfl]; rfl

theorem test3_den : den (St := StN) (meaning prog3) noFields Fin.elim0 test3 = some 6 := by
  simp only [test3, den]
  simp [loopO, iterO, step_eq, stepBody, den, condO, allSome, pair, StN, SN, divisor]

/-- The theorem applies to a loop with a guarded division, and its value is
`6`. -/
theorem example3 : ∃ v, Eval StN prog3 Fin.elim0 test3 v ∧ v = 6 := by
  obtain ⟨v, hv, _, hn⟩ := adequacy_test (T prog3) prog3
    (normalForms prog3 (ordered_of_WF DN prog3 wf3)) (adequate prog3) DN wf3 test3 test3_wf
  refine ⟨v, hv, ?_⟩
  have e := (image_den (St := StN) prog3 .own Fin.elim0 test3).trans test3_den
  rw [e] at hn; exact (Option.some.inj hn).symm

end Jlt.Model
