import Jlt.Types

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
divides only where a test of the divisor holds; `example4` to a loop that
captures a value and whose step uses a template that divides where a test is
false.
-/

set_option autoImplicit false

namespace Jlt.Model
open Jlt.Templates Jlt.Types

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
  | some v => match St.truth v with
    | some true => a
    | some false => b
    | none => none
  | none => none

/-- `m` steps of a loop from `z`, with `call` the meaning of the step and
`ws` the captured values. -/
def iterO {k : Nat} (call : (Fin (k + 2) → Option St.Val) → Option St.Val) (ws : Fin k → Option St.Val)
    (z : Option St.Val) : Nat → Option St.Val
  | 0 => z
  | m + 1 => call (stepArgs (iterO call ws z m) (some (St.index m)) ws)

/-- A loop's meaning: as many steps as its bound counts. -/
def loopO {k : Nat} (call : (Fin (k + 2) → Option St.Val) → Option St.Val) (n z : Option St.Val)
    (ws : Fin k → Option St.Val) : Option St.Val :=
  match n with
  | some c => match St.count c with
    | some m => iterO call ws z m
    | none => none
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
  | _, σ, .loop f k gs n z cs =>
      loopO (env f (k + 2) (fun r m us => den env fo us (gs r m))) (den env fo σ n) (den env fo σ z)
        (fun j => den env fo σ (cs j))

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

/-- The model: terms are meanings, the normal form is the identity, and every
term is well typed, since a meaning has a normal form, itself. -/
@[reducible] def T (ds : List (Defn S)) : Tgt S St where
  Tm := Option St.Val
  cl := fun φ ts => (allSome ts).bind (St.op φ)
  call := fun f k ts => meaning ds f k noFields ts
  fld := noFields
  use := fun f k R ts => meaning ds f k (recO ds R) ts
  cond := condO
  loop := fun f k R n z ws => loopO (meaning ds f (k + 2) (recO ds R)) n z ws
  nf := id
  img := some
  ok := fun _ => True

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
  | loop f k gs n z cs ihg ihn ihz ihc =>
    show loopO (meaning ds f (k + 2) (recO ds (.read R gs))) _ _ _ = _
    simp only [den, recO]; rw [ihn σ, ihz σ]; congr; funext j; exact ihc j σ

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
  | _, .loop f _ gs n z cs =>
      f < g ∧ (∀ r m, Tree.Below g (gs r m)) ∧ Tree.Below g n ∧ Tree.Below g z ∧ ∀ j, Tree.Below g (cs j)

/-- Each body names only earlier definitions. -/
def Ordered (ds : List (Defn S)) : Prop :=
  ∀ g d, ds[g]? = some d → Tree.Below g d.body

/-- A well-formed program is ordered: the model covers every program the
theorems of `Jlt.Templates` apply to. -/
theorem below_of_WF (D : Guards S) (ds : List (Defn S)) (n : Nat) (b : Bool) {p : Nat} (t : Tree S p) :
    ∀ G, t.WF D ds n b G → Tree.Below n t := by
  induction t with
  | param _ => intro _ _; trivial
  | call f k args ih => intro G ⟨hf, _, hw⟩; exact ⟨hf, fun j => ih j G (hw j)⟩
  | form _ args ih => intro G ⟨_, hw⟩; exact fun j => ih j G (hw j)
  | field _ _ args ih => intro G ⟨_, hw⟩; exact fun j => ih j G (hw j)
  | use f k gs args ihg ih =>
    intro G ⟨hf, _, hg, hw⟩; exact ⟨hf, fun r m => ihg r m [] (hg r m), fun j => ih j G (hw j)⟩
  | cond c a b' ihc iha ihb => intro G ⟨hc, ha, hb⟩; exact ⟨ihc G hc, iha _ ha, ihb _ hb⟩
  | loop f k gs m z cs ihg ihn ihz ihc =>
    intro G ⟨hf, _, hg, hn, hz, hc⟩
    exact ⟨hf, fun r m => ihg r m [] (hg r m), ihn G hn, ihz G hz, fun j => ihc j G (hc j)⟩

theorem ordered_of_WF (D : Guards S) (ds : List (Defn S)) (W : WF D ds) : Ordered ds :=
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
  | loop f k gs n z cs ihg ihn ihz ihc =>
    intro fo σ; obtain ⟨hf, hg, hn, hz, hc⟩ := hb
    simp only [den, hf, ↓reduceIte]; rw [ihn hn fo σ, ihz hz fo σ]
    have e1 : (fun r m us => den (fun f => if f < g then meaning ds f else fun _ _ _ => none) fo us (gs r m)) =
        fun r m us => den (meaning ds) fo us (gs r m) := by
      funext r m us; exact ihg r m (hg r m) fo us
    have e2 : (fun j => den (fun f => if f < g then meaning ds f else fun _ _ _ => none) fo σ (cs j)) =
        fun j => den (meaning ds) fo σ (cs j) := funext fun j => ihc j (hc j) fo σ
    rw [e1, e2]

theorem meaning_eq (ds : List (Defn S)) (O : Ordered ds) (g : Nat) (d : Defn S)
    (hd : ds[g]? = some d) (k : Nat) (h : d.params = k) (fo : Oracle St)
    (ts : Fin k → Option St.Val) :
    meaning ds g k fo ts = den (meaning ds) fo (fun i => ts (Fin.cast h i)) d.body := by
  rw [meaning]; simp only [hd, h, ↓reduceDIte]
  exact den_below ds g d.body (O g d hd) fo _

theorem normalForms (ds : List (Defn S)) (O : Ordered ds) : NormalForms (T (St := St) ds) ds where
  sub_cl := fun _ _ _ _ => trivial
  sub_call := fun _ _ _ _ _ => trivial
  sub_fld := fun _ _ _ _ _ => trivial
  sub_use := fun _ _ _ _ _ _ => trivial
  sub_cond := fun _ _ _ _ => ⟨trivial, trivial, trivial⟩
  sub_loop := fun _ _ _ _ _ _ _ => ⟨trivial, trivial, fun _ => trivial⟩
  ok_call := fun _ _ _ _ => trivial
  ok_use := fun _ _ _ _ _ => trivial
  ok_cond := fun _ _ _ _ => trivial
  ok_loop := fun _ _ _ _ _ _ _ => trivial
  ok_beta_call := fun _ _ _ _ _ _ _ => trivial
  ok_beta_use := fun _ _ _ _ _ _ _ _ => trivial
  ok_beta_loop := fun _ _ _ _ _ _ _ _ _ => trivial
  nf_cl := fun _ _ _ => rfl
  nf_call := fun _ _ _ _ => rfl
  nf_fld := fun _ _ _ _ => rfl
  nf_use := fun _ _ _ _ _ => rfl
  nf_cond := fun _ _ _ _ => rfl
  nf_cond_br := fun c a a' b b' _ _ ha hb => by
    show condO c a b = condO c a' b'
    have ha' : a = a' := ha
    have hb' : b = b' := hb
    rw [ha', hb']
  nf_loop := fun _ _ _ _ _ _ _ => rfl
  use_fields := fun f k R R' ts h => by
    have e : recO (St := St) ds R = recO ds R' := by
      rw [← fieldImg_recO, ← fieldImg_recO]; funext r m us; exact h r m us
    show meaning ds f k (recO ds R) ts = meaning ds f k (recO ds R') ts
    rw [e]
  loop_fields := fun f k R R' n z ws h => by
    have e : recO (St := St) ds R = recO ds R' := by
      rw [← fieldImg_recO, ← fieldImg_recO]; funext r m us; exact h r m us
    show loopO (meaning ds f (k + 2) (recO ds R)) n z ws = loopO (meaning ds f (k + 2) (recO ds R')) n z ws
    rw [e]
  beta_call := fun f d k ts _ hd h => by
    show meaning ds f k noFields ts = image (T (St := St) ds) .own (fun i => ts (Fin.cast h i)) d.body
    rw [meaning_eq ds O f d hd k h]; exact (image_den ds .own _ d.body).symm
  beta_use := fun f d k R ts _ hd h => by
    show meaning ds f k (recO ds R) ts = image (T (St := St) ds) R (fun i => ts (Fin.cast h i)) d.body
    rw [meaning_eq ds O f d hd k h]; exact (image_den ds R _ d.body).symm
  beta_cond_t := fun v a b _ h => by
    show condO (some v) a b = a
    simp [condO, h]
  beta_cond_f := fun v a b _ h => by
    show condO (some v) a b = b
    simp [condO, h]
  beta_loop := fun f k R c m z ws _ hc => by
    show loopO (meaning ds f (k + 2) (recO ds R)) (some c) z ws = stepN (T ds) f R ws z m
    simp only [loopO, hc]
    clear hc
    induction m with
    | zero => rfl
    | succ m ih =>
      show meaning ds f (k + 2) (recO ds R) _ = meaning ds f (k + 2) (recO ds R) _; rw [ih]
  nf_img := fun _ => rfl
  img_inj := fun _ _ h => Option.some.inj h

/-- Every image is well typed in the model: `ImageOK` holds for every system of
types. -/
theorem imageOK (ds : List (Defn S)) (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) :
    ImageOK (T (St := St) ds) Y E :=
  ⟨fun _ _ _ _ => trivial⟩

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
  truth := some
  count := fun _ => some 0
  index := fun _ => false

instance : OneKind StB := ⟨fun v => ⟨v, rfl⟩, fun _ => ⟨0, rfl⟩⟩

theorem total : ∀ φ vs, ∃ v, StB.op φ vs = some v := by
  intro φ vs; cases φ <;> exact ⟨_, rfl⟩

/-- No form of `StB` has a guard. -/
def DB : Guards SB where
  free := fun _ => True
  guards := fun _ _ _ _ => False

theorem LB : Domains (oneType StB) DB where
  free_total := fun φ _ _ _ _ vs _ => total φ vs
  sound := fun _ _ _ _ _ _ h => h.elim
  result := fun _ _ _ _ _ _ _ _ => trivial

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
  | 1 => exact ⟨(Or.inl trivial), fun _ => trivial⟩
  | 0 => exact ⟨(Or.inl trivial), fun j => j.elim0⟩
  | _ + 2 => exact ⟨(Or.inl trivial), fun j => j.elim0⟩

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
  refine ⟨by decide, ⟨_, rfl, rfl, ?_⟩, fun _ => ⟨(Or.inl trivial), fun j => j.elim0⟩⟩
  intro r m h
  rcases h with ⟨r', m', h⟩ | ⟨_, h⟩
  · exact negReq_noUse r' m' r m h
  · exact h

/-- The theorem applies, and the test's value is `false`: the two values are
kept apart. -/
theorem example_program :
    ∃ v, Eval StB own prog Fin.elim0 test v ∧ (∀ w, Eval StB own prog Fin.elim0 test w → w = v) ∧
      v = false := by
  obtain ⟨v, hv, hu, hn⟩ :=
    adequacy_test_one (T prog) prog (normalForms prog (ordered_of_WF DB prog wf)) (adequate prog) DB LB wf
      (imageOK _ _ _) test test_wf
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
    exact ⟨(Or.inl trivial),
      fun _ => ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => negReq_wf prog2 2 true r m, fun _ => trivial⟩⟩

theorem test2_wf : Tree.WF DB prog2 prog2.length false [] test2 := by
  refine ⟨by decide, ⟨_, rfl, rfl, ?_⟩, fun _ => ⟨(Or.inl trivial), fun j => j.elim0⟩⟩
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

theorem example2 : ∃ v, Eval StB own prog2 Fin.elim0 test2 v ∧ v = true := by
  obtain ⟨v, hv, _, hn⟩ := adequacy_test_one (T prog2) prog2
    (normalForms prog2 (ordered_of_WF DB prog2 wf2)) (adequate prog2) DB LB wf2 (imageOK _ _ _) test2 test2_wf
  refine ⟨v, hv, ?_⟩
  have e := (image_den (St := StB) prog2 .own Fin.elim0 test2).trans test2_den
  rw [e] at hn; exact (Option.some.inj hn).symm

/-! ## Loops, guarded division, and a template

Values are numbers.  `/` has no value at divisor `0`; it has two guards, `nz`
at its divisor, true, and `eqz` at its divisor, false. -/

inductive FN where
  | lit (k : Nat) | div | nz | eqz

@[reducible] def SN : Sig :=
  { Form := FN, arity := fun | .lit _ => 0 | .div => 2 | .nz => 1 | .eqz => 1 }

@[reducible] def StN : Std SN where
  Val := Nat
  op := fun
    | .lit k, _ => some k
    | .div, vs =>
      if vs ⟨1, by decide⟩ = 0 then none
      else some (vs ⟨0, by decide⟩ / vs ⟨1, by decide⟩)
    | .nz, vs => some (if vs ⟨0, by decide⟩ = 0 then 0 else 1)
    | .eqz, vs => some (if vs ⟨0, by decide⟩ = 0 then 1 else 0)
  truth := fun v => some (v != 0)
  count := some
  index := id

instance : OneKind StN := ⟨fun v => ⟨v != 0, rfl⟩, fun v => ⟨v, rfl⟩⟩

/-- The divisor among the parts of `/`. -/
def divisor : Fin 1 → Fin 2 := fun _ => ⟨1, by decide⟩

def two {α : Type} (a b : α) : Fin 2 → α := fun j => if j.val = 0 then a else b

def nGuards : (φ g : FN) → (Fin (SN.arity g) → Fin (SN.arity φ)) → Bool → Prop
  | .div, .nz, sel, b => sel = divisor ∧ b = true
  | .div, .eqz, sel, b => sel = divisor ∧ b = false
  | _, _, _, _ => False

def DN : Guards SN where
  free := fun | .div => False | _ => True
  guards := nGuards

theorem LN : Domains (oneType StN) DN where
  result := fun _ _ _ _ _ _ _ _ => trivial
  free_total := fun φ _ _ h _ vs _ => by
    cases φ with
    | lit k => exact ⟨_, rfl⟩
    | div => exact h.elim
    | nz => exact ⟨_, rfl⟩
    | eqz => exact ⟨_, rfl⟩
  sound := fun φ _ _ g sel b hg _ vs v _ hop ht => by
    cases φ <;> cases g <;> simp only [DN, nGuards] at hg
    · obtain ⟨rfl, rfl⟩ := hg
      simp only [StN, divisor] at hop ht ⊢
      cases hop
      by_cases hz : vs ⟨1, by decide⟩ = 0
      · simp only [hz, ↓reduceIte] at ht; exact absurd ht (by decide)
      · simp only [hz, ↓reduceIte]; exact ⟨_, rfl⟩
    · obtain ⟨rfl, rfl⟩ := hg
      simp only [StN, divisor] at hop ht ⊢
      cases hop
      by_cases hz : vs ⟨1, by decide⟩ = 0
      · simp only [hz, ↓reduceIte] at ht; exact absurd ht (by decide)
      · simp only [hz, ↓reduceIte]; exact ⟨_, rfl⟩

/-! ### A loop whose step divides where a test of its divisor holds

`step(acc, i) = nz(i) ? acc / i : acc`, iterated `3` times from `12`: at
`i = 0` the guard fails and the step keeps `12`, then `12 / 1 = 12` and
`12 / 2 = 6`. -/

def stepBody : Tree SN 2 :=
  .cond (.form .nz (fun _ => .param 1))
    (.form .div (two (.param 0) (.param 1)))
    (.param 0)

def prog3 : List (Defn SN) := [ { params := 2, body := stepBody } ]

/-- The record of a loop whose step calls no field: constants it never reads. -/
def noRecN : Nat → (m : Nat) → Tree SN m := fun _ _ => .form (.lit 0) Fin.elim0

def test3 : Tree SN 0 := .loop 0 0 noRecN (.form (.lit 3) Fin.elim0) (.form (.lit 12) Fin.elim0) Fin.elim0

theorem stepBody_noUse : ∀ r m, ¬ stepBody.Uses r m := by
  intro r m h
  rcases h with ⟨j, h⟩ | ⟨j, h⟩ | h
  · exact h
  · simp only [two] at h; split at h <;> exact h
  · exact h

theorem wf3 : WF DN prog3 := by
  intro i d hd
  match i, hd with
  | 0, hd =>
    cases hd
    refine ⟨⟨Or.inl trivial, fun _ => trivial⟩, ⟨Or.inr ⟨.nz, divisor, true, ⟨rfl, rfl⟩, ?_⟩, ?_⟩, trivial⟩
    · exact List.mem_cons_self
    · intro j; simp only [two]; split <;> trivial

theorem test3_wf : Tree.WF DN prog3 prog3.length false [] test3 :=
  ⟨by decide, ⟨_, rfl, rfl⟩, fun _ _ => ⟨Or.inl trivial, fun j => j.elim0⟩, ⟨Or.inl trivial, fun j => j.elim0⟩,
    ⟨Or.inl trivial, fun j => j.elim0⟩, fun j => j.elim0⟩

theorem step_eq (fo : Oracle StN) (ts : Fin 2 → Option Nat) :
    meaning (St := StN) prog3 0 2 fo ts = den (meaning prog3) fo ts stepBody := by
  rw [meaning_eq prog3 (ordered_of_WF DN prog3 wf3) 0 _ rfl 2 rfl]; rfl

theorem test3_den : den (St := StN) (meaning prog3) noFields Fin.elim0 test3 = some 6 := by
  simp only [test3, den]
  simp [loopO, iterO, step_eq, stepBody, den, condO, allSome, stepArgs, two, StN, SN]

/-- The theorem applies to a loop with a guarded division, and its value is
`6`. -/
theorem example3 : ∃ v, Eval StN own prog3 Fin.elim0 test3 v ∧ v = 6 := by
  obtain ⟨v, hv, _, hn⟩ := adequacy_test_one (T prog3) prog3
    (normalForms prog3 (ordered_of_WF DN prog3 wf3)) (adequate prog3) DN LN wf3 (imageOK _ _ _) test3 test3_wf
  refine ⟨v, hv, ?_⟩
  have e := (image_den (St := StN) prog3 .own Fin.elim0 test3).trans test3_den
  rw [e] at hn; exact (Option.some.inj hn).symm

/-! ### A template, a guard in force as false, and a loop that captures a value

`safe(a, b) = eqz(b) ? a : fld0(a) / b`, a template whose division is guarded
in the branch where `eqz(b)` is false; `step(acc, i, b) = safe[fld0 := id](acc, b)`,
a use of it; the loop runs `step` `3` times from `12` with `b = 2` captured:
`12, 6, 3, 1`. -/

def safeBody : Tree SN 2 :=
  .cond (.form .eqz (fun _ => .param 1))
    (.param 0)
    (.form .div (two (.field 0 1 (fun _ => .param 0)) (.param 1)))

/-- The required expression of field `0` at one argument: the argument. -/
def idReq : Nat → (m : Nat) → Tree SN m
  | _, 1 => .param 0
  | _, _ => .form (.lit 0) Fin.elim0

def stepUse : Tree SN 3 :=
  .use 0 2 idReq (two (.param 0) (.param 2))

def prog4 : List (Defn SN) := [ { params := 2, body := safeBody }, { params := 3, body := stepUse } ]

def test4 : Tree SN 0 :=
  .loop 1 1 noRecN (.form (.lit 3) Fin.elim0) (.form (.lit 12) Fin.elim0) (fun _ => .form (.lit 2) Fin.elim0)

theorem idReq_wf (n : Nat) (b : Bool) (r m : Nat) : Tree.WF DN prog4 n b [] (idReq r m) := by
  match m with
  | 1 => trivial
  | 0 => exact ⟨Or.inl trivial, fun j => j.elim0⟩
  | _ + 2 => exact ⟨Or.inl trivial, fun j => j.elim0⟩

theorem idReq_noUse (r m r' m' : Nat) : ¬ (idReq r m).Uses r' m' := by
  match m with
  | 1 => intro h; exact h
  | 0 => intro ⟨j, _⟩; exact j.elim0
  | _ + 2 => intro ⟨j, _⟩; exact j.elim0

theorem stepUse_noUse : ∀ r m, ¬ stepUse.Uses r m := by
  intro r m h
  rcases h with ⟨r', m', h⟩ | ⟨j, h⟩
  · exact idReq_noUse r' m' r m h
  · simp only [two] at h; split at h <;> exact h

theorem wf4 : WF DN prog4 := by
  intro i d hd
  match i, hd with
  | 0, hd =>
    cases hd
    refine ⟨⟨Or.inl trivial, fun _ => trivial⟩, trivial,
      ⟨Or.inr ⟨.eqz, divisor, false, ⟨rfl, rfl⟩, ?_⟩, ?_⟩⟩
    · exact List.mem_cons_self
    · intro j; simp only [two]; split
      · exact ⟨rfl, fun _ => trivial⟩
      · trivial
  | 1, hd =>
    cases hd
    refine ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => idReq_wf 1 true r m, ?_⟩
    intro j; simp only [two]; split <;> trivial

theorem test4_wf : Tree.WF DN prog4 prog4.length false [] test4 :=
  ⟨by decide, ⟨_, rfl, rfl⟩, fun _ _ => ⟨Or.inl trivial, fun j => j.elim0⟩,
    ⟨Or.inl trivial, fun j => j.elim0⟩, ⟨Or.inl trivial, fun j => j.elim0⟩,
    fun _ => ⟨Or.inl trivial, fun j => j.elim0⟩⟩

theorem safe_eq (fo : Oracle StN) (ts : Fin 2 → Option Nat) :
    meaning (St := StN) prog4 0 2 fo ts = den (meaning prog4) fo ts safeBody := by
  rw [meaning_eq prog4 (ordered_of_WF DN prog4 wf4) 0 _ rfl 2 rfl]; rfl

theorem stepUse_eq (fo : Oracle StN) (ts : Fin 3 → Option Nat) :
    meaning (St := StN) prog4 1 3 fo ts = den (meaning prog4) fo ts stepUse := by
  rw [meaning_eq prog4 (ordered_of_WF DN prog4 wf4) 1 _ rfl 3 rfl]; rfl

theorem test4_den : den (St := StN) (meaning prog4) noFields Fin.elim0 test4 = some 1 := by
  simp only [test4, den]
  simp [loopO, iterO, stepUse_eq, stepUse, safe_eq, safeBody, idReq, den, condO, allSome,
    stepArgs, two, StN, SN]

/-- The theorem applies to a loop whose step uses a template, whose division
is guarded where a test is false, and its value is `1`. -/
theorem example4 : ∃ v, Eval StN own prog4 Fin.elim0 test4 v ∧ v = 1 := by
  obtain ⟨v, hv, _, hn⟩ := adequacy_test_one (T prog4) prog4
    (normalForms prog4 (ordered_of_WF DN prog4 wf4)) (adequate prog4) DN LN wf4 (imageOK _ _ _) test4 test4_wf
  refine ⟨v, hv, ?_⟩
  have e := (image_den (St := StN) prog4 .own Fin.elim0 test4).trans test4_den
  rw [e] at hn; exact (Option.some.inj hn).symm

/-! ### Two types, and a template used at both

Values are truth values and counts.  `lt` has no value at a truth value, and no
guard is needed for that: no well-typed tree asks for one.
`pick<T>(c, a, b) = c ? a : b` is a template over any `T`, and
`main() = pick<count>(pick<truth>(tt, lt(1, 2), tt), 5, 7)` uses it at each of
the two types. -/

inductive FT where
  | tt | lit (k : Nat) | lt

@[reducible] def ST : Sig := { Form := FT, arity := fun | .lt => 2 | _ => 0 }

@[reducible] def StT : Std ST where
  Val := Bool ⊕ Nat
  op := fun
    | .tt, _ => some (.inl true)
    | .lit k, _ => some (.inr k)
    | .lt, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .inr a, .inr b => some (.inl (decide (a < b)))
      | _, _ => none
  truth := fun | .inl b => some b | .inr _ => none
  count := fun | .inr n => some n | .inl _ => none
  index := .inr

/-- The names of the two sets. -/
inductive Kind where
  | truth | count

@[reducible] def YT : TypeSystem StT where
  Ty := Kind
  mem := fun
    | .truth, v => ∃ b, v = .inl b
    | .count, v => ∃ n, v = .inr n
  form := fun
    | .tt, _, b => b = .truth
    | .lit _, _, b => b = .count
    | .lt, as, b => (∀ j, as j = .count) ∧ b = .truth
  truth := .truth
  count := .count
  truth_some := fun _ ⟨b, h⟩ => ⟨b, by rw [h]⟩
  count_some := fun _ ⟨n, h⟩ => ⟨n, by rw [h]⟩
  index_mem := fun _ _ i _ _ _ => ⟨i, rfl⟩

def DT : Guards ST where
  free := fun _ => True
  guards := fun _ _ _ _ => False

/-- Every form has a value at parts of its own types. -/
theorem LT : Domains YT DT where
  free_total := fun φ as b _ hf vs hm => by
    cases φ with
    | tt => exact ⟨_, rfl⟩
    | lit k => exact ⟨_, rfl⟩
    | lt =>
      have h0 := hm ⟨0, by decide⟩
      have h1 := hm ⟨1, by decide⟩
      rw [hf.1] at h0 h1
      obtain ⟨m, e0⟩ := h0
      obtain ⟨n, e1⟩ := h1
      exact ⟨.inl (decide (m < n)), by simp only [e0, e1]⟩
  sound := fun _ _ _ _ _ _ h => h.elim
  result := fun φ as b hf vs v hm hop => by
    cases φ with
    | tt => cases hf; cases hop; exact ⟨_, rfl⟩
    | lit k => cases hf; cases hop; exact ⟨_, rfl⟩
    | lt =>
      have h0 := hm ⟨0, by decide⟩
      have h1 := hm ⟨1, by decide⟩
      rw [hf.1] at h0 h1
      obtain ⟨m, e0⟩ := h0
      obtain ⟨n, e1⟩ := h1
      obtain ⟨_, rfl⟩ := hf
      simp only [e0, e1] at hop
      cases hop; exact ⟨_, rfl⟩

/-- Without the types it has none: `lt` at two truth values. -/
theorem lt_partial : ¬ ∀ vs, ∃ v, StT.op .lt vs = some v := fun h => by
  obtain ⟨_, e⟩ := h (fun _ => .inl true)
  cases e

def three {α : Type} (a b c : α) : Fin 3 → α :=
  fun j => if j.val = 0 then a else if j.val = 1 then b else c

def pickBody : Tree ST 3 := .cond (.param 0) (.param 1) (.param 2)

/-- The record of a template whose constraint names no call: no field is called,
and each is taken to be a constant. -/
def noReq : Nat → (m : Nat) → Tree ST m := fun _ _ => .form .tt Fin.elim0

def lit (k : Nat) : Tree ST 0 := .form (.lit k) Fin.elim0

def prog5 : List (Defn ST) := [ { params := 3, body := pickBody } ]

def test5 : Tree ST 0 :=
  .use 0 3 noReq (three
    (.use 0 3 noReq (three (.form .tt Fin.elim0) (.form .lt (two (lit 1) (lit 2)))
      (.form .tt Fin.elim0)))
    (lit 5) (lit 7))

/-- `pick` has a choice for each type: `T` is one name of a set, and the
constraint allows them all. -/
def ET : Nat → Scheme Kind := fun _ =>
  { Choice := Kind
    dom := fun T i => if i = 0 then .truth else T
    cod := fun T => T
    names := fun _ => ⟨fun _ _ _ => .truth, fun _ _ => .truth⟩ }

theorem wf5 : WF DT prog5 := by
  intro i d hd
  match i, hd with
  | 0, hd => cases hd; exact ⟨trivial, trivial, trivial⟩

theorem noReq_wf (r m : Nat) : Tree.WF DT prog5 1 false [] (noReq r m) :=
  ⟨Or.inl trivial, fun j => j.elim0⟩

theorem lit_wf (k : Nat) : Tree.WF DT prog5 1 false [] (lit k) :=
  ⟨Or.inl trivial, fun j => j.elim0⟩

theorem test5_wf : Tree.WF DT prog5 prog5.length false [] test5 := by
  refine ⟨by decide, ⟨_, rfl, rfl⟩, noReq_wf, ?_⟩
  intro j; simp only [three]; split
  · refine ⟨by decide, ⟨_, rfl, rfl⟩, noReq_wf, ?_⟩
    intro j; simp only [three]; split
    · exact ⟨Or.inl trivial, fun j => j.elim0⟩
    · split
      · refine ⟨Or.inl trivial, ?_⟩
        intro j; simp only [two]; split <;> exact lit_wf _
      · exact ⟨Or.inl trivial, fun j => j.elim0⟩
  · split <;> exact lit_wf _

theorem wt5 : WT YT ET prog5 := by
  intro i d hd T
  match i, hd with
  | 0, hd =>
    cases hd
    have h := fun i => HasTy.param (Y := YT) (E := ET) (N := (ET 0).names T)
      (Γ := fun i : Fin 3 => (ET 0).dom T i.val) i
    exact .cond (h 0) (h 1) (h 2)

theorem lit_typed (N : Names Kind) (k : Nat) : HasTy YT ET N Fin.elim0 (lit k) .count :=
  .form (as := fun _ => Kind.count) rfl (fun j => j.elim0)

theorem tt_typed (N : Names Kind) {p : Nat} (Γ : Fin p → Kind) :
    HasTy YT ET N Γ (.form FT.tt Fin.elim0) .truth :=
  .form (as := fun _ => Kind.truth) rfl (fun j => j.elim0)

theorem test5_typed (N : Names Kind) : HasTy YT ET N Fin.elim0 test5 .count := by
  refine .use (f := 0) Kind.count (fun r m => tt_typed N _) ?_
  intro j
  match j with
  | 0 =>
    refine .use (f := 0) Kind.truth (fun r m => tt_typed N _) ?_
    intro j
    match j with
    | 0 => exact tt_typed N _
    | 1 =>
      refine .form (as := fun _ => Kind.count) ⟨fun _ => rfl, rfl⟩ ?_
      intro j
      match j with
      | 0 => exact lit_typed N 1
      | 1 => exact lit_typed N 2
    | 2 => exact tt_typed N _
  | 1 => exact lit_typed N 5
  | 2 => exact lit_typed N 7

theorem pick_eq (fo : Oracle StT) (ts : Fin 3 → Option StT.Val) :
    meaning (St := StT) prog5 0 3 fo ts = condO (St := StT) (ts 0) (ts 1) (ts 2) := by
  rw [meaning_eq prog5 (ordered_of_WF DT prog5 wf5) 0 _ rfl 3 rfl]; rfl

theorem test5_den : den (St := StT) (meaning prog5) noFields Fin.elim0 test5 = some (.inr 5) := by
  simp only [test5, den, pick_eq]
  simp [den, pick_eq, condO, allSome, three, two, lit]

/-- The theorem applies to a template used at two types, and the value is the
count `5`. -/
theorem example5 : ∃ v, Eval StT own prog5 Fin.elim0 test5 v ∧ v = .inr 5 := by
  obtain ⟨v, hv, _, _, hn⟩ := adequacy_test (T prog5) own prog5
    (normalForms prog5 (ordered_of_WF DT prog5 wf5)) (adequate prog5) YT ET DT LT
    (restricts_own _ _ _) wf5 wt5 (imageOK _ _ _) test5
    test5_wf ⟨fun _ _ _ => .truth, fun _ _ => .truth⟩ .count (test5_typed _)
  refine ⟨v, hv, ?_⟩
  have e := (image_den (St := StT) prog5 .own Fin.elim0 test5).trans test5_den
  rw [e] at hn; exact (Option.some.inj hn).symm

/-! ### An overload that restricts a template

`id(x) = x`, a template, and an overload of it, `id(x) = !!x`, which the
compiler prefers at every use: another body, and the same value. -/

def prog6 : List (Defn SB) :=
  [ { params := 1, body := .param 0 },
    { params := 1, body := .form .neg (fun _ => .form .neg (fun _ => .param 0)) } ]

/-- The compiler calls the overload for the template. -/
def preferred : Pick SB := fun f fs => (if f = 0 then 1 else f, fs)

def test6 : Tree SB 0 := .use 0 1 negReq (fun _ => .form .tt Fin.elim0)

theorem neg_eval {pk : Pick SB} {ds : List (Defn SB)} {p : Nat} {η : Fin p → Bool} {t : Tree SB p}
    {v : Bool} (e : Eval StB pk ds η t v) : Eval StB pk ds η (.form F.neg (fun _ => t)) (!v) :=
  @Eval.form SB StB pk ds p η F.neg (fun _ => t) (fun _ => v) (!v) (fun _ => e) rfl

theorem negneg_eval {pk : Pick SB} {ds : List (Defn SB)} {p : Nat} {η : Fin p → Bool} {t : Tree SB p}
    {v : Bool} (e : Eval StB pk ds η t v) :
    Eval StB pk ds η (.form F.neg (fun _ => .form F.neg (fun _ => t))) v := by
  cases v <;> exact neg_eval (neg_eval e)

theorem restricts6 : Restricts (oneType StB) (fun _ => oneScheme) preferred prog6 := by
  intro g d hd c fs _
  match g, hd with
  | 0, hd =>
    cases hd
    refine ⟨_, rfl, rfl, fun a => ?_⟩
    have e1 : Eval StB preferred prog6 a.1 (.param 0) (a.1 0) := .param 0
    have e2 := negneg_eval e1
    funext v
    exact propext ⟨fun h => deterministic e2 h ▸ e1, fun h => deterministic e1 h ▸ e2⟩
  | 1, hd => exact ⟨d, hd, rfl, fun _ => rfl⟩

theorem wf6 : WF DB prog6 := by
  intro i d hd
  match i, hd with
  | 0, hd => cases hd; trivial
  | 1, hd => cases hd; exact ⟨Or.inl trivial, fun _ => ⟨Or.inl trivial, fun _ => trivial⟩⟩

theorem test6_wf : Tree.WF DB prog6 prog6.length false [] test6 :=
  ⟨by decide, ⟨_, rfl, rfl⟩, fun r m => negReq_wf prog6 2 false r m,
    fun _ => ⟨Or.inl trivial, fun j => j.elim0⟩⟩

/-- The theorem applies: what the compiler computes through the overload is
what the translation computes through the template. -/
theorem example6 : ∃ v, Eval StB preferred prog6 Fin.elim0 test6 v ∧
    (T (St := StB) prog6).nf (image (T prog6) .own Fin.elim0 test6) = (T (St := StB) prog6).img v := by
  have all := @oneType_all SB StB _ (fun _ => oneScheme) (fun _ => ⟨()⟩)
  obtain ⟨v, e, _, _, h⟩ := adequacy_test (T prog6) preferred prog6
    (normalForms prog6 (ordered_of_WF DB prog6 wf6)) (adequate prog6) (oneType StB)
    (fun _ => oneScheme) DB LB restricts6 wf6 (fun _ d _ _ => all d.body _ _) (imageOK _ _ _) test6 test6_wf
    (oneScheme.names ()) () (all test6 _ _)
  exact ⟨v, e, h⟩

/-! ### An overload that agrees with the wrong instance

```cpp
constexpr int h(long) { return 0; }
template <typename T> concept H = std::copy_constructible<T> &&
  requires(T a) { { h(a) } -> std::same_as<int>; };  // at int: h(long)
constexpr int h(int) { return 1; }
template <H T> constexpr int g(T x) { return h(x); } // at int: h(int)
constexpr int g(int x) { return h(x); }              // equals g<int>
```

The required expression is `h(long)`, always `0`, here false.  The instance the
compiler would make calls `h(int)`, always `1`, here true, and the overload
agrees with it. -/

/-- `h(long)`, as the concept finds it, and `h(int)`, as the body does. -/
def hLong : Nat → (m : Nat) → Tree SB m := fun _ _ => .form .ff Fin.elim0
def hInt : Nat → (m : Nat) → Tree SB m := fun _ _ => .form .tt Fin.elim0

/-- The template `g`, and its overload at `int`. -/
def g7 : Defn SB := { params := 1, body := .field 0 1 (fun _ => .param 0) }
def o7 : Defn SB := { params := 1, body := .form .tt Fin.elim0 }
def prog7 : List (Defn SB) := [g7, o7]

def test7 : Tree SB 0 := .use 0 1 hLong (fun _ => .form .tt Fin.elim0)

theorem tt_iff {pk : Pick SB} {ds : List (Defn SB)} {p : Nat} {η : Fin p → Bool}
    (args : Fin 0 → Tree SB p) (v : Bool) : Eval StB pk ds η (.form F.tt args) v ↔ v = true := by
  have e : Eval StB pk ds η (.form F.tt args) true :=
    @Eval.form SB StB pk ds p η F.tt args Fin.elim0 true (fun j => j.elim0) rfl
  exact ⟨fun h => deterministic h e, fun h => h ▸ e⟩

/-- **Agreeing with the template's instance is not enough**: the overload gives
the value that the instance with `h(int)` gives, at every argument, and the test
is true under the standard while its meaning is the image of false.  So
`Restricts` speaks of the body with the required expressions put in. -/
theorem not_enough :
    (∀ (vs : Fin 1 → Bool) (v : Bool), graph StB preferred prog7 o7 hInt vs v ↔
      graph StB preferred prog7 g7 hInt vs v) ∧
    Eval StB preferred prog7 Fin.elim0 test7 true ∧
    (T (St := StB) prog7).nf (image (T prog7) .own Fin.elim0 test7) =
      (T (St := StB) prog7).img false := by
  refine ⟨fun vs v => (tt_iff _ v).trans (tt_iff _ v).symm, ?_, ?_⟩
  · exact .use (vs := fun _ => true) (fun _ => (tt_iff _ true).mpr rfl) rfl rfl
      ((tt_iff _ true).mpr rfl)
  · have O : Ordered prog7 := by
      intro g d hd
      match g, hd with
      | 0, hd => cases hd; exact fun _ => trivial
      | 1, hd => cases hd; exact fun j => j.elim0
    refine (image_den prog7 .own Fin.elim0 test7).trans ?_
    simp only [test7, den]
    rw [meaning_eq prog7 O 0 _ rfl 1 rfl]
    simp [den, g7, hLong, allSome, StB, SB]

end Jlt.Model
