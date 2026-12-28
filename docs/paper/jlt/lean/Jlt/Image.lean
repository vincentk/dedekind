import Jlt.Shape

/-!
# The image of `times`, and the machine joined to it

Listing 3's `times`, as the paper prints its image:

```
times = ΛF. ΛT. λq : IsEndomorphism F T. λf : F. λx : T. λn : Bitsʷ.
  π₁ (iter (nat n) (λp. (q.call f (π₁ p), inc (π₂ p))) (x, 0))
```

In the trees of `Jlt.Templates` the template is `timesD`, a loop whose step
`stepD` is used with the record `selfRec`, which passes the template's own
record on; the step calls field `call` of that record at `f` and the
accumulator.  The loop captures `f`.

* `times_image`, `step_image`: the image of `timesD` in a record `R` is
  `T.loop 2 1 (.read R selfRec) n x [f]`, and the image of its step at the
  accumulator `p₁`, the index `p₂` and `f` is field `call` of `R` at `f` and
  `p₁`, which is `q.call f (π₁ p)` where `R` is the template's own record.
  `times_unfold`: where `n` is the image of a count `m`, the normal form is
  that of `m` such calls from `x`, where the image and the calls are well
  typed.  What stays a reading: that `T.loop` with
  `beta_loop` is the paper's `π₁ (iter (nat n) … (x, 0))`, the pair of the
  accumulator and the index, `inc` on the index, and `nat` of a bit sequence
  counting as the standard does, as `Templates.NormalForms` records under (C2').
* `times_join`: at a use of `times` as printed (`Record.timesT`, a statement
  with `cfor`) whose record is simple, its field a call of a call operator `g`
  of the program (`Shape.Shaped`), with arguments of the types of a choice of
  `(F, T)`, the machine gives the use the value `v` exactly when `Eval` gives
  the tree-level use of `timesD` the value `v`, and the store is left as it was.
* `times_join_image`: that value's image is the normal form of the printed
  image, in the record of the use, under `NormalForms` and `Adequate`, where
  the printed image is well typed.
* `times_euclid_image`, `times_bitnot_image`, `gcd_times_image`: the instances
  at `(Euclid, Pair)` and at `(bit_not<byte>, byte)`, and the use inside `gcd`.

The join goes through `Record.times_use` for the machine and an `Eval.loop`
derivation for the trees, each run computing `f` applied `n` times, with `f`
read from `Eval` at the call of `g`; the machine is deterministic
(`Local.det`), and so is `Eval`.  Form heads (a field that is an operator) are
not covered here: `Record.times_use` is stated for calls.
-/

set_option autoImplicit false

namespace Jlt.Image

open Jlt.Templates Jlt.Local
open Jlt.Machine (Modes Store Holds)

section General

variable {S : Sig} {St : Std S}

/-- The record that passes a template's own record on: each entry is the field
of the same name, at its own parameters. -/
def selfRec : Nat → (m : Nat) → Tree S m := fun r m => .field r m (fun j => .param j)

theorem subst_param {p : Nat} (t : Tree S p) : Tree.subst (fun j => .param j) t = t := by
  induction t with
  | param => rfl
  | call f k args ih => simp only [Tree.subst, ih]
  | form φ args ih => simp only [Tree.subst, ih]
  | field r k args ih => simp only [Tree.subst, ih]
  | use f k gs args _ ih => simp only [Tree.subst, ih]
  | cond c a b ihc iha ihb => simp only [Tree.subst, ihc, iha, ihb]
  | loop f k gs n z cs _ ihn ihz ihc => simp only [Tree.subst, ihn, ihz, ihc]

/-- Instantiating `selfRec` at a record gives that record. -/
@[simp] theorem inst_selfRec (fs : Nat → (m : Nat) → Tree S m) (r m : Nat) :
    Tree.inst fs (selfRec r m) = fs r m := by
  simp only [selfRec, Tree.inst]; exact subst_param _

/-- A value under a program is a value under the program with more definitions
after it. -/
theorem eval_mono {pk : Pick S} {ds : List (Defn S)} (more : List (Defn S)) {p : Nat}
    {η : Fin p → St.Val} {t : Tree S p} {v : St.Val} (e : Eval St pk ds η t v) :
    Eval St pk (ds ++ more) η t v := by
  have get : ∀ f (d : Defn S), ds[f]? = some d → (ds ++ more)[f]? = some d := fun f d h => by
    rw [List.getElem?_append_left (List.getElem?_eq_some_iff.mp h).1]; exact h
  induction e with
  | param i => exact .param i
  | form _ hop ih => exact .form ih hop
  | call _ hd h _ iha ihb => exact .call iha (get _ _ hd) h ihb
  | use _ hd h _ iha ihb => exact .use iha (get _ _ hd) h ihb
  | cond_t _ ht _ ihc iha => exact .cond_t ihc ht iha
  | cond_f _ hf _ ihc ihb => exact .cond_f ihc hf ihb
  | loop _ hm _ _ hd h h0 _ ihn ihz ihc ihs => exact .loop ihn hm ihz ihc (get _ _ hd) h h0 ihs

theorem param_eval {pk : Pick S} {ds : List (Defn S)} {p : Nat} {η : Fin p → St.Val} {i : Fin p}
    {v : St.Val} (e : Eval St pk ds η (.param i) v) : v = η i := by
  generalize ht : Tree.param i = t at e
  cases e <;> cases ht; rfl

theorem params_iff {pk : Pick S} {ds : List (Defn S)} {p : Nat} {η : Fin p → St.Val} (a b : Fin p)
    (j : Fin 2) (u : St.Val) :
    Eval St pk ds η (two (Tree.param a) (.param b) j) u ↔ u = two (η a) (η b) j := by
  unfold two; split
  · exact ⟨param_eval, fun h => h ▸ .param a⟩
  · exact ⟨param_eval, fun h => h ▸ .param b⟩

/-- What a value of a use is made of: the values of the arguments, and the
value of the chosen definition's instantiated body at them. -/
theorem use_inv {pk : Pick S} {ds : List (Defn S)} {p : Nat} {η : Fin p → St.Val} {f k : Nat}
    {fs : Nat → (m : Nat) → Tree S m} {args : Fin k → Tree S p} {v : St.Val}
    (e : Eval St pk ds η (.use f k fs args) v) :
    ∃ (vs : Fin k → St.Val) (d : Defn S), (∀ j, Eval St pk ds η (args j) (vs j)) ∧
      ds[(pk f fs).1]? = some d ∧ ∃ h : d.params = k,
        Eval St pk ds (fun i => vs (Fin.cast h i)) (Tree.inst (pk f fs).2 d.body) v := by
  generalize ht : Tree.use f k fs args = t at e
  cases e with
  | use hargs hd h hb => cases ht; exact ⟨_, _, hargs, hd, h, hb⟩
  | _ => cases ht

/-- A call at two arguments whose values are `us` has the value its call at
parameters has at `us`. -/
theorem call_iff {pk : Pick S} {ds : List (Defn S)} {g p : Nat} {η : Fin p → St.Val}
    {args : Fin 2 → Tree S p} {us : Fin 2 → St.Val}
    (hargs : ∀ j u, Eval St pk ds η (args j) u ↔ u = us j) (w : St.Val) :
    Eval St pk ds η (.call g 2 args) w ↔ Eval St pk ds us (.call g 2 (fun j => .param j)) w := by
  constructor
  · intro e
    cases e with
    | @call _ _ _ _ _ vs _ _ ha hd h hb =>
      have hv : vs = us := funext fun j => (hargs j _).mp (ha j)
      subst hv
      exact .call (fun j => .param j) hd h hb
  · intro e
    cases e with
    | @call _ _ _ _ _ vs _ _ ha hd h hb =>
      have hv : vs = us := funext fun j => param_eval (ha j)
      subst hv
      exact .call (fun j => (hargs j _).mpr rfl) hd h hb

/-- A normal form of a field applied depends only on those of the arguments,
where both applications are well typed. -/
theorem nf_field (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds) (R : Rec S) (r m : Nat)
    (us us' : Fin m → T.Tm) (h : ∀ i, T.nf (us i) = T.nf (us' i))
    (ho : T.ok (fieldImg T R r m us)) (ho' : T.ok (fieldImg T R r m us')) :
    T.nf (fieldImg T R r m us) = T.nf (fieldImg T R r m us') := by
  cases R with
  | own =>
    simp only [fieldImg] at *
    rw [F.nf_fld _ _ _ ho, F.nf_fld r m us' ho']; simp only [h]
  | read R fs => exact nf_image T ds F R (fs r m) us us' h ho ho'

end General

/-! ## `times` as a tree, and its image -/

open Jlt.Record (sig St Val dsT ds modes rec timesT stepT encP euclidD bitNotD)

/-- The step of the loop of `times`: `q.call f (π₁ p)`.  Parameters: the
accumulator (0), the index (1) and the captured `f` (2). -/
def stepD : Defn sig := ⟨3, .field 0 2 (two (.param 2) (.param 0))⟩

/-- `times` as a tree: `f` (0), `x` (1), `n` (2).  The loop counts `n`, starts
at `x`, captures `f`, and uses the step with the template's own record. -/
def timesD : Defn sig := ⟨3, .loop 2 1 selfRec (.param 2) (.param 1) (fun _ => .param 0)⟩

/-- The program of the trees: the two call operators, the step, `times`. -/
def dsI : List (Defn sig) := dsT ++ [stepD, timesD]

/-- **The image of `times`**, in a record `R`: an iteration that counts `n`,
starts at `x` and captures `f`, whose step is used with `R` passed on.  At `R :=
.own` this is the body of the paper's `ΛF. ΛT. λq. λf. λx. λn.`; `T.loop`
stands for `π₁ (iter (nat n) … (x, 0))`. -/
theorem times_image (T : Tgt sig St) (R : Rec sig) (σ : Fin 3 → T.Tm) :
    image T R σ timesD.body = T.loop 2 1 (.read R selfRec) (σ 2) (σ 1) (fun _ => σ 0) := rfl

/-- **The image of the step**: field `call` of `R` at `f` and the accumulator,
the paper's `q.call f (π₁ p)`. -/
theorem step_image (T : Tgt sig St) (R : Rec sig) (ρ : Fin 3 → T.Tm) :
    image T (.read R selfRec) ρ stepD.body = fieldImg T R 0 2 (two (ρ 2) (ρ 0)) := by
  simp only [image, imageWith, fieldImg, selfRec, stepD]
  congr 1; funext j; unfold two; split <;> rfl

/-- `m` calls of field `call` of `R` at `f`, from `x`. -/
def callN (T : Tgt sig St) (R : Rec sig) (f x : T.Tm) : Nat → T.Tm
  | 0 => x
  | m + 1 => fieldImg T R 0 2 (two f (callN T R f x m))

/-- **The iteration unfolded**: where `n` is the image of a count `m`, the image
of `times`, well typed, has the normal form of `m` calls of `q.call f` from
`x`, where these calls are well typed. -/
theorem times_unfold (T : Tgt sig St) (F : NormalForms T dsI) (R : Rec sig) (f x : T.Tm)
    (c : Val) (m : Nat) (hc : St.count c = some m)
    (hok : T.ok (T.loop 2 1 (.read R selfRec) (T.img c) x (fun _ => f)))
    (hN : ∀ i, i ≤ m → T.ok (callN T R f x i)) :
    T.nf (T.loop 2 1 (.read R selfRec) (T.img c) x (fun _ => f)) = T.nf (callN T R f x m) := by
  have okS := ok_stepN T dsI F 2 _ _ _ m (F.ok_beta_loop 2 1 _ c m _ _ hok hc)
  rw [F.beta_loop 2 1 _ c m _ _ hok hc]
  have key : ∀ i, i ≤ m →
      T.nf (stepN T 2 (.read R selfRec) (fun _ : Fin 1 => f) x i) = T.nf (callN T R f x i) := by
    intro i
    induction i with
    | zero => intro _; rfl
    | succ i ih =>
      intro hi
      have hs := okS (i + 1) hi
      have hb := F.ok_beta_use 2 stepD 3 _ _ hs rfl rfl
      show T.nf (T.use 2 3 _ _) = T.nf (fieldImg T R 0 2 _)
      rw [F.beta_use 2 stepD 3 _ _ hs rfl rfl]
      erw [step_image] at hb ⊢
      apply nf_field T dsI F R 0 2 _ _ _ hb (hN (i + 1) hi)
      intro j; unfold two; split
      · rfl
      · exact ih (Nat.le_of_succ_le hi)
  exact key m (Nat.le_refl _)

/-! ## The machine joined to the image -/

open Jlt.Typed (tys E Ch names CallSem)

/-- One step of `times` at the record whose `f(a)` calls `g`: the value `Eval`
gives the call of `g` at `f` and `a`, or `a` where it gives none. -/
noncomputable def stepF (g : Nat) (fv a : Val) : Val :=
  open Classical in
  if h : ∃ w, Eval St own dsT (two fv a) (.call g 2 (fun j => .param j)) w then Classical.choose h else a

theorem stepF_spec {g : Nat} {fv a : Val} (h : ∃ w, Eval St own dsT (two fv a) (.call g 2 (fun j => .param j)) w) :
    Eval St own dsT (two fv a) (.call g 2 (fun j => .param j)) (stepF g fv a) := by
  unfold stepF; simp only [h, dite_true]; exact Classical.choose_spec h

/-- The frame of two objects at `0` and `1`. -/
def F2 : Frame 2 := ⟨0, fun j => j.val, fun _ => true⟩

theorem holds2 (fv a : Val) : Holds F2.loc ([fv, a] : Store St) (two fv a) := by
  intro j
  match j with
  | ⟨0, _⟩ => rfl
  | ⟨1, _⟩ => rfl

section Join

variable {g : Nat} {c : Ch} {c' : (E g).Choice}

/-- What `CallSem` at `g` gives `Eval`: at `f` of type `F` and `a` of type `T`,
the call of `g` has a value of type `T`. -/
theorem call_eval (hg : g < dsT.length)
    (hdom : ∀ j : Fin 2, (E g).dom c' j.val = (names c).dom 0 2 j.val) (hcod : (E g).cod c' = c.T)
    (Hg : CallSem tys E modes ds g 2) {fv a : Val} (hF : tys.mem c.F fv) (hT : tys.mem c.T a) :
    ∃ w, Eval St own dsT (two fv a) (.call g 2 (fun j => .param j)) w ∧ tys.mem c.T w := by
  have ra : ∀ j, X St modes ds F2 ([fv, a] : Store St) (.ex (.param j)) (.val (two fv a j)) [fv, a] :=
    fun j => .read j (holds2 fv a j)
  have hty : ∀ j : Fin 2, tys.mem ((E g).dom c' j.val) (two fv a j) := fun j => by
    rw [hdom j]
    match j with
    | ⟨0, _⟩ => exact hF
    | ⟨1, _⟩ => exact hT
  obtain ⟨w, rw', hw⟩ := Hg c' F2 [fv, a] (fun j => .param j) (two fv a) ra hty
  rw [hcod] at hw
  exact ⟨w, eval_of_x (pk := own) Record.hpre Record.hcl ⟨hg, fun _ => trivial⟩ rw' (holds2 fv a), hw⟩

/-- The step on the values of type `T`. -/
noncomputable def stepA (hg : g < dsT.length)
    (hdom : ∀ j : Fin 2, (E g).dom c' j.val = (names c).dom 0 2 j.val) (hcod : (E g).cod c' = c.T)
    (Hg : CallSem tys E modes ds g 2) {fv : Val} (hF : tys.mem c.F fv)
    (a : {v // tys.mem c.T v}) : {v // tys.mem c.T v} :=
  ⟨stepF g fv a.1, by
    obtain ⟨w, e, hw⟩ := call_eval hg hdom hcod Hg hF a.2
    rw [deterministic (stepF_spec ⟨w, e⟩) e]; exact hw⟩

theorem stepA_eval (hg : g < dsT.length)
    (hdom : ∀ j : Fin 2, (E g).dom c' j.val = (names c).dom 0 2 j.val) (hcod : (E g).cod c' = c.T)
    (Hg : CallSem tys E modes ds g 2) {fv : Val} (hF : tys.mem c.F fv) (a : {v // tys.mem c.T v}) :
    Eval St own dsT (two fv a.1) (.call g 2 (fun j => .param j)) (stepA hg hdom hcod Hg hF a).1 :=
  stepF_spec (let ⟨w, e, _⟩ := call_eval hg hdom hcod Hg hF a.2; ⟨w, e⟩)

/-- At a simple record whose field is a call of `g`, the instance of `times`
as printed is the instance at `Record.rec g`. -/
theorem body_inst {fs : Nat → (m : Nat) → Tree sig m}
    (hs : Shape.Shaped (fun _ _ => .call g) (fun r m => r = 0 ∧ m = 2) fs) :
    Record.timesBody.inst fs = Record.timesBody.inst (rec g) := by
  have hu : Typed.allT (fun _ t => ∀ r m, t.Uses r m → r = 0 ∧ m = 2) Record.timesBody :=
    ⟨⟨fun r m h => ?_, fun r m h => ?_, fun r m h => ?_, fun r m h => ?_⟩, fun r m h => ?_⟩
  · rw [Shape.stmt_inst_simple hs _ hu, Shape.stmt_inst_simple (Shape.rec_simple g) _ hu]
  · obtain ⟨j, _⟩ := h; exact j.elim0
  · obtain ⟨j, h⟩ := h; exact (Shape.two_noUse _ _ r m j h).elim
  · rcases h with ⟨rfl, rfl⟩ | ⟨j, h⟩
    · exact ⟨rfl, rfl⟩
    · exact (Shape.two_noUse _ _ r m j h).elim
  · obtain ⟨_, h⟩ := h; exact h.elim
  · exact h.elim

theorem use_congr {t k : Nat} {D : Fn sig} (hD : ds[t]? = some D) {fs fs' : Nat → (m : Nat) → Tree sig m}
    (he : D.body.inst fs = D.body.inst fs') {n : Nat} {F : Frame n} {σ σ' : Store St}
    {args : Fin k → Tree sig n} {v : Val}
    (r : X St modes ds F σ (.ex (.use t k fs args)) (.val v) σ') :
    X St modes ds F σ (.ex (.use t k fs' args)) (.val v) σ' := by
  cases r with
  | use σs h0 hargs hD' h rb =>
    rw [hD] at hD'; cases hD'
    exact .use σs h0 hargs hD h (by rw [← he]; exact rb)

/-- The step of `timesD` instantiated at a simple record: the call of `g` at
`f` and the accumulator. -/
theorem step_inst {fs : Nat → (m : Nat) → Tree sig m}
    (hs : Shape.Shaped (fun _ _ => .call g) (fun r m => r = 0 ∧ m = 2) fs) :
    Tree.inst (p := stepD.params) fs stepD.body =
      .call g 2 (two (.param ⟨2, by decide⟩) (.param ⟨0, by decide⟩)) := by
  simp only [stepD, Tree.inst]
  rw [hs 0 2 ⟨rfl, rfl⟩, Shape.subst_tree]
  simp only [Shape.Head.app]
  congr 1; funext j; unfold two; split <;> rfl

/-- **The machine and the trees agree on `times`.**  At a choice `c` of
`(F, T)`, where the record is simple, its field `f(a)` a call of the call
operator `g` at the types `c` names that keeps its types (as in
`Typed.times_defined`), and the arguments run to values `vs` of the parameters'
types: the machine gives the use of `times` as printed the value `v`, leaving
the store as it found it, exactly when `Eval` gives the tree-level use of
`timesD` at `vs` the value `v`. -/
theorem times_join (hg : g < dsT.length)
    (hdom : ∀ j : Fin 2, (E g).dom c' j.val = (names c).dom 0 2 j.val) (hcod : (E g).cod c' = c.T)
    (Hg : CallSem tys E modes ds g 2) {fs : Nat → (m : Nat) → Tree sig m}
    (hs : Shape.Shaped (fun _ _ => .call g) (fun r m => r = 0 ∧ m = 2) fs)
    {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 3 → Tree sig n) (vs : Fin 3 → Val)
    (ra : ∀ j, X St modes ds F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 2).dom c j.val) (vs j)) (v : Val) (σ' : Store St) :
    X St modes ds F σ (.ex (.use 2 3 fs args)) (.val v) σ' ↔
      σ' = σ ∧ Eval St own dsI vs (.use 3 3 fs (fun j => .param j)) v := by
  have hF : tys.mem c.F (vs 0) := hm 0
  let a0 : {v // tys.mem c.T v} := ⟨vs 1, hm 1⟩
  obtain ⟨N, hN⟩ : ∃ a, vs 2 = Val.size a := hm 2
  let f := stepA hg hdom hcod Hg hF
  -- the machine
  have Hs : Record.StepRuns (M := modes) (P := ds) Subtype.val f (vs 0) g := by
    intro G τ η a hη h0 h1
    have e : Eval St own dsT η (stepT g) (f a).1 := by
      show Eval St own dsT η (.call g 2 (two (.param 0) (.param 1))) _
      refine (call_iff (us := two (vs 0) a.1) (fun j u => ?_) _).mpr (stepA_eval hg hdom hcod Hg hF a)
      rw [params_iff, h0, h1]
    exact x_of_eval Record.hpre Record.hcl (Record.closed_step hg) e G τ hη
  have ha : ∀ j, X St modes ds F σ (.ex (args j)) (.val (three (vs 0) a0.1 (Val.size N) j)) σ := by
    intro j
    match j with
    | ⟨0, _⟩ => exact ra 0
    | ⟨1, _⟩ => exact ra 1
    | ⟨2, _⟩ => rw [← hN]; exact ra 2
  have ru := use_congr (fs := rec g) (fs' := fs) rfl (body_inst hs).symm
    (Record.times_use Hs (t := 2) rfl Record.modes_times F σ args a0 N ha)
  -- the trees
  have hb : Tree.inst (p := timesD.params) fs timesD.body =
      .loop 2 1 fs (.param ⟨2, by decide⟩) (.param ⟨1, by decide⟩) (fun _ => .param ⟨0, by decide⟩) := by
    simp only [timesD, Tree.inst, inst_selfRec]; rfl
  have ev : Eval St own dsI vs (.use 3 3 fs (fun j => .param j)) (Gcd.times f a0 N.toNat).1 := by
    refine .use (vs := vs) (d := timesD) (fun j => .param j) rfl rfl ?_
    show Eval St own dsI _ (Tree.inst fs timesD.body) _
    rw [hb]
    refine .loop (c := vs 2) (v₀ := vs 1) (ws := fun _ => vs 0) (d := stepD)
      (vs := fun i => (Gcd.times f a0 i).1) (.param _) (by rw [hN]) (.param _)
      (fun _ => .param _) rfl rfl rfl (fun i _ => ?_)
    rw [step_inst hs, Gcd.times_succ']
    refine (call_iff (us := two (vs 0) (Gcd.times f a0 i).1) (fun j u => ?_) _).mpr
      (eval_mono _ (stepA_eval hg hdom hcod Hg hF _))
    rw [params_iff]; rfl
  constructor
  · intro r
    obtain ⟨h1, h2⟩ := det r ru
    cases h1
    exact ⟨h2, ev⟩
  · rintro ⟨rfl, e⟩
    rw [deterministic e ev]
    exact ru

/-- **The machine's value of `times` as printed is the normal form of its
image**: the printed image in the record of the use, `fs` read in the
template's own record, under the hypotheses of `Templates.adequacy`, the
printed image well typed among them. -/
theorem times_join_image (hg : g < dsT.length)
    (hdom : ∀ j : Fin 2, (E g).dom c' j.val = (names c).dom 0 2 j.val) (hcod : (E g).cod c' = c.T)
    (Hg : CallSem tys E modes ds g 2) {fs : Nat → (m : Nat) → Tree sig m}
    (hs : Shape.Shaped (fun _ _ => .call g) (fun r m => r = 0 ∧ m = 2) fs)
    {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 3 → Tree sig n) (vs : Fin 3 → Val)
    (ra : ∀ j, X St modes ds F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 2).dom c j.val) (vs j)) {v : Val} {σ' : Store St}
    (r : X St modes ds F σ (.ex (.use 2 3 fs args)) (.val v) σ')
    (T : Tgt sig St) (NF : NormalForms T dsI) (A : Adequate T)
    (hok : T.ok (T.loop 2 1 (.read (.read .own fs) selfRec) (T.img (vs 2)) (T.img (vs 1))
      (fun _ => T.img (vs 0)))) :
    T.nf (T.loop 2 1 (.read (.read .own fs) selfRec) (T.img (vs 2)) (T.img (vs 1)) (fun _ => T.img (vs 0))) =
      T.img v := by
  have e := ((times_join hg hdom hcod Hg hs F σ args vs ra hm v σ').mp r).2
  obtain ⟨vs', d, hargs, hd, h, hb⟩ := use_inv e
  have hv : vs' = vs := funext fun j => param_eval (hargs j)
  subst hv
  obtain rfl : d = timesD := Option.some.inj (hd.symm.trans rfl)
  replace hb : Eval St own dsI (fun i => vs' (Fin.cast h i)) (Tree.inst fs timesD.body) v := hb
  have ho : T.ok (image T .own (fun i => T.img (vs' (Fin.cast h i))) (Tree.inst fs timesD.body)) := by
    rw [← image_read T dsI NF .own fs]; exact hok
  rw [← values T dsI NF A.agrees hb .own ho, ← image_read T dsI NF .own fs]
  rfl

end Join

/-! ## The instances -/

open Jlt.Typed (mem)

theorem dom_euclid : ∀ j : Fin 2, (E 0).dom () j.val = (names .euclid).dom 0 2 j.val :=
  fun ⟨j, hj⟩ => by rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl <;> rfl

theorem dom_bitnot : ∀ j : Fin 2, (E 1).dom () j.val = (names .bitnot).dom 0 2 j.val :=
  fun ⟨j, hj⟩ => by rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl <;> rfl

/-- **`times` at `(Euclid, Pair)`**: the machine's value of a use at Listing
3's record, at arguments of the types `Euclid`, `Pair` and `size_t`, is the
normal form of the printed image.  `Euclid`'s call operator keeps its types by
the guard rule and typing (`Shape.euclid_callSem`). -/
theorem times_euclid_image {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 3 → Tree sig n)
    (vs : Fin 3 → Val) (ra : ∀ j, X St modes ds F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 2).dom Ch.euclid j.val) (vs j)) {v : Val} {σ' : Store St}
    (r : X St modes ds F σ (.ex (.use 2 3 (rec 0) args)) (.val v) σ')
    (T : Tgt sig St) (NF : NormalForms T dsI) (A : Adequate T)
    (hok : T.ok (T.loop 2 1 (.read (.read .own (rec 0)) selfRec) (T.img (vs 2)) (T.img (vs 1))
      (fun _ => T.img (vs 0)))) :
    T.nf (T.loop 2 1 (.read (.read .own (rec 0)) selfRec) (T.img (vs 2)) (T.img (vs 1))
      (fun _ => T.img (vs 0))) = T.img v :=
  times_join_image (g := 0) (c := .euclid) (c' := ()) (by decide) dom_euclid rfl Shape.euclid_callSem
    (Shape.rec_simple 0) F σ args vs ra hm r T NF A hok

/-- **`times` at `(bit_not<byte>, byte)`**, likewise. -/
theorem times_bitnot_image {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 3 → Tree sig n)
    (vs : Fin 3 → Val) (ra : ∀ j, X St modes ds F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 2).dom Ch.bitnot j.val) (vs j)) {v : Val} {σ' : Store St}
    (r : X St modes ds F σ (.ex (.use 2 3 (rec 1) args)) (.val v) σ')
    (T : Tgt sig St) (NF : NormalForms T dsI) (A : Adequate T)
    (hok : T.ok (T.loop 2 1 (.read (.read .own (rec 1)) selfRec) (T.img (vs 2)) (T.img (vs 1))
      (fun _ => T.img (vs 0)))) :
    T.nf (T.loop 2 1 (.read (.read .own (rec 1)) selfRec) (T.img (vs 2)) (T.img (vs 1))
      (fun _ => T.img (vs 0))) = T.img v :=
  times_join_image (g := 1) (c := .bitnot) (c' := ()) (by decide) dom_bitnot rfl Typed.bitNot_sem
    (Shape.rec_simple 1) F σ args vs ra hm r T NF A hok

/-- **The use inside `gcd`**: `times(Euclid{}, Pair{a, b}, 64uz)`, whose field
`a` is `gcd(a, b)` on the machine (`Record.gcd_run`), has as value the image's
normal form, `Euclid`'s step applied 64 times. -/
theorem gcd_times_image (a b : UInt32) (T : Tgt sig St) (NF : NormalForms T dsI) (A : Adequate T)
    (hok : T.ok (T.loop 2 1 (.read (.read .own (rec 0)) selfRec) (T.img (.size (BitVec.ofNat 64 64)))
      (T.img (encP ⟨a, b⟩)) (fun _ => T.img (.tuple [])))) :
    T.nf (T.loop 2 1 (.read (.read .own (rec 0)) selfRec) (T.img (.size (BitVec.ofNat 64 64)))
      (T.img (encP ⟨a, b⟩)) (fun _ => T.img (.tuple []))) =
      T.img (encP (Gcd.times Gcd.euclid ⟨a, b⟩ 64)) := by
  have hσ : Holds Record.F0.loc ([] : Store St) (Fin.elim0 : Fin 0 → Val) := fun i => i.elim0
  let args : Fin 3 → Tree sig 0 := three Record.unit
    (Record.aggT (k := 2) (two (Record.ulitT a.toBitVec) (Record.ulitT b.toBitVec))) (Record.slitT 64)
  let vs : Fin 3 → Val := three (.tuple []) (encP ⟨a, b⟩) (.size (BitVec.ofNat 64 64))
  have ra : ∀ j, X St modes ds Record.F0 [] (.ex (args j)) (.val (vs j)) [] := fun j =>
    match j with
    | ⟨0, _⟩ => Record.x_of_ev Record.closed_unit rfl _ _ hσ
    | ⟨1, _⟩ => by
      show X St modes ds Record.F0 [] (.ex (Record.aggT (k := 2)
        (two (Record.ulitT a.toBitVec) (Record.ulitT b.toBitVec)))) (.val (encP ⟨a, b⟩)) []
      refine Record.x_of_ev (t := Record.aggT (k := 2) (two (Record.ulitT a.toBitVec) (Record.ulitT b.toBitVec)))
        (by intro j; exact Record.closed_two (Record.closed_ulit _) (Record.closed_ulit _) j) ?_ _ _ hσ
      simp [Record.ev, Record.aggT, Record.ulitT, Record.optFn, two, Record.sig, List.ofFn_succ, encP]
    | ⟨2, _⟩ => Record.x_of_ev (Record.closed_slit 64) rfl _ _ hσ
  have hm : ∀ j : Fin 3, tys.mem ((E 2).dom Ch.euclid j.val) (vs j) := fun j =>
    match j with
    | ⟨0, _⟩ => rfl
    | ⟨1, _⟩ => ⟨_, rfl⟩
    | ⟨2, _⟩ => ⟨_, rfl⟩
  have ru := Record.times_use Record.euclid_step (t := 2) rfl Record.modes_times Record.F0 [] args
    ⟨a, b⟩ (BitVec.ofNat 64 64) ra
  exact times_euclid_image Record.F0 [] args vs ra hm ru T NF A hok

end Jlt.Image
