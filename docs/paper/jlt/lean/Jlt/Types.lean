import Jlt.Templates
import Jlt.Restriction

/-!
# Types as sets, and Corollary Defined with them

No type is named here.  A system of types is any collection `Ty` of names with
a set of values for each, given by its characteristic predicate `mem`, and a
form is an arrow from the sets of its parts to the set of its result
(`TypeSystem`).  A byte, a count and a pair are instances.

A template's type parameter stands for one set, not yet chosen.  `Scheme.Choice`
is the collection of choices its concept allows, the set that the concept's
predicate carves out, and the types of the template's parameters, of its result
and of the fields of its record are arrows from it: whatever mentions `T`
factors through the choice.  So `T` ranges over names of sets and never over
templates.

This is weaker than what the paper asks.  Write `t(c)` for "the body is well
typed at the choice `c`".  `WT` is the meet of `t(c)` over all choices `c`.  The
paper types the body once, with `T` open, and what is typed so is typed at every
choice, by substitution: the paper's condition lies below the meet, and the
theorems here, which assume only the meet, cover it.  The converse fails: where
the constraint allows counts only, `x + 1` is typed at every choice and not with
`T` open.  The open check is one finite check.  The meet runs over all choices,
often infinitely many, and a search through them can refute it, at one choice
that fails, and never confirm it.  That the image is well typed with `T` open is
a statement about System F and is not made here.  The substitution step is made
in `Jlt.Generic` for this judgement, with an archetype among the choices in the
place of the open `T` (`ren_typed`, `WT_of_arch`), and not for System F.

`inst_typed`: a template's body with a use's required expressions put in has
the type that the choice gives, so putting types in preserves them.  `defined`
and `adequacy_test` are Corollary Defined and the whole of Theorem Adequacy:
every well-formed, well-typed test has exactly one value, the value lies in the
set of its type, and the meaning is its image.  On the side of System F they
assume one statement that no citation supplies, `ImageOK`: the image of a
typed test is well typed.  A form needs a value only at
parts of its own types, so `+` needs none at a truth value.

Where the compiler prefers an overload to a template, the translation reads the
template.  `Restricts` asks that what is chosen be a restriction of the
template's body with the required expressions put in, and with it the meaning is
still the value that the standard gives.
-/

set_option autoImplicit false

namespace Jlt.Types
open Jlt.Templates Jlt.Restriction

variable {S : Sig} {St : Std S}

/-- Types, and their sets of values: `mem τ` is the characteristic predicate of
the set of `τ`; `form φ as b` says that `φ` takes parts of the types `as` to a
result of the type `b`, at more than one choice of types where the form is
generic; a condition is of type `truth`, whose values have a truth, a bound and
an index of type `count`, whose values count something, and the indices below a count are counts. -/
structure TypeSystem (St : Std S) where
  Ty : Type
  mem : Ty → St.Val → Prop
  form : (φ : S.Form) → (Fin (S.arity φ) → Ty) → Ty → Prop
  truth : Ty
  count : Ty
  truth_some : ∀ v, mem truth v → ∃ b, St.truth v = some b
  count_some : ∀ v, mem count v → ∃ m, St.count v = some m
  index_mem : ∀ c m i, mem count c → St.count c = some m → i < m → mem count (St.index i)

/-- What a constraint names, typed: the types of the parameters and of the
result of each field, by its number and its number of arguments. -/
structure Names (Ty : Type) where
  dom : Nat → Nat → Nat → Ty
  cod : Nat → Nat → Ty

/-- The type of a definition: the choices of types its constraint allows (one
choice where it is no template), and at each of them the types of the
parameters, by their place, of the result, and of the fields of its record. -/
structure Scheme (Ty : Type) where
  Choice : Type
  dom : Choice → Nat → Ty
  cod : Choice → Ty
  names : Choice → Names Ty

/-- A tree has the type `τ` where its parameters have the types `Γ` and the
fields of the record it may call the types `N`.  A call and a use pick a choice
of types for the definition they name. -/
inductive HasTy (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) :
    Names Y.Ty → {p : Nat} → (Fin p → Y.Ty) → Tree S p → Y.Ty → Prop where
  | param {N : Names Y.Ty} {p : Nat} {Γ : Fin p → Y.Ty} (i : Fin p) : HasTy Y E N Γ (.param i) (Γ i)
  | form {N : Names Y.Ty} {p : Nat} {Γ : Fin p → Y.Ty} {φ : S.Form}
      {args : Fin (S.arity φ) → Tree S p} {as : Fin (S.arity φ) → Y.Ty} {b : Y.Ty} :
      Y.form φ as b → (∀ j, HasTy Y E N Γ (args j) (as j)) → HasTy Y E N Γ (.form φ args) b
  | call {N : Names Y.Ty} {p : Nat} {Γ : Fin p → Y.Ty} {f k : Nat} {args : Fin k → Tree S p}
      (c : (E f).Choice) :
      (∀ j, HasTy Y E N Γ (args j) ((E f).dom c j.val)) →
      HasTy Y E N Γ (.call f k args) ((E f).cod c)
  | field {N : Names Y.Ty} {p : Nat} {Γ : Fin p → Y.Ty} {r k : Nat} {args : Fin k → Tree S p} :
      (∀ j, HasTy Y E N Γ (args j) (N.dom r k j.val)) →
      HasTy Y E N Γ (.field r k args) (N.cod r k)
  | use {N : Names Y.Ty} {p : Nat} {Γ : Fin p → Y.Ty} {f k : Nat}
      {gs : Nat → (m : Nat) → Tree S m} {args : Fin k → Tree S p} (c : (E f).Choice) :
      (∀ r m, HasTy Y E N (fun i : Fin m => ((E f).names c).dom r m i.val) (gs r m)
        (((E f).names c).cod r m)) →
      (∀ j, HasTy Y E N Γ (args j) ((E f).dom c j.val)) →
      HasTy Y E N Γ (.use f k gs args) ((E f).cod c)
  | cond {N : Names Y.Ty} {p : Nat} {Γ : Fin p → Y.Ty} {c a b : Tree S p} {τ : Y.Ty} :
      HasTy Y E N Γ c Y.truth → HasTy Y E N Γ a τ → HasTy Y E N Γ b τ →
      HasTy Y E N Γ (.cond c a b) τ
  | loop {N : Names Y.Ty} {p : Nat} {Γ : Fin p → Y.Ty} {f k : Nat}
      {gs : Nat → (m : Nat) → Tree S m} {n z : Tree S p}
      {cs : Fin k → Tree S p} {τ : Y.Ty} (c : (E f).Choice) :
      (∀ r m, HasTy Y E N (fun i : Fin m => ((E f).names c).dom r m i.val) (gs r m)
        (((E f).names c).cod r m)) →
      (E f).dom c 0 = τ → (E f).dom c 1 = Y.count → (E f).cod c = τ →
      HasTy Y E N Γ n Y.count → HasTy Y E N Γ z τ →
      (∀ j, HasTy Y E N Γ (cs j) ((E f).dom c (j.val + 2))) →
      HasTy Y E N Γ (.loop f k gs n z cs) τ

/-- Each definition's body has its type at every choice its constraint allows,
whether the program uses that choice or not. -/
def WT (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (ds : List (Defn S)) : Prop :=
  ∀ (g : Nat) (d : Defn S), ds[g]? = some d → ∀ c : (E g).Choice,
    HasTy Y E ((E g).names c) (fun i : Fin d.params => (E g).dom c i.val) d.body ((E g).cod c)

/-! ## Putting trees and types in preserves types -/

theorem subst_typed {Y : TypeSystem St} {E : Nat → Scheme Y.Ty} {N : Names Y.Ty} {p q : Nat}
    {Γ : Fin p → Y.Ty} {Δ : Fin q → Y.Ty} {t : Tree S p} {τ : Y.Ty} (h : HasTy Y E N Γ t τ) :
    ∀ σ : Fin p → Tree S q, (∀ i, HasTy Y E N Δ (σ i) (Γ i)) →
      HasTy Y E N Δ (Tree.subst σ t) τ := by
  induction h with
  | param i => intro σ hσ; exact hσ i
  | form hf _ ih => intro σ hσ; exact .form hf (fun j => ih j σ hσ)
  | call c _ ih => intro σ hσ; exact .call c (fun j => ih j σ hσ)
  | field _ ih => intro σ hσ; exact .field (fun j => ih j σ hσ)
  | use c hg _ _ ih => intro σ hσ; exact .use c hg (fun j => ih j σ hσ)
  | cond _ _ _ ihc iha ihb => intro σ hσ; exact .cond (ihc σ hσ) (iha σ hσ) (ihb σ hσ)
  | loop c hg h0 h1 h2 _ _ _ _ ihn ihz ihc =>
    intro σ hσ; exact .loop c hg h0 h1 h2 (ihn σ hσ) (ihz σ hσ) (fun j => ihc j σ hσ)

/-- **Instantiation preserves types.** -/
theorem inst_typed {Y : TypeSystem St} {E : Nat → Scheme Y.Ty} {N N' : Names Y.Ty}
    (fs : Nat → (m : Nat) → Tree S m)
    (hfs : ∀ r m, HasTy Y E N' (fun i : Fin m => N.dom r m i.val) (fs r m) (N.cod r m))
    {p : Nat} {Γ : Fin p → Y.Ty} {t : Tree S p} {τ : Y.Ty} (h : HasTy Y E N Γ t τ) :
    HasTy Y E N' Γ (Tree.inst fs t) τ := by
  induction h with
  | param i => exact .param i
  | form hf _ ih => exact .form hf (fun j => ih j)
  | call c _ ih => exact .call c (fun j => ih j)
  | @field _ _ r k args _ ih => exact subst_typed (hfs r k) _ (fun j => ih j)
  | use c _ _ ihg ih => exact .use c (fun r m => ihg r m) (fun j => ih j)
  | cond _ _ _ ihc iha ihb => exact .cond (ihc) (iha) (ihb)
  | loop c _ h0 h1 h2 _ _ _ ihg ihn ihz ihc =>
    exact .loop c (fun r m => ihg r m) h0 h1 h2 (ihn) (ihz) (fun j => ihc j)

/-! ## The standard gives every test a value: Corollary Defined -/

/-- What the guards promise at parts of a form's own types: a free form has a
value, any other has one where one of its guards has the given truth, and a
value is of the result's type. -/
structure Domains (Y : TypeSystem St) (D : Guards S) : Prop where
  free_total : ∀ φ as b, D.free φ → Y.form φ as b → ∀ vs, (∀ j, Y.mem (as j) (vs j)) →
    ∃ v, St.op φ vs = some v
  sound : ∀ φ as b g sel t, D.guards φ g sel t → Y.form φ as b → ∀ vs v,
    (∀ j, Y.mem (as j) (vs j)) → St.op g (fun j => vs (sel j)) = some v → St.truth v = some t →
    ∃ w, St.op φ vs = some w
  result : ∀ φ as b, Y.form φ as b → ∀ vs v, (∀ j, Y.mem (as j) (vs j)) →
    St.op φ vs = some v → Y.mem b v

/-- A tree has one value of type `τ`, at all values of the types `Γ`, whether
each use calls its template or what the compiler chooses. -/
def Valued (Y : TypeSystem St) (pk : Pick S) (ds : List (Defn S)) {p : Nat} (Γ : Fin p → Y.Ty)
    (t : Tree S p) (τ : Y.Ty) : Prop :=
  ∀ η : Fin p → St.Val, (∀ i, Y.mem (Γ i) (η i)) →
    ∃ v, Eval St own ds η t v ∧ Eval St pk ds η t v ∧ Y.mem τ v

/-- The required expressions `fs` of a use of `g`, at the choice `c` of types,
have values where the template's body uses them. -/
def Fields (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (pk : Pick S) (ds : List (Defn S)) (g : Nat)
    (d : Defn S) (c : (E g).Choice) (fs : Nat → (m : Nat) → Tree S m) : Prop :=
  ∀ r m, d.body.Uses r m →
    Valued Y pk ds (fun i : Fin m => ((E g).names c).dom r m i.val) (fs r m) (((E g).names c).cod r m)

/-- What the induction over definitions carries: at every choice of types, the
body instantiated with required expressions that have values where the body uses
them has a value. -/
def Total (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (pk : Pick S) (ds : List (Defn S)) (g : Nat) :
    Prop :=
  ∀ (d : Defn S), ds[g]? = some d → ∀ (c : (E g).Choice) (fs : Nat → (m : Nat) → Tree S m),
    Fields Y E pk ds g d c fs →
    Valued Y pk ds (fun i : Fin d.params => (E g).dom c i.val) (Tree.inst fs d.body) ((E g).cod c)

/-- The values the standard gives a definition's body, instantiated with `fs`,
as a function of its arguments: at most one (`deterministic`). -/
def graph (St : Std S) (pk : Pick S) (ds : List (Defn S)) (d : Defn S)
    (fs : Nat → (m : Nat) → Tree S m) (vs : Fin d.params → St.Val) (v : St.Val) : Prop :=
  Eval St pk ds vs (Tree.inst fs d.body) v

/-- **What the compiler chooses is a restriction of the template**, at every use
whose required expressions have values: it takes as many arguments, and at
arguments of the use's types it gives the value that the template's body gives
with the required expressions put in.  The last words matter: the instance the
compiler would make of the template may name another function than the required
expression does, and then agreeing with that instance is not enough
(`Jlt.Model.not_enough`).

Two ways in which this asks more than the paper's "wherever the compiler chooses
it": it speaks of every choice of types and every record, whether the program has
that use or not; and `pk` sees the template and its required expressions and not
the types, so an overload for one type of a template whose constraint names no call
is out of reach. -/
def Restricts (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (pk : Pick S) (ds : List (Defn S)) : Prop :=
  ∀ (g : Nat) (d : Defn S), ds[g]? = some d → ∀ (c : (E g).Choice) (fs : Nat → (m : Nat) → Tree S m),
    Fields Y E pk ds g d c fs →
    ∃ d', ds[(pk g fs).1]? = some d' ∧ ∃ h : d'.params = d.params,
      IsRestriction
        (fun a : {vs : Fin d.params → St.Val // ∀ i, Y.mem ((E g).dom c i.val) (vs i)} => a.1)
        (fun a => graph St pk ds d' (pk g fs).2 (fun i => a.1 (Fin.cast h i)))
        (graph St pk ds d fs)

/-- Without overloads there is nothing to ask. -/
theorem restricts_own (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (ds : List (Defn S)) :
    Restricts Y E own ds :=
  fun _ d hd _ _ _ => ⟨d, hd, rfl, fun _ => rfl⟩

/-- Some required expressions, for a tree that has no call of a field. -/
def noFields : Nat → (m : Nat) → Tree S m := fun _ _ => .call 0 0 Fin.elim0

/-- The conditions in force hold: each has a value, with its truth. -/
def Holds (St : Std S) (ds : List (Defn S)) (fs : Nat → (m : Nat) → Tree S m) {p : Nat}
    (η : Fin p → St.Val) (G : List (Tree S p × Bool)) : Prop :=
  ∀ cb ∈ G, ∃ v, Eval St own ds η (Tree.inst fs cb.1) v ∧ St.truth v = some cb.2

/-- A plain definition before `n` has a value at all arguments of its types. -/
theorem plain_total (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (pk : Pick S) (ds : List (Defn S))
    (n : Nat) (tot : ∀ g < n, Total Y E pk ds g) (f : Nat) (hf : f < n) (d : Defn S) (hd : ds[f]? = some d)
    (hno : ∀ r m, ¬ d.body.Uses r m) (c : (E f).Choice) :
    Valued Y pk ds (fun i : Fin d.params => (E f).dom c i.val) d.body ((E f).cod c) := by
  have h := tot f hf d hd c noFields (fun r m hu => absurd hu (hno r m))
  rwa [inst_of_noUse noFields d.body hno] at h

theorem tree_total (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (D : Guards S) (L : Domains Y D)
    (pk : Pick S) (ds : List (Defn S)) (R : Restricts Y E pk ds) (n : Nat) (fields : Bool)
    (tot : ∀ g < n, Total Y E pk ds g)
    (N : Names Y.Ty) (fs : Nat → (m : Nat) → Tree S m) {p : Nat} (t : Tree S p) :
    ∀ (G : List (Tree S p × Bool)), t.WF D ds n fields G →
    ∀ (Γ : Fin p → Y.Ty) (τ : Y.Ty), HasTy Y E N Γ t τ →
    (∀ r m, t.Uses r m → Valued Y pk ds (fun i : Fin m => N.dom r m i.val) (fs r m) (N.cod r m)) →
    ∀ η : Fin p → St.Val, (∀ i, Y.mem (Γ i) (η i)) → Holds St ds fs η G →
    ∃ v, Eval St own ds η (Tree.inst fs t) v ∧ Eval St pk ds η (Tree.inst fs t) v ∧ Y.mem τ v := by
  induction t with
  | param i => intro _ _ Γ τ ht _ η hη _; cases ht; exact ⟨η i, .param i, .param i, hη i⟩
  | @form p φ args ih =>
    intro G ⟨hg, hw⟩ Γ τ ht hfs η hη hG
    cases ht with
    | form hform hargs =>
    have hv := fun j => ih j G (hw j) Γ _ (hargs j) (fun r m hu => hfs r m ⟨j, hu⟩) η hη hG
    let vs := fun j => Classical.choose (hv j)
    have hvs := fun j => (Classical.choose_spec (hv j)).1
    have hps := fun j => (Classical.choose_spec (hv j)).2.1
    have hms := fun j => (Classical.choose_spec (hv j)).2.2
    have hop : ∃ v, St.op φ vs = some v := by
      rcases hg with hfree | ⟨g, sel, b, hgs, hmem⟩
      · exact L.free_total φ _ _ hfree hform vs hms
      · obtain ⟨u, he, ht⟩ := hG _ hmem
        cases he with
        | form hargs' hop' =>
          have : (fun j => vs (sel j)) = _ :=
            funext (fun j => deterministic (hvs (sel j)) (hargs' j))
          rw [← this] at hop'
          exact L.sound φ _ _ g sel b hgs hform vs u hms hop' ht
    obtain ⟨v, hop⟩ := hop
    exact ⟨v, .form hvs hop, .form hps hop, L.result φ _ _ hform vs v hms hop⟩
  | call g k args ih =>
    intro G ⟨hg, ⟨d, hd, hk, hno⟩, hw⟩ Γ τ ht hfs η hη hG
    cases ht with
    | call c hargs =>
    have hv := fun j => ih j G (hw j) Γ _ (hargs j) (fun r m hu => hfs r m ⟨j, hu⟩) η hη hG
    let vs := fun j => Classical.choose (hv j)
    obtain ⟨v, hb, hp, hm⟩ := plain_total Y E pk ds n tot g hg d hd hno c
      (fun i => vs (Fin.cast hk i)) (fun i => (Classical.choose_spec (hv (Fin.cast hk i))).2.2)
    exact ⟨v, .call (fun j => (Classical.choose_spec (hv j)).1) hd hk hb,
      .call (fun j => (Classical.choose_spec (hv j)).2.1) hd hk hp, hm⟩
  | field r k args ih =>
    intro G ⟨_, hw⟩ Γ τ ht hfs η hη hG
    cases ht with
    | field hargs =>
    have hv := fun j => ih j G (hw j) Γ _ (hargs j) (fun r m hu => hfs r m (Or.inr ⟨j, hu⟩)) η hη hG
    let ws := fun j => Classical.choose (hv j)
    obtain ⟨v, he, hp, hm⟩ := hfs r k (Or.inl ⟨rfl, rfl⟩) ws
      (fun j => (Classical.choose_spec (hv j)).2.2)
    exact ⟨v, eval_subst he _ (fun j => (Classical.choose_spec (hv j)).1),
      eval_subst hp _ (fun j => (Classical.choose_spec (hv j)).2.1), hm⟩
  | use g k gs args ihg ih =>
    intro G ⟨hg, ⟨d, hd, hk⟩, hgs, hw⟩ Γ τ ht hfs η hη hG
    cases ht with
    | use c hgt hargs =>
    have hv := fun j => ih j G (hw j) Γ _ (hargs j) (fun r m hu => hfs r m (Or.inr ⟨j, hu⟩)) η hη hG
    let vs := fun j => Classical.choose (hv j)
    have hf : Fields Y E pk ds g d c (fun r m => Tree.inst fs (gs r m)) :=
      fun r m _ η' hη' => ihg r m [] (hgs r m) _ _ (hgt r m)
        (fun r' m' hu' => hfs r' m' (Or.inl ⟨r, m, hu'⟩)) η' hη' (fun c hc => by cases hc)
    have ha : ∀ i : Fin d.params, Y.mem ((E g).dom c i.val) (vs (Fin.cast hk i)) :=
      fun i => (Classical.choose_spec (hv (Fin.cast hk i))).2.2
    obtain ⟨v, hb, hp, hm⟩ := tot g hg d hd c _ hf (fun i => vs (Fin.cast hk i)) ha
    obtain ⟨d', hd', hk', hr⟩ := R g d hd c _ hf
    have hp' : graph St pk ds d' _ (fun i => vs (Fin.cast hk (Fin.cast hk' i))) v :=
      (congrFun (hr ⟨fun i => vs (Fin.cast hk i), ha⟩) v).mpr hp
    exact ⟨v, .use (fun j => (Classical.choose_spec (hv j)).1) hd hk hb,
      .use (fun j => (Classical.choose_spec (hv j)).2.1) hd' (hk'.trans hk) hp', hm⟩
  | cond c a b ihc iha ihb =>
    intro G ⟨hc, ha, hb⟩ Γ τ ht hfs η hη hG
    cases ht with
    | cond tc ta tb =>
    obtain ⟨v, ev, pv, mv⟩ := ihc G hc Γ _ tc (fun r m hu => hfs r m (Or.inl hu)) η hη hG
    obtain ⟨bv, htv⟩ := Y.truth_some v mv
    have hG' : Holds St ds fs η ((c, bv) :: G) := by
      intro cb hcb
      rcases List.mem_cons.mp hcb with rfl | hcb
      · exact ⟨v, ev, htv⟩
      · exact hG cb hcb
    cases bv with
    | true =>
      obtain ⟨w, ew, pw, hm⟩ := iha _ ha Γ τ ta (fun r m hu => hfs r m (Or.inr (Or.inl hu))) η hη hG'
      exact ⟨w, .cond_t ev htv ew, .cond_t pv htv pw, hm⟩
    | false =>
      obtain ⟨w, ew, pw, hm⟩ := ihb _ hb Γ τ tb (fun r m hu => hfs r m (Or.inr (Or.inr hu))) η hη hG'
      exact ⟨w, .cond_f ev htv ew, .cond_f pv htv pw, hm⟩
  | loop f k gs m z cs ihg ihn ihz ihc =>
    intro G ⟨hf, ⟨d, hd, h2⟩, hgs, hn, hz, hc⟩ Γ τ ht hfs η hη hG
    cases ht with
    | loop c tg t0 t1 tr tn tz tc =>
    obtain ⟨b, eb, pb, mb⟩ := ihn G hn Γ _ tn (fun r k hu => hfs r k (Or.inr (Or.inl hu))) η hη hG
    obtain ⟨m₀, hm₀⟩ := Y.count_some b mb
    obtain ⟨v₀, ez, pz, mz⟩ := ihz G hz Γ _ tz (fun r k hu => hfs r k (Or.inr (Or.inr (Or.inl hu))))
      η hη hG
    have hw := fun j => ihc j G (hc j) Γ _ (tc j)
      (fun r k hu => hfs r k (Or.inr (Or.inr (Or.inr ⟨j, hu⟩)))) η hη hG
    let ws := fun j => Classical.choose (hw j)
    have hfl : Fields Y E pk ds f d c (fun r m => Tree.inst fs (gs r m)) :=
      fun r m _ η' hη' => ihg r m [] (hgs r m) _ _ (tg r m)
        (fun r' m' hu' => hfs r' m' (Or.inl ⟨r, m, hu'⟩)) η' hη' (fun c hc => by cases hc)
    have hb := tot f hf d hd c _ hfl
    have args_mem : ∀ i, i < m₀ → ∀ acc, Y.mem τ acc → ∀ j : Fin d.params,
        Y.mem ((E f).dom c j.val) (stepArgs acc (St.index i) ws (Fin.cast h2 j)) := by
      intro i hi acc hacc j
      simp only [stepArgs, Fin.val_cast]
      split
      · next h => rw [h, t0]; exact hacc
      · split
        · next h => rw [h, t1]; exact Y.index_mem b m₀ i mb hm₀ hi
        · have : Y.mem ((E f).dom c (j.val - 2 + 2)) (ws ⟨j.val - 2, by omega⟩) :=
            (Classical.choose_spec (hw ⟨j.val - 2, by omega⟩)).2.2
          have e : j.val - 2 + 2 = j.val := by omega
          rw [e] at this; exact this
    have next : ∀ i, ∀ acc : {v // Y.mem τ v}, ∃ w : {v // Y.mem τ v}, i < m₀ →
        Eval St own ds (fun j => stepArgs acc.1 (St.index i) ws (Fin.cast h2 j))
          (Tree.inst (fun r m => Tree.inst fs (gs r m)) d.body) w.1 ∧
        Eval St pk ds (fun j => stepArgs acc.1 (St.index i) ws (Fin.cast h2 j))
          (Tree.inst (fun r m => Tree.inst fs (gs r m)) d.body) w.1 := by
      intro i acc
      by_cases hi : i < m₀
      · obtain ⟨w, ew, pw, mw⟩ := hb _ (args_mem i hi acc.1 acc.2)
        exact ⟨⟨w, tr ▸ mw⟩, fun _ => ⟨ew, pw⟩⟩
      · exact ⟨acc, fun h => absurd h hi⟩
    let vs : Nat → {v // Y.mem τ v} :=
      fun i => Nat.rec ⟨v₀, mz⟩ (fun i acc => Classical.choose (next i acc)) i
    exact ⟨(vs (m₀)).1,
      .loop (vs := fun i => (vs i).1) eb hm₀ ez (fun j => (Classical.choose_spec (hw j)).1) hd h2 rfl
        (fun i hi => (Classical.choose_spec (next i (vs i)) hi).1),
      .loop (vs := fun i => (vs i).1) pb hm₀ pz (fun j => (Classical.choose_spec (hw j)).2.1) hd h2 rfl
        (fun i hi => (Classical.choose_spec (next i (vs i)) hi).2),
      (vs (m₀)).2⟩

/-- **Corollary Defined**, with templates and types: in a well-typed program
whose definitions use only earlier ones, where every form with a guard occurs
only where its guard holds, every definition has a value of its type at all
arguments of its types, a template at every choice its constraint allows, and
the overloads that the compiler chooses do not change it. -/
theorem defined (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (D : Guards S) (L : Domains Y D)
    (pk : Pick S) (ds : List (Defn S)) (R : Restricts Y E pk ds) (W : WF D ds) (H : WT Y E ds) :
    ∀ g, Total Y E pk ds g := by
  intro g
  refine Nat.strongRecOn g ?_
  intro g ih d hd c fs hfs η hη
  exact tree_total Y E D L pk ds R g true (fun f hf => ih f hf) _ fs d.body [] (W g d hd) _ _ (H g d hd c)
    hfs η hη (fun c hc => by cases hc)

/-- **The image of a typed test is well typed.**  The one statement on the
side of System F that no citation supplies: every other term that the proof of
`adequacy` meets is well typed by `Templates.Typing`, from this one.  It is the
paper's conjecture on archetypes, read on closed trees, and is to be proved for
a concrete System F from `WT` and the structural clauses.  Here it is a
hypothesis. -/
structure ImageOK (T : Tgt S St) (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) : Prop where
  closed : ∀ (N : Names Y.Ty) (t : Tree S 0) (τ : Y.Ty), HasTy Y E N Fin.elim0 t τ →
    T.ok (image T .own Fin.elim0 t)

/-- **Theorem Adequacy**, whole, with templates, types and overloads: a test of
a well-typed program whose definitions use only earlier ones has exactly one
value under the standard, a value of its type, and its meaning, which reads the
template where the compiler calls an overload, is the image of that value. -/
theorem adequacy_test (T : Tgt S St) (pk : Pick S) (ds : List (Defn S)) (F : NormalForms T ds)
    (A : Adequate T) (Y : TypeSystem St) (E : Nat → Scheme Y.Ty) (D : Guards S) (L : Domains Y D)
    (R : Restricts Y E pk ds) (W : WF D ds) (H : WT Y E ds) (I : ImageOK T Y E) (t : Tree S 0)
    (ht : t.WF D ds ds.length false []) (N : Names Y.Ty) (τ : Y.Ty) (hτ : HasTy Y E N Fin.elim0 t τ) :
    ∃ v, Eval St pk ds Fin.elim0 t v ∧ (∀ w, Eval St pk ds Fin.elim0 t w → w = v) ∧ Y.mem τ v ∧
      T.nf (image T .own Fin.elim0 t) = T.img v := by
  have hno := noUse_of_WF D ds ds.length t [] ht
  obtain ⟨v, e, e', hm⟩ := tree_total Y E D L pk ds R ds.length false
    (fun g _ => defined Y E D L pk ds R W H g) N noFields t [] ht _ _ hτ
    (fun r m hu => absurd hu (hno r m)) Fin.elim0 (fun i => i.elim0) (fun c hc => by cases hc)
  rw [inst_of_noUse noFields t hno] at e e'
  exact ⟨v, e', fun w h => (deterministic e' h).symm, hm,
    (adequacy T ds F A.agrees e (I.closed N t τ hτ)).2.1⟩

/-! ## One type -/

/-- Every value has a truth and counts something, as where all are numbers. -/
class OneKind (St : Std S) : Prop where
  truth : ∀ v, ∃ b, St.truth v = some b
  count : ∀ v, ∃ m, St.count v = some m

variable [OneKind St]

/-- The system with one type, of all values, where they are of one kind. -/
def oneType (St : Std S) [OneKind St] : TypeSystem St where
  Ty := Unit
  mem := fun _ _ => True
  form := fun _ _ _ => True
  truth := ()
  count := ()
  truth_some := fun v _ => OneKind.truth v
  count_some := fun v _ => OneKind.count v
  index_mem := fun _ _ _ _ _ _ => trivial

/-- The scheme with one choice and that type. -/
def oneScheme : Scheme Unit where
  Choice := Unit
  dom := fun _ _ => ()
  cod := fun _ => ()
  names := fun _ => ⟨fun _ _ _ => (), fun _ _ => ()⟩

/-- Every tree is well typed there: where values are of one kind, types ask
nothing. -/
theorem oneType_all (E : Nat → Scheme (oneType St).Ty) (hE : ∀ f, Nonempty (E f).Choice)
    {p : Nat} (t : Tree S p) :
    ∀ (Γ : Fin p → (oneType St).Ty) (N : Names (oneType St).Ty), HasTy (oneType St) E N Γ t () := by
  induction t with
  | param i => intro Γ N; exact .param i
  | form φ args ih => intro Γ N; exact .form (as := fun _ => ()) trivial (fun j => ih j Γ N)
  | call f k args ih => intro Γ N; exact .call (Classical.choice (hE f)) (fun j => ih j Γ N)
  | field r k args ih => intro Γ N; exact .field (fun j => ih j Γ N)
  | use f k gs args ihg ih =>
    intro Γ N; exact .use (Classical.choice (hE f)) (fun r m => ihg r m _ N) (fun j => ih j Γ N)
  | cond c a b ihc iha ihb => intro Γ N; exact .cond (ihc Γ N) (iha Γ N) (ihb Γ N)
  | loop f k gs n z cs ihg ihn ihz ihc =>
    intro Γ N
    exact .loop (Classical.choice (hE f)) (fun r m => ihg r m _ N) rfl rfl rfl (ihn Γ N) (ihz Γ N)
      (fun j => ihc j Γ N)

/-- `adequacy_test` where every form has a value at all values its guards
admit. -/
theorem adequacy_test_one (T : Tgt S St) (ds : List (Defn S)) (F : NormalForms T ds)
    (A : Adequate T) (D : Guards S) (L : Domains (oneType St) D) (W : WF D ds)
    (I : ImageOK T (oneType St) (fun _ => oneScheme)) (t : Tree S 0)
    (ht : t.WF D ds ds.length false []) :
    ∃ v, Eval St own ds Fin.elim0 t v ∧ (∀ w, Eval St own ds Fin.elim0 t w → w = v) ∧
      T.nf (image T .own Fin.elim0 t) = T.img v := by
  have all := @oneType_all S St _ (fun _ => oneScheme) (fun _ => ⟨()⟩)
  obtain ⟨v, e, hu, _, hv⟩ := adequacy_test T own ds F A (oneType St) (fun _ => oneScheme) D L
    (restricts_own _ _ ds) W
    (fun _ d _ c => all d.body _ _) I t ht (oneScheme.names ()) () (all t _ _)
  exact ⟨v, e, hu, hv⟩

end Jlt.Types
