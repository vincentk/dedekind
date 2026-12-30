import Jlt.Subst

/-!
# The primitives as terms of pure System F

The target `Tm` is System F with primitives: the constants of the atoms,
their operators with δ-rules, tuples, the conditional and `iter`.  The
paper says, on paper (Figure `fig:fiter`; Lemma `lem:bits`, "Clauses on
bits", and the paragraph "The count" of `a-clauses.tex`), that these
primitives are definable in pure System F by Girard's encodings (Girard,
Lafont, Taylor, *Proofs and Types*, 1989, Chapter 11).  This module checks
that claim for evaluation by substitution (`EvS`, `Jlt.Subst`), in three
steps.

* **The lemma on bits** (`evS_tab`, `evS_tab2`, `evS_tabG`): every function
  on sequences of `w` bits is a pure closed term, built by induction on `w`
  as the paper's proof builds it, mapping the encoding of each sequence to
  the encoding of its value.  The encoding of bits is injective
  (`encBits_inj`).  For a signature coded in bits (`BitCoded`, a hypothesis:
  an injective coding of the values in one width), every δ-function is such a
  table (`BitCoded.evS_unTm`, `evS_binTm`, `evS_pbinTm` where the partial
  operator has a value, `evS_castTm`); the listings' signature `S4` is coded
  in 67 bits (`s4Coded`, `s4_operators_pure`).
* **The count** (`BitCoded.evS_loop`): Church numerals, `nat` and `inc` as
  tables, and the paper's loop term, which computes what `iter` computes.
* **Everything pure** (`BitCoded.pur`, `pur_pure`, `pur_sim`,
  `program_tests_pure`): a translation of every term to a pure one that
  evaluates, by substitution, to an image of the value of the term; so the
  pure image of each test of an admitted program whose tests hold evaluates
  to the encoding of `true`, and reduces by β-steps alone (`BRed`) to
  Girard's `T` once tested by `isTt`.

How the terms differ from Girard's: they are untyped, types erased (`Λ` and
its application carry no type; no typing in System F is proved here); a `λ`
binds several variables at once and is applied to as many arguments; the
conditional delays its branches (`cond`), since evaluation is call by value;
pairs are built by `pairC` so that components are evaluated first; a
sequence of bits, and a tuple, ends in `1` (Girard's `ΠX. X→X`) rather than
in its last component.  Pure terms are those of `Pure`: variables, `λ`,
application, `Λ` and its application. -/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## Pure terms -/

/-- A pure term: variables, `λ`, application, `Λ` and its application only;
no constant, tuple, projection, conditional, operator or loop. -/
inductive Pure : Tm S → Prop
  | var {a : TVar} : Pure (.var a)
  | lam {xs : List TVar} {b : Tm S} : Pure b → Pure (.lam xs b)
  | app {f : Tm S} {as : List (Tm S)} : Pure f → (∀ t ∈ as, Pure t) → Pure (.app f as)
  | tlam {b : Tm S} : Pure b → Pure (.tlam b)
  | tapp {t : Tm S} : Pure t → Pure (.tapp t)

/-! ## Tools: scope, values, evaluation in context -/

theorem forall_mem_one {α : Type} {p : α → Prop} {a : α} (h : p a) : ∀ x ∈ [a], p x := by
  intro x hx; simp only [List.mem_cons, List.not_mem_nil, or_false] at hx; subst hx; exact h

theorem forall_mem_two {α : Type} {p : α → Prop} {a b : α} (ha : p a) (hb : p b) :
    ∀ x ∈ [a, b], p x := by
  intro x hx; simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
  rcases hx with rfl | rfl <;> assumption

theorem forall_mem_three {α : Type} {p : α → Prop} {a b c : α} (ha : p a) (hb : p b) (hc : p c) :
    ∀ x ∈ [a, b, c], p x := by
  intro x hx; simp only [List.mem_cons, List.not_mem_nil, or_false] at hx
  rcases hx with rfl | rfl | rfl <;> assumption

/-- `t` has no free variable outside `xs`. -/
def Sc (xs : List TVar) (t : Tm S) : Prop := ∀ a, Free a t → a ∈ xs

theorem Sc.closed {t : Tm S} (h : Sc [] t) : Closed t := fun a ha => by simpa using h a ha

theorem Closed.sc {t : Tm S} (h : Closed t) (xs : List TVar) : Sc xs t := fun a ha => absurd ha (h a)

theorem sc_var {xs : List TVar} {a : TVar} (h : a ∈ xs) : Sc xs (.var a : Tm S) := fun b hb => by
  cases hb; exact h

theorem sc_lam {xs ys : List TVar} {b : Tm S} (h : Sc (ys ++ xs) b) : Sc xs (.lam ys b) := by
  intro a ha
  cases ha with
  | lam hn hb =>
    rcases List.mem_append.1 (h a hb) with h1 | h1
    · exact absurd h1 hn
    · exact h1

theorem sc_app {xs : List TVar} {f : Tm S} {as : List (Tm S)} (hf : Sc xs f)
    (ha : ∀ t ∈ as, Sc xs t) : Sc xs (.app f as) := by
  intro a h
  cases h with
  | app_f h => exact hf a h
  | app_a ht h => exact ha _ ht a h

theorem sc_tlam {xs : List TVar} {b : Tm S} (h : Sc xs b) : Sc xs (.tlam b) := by
  intro a ha; cases ha with | tlam ha => exact h a ha

theorem sc_tapp {xs : List TVar} {t : Tm S} (h : Sc xs t) : Sc xs (.tapp t) := by
  intro a ha; cases ha with | tapp ha => exact h a ha

theorem evSL_of_forall : ∀ {us : List (Tm S)}, (∀ u ∈ us, EvS u u) → EvSL us us
  | [], _ => .nil
  | _ :: _, h => .cons (h _ (List.mem_cons_self ..)) (evSL_of_forall fun u hu => h u (List.mem_cons_of_mem _ hu))

/-- A value is its own value. -/
theorem TmVal.evS {v : Tm S} (h : TmVal v) : EvS v v := by
  induction h with
  | const => exact .const
  | lam => exact .lam
  | tlam => exact .tlam
  | tuple _ ih => exact .tuple (evSL_of_forall ih)

theorem EvS.self {t u : Tm S} (h : EvS t u) : EvS u u := (EvS.reds h).2.evS

theorem EvSL.self {ts us : List (Tm S)} (h : EvSL ts us) : EvSL us us :=
  evSL_of_forall fun u hu => ((EvSL.reds h).2 u hu).evS

theorem EvS.val_eq {v u : Tm S} (hv : TmVal v) (h : EvS v u) : u = v := EvS.det h hv.evS

/-- **Arguments in context**: an application may have its arguments
evaluated first. -/
theorem EvS.app_args {f w : Tm S} {ts vs : List (Tm S)} (ha : EvSL ts vs)
    (h : EvS (.app f vs) w) : EvS (.app f ts) w := by
  cases h with
  | app hf hvs hl hb =>
    have e := EvSL.det hvs ha.self
    subst e
    exact .app hf ha hl hb

/-- **The function in context**: an application may have its function
evaluated first. -/
theorem EvS.app_fun {f F w : Tm S} {as : List (Tm S)} (hF : EvS f F)
    (h : EvS (.app F as) w) : EvS (.app f as) w := by
  cases h with
  | app hf hvs hl hb =>
    have e := EvS.det hf hF.self
    subst e
    exact .app hF hvs hl hb

theorem look_nil : look ([] : List (TVar × Tm S)) = fun _ => none := rfl

theorem hide_nil (σ : Sub S) : hide [] σ = σ := by funext a; simp [hide]

theorem subst_look_nil (t : Tm S) : subst (look []) t = t := by rw [look_nil, subst_none]

/-- β at values. -/
theorem EvS.beta {xs : List TVar} {b w : Tm S} {vs : List (Tm S)} (hv : ∀ v ∈ vs, TmVal v)
    (hl : xs.length = vs.length) (h : EvS (subst (look (xs.zip vs)) b) w) :
    EvS (.app (.lam xs b) vs) w :=
  .app .lam (evSL_of_forall fun v hv' => (hv v hv').evS) hl h

/-! ## The variables of the encodings -/

abbrev vx : TVar := .loc "x"
abbrev vy : TVar := .loc "y"
abbrev vp : TVar := .loc "p"
abbrev vq : TVar := .loc "q"
abbrev vn : TVar := .loc "n"
abbrev va : TVar := .loc "a"
abbrev vf : TVar := .loc "f"

/-! ## Booleans, pairs, the conditional (Stage 1 a)

Girard, Lafont, Taylor, *Proofs and Types* (1989): Section 11.3.1, the
booleans `Bool := ΠX. X→X→X`, `T := ΛX.λx^X.λy^X. x`, `F := ΛX.λx^X.λy^X. y`,
and `D u v t := t U u v`; Section 11.3.2, the product
`U × V := ΠX. (U→V→X)→X`, `⟨u, v⟩ := ΛX.λx^{U→V→X}. x u v`,
`π¹ t := t U (λx^U.λy^V. x)`, `π² t := t V (λx^U.λy^V. y)`.

Here the types are erased (`Λ` and its application carry none), and a `λ`
binds its two variables at once (`λ[x, y]`, applied to two arguments at
once) where Girard curries.  The pair's selector is applied to both
components at once.  -/

/-- `T = ΛX. λx y. x`. -/
def tTrue : Tm S := .tlam (.lam [vx, vy] (.var vx))
/-- `F = ΛX. λx y. y`. -/
def tFalse : Tm S := .tlam (.lam [vx, vy] (.var vy))
/-- The boolean of a truth value. -/
def encB (b : Bool) : Tm S := if b then tTrue else tFalse
/-- `1 = ΛX. λx. x`, the empty sequence (Girard's `1 := ΠX. X→X`,
Section 11.3.2 end). -/
def tUnit : Tm S := .tlam (.lam [vx] (.var vx))
/-- The pair of two values, `⟨t, u⟩ = ΛX. λp. p t u`. -/
def pairV (t u : Tm S) : Tm S := .tlam (.lam [vp] (.app (.var vp) [t, u]))
/-- The pair constructor under call by value: `λ[x, y]. ⟨x, y⟩`, so that
the components are evaluated before the pair is formed. -/
def pairC : Tm S := .lam [vx, vy] (pairV (.var vx) (.var vy))
/-- The selectors `λx y. x` and `λx y. y`. -/
def selL : Tm S := .lam [vx, vy] (.var vx)
def selR : Tm S := .lam [vx, vy] (.var vy)
/-- `π¹ = λq. q [] (λx y. x)` and `π² = λq. q [] (λx y. y)`. -/
def fstC : Tm S := .lam [vq] (.app (.tapp (.var vq)) [selL])
def sndC : Tm S := .lam [vq] (.app (.tapp (.var vq)) [selR])
def fstT (t : Tm S) : Tm S := .app fstC [t]
def sndT (t : Tm S) : Tm S := .app sndC [t]

/-- **The conditional under call by value**: `(b [] (λ[]. t) (λ[]. u)) []`.
Girard's `D u v t = t U u v` applies the boolean to both branches; under call
by value both would be evaluated, and one of them may have no value where the
test guards it (a division by a divisor tested against zero).  So each branch
is delayed under a `λ` of no variable (a thunk), and the chosen one is applied
to no argument. -/
def cond (b t u : Tm S) : Tm S := .app (.app (.tapp b) [.lam [] t, .lam [] u]) []

/-- The sequence of bits `b₀ b₁ … b_{w-1}`, lowest first, as nested pairs
`⟨b₀, ⟨b₁, … ⟨b_{w-1}, 1⟩⟩⟩`: Girard's `Bool × (Bool × (… × 1))`.  The paper's
`Bits^w` ends in `Bool`, not `1`; the trailing `1` makes every width,
`0` included, one shape. -/
def encBits : List Bool → Tm S
  | [] => tUnit
  | b :: bs => pairV (encB b) (encBits bs)

/-! ### Closed, pure, values -/

theorem tTrue_closed : Closed (tTrue : Tm S) :=
  Sc.closed (sc_tlam (sc_lam (sc_var (by simp))))
theorem tFalse_closed : Closed (tFalse : Tm S) :=
  Sc.closed (sc_tlam (sc_lam (sc_var (by simp))))
theorem tUnit_closed : Closed (tUnit : Tm S) :=
  Sc.closed (sc_tlam (sc_lam (sc_var (by simp))))
theorem encB_closed (b : Bool) : Closed (encB b : Tm S) := by
  cases b
  · exact tFalse_closed
  · exact tTrue_closed

theorem pairV_sc {xs : List TVar} {t u : Tm S} (ht : Sc xs t) (hu : Sc xs u) :
    Sc xs (pairV t u) := by
  refine sc_tlam (sc_lam (sc_app (sc_var (by simp)) (forall_mem_two ?_ ?_)))
  · intro a ha; exact List.mem_append_right _ (ht a ha)
  · intro a ha; exact List.mem_append_right _ (hu a ha)

theorem pairV_closed {t u : Tm S} (ht : Closed t) (hu : Closed u) : Closed (pairV t u) :=
  Sc.closed (pairV_sc (ht.sc _) (hu.sc _))

theorem pairC_closed : Closed (pairC : Tm S) :=
  Sc.closed (sc_lam (pairV_sc (sc_var (by simp)) (sc_var (by simp))))
theorem selL_closed : Closed (selL : Tm S) := Sc.closed (sc_lam (sc_var (by simp)))
theorem selR_closed : Closed (selR : Tm S) := Sc.closed (sc_lam (sc_var (by simp)))
theorem fstC_closed : Closed (fstC : Tm S) :=
  Sc.closed (sc_lam (sc_app (sc_tapp (sc_var (by simp))) (forall_mem_one (selL_closed.sc _))))
theorem sndC_closed : Closed (sndC : Tm S) :=
  Sc.closed (sc_lam (sc_app (sc_tapp (sc_var (by simp))) (forall_mem_one (selR_closed.sc _))))

theorem encBits_closed : ∀ bs : List Bool, Closed (encBits bs : Tm S)
  | [] => tUnit_closed
  | b :: bs => pairV_closed (encB_closed b) (encBits_closed bs)

@[simp] theorem subst_tTrue (σ : Sub S) : subst σ tTrue = tTrue := subst_closed tTrue_closed σ
@[simp] theorem subst_tFalse (σ : Sub S) : subst σ tFalse = tFalse := subst_closed tFalse_closed σ
@[simp] theorem subst_tUnit (σ : Sub S) : subst σ tUnit = tUnit := subst_closed tUnit_closed σ
@[simp] theorem subst_pairC (σ : Sub S) : subst σ pairC = pairC := subst_closed pairC_closed σ
@[simp] theorem subst_fstC (σ : Sub S) : subst σ fstC = fstC := subst_closed fstC_closed σ
@[simp] theorem subst_sndC (σ : Sub S) : subst σ sndC = sndC := subst_closed sndC_closed σ
@[simp] theorem subst_selL (σ : Sub S) : subst σ selL = selL := subst_closed selL_closed σ
@[simp] theorem subst_selR (σ : Sub S) : subst σ selR = selR := subst_closed selR_closed σ
@[simp] theorem subst_encBits (σ : Sub S) (bs : List Bool) : subst σ (encBits bs) = encBits bs :=
  subst_closed (encBits_closed bs) σ

theorem subst_fstT (σ : Sub S) (t : Tm S) : subst σ (fstT t) = fstT (subst σ t) := by
  simp [fstT, subst, substL]
theorem subst_sndT (σ : Sub S) (t : Tm S) : subst σ (sndT t) = sndT (subst σ t) := by
  simp [sndT, subst, substL]
theorem subst_cond (σ : Sub S) (b t u : Tm S) :
    subst σ (cond b t u) = cond (subst σ b) (subst σ t) (subst σ u) := by
  simp [cond, subst, substL, hide_nil]

theorem tTrue_pure : Pure (tTrue : Tm S) := .tlam (.lam .var)
theorem tFalse_pure : Pure (tFalse : Tm S) := .tlam (.lam .var)
theorem tUnit_pure : Pure (tUnit : Tm S) := .tlam (.lam .var)
theorem encB_pure (b : Bool) : Pure (encB b : Tm S) := by
  cases b
  · exact tFalse_pure
  · exact tTrue_pure
theorem pairV_pure {t u : Tm S} (ht : Pure t) (hu : Pure u) : Pure (pairV t u) :=
  .tlam (.lam (.app .var (forall_mem_two ht hu)))
theorem pairC_pure : Pure (pairC : Tm S) := .lam (pairV_pure .var .var)
theorem fstC_pure : Pure (fstC : Tm S) := .lam (.app (.tapp .var) (forall_mem_one (.lam .var)))
theorem sndC_pure : Pure (sndC : Tm S) := .lam (.app (.tapp .var) (forall_mem_one (.lam .var)))
theorem fstT_pure {t : Tm S} (h : Pure t) : Pure (fstT t) := .app fstC_pure (forall_mem_one h)
theorem sndT_pure {t : Tm S} (h : Pure t) : Pure (sndT t) := .app sndC_pure (forall_mem_one h)
theorem cond_pure {b t u : Tm S} (hb : Pure b) (ht : Pure t) (hu : Pure u) : Pure (cond b t u) :=
  .app (.app (.tapp hb) (forall_mem_two (.lam ht) (.lam hu))) (fun _ h => by cases h)
theorem encBits_pure : ∀ bs : List Bool, Pure (encBits bs : Tm S)
  | [] => tUnit_pure
  | b :: bs => pairV_pure (encB_pure b) (encBits_pure bs)

theorem encB_val (b : Bool) : TmVal (encB b : Tm S) := by cases b <;> exact .tlam
theorem pairV_val (t u : Tm S) : TmVal (pairV t u) := .tlam
theorem encBits_val : ∀ bs : List Bool, TmVal (encBits bs : Tm S)
  | [] => .tlam
  | _ :: _ => .tlam

/-! ### Evaluation of the encodings -/

theorem evS_pairC {t u : Tm S} (ht : TmVal t) (hu : TmVal u) :
    EvS (.app pairC [t, u]) (pairV t u) := by
  refine EvS.beta (forall_mem_two ht hu) rfl ?_
  simp [pairV, subst, substL, look, hide]
  exact .tlam

theorem evS_fst {t u : Tm S} (ht : TmVal t) (hu : TmVal u) (hct : Closed t) (hcu : Closed u) :
    EvS (fstT (pairV t u)) t := by
  refine EvS.beta (forall_mem_one (pairV_val t u)) rfl ?_
  simp [subst, substL, look]
  refine .app (.tapp .tlam .lam) (evSL_of_forall (forall_mem_one .lam)) rfl ?_
  simp [subst, substL, look, subst_closed hct, subst_closed hcu]
  refine EvS.beta (forall_mem_two ht hu) rfl ?_
  simp [subst, look]
  exact ht.evS

theorem evS_snd {t u : Tm S} (ht : TmVal t) (hu : TmVal u) (hct : Closed t) (hcu : Closed u) :
    EvS (sndT (pairV t u)) u := by
  refine EvS.beta (forall_mem_one (pairV_val t u)) rfl ?_
  simp [subst, substL, look]
  refine .app (.tapp .tlam .lam) (evSL_of_forall (forall_mem_one .lam)) rfl ?_
  simp [subst, substL, look, subst_closed hct, subst_closed hcu]
  refine EvS.beta (forall_mem_two ht hu) rfl ?_
  simp [subst, look]
  exact hu.evS

/-- The conditional at `true` has the value of its first branch. -/
theorem evS_cond_true {b t u w : Tm S} (hb : EvS b tTrue) (ht : EvS t w) :
    EvS (cond b t u) w := by
  refine EvS.app (xs := []) (b := t) (.app (.tapp hb .lam) (evSL_of_forall (forall_mem_two .lam .lam)) rfl ?_) .nil rfl ?_
  · simp [subst, look]; exact .lam
  · simpa [subst_look_nil] using ht

/-- The conditional at `false` has the value of its second branch. -/
theorem evS_cond_false {b t u w : Tm S} (hb : EvS b tFalse) (hu : EvS u w) :
    EvS (cond b t u) w := by
  refine EvS.app (xs := []) (b := u) (.app (.tapp hb .lam) (evSL_of_forall (forall_mem_two .lam .lam)) rfl ?_) .nil rfl ?_
  · simp [subst, look]; exact .lam
  · simpa [subst_look_nil] using hu

theorem cond_sc {xs : List TVar} {b t u : Tm S} (hb : Sc xs b) (ht : Sc xs t) (hu : Sc xs u) :
    Sc xs (cond b t u) :=
  sc_app (sc_app (sc_tapp hb) (forall_mem_two (sc_lam (by simpa using ht))
    (sc_lam (by simpa using hu)))) (fun _ h => by cases h)

theorem fstT_sc {xs : List TVar} {t : Tm S} (h : Sc xs t) : Sc xs (fstT t) :=
  sc_app (fstC_closed.sc _) (forall_mem_one h)
theorem sndT_sc {xs : List TVar} {t : Tm S} (h : Sc xs t) : Sc xs (sndT t) :=
  sc_app (sndC_closed.sc _) (forall_mem_one h)

/-! ## The table of a function on bit sequences (Stage 1 b)

The paper's proof of Lemma `lem:bits`: "every such function is a closed term
of System F, by induction on the number of bits.  At one bit it is
`λb. if b u v` with `u` and `v` its two values, … and at `w + 1` bits it tests
the first bit and applies one of two functions of the remaining `w`."  Here
the induction starts at `0` bits, where the function is a constant, so that
one bit is the case `w + 1 = 1`.

`tabG w L` is the table of `L`, a closed value for each sequence of `w` bits
(the leaves); `L` may give values of any kind: bit sequences (`tab`),
booleans, numerals, or tables again (`tab2`, a function of two sequences as a
function of the first whose values are functions of the second).  The term
has `2^w` leaves: an existence proof, nothing is computed at a concrete
width. -/

/-- The table of `L` over `w` bits. -/
def tabG : Nat → (List Bool → Tm S) → Tm S
  | 0, L => .lam [vx] (L [])
  | w + 1, L => .lam [vx] (cond (fstT (.var vx))
      (.app (tabG w fun bs => L (true :: bs)) [sndT (.var vx)])
      (.app (tabG w fun bs => L (false :: bs)) [sndT (.var vx)]))

/-- Leaves that are closed values. -/
def Leaves (L : List Bool → Tm S) : Prop := ∀ bs, Closed (L bs) ∧ TmVal (L bs)

theorem Leaves.cons {L : List Bool → Tm S} (h : Leaves L) (b : Bool) :
    Leaves fun bs => L (b :: bs) := fun bs => h (b :: bs)

theorem tabG_closed : ∀ (w : Nat) {L : List Bool → Tm S}, Leaves L → Closed (tabG w L)
  | 0, _, h => Sc.closed (sc_lam ((h []).1.sc _))
  | w + 1, _, h => by
    refine Sc.closed (sc_lam (cond_sc (fstT_sc (sc_var (by simp))) ?_ ?_))
    · exact sc_app ((tabG_closed w (h.cons true)).sc _) (forall_mem_one (sndT_sc (sc_var (by simp))))
    · exact sc_app ((tabG_closed w (h.cons false)).sc _) (forall_mem_one (sndT_sc (sc_var (by simp))))

theorem tabG_val : ∀ (w : Nat) (L : List Bool → Tm S), TmVal (tabG w L)
  | 0, _ => .lam
  | _ + 1, _ => .lam

/-- Pure leaves give a pure table. -/
theorem tabG_pure : ∀ (w : Nat) {L : List Bool → Tm S}, (∀ bs, Pure (L bs)) → Pure (tabG w L)
  | 0, _, h => .lam (h [])
  | w + 1, _, h => .lam (cond_pure (fstT_pure .var)
      (.app (tabG_pure w fun bs => h (true :: bs)) (forall_mem_one (sndT_pure .var)))
      (.app (tabG_pure w fun bs => h (false :: bs)) (forall_mem_one (sndT_pure .var))))

theorem subst_tabG {w : Nat} {L : List Bool → Tm S} (h : Leaves L) (σ : Sub S) :
    subst σ (tabG w L) = tabG w L := subst_closed (tabG_closed w h) σ

theorem evS_encB_true : EvS (encB true : Tm S) tTrue := .tlam
theorem evS_encB_false : EvS (encB false : Tm S) tFalse := .tlam

/-- **The table computes its function**: at every sequence of `w` bits the
table applied to the sequence's encoding has the leaf of that sequence as its
value. -/
theorem evS_tabG : ∀ (w : Nat) {L : List Bool → Tm S}, Leaves L → ∀ bs : List Bool,
    bs.length = w → EvS (.app (tabG w L) [encBits bs]) (L bs)
  | 0, L, h, [], _ => by
    refine EvS.beta (forall_mem_one (encBits_val [])) rfl ?_
    rw [subst_closed (h []).1]
    exact (h []).2.evS
  | w + 1, L, h, b :: bs, hl => by
    have hl' : bs.length = w := by simpa using hl
    refine EvS.beta (forall_mem_one (encBits_val _)) rfl ?_
    simp only [subst_cond, subst_fstT, subst_sndT, subst, substL, subst_tabG (h.cons true),
      subst_tabG (h.cons false), List.zip_cons_cons, List.zip_nil_right, look, List.lookup,
      beq_self_eq_true, Option.getD_some]
    have hsnd : EvS (sndT (encBits (b :: bs))) (encBits bs : Tm S) :=
      evS_snd (encB_val b) (encBits_val bs) (encB_closed b) (encBits_closed bs)
    have hfst : EvS (fstT (encBits (b :: bs))) (encB b : Tm S) :=
      evS_fst (encB_val b) (encBits_val bs) (encB_closed b) (encBits_closed bs)
    cases b
    · refine evS_cond_false hfst ?_
      exact EvS.app_args (.cons hsnd .nil) (evS_tabG w (h.cons false) bs hl')
    · refine evS_cond_true hfst ?_
      exact EvS.app_args (.cons hsnd .nil) (evS_tabG w (h.cons true) bs hl')

/-- The table of a function from sequences of `w` bits to sequences of bits. -/
def tab (w : Nat) (f : List Bool → List Bool) : Tm S := tabG w fun bs => encBits (f bs)

theorem encBits_leaves (f : List Bool → List Bool) : Leaves fun bs => (encBits (f bs) : Tm S) :=
  fun _ => ⟨encBits_closed _, encBits_val _⟩

/-- **Lemma `lem:bits`, one argument**: for every function `f` on bit
sequences, the pure closed term `tab w f` maps the encoding of each sequence
`bs` of `w` bits to the encoding of `f bs`. -/
theorem evS_tab (w : Nat) (f : List Bool → List Bool) (bs : List Bool) (hl : bs.length = w) :
    EvS (.app (tab w f) [encBits bs]) (encBits (f bs) : Tm S) :=
  evS_tabG w (encBits_leaves f) bs hl

theorem tab_closed (w : Nat) (f : List Bool → List Bool) : Closed (tab w f : Tm S) :=
  tabG_closed w (encBits_leaves f)

theorem tab_pure (w : Nat) (f : List Bool → List Bool) : Pure (tab w f : Tm S) :=
  tabG_pure w fun _ => encBits_pure _

/-- A function into `Bool`. -/
def tabB (w : Nat) (g : List Bool → Bool) : Tm S := tabG w fun bs => encB (g bs)

theorem encB_leaves (g : List Bool → Bool) : Leaves fun bs => (encB (g bs) : Tm S) :=
  fun _ => ⟨encB_closed _, encB_val _⟩

theorem evS_tabB (w : Nat) (g : List Bool → Bool) (bs : List Bool) (hl : bs.length = w) :
    EvS (.app (tabB w g) [encBits bs]) (encB (g bs) : Tm S) :=
  evS_tabG w (encB_leaves g) bs hl

/-- A function of two sequences: the table of the first whose leaves are
tables of the second. -/
def tab2G (w w' : Nat) (L : List Bool → List Bool → Tm S) : Tm S :=
  .lam [vx, vy] (.app (.app (tabG w fun bs => tabG w' (L bs)) [.var vx]) [.var vy])

theorem tab2_leaves {w' : Nat} {L : List Bool → List Bool → Tm S} (h : ∀ bs, Leaves (L bs)) :
    Leaves fun bs => tabG w' (L bs) :=
  fun bs => ⟨tabG_closed w' (h bs), tabG_val w' _⟩

theorem tab2G_closed (w w' : Nat) {L : List Bool → List Bool → Tm S} (h : ∀ bs, Leaves (L bs)) :
    Closed (tab2G w w' L) :=
  Sc.closed (sc_lam (sc_app (sc_app ((tabG_closed w (tab2_leaves h)).sc _)
    (forall_mem_one (sc_var (by simp)))) (forall_mem_one (sc_var (by simp)))))

theorem tab2G_pure (w w' : Nat) {L : List Bool → List Bool → Tm S} (h : ∀ bs cs, Pure (L bs cs)) :
    Pure (tab2G w w' L) :=
  .lam (.app (.app (tabG_pure w fun bs => tabG_pure w' (h bs)) (forall_mem_one .var))
    (forall_mem_one .var))

theorem evS_tab2G (w w' : Nat) {L : List Bool → List Bool → Tm S} (h : ∀ bs, Leaves (L bs))
    (bs cs : List Bool) (hb : bs.length = w) (hc : cs.length = w') :
    EvS (.app (tab2G w w' L) [encBits bs, encBits cs]) (L bs cs) := by
  refine EvS.beta (forall_mem_two (encBits_val _) (encBits_val _)) rfl ?_
  simp only [subst, substL, subst_tabG (tab2_leaves h), List.zip_cons_cons,
    List.zip_nil_right, look, List.lookup, beq_self_eq_true, Option.getD_some]
  have e : (vy == vx) = false := by decide
  simp only [e]
  exact EvS.app_fun (evS_tabG w (tab2_leaves h) bs hb) (evS_tabG w' (h bs) cs hc)

/-- **Lemma `lem:bits`, two arguments.** -/
def tab2 (w w' : Nat) (f : List Bool → List Bool → List Bool) : Tm S :=
  tab2G w w' fun bs cs => encBits (f bs cs)

theorem evS_tab2 (w w' : Nat) (f : List Bool → List Bool → List Bool) (bs cs : List Bool)
    (hb : bs.length = w) (hc : cs.length = w') :
    EvS (.app (tab2 w w' f) [encBits bs, encBits cs]) (encBits (f bs cs) : Tm S) :=
  evS_tab2G w w' (fun bs => encBits_leaves (f bs)) bs cs hb hc

theorem evS_tab_reds (w : Nat) (f : List Bool → List Bool) (bs : List Bool) (hl : bs.length = w) :
    Star Red (.app (tab w f) [encBits bs]) (encBits (f bs) : Tm S) :=
  (EvS.reds (evS_tab w f bs hl)).1

/-! ### The encoding of bits is injective -/

theorem tTrue_ne_tFalse : (tTrue : Tm S) ≠ tFalse := by
  intro h; simp [tTrue, tFalse] at h

theorem encB_inj {b c : Bool} (h : (encB b : Tm S) = encB c) : b = c := by
  cases b <;> cases c <;> first | rfl | (simp [encB, tTrue, tFalse] at h)

/-- **Distinct sequences have distinct encodings.** -/
theorem encBits_inj : ∀ {bs cs : List Bool}, (encBits bs : Tm S) = encBits cs → bs = cs
  | [], [], _ => rfl
  | [], _ :: _, h => by simp [encBits, tUnit, pairV] at h
  | _ :: _, [], h => by simp [encBits, tUnit, pairV] at h
  | b :: bs, c :: cs, h => by
    simp only [encBits, pairV, Tm.tlam.injEq, Tm.lam.injEq, Tm.app.injEq, List.cons.injEq,
      true_and, and_true] at h
    rw [encB_inj h.1, encBits_inj h.2]

/-! ## The operators of a signature coded in bits (Stage 1 c)

A signature whose values are coded, injectively, as sequences of one width
`W`: each δ-function of the signature is then a function on bit sequences,
and so a table term. -/

/-- The values of `S` coded as sequences of `W` bits, with a decoding that
undoes the coding (so the coding is injective). -/
structure BitCoded (S : Atoms) where
  W : Nat
  code : S.V → List Bool
  dec : List Bool → S.V
  code_length : ∀ v, (code v).length = W
  dec_code : ∀ v, dec (code v) = v

namespace BitCoded

variable (B : BitCoded S)

/-- The pure closed value of a constant: its code, encoded. -/
def enc (v : S.V) : Tm S := encBits (B.code v)

theorem enc_closed (v : S.V) : Closed (B.enc v) := encBits_closed _
theorem enc_val (v : S.V) : TmVal (B.enc v) := encBits_val _
theorem enc_pure (v : S.V) : Pure (B.enc v) := encBits_pure _
@[simp] theorem subst_enc (σ : Sub S) (v : S.V) : subst σ (B.enc v) = B.enc v :=
  subst_closed (B.enc_closed v) σ

/-- **Distinct constants have distinct encodings.** -/
theorem enc_inj {v v' : S.V} (h : B.enc v = B.enc v') : v = v' := by
  have := congrArg B.dec (encBits_inj h)
  rwa [B.dec_code, B.dec_code] at this

theorem enc_leaves (g : List Bool → S.V) : Leaves fun bs => B.enc (g bs) :=
  fun _ => ⟨B.enc_closed _, B.enc_val _⟩

/-- The table of a unary operator. -/
def unTm (o : S.USym) : Tm S := tab B.W fun bs => B.code (S.unFn o (B.dec bs))
/-- The table of a binary operator. -/
def binTm (o : S.BSym) : Tm S := tab2 B.W B.W fun bs cs => B.code (S.binFn o (B.dec bs) (B.dec cs))
/-- The table of a partial binary operator.  A table is total: where
`S.pbinFn` has no value it gives the empty sequence `1`, a value of no
account.  It is not observed: there the primitive has no value
(`EvS.pbin` needs one), so an evaluation that reaches it is stuck and is no
evaluation the simulation (`EvS.sim`) translates; an admitted program guards
the divisor (`Atoms.pbin_guard`). -/
def pbinTm (o : S.PSym) : Tm S := tab2 B.W B.W fun bs cs =>
  match S.pbinFn o (B.dec bs) (B.dec cs) with
  | some r => B.code r
  | none => []
/-- The table of a conversion. -/
def castTm (a : S.A) : Tm S := tab B.W fun bs => B.code (S.castFn a (B.dec bs))
/-- The test of `true`: the Church boolean of whether a code is that of
`S.tt`. -/
def isTt : Tm S := tabB B.W fun bs => decide (B.dec bs = S.tt)

theorem unTm_closed (o : S.USym) : Closed (B.unTm o) := tab_closed _ _
theorem binTm_closed (o : S.BSym) : Closed (B.binTm o) :=
  tab2G_closed _ _ fun _ => encBits_leaves _
theorem pbinTm_closed (o : S.PSym) : Closed (B.pbinTm o) :=
  tab2G_closed _ _ fun _ => encBits_leaves _
theorem castTm_closed (a : S.A) : Closed (B.castTm a) := tab_closed _ _
theorem isTt_closed : Closed B.isTt := tabG_closed _ (encB_leaves _)

theorem unTm_pure (o : S.USym) : Pure (B.unTm o) := tab_pure _ _
theorem binTm_pure (o : S.BSym) : Pure (B.binTm o) := tab2G_pure _ _ fun _ _ => encBits_pure _
theorem pbinTm_pure (o : S.PSym) : Pure (B.pbinTm o) := tab2G_pure _ _ fun _ _ => encBits_pure _
theorem castTm_pure (a : S.A) : Pure (B.castTm a) := tab_pure _ _
theorem isTt_pure : Pure B.isTt := tabG_pure _ fun _ => encB_pure _

@[simp] theorem subst_unTm (σ : Sub S) (o : S.USym) : subst σ (B.unTm o) = B.unTm o :=
  subst_closed (B.unTm_closed o) σ
@[simp] theorem subst_binTm (σ : Sub S) (o : S.BSym) : subst σ (B.binTm o) = B.binTm o :=
  subst_closed (B.binTm_closed o) σ
@[simp] theorem subst_pbinTm (σ : Sub S) (o : S.PSym) : subst σ (B.pbinTm o) = B.pbinTm o :=
  subst_closed (B.pbinTm_closed o) σ
@[simp] theorem subst_castTm (σ : Sub S) (a : S.A) : subst σ (B.castTm a) = B.castTm a :=
  subst_closed (B.castTm_closed a) σ
@[simp] theorem subst_isTt (σ : Sub S) : subst σ B.isTt = B.isTt := subst_closed B.isTt_closed σ

/-- **A unary operator is a pure table term.** -/
theorem evS_unTm (o : S.USym) (c : S.V) :
    EvS (.app (B.unTm o) [B.enc c]) (B.enc (S.unFn o c)) := by
  have := evS_tab (S := S) B.W (fun bs => B.code (S.unFn o (B.dec bs))) (B.code c) (B.code_length c)
  rwa [B.dec_code] at this

/-- **A binary operator is a pure table term.** -/
theorem evS_binTm (o : S.BSym) (c₁ c₂ : S.V) :
    EvS (.app (B.binTm o) [B.enc c₁, B.enc c₂]) (B.enc (S.binFn o c₁ c₂)) := by
  have := evS_tab2 (S := S) B.W B.W (fun bs cs => B.code (S.binFn o (B.dec bs) (B.dec cs)))
    (B.code c₁) (B.code c₂) (B.code_length c₁) (B.code_length c₂)
  rwa [B.dec_code, B.dec_code] at this

/-- **A partial binary operator is a pure table term where it has a value.** -/
theorem evS_pbinTm (o : S.PSym) {c₁ c₂ c : S.V} (h : S.pbinFn o c₁ c₂ = some c) :
    EvS (.app (B.pbinTm o) [B.enc c₁, B.enc c₂]) (B.enc c) := by
  have := evS_tab2 (S := S) B.W B.W (fun bs cs =>
    match S.pbinFn o (B.dec bs) (B.dec cs) with
    | some r => B.code r
    | none => []) (B.code c₁) (B.code c₂) (B.code_length c₁) (B.code_length c₂)
  simp only [B.dec_code, h] at this
  exact this

/-- **A conversion is a pure table term.** -/
theorem evS_castTm (a : S.A) (c : S.V) :
    EvS (.app (B.castTm a) [B.enc c]) (B.enc (S.castFn a c)) := by
  have := evS_tab (S := S) B.W (fun bs => B.code (S.castFn a (B.dec bs))) (B.code c) (B.code_length c)
  rwa [B.dec_code] at this

theorem evS_isTt_tt : EvS (.app B.isTt [B.enc S.tt]) tTrue := by
  have := evS_tabB (S := S) B.W (fun bs => decide (B.dec bs = S.tt)) (B.code S.tt) (B.code_length _)
  simp only [B.dec_code, decide_true] at this
  exact this

theorem evS_isTt_ff : EvS (.app B.isTt [B.enc S.ff]) tFalse := by
  have := evS_tabB (S := S) B.W (fun bs => decide (B.dec bs = S.tt)) (B.code S.ff) (B.code_length _)
  simp only [B.dec_code, S.tt_ne_ff.symm, decide_false] at this
  exact this

end BitCoded

/-! ### The signature of the listings is coded in bits

`S4`'s values: a tag of three bits for the atom, then 64 bits of the value,
lowest first. -/

/-- The `w` lowest bits of `n`, lowest first. -/
def bitsOf : Nat → Nat → List Bool
  | 0, _ => []
  | w + 1, n => (n % 2 == 1) :: bitsOf w (n / 2)

/-- The number a sequence of bits denotes, lowest first. -/
def ofBits : List Bool → Nat
  | [] => 0
  | b :: bs => b.toNat + 2 * ofBits bs

theorem bitsOf_length : ∀ w n, (bitsOf w n).length = w
  | 0, _ => rfl
  | w + 1, n => by simp [bitsOf, bitsOf_length w]

theorem ofBits_bitsOf : ∀ w n, ofBits (bitsOf w n) = n % 2 ^ w
  | 0, n => by simp [bitsOf, ofBits, Nat.mod_one]
  | w + 1, n => by
    simp only [bitsOf, ofBits, ofBits_bitsOf w]
    rw [Nat.pow_succ', Nat.mod_mul]
    have h := Nat.mod_two_eq_zero_or_one n
    rcases h with h | h <;> simp [h]

namespace Four

def code : V → List Bool
  | .byte x => [false, false, false] ++ bitsOf 64 x.toNat
  | .uint x => [false, false, true] ++ bitsOf 64 x.toNat
  | .size x => [false, true, false] ++ bitsOf 64 x.toNat
  | .bool b => [false, true, true] ++ bitsOf 64 b.toNat
  | .ull x => [true, false, false] ++ bitsOf 64 x.toNat
  | .int x => [true, false, true] ++ bitsOf 64 x.toNat

def dec : List Bool → V
  | false :: false :: false :: r => .byte (BitVec.ofNat 8 (ofBits r))
  | false :: false :: true :: r => .uint (BitVec.ofNat 32 (ofBits r))
  | false :: true :: false :: r => .size (BitVec.ofNat 64 (ofBits r))
  | false :: true :: true :: r => .bool (ofBits r != 0)
  | true :: false :: false :: r => .ull (BitVec.ofNat 64 (ofBits r))
  | true :: false :: true :: r => .int (BitVec.ofNat 32 (ofBits r))
  | _ => .bool false

theorem bv_round {n : Nat} (x : BitVec n) (hn : n ≤ 64) :
    BitVec.ofNat n (ofBits (bitsOf 64 x.toNat)) = x := by
  rw [ofBits_bitsOf]
  apply BitVec.eq_of_toNat_eq
  have h1 := x.isLt
  have h2 : 2 ^ n ≤ 2 ^ 64 := Nat.pow_le_pow_right (by omega) hn
  rw [BitVec.toNat_ofNat, Nat.mod_eq_of_lt (by omega : x.toNat < 2 ^ 64), Nat.mod_eq_of_lt h1]

theorem dec_code (v : V) : dec (code v) = v := by
  cases v with
  | byte x => simp only [code, List.cons_append, List.nil_append, dec, bv_round x (by omega)]
  | uint x => simp only [code, List.cons_append, List.nil_append, dec, bv_round x (by omega)]
  | size x => simp only [code, List.cons_append, List.nil_append, dec, bv_round x (by omega)]
  | ull x => simp only [code, List.cons_append, List.nil_append, dec, bv_round x (by omega)]
  | int x => simp only [code, List.cons_append, List.nil_append, dec, bv_round x (by omega)]
  | bool b => cases b <;> simp [code, dec, ofBits_bitsOf]

theorem code_length (v : V) : (code v).length = 67 := by
  cases v <;> simp [code, bitsOf_length]

end Four

/-- **`S4`, the signature of the listings, is coded in 67 bits.** -/
def s4Coded : BitCoded S4 where
  W := 67
  code := Four.code
  dec := Four.dec
  code_length := Four.code_length
  dec_code := Four.dec_code

/-- **Every operator of the listings' signature is a pure closed term**:
for each unary, binary and conversion symbol, a pure closed table term that
maps the encodings of its arguments to the encoding of its result; for `%`
where it has a value. -/
theorem s4_operators_pure :
    (∀ o : S4.USym, Pure (s4Coded.unTm o) ∧ Closed (s4Coded.unTm o) ∧ ∀ c,
      EvS (.app (s4Coded.unTm o) [s4Coded.enc c]) (s4Coded.enc (S4.unFn o c))) ∧
    (∀ o : S4.BSym, Pure (s4Coded.binTm o) ∧ Closed (s4Coded.binTm o) ∧ ∀ c₁ c₂,
      EvS (.app (s4Coded.binTm o) [s4Coded.enc c₁, s4Coded.enc c₂])
        (s4Coded.enc (S4.binFn o c₁ c₂))) ∧
    (∀ o : S4.PSym, Pure (s4Coded.pbinTm o) ∧ Closed (s4Coded.pbinTm o) ∧ ∀ c₁ c₂ c,
      S4.pbinFn o c₁ c₂ = some c →
      EvS (.app (s4Coded.pbinTm o) [s4Coded.enc c₁, s4Coded.enc c₂]) (s4Coded.enc c)) ∧
    (∀ a : S4.A, Pure (s4Coded.castTm a) ∧ Closed (s4Coded.castTm a) ∧ ∀ c,
      EvS (.app (s4Coded.castTm a) [s4Coded.enc c]) (s4Coded.enc (S4.castFn a c))) :=
  ⟨fun o => ⟨s4Coded.unTm_pure o, s4Coded.unTm_closed o, s4Coded.evS_unTm o⟩,
   fun o => ⟨s4Coded.binTm_pure o, s4Coded.binTm_closed o, s4Coded.evS_binTm o⟩,
   fun o => ⟨s4Coded.pbinTm_pure o, s4Coded.pbinTm_closed o, fun _ _ _ h => s4Coded.evS_pbinTm o h⟩,
   fun a => ⟨s4Coded.castTm_pure a, s4Coded.castTm_closed a, s4Coded.evS_castTm a⟩⟩

/-! ## The count (Stage 2)

Girard, Lafont, Taylor (1989), Section 11.5.1: the integers
`Int := ΠX. X → (X→X) → X`, the numeral `n̄ := ΛX.λx^X.λy^{X→X}. y (y … (y x))`
with `n` occurrences of `y`, and the iteration `It u f t := t U u f`, so
that `It u f n̄` is `f (f … (f u))`.  Here the types are erased, the numeral
takes its two arguments at once (`λ[x, y]`), and the iteration is
`n [] [z, s]`.

The loop: the paper's image of a counted loop iterates its step `nat n` times
on a pair of the state and the counter, and keeps the counter in bits:
`π₁ (nat n [] ⟨x, 0⟩ (λp. ⟨f (π₂ p) (π₁ p), inc (π₂ p)⟩))`.  The step `f` is
applied to the counter first and the state second, as `iter`'s law in
`Target` and `EvS.iter` apply it. -/

/-- `y (y … (y x))`, `m` times. -/
def numBody : Nat → Tm S
  | 0 => .var vx
  | m + 1 => .app (.var vy) [numBody m]

/-- The numeral `m̄ = ΛX. λ[x, y]. y (… (y x))`. -/
def numeral (m : Nat) : Tm S := .tlam (.lam [vx, vy] (numBody m))

/-- `s (… (s z))`, `m` times. -/
def sIter (s : Tm S) : Nat → Tm S → Tm S
  | 0, z => z
  | m + 1, z => .app s [sIter s m z]

theorem numBody_sc : ∀ m, Sc [vx, vy] (numBody m : Tm S)
  | 0 => sc_var (by simp)
  | m + 1 => sc_app (sc_var (by simp)) (forall_mem_one (numBody_sc m))

theorem numeral_closed (m : Nat) : Closed (numeral m : Tm S) :=
  Sc.closed (sc_tlam (sc_lam (by simpa using numBody_sc m)))

theorem numBody_pure : ∀ m, Pure (numBody m : Tm S)
  | 0 => .var
  | m + 1 => .app .var (forall_mem_one (numBody_pure m))

theorem numeral_pure (m : Nat) : Pure (numeral m : Tm S) := .tlam (.lam (numBody_pure m))

theorem subst_numBody (z s : Tm S) : ∀ m,
    subst (look [(vx, z), (vy, s)]) (numBody m) = sIter s m z
  | 0 => by simp [numBody, sIter, subst, look]
  | m + 1 => by
    simp only [numBody, sIter, subst, substL, subst_numBody z s m]
    have e : (vy == vx) = false := by decide
    simp [look, List.lookup, e]

/-- `s` applied `m` times, each step from `V k` to `V (k+1)`. -/
theorem evS_sIter {s : Tm S} {V : Nat → Tm S} (h0 : TmVal (V 0)) : ∀ m,
    (∀ k, k < m → EvS (.app s [V k]) (V (k + 1))) → EvS (sIter s m (V 0)) (V m)
  | 0, _ => h0.evS
  | m + 1, h => EvS.app_args (.cons (evS_sIter h0 m fun k hk => h k (by omega)) .nil) (h m (by omega))

/-- **Iteration by a numeral** (Girard's `It`): a term with the value `m̄`,
applied to `z` and `s`, has the value of `s` applied `m` times to `z`'s. -/
theorem evS_iterN {N z s : Tm S} {m : Nat} {V : Nat → Tm S} (hN : EvS N (numeral m))
    (hz : EvS z (V 0)) (hs : TmVal s) (hstep : ∀ k, k < m → EvS (.app s [V k]) (V (k + 1))) :
    EvS (.app (.tapp N) [z, s]) (V m) := by
  refine EvS.app_fun (EvS.tapp hN .lam) ?_
  refine EvS.app_args (.cons hz (.cons hs.evS .nil)) ?_
  refine EvS.beta (forall_mem_two (EvS.reds hz).2 hs) rfl ?_
  simp only [List.zip_cons_cons, List.zip_nil_right]
  rw [subst_numBody]
  exact evS_sIter (EvS.reds hz).2 m hstep

namespace BitCoded

variable (B : BitCoded S)

/-- `nat`: the numeral of the number a value of `size_t` denotes. -/
def natTm : Tm S := tabG B.W fun bs => numeral (S.count (B.dec bs))
/-- `inc`: the counter's increment. -/
def incTm : Tm S := tab B.W fun bs => B.code (S.inc (B.dec bs))

theorem num_leaves (g : List Bool → Nat) : Leaves fun bs => (numeral (g bs) : Tm S) :=
  fun _ => ⟨numeral_closed _, .tlam⟩

theorem natTm_closed : Closed B.natTm := tabG_closed _ (num_leaves _)
theorem incTm_closed : Closed B.incTm := tab_closed _ _
theorem natTm_pure : Pure B.natTm := tabG_pure _ fun _ => numeral_pure _
theorem incTm_pure : Pure B.incTm := tab_pure _ _
@[simp] theorem subst_natTm (σ : Sub S) : subst σ B.natTm = B.natTm := subst_closed B.natTm_closed σ
@[simp] theorem subst_incTm (σ : Sub S) : subst σ B.incTm = B.incTm := subst_closed B.incTm_closed σ

/-- **The count**: `nat` maps the encoding of `c` to the numeral of
`S.count c`. -/
theorem evS_natTm (c : S.V) : EvS (.app B.natTm [B.enc c]) (numeral (S.count c)) := by
  have := evS_tabG B.W (num_leaves (S := S) fun bs => S.count (B.dec bs)) (B.code c) (B.code_length c)
  rwa [B.dec_code] at this

/-- **The index**: `inc` maps the encoding of the counter `S.index k` to that
of `S.index (k+1)`, which is `S.inc (S.index k)` by the definition of
`Atoms.index`. -/
theorem evS_incTm (k : Nat) : EvS (.app B.incTm [B.enc (S.index k)]) (B.enc (S.index (k + 1))) := by
  have := evS_tab (S := S) B.W (fun bs => B.code (S.inc (B.dec bs))) (B.code (S.index k))
    (B.code_length _)
  rw [B.dec_code] at this
  exact this

/-- The step of the loop, with the step function `F`:
`λq. ⟨F (π₂ q) (π₁ q), inc (π₂ q)⟩`. -/
def stepF (F : Tm S) : Tm S :=
  .lam [vq] (.app pairC [.app F [sndT (.var vq), fstT (.var vq)], .app B.incTm [sndT (.var vq)]])

/-- **The loop**: `λ[n, a, f]. π₁ (nat n [] ⟨a, 0⟩ (λq. ⟨f (π₂ q) (π₁ q), inc (π₂ q)⟩))`. -/
def loopT : Tm S :=
  .lam [vn, va, vf] (fstT (.app (.tapp (.app B.natTm [.var vn]))
    [.app pairC [.var va, B.enc S.zero], B.stepF (.var vf)]))

theorem stepF_sc {xs : List TVar} {F : Tm S} (hF : Sc xs F) : Sc xs (B.stepF F) := by
  refine sc_lam (sc_app (pairC_closed.sc _) (forall_mem_two ?_ ?_))
  · exact sc_app (fun a h => List.mem_append_right _ (hF a h))
      (forall_mem_two (sndT_sc (sc_var (by simp))) (fstT_sc (sc_var (by simp))))
  · exact sc_app (B.incTm_closed.sc _) (forall_mem_one (sndT_sc (sc_var (by simp))))

theorem loopT_closed : Closed B.loopT := by
  refine Sc.closed (sc_lam (fstT_sc (sc_app (sc_tapp (sc_app (B.natTm_closed.sc _)
    (forall_mem_one (sc_var (by simp))))) (forall_mem_two ?_ (B.stepF_sc (sc_var (by simp)))))))
  exact sc_app (pairC_closed.sc _) (forall_mem_two (sc_var (by simp)) ((B.enc_closed _).sc _))

theorem stepF_pure {F : Tm S} (hF : Pure F) : Pure (B.stepF F) :=
  .lam (.app pairC_pure (forall_mem_two (.app hF (forall_mem_two (sndT_pure .var) (fstT_pure .var)))
    (.app B.incTm_pure (forall_mem_one (sndT_pure .var)))))

theorem loopT_pure : Pure B.loopT :=
  .lam (fstT_pure (.app (.tapp (.app B.natTm_pure (forall_mem_one .var)))
    (forall_mem_two (.app pairC_pure (forall_mem_two .var (B.enc_pure _))) (B.stepF_pure .var))))

@[simp] theorem subst_loopT (σ : Sub S) : subst σ B.loopT = B.loopT := subst_closed B.loopT_closed σ

/-- The state after `k` steps: the pair of `U k` and the counter. -/
def state (U : Nat → Tm S) (k : Nat) : Tm S := pairV (U k) (B.enc (S.index k))

/-- One step of the loop. -/
theorem evS_stepF {F : Tm S} (hF : Closed F) {U : Nat → Tm S} {k : Nat}
    (hk : Closed (U k) ∧ TmVal (U k)) (hk' : TmVal (U (k + 1)))
    (hs : EvS (.app F [B.enc (S.index k), U k]) (U (k + 1))) :
    EvS (.app (B.stepF F) [B.state U k]) (B.state U (k + 1)) := by
  refine EvS.beta (forall_mem_one (pairV_val _ _)) rfl ?_
  simp only [subst, substL, subst_closed hF, subst_pairC, subst_incTm, subst_fstT, subst_sndT,
    List.zip_cons_cons, List.zip_nil_right, look, List.lookup, beq_self_eq_true, Option.getD_some]
  have h2 := evS_snd hk.2 (B.enc_val (S.index k)) hk.1 (B.enc_closed _)
  have h1 := evS_fst hk.2 (B.enc_val (S.index k)) hk.1 (B.enc_closed _)
  refine EvS.app_args (.cons (EvS.app_args (.cons h2 (.cons h1 .nil)) hs)
    (.cons (EvS.app_args (.cons h2 .nil) (B.evS_incTm k)) .nil)) ?_
  exact evS_pairC hk' (B.enc_val _)

/-- **The loop computes the iteration (Stage 2).**  For a closed value `F`
(the step function) and closed values `U 0, …, U (count c)` such that `F`
maps the encoded counter `S.index k` and `U k` to `U (k+1)`, the loop term
applied to the encoding of `c`, `U 0` and `F` has the value `U (count c)`:
the value the primitive `iter (const c) a f` has under the same hypotheses
on its step (`EvS.iter`). -/
theorem evS_loop {c : S.V} {F : Tm S} {U : Nat → Tm S} (hF : Closed F ∧ TmVal F)
    (hU : ∀ k, k ≤ S.count c → Closed (U k) ∧ TmVal (U k))
    (hs : ∀ k, k < S.count c → EvS (.app F [B.enc (S.index k), U k]) (U (k + 1))) :
    EvS (.app B.loopT [B.enc c, U 0, F]) (U (S.count c)) := by
  have h0 := hU 0 (Nat.zero_le _)
  have hm := hU _ (Nat.le_refl _)
  refine EvS.beta (forall_mem_three (B.enc_val c) h0.2 hF.2) rfl ?_
  simp only [stepF, subst, substL, subst_fstT, subst_sndT, subst_natTm, subst_pairC,
    subst_incTm, subst_enc, List.zip_cons_cons, List.zip_nil_right, look, hide]
  simp only [List.lookup, List.mem_cons, List.not_mem_nil, or_false,
    beq_self_eq_true, Option.getD_some, Option.getD_none, ite_true]
  have e1 : (va == vn) = false := by decide
  have e2 : (vf == vn) = false := by decide
  have e3 : (vf == va) = false := by decide
  have e4 : (vf = vq) = False := by simp
  simp only [e1, e2, e3, e4, ite_false, Option.getD_some]
  have hX : EvS (.app (.tapp (.app B.natTm [B.enc c])) [.app pairC [U 0, B.enc S.zero], B.stepF F])
      (B.state U (S.count c)) := by
    refine evS_iterN (V := B.state U) (B.evS_natTm c) (evS_pairC h0.2 (B.enc_val _)) .lam ?_
    intro k hk
    exact B.evS_stepF hF.1 (hU k (by omega)) (hU (k + 1) hk).2 (hs k hk)
  exact EvS.app_args (.cons hX .nil) (evS_fst hm.2 (B.enc_val _) hm.1 (B.enc_closed _))

end BitCoded

/-! ## Everything pure (Stage 3)

The translation `pur` replaces each primitive of the target by its encoding:
a constant by its bits, a tuple by nested pairs `⟨t₀, ⟨t₁, … ⟨t_{n-1}, 1⟩⟩⟩`
(built by `pairC`, so that the components are evaluated first, left to
right), the projection `t.k` by `π₁ (π₂ (… (π₂ t)))` with `k` times `π₂`, the
conditional by the thunked `cond` of the test `isTt` of its condition, each
operator by its table applied to its arguments, and `iter` by the loop term
applied to its three parts.  Each primitive becomes a closed term applied to
the translations of its parts, so the translation introduces no binder over
a part and commutes with substitution. -/

/-- Nested pairs of values: the value of a tuple. -/
def encT : List (Tm S) → Tm S
  | [] => tUnit
  | u :: us => pairV u (encT us)

/-- Nested pairs built under call by value: the image of a tuple. -/
def tupT : List (Tm S) → Tm S
  | [] => tUnit
  | t :: ts => .app pairC [t, tupT ts]

/-- `π₂` applied `k` times, innermost first. -/
def sndIter : Nat → Tm S → Tm S
  | 0, t => t
  | k + 1, t => sndIter k (sndT t)

theorem encT_val (us : List (Tm S)) : TmVal (encT us) := by cases us <;> exact .tlam

theorem encT_closed : ∀ {us : List (Tm S)}, (∀ u ∈ us, Closed u) → Closed (encT us)
  | [], _ => tUnit_closed
  | _ :: _, h => pairV_closed (h _ (List.mem_cons_self ..))
      (encT_closed fun u hu => h u (List.mem_cons_of_mem _ hu))

theorem subst_tupT (σ : Sub S) : ∀ ts : List (Tm S), subst σ (tupT ts) = tupT (substL σ ts)
  | [] => by simp [tupT, substL]
  | t :: ts => by simp only [tupT, subst, substL, subst_pairC, subst_tupT σ ts]

theorem subst_sndIter (σ : Sub S) : ∀ (k : Nat) (t : Tm S),
    subst σ (sndIter k t) = sndIter k (subst σ t)
  | 0, _ => rfl
  | k + 1, t => by simp only [sndIter, subst_sndIter σ k, subst_sndT]

theorem subst_app_closed {F : Tm S} (hF : Closed F) (σ : Sub S) (ts : List (Tm S)) :
    subst σ (.app F ts) = .app F (substL σ ts) := by
  simp only [subst, subst_closed hF]

theorem free_app_closed {F : Tm S} {ts : List (Tm S)} {a : TVar} (hF : Closed F)
    (h : Free a (.app F ts)) : ∃ t ∈ ts, Free a t := by
  cases h with
  | app_f h => exact absurd h (hF a)
  | app_a ht h => exact ⟨_, ht, h⟩

theorem free_fstT {t : Tm S} {a : TVar} (h : Free a (fstT t)) : Free a t := by
  obtain ⟨u, hu, hf⟩ := free_app_closed fstC_closed h
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hu; rw [hu] at hf; exact hf

theorem free_sndT {t : Tm S} {a : TVar} (h : Free a (sndT t)) : Free a t := by
  obtain ⟨u, hu, hf⟩ := free_app_closed sndC_closed h
  simp only [List.mem_cons, List.not_mem_nil, or_false] at hu; rw [hu] at hf; exact hf

theorem free_sndIter {a : TVar} : ∀ (k : Nat) {t : Tm S}, Free a (sndIter k t) → Free a t
  | 0, _, h => h
  | k + 1, _, h => free_sndT (free_sndIter k h)

theorem free_cond {b t u : Tm S} {a : TVar} (h : Free a (cond b t u)) :
    Free a b ∨ Free a t ∨ Free a u := by
  cases h with
  | app_f h =>
    cases h with
    | app_f h => cases h with | tapp h => exact .inl h
    | app_a ht h =>
      simp only [List.mem_cons, List.not_mem_nil, or_false] at ht
      rcases ht with rfl | rfl
      · cases h with | lam _ h => exact .inr (.inl h)
      · cases h with | lam _ h => exact .inr (.inr h)
  | app_a ht _ => cases ht

theorem free_tupT {a : TVar} : ∀ {ts : List (Tm S)}, Free a (tupT ts) → ∃ t ∈ ts, Free a t
  | [], h => absurd h (tUnit_closed a)
  | t :: ts, h => by
    obtain ⟨u, hu, hf⟩ := free_app_closed pairC_closed h
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hu
    rcases hu with e | e <;> rw [e] at hf
    · exact ⟨t, List.mem_cons_self .., hf⟩
    · obtain ⟨t', ht', h'⟩ := free_tupT hf
      exact ⟨t', List.mem_cons_of_mem _ ht', h'⟩

theorem mem_one_eq {α : Type} {x y : α} (h : x ∈ [y]) : x = y := by
  simpa using h

theorem mem_two_eq {α : Type} {x y z : α} (h : x ∈ [y, z]) : x = y ∨ x = z := by
  simpa using h

theorem mem_three_eq {α : Type} {x y z w : α} (h : x ∈ [y, z, w]) : x = y ∨ x = z ∨ x = w := by
  simpa using h

/-! ### Closed terms evaluate to closed values -/

theorem closed_app_f {f : Tm S} {as : List (Tm S)} (h : Closed (.app f as)) : Closed f :=
  fun a ha => h a (.app_f ha)
theorem closed_app_a {f : Tm S} {as : List (Tm S)} (h : Closed (.app f as)) : ∀ t ∈ as, Closed t :=
  fun _ ht a ha => h a (.app_a ht ha)
theorem closed_tuple {ts : List (Tm S)} (h : ∀ t ∈ ts, Closed t) : Closed (.tuple ts) := by
  intro a ha; cases ha with | tuple ht hf => exact h _ ht a hf
theorem closed_tuple_inv {ts : List (Tm S)} (h : Closed (.tuple ts)) : ∀ t ∈ ts, Closed t :=
  fun _ ht a ha => h a (.tuple ht ha)
theorem closed_const (c : S.V) : Closed (.const c : Tm S) := fun _ h => by cases h

/-- A closed `λ x̄. b` at closed arguments, one for each of `x̄`: the body with
the arguments substituted is closed. -/
theorem closed_subst_zip {xs : List TVar} {b : Tm S} {vs : List (Tm S)} (hc : Closed (.lam xs b))
    (hl : xs.length = vs.length) (hv : ∀ v ∈ vs, Closed v) :
    Closed (subst (look (xs.zip vs)) b) := by
  have hcs : CSub (look (xs.zip vs)) := by
    intro a u e
    exact hv u (List.of_mem_zip (tl_mem e)).2
  intro a ha
  obtain ⟨h1, h2⟩ := free_subst b hcs ha
  by_cases hx : a ∈ xs
  · obtain ⟨w, hw⟩ := tl_zip_some hl hx
    unfold look at h2; rw [hw] at h2; cases h2
  · exact hc a (.lam hx h1)

theorem closed_pair {k : Nat} {u : Tm S} (h : Closed u) :
    ∀ v ∈ [(.const (S.index k) : Tm S), u], Closed v :=
  forall_mem_two (closed_const _) h

mutual
/-- **A closed term has a closed value.** -/
theorem EvS.closed {t u : Tm S} (h : EvS t u) : Closed t → Closed u :=
  match h with
  | .const => id
  | .lam => id
  | .tlam => id
  | .app hf ha hl hb => fun hc =>
    EvS.closed hb (closed_subst_zip (EvS.closed hf (closed_app_f hc)) (by rw [hl])
      (EvSL.closed ha (closed_app_a hc)))
  | .tapp ht hb => fun hc =>
    EvS.closed hb (fun a h => EvS.closed ht (fun a h => hc a (.tapp h)) a (.tlam h))
  | .tuple hl => fun hc => closed_tuple (EvSL.closed hl (closed_tuple_inv hc))
  | .proj ht hk => fun hc =>
    closed_tuple_inv (EvS.closed ht (fun a h => hc a (.proj h))) _ (List.mem_of_getElem? hk)
  | .if_true _ ha => fun hc => EvS.closed ha (fun a h => hc a (.ite_t h))
  | .if_false _ hb => fun hc => EvS.closed hb (fun a h => hc a (.ite_e h))
  | .un _ => fun _ => closed_const _
  | .bin _ _ => fun _ => closed_const _
  | .pbin _ _ _ => fun _ => closed_const _
  | .cast _ => fun _ => closed_const _
  | .iter (c := c) (us := us) _ ha hf hl hs hu => fun hc => by
    have hf' := EvS.closed hf (fun a h => hc a (.iter_f h))
    have key : ∀ k, k ≤ S.count c → Closed (us k) := by
      intro k
      induction k with
      | zero => intro _; exact EvS.closed ha (fun a h => hc a (.iter_a h))
      | succ k ih =>
        intro hk
        exact EvS.closed (hs k hk) (closed_subst_zip hf' (by simp [hl]) (closed_pair (ih (by omega))))
    subst hu; exact key _ (Nat.le_refl _)
termination_by structural h
theorem EvSL.closed {ts us : List (Tm S)} (h : EvSL ts us) : (∀ t ∈ ts, Closed t) →
    ∀ u ∈ us, Closed u :=
  match h with
  | .nil => fun _ _ h => by cases h
  | .cons h1 h2 => fun hc u hu => by
    cases hu with
    | head => exact EvS.closed h1 (hc _ (List.mem_cons_self ..))
    | tail _ hu => exact EvSL.closed h2 (fun t ht => hc t (List.mem_cons_of_mem _ ht)) u hu
termination_by structural h
end

/-! ### Evaluation of tuples and projections -/

theorem evS_tupT : ∀ {ts us : List (Tm S)}, EvSL ts us → EvS (tupT ts) (encT us)
  | _, _, .nil => .tlam
  | _, _, .cons h hs =>
    EvS.app_args (.cons h (.cons (evS_tupT hs) .nil)) (evS_pairC (EvS.reds h).2 (encT_val _))

theorem evS_proj_enc : ∀ (k : Nat) {t u : Tm S} {us : List (Tm S)}, EvS t (encT us) →
    (∀ v ∈ us, Closed v ∧ TmVal v) → us[k]? = some u → EvS (fstT (sndIter k t)) u
  | 0, _, _, [], _, _, hk => by cases hk
  | 0, _, _, v :: us, ht, hv, hk => by
    simp only [List.getElem?_cons_zero, Option.some.injEq] at hk; subst hk
    have h1 := hv _ (List.mem_cons_self ..)
    exact EvS.app_args (.cons ht .nil) (evS_fst h1.2 (encT_val us) h1.1
      (encT_closed fun u hu => (hv u (List.mem_cons_of_mem _ hu)).1))
  | _ + 1, _, _, [], _, _, hk => by cases hk
  | k + 1, _, _, v :: us, ht, hv, hk => by
    have h1 := hv _ (List.mem_cons_self ..)
    have hr : ∀ u ∈ us, Closed u ∧ TmVal u := fun u hu => hv u (List.mem_cons_of_mem _ hu)
    have hs := EvS.app_args (.cons ht .nil) (evS_snd h1.2 (encT_val us) h1.1
      (encT_closed fun u hu => (hr u hu).1))
    exact evS_proj_enc k hs hr (by simpa using hk)

namespace BitCoded

variable (B : BitCoded S)

/-! ### The translation -/

mutual
/-- **The pure image** of a term of the target. -/
def pur : Tm S → Tm S
  | .var a => .var a
  | .const c => B.enc c
  | .lam xs b => .lam xs (pur b)
  | .app f as => .app (pur f) (purL as)
  | .tlam b => .tlam (pur b)
  | .tapp t => .tapp (pur t)
  | .tuple ts => tupT (purL ts)
  | .proj k t => fstT (sndIter k (pur t))
  | .ite c a b => cond (.app B.isTt [pur c]) (pur a) (pur b)
  | .un o t => .app (B.unTm o) [pur t]
  | .bin o a b => .app (B.binTm o) [pur a, pur b]
  | .pbin o a b => .app (B.pbinTm o) [pur a, pur b]
  | .cast a t => .app (B.castTm a) [pur t]
  | .iter n a f => .app B.loopT [pur n, pur a, pur f]
def purL : List (Tm S) → List (Tm S)
  | [] => []
  | t :: ts => pur t :: purL ts
end

theorem tupT_pure : ∀ {ts : List (Tm S)}, (∀ t ∈ ts, Pure t) → Pure (tupT ts)
  | [], _ => tUnit_pure
  | _ :: _, h => .app pairC_pure (forall_mem_two (h _ (List.mem_cons_self ..))
      (tupT_pure fun t ht => h t (List.mem_cons_of_mem _ ht)))

theorem sndIter_pure : ∀ (k : Nat) {t : Tm S}, Pure t → Pure (sndIter k t)
  | 0, _, h => h
  | k + 1, _, h => sndIter_pure k (sndT_pure h)

mutual
/-- **The image is pure.** -/
theorem pur_pure : ∀ t : Tm S, Pure (B.pur t)
  | .var _ => .var
  | .const _ => B.enc_pure _
  | .lam _ b => .lam (pur_pure b)
  | .app f as => .app (pur_pure f) (purL_pure as)
  | .tlam b => .tlam (pur_pure b)
  | .tapp t => .tapp (pur_pure t)
  | .tuple ts => tupT_pure (purL_pure ts)
  | .proj k t => fstT_pure (sndIter_pure k (pur_pure t))
  | .ite c a b => cond_pure (.app B.isTt_pure (forall_mem_one (pur_pure c))) (pur_pure a) (pur_pure b)
  | .un o t => .app (B.unTm_pure o) (forall_mem_one (pur_pure t))
  | .bin o a b => .app (B.binTm_pure o) (forall_mem_two (pur_pure a) (pur_pure b))
  | .pbin o a b => .app (B.pbinTm_pure o) (forall_mem_two (pur_pure a) (pur_pure b))
  | .cast a t => .app (B.castTm_pure a) (forall_mem_one (pur_pure t))
  | .iter n a f => .app B.loopT_pure (forall_mem_three (pur_pure n) (pur_pure a) (pur_pure f))
theorem purL_pure : ∀ ts : List (Tm S), ∀ t ∈ B.purL ts, Pure t
  | [], _, h => by cases h
  | t :: ts, u, h => by
    cases h with
    | head => exact pur_pure t
    | tail _ h => exact purL_pure ts u h
end

/-! ### The simulation relation

`Sim B t t'`: `t'` is an image of `t`, where a tuple of closed values may
stand for its image evaluated (`tupleV`), as evaluation produces it. -/

mutual
inductive Sim (B : BitCoded S) : Tm S → Tm S → Prop
  | var {a : TVar} : Sim B (.var a) (.var a)
  | const {c : S.V} : Sim B (.const c) (B.enc c)
  | lam {xs : List TVar} {b b' : Tm S} : Sim B b b' → Sim B (.lam xs b) (.lam xs b')
  | app {f f' : Tm S} {as as' : List (Tm S)} : Sim B f f' → SimL B as as' →
      Sim B (.app f as) (.app f' as')
  | tlam {b b' : Tm S} : Sim B b b' → Sim B (.tlam b) (.tlam b')
  | tapp {t t' : Tm S} : Sim B t t' → Sim B (.tapp t) (.tapp t')
  | tuple {ts ts' : List (Tm S)} : SimL B ts ts' → Sim B (.tuple ts) (tupT ts')
  | tupleV {us us' : List (Tm S)} : SimL B us us' → (∀ u ∈ us, Closed u ∧ TmVal u) →
      (∀ u ∈ us', Closed u ∧ TmVal u) → Sim B (.tuple us) (encT us')
  | proj {k : Nat} {t t' : Tm S} : Sim B t t' → Sim B (.proj k t) (fstT (sndIter k t'))
  | ite {c c' a a' b b' : Tm S} : Sim B c c' → Sim B a a' → Sim B b b' →
      Sim B (.ite c a b) (cond (.app B.isTt [c']) a' b')
  | un {o : S.USym} {t t' : Tm S} : Sim B t t' → Sim B (.un o t) (.app (B.unTm o) [t'])
  | bin {o : S.BSym} {a a' b b' : Tm S} : Sim B a a' → Sim B b b' →
      Sim B (.bin o a b) (.app (B.binTm o) [a', b'])
  | pbin {o : S.PSym} {a a' b b' : Tm S} : Sim B a a' → Sim B b b' →
      Sim B (.pbin o a b) (.app (B.pbinTm o) [a', b'])
  | cast {a : S.A} {t t' : Tm S} : Sim B t t' → Sim B (.cast a t) (.app (B.castTm a) [t'])
  | iter {n n' a a' f f' : Tm S} : Sim B n n' → Sim B a a' → Sim B f f' →
      Sim B (.iter n a f) (.app B.loopT [n', a', f'])
inductive SimL (B : BitCoded S) : List (Tm S) → List (Tm S) → Prop
  | nil : SimL B [] []
  | cons {t t' : Tm S} {ts ts' : List (Tm S)} : Sim B t t' → SimL B ts ts' →
      SimL B (t :: ts) (t' :: ts')
end

mutual
theorem sim_pur : ∀ t : Tm S, Sim B t (B.pur t)
  | .var _ => .var
  | .const _ => .const
  | .lam _ b => .lam (sim_pur b)
  | .app f as => .app (sim_pur f) (simL_purL as)
  | .tlam b => .tlam (sim_pur b)
  | .tapp t => .tapp (sim_pur t)
  | .tuple ts => .tuple (simL_purL ts)
  | .proj _ t => .proj (sim_pur t)
  | .ite c a b => .ite (sim_pur c) (sim_pur a) (sim_pur b)
  | .un _ t => .un (sim_pur t)
  | .bin _ a b => .bin (sim_pur a) (sim_pur b)
  | .pbin _ a b => .pbin (sim_pur a) (sim_pur b)
  | .cast _ t => .cast (sim_pur t)
  | .iter n a f => .iter (sim_pur n) (sim_pur a) (sim_pur f)
theorem simL_purL : ∀ ts : List (Tm S), SimL B ts (B.purL ts)
  | [] => .nil
  | t :: ts => .cons (sim_pur t) (simL_purL ts)
end

theorem SimL.length {B : BitCoded S} : ∀ {ts ts' : List (Tm S)}, SimL B ts ts' → ts.length = ts'.length
  | _, _, .nil => rfl
  | _, _, .cons _ h => by simp [h.length]

theorem SimL.get {B : BitCoded S} : ∀ {ts ts' : List (Tm S)}, SimL B ts ts' → ∀ {k : Nat} {u : Tm S},
    ts[k]? = some u → ∃ u', ts'[k]? = some u' ∧ Sim B u u'
  | _, _, .nil, _, _, h => by cases h
  | _, _, .cons h hs, 0, _, e => by
    simp only [List.getElem?_cons_zero, Option.some.injEq] at e; subst e; exact ⟨_, rfl, h⟩
  | _, _, .cons _ hs, k + 1, _, e => by
    simp only [List.getElem?_cons_succ] at e ⊢; exact hs.get e

mutual
/-- The free variables of an image are those of its term. -/
theorem Sim.free {B : BitCoded S} {t t' : Tm S} (h : Sim B t t') : ∀ a, Free a t' → Free a t :=
  match h with
  | .var => fun _ h => h
  | .const => fun a h => absurd h (B.enc_closed _ a)
  | .lam hb => fun a h => by cases h with | lam hn h => exact .lam hn (Sim.free hb a h)
  | .app hf ha => fun a h => by
    cases h with
    | app_f h => exact .app_f (Sim.free hf a h)
    | app_a ht h => obtain ⟨u, hu, h⟩ := SimL.free ha a ht h; exact .app_a hu h
  | .tlam hb => fun a h => by cases h with | tlam h => exact .tlam (Sim.free hb a h)
  | .tapp ht => fun a h => by cases h with | tapp h => exact .tapp (Sim.free ht a h)
  | .tuple hl => fun a h => by
    obtain ⟨u, hu, h⟩ := free_tupT h
    obtain ⟨v, hv, h⟩ := SimL.free hl a hu h
    exact .tuple hv h
  | .tupleV _ _ hc => fun a h => absurd h (encT_closed (fun u hu => (hc u hu).1) a)
  | .proj ht => fun a h => .proj (Sim.free ht a (free_sndIter _ (free_fstT h)))
  | .ite hc ha hb => fun a h => by
    rcases free_cond h with h | h | h
    · obtain ⟨u, hu, h⟩ := free_app_closed B.isTt_closed h
      rw [mem_one_eq hu] at h; exact .ite_c (Sim.free hc a h)
    · exact .ite_t (Sim.free ha a h)
    · exact .ite_e (Sim.free hb a h)
  | .un ht => fun a h => by
    obtain ⟨u, hu, h⟩ := free_app_closed (B.unTm_closed _) h
    rw [mem_one_eq hu] at h; exact .un (Sim.free ht a h)
  | .bin h1 h2 => fun a h => by
    obtain ⟨u, hu, hf⟩ := free_app_closed (B.binTm_closed _) h
    rcases mem_two_eq hu with e | e <;> rw [e] at hf
    · exact .bin_l (Sim.free h1 a hf)
    · exact .bin_r (Sim.free h2 a hf)
  | .pbin h1 h2 => fun a h => by
    obtain ⟨u, hu, hf⟩ := free_app_closed (B.pbinTm_closed _) h
    rcases mem_two_eq hu with e | e <;> rw [e] at hf
    · exact .pbin_l (Sim.free h1 a hf)
    · exact .pbin_r (Sim.free h2 a hf)
  | .cast ht => fun a h => by
    obtain ⟨u, hu, h⟩ := free_app_closed (B.castTm_closed _) h
    rw [mem_one_eq hu] at h; exact .cast (Sim.free ht a h)
  | .iter h1 h2 h3 => fun a h => by
    obtain ⟨u, hu, hf⟩ := free_app_closed B.loopT_closed h
    rcases mem_three_eq hu with e | e | e <;> rw [e] at hf
    · exact .iter_n (Sim.free h1 a hf)
    · exact .iter_a (Sim.free h2 a hf)
    · exact .iter_f (Sim.free h3 a hf)
termination_by structural h
theorem SimL.free {B : BitCoded S} {ts ts' : List (Tm S)} (h : SimL B ts ts') :
    ∀ a, ∀ {t'}, t' ∈ ts' → Free a t' → ∃ t ∈ ts, Free a t :=
  match h with
  | .nil => fun _ _ h _ => by cases h
  | .cons h1 h2 => fun a _ hm hf => by
    cases hm with
    | head => exact ⟨_, List.mem_cons_self .., Sim.free h1 a hf⟩
    | tail _ hm =>
      obtain ⟨t, ht, hf⟩ := SimL.free h2 a hm hf
      exact ⟨t, List.mem_cons_of_mem _ ht, hf⟩
termination_by structural h
end

theorem Sim.closed {B : BitCoded S} {t t' : Tm S} (h : Sim B t t') (hc : Closed t) : Closed t' :=
  fun a ha => hc a (h.free a ha)

theorem SimL.closed {B : BitCoded S} {ts ts' : List (Tm S)} (h : SimL B ts ts')
    (hc : ∀ t ∈ ts, Closed t) : ∀ t ∈ ts', Closed t := by
  intro t' ht' a ha
  obtain ⟨t, ht, hf⟩ := h.free a ht' ha
  exact hc t ht a hf

/-- Related options of terms. -/
inductive SimO (B : BitCoded S) : Option (Tm S) → Option (Tm S) → Prop
  | none : SimO B none none
  | some {s s' : Tm S} : Sim B s s' → SimO B (some s) (some s')

theorem simO_hide {B : BitCoded S} {σ σ' : Sub S} (h : ∀ a, SimO B (σ a) (σ' a)) (xs : List TVar) :
    ∀ a, SimO B (hide xs σ a) (hide xs σ' a) := by
  intro a; unfold hide; split
  · exact .none
  · exact h a

theorem simO_zip {B : BitCoded S} (a : TVar) : ∀ (xs : List TVar) {vs vs' : List (Tm S)},
    SimL B vs vs' → SimO B (look (xs.zip vs) a) (look (xs.zip vs') a)
  | [], _, _, _ => .none
  | _ :: _, _, _, .nil => .none
  | x :: xs, _, _, .cons h hs => by
    simp only [look, List.zip_cons_cons]
    by_cases e : a = x
    · subst e; rw [tlookup_cons_eq, tlookup_cons_eq]; exact .some h
    · rw [tlookup_cons_ne _ _ e, tlookup_cons_ne _ _ e]; exact simO_zip a xs hs

theorem substL_closed {ts : List (Tm S)} (h : ∀ t ∈ ts, Closed t) (σ : Sub S) : substL σ ts = ts := by
  rw [substL_eq]
  conv => rhs; rw [← List.map_id ts]
  exact List.map_congr_left fun t ht => subst_closed (h t ht) σ

mutual
/-- **Images commute with substitution.** -/
theorem Sim.subst {B : BitCoded S} {t t' : Tm S} (h : Sim B t t') (σ σ' : Sub S) :
    (∀ a, SimO B (σ a) (σ' a)) → Sim B (Featherweight.subst σ t) (Featherweight.subst σ' t') :=
  match h with
  | .var (a := a) => fun hσ => by
    simp only [Featherweight.subst]
    have h := hσ a
    revert h
    generalize σ a = o
    generalize σ' a = o'
    intro h
    cases h with
    | none => exact .var
    | some h => exact h
  | .const => fun _ => by simp only [Featherweight.subst, subst_enc]; exact .const
  | .lam hb => fun hσ => by simp only [Featherweight.subst]; exact .lam (Sim.subst hb _ _ (simO_hide hσ _))
  | .app hf ha => fun hσ => by
    simp only [Featherweight.subst]; exact .app (Sim.subst hf σ σ' hσ) (SimL.subst ha σ σ' hσ)
  | .tlam hb => fun hσ => by simp only [Featherweight.subst]; exact .tlam (Sim.subst hb σ σ' hσ)
  | .tapp ht => fun hσ => by simp only [Featherweight.subst]; exact .tapp (Sim.subst ht σ σ' hσ)
  | .tuple hl => fun hσ => by
    simp only [Featherweight.subst, subst_tupT]; exact .tuple (SimL.subst hl σ σ' hσ)
  | .tupleV hl h1 h2 => fun _ => by
    rw [subst_closed (closed_tuple fun u hu => (h1 u hu).1) _,
      subst_closed (encT_closed fun u hu => (h2 u hu).1) _]
    exact .tupleV hl h1 h2
  | .proj ht => fun hσ => by
    simp only [Featherweight.subst, subst_fstT, subst_sndIter]; exact .proj (Sim.subst ht σ σ' hσ)
  | .ite hc ha hb => fun hσ => by
    simp only [Featherweight.subst, subst_cond, subst_isTt, substL]
    exact .ite (Sim.subst hc σ σ' hσ) (Sim.subst ha σ σ' hσ) (Sim.subst hb σ σ' hσ)
  | .un ht => fun hσ => by
    simp only [Featherweight.subst, subst_unTm, substL]
    exact .un (Sim.subst ht σ σ' hσ)
  | .bin h1 h2 => fun hσ => by
    simp only [Featherweight.subst, subst_binTm, substL]
    exact .bin (Sim.subst h1 σ σ' hσ) (Sim.subst h2 σ σ' hσ)
  | .pbin h1 h2 => fun hσ => by
    simp only [Featherweight.subst, subst_pbinTm, substL]
    exact .pbin (Sim.subst h1 σ σ' hσ) (Sim.subst h2 σ σ' hσ)
  | .cast ht => fun hσ => by
    simp only [Featherweight.subst, subst_castTm, substL]
    exact .cast (Sim.subst ht σ σ' hσ)
  | .iter h1 h2 h3 => fun hσ => by
    simp only [Featherweight.subst, subst_loopT, substL]
    exact .iter (Sim.subst h1 σ σ' hσ) (Sim.subst h2 σ σ' hσ) (Sim.subst h3 σ σ' hσ)
termination_by structural h
theorem SimL.subst {B : BitCoded S} {ts ts' : List (Tm S)} (h : SimL B ts ts') (σ σ' : Sub S) :
    (∀ a, SimO B (σ a) (σ' a)) → SimL B (substL σ ts) (substL σ' ts') :=
  match h with
  | .nil => fun _ => .nil
  | .cons h1 h2 => fun hσ => by simp only [substL]; exact .cons (Sim.subst h1 σ σ' hσ) (SimL.subst h2 σ σ' hσ)
termination_by structural h
end

/-! ### Inversions at values -/

theorem Sim.const_inv {B : BitCoded S} {c : S.V} {t' : Tm S} (h : Sim B (.const c) t') :
    t' = B.enc c := by
  cases h; rfl

theorem Sim.lam_inv {B : BitCoded S} {xs : List TVar} {b t' : Tm S} (h : Sim B (.lam xs b) t') :
    ∃ b', t' = .lam xs b' ∧ Sim B b b' := by
  cases h with | lam h => exact ⟨_, rfl, h⟩

theorem Sim.tlam_inv {B : BitCoded S} {b t' : Tm S} (h : Sim B (.tlam b) t') :
    ∃ b', t' = .tlam b' ∧ Sim B b b' := by
  cases h with | tlam h => exact ⟨_, rfl, h⟩

theorem Sim.tuple_inv {B : BitCoded S} {us : List (Tm S)} {T : Tm S} (h : Sim B (.tuple us) T)
    (hv : TmVal T) : ∃ us', T = encT us' ∧ SimL B us us' ∧ ∀ u ∈ us', Closed u ∧ TmVal u := by
  cases h with
  | tuple hl =>
    rename_i ts'
    cases ts' with
    | nil => exact ⟨[], rfl, hl, fun _ h => by cases h⟩
    | cons _ _ => cases hv
  | tupleV hl _ h2 => exact ⟨_, rfl, hl, h2⟩

theorem SimL.vals {B : BitCoded S} {us us' : List (Tm S)} (h : SimL B us us')
    (hu : ∀ u ∈ us, Closed u) (hv : ∀ u ∈ us', TmVal u) : ∀ u ∈ us', Closed u ∧ TmVal u :=
  fun u h' => ⟨h.closed hu u h', hv u h'⟩

theorem evSL_vals_eq {us vs : List (Tm S)} (hv : ∀ u ∈ us, TmVal u) (h : EvSL us vs) : vs = us :=
  EvSL.det h (evSL_of_forall fun u hu => (hv u hu).evS)

/-! ### The simulation -/

mutual
/-- **Simulation**: a closed term with a value by substitution has every
image evaluate, by substitution, to an image of that value. -/
theorem EvS.sim {t u : Tm S} (h : EvS t u) : Closed t → ∀ {t' : Tm S}, Sim B t t' →
    ∃ u', EvS t' u' ∧ Sim B u u' :=
  match h with
  | .const => fun _ _ hs => by
    rw [hs.const_inv]; exact ⟨_, (B.enc_val _).evS, .const⟩
  | .lam => fun _ _ hs => by
    obtain ⟨b', rfl, hb⟩ := hs.lam_inv; exact ⟨_, .lam, .lam hb⟩
  | .tlam => fun _ _ hs => by
    obtain ⟨b', rfl, hb⟩ := hs.tlam_inv; exact ⟨_, .tlam, .tlam hb⟩
  | .app (xs := xs) hf ha hl hb => fun hc _ hs => by
    cases hs with
    | app hsf hsa =>
      obtain ⟨F, hF, hsF⟩ := EvS.sim hf (closed_app_f hc) hsf
      obtain ⟨b', rfl, hb'⟩ := hsF.lam_inv
      obtain ⟨us', hus', hsu⟩ := EvSL.sim ha (closed_app_a hc) hsa
      have hcb := closed_subst_zip (EvS.closed hf (closed_app_f hc)) (by rw [hl])
        (EvSL.closed ha (closed_app_a hc))
      obtain ⟨u', hu', hsu'⟩ := EvS.sim hb hcb (hb'.subst _ _ (fun a => simO_zip a xs hsu))
      exact ⟨u', .app hF hus' (by rw [hl, hsu.length]) hu', hsu'⟩
  | .tapp ht hb => fun hc _ hs => by
    cases hs with
    | tapp hst =>
      have hct : Closed _ := fun a h => hc a (.tapp h)
      obtain ⟨T, hT, hsT⟩ := EvS.sim ht hct hst
      obtain ⟨b', rfl, hb'⟩ := hsT.tlam_inv
      have hcb : Closed _ := fun a h => EvS.closed ht hct a (.tlam h)
      obtain ⟨u', hu', hsu'⟩ := EvS.sim hb hcb hb'
      exact ⟨u', .tapp hT hu', hsu'⟩
  | .tuple (us := us) hl => fun hc _ hs => by
    have hcu := EvSL.closed hl (closed_tuple_inv hc)
    have hvu := (EvSL.reds hl).2
    cases hs with
    | tuple hsl =>
      obtain ⟨us', hus', hsu⟩ := EvSL.sim hl (closed_tuple_inv hc) hsl
      exact ⟨_, evS_tupT hus', .tupleV hsu (fun u hu => ⟨hcu u hu, hvu u hu⟩)
        (hsu.vals hcu (EvSL.reds hus').2)⟩
    | tupleV hsl h1 h2 =>
      have e := evSL_vals_eq (fun u hu => (h1 u hu).2) hl
      subst e
      exact ⟨_, (encT_val _).evS, .tupleV hsl h1 h2⟩
  | .proj ht hk => fun hc _ hs => by
    cases hs with
    | proj hst =>
      have hct : Closed _ := fun a h => hc a (.proj h)
      obtain ⟨T, hT, hsT⟩ := EvS.sim ht hct hst
      obtain ⟨us', rfl, hsl, hv⟩ := hsT.tuple_inv (EvS.reds hT).2
      obtain ⟨u', hk', hsu⟩ := hsl.get hk
      exact ⟨u', evS_proj_enc _ hT hv hk', hsu⟩
  | .if_true hc' ha => fun hc _ hs => by
    cases hs with
    | ite hsc hsa _ =>
      obtain ⟨C, hC, hsC⟩ := EvS.sim hc' (fun a h => hc a (.ite_c h)) hsc
      rw [hsC.const_inv] at hC
      obtain ⟨u', hu', hsu⟩ := EvS.sim ha (fun a h => hc a (.ite_t h)) hsa
      exact ⟨u', evS_cond_true (EvS.app_args (.cons hC .nil) B.evS_isTt_tt) hu', hsu⟩
  | .if_false hc' hb => fun hc _ hs => by
    cases hs with
    | ite hsc _ hsb =>
      obtain ⟨C, hC, hsC⟩ := EvS.sim hc' (fun a h => hc a (.ite_c h)) hsc
      rw [hsC.const_inv] at hC
      obtain ⟨u', hu', hsu⟩ := EvS.sim hb (fun a h => hc a (.ite_e h)) hsb
      exact ⟨u', evS_cond_false (EvS.app_args (.cons hC .nil) B.evS_isTt_ff) hu', hsu⟩
  | .un (o := o) (c := c) ht => fun hc _ hs => by
    cases hs with
    | un hst =>
      obtain ⟨T, hT, hsT⟩ := EvS.sim ht (fun a h => hc a (.un h)) hst
      rw [hsT.const_inv] at hT
      exact ⟨_, EvS.app_args (.cons hT .nil) (B.evS_unTm o c), .const⟩
  | .bin (o := o) (c₁ := c₁) (c₂ := c₂) h1 h2 => fun hc _ hs => by
    cases hs with
    | bin hs1 hs2 =>
      obtain ⟨T1, hT1, hsT1⟩ := EvS.sim h1 (fun a h => hc a (.bin_l h)) hs1
      obtain ⟨T2, hT2, hsT2⟩ := EvS.sim h2 (fun a h => hc a (.bin_r h)) hs2
      rw [hsT1.const_inv] at hT1; rw [hsT2.const_inv] at hT2
      exact ⟨_, EvS.app_args (.cons hT1 (.cons hT2 .nil)) (B.evS_binTm o c₁ c₂), .const⟩
  | .pbin (o := o) h1 h2 hp => fun hc _ hs => by
    cases hs with
    | pbin hs1 hs2 =>
      obtain ⟨T1, hT1, hsT1⟩ := EvS.sim h1 (fun a h => hc a (.pbin_l h)) hs1
      obtain ⟨T2, hT2, hsT2⟩ := EvS.sim h2 (fun a h => hc a (.pbin_r h)) hs2
      rw [hsT1.const_inv] at hT1; rw [hsT2.const_inv] at hT2
      exact ⟨_, EvS.app_args (.cons hT1 (.cons hT2 .nil)) (B.evS_pbinTm o hp), .const⟩
  | .cast (b := a) (c := c) ht => fun hc _ hs => by
    cases hs with
    | cast hst =>
      obtain ⟨T, hT, hsT⟩ := EvS.sim ht (fun a h => hc a (.cast h)) hst
      rw [hsT.const_inv] at hT
      exact ⟨_, EvS.app_args (.cons hT .nil) (B.evS_castTm a c), .const⟩
  | .iter (c := c) (xs := xs) (b := b) (us := us) hn ha hf hl hs' hu => fun hc _ hs => by
    cases hs with
    | iter hsn hsa hsf =>
      have hcn : Closed _ := fun a h => hc a (.iter_n h)
      have hca : Closed _ := fun a h => hc a (.iter_a h)
      have hcf : Closed _ := fun a h => hc a (.iter_f h)
      obtain ⟨N, hN, hsN⟩ := EvS.sim hn hcn hsn
      rw [hsN.const_inv] at hN
      obtain ⟨A0, hA0, hsA0⟩ := EvS.sim ha hca hsa
      obtain ⟨F, hF, hsF⟩ := EvS.sim hf hcf hsf
      obtain ⟨b', rfl, hb'⟩ := hsF.lam_inv
      have hclam := EvS.closed hf hcf
      have hcF := hsF.closed hclam
      have hcu : ∀ k, k ≤ S.count c → Closed (us k) := by
        intro k
        induction k with
        | zero => intro _; exact EvS.closed ha hca
        | succ k ih =>
          intro hk
          exact EvS.closed (hs' k hk) (closed_subst_zip hclam (by simp [hl]) (closed_pair (ih (by omega))))
      have build : ∀ n, n ≤ S.count c → ∃ U : Nat → Tm S, U 0 = A0 ∧
          (∀ k, k ≤ n → Sim B (us k) (U k) ∧ TmVal (U k)) ∧
          ∀ k, k < n → EvS (.app (.lam xs b') [B.enc (S.index k), U k]) (U (k + 1)) := by
        intro n
        induction n with
        | zero =>
          intro _
          refine ⟨fun _ => A0, rfl, fun k hk => ?_, fun k hk => absurd hk (Nat.not_lt_zero _)⟩
          obtain rfl : k = 0 := by omega
          exact ⟨hsA0, (EvS.reds hA0).2⟩
        | succ n ih =>
          intro hn'
          obtain ⟨U, h0, hU, hstep⟩ := ih (by omega)
          obtain ⟨hsUn, hvUn⟩ := hU n (Nat.le_refl _)
          have hsl : SimL B [.const (S.index n), us n] [B.enc (S.index n), U n] :=
            .cons .const (.cons hsUn .nil)
          obtain ⟨U', hU', hsU'⟩ := EvS.sim (hs' n (by omega))
            (closed_subst_zip hclam (by simp [hl]) (closed_pair (hcu n (by omega))))
            (hb'.subst _ _ (fun a => simO_zip a xs hsl))
          have hev : EvS (.app (.lam xs b') [B.enc (S.index n), U n]) U' :=
            EvS.beta (forall_mem_two (B.enc_val _) hvUn) (by simp [hl]) hU'
          refine ⟨fun j => if j = n + 1 then U' else U j, by simp [h0], ?_, ?_⟩
          · intro k hk
            by_cases hkn : k = n + 1
            · subst hkn; simp only [ite_true]; exact ⟨hsU', (EvS.reds hU').2⟩
            · simp only [hkn, ite_false]; exact hU k (by omega)
          · intro k hk
            have hk1 : k ≠ n + 1 := by omega
            by_cases hkn : k = n
            · subst hkn; simp only [hk1, ite_true, ite_false]; exact hev
            · have hk2 : k + 1 ≠ n + 1 := by omega
              simp only [hk1, hk2, ite_false]; exact hstep k (by omega)
      obtain ⟨U, h0, hU, hstep⟩ := build _ (Nat.le_refl _)
      have hUc : ∀ k, k ≤ S.count c → Closed (U k) ∧ TmVal (U k) :=
        fun k hk => ⟨(hU k hk).1.closed (hcu k hk), (hU k hk).2⟩
      have hloop := B.evS_loop (F := .lam xs b') ⟨hcF, .lam⟩ hUc hstep
      rw [h0] at hloop
      subst hu
      exact ⟨_, EvS.app_args (.cons hN (.cons hA0 (.cons hF .nil))) hloop,
        (hU _ (Nat.le_refl _)).1⟩
termination_by structural h
theorem EvSL.sim {ts us : List (Tm S)} (h : EvSL ts us) : (∀ t ∈ ts, Closed t) →
    ∀ {ts' : List (Tm S)}, SimL B ts ts' → ∃ us', EvSL ts' us' ∧ SimL B us us' :=
  match h with
  | .nil => fun _ _ hs => by cases hs; exact ⟨[], .nil, .nil⟩
  | .cons h1 h2 => fun hc _ hs => by
    cases hs with
    | cons hs1 hs2 =>
      obtain ⟨u', hu', hsu'⟩ := EvS.sim h1 (hc _ (List.mem_cons_self ..)) hs1
      obtain ⟨us', hus', hsus'⟩ := EvSL.sim h2 (fun t ht => hc t (List.mem_cons_of_mem _ ht)) hs2
      exact ⟨_, .cons hu' hus', .cons hsu' hsus'⟩
termination_by structural h
end

/-- **The pure image of a closed term evaluates to an image of its value.** -/
theorem pur_sim {t u : Tm S} (hc : Closed t) (h : EvS t u) : ∃ u', EvS (B.pur t) u' ∧ Sim B u u' :=
  EvS.sim B h hc (B.sim_pur t)

/-- At a constant: the pure image has the encoding of the constant as its
value, and nothing else. -/
theorem pur_const {t : Tm S} {c : S.V} (hc : Closed t) (h : EvS t (.const c)) :
    ∀ u', EvS (B.pur t) u' ↔ u' = B.enc c := by
  obtain ⟨u', hu', hs⟩ := B.pur_sim hc h
  rw [hs.const_inv] at hu'
  exact fun v => ⟨fun hv => EvS.det hv hu', fun e => e ▸ hu'⟩

end BitCoded

/-! ### Reduction of a pure term is β-reduction -/

mutual
/-- One step of call-by-value β-reduction: the rules of `Red` for `λ` and
`Λ` only. -/
inductive BRed : Tm S → Tm S → Prop
  | app_f {f f' : Tm S} {as : List (Tm S)} : BRed f f' → BRed (.app f as) (.app f' as)
  | app_a {f : Tm S} {as as' : List (Tm S)} : TmVal f → BRedL as as' → BRed (.app f as) (.app f as')
  | beta {xs : List TVar} {b : Tm S} {us : List (Tm S)} : (∀ u ∈ us, TmVal u) →
      xs.length = us.length → BRed (.app (.lam xs b) us) (subst (look (xs.zip us)) b)
  | tapp_t {t t' : Tm S} : BRed t t' → BRed (.tapp t) (.tapp t')
  | tbeta {b : Tm S} : BRed (.tapp (.tlam b)) b
inductive BRedL : List (Tm S) → List (Tm S) → Prop
  | head {t t' : Tm S} {ts : List (Tm S)} : BRed t t' → BRedL (t :: ts) (t' :: ts)
  | tail {v : Tm S} {ts ts' : List (Tm S)} : TmVal v → BRedL ts ts' → BRedL (v :: ts) (v :: ts')
end

/-- Substituting pure terms in a pure term gives a pure term. -/
theorem Pure.subst {t : Tm S} (h : Pure t) : ∀ {σ : Sub S}, (∀ a u, σ a = some u → Pure u) →
    Pure (Featherweight.subst σ t) := by
  induction h with
  | var =>
    intro σ hσ
    rename_i a
    simp only [Featherweight.subst]
    cases e : σ a with
    | none => exact .var
    | some u => exact hσ a u e
  | lam _ ih =>
    intro σ hσ
    refine .lam (ih fun a u e => ?_)
    unfold hide at e; split at e
    · cases e
    · exact hσ a u e
  | app _ _ ihf iha =>
    intro σ hσ
    simp only [Featherweight.subst, substL_eq]
    refine .app (ihf hσ) fun t ht => ?_
    obtain ⟨t', ht', rfl⟩ := List.mem_map.1 ht
    exact iha t' ht' hσ
  | tlam _ ih => intro σ hσ; exact .tlam (ih hσ)
  | tapp _ ih => intro σ hσ; exact .tapp (ih hσ)

theorem pure_look {xs : List TVar} {us : List (Tm S)} (h : ∀ u ∈ us, Pure u) :
    ∀ a u, look (xs.zip us) a = some u → Pure u :=
  fun _ u e => h u (List.of_mem_zip (tl_mem e)).2

mutual
/-- **A step of a pure term is a β-step, to a pure term.** -/
theorem Red.pure {t t' : Tm S} (h : Red t t') : Pure t → BRed t t' ∧ Pure t' :=
  match h with
  | .app_f hr => fun hp => by
    cases hp with
    | app hf ha => obtain ⟨b, p⟩ := Red.pure hr hf; exact ⟨.app_f b, .app p ha⟩
  | .app_a hv hr => fun hp => by
    cases hp with
    | app hf ha => obtain ⟨b, p⟩ := RedL.pure hr ha; exact ⟨.app_a hv b, .app hf p⟩
  | .beta hv hl => fun hp => by
    cases hp with
    | app hf ha =>
      cases hf with
      | lam hb => exact ⟨.beta hv hl, hb.subst (pure_look ha)⟩
  | .tapp_t hr => fun hp => by
    cases hp with
    | tapp ht => obtain ⟨b, p⟩ := Red.pure hr ht; exact ⟨.tapp_t b, .tapp p⟩
  | .tbeta => fun hp => by
    cases hp with
    | tapp ht => cases ht with | tlam hb => exact ⟨.tbeta, hb⟩
  | .tuple _ => fun hp => by cases hp
  | .proj_t _ => fun hp => by cases hp
  | .proj _ _ => fun hp => by cases hp
  | .ite_c _ => fun hp => by cases hp
  | .ite_t => fun hp => by cases hp
  | .ite_f => fun hp => by cases hp
  | .un_t _ => fun hp => by cases hp
  | .un => fun hp => by cases hp
  | .bin_l _ => fun hp => by cases hp
  | .bin_r _ _ => fun hp => by cases hp
  | .bin => fun hp => by cases hp
  | .pbin_l _ => fun hp => by cases hp
  | .pbin_r _ _ => fun hp => by cases hp
  | .pbin _ => fun hp => by cases hp
  | .cast_t _ => fun hp => by cases hp
  | .cast => fun hp => by cases hp
  | .iter_n _ => fun hp => by cases hp
  | .iter_a _ _ => fun hp => by cases hp
  | .iter_f _ _ _ => fun hp => by cases hp
  | .iter _ => fun hp => by cases hp
termination_by structural h
theorem RedL.pure {ts ts' : List (Tm S)} (h : RedL ts ts') :
    (∀ t ∈ ts, Pure t) → BRedL ts ts' ∧ ∀ t ∈ ts', Pure t :=
  match h with
  | .head hr => fun hp => by
    obtain ⟨b, p⟩ := Red.pure hr (hp _ (List.mem_cons_self ..))
    refine ⟨.head b, fun t ht => ?_⟩
    cases ht with
    | head => exact p
    | tail _ ht => exact hp t (List.mem_cons_of_mem _ ht)
  | .tail hv hr => fun hp => by
    obtain ⟨b, p⟩ := RedL.pure hr (fun t ht => hp t (List.mem_cons_of_mem _ ht))
    refine ⟨.tail hv b, fun t ht => ?_⟩
    cases ht with
    | head => exact hp _ (List.mem_cons_self ..)
    | tail _ ht => exact p t ht
termination_by structural h
end

/-- **Reduction of a pure term is β-reduction**, through pure terms. -/
theorem Star.pure {t u : Tm S} (h : Star Red t u) (hp : Pure t) : Star BRed t u := by
  induction h with
  | refl => exact .refl
  | step h1 _ ih =>
    obtain ⟨b, p⟩ := Red.pure h1 hp
    exact .step b (ih p)

/-- **Corollary: the tests in pure System F.**  In an admitted program with
clause 2b whose tests hold, for any coding of the signature in bits, the pure
image of every test's image (closed by its let chain) is a pure term that
evaluates by substitution to the encoding of `true`, and to nothing else;
applied to the pure test `isTt`, it evaluates to Girard's `T`, and reduces
to it by call-by-value β-steps only (`BRed`). -/
theorem program_tests_pure (B : BitCoded S) (p : Program S) (had : p.admitted)
    (hU : Unique3 p.decls) (hC : Coherent p.decls) (hh : p.holds) :
    ItemsWith (fun pre tds t => ∀ tt, Tr pre [] [] t (.atom S.bool) tt →
      Pure (B.pur (letChain 0 tds tt)) ∧
      (∀ u, EvS (B.pur (letChain 0 tds tt)) u ↔ u = B.enc S.tt) ∧
      EvS (.app B.isTt [B.pur (letChain 0 tds tt)]) tTrue ∧
      Star BRed (.app B.isTt [B.pur (letChain 0 tds tt)]) tTrue) [] [] p.items := by
  refine ItemsWith.mono_dtrs ?_ _ _ _ .nil (program_tests_true_subst p had hU hC hh)
  intro pre tds t hD hT tt htr
  have hcl := test_closed hD htr
  have he := (hT tt htr _).2 rfl
  have hp := B.pur_const hcl he
  have hi : EvS (.app B.isTt [B.pur (letChain 0 tds tt)]) tTrue :=
    EvS.app_args (.cons ((hp _).2 rfl) .nil) B.evS_isTt_tt
  exact ⟨B.pur_pure _, hp, hi,
    (EvS.reds hi).1.pure (.app B.isTt_pure (forall_mem_one (B.pur_pure _)))⟩

end Jlt.Featherweight
