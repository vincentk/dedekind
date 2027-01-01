import Jlt.Instances
import Jlt.Agreement

/-!
# LOOP programs in FJlt: a lower bound on expressiveness

The LOOP programs of Meyer and Ritchie (1967): variables over the naturals;
instructions `x := 0`, `x := y`, `x := x + 1`, sequence `P ; Q`, and
`LOOP x DO P END`, which runs `P` as many times as the value `x` has on
entry.  That they compute exactly the primitive recursive functions is cited,
not proved here.

Every LOOP program over `k` variables has a translation into FJlt as it
stands, at the signature `S4`: the variables are the fields of one struct of
`size_t`, and each fragment of the program is one function from that struct
to itself, declared after the functions of its parts.

```cpp
struct S { size_t v0; size_t v1; size_t v2; };                          // the variables
constexpr S f3(S s) { return S{s.v0 + 1uz, s.v1, s.v2}; }               // v0 := v0 + 1
constexpr S f0(S s) { return f2(f1(s)); }                               // P ; Q
constexpr S f0(S s) { size_t n = s.v1; S t = s;
  for (size_t i = 0; i < n; ++i) t = f1(t); return t; }                  // LOOP v1 DO P END
```

Names.  The field of variable `j` is `vj` (`vnm`).  The fragments of a program
are numbered in preorder from an offset `o`: the program is `f_o`, its first
part is numbered from `o + 1`, its second from `o + 1 + size P`; so the
names of the functions of `decls P o` are `f_o … f_(o + size P - 1)`, each
once (`decls_names`).  The list puts each function after those it calls
(postorder).

* `runN`, `runW`: the semantics over the naturals and over `BitVec w`, the
  loop count the wrapped value.
* `loop_admitted`: the program `prog P` is admitted, at the ranking `funFirst`,
  for every `P`.
* `loop_eval`: the call `f0(S{c̄})` evaluates to the struct of `runW 64 P c̄`,
  and to nothing else.
* `runW_wrap`: where every loop count, on entry to its loop, is below `2^w`
  (`CountsFit`), `runW` at the wrapped state is the wrapped `runN`.
  `Bounded` (no variable reaches `2^w` in any state of the run) implies it.
* `loop_value`: the two together.
* `loop_agreement`: the image of the call in System F evaluates to the image
  of the same value, and to nothing else (`call_agreement`).
-/

set_option autoImplicit false

namespace Jlt.Featherweight

namespace Loop
open Listings Four

/-! ## LOOP programs and their two semantics -/

/-- A LOOP program over the variables `Fin k`. -/
inductive LoopProg (k : Nat) where
  /-- `x := 0` -/
  | zero : Fin k → LoopProg k
  /-- `x := y` -/
  | copy : Fin k → Fin k → LoopProg k
  /-- `x := x + 1` -/
  | succ : Fin k → LoopProg k
  /-- `P ; Q` -/
  | seq : LoopProg k → LoopProg k → LoopProg k
  /-- `LOOP x DO P END` -/
  | loop : Fin k → LoopProg k → LoopProg k

variable {k : Nat}

/-- The state with `x` set to `a`. -/
def upd {α : Type} (σ : Fin k → α) (x : Fin k) (a : α) : Fin k → α :=
  fun j => if j = x then a else σ j

/-- The semantics over the naturals. -/
def runN : LoopProg k → (Fin k → Nat) → (Fin k → Nat)
  | .zero x, σ => upd σ x 0
  | .copy x y, σ => upd σ x (σ y)
  | .succ x, σ => upd σ x (σ x + 1)
  | .seq P Q, σ => runN Q (runN P σ)
  | .loop x P, σ => Nat.repeat (runN P) (σ x) σ

/-- The semantics over `w`-bit words, arithmetic modulo `2^w`; a loop runs
its body as many times as the number the word of its variable denotes. -/
def runW (w : Nat) : LoopProg k → (Fin k → BitVec w) → (Fin k → BitVec w)
  | .zero x, σ => upd σ x 0
  | .copy x y, σ => upd σ x (σ y)
  | .succ x, σ => upd σ x (σ x + 1)
  | .seq P Q, σ => runW w Q (runW w P σ)
  | .loop x P, σ => Nat.repeat (runW w P) (σ x).toNat σ

/-! ## The values agree below `2^w` -/

/-- The state over the naturals, wrapped to `w` bits. -/
def wrap (w : Nat) (σ : Fin k → Nat) : Fin k → BitVec w := fun j => BitVec.ofNat w (σ j)

/-- Every loop count, on entry to its loop, is below `2^w`, in the run over
the naturals from `σ`, the runs of loop bodies included. -/
def CountsFit (w : Nat) : LoopProg k → (Fin k → Nat) → Prop
  | .seq P Q, σ => CountsFit w P σ ∧ CountsFit w Q (runN P σ)
  | .loop x P, σ => σ x < 2 ^ w ∧ ∀ m, m < σ x → CountsFit w P (Nat.repeat (runN P) m σ)
  | _, _ => True

/-- Every variable is below `2^w`. -/
def Below (w : Nat) (σ : Fin k → Nat) : Prop := ∀ j, σ j < 2 ^ w

/-- No variable reaches `2^w` in any state of the run over the naturals from
`σ`, the runs of loop bodies included. -/
def Bounded (w : Nat) : LoopProg k → (Fin k → Nat) → Prop
  | .seq P Q, σ => Bounded w P σ ∧ Bounded w Q (runN P σ)
  | .loop x P, σ => Below w σ ∧ ∀ m, m < σ x → Bounded w P (Nat.repeat (runN P) m σ)
  | P, σ => Below w σ ∧ Below w (runN P σ)

theorem Bounded.counts {w : Nat} : ∀ {P : LoopProg k} {σ : Fin k → Nat}, Bounded w P σ →
    CountsFit w P σ
  | .zero _, _, _ => trivial
  | .copy _ _, _, _ => trivial
  | .succ _, _, _ => trivial
  | .seq _ _, _, h => ⟨Bounded.counts h.1, Bounded.counts h.2⟩
  | .loop x _, _, h => ⟨h.1 x, fun m hm => Bounded.counts (h.2 m hm)⟩

theorem wrap_upd (w : Nat) (σ : Fin k → Nat) (x : Fin k) (a : Nat) :
    wrap w (upd σ x a) = upd (wrap w σ) x (BitVec.ofNat w a) := by
  funext j
  simp only [wrap, upd]
  split <;> rfl

/-- **The two semantics agree below `2^w`.**  Where every loop count fits in
`w` bits on entry to its loop, the run over `w`-bit words from the wrapped
state is the wrapped run over the naturals.  `x := 0`, `x := y` and
`x := x + 1` commute with wrapping at every state; only the count of a loop
needs the hypothesis. -/
theorem runW_wrap (w : Nat) : ∀ (P : LoopProg k) (σ : Fin k → Nat), CountsFit w P σ →
    runW w P (wrap w σ) = wrap w (runN P σ)
  | .zero x, σ, _ => by
    simp only [runW, runN, wrap_upd]; rfl
  | .copy x y, σ, _ => by
    simp only [runW, runN, wrap_upd]; rfl
  | .succ x, σ, _ => by
    simp only [runW, runN, wrap_upd, BitVec.ofNat_add]; rfl
  | .seq P Q, σ, h => by
    simp only [runW, runN]
    rw [runW_wrap w P σ h.1, runW_wrap w Q _ h.2]
  | .loop x P, σ, h => by
    simp only [runW, runN]
    have hc : (wrap w σ x).toNat = σ x := by
      simp only [wrap, BitVec.toNat_ofNat]; exact Nat.mod_eq_of_lt h.1
    rw [hc]
    have key : ∀ m, m ≤ σ x →
        Nat.repeat (runW w P) m (wrap w σ) = wrap w (Nat.repeat (runN P) m σ) := by
      intro m
      induction m with
      | zero => intro _; rfl
      | succ m ih =>
        intro hm
        simp only [Nat.repeat]
        rw [ih (by omega), runW_wrap w P _ (h.2 m (by omega))]
    exact key _ (Nat.le_refl _)

/-! ## The translation -/

/-- The number of fragments of a program. -/
def size : LoopProg k → Nat
  | .seq P Q => size P + size Q + 1
  | .loop _ P => size P + 1
  | _ => 1

theorem size_pos : ∀ P : LoopProg k, 0 < size P
  | .zero _ => by simp [size]
  | .copy _ _ => by simp [size]
  | .succ _ => by simp [size]
  | .seq _ _ => by simp [size]
  | .loop _ _ => by simp [size]

/-- `fj`, the function of the fragment numbered `j`. -/
def fnm (j : Nat) : Name := "f" ++ toString j

/-- `vj`, the field of variable `j`. -/
def vnm (j : Nat) : Name := "v" ++ toString j

theorem pre_toString_inj (p : String) {a b : Nat} (h : p ++ toString a = p ++ toString b) :
    a = b := by
  have h1 := congrArg String.toList h
  simp only [String.toList_append] at h1
  have h2 := List.append_cancel_left h1
  simp only [Nat.toString_eq_repr, Nat.toList_repr] at h2
  have h3 := congrArg (fun l => Nat.ofDigitChars 10 l 0) h2
  simpa only [Nat.ofDigitChars_ten_toDigits] using h3

theorem fnm_inj {a b : Nat} (h : fnm a = fnm b) : a = b := pre_toString_inj "f" h
theorem vnm_inj {a b : Nat} (h : vnm a = vnm b) : a = b := pre_toString_inj "v" h

/-- `S`, the struct of the variables. -/
abbrev tS : Ty S4 := .str "S"

/-- `size_t v0; …; size_t v(k-1);` -/
def sFields (k : Nat) : List (Ty S4 × Name) := List.ofFn fun j : Fin k => (tSize, vnm j)

/-- `struct S { size_t v0; …; size_t v(k-1); };` -/
def structD (k : Nat) : Decl S4 := .struct none "S" (sFields k) none

/-- `e.vx` -/
def rd (x : Fin k) (e : Expr S4) : Expr S4 := .mem tS e (vnm x)

/-- `S{s.v0, …, a, …, s.v(k-1)}`, with `a` at the place of `x`. -/
def setE (x : Fin k) (a : Expr S4) : Expr S4 :=
  .agg tS (List.ofFn fun j => if j = x then a else rd j (var "s"))

/-- `fj(e)` -/
def callF (j : Nat) (e : Expr S4) : Expr S4 := .call (fnm j) [tS] [e]

/-- The body of the function of `P`, numbered `o`. -/
def body : LoopProg k → Nat → Body S4
  | .zero x, _ => .ret (setE x (uz 0))
  | .copy x y, _ => .ret (setE x (rd y (var "s")))
  | .succ x, _ => .ret (setE x (.bin .add (rd x (var "s")) (uz 1)))
  | .seq P _, o => .ret (callF (o + 1 + size P) (callF (o + 1) (var "s")))
  | .loop x _, o =>
    .decl tSize "n" (rd x (var "s")) (.decl tS "t" (var "s")
      (.loop "i" "n" (.assign "t" (callF (o + 1) (var "t"))) "t"))

/-- `constexpr S fj(S s) { B }` -/
def fnD (j : Nat) (B : Body S4) : Decl S4 := .func none tS (fnm j) [val tS "s"] B

/-- The function of `P`, numbered `o`. -/
def rootD (P : LoopProg k) (o : Nat) : Decl S4 := fnD o (body P o)

/-- The functions of `P`, numbered from `o`, each after those it calls. -/
def decls : LoopProg k → Nat → List (Decl S4)
  | .seq P Q, o => decls P (o + 1) ++ decls Q (o + 1 + size P) ++ [rootD (.seq P Q) o]
  | .loop x P, o => decls P (o + 1) ++ [rootD (.loop x P) o]
  | P, o => [rootD P o]

/-- The program: the struct, then the functions; `f0` is the program's. -/
def prog (P : LoopProg k) : Program S4 :=
  ⟨.decl (structD k) :: (decls P 0).map .decl⟩

/-- The struct value of a state. -/
def sval (σ : Fin k → BitVec 64) : Value S4 := .tuple (List.ofFn fun j => .atom (.size (σ j)))

/-- `S{c0, …, c(k-1)}`, the state as an expression. -/
def sexp (σ : Fin k → BitVec 64) : Expr S4 := .agg tS (List.ofFn fun j => .const (.size (σ j)))


/-! ## Lists of `List.ofFn` -/

theorem ofFn_ind1 {α : Type} (R : List α → Prop) (p : α → Prop) (hnil : R [])
    (hcons : ∀ a l, p a → R l → R (a :: l)) : ∀ {n : Nat} (f : Fin n → α), (∀ j, p (f j)) →
    R (List.ofFn f)
  | 0, f, _ => by simpa using hnil
  | n + 1, f, h => by
    rw [List.ofFn_succ]
    exact hcons _ _ (h 0) (ofFn_ind1 R p hnil hcons (fun j => f j.succ) (fun j => h _))

theorem ofFn_ind2 {α β : Type} (R : List α → List β → Prop) (p : α → β → Prop) (hnil : R [] [])
    (hcons : ∀ a b l m, p a b → R l m → R (a :: l) (b :: m)) :
    ∀ {n : Nat} (f : Fin n → α) (g : Fin n → β), (∀ j, p (f j) (g j)) →
    R (List.ofFn f) (List.ofFn g)
  | 0, f, g, _ => by simpa using hnil
  | n + 1, f, g, h => by
    rw [List.ofFn_succ, List.ofFn_succ]
    exact hcons _ _ _ _ (h 0)
      (ofFn_ind2 R p hnil hcons (fun j => f j.succ) (fun j => g j.succ) (fun j => h _))

/-- The index of a field, the names distinct. -/
theorem fieldIdx_ofFn {t : Ty S4} : ∀ {n : Nat} (g : Fin n → Name), (∀ a b, g a = g b → a = b) →
    ∀ j, fieldIdx (List.ofFn fun i => (t, g i)) (g j) = some j.val
  | 0, _, _, j => j.elim0
  | n + 1, g, hg, j => by
    rw [List.ofFn_succ]
    refine Fin.cases ?_ (fun j' => ?_) j
    · simp [fieldIdx]
    · have hne : g 0 ≠ g j'.succ := fun e => Fin.succ_ne_zero j' (hg _ _ e).symm
      have ih := fieldIdx_ofFn (t := t) (fun i : Fin n => g i.succ)
        (fun a b e => Fin.succ_inj.1 (hg _ _ e)) j'
      simp only [fieldIdx, hne, ite_false, ih, Option.map_some, Fin.val_succ]

theorem fieldTy_ofFn {t : Ty S4} : ∀ {n : Nat} (g : Fin n → Name) (j : Fin n),
    fieldTy (List.ofFn fun i => (t, g i)) (g j) = some t
  | 0, _, j => j.elim0
  | n + 1, g, j => by
    rw [List.ofFn_succ]
    simp only [fieldTy]
    split
    · rfl
    · rename_i hne
      revert hne
      refine Fin.cases (fun h => absurd rfl h) (fun j' _ => ?_) j
      exact fieldTy_ofFn (fun i : Fin n => g i.succ) j'

theorem vnm_fin_inj : ∀ a b : Fin k, vnm a = vnm b → a = b :=
  fun _ _ e => Fin.ext (vnm_inj e)

theorem fieldIdx_S (x : Fin k) : fieldIdx (sFields k) (vnm x) = some x.val :=
  fieldIdx_ofFn (fun i : Fin k => vnm i) vnm_fin_inj x

theorem fieldTy_S (x : Fin k) : fieldTy (sFields k) (vnm x) = some tSize :=
  fieldTy_ofFn (fun i : Fin k => vnm i) x

theorem sFields_tys (k : Nat) : (sFields k).map Prod.fst = List.ofFn fun _ : Fin k => tSize := by
  simp only [sFields, List.map_ofFn]; rfl

/-! ## The shape of the translation -/

theorem rootD_mem : ∀ (P : LoopProg k) (o : Nat), rootD P o ∈ decls P o
  | .zero _, _ => List.Mem.head _
  | .copy _ _, _ => List.Mem.head _
  | .succ _, _ => List.Mem.head _
  | .seq _ _, _ => by simp [decls]
  | .loop _ _, _ => by simp [decls]

/-- Each function of `decls P o` is numbered in `[o, o + size P)`. -/
theorem decls_shape : ∀ (P : LoopProg k) (o : Nat), ∀ d ∈ decls P o,
    ∃ j B, d = fnD j B ∧ o ≤ j ∧ j < o + size P
  | .zero _, o, d, hd => by
    simp only [decls, List.mem_singleton] at hd; subst hd
    exact ⟨o, _, rfl, Nat.le_refl _, by simp [size]⟩
  | .copy _ _, o, d, hd => by
    simp only [decls, List.mem_singleton] at hd; subst hd
    exact ⟨o, _, rfl, Nat.le_refl _, by simp [size]⟩
  | .succ _, o, d, hd => by
    simp only [decls, List.mem_singleton] at hd; subst hd
    exact ⟨o, _, rfl, Nat.le_refl _, by simp [size]⟩
  | .seq P Q, o, d, hd => by
    simp only [decls, List.mem_append, List.mem_singleton] at hd
    rcases hd with (hd | hd) | hd
    · obtain ⟨j, B, rfl, h1, h2⟩ := decls_shape P _ d hd
      exact ⟨j, B, rfl, by omega, by simp only [size]; omega⟩
    · obtain ⟨j, B, rfl, h1, h2⟩ := decls_shape Q _ d hd
      exact ⟨j, B, rfl, by omega, by simp only [size]; omega⟩
    · subst hd; exact ⟨o, _, rfl, Nat.le_refl _, by simp only [size]; omega⟩
  | .loop x P, o, d, hd => by
    simp only [decls, List.mem_append, List.mem_singleton] at hd
    rcases hd with hd | hd
    · obtain ⟨j, B, rfl, h1, h2⟩ := decls_shape P _ d hd
      exact ⟨j, B, rfl, by omega, by simp only [size]; omega⟩
    · subst hd; exact ⟨o, _, rfl, Nat.le_refl _, by simp [size]⟩

theorem fname_fnD (j : Nat) (B : Body S4) : (fnD j B).fname = some (fnm j) := rfl

/-- **The names are distinct.** -/
theorem decls_names : ∀ (P : LoopProg k) (o : Nat), ((decls P o).map Decl.fname).Nodup
  | .zero _, _ => by simp [decls]
  | .copy _ _, _ => by simp [decls]
  | .succ _, _ => by simp [decls]
  | .seq P Q, o => by
    simp only [decls, List.map_append, List.nodup_append]
    refine ⟨⟨decls_names P _, decls_names Q _, ?_⟩, by simp, ?_⟩
    · intro a ha b hb e
      subst e
      obtain ⟨d, hd, rfl⟩ := List.mem_map.1 ha
      obtain ⟨d', hd', he⟩ := List.mem_map.1 hb
      obtain ⟨j, B, rfl, h1, h2⟩ := decls_shape P _ d hd
      obtain ⟨j', B', rfl, h1', h2'⟩ := decls_shape Q _ d' hd'
      simp only [fname_fnD, Option.some.injEq] at he
      have := fnm_inj he; omega
    · intro a ha b hb e
      subst e
      simp only [List.map_cons, List.map_nil, List.mem_singleton] at hb
      subst hb
      simp only [List.mem_append] at ha
      rcases ha with ha | ha <;>
      · obtain ⟨d, hd, he⟩ := List.mem_map.1 ha
        first
          | (obtain ⟨j, B, rfl, h1, h2⟩ := decls_shape P _ d hd
             simp only [rootD, fname_fnD, Option.some.injEq] at he
             have := fnm_inj he; omega)
          | (obtain ⟨j, B, rfl, h1, h2⟩ := decls_shape Q _ d hd
             simp only [rootD, fname_fnD, Option.some.injEq] at he
             have := fnm_inj he; omega)
  | .loop x P, o => by
    simp only [decls, List.map_append, List.nodup_append]
    refine ⟨decls_names P _, by simp, ?_⟩
    intro a ha b hb e
    subst e
    simp only [List.map_cons, List.map_nil, List.mem_singleton] at hb
    subst hb
    obtain ⟨d, hd, he⟩ := List.mem_map.1 ha
    obtain ⟨j, B, rfl, h1, h2⟩ := decls_shape P _ d hd
    simp only [rootD, fname_fnD, Option.some.injEq] at he
    have := fnm_inj he; omega

theorem nodup_map_inj {α β : Type} {f : α → β} : ∀ {l : List α}, (l.map f).Nodup →
    ∀ {a b : α}, a ∈ l → b ∈ l → f a = f b → a = b
  | [], _, _, _, ha, _, _ => nomatch ha
  | c :: l, h, a, b, ha, hb, e => by
    simp only [List.map_cons, List.nodup_cons, List.mem_map] at h
    cases ha with
    | head =>
      cases hb with
      | head => rfl
      | tail _ hb => exact absurd ⟨b, hb, e.symm⟩ h.1
    | tail _ ha =>
      cases hb with
      | head => exact absurd ⟨a, ha, e⟩ h.1
      | tail _ hb => exact nodup_map_inj h.2 ha hb e

/-- The declarations of the program. -/
abbrev pdecls (P : LoopProg k) : List (Decl S4) := structD k :: decls P 0

theorem item_decls_map : ∀ l : List (Decl S4), Item.decls (l.map .decl) = l
  | [] => rfl
  | d :: l => by simp [Item.decls, item_decls_map l]

theorem item_tests_map : ∀ l : List (Decl S4), Item.tests (l.map .decl) = []
  | [] => rfl
  | d :: l => by simp [Item.tests, item_tests_map l]

theorem prog_decls (P : LoopProg k) : (prog P).decls = pdecls P := by
  simp [prog, Program.decls, Item.decls, item_decls_map]

/-- What the program declares: the struct, and functions `fnD j B`. -/
theorem pdecls_shape (P : LoopProg k) {d : Decl S4} (hd : d ∈ pdecls P) :
    d = structD k ∨ ∃ j B, d = fnD j B := by
  rcases List.mem_cons.1 hd with rfl | hd
  · exact .inl rfl
  · obtain ⟨j, B, rfl, -⟩ := decls_shape P 0 d hd
    exact .inr ⟨j, B, rfl⟩

theorem pdecls_names (P : LoopProg k) : ((pdecls P).map Decl.fname).Nodup := by
  simp only [pdecls, List.map_cons, List.nodup_cons]
  refine ⟨?_, decls_names P 0⟩
  intro h
  obtain ⟨d, hd, he⟩ := List.mem_map.1 h
  obtain ⟨j, B, rfl, -⟩ := decls_shape P 0 d hd
  simp [fnD, structD, Decl.fname] at he

/-- Two functions of one name in the program are one. -/
theorem func_uniq (P : LoopProg k) {τ τ' : Ty S4} {f : Name} {ps ps' : List (Param S4)}
    {B B' : Body S4} (h : Decl.func none τ f ps B ∈ pdecls P)
    (h' : Decl.func none τ' f ps' B' ∈ pdecls P) : τ = τ' ∧ ps = ps' ∧ B = B' := by
  have := nodup_map_inj (pdecls_names P) h h' rfl
  simp only [Decl.func.injEq] at this
  exact ⟨this.2.1, this.2.2.2.1, this.2.2.2.2⟩

theorem no_template (P : LoopProg k) {h : Header S4} {τ : Ty S4} {f : Name}
    {ps : List (Param S4)} {B : Body S4} : Decl.func (some h) τ f ps B ∉ pdecls P := by
  intro hm
  rcases pdecls_shape P hm with e | ⟨j, B, e⟩ <;> simp [structD, fnD] at e

theorem struct_inv (P : LoopProg k) {h : Option (Header S4)} {O : Name}
    {fs : List (Ty S4 × Name)} {c : Option (CallOp S4)} (hm : Decl.struct h O fs c ∈ pdecls P) :
    h = none ∧ O = "S" ∧ fs = sFields k ∧ c = none := by
  rcases pdecls_shape P hm with e | ⟨j, B, e⟩
  · simp only [structD, Decl.struct.injEq] at e; exact e
  · simp [fnD] at e

theorem no_concept (P : LoopProg k) {αs : List Name} {C : Name} {Qs : List (Constr S4)} :
    Decl.concept αs C Qs ∉ pdecls P := by
  intro hm
  rcases pdecls_shape P hm with e | ⟨j, B, e⟩ <;> simp [structD, fnD] at e

/-! ## The static rules -/

section Static
variable {Pf : List (Decl S4)}

theorem tyOK_S (hS : structD k ∈ Pf) : TyOK Pf [] tS := TyOK.str (fs := sFields k) (c := none) hS

theorem typed_rd {Δ : List (Constr S4)} {Γ : Ctx S4} {v : Name} (hS : structD k ∈ Pf)
    (hv : Γ.lookup v = some tS) (x : Fin k) : Typed Pf Δ Γ (rd x (var v)) tSize :=
  Typed.T_Mem (fs := sFields k) (c := none) (.T_Var hv) hS (fieldTy_S x)

theorem typed_setE {Δ : List (Constr S4)} {Γ : Ctx S4} (hS : structD k ∈ Pf)
    (hv : Γ.lookup "s" = some tS) (x : Fin k) {a : Expr S4} (ha : Typed Pf Δ Γ a tSize) :
    Typed Pf Δ Γ (setE x a) tS := by
  refine Typed.T_Agg (fs := sFields k) (c := none) hS ?_
  rw [sFields_tys]
  refine ofFn_ind2 (TArgs Pf Δ Γ) (fun e τ => Typed Pf Δ Γ e τ) .nil
    (fun _ _ _ _ h1 h2 => .cons h1 h2) _ _ (fun j => ?_)
  split
  · exact ha
  · exact typed_rd hS hv j

theorem typed_callF {Δ : List (Constr S4)} {Γ : Ctx S4} {j : Nat} {B : Body S4} {e : Expr S4}
    (hf : fnD j B ∈ Pf) (he : Typed Pf Δ Γ e tS) : Typed Pf Δ Γ (callF j e) tS :=
  Typed.T_Call hf rfl (.cons he .nil)

theorem declOK_fn {j : Nat} {B : Body S4} (hS : structD k ∈ Pf)
    (hB : TBody Pf [] [("s", tS)] B tS) : DeclOK Pf (fnD j B) :=
  DeclOK.D_Fun (fa_cons (tyOK_S hS) fa_nil) (tyOK_S hS) hB

end Static

theorem itemsOK_append : ∀ (l₁ l₂ pre : List (Decl S4)), ItemsOK pre (l₁.map .decl) →
    ItemsOK (pre ++ l₁) (l₂.map .decl) → ItemsOK pre ((l₁ ++ l₂).map .decl)
  | [], _, pre, _, h => by simpa using h
  | d :: l, l₂, pre, h1, h2 => by
    simp only [List.cons_append, List.map_cons, ItemsOK] at h1 ⊢
    exact ⟨h1.1, itemsOK_append l l₂ _ h1.2 (by simpa using h2)⟩

theorem itemsOK_one {pre : List (Decl S4)} {d : Decl S4} (h : DeclOK pre d) :
    ItemsOK pre ([d].map .decl) := ⟨h, trivial⟩

/-- **The functions of every program are ok**, after any declarations that
hold the struct. -/
theorem items_ok : ∀ (P : LoopProg k) (o : Nat) (pre : List (Decl S4)), structD k ∈ pre →
    ItemsOK pre ((decls P o).map .decl)
  | .zero x, o, pre, hS => itemsOK_one (declOK_fn hS
      (.T_Return (typed_setE hS rfl x (.T_Const rfl))))
  | .copy x y, o, pre, hS => itemsOK_one (declOK_fn hS
      (.T_Return (typed_setE hS rfl x (typed_rd hS rfl y))))
  | .succ x, o, pre, hS => itemsOK_one (declOK_fn hS
      (.T_Return (typed_setE hS rfl x (.T_Op rfl (typed_rd hS rfl x) (.T_Const rfl)))))
  | .seq P Q, o, pre, hS => by
    simp only [decls]
    refine itemsOK_append _ _ _ (itemsOK_append _ _ _ (items_ok P _ pre hS)
      (items_ok Q _ _ (List.mem_append_left _ hS))) (itemsOK_one ?_)
    have hS' : structD k ∈ pre ++ (decls P (o + 1) ++ decls Q (o + 1 + size P)) :=
      List.mem_append_left _ hS
    have hQ : rootD Q (o + 1 + size P) ∈ pre ++ (decls P (o + 1) ++ decls Q (o + 1 + size P)) :=
      List.mem_append_right _ (List.mem_append_right _ (rootD_mem Q _))
    have hP : rootD P (o + 1) ∈ pre ++ (decls P (o + 1) ++ decls Q (o + 1 + size P)) :=
      List.mem_append_right _ (List.mem_append_left _ (rootD_mem P _))
    exact declOK_fn hS' (.T_Return (typed_callF hQ (typed_callF hP (.T_Var rfl))))
  | .loop x P, o, pre, hS => by
    simp only [decls]
    refine itemsOK_append _ _ _ (items_ok P _ pre hS) (itemsOK_one ?_)
    have hS' : structD k ∈ pre ++ decls P (o + 1) := List.mem_append_left _ hS
    have hP : rootD P (o + 1) ∈ pre ++ decls P (o + 1) := List.mem_append_right _ (rootD_mem P _)
    exact declOK_fn hS' (.T_Decl (typed_rd hS' rfl x) (.T_Decl (.T_Var rfl)
      (.T_Loop rfl rfl (.T_Assign (typed_callF hP (.T_Var rfl))))))

theorem prog_ok (P : LoopProg k) : (prog P).ok := by
  refine ⟨DeclOK.D_Struct (fun f hf => ?_) CallOK.none, items_ok P 0 _ (List.Mem.head _)⟩
  obtain ⟨j, rfl⟩ := List.mem_ofFn.1 hf
  exact TyOK.atom

/-! ## The conditions of Table `tab:kernel-conditions` -/

theorem setE_guarded (x : Fin k) {a : Expr S4} (ha : a.Guarded []) : (setE x a).Guarded [] := by
  simp only [setE, Expr.Guarded]
  refine ofFn_ind1 (Expr.GuardedL []) (Expr.Guarded []) trivial
    (fun _ _ h1 h2 => ⟨h1, h2⟩) _ (fun j => ?_)
  split
  · exact ha
  · simp [rd, Expr.Guarded]

theorem setE_sat (P : List (Decl S4)) (x : Fin k) {a : Expr S4} (ha : a.Sat P) :
    (setE x a).Sat P := by
  simp only [setE, Expr.Sat]
  refine ofFn_ind1 (Expr.SatL P) (Expr.Sat P) trivial (fun _ _ h1 h2 => ⟨h1, h2⟩) _ (fun j => ?_)
  split
  · exact ha
  · simp [rd, Expr.Sat]

theorem body_cond : ∀ (P : LoopProg k) (o : Nat), (body P o).Cond []
  | .zero x, _ => setE_guarded x trivial
  | .copy x y, _ => setE_guarded x (by simp [rd, Expr.Guarded])
  | .succ x, _ => setE_guarded x (by simp [rd, Expr.Guarded])
  | .seq _ _, _ => by simp [body, Body.Cond, callF, Expr.Guarded, Expr.GuardedL]
  | .loop _ _, _ => by
    simp [body, Body.Cond, callF, rd, Expr.Guarded, Expr.GuardedL, Step.Guarded]

theorem body_sat (Pf : List (Decl S4)) : ∀ (P : LoopProg k) (o : Nat), (body P o).Sat Pf
  | .zero x, _ => setE_sat Pf x trivial
  | .copy x y, _ => setE_sat Pf x (by simp [rd, Expr.Sat])
  | .succ x, _ => setE_sat Pf x (by simp [rd, Expr.Sat])
  | .seq _ _, _ => by simp [body, Body.Sat, callF, Expr.Sat, Expr.SatL]
  | .loop _ _, _ => by simp [body, Body.Sat, callF, rd, Expr.Sat, Expr.SatL, Step.Sat]

theorem body_fresh : ∀ (P : LoopProg k) (o : Nat), (body P o).Fresh ["s"]
  | .zero _, _ => trivial
  | .copy _ _, _ => trivial
  | .succ _, _ => trivial
  | .seq _ _, _ => trivial
  | .loop _ _, _ => by simp [body, Body.Fresh]

/-- Each declaration of the program is a function of a body of the
translation, or the struct. -/
theorem pdecls_body (P : LoopProg k) {d : Decl S4} (hd : d ∈ pdecls P) :
    d = structD k ∨ ∃ (Q : LoopProg k) (j : Nat), d = rootD Q j := by
  rcases List.mem_cons.1 hd with rfl | hd
  · exact .inl rfl
  · exact .inr (decls_bodies P 0 d hd)
where
  decls_bodies : ∀ (P : LoopProg k) (o : Nat), ∀ d ∈ decls P o, ∃ (Q : LoopProg k) (j : Nat),
      d = rootD Q j
    | .zero _, o, d, hd => by simp only [decls, List.mem_singleton] at hd; exact ⟨_, _, hd⟩
    | .copy _ _, o, d, hd => by simp only [decls, List.mem_singleton] at hd; exact ⟨_, _, hd⟩
    | .succ _, o, d, hd => by simp only [decls, List.mem_singleton] at hd; exact ⟨_, _, hd⟩
    | .seq P Q, o, d, hd => by
      simp only [decls, List.mem_append, List.mem_singleton] at hd
      rcases hd with (hd | hd) | hd
      · exact decls_bodies P _ d hd
      · exact decls_bodies Q _ d hd
      · exact ⟨_, _, hd⟩
    | .loop x P, o, d, hd => by
      simp only [decls, List.mem_append, List.mem_singleton] at hd
      rcases hd with hd | hd
      · exact decls_bodies P _ d hd
      · exact ⟨_, _, hd⟩

theorem itemsSat_map : ∀ (l pre : List (Decl S4)), (∀ d ∈ l, ∀ P, d.Sat P) →
    ItemsSat pre (l.map .decl)
  | [], _, _ => trivial
  | d :: l, _, h => ⟨h d (List.Mem.head _) _,
      itemsSat_map l _ (fun d' hd' => h d' (List.Mem.tail _ hd'))⟩

theorem itemsReq_map : ∀ (l pre : List (Decl S4)), (∀ d ∈ pre ++ l, d.reqCalls = []) →
    ItemsReq pre (l.map .decl)
  | [], _, _ => trivial
  | d :: l, pre, h => by
    refine ⟨?_, ?_, itemsReq_map l (pre ++ [d]) (fun e he => h e (by simpa using he))⟩
    · rw [h d (by simp)]; intro g hg; nomatch hg
    · intro g _ e he hg
      rw [h e (List.mem_append_left _ he)] at hg
      nomatch hg

theorem reqCalls_nil (P : LoopProg k) {d : Decl S4} (hd : d ∈ pdecls P) : d.reqCalls = [] := by
  rcases pdecls_shape P hd with rfl | ⟨j, B, rfl⟩ <;> rfl

/-! ## The rows of clause 2b: one function of each name -/

theorem loop_coherent (P : LoopProg k) : Coherent (pdecls P) := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne
  rcases h1 with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, _, _⟩
  · rcases h2 with ⟨τ', hm', _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm', _, _⟩
    · obtain ⟨-, rfl, rfl⟩ := func_uniq P hm hm'
      exact absurd rfl hne
    · exact absurd hm' (no_template P)
  · exact absurd hm (no_template P)

theorem loop_coherentSq (P : LoopProg k) : CoherentSq (pdecls P) := by
  intro f θ₁ ps₁ τ₁ B₁ θ₂ ps₂ τ₂ B₂ h1 h2 _ hne
  rcases h1 with ⟨hm, rfl⟩ | ⟨_, _, _, _, _, hm, _⟩
  · rcases h2 with ⟨hm', rfl⟩ | ⟨_, _, _, _, _, hm', _⟩
    · exact absurd (by rw [(func_uniq P hm hm').2.1]) hne
    · exact absurd hm' (no_template P)
  · exact absurd hm (no_template P)

theorem loop_oneType (P : LoopProg k) : OneType (pdecls P) := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm, _⟩ | ⟨_, _, _, _, _, _, hm, _⟩
  · rcases h2 with ⟨_, _, hm', _⟩ | ⟨_, _, _, _, _, _, hm', _⟩
    · exact (func_uniq P hm hm').1
    · exact absurd hm' (no_template P)
  · exact absurd hm (no_template P)

theorem loop_oneBest (P : LoopProg k) : OneBest (funFirst (pdecls P)) := by
  refine oneBest_of_subsingleton _ (fun {f ts c c'} h h' => ?_)
  obtain ⟨d, σs⟩ := c
  obtain ⟨d', σs'⟩ := c'
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, _⟩⟩ := h
  · obtain ⟨hm', ⟨τ', ps', B', rfl, rfl, _⟩ | ⟨hd, τ', ps', B', rfl, _⟩⟩ := h'
    · obtain ⟨rfl, rfl, rfl⟩ := func_uniq P hm hm'
      rfl
    · exact absurd hm' (no_template P)
  · exact absurd hm (no_template P)

theorem loop_unique (P : LoopProg k) : Unique3 (pdecls P) := by
  constructor
  · intro h h' O fs fs' c c' h1 h2
    obtain ⟨rfl, rfl, rfl, rfl⟩ := struct_inv P h1
    obtain ⟨rfl, -, rfl, rfl⟩ := struct_inv P h2
    exact ⟨rfl, rfl, rfl⟩
  · intro αs αs' C Qs Qs' h1
    exact absurd h1 (no_concept P)

theorem loop_oneReq (P : LoopProg k) :
    ∀ d ∈ pdecls P, ∀ h, d.header = some h → OneReq (pdecls P) h.reqs := by
  intro d hd h hh
  rcases pdecls_shape P hd with rfl | ⟨j, B, rfl⟩ <;> simp [structD, fnD, Decl.header] at hh

/-- **Theorem (admitted).**  For every LOOP program `P`, the program `prog P`
of FJlt is admitted, at the ranking `funFirst`. -/
theorem loop_admitted (P : LoopProg k) : (prog P).admitted (funFirst (prog P).decls) := by
  have hd := prog_decls P
  have hsat : ∀ d ∈ pdecls P, ∀ Pf, d.Sat Pf := by
    intro d hd Pf
    rcases pdecls_body P hd with rfl | ⟨Q, j, rfl⟩
    · trivial
    · exact body_sat Pf Q j
  refine ⟨prog_ok P, ?_, ?_, ?_, itemsSat_map (pdecls P) [] hsat, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · rw [hd]; intro d hd'
    rcases pdecls_body P hd' with rfl | ⟨Q, j, rfl⟩
    · trivial
    · exact body_cond Q j
  · intro t ht
    rw [show (prog P).items = (pdecls P).map .decl from rfl, item_tests_map] at ht
    nomatch ht
  · rw [hd]; intro d hd'
    rcases pdecls_body P hd' with rfl | ⟨Q, j, rfl⟩
    · trivial
    · exact body_fresh Q j
  · rw [hd]; intro d hd'
    rcases pdecls_shape P hd' with rfl | ⟨j, B, rfl⟩ <;> trivial
  · exact itemsReq_map (pdecls P) [] (fun d h => reqCalls_nil P (by simpa using h))
  · rw [hd]; intro d hd' g _ hg
    rw [reqCalls_nil P hd'] at hg; nomatch hg
  · rw [hd]; exact loop_unique P
  · rw [hd]; exact loop_oneBest P
  · rw [hd]; exact loop_oneType P
  · rw [hd]; exact loop_oneReq P
  · rw [hd]; exact loop_coherent P
  · rw [hd]; exact loop_coherentSq P

/-! ## The value of the program -/

section Dynamic
variable {Pf : List (Decl S4)}

theorem sval_getElem (σ : Fin k → BitVec 64) (x : Fin k) :
    (List.ofFn fun j => (Value.atom (Four.V.size (σ j)) : Value S4))[x.val]? =
      some (.atom (.size (σ x))) := by
  simp

theorem eval_rd {η : Env S4} {v : Name} {σ : Fin k → BitVec 64} (hS : structD k ∈ Pf)
    (hv : η.lookup v = some (sval σ)) (x : Fin k) :
    Eval Pf η (rd x (var v)) (.atom (.size (σ x))) :=
  Eval.E_Mem (fs := sFields k) (c := none) (h := none) (.E_Var hv) rfl hS (fieldIdx_S x)
    (sval_getElem σ x)

theorem eval_setE {σ : Fin k → BitVec 64} (hS : structD k ∈ Pf) (x : Fin k) {a : Expr S4}
    {b : BitVec 64} (ha : Eval Pf [("s", sval σ)] a (.atom (.size b))) :
    Eval Pf [("s", sval σ)] (setE x a) (sval (upd σ x b)) := by
  refine Eval.E_Agg (ofFn_ind2 (EArgs Pf [("s", sval σ)]) (Eval Pf [("s", sval σ)]) .nil
    (fun _ _ _ _ h1 h2 => .cons h1 h2) _ _ (fun j => ?_))
  by_cases h : j = x
  · subst h; simpa [upd] using ha
  · simpa [upd, h] using eval_rd hS rfl j

/-- **The body of the function of `P` computes `runW 64 P`**, wherever the
struct and the functions of `P` are declared. -/
theorem eval_body : ∀ (P : LoopProg k) (o : Nat), structD k ∈ Pf → (∀ d ∈ decls P o, d ∈ Pf) →
    ∀ σ : Fin k → BitVec 64,
      EBody Pf (bindParams [val tS "s"] [sval σ]) (body P o) (sval (runW 64 P σ))
  | .zero x, _, hS, _, σ => .E_Return (eval_setE hS x .E_Const)
  | .copy x y, _, hS, _, σ => .E_Return (eval_setE hS x (eval_rd hS rfl y))
  | .succ x, _, hS, _, σ => .E_Return (eval_setE hS x (.E_Op (eval_rd hS rfl x) .E_Const rfl))
  | .seq P Q, o, hS, hD, σ => by
    have hP : rootD P (o + 1) ∈ Pf := hD _ (by simp [decls, rootD_mem])
    have hQ : rootD Q (o + 1 + size P) ∈ Pf := hD _ (by simp [decls, rootD_mem])
    have eP := eval_body P (o + 1) hS (fun d h => hD d (by simp [decls, h])) σ
    have eQ := eval_body Q (o + 1 + size P) hS (fun d h => hD d (by simp [decls, h])) (runW 64 P σ)
    exact .E_Return (.E_Call hQ rfl (.cons (.E_Call hP rfl (.cons (.E_Var rfl) .nil) eP) .nil) eQ)
  | .loop x P, o, hS, hD, σ => by
    have hP : rootD P (o + 1) ∈ Pf := hD _ (by simp [decls, rootD_mem])
    have eP := fun τ => eval_body P (o + 1) hS (fun d h => hD d (by simp [decls, h])) τ
    refine .E_Decl (eval_rd hS rfl x) (.E_Decl (.E_Var rfl)
      (.E_Loop (c := (Four.V.size (σ x) : S4.V)) (w := fun m => sval (Nat.repeat (runW 64 P) m σ)) rfl rfl
        (fun m _ => .E_Assign (.E_Call hP rfl (.cons (.E_Var rfl) .nil) (eP _))) rfl))

end Dynamic

theorem eargs_consts {Pf : List (Decl S4)} {η : Env S4} : ∀ {n : Nat} (f : Fin n → BitVec 64)
    {vs : List (Value S4)}, EArgs Pf η (List.ofFn fun j => .const (.size (f j))) vs →
    vs = List.ofFn fun j => .atom (.size (f j))
  | 0, _, vs, h => by
    simp only [List.ofFn_zero] at h ⊢
    cases h; rfl
  | n + 1, f, vs, h => by
    rw [List.ofFn_succ] at h ⊢
    cases h with
    | cons he hs =>
      cases he
      rw [eargs_consts (fun j => f j.succ) hs]

theorem vtys_sval {Pf : List (Decl S4)} (hS : structD k ∈ Pf) (σ : Fin k → BitVec 64) :
    VTy Pf (sval σ) tS := by
  refine VTy.tuple (fs := sFields k) (c := none) hS ?_
  rw [sFields_tys]
  exact ofFn_ind2 (VTys Pf) (VTy Pf) .nil (fun _ _ _ _ h1 h2 => .cons h1 h2) _ _
    (fun _ => .atom rfl)

theorem eval_sexp {Pf : List (Decl S4)} {η : Env S4} (σ : Fin k → BitVec 64) :
    Eval Pf η (sexp σ) (sval σ) :=
  Eval.E_Agg (ofFn_ind2 (EArgs Pf η) (Eval Pf η) .nil (fun _ _ _ _ h1 h2 => .cons h1 h2)
    (fun j => (Expr.const (Four.V.size (σ j)) : Expr S4))
    (fun j => (Value.atom (Four.V.size (σ j)) : Value S4)) (fun _ => .E_Const))

theorem structD_mem (P : LoopProg k) : structD k ∈ (prog P).decls := by
  rw [prog_decls]; exact List.Mem.head _

theorem rootD_mem_prog (P : LoopProg k) : rootD P 0 ∈ (prog P).decls := by
  rw [prog_decls]; exact List.Mem.tail _ (rootD_mem P 0)

theorem decls_sub (P : LoopProg k) : ∀ d ∈ decls P 0, d ∈ (prog P).decls := by
  intro d hd; rw [prog_decls]; exact List.Mem.tail _ hd

/-- **Theorem (value).**  For every LOOP program `P` and every state `σ` of
`size_t` words, the call `f0(S{σ0, …, σ(k-1)})` in `prog P` evaluates to the
struct of `runW 64 P σ`, and to nothing else. -/
theorem loop_eval (P : LoopProg k) (σ : Fin k → BitVec 64) :
    Eval (prog P).decls [] (callF 0 (sexp σ)) (sval (runW 64 P σ)) ∧
      ∀ v, Eval (prog P).decls [] (callF 0 (sexp σ)) v → v = sval (runW 64 P σ) := by
  have hB := eval_body P 0 (structD_mem P) (decls_sub P) σ
  refine ⟨.E_Call (rootD_mem_prog P) rfl (.cons (eval_sexp σ) .nil) hB, fun v h => ?_⟩
  obtain ⟨u, -, -, hu⟩ := functions_total (prog P) (loop_admitted P) (rootD_mem_prog P) [sval σ]
    (.cons (vtys_sval (structD_mem P) σ) .nil)
  have e1 := hu _ hB
  cases h with
  | E_Call hd _ hargs hb =>
    obtain ⟨-, rfl, rfl⟩ := func_uniq P (by rw [← prog_decls]; exact hd)
      (by rw [← prog_decls]; exact rootD_mem_prog P)
    cases hargs with
    | cons he hn =>
      cases hn
      cases he with
      | E_Agg hs =>
        rw [eargs_consts σ hs] at hb
        rw [hu _ hb, e1]
  | E_Use hd _ _ _ _ =>
    exact absurd (by rw [← prog_decls]; exact hd) (no_template P)

/-- **Corollary (the value of the LOOP program).**  Where every loop count
fits in 64 bits on entry to its loop (`CountsFit 64`), the call of `f0` at the
wrapped state evaluates to the wrapped value of `P` over the naturals, and to
nothing else. -/
theorem loop_value (P : LoopProg k) (σ : Fin k → Nat) (h : CountsFit 64 P σ) :
    Eval (prog P).decls [] (callF 0 (sexp (wrap 64 σ))) (sval (wrap 64 (runN P σ))) ∧
      ∀ v, Eval (prog P).decls [] (callF 0 (sexp (wrap 64 σ))) v →
        v = sval (wrap 64 (runN P σ)) := by
  rw [← runW_wrap 64 P σ h]
  exact loop_eval P (wrap 64 σ)

/-! ## Agreement with the image in System F -/

theorem decls_last : ∀ (P : LoopProg k) (o : Nat), ∃ L, decls P o = L ++ [rootD P o]
  | .zero _, _ => ⟨[], rfl⟩
  | .copy _ _, _ => ⟨[], rfl⟩
  | .succ _, _ => ⟨[], rfl⟩
  | .seq _ _, _ => ⟨_, rfl⟩
  | .loop _ _, _ => ⟨_, rfl⟩

theorem rootD_index (P : LoopProg k) : ∃ i : Nat, (prog P).decls[i]? = some (rootD P 0) := by
  obtain ⟨L, hL⟩ := decls_last P 0
  refine ⟨L.length + 1, ?_⟩
  rw [prog_decls, pdecls, hL]
  simp

/-- **Agreement.**  For every target `T` of `Jlt.Agreement` (an untyped
System F with constants and its laws), the image of the call of `f0`, the
place `i` of `f0` applied to the image of the struct of `σ`, evaluates to the
image of the struct of `runW 64 P σ` and to nothing else, and so does the
closed term of the program's let chain. -/
theorem loop_agreement (T : Target S4) (P : LoopProg k) (σ : Fin k → BitVec 64) :
    ∃ (i : Nat) (tds : List (Tm S4)), DTrs (prog P).decls tds ∧
      (prog P).decls[i]? = some (rootD P 0) ∧
      (∀ w, T.ev (genv tds) (.app (.var (.glob i)) [vtm (sval σ)]) w ↔
        w = vimg (sval (runW 64 P σ))) ∧
      T.ev [] (letChain 0 tds (.app (.var (.glob i)) [vtm (sval σ)])) (vimg (sval (runW 64 P σ))) := by
  have had := loop_admitted P
  obtain ⟨tds, hD⟩ := DTrs.ex (items_decls (prog P).items [] had.ok)
  obtain ⟨i, hi⟩ := rootD_index P
  obtain ⟨v, hb, hu, hev, hlet⟩ := call_agreement T (prog P) had hD
    (τ := tS) (f := fnm 0) (ps := [val tS "s"]) (B := body P 0) hi (vs := [sval σ]) (.cons (vtys_sval (structD_mem P) σ) .nil)
  have e := hu _ (eval_body P 0 (structD_mem P) (decls_sub P) σ)
  rw [← e] at hev hlet
  exact ⟨i, tds, hD, hi, hev, hlet⟩

/-! ## An example: multiplication by nested loops

`v2 := 0; LOOP v0 DO LOOP v1 DO v2 := v2 + 1 END END`, numbered
`f0` (the sequence), `f1` (`v2 := 0`), `f2` (the outer loop), `f3` (the
inner loop), `f4` (`v2 := v2 + 1`), and declared in the order
`f1, f4, f3, f2, f0`:

```cpp
struct S { size_t v0; size_t v1; size_t v2; };
constexpr S f1(S s) { return S{s.v0, s.v1, 0uz}; }
constexpr S f4(S s) { return S{s.v0, s.v1, s.v2 + 1uz}; }
constexpr S f3(S s) { size_t n = s.v1; S t = s; for (size_t i = 0; i < n; ++i) t = f4(t); return t; }
constexpr S f2(S s) { size_t n = s.v0; S t = s; for (size_t i = 0; i < n; ++i) t = f3(t); return t; }
constexpr S f0(S s) { return f2(f1(s)); }
static_assert(f0(S{6uz, 7uz, 5uz}).v2 == 42uz);
```
-/

/-- `v2 := 0; LOOP v0 DO LOOP v1 DO v2 := v2 + 1 END END` -/
def mulP : LoopProg 3 := .seq (.zero 2) (.loop 0 (.loop 1 (.succ 2)))

/-- The state `(a, b, c)`. -/
def st3 {α : Type} (a b c : α) : Fin 3 → α := fun j => if j = 0 then a else if j = 1 then b else c

theorem mulP_names : (prog mulP).decls.map Decl.fname =
    [none, some "f1", some "f4", some "f3", some "f2", some "f0"] := by decide

theorem mulP_admitted : (prog mulP).admitted (funFirst (prog mulP).decls) := loop_admitted mulP

/-- `f0(S{6uz, 7uz, 5uz})` is `S{6uz, 7uz, 42uz}`, and nothing else. -/
theorem mulP_eval :
    Eval (prog mulP).decls [] (callF 0 (sexp (st3 6#64 7#64 5#64))) (sval (st3 6#64 7#64 42#64)) ∧
      ∀ v, Eval (prog mulP).decls [] (callF 0 (sexp (st3 6#64 7#64 5#64))) v →
        v = sval (st3 6#64 7#64 42#64) := by
  have e : runW 64 mulP (st3 6#64 7#64 5#64) = st3 6#64 7#64 42#64 := by
    funext j; revert j; decide
  rw [← e]
  exact loop_eval mulP _

/-- Over the naturals, the program multiplies. -/
theorem mulP_runN (a b c : Nat) : runN mulP (st3 a b c) 2 = a * b := by
  have inner : ∀ (σ : Fin 3 → Nat) (m : Nat),
      Nat.repeat (runN (.succ 2)) m σ = upd σ 2 (σ 2 + m) := by
    intro σ m
    induction m with
    | zero => funext j; simp [Nat.repeat, upd]; intro h; rw [h]
    | succ m ih =>
      show runN (.succ 2) (Nat.repeat (runN (.succ 2)) m σ) = _
      rw [ih]
      funext j; simp only [runN, upd]; split <;> simp_all; omega
  have outer : ∀ (σ : Fin 3 → Nat) (m : Nat),
      Nat.repeat (runN (.loop 1 (.succ 2))) m σ = upd σ 2 (σ 2 + m * σ 1) := by
    intro σ m
    induction m with
    | zero => funext j; simp [Nat.repeat, upd]; intro h; rw [h]
    | succ m ih =>
      show runN (.loop 1 (.succ 2)) (Nat.repeat (runN (.loop 1 (.succ 2))) m σ) = _
      rw [ih]
      show Nat.repeat (runN (.succ 2)) _ _ = _
      rw [inner]
      funext j; simp only [upd]; split <;> simp_all [Nat.succ_mul]; omega
  show runN (.loop 0 (.loop 1 (.succ 2))) (runN (.zero 2) (st3 a b c)) 2 = a * b
  show Nat.repeat (runN (.loop 1 (.succ 2))) _ _ 2 = _
  rw [outer]
  simp [upd, st3, runN]

end Loop

end Jlt.Featherweight
