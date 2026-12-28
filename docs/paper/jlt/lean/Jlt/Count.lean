import Jlt.Local

/-!
# The counted loop over an unsigned counter, with nothing left to grant

A standard side with bytes, an unsigned counter of `w` bits (`size_t` at
`w = 64`) and truth values.  `counter` proves `Local.Counter` of it from the
standard's own rules, and the worked instance runs

```cpp
constexpr byte flip(const byte& x) { return ~x; }
constexpr byte times_flip(byte x, const size_t n) {
  for (size_t i = 0; i < n; ++i) x = flip(x);
  return x; }
static_assert(times_flip(0_b, 2) == 0_b);
```

with no hypothesis left (`times_flip_test`), and `times_flip_parity`: the
value is `x` at every even count and `~x` at every odd one, the content of the
overload of Listing 4 that replaces the loop by a parity test.
-/

set_option autoImplicit false

namespace Jlt.Count

open Jlt.Templates Jlt.Local

/-- Forms: a byte literal, `~` and `==` at bytes; a counter literal, `<`,
`++`, `~` and `==` at counters (the last two for `Jlt.Generic`). -/
inductive Form where
  | blit : BitVec 8 → Form
  | compl : Form
  | beq : Form
  | lit : Nat → Form
  | lt : Form
  | inc : Form
  | scompl : Form
  | seq : Form

def sig : Sig where
  Form := Form
  arity
    | .blit _ => 0
    | .compl => 1
    | .beq => 2
    | .lit _ => 0
    | .lt => 2
    | .inc => 1
    | .scompl => 1
    | .seq => 2

inductive Val (w : Nat) where
  | byte : BitVec 8 → Val w
  | size : BitVec w → Val w
  | truth : Bool → Val w

/-- The standard's side.  A counter is the base-2 representation of a number,
"each coefficient x_i is either 0 or 1" ([basic.fundamental]/5), and "arithmetic
for the unsigned type is performed modulo 2^N" ([basic.fundamental]/2): `BitVec
w`.  `++x` "is equivalent to x+=1" ([expr.pre.incr]/1), and `E1 op= E2` "is
equivalent to E1 = E1 op E2 except that E1 is evaluated only once"
([expr.ass]/6): `++` adds 1 modulo `2^w`.  `<` "shall yield true if the
specified relationship is true and false if it is false" ([expr.rel]/6), on the
values of the operands, the numbers the vectors denote.  Counter and bound have
the same unsigned type and the bound is `const`, so `i < n` converts nothing.
A counter counts the number it denotes; index `i` is the vector of `i`. -/
abbrev std (w : Nat) : Std sig where
  Val := Val w
  op
    | .blit b, _ => some (.byte b)
    | .compl, vs => match vs ⟨0, by decide⟩ with
      | .byte x => some (.byte (Machine.compl x))
      | _ => none
    | .beq, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .byte x, .byte y => some (.truth (decide (x = y)))
      | _, _ => none
    | .lit k, _ => some (.size (BitVec.ofNat w k))
    | .lt, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.truth (decide (a.toNat < b.toNat)))
      | _, _ => none
    | .inc, vs => match vs ⟨0, by decide⟩ with
      | .size a => some (.size (a + 1))
      | _ => none
    | .scompl, vs => match vs ⟨0, by decide⟩ with
      | .size a => some (.size (~~~a))
      | _ => none
    | .seq, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.truth (decide (a = b)))
      | _, _ => none
  truth
    | .truth b => some b
    | _ => none
  count
    | .size a => some a.toNat
    | _ => none
  index i := .size (BitVec.ofNat w i)

/-- `Counter` from the standard's rules.  `<` is asked only at `i ≤ m`, where
`m` is the number the bound denotes, so `i < 2^w` and the index denotes `i`. -/
theorem counter (w : Nat) : Counter (std w) Form.lt Form.inc where
  lt i m c hc hi := by
    cases c with
    | size a =>
      simp only [Option.some.injEq] at hc
      refine ⟨.truth (decide ((BitVec.ofNat w i).toNat < a.toNat)), rfl, ?_⟩
      have : (BitVec.ofNat w i).toNat = i := by
        rw [BitVec.toNat_ofNat]; exact Nat.mod_eq_of_lt (by have := a.isLt; omega)
      simp [this, hc]
    | _ => simp at hc
  inc i := by
    simp only [std, Option.some.injEq, Val.size.injEq]
    apply BitVec.eq_of_toNat_eq
    simp [BitVec.toNat_add, Nat.add_mod]

/-- What makes the loop safe: `++i` runs only where `i < n` held, so `i + 1` is
at most the number `n` denotes, below `2^w`, and the increment does not wrap. -/
theorem inc_no_wrap {w i : Nat} {a : BitVec w} (hi : i < a.toNat) :
    (BitVec.ofNat w (i + 1)).toNat = i + 1 := by
  rw [BitVec.toNat_ofNat]; exact Nat.mod_eq_of_lt (by have := a.isLt; omega)

/-! ## The worked instance, at `w = 64` -/

abbrev St := std 64

/-- The literal `0` of `size_t`. -/
def zero : Tree sig 2 := .form (S := sig) (Form.lit 0) (fun j => Fin.elim0 j)

theorem zero_eval {pk : Pick sig} {dsT : List (Defn sig)} (η : Fin 2 → St.Val) :
    Eval St pk dsT η zero (St.index 0) := by
  unfold zero; exact Eval.form (St := St) (φ := Form.lit 0) (vs := fun j => Fin.elim0 j) (fun (j : Fin 0) => Fin.elim0 j) rfl

def flip : Defn sig := ⟨1, .form (S := sig) .compl (fun _ => .param 0)⟩

/-- `x = flip(x)`. -/
def step : Tree sig 3 := .call 0 1 (fun _ => .param 0)

def dsT : List (Defn sig) := [flip]

def ds : List (Fn sig) := [lift flip, ⟨2, timesBody zero Form.lt Form.inc step⟩]

/-- `flip` takes a `const byte&`; `times_flip` takes both parameters by value. -/
def modes : Machine.Modes := fun f _ => if f = 0 then .cref else .val

theorem hpre : ∀ (i : Nat) (d : Defn sig), dsT[i]? = some d → ds[i]? = some (lift d) := by
  intro i d h
  rcases i with _ | i
  · simp [dsT] at h; subst h; rfl
  · simp [dsT] at h

theorem hcl : ∀ (i : Nat) (d : Defn sig), dsT[i]? = some d → Closed (· < dsT.length) d.body := by
  intro i d h
  rcases i with _ | i
  · simp [dsT] at h; subst h; exact fun _ => trivial
  · simp [dsT] at h

/-- `x` after `i` flips. -/
def flips (x : BitVec 8) : Nat → BitVec 8
  | 0 => x
  | i + 1 => Machine.compl (flips x i)

theorem flips_parity (x : BitVec 8) (i : Nat) :
    flips x i = if i % 2 = 0 then x else Machine.compl x := by
  induction i with
  | zero => rfl
  | succ i ih =>
    rw [flips, ih]
    by_cases h : i % 2 = 0
    · have h' : (i + 1) % 2 = 1 := by omega
      simp [h, h']
    · have h' : (i + 1) % 2 = 0 := by omega
      simp [h, h', Machine.compl_compl]

/-- **Listing 4.**  `times_flip(x, n)` is `x` at every even count and `~x` at
every odd one, from any store, which it leaves as it found it. -/
theorem times_flip_parity {n : Nat} (F : Frame n) (σ : Machine.Store St) (args : Fin 2 → Tree sig n)
    (x : BitVec 8) (a : BitVec 64)
    (ha : ∀ j, X St modes ds F σ (.ex (args j)) (.val (two (Val.byte x) (Val.size a) j)) σ) :
    X St modes ds F σ (.ex (.call 1 2 args))
      (.val (Val.byte (if a.toNat % 2 = 0 then x else Machine.compl x))) σ := by
  have r := times_call (pk := own) (dsT := dsT) (counter 64) hpre hcl
    (by simp only [step, Closed]; exact ⟨by simp [dsT], fun _ => trivial⟩) (c := Val.size a) rfl (by simp only [zero, Closed]; exact fun j => j.elim0) zero_eval
    (g := 1) rfl (fun _ => rfl) (vs := fun i => Val.byte (flips x i))
    (fun i _ => .call (vs := fun _ => Val.byte (flips x i)) (fun _ => .param 0) rfl rfl
      (.form (vs := fun _ => Val.byte (flips x i)) (fun _ => .param ⟨0, by decide⟩) rfl)) F σ args ha
  rwa [flips_parity] at r

def blit {n : Nat} (b : BitVec 8) : Tree sig n := .form (S := sig) (Form.blit b) (fun j => Fin.elim0 j)

def slit {n : Nat} (k : Nat) : Tree sig n := .form (S := sig) (Form.lit k) (fun j => Fin.elim0 j)

def F0 : Frame 0 := ⟨0, fun j => j.elim0, fun j => j.elim0⟩

/-- `times_flip(0_b, 2) == 0_b`. -/
def test : Tree sig 0 := .form (S := sig) .beq (two (.call 1 2 (two (blit 0) (slit 2))) (blit 0))

/-- The machine runs the test to true, from the empty store to the empty store,
with no hypothesis. -/
theorem times_flip_test : X St modes ds F0 [] (.ex test) (.val (Val.truth true)) [] := by
  have rb : ∀ b : BitVec 8, X St modes ds F0 [] (.ex (blit b)) (.val (Val.byte b)) [] := by
    intro b; unfold blit; exact X.form (St := St) (φ := Form.blit b) (vs := fun j => Fin.elim0 j) (fun _ => []) rfl
      (fun (j : Fin 0) => Fin.elim0 j) rfl
  have rs : X St modes ds F0 [] (.ex (slit 2)) (.val (Val.size 2)) [] := by
    unfold slit; exact X.form (St := St) (φ := Form.lit 2) (vs := fun j => Fin.elim0 j) (fun _ => []) rfl
      (fun (j : Fin 0) => Fin.elim0 j) rfl
  have rt := times_flip_parity _ [] (two (blit 0) (slit 2)) 0 2 (fun ⟨j, hj⟩ => by
    rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl
    · exact rb 0
    · exact rs)
  have hp : (2 : BitVec 64).toNat % 2 = 0 := by decide
  simp only [hp, ite_true] at rt
  unfold test
  exact X.form (St := St) (φ := Form.beq) (vs := fun _ => Val.byte 0) (fun _ => []) rfl
    (fun ⟨j, hj⟩ => by
      have hj2 : j < 2 := hj
      rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl
      · exact rt
      · exact rb 0) (by simp)

end Jlt.Count
