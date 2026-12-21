/-!
# Listing 3: Euclid's algorithm with a stated bound

The C++ of Listing 3, line by line:

```cpp
struct Pair { unsigned a; unsigned b; };
struct Euclid {
  constexpr Pair operator()(Pair p) const {
    return Pair{ p.b == 0u ? p.a : p.b,
                 p.b == 0u ? 0u : p.a % p.b }; } };
constexpr unsigned gcd(unsigned a, unsigned b) {
  return times(Euclid{}, Pair{a, b}, 64uz).a; }
```

`unsigned` is `UInt32`: 32 bits, as on every platform the paper's
listings are built for.  The theorem `gcd_eq` says that `gcd` gives
the greatest common divisor at every pair of arguments.
-/

namespace Jlt.Gcd

structure Pair where
  a : UInt32
  b : UInt32

/-- `Euclid`: one step of Euclid's algorithm, the division behind a test of
its divisor (the table of clauses on bits, Appendix B). -/
def euclid (p : Pair) : Pair :=
  { a := if p.b == 0 then p.a else p.b
    b := if p.b == 0 then 0 else p.a % p.b }

/-- `times` of Listing 3: `f` applied `n` times to `x`. -/
def times (f : α → α) (x : α) : Nat → α
  | 0 => x
  | n + 1 => times f (f x) n

def gcd (a b : UInt32) : UInt32 :=
  (times euclid ⟨a, b⟩ 64).a

/-! ## Proof -/

theorem times_succ' (f : α → α) (x : α) (n : Nat) :
    times f x (n + 1) = f (times f x n) := by
  induction n generalizing x with
  | zero => rfl
  | succ n ih => exact ih (f x)

theorem times_add (f : α → α) (x : α) (m n : Nat) :
    times f x (m + n) = times f (times f x m) n := by
  induction n with
  | zero => rfl
  | succ n ih => rw [← Nat.add_assoc, times_succ', times_succ', ih]

/-- The step, read on natural numbers. -/
theorem euclid_b (p : Pair) :
    (euclid p).b.toNat = if p.b.toNat = 0 then 0 else p.a.toNat % p.b.toNat := by
  by_cases h : p.b = 0
  · simp [euclid, h]
  · have : p.b.toNat ≠ 0 := fun e => h (UInt32.toNat_inj.mp (by simpa using e))
    simp [euclid, h, this, UInt32.toNat_mod]

theorem euclid_a (p : Pair) :
    (euclid p).a.toNat = if p.b.toNat = 0 then p.a.toNat else p.b.toNat := by
  by_cases h : p.b = 0
  · simp [euclid, h]
  · have : p.b.toNat ≠ 0 := fun e => h (UInt32.toNat_inj.mp (by simpa using e))
    simp [euclid, h, this]

/-- The step keeps the gcd of the pair. -/
theorem euclid_gcd (p : Pair) :
    Nat.gcd (euclid p).a.toNat (euclid p).b.toNat = Nat.gcd p.a.toNat p.b.toNat := by
  rw [euclid_a, euclid_b]
  by_cases h : p.b.toNat = 0
  · simp [h]
  · simp only [h, ite_false]
    rw [Nat.gcd_comm p.a.toNat, Nat.gcd_rec p.b.toNat p.a.toNat, Nat.gcd_comm]

/-- Two steps more than halve `b`: `2 * b'' ≤ b`. -/
theorem halves (p : Pair) :
    2 * (euclid (euclid p)).b.toNat ≤ p.b.toNat := by
  rw [euclid_b, euclid_b, euclid_a]
  by_cases hb : p.b.toNat = 0
  · simp [hb]
  · simp only [hb, ite_false]
    by_cases hr : p.a.toNat % p.b.toNat = 0
    · simp [hr]
    · simp only [hr, ite_false]
      -- b % r < r, and b % r + r ≤ b, as r = a % b < b
      have hrb : p.a.toNat % p.b.toNat < p.b.toNat := Nat.mod_lt _ (Nat.pos_of_ne_zero hb)
      have hlt := Nat.mod_lt p.b.toNat (Nat.pos_of_ne_zero hr)
      have hdiv := Nat.mod_add_div p.b.toNat (p.a.toNat % p.b.toNat)
      have hq : 1 ≤ p.b.toNat / (p.a.toNat % p.b.toNat) :=
        (Nat.le_div_iff_mul_le (Nat.pos_of_ne_zero hr)).mpr (by omega)
      have hmul : p.a.toNat % p.b.toNat ≤
          p.a.toNat % p.b.toNat * (p.b.toNat / (p.a.toNat % p.b.toNat)) :=
        Nat.le_mul_of_pos_right _ hq
      omega

theorem halves_n (p : Pair) (n : Nat) :
    2 ^ n * (times euclid p (2 * n)).b.toNat ≤ p.b.toNat := by
  induction n with
  | zero => simp [times]
  | succ n ih =>
    have h2 : 2 * (n + 1) = 2 * n + 2 := by omega
    rw [h2, times_add, show (2 : Nat) = 1 + 1 from rfl, times_succ', times_succ']
    simp only [times]
    have := halves (times euclid p (2 * n))
    rw [Nat.pow_succ]
    calc 2 ^ n * 2 * (euclid (euclid (times euclid p (2 * n)))).b.toNat
        = 2 ^ n * (2 * (euclid (euclid (times euclid p (2 * n)))).b.toNat) := by
          rw [Nat.mul_assoc]
      _ ≤ 2 ^ n * (times euclid p (2 * n)).b.toNat := Nat.mul_le_mul_left _ this
      _ ≤ p.b.toNat := ih

/-- After 64 steps `b` is zero. -/
theorem b_zero (p : Pair) : (times euclid p 64).b.toNat = 0 := by
  have h := halves_n p 32
  have hlt : p.b.toNat < 2 ^ 32 := p.b.toNat_lt
  have : (times euclid p (2 * 32)).b.toNat = 0 := by
    rcases Nat.eq_zero_or_pos (times euclid p (2 * 32)).b.toNat with h0 | hpos
    · exact h0
    · have : 2 ^ 32 ≤ 2 ^ 32 * (times euclid p (2 * 32)).b.toNat :=
        Nat.le_mul_of_pos_right _ hpos
      omega
  simpa using this

theorem gcd_n (p : Pair) (n : Nat) :
    Nat.gcd (times euclid p n).a.toNat (times euclid p n).b.toNat =
      Nat.gcd p.a.toNat p.b.toNat := by
  induction n with
  | zero => rfl
  | succ n ih => rw [times_succ', euclid_gcd, ih]

/-- `gcd` of Listing 3 is the greatest common divisor, at every argument. -/
theorem gcd_eq (a b : UInt32) : (gcd a b).toNat = Nat.gcd a.toNat b.toNat := by
  have h := gcd_n ⟨a, b⟩ 64
  rw [b_zero, Nat.gcd_zero_right] at h
  exact h

/-- The test of Listing 3, `static_assert(gcd(12u, 18u) == 6u)`, from the theorem. -/
example : gcd 12 18 = 6 := by
  apply UInt32.toNat_inj.mp
  rw [gcd_eq]
  decide

end Jlt.Gcd
