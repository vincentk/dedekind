import Jlt.Gcd

/-!
# Listing 4: an overload of a loop is a restriction of it

The C++ of Listing 4:

```cpp
constexpr byte times(bit_not<byte>, byte x, size_t n) {
  if ((n & 1) == 1) return ~x;
  else return x; }
```

`s` is a restriction of the loop over `g` when it gives the loop's value at
every argument.  The theorem `restriction` says that this holds when `s` meets
the loop's two equations: no steps give `x`, and one step more is one more use
of `g`.  The second is asked only where `n + 1` does not wrap to zero, and
neither contains a loop.  The theorem `listing4` applies it to the overload, for
a `byte` of 8 bits and a `size_t` of 64, as on the platforms the paper's
listings are built for.
-/

namespace Jlt.Restriction

open Jlt.Gcd (times times_succ')

/-- `s` is the restriction of `g` along `i`: at every argument it gives the
value that `g` gives at the image of that argument.  Where `i` includes a part
`A` of the domain of `g`, `s` is the restriction of `g` to `A` (Halmos, Naive
Set Theory, Section 8). -/
def IsRestriction {A B C : Type} (i : A → B) (s : A → C) (g : B → C) : Prop :=
  ∀ a, s a = g (i a)

/-- A function of a count that meets the loop's two equations is a
restriction of the loop. -/
theorem restriction {α : Type} {w : Nat} (g : α → α) (s : α → BitVec w → α)
    (zero : ∀ x, s x 0 = x)
    (succ : ∀ x n, n + 1 ≠ 0 → s x (n + 1) = g (s x n)) :
    IsRestriction (fun a : α × BitVec w => (g, a.1, a.2.toNat)) (fun a => s a.1 a.2)
      (fun b => times b.1 b.2.1 b.2.2) := by
  intro (x, n)
  have key : ∀ k, k < 2 ^ w → s x (BitVec.ofNat w k) = times g x k := by
    intro k
    induction k with
    | zero => intro _; exact zero x
    | succ k ih =>
      intro hk
      have e : BitVec.ofNat w (k + 1) = BitVec.ofNat w k + 1 := by
        rw [BitVec.ofNat_add]; rfl
      have ne : BitVec.ofNat w k + 1 ≠ 0 := by
        rw [← e]; intro h
        have := congrArg BitVec.toNat h
        simp [Nat.mod_eq_of_lt hk] at this
      rw [e, succ x _ ne, ih (by omega), times_succ']
  simpa using key n.toNat n.isLt

/-- The overload of Listing 4. -/
def branch (x : BitVec 8) (n : BitVec 64) : BitVec 8 :=
  if n &&& 1 = 1 then ~~~x else x

theorem odd_iff (n : BitVec 64) : n &&& 1 = 1 ↔ n.toNat % 2 = 1 := by
  rw [← BitVec.toNat_inj]
  simp [BitVec.toNat_and, Nat.and_one_is_mod]

theorem listing4 (x : BitVec 8) (n : BitVec 64) :
    branch x n = times (~~~ ·) x n.toNat := by
  refine restriction (~~~ ·) branch (fun x => ?_) (fun x n _ => ?_) (x, n)
  · simp [branch]
  · have h : (n + 1).toNat % 2 = 1 ↔ ¬ n.toNat % 2 = 1 := by
      rw [BitVec.toNat_add]; simp; omega
    simp only [branch, odd_iff, h]
    by_cases p : n.toNat % 2 = 1 <;> simp [p]

end Jlt.Restriction
