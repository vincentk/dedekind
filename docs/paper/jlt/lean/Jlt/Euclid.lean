import Jlt.Agreement

/-!
# Listing 3: `gcd` gives the greatest common divisor

`gcd` of Listing 3, in the calculus of `Jlt.Featherweight` (`gcdD`, with
the declaration `gcdStepsD` its reading adds, among `decls3`), at every pair
of `unsigned` arguments of 32 bits: its value is the greatest common divisor,
and the image of the call, under any target, is the constant of that value.
`Listings.gcdEx_eval` gives the value as `b` steps of `euclid` from `(a, b)`;
the arithmetic below, at `BitVec 32`, shows that each step keeps the greatest
common divisor, and that while the second component is not zero a step makes
it smaller, so that `b` steps bring it to zero.  The body as written, before
its readings, is in `Jlt.Exit` (`gcd_written`).
-/

set_option autoImplicit false

namespace Jlt.Featherweight.Listings

theorem toNat_zero_iff (x : BitVec 32) : x = 0 ↔ x.toNat = 0 := by
  constructor
  · rintro rfl; rfl
  · intro h; exact BitVec.eq_of_toNat_eq (by simpa using h)

theorem euclid_b (p : BitVec 32 × BitVec 32) :
    (euclid p).2.toNat = if p.2.toNat = 0 then 0 else p.1.toNat % p.2.toNat := by
  by_cases h : p.2 = 0
  · simp [euclid, h]
  · have : p.2.toNat ≠ 0 := fun e => h ((toNat_zero_iff _).2 e)
    unfold euclid; split
    · contradiction
    · simp [BitVec.toNat_umod]

theorem euclid_a (p : BitVec 32 × BitVec 32) :
    (euclid p).1.toNat = if p.2.toNat = 0 then p.1.toNat else p.2.toNat := by
  by_cases h : p.2 = 0
  · simp [euclid, h]
  · have : p.2.toNat ≠ 0 := fun e => h ((toNat_zero_iff _).2 e)
    unfold euclid; split
    · contradiction
    · simp

/-- A step keeps the greatest common divisor of the pair. -/
theorem euclid_gcd (p : BitVec 32 × BitVec 32) :
    Nat.gcd (euclid p).1.toNat (euclid p).2.toNat = Nat.gcd p.1.toNat p.2.toNat := by
  rw [euclid_a, euclid_b]
  by_cases h : p.2.toNat = 0
  · simp [h]
  · simp only [h, ite_false]
    rw [Nat.gcd_comm p.1.toNat, Nat.gcd_rec p.2.toNat p.1.toNat, Nat.gcd_comm]

theorem gcd_n (p : BitVec 32 × BitVec 32) : ∀ n,
    Nat.gcd (Nat.repeat euclid n p).1.toNat (Nat.repeat euclid n p).2.toNat = Nat.gcd p.1.toNat p.2.toNat
  | 0 => rfl
  | n + 1 => by
    show Nat.gcd (euclid (Nat.repeat euclid n p)).1.toNat (euclid (Nat.repeat euclid n p)).2.toNat = _
    rw [euclid_gcd, gcd_n p n]

/-- While the second component is not zero, a step makes it smaller: after
`k` steps it is zero or at least `k` below where it started. -/
theorem euclid_b_drop (p : BitVec 32 × BitVec 32) :
    ∀ k, (Nat.repeat euclid k p).2.toNat = 0 ∨ (Nat.repeat euclid k p).2.toNat + k ≤ p.2.toNat
  | 0 => .inr (Nat.le_refl _)
  | k + 1 => by
    show (euclid (Nat.repeat euclid k p)).2.toNat = 0 ∨
      (euclid (Nat.repeat euclid k p)).2.toNat + (k + 1) ≤ p.2.toNat
    rw [euclid_b]
    by_cases h0 : (Nat.repeat euclid k p).2.toNat = 0
    · simp [h0]
    · simp only [h0, ite_false]
      have hlt := Nat.mod_lt (Nat.repeat euclid k p).1.toNat (Nat.pos_of_ne_zero h0)
      rcases euclid_b_drop p k with h | h
      · exact absurd h h0
      · right; omega

/-- **After `b` steps from `(a, b)` the first component is the greatest
common divisor.** -/
theorem euclid_b_steps (a b : BitVec 32) :
    (Nat.repeat euclid b.toNat (a, b)).1.toNat = Nat.gcd a.toNat b.toNat := by
  have h := gcd_n (a, b) b.toNat
  have h0 : (Nat.repeat euclid b.toNat (a, b)).2.toNat = 0 := by
    rcases euclid_b_drop (a, b) b.toNat with h | h
    · exact h
    · simp only at h; omega
  rw [h0, Nat.gcd_zero_right] at h
  exact h

/-- **`gcd(a, b)` of Listing 3 is the greatest common divisor**, at every
pair of arguments of 32 bits, among the declarations of Listing 3 (at any
values of the variables in scope, which the call does not read). -/
theorem gcd_eq (η : Env S4) (a b : BitVec 32) :
    ∃ g : BitVec 32, g.toNat = Nat.gcd a.toNat b.toNat ∧
      Eval decls3 η (.call "gcd" [tUint, tUint] [.const (.uint a), .const (.uint b)]) (.atom (.uint g)) :=
  ⟨_, euclid_b_steps a b, gcdEx_eval decls3 (by mem) (by mem) (by mem) η a b⟩

/-- **The image of `gcd(a, b)` is the constant of the greatest common
divisor**, under any target: `gcd`'s place applied to the constants of `a`
and `b` evaluates to it and to nothing else. -/
theorem gcd_image (T : Target S4) {tds : List (Tm S4)} (hD : DTrs listing3.decls tds) (a b : BitVec 32) :
    ∃ g : BitVec 32, g.toNat = Nat.gcd a.toNat b.toNat ∧
      ∀ w, T.ev (genv tds) (.app (.var (.glob 9)) [.const (.uint a), .const (.uint b)]) w ↔
        w = .const (.uint g) := by
  have hvs : VTys listing3.decls [.atom (.uint a), .atom (.uint b)] (gcdPs.map Param.ty) :=
    .cons (.atom rfl) (.cons (.atom rfl) .nil)
  obtain ⟨v, _, hu, hev, _⟩ := call_agreement T listing3 listing3_admitted hD
    (i := 9) rfl hvs
  have e := hu _ (gcdEx_body decls3 (by mem) (by mem) a b)
  subst e
  exact ⟨_, euclid_b_steps a b, hev⟩

end Jlt.Featherweight.Listings
