import Jlt.Agreement

/-!
# Listing 3: `gcd` gives the greatest common divisor

`gcd` of Listing 3, in the calculus of `Jlt.Featherweight` (`gcdD` among
`decls3`), at every pair of `unsigned` arguments of 32 bits: its value is the
greatest common divisor, and the image of the call, under any target, is the
constant of that value.  `Listings.gcd_eval` gives the value as 64 steps of
`euclid` from `(a, b)`; the arithmetic below, ported from the older
`Jlt.Gcd` to `BitVec 32`, shows that two steps at least halve the second
component, so that 64 steps bring it to zero, and that each step keeps the
greatest common divisor.
-/

set_option autoImplicit false

namespace Jlt.Featherweight.Listings

theorem repeat_add {α : Type} (f : α → α) (x : α) (m : Nat) :
    ∀ n, Nat.repeat f (m + n) x = Nat.repeat f n (Nat.repeat f m x)
  | 0 => rfl
  | n + 1 => by
    show f (Nat.repeat f (m + n) x) = f (Nat.repeat f n (Nat.repeat f m x))
    rw [repeat_add f x m n]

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

/-- Two steps at least halve the second component. -/
theorem halves (p : BitVec 32 × BitVec 32) : 2 * (euclid (euclid p)).2.toNat ≤ p.2.toNat := by
  rw [euclid_b, euclid_b, euclid_a]
  by_cases hb : p.2.toNat = 0
  · simp [hb]
  · simp only [hb, ite_false]
    by_cases hr : p.1.toNat % p.2.toNat = 0
    · simp [hr]
    · simp only [hr, ite_false]
      have hrb : p.1.toNat % p.2.toNat < p.2.toNat := Nat.mod_lt _ (Nat.pos_of_ne_zero hb)
      have hlt := Nat.mod_lt p.2.toNat (Nat.pos_of_ne_zero hr)
      have hdiv := Nat.mod_add_div p.2.toNat (p.1.toNat % p.2.toNat)
      have hq : 1 ≤ p.2.toNat / (p.1.toNat % p.2.toNat) :=
        (Nat.le_div_iff_mul_le (Nat.pos_of_ne_zero hr)).mpr (by omega)
      have hmul : p.1.toNat % p.2.toNat ≤
          p.1.toNat % p.2.toNat * (p.2.toNat / (p.1.toNat % p.2.toNat)) :=
        Nat.le_mul_of_pos_right _ hq
      omega

theorem halves_n (p : BitVec 32 × BitVec 32) (n : Nat) :
    2 ^ n * (Nat.repeat euclid (2 * n) p).2.toNat ≤ p.2.toNat := by
  induction n with
  | zero => simp [Nat.repeat]
  | succ n ih =>
    rw [show 2 * (n + 1) = 2 * n + 2 by omega, repeat_add]
    have := halves (Nat.repeat euclid (2 * n) p)
    rw [Nat.pow_succ]
    calc 2 ^ n * 2 * (Nat.repeat euclid 2 (Nat.repeat euclid (2 * n) p)).2.toNat
        = 2 ^ n * (2 * (euclid (euclid (Nat.repeat euclid (2 * n) p))).2.toNat) := by
          rw [Nat.mul_assoc]; rfl
      _ ≤ 2 ^ n * (Nat.repeat euclid (2 * n) p).2.toNat := Nat.mul_le_mul_left _ this
      _ ≤ p.2.toNat := ih

/-- After 64 steps the second component is zero. -/
theorem b_zero (p : BitVec 32 × BitVec 32) : (Nat.repeat euclid 64 p).2.toNat = 0 := by
  have h := halves_n p 32
  have hlt : p.2.toNat < 2 ^ 32 := p.2.isLt
  rcases Nat.eq_zero_or_pos (Nat.repeat euclid (2 * 32) p).2.toNat with h0 | hpos
  · exact h0
  · have : 2 ^ 32 ≤ 2 ^ 32 * (Nat.repeat euclid (2 * 32) p).2.toNat := Nat.le_mul_of_pos_right _ hpos
    omega

theorem gcd_n (p : BitVec 32 × BitVec 32) : ∀ n,
    Nat.gcd (Nat.repeat euclid n p).1.toNat (Nat.repeat euclid n p).2.toNat = Nat.gcd p.1.toNat p.2.toNat
  | 0 => rfl
  | n + 1 => by
    show Nat.gcd (euclid (Nat.repeat euclid n p)).1.toNat (euclid (Nat.repeat euclid n p)).2.toNat = _
    rw [euclid_gcd, gcd_n p n]

/-- 64 steps of `Euclid` give the greatest common divisor. -/
theorem euclid64 (a b : BitVec 32) : (Nat.repeat euclid 64 (a, b)).1.toNat = Nat.gcd a.toNat b.toNat := by
  have h := gcd_n (a, b) 64
  rw [b_zero, Nat.gcd_zero_right] at h
  exact h

/-- **`gcd(a, b)` of Listing 3 is the greatest common divisor**, at every
pair of arguments of 32 bits, among the declarations of Listing 3 (at any
values of the variables in scope, which the call does not read). -/
theorem gcd_eq (η : Env S4) (a b : BitVec 32) :
    ∃ g : BitVec 32, g.toNat = Nat.gcd a.toNat b.toNat ∧
      Eval decls3 η (.call "gcd" [tUint, tUint] [.const (.uint a), .const (.uint b)]) (.atom (.uint g)) :=
  ⟨_, euclid64 a b, gcd_eval decls3 (by mem) (by mem) (by mem) (by mem) η a b⟩

/-- The body of `gcd` at the values `a`, `b` of its parameters. -/
theorem gcd_body (a b : BitVec 32) :
    EBody decls3 (bindParams [val tUint "a", val tUint "b"] [.atom (.uint a), .atom (.uint b)])
      (.ret (.mem tPair (.call "times" [tEuclid, tPair, tSize]
        [.agg tEuclid [], .agg tPair [var "a", var "b"], uz 64]) "a"))
      (.atom (.uint (Nat.repeat euclid 64 (a, b)).1)) := by
  have hT : timesD ∈ decls3 := by mem
  have hP : pairD ∈ decls3 := by mem
  have hE : euclidD ∈ decls3 := by mem
  apply EBody.E_Return
  refine Eval.E_Mem (k := 0) (vs := [.atom (Four.V.uint (Nat.repeat euclid 64 (a, b)).1),
    .atom (Four.V.uint (Nat.repeat euclid 64 (a, b)).2)]) ?_ rfl hP rfl ?_
  · apply Eval.E_Use (σs := [tEuclid, tPair]) hT rfl rfl
    · fe
    · apply EBody.E_Loop (c := Four.V.size 64) (w := fun k => pairV (Nat.repeat euclid k (a, b)))
      · rfl
      · rfl
      · intro k _
        exact euclid_step decls3 hE hP _ _ _ (by rfl)
      · rfl
  · rfl

/-- **The image of `gcd(a, b)` is the constant of the greatest common
divisor**, under any target: `gcd`'s place applied to the constants of `a`
and `b` evaluates to it and to nothing else. -/
theorem gcd_image (T : Target S4) {tds : List (Tm S4)} (hD : DTrs listing3.decls tds) (a b : BitVec 32) :
    ∃ g : BitVec 32, g.toNat = Nat.gcd a.toNat b.toNat ∧
      ∀ w, T.ev (genv tds) (.app (.var (.glob 9)) [.const (.uint a), .const (.uint b)]) w ↔
        w = .const (.uint g) := by
  have hvs : VTys listing3.decls [.atom (.uint a), .atom (.uint b)] ([val tUint "a", val tUint "b"].map Param.ty) :=
    .cons (.atom rfl) (.cons (.atom rfl) .nil)
  obtain ⟨v, _, hu, hev, _⟩ := call_agreement T listing3 listing3_admitted unique3 coherent3 hD
    (i := 9) rfl hvs
  have e := hu _ (gcd_body a b)
  subst e
  exact ⟨_, euclid64 a b, hev⟩

end Jlt.Featherweight.Listings
