import Jlt.Featherweight

/-!
# Conversions between the atoms of the listings' signature

The integral conversion `castFn` of `S4` ([conv.integral], [conv.bool]),
against the integers the values denote (`V.toInt`) and against the
operators of the signature.  Clause 2b at a converted argument
(`CoherentSq`, in `Jlt.Instances`) asks that the conversion of the results be
injective, and that the two bodies commute with the conversion at the values
both parameter types represent; these are the facts of the atoms it draws
on.

* `widens_iff`: which conversions do not narrow (`Atoms.Widens`, the
  implicit conversions of a value that FJlt admits).
* `convInj_iff`: the conversion from one integral atom to another is
  injective exactly when the target is at least as wide; `castFn_castFn`:
  between two of one width it is a bijection, its own inverse.
* The squares: for each operator typed at two integral atoms, whether it
  commutes with the conversion from one to the other at all values
  (`*_all`, `*_trunc`), only where the target represents the arguments
  (`*_shared`), or not even there (`*_no`).
-/

set_option autoImplicit false

namespace Jlt.Featherweight.Four

/-- The width of an atom in bits; `bool` has two values. -/
def A.width : A → Nat
  | .byte => 8 | .uint => 32 | .size => 64 | .bool => 1 | .ull => 64 | .int => 32

/-- The unsigned integer atoms, those with `~`, unary `-`, `+`, `-`, `&`. -/
def A.unsigned : A → Bool
  | .uint | .size | .ull => true
  | _ => false

theorem V.toNat_inj (v w : V) (h : v.atom = w.atom) (h' : v.toNat = w.toNat) : v = w := by
  cases v <;> cases w <;> simp [V.atom] at h <;> simp [V.toNat] at h' ⊢
  all_goals first
    | exact BitVec.eq_of_toNat_eq h'
    | (rename_i a b; cases a <;> cases b <;> simp_all)

theorem castFn_bool (c : Bool) : castFn .bool (.bool c) = .bool c := castFn_self (.bool c)

theorem castFn_atom (b : A) (v : V) : (castFn b v).atom = b := by
  cases b <;> rfl

/-! ## Injective, bijective -/

theorem inj_of_width {a b : A} (ha : integral a = true) (hb : integral b = true)
    (h : a.width ≤ b.width) : S4.ConvInj a b := by
  intro x y hx hy he
  change x.atom = a at hx; change y.atom = a at hy; change castFn b x = castFn b y at he
  cases x <;> cases y <;> simp only [V.atom] at hx hy <;> subst hx <;>
    try (first | exact absurd hy (by decide) | skip)
  all_goals cases b <;> simp [integral, A.width] at hb h ha
  all_goals simp only [castFn, V.toInt, V.toNat, V.uint.injEq, V.size.injEq, V.ull.injEq,
    V.int.injEq, V.bool.injEq] at he
  all_goals first
    | (rename_i p q; cases p <;> cases q <;> simp_all <;> contradiction)
    | (congr 1; apply BitVec.eq_of_toNat_eq
       have e := congrArg BitVec.toNat he
       simp only [BitVec.toNat_ofInt] at e
       first
         | omega
         | (rw [BitVec.toInt_eq_toNat_cond, BitVec.toInt_eq_toNat_cond] at e
            rename_i p q; have := p.isLt; have := q.isLt
            split at e <;> split at e <;> omega))

/-- **Which direction is not injective**: from a wider integral atom to a
narrower one, two values convert to one (`2^32` and `0` to `unsigned` or
`int`, `1` and `2` to `bool`). -/
theorem not_inj_of_width {a b : A} (ha : integral a = true) (hb : integral b = true)
    (h : b.width < a.width) : ¬ S4.ConvInj a b := by
  intro hI
  cases a <;> cases b <;> simp [A.width, integral] at h ha hb
  all_goals first
    | exact absurd (hI (.size 1) (.size 2) rfl rfl (by decide)) (by decide)
    | exact absurd (hI (.ull 1) (.ull 2) rfl rfl (by decide)) (by decide)
    | exact absurd (hI (.uint 1) (.uint 2) rfl rfl (by decide)) (by decide)
    | exact absurd (hI (.int 1) (.int 2) rfl rfl (by decide)) (by decide)
    | exact absurd (hI (.size 0) (.size 4294967296) rfl rfl (by decide)) (by decide)
    | exact absurd (hI (.ull 0) (.ull 4294967296) rfl rfl (by decide)) (by decide)

/-- **Injective exactly when not narrower.** -/
theorem convInj_iff {a b : A} (ha : integral a = true) (hb : integral b = true) :
    S4.ConvInj a b ↔ a.width ≤ b.width :=
  ⟨fun hI => Nat.not_lt.1 fun h => not_inj_of_width ha hb h hI, inj_of_width ha hb⟩

/-- **Of one width, a bijection**: converting to `b` and back gives the
value (`int` and `unsigned`, `size_t` and `unsigned long long`). -/
theorem castFn_castFn {a b : A} (ha : integral a = true) (hb : integral b = true)
    (h : a.width = b.width) (x : V) (hx : x.atom = a) : castFn a (castFn b x) = x := by
  cases x <;> simp only [V.atom] at hx <;> subst hx <;> cases b <;>
    simp [integral, A.width] at h ha hb
  all_goals first
    | exact castFn_self _
    | (rename_i c; cases c <;> rfl)
    | simp [castFn, V.toInt, V.toNat]

/-! ## The squares

`Comm₁ u b x`: the unary operator `u`, applied at `x` and its result
converted to the result atom `r` of `u` at `b`, gives what `u` gives at `x`
converted to `b`.  `Comm₂` the same for a binary operator.  At a comparison
`r` is `bool`, and converting a `bool` to `bool` is the identity. -/

def Comm₁ (u : U) (b : A) (x : V) : Prop :=
  ∃ r, unTy u b = some r ∧ castFn r (unFn u x) = unFn u (castFn b x)

def Comm₂ (o : B) (b : A) (x y : V) : Prop :=
  ∃ r, binTy o b b = some r ∧ castFn r (binFn o x y) = binFn o (castFn b x) (castFn b y)

/-- `b` represents the integer of `x`: the shared values. -/
abbrev Shared (b : A) (x : V) : Prop := (castFn b x).toInt = x.toInt

theorem rep_iff {b : A} {x : V} (hx : integral x.atom = true) (hb : integral b = true) :
    S4.Rep x b ↔ Shared b x :=
  ⟨fun h => (S4.castFn_rep hx hb h).2, fun h => ⟨castFn b x, castFn_atom b x, h⟩⟩

/-! ## Which conversions do not narrow -/

/-- The conversions between the atoms of `S4` that do not narrow: `bool` to
every integral atom, `unsigned` to `size_t` and `unsigned long long`, those
two to each other, and each integral atom to itself. -/
def A.widensTo : A → A → Bool
  | .bool, b => integral b
  | .uint, b => b == .uint || b == .size || b == .ull
  | .size, b => b == .size || b == .ull
  | .ull, b => b == .size || b == .ull
  | .int, b => b == .int
  | .byte, _ => false

/-- **`Atoms.Widens` at the atoms of `S4`**, decided: `A.widensTo`.  Each
conversion it leaves out loses a value: `2` at `bool`, `2^31` of `unsigned`
at `int`, `2^32` of `size_t` and `unsigned long long` at `unsigned`, `2^31`
at `int`, `-1` of `int` at the unsigned atoms. -/
theorem widens_iff {a b : A} : S4.Widens a b ↔ A.widensTo a b = true := by
  constructor
  · rintro ⟨ha, hb, h⟩
    have nr : ∀ x : V, x.atom = a → ¬ Shared b x → False := fun x hx hn =>
      hn ((rep_iff (hx ▸ ha) hb).1 (h x hx))
    cases a <;> cases b <;> simp [integral, A.widensTo] at ha hb ⊢
    all_goals first
      | exact nr (.uint 2) rfl (by decide)
      | exact nr (.size 2) rfl (by decide)
      | exact nr (.ull 2) rfl (by decide)
      | exact nr (.int 2) rfl (by decide)
      | exact nr (.uint 2147483648) rfl (by decide)
      | exact nr (.size 4294967296) rfl (by decide)
      | exact nr (.ull 4294967296) rfl (by decide)
      | exact nr (.int (-1)) rfl (by decide)
  · intro hw
    cases a <;> cases b <;> simp [A.widensTo, integral] at hw <;>
      refine ⟨rfl, rfl, fun x hx => (rep_iff (by change x.atom = _ at hx; rw [hx]; rfl) rfl).2 ?_⟩ <;>
      cases x <;> simp [V.atom] at hx
    all_goals first
      | (rename_i c; cases c <;> decide)
      | (simp [Shared, castFn, V.toInt, V.toNat] <;> omega)

/-- **Two atoms that one atom widens to are related**: one widens to the
other, or one is `int`, the type of a literal, whose values that both
represent the other takes by the literal's conversion.  So in `S4`, two
definitions that both apply at a widened argument are related by `SqRel` in
one direction at least (`Atoms.ConvAdm`, in `Jlt.Instances`). -/
theorem widen_span : ∀ a b₁ b₂ : A, a.widensTo b₁ = true → a.widensTo b₂ = true →
    b₁.widensTo b₂ = true ∨ b₂.widensTo b₁ = true ∨ b₁ = .int ∨ b₂ = .int := by
  intro a b₁ b₂; cases a <;> cases b₁ <;> cases b₂ <;> decide

/-! ### `~`, unary `-`, `+`, `-`, `&` at the unsigned atoms -/

/-- **Truncation and equal width commute** with `~` and unary `-`, at all
values. -/
theorem un_trunc (u : U) (hu : u = .compl ∨ u = .neg) {a b : A} (ha : a.unsigned = true)
    (hb : b.unsigned = true) (h : b.width ≤ a.width) (x : V) (hx : x.atom = a) :
    Comm₁ u b x := by
  refine ⟨b, ?_, ?_⟩
  · rcases hu with rfl | rfl <;> cases b <;> simp [A.unsigned] at hb <;> rfl
  rcases hu with rfl | rfl <;>
  cases a <;> simp [A.unsigned] at ha <;> cases b <;> simp [A.unsigned, A.width] at hb h <;>
    cases x <;> simp [V.atom] at hx <;>
    (apply V.toNat_inj; rfl; simp [castFn, unFn, V.toInt, V.toNat, BitVec.toNat_neg]; omega)

/-- With `+`, `-` and `&`, at all values. -/
theorem bin_trunc (o : B) (ho : o = .add ∨ o = .sub ∨ o = .band) {a b : A}
    (ha : a.unsigned = true) (hb : b.unsigned = true) (h : b.width ≤ a.width) (x y : V)
    (hx : x.atom = a) (hy : y.atom = a) : Comm₂ o b x y := by
  refine ⟨b, ?_, ?_⟩
  · rcases ho with rfl | rfl | rfl <;> cases b <;> simp [A.unsigned] at hb <;> rfl
  rcases ho with rfl | rfl | rfl <;>
  cases a <;> simp [A.unsigned] at ha <;> cases b <;> simp [A.unsigned, A.width] at hb h <;>
    cases x <;> simp [V.atom] at hx <;> cases y <;> simp [V.atom] at hy <;>
    (apply V.toNat_inj; rfl; simp [castFn, binFn, V.toInt, V.toNat]
     first | done | omega | (rw [Nat.and_mod_two_pow]))

/-- **`&` commutes with widening too**, at all values. -/
theorem band_all {a b : A} (ha : a.unsigned = true) (hb : b.unsigned = true) (x y : V)
    (hx : x.atom = a) (hy : y.atom = a) : Comm₂ .band b x y := by
  refine ⟨b, by cases b <;> simp [A.unsigned] at hb <;> rfl, ?_⟩
  cases a <;> simp [A.unsigned] at ha <;> cases b <;> simp [A.unsigned] at hb <;>
    cases x <;> simp [V.atom] at hx <;> cases y <;> simp [V.atom] at hy <;>
    (apply V.toNat_inj; rfl; simp [castFn, binFn, V.toInt, V.toNat]
     first | done | omega | (rw [Nat.and_mod_two_pow]))

/-- The value `1` at an unsigned atom. -/
def one : A → V
  | .size => .size 1 | .ull => .ull 1 | _ => .uint 1

/-- **Widening does not commute** with `~` and unary `-`, not even at a shared
value: at `1`, `~1` widened is `2^32 - 2`, `~` of `1` widened `2^64 - 2`. -/
theorem un_widen_no (u : U) (hu : u = .compl ∨ u = .neg) {a b : A} (ha : a.unsigned = true)
    (hb : b.unsigned = true) (h : a.width < b.width) :
    (one a).atom = a ∧ Shared b (one a) ∧ ¬ Comm₁ u b (one a) := by
  rcases hu with rfl | rfl <;>
  cases a <;> simp [A.unsigned] at ha <;> cases b <;> simp [A.unsigned, A.width] at hb h <;>
    refine ⟨rfl, by decide, ?_⟩ <;> rintro ⟨r, hr, he⟩ <;> simp [unTy] at hr <;> subst hr <;>
    revert he <;> decide

/-- Nor with `+` (at `2^32 - 1` and `1`) and `-` (at `0` and `1`). -/
theorem add_widen_no : ¬ Comm₂ .add .size (.uint (-1)) (.uint 1) ∧
    ¬ Comm₂ .add .ull (.uint (-1)) (.uint 1) ∧
    ¬ Comm₂ .sub .size (.uint 0) (.uint 1) ∧ ¬ Comm₂ .sub .ull (.uint 0) (.uint 1) := by
  refine ⟨?_, ?_, ?_, ?_⟩ <;> rintro ⟨r, hr, he⟩ <;> simp [binTy] at hr <;> subst hr <;>
    revert he <;> decide

/-! ### `==`, `!=`, `<` -/

theorem eq_same (x y : V) (h : x.atom = y.atom) : binFn .eq x y = .bool (decide (x = y)) := by
  cases x <;> cases y <;> simp [V.atom] at h <;> simp [binFn]

theorem ne_same (x y : V) (h : x.atom = y.atom) : binFn .ne x y = .bool (!decide (x = y)) := by
  cases x <;> cases y <;> simp [V.atom] at h <;> simp [binFn]

/-- **`==` and `!=` commute with a conversion injective on the arguments**:
at all values where it is injective (`cmp_all`, by `convInj_iff`), at the
shared values anyway (`cmp_shared`). -/
theorem cmp_of_inj (o : B) (ho : o = .eq ∨ o = .ne) (b : A) (x y : V) (h : x.atom = y.atom)
    (hI : castFn b x = castFn b y → x = y) : Comm₂ o b x y := by
  have e : decide (x = y) = decide (castFn b x = castFn b y) :=
    decide_eq_decide.2 ⟨fun e => e ▸ rfl, hI⟩
  have h' : (castFn b x).atom = (castFn b y).atom := by rw [castFn_atom, castFn_atom]
  rcases ho with rfl | rfl
  · refine ⟨.bool, by simp [binTy], ?_⟩
    rw [eq_same x y h, eq_same _ _ h', e]; exact castFn_bool _
  · refine ⟨.bool, by simp [binTy], ?_⟩
    rw [ne_same x y h, ne_same _ _ h', e]; exact castFn_bool _

theorem cmp_all (o : B) (ho : o = .eq ∨ o = .ne) {a b : A} (ha : integral a = true)
    (hb : integral b = true) (h : a.width ≤ b.width) (x y : V) (hx : x.atom = a)
    (hy : y.atom = a) : Comm₂ o b x y :=
  cmp_of_inj o ho b x y (hx.trans hy.symm) (inj_of_width ha hb h x y hx hy)

theorem cmp_shared (o : B) (ho : o = .eq ∨ o = .ne) {a b : A} (x y : V) (hx : x.atom = a) (hy : y.atom = a)
    (sx : Shared b x) (sy : Shared b y) : Comm₂ o b x y :=
  cmp_of_inj o ho b x y (hx.trans hy.symm) fun he =>
    toInt_inj x y (hx.trans hy.symm) (by rw [← sx, ← sy, he])

/-- Narrowing, `==` fails off the shared values: `0` and `2^32` of `size_t`
are different and convert to one `unsigned`. -/
theorem cmp_narrow_no : ¬ Comm₂ .eq .uint (.size 0) (.size 4294967296) := by
  rintro ⟨r, hr, he⟩; simp [binTy] at hr; subst hr; revert he; decide

/-- The atoms with `<`. -/
def A.ordered : A → Bool
  | .uint | .size | .ull | .int => true
  | _ => false

theorem lt_same (x y : V) (h : x.atom = y.atom) (ho : x.atom.ordered = true) :
    binFn .lt x y = .bool (decide (x.toInt < y.toInt)) := by
  cases x <;> cases y <;> simp [V.atom] at h <;> simp [A.ordered, V.atom] at ho <;>
    simp only [binFn, BitVec.ult_eq_decide, BitVec.slt_eq_decide, V.toInt, V.toNat,
      Int.ofNat_lt] <;> exact congrArg V.bool (decide_eq_decide.2 Iff.rfl)

/-- **`<` commutes with a conversion at the shared values.** -/
theorem lt_shared {a b : A} (ha : a.ordered = true) (hb : b.ordered = true) (x y : V)
    (hx : x.atom = a) (hy : y.atom = a) (sx : Shared b x) (sy : Shared b y) :
    Comm₂ .lt b x y := by
  refine ⟨.bool, by cases b <;> simp [A.ordered] at hb <;> rfl, ?_⟩
  rw [lt_same x y (hx.trans hy.symm) (hx ▸ ha),
    lt_same _ _ (by rw [castFn_atom, castFn_atom]) (by rw [castFn_atom]; exact hb), sx, sy]
  exact castFn_bool _

/-- So at all values where `b` represents every value of `a`: from
`unsigned` to `size_t` and `unsigned long long`, between those two. -/
theorem lt_all {a b : A} (hab : (a = .uint ∧ (b = .size ∨ b = .ull)) ∨
      (a = .size ∧ b = .ull) ∨ (a = .ull ∧ b = .size)) (x y : V) (hx : x.atom = a)
    (hy : y.atom = a) : Comm₂ .lt b x y := by
  have sh : ∀ z : V, z.atom = a → Shared b z := by
    intro z hz
    rcases hab with ⟨rfl, rfl | rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> cases z <;>
      (try simp [V.atom] at hz) <;> simp [Shared, castFn, V.toInt, V.toNat] <;> omega
  have ha : a.ordered = true := by
    rcases hab with ⟨rfl, -⟩ | ⟨rfl, -⟩ | ⟨rfl, -⟩ <;> rfl
  have hb : b.ordered = true := by
    rcases hab with ⟨-, rfl | rfl⟩ | ⟨-, rfl⟩ | ⟨-, rfl⟩ <;> rfl
  exact lt_shared ha hb x y hx hy (sh x hx) (sh y hy)

/-- **Elsewhere `<` does not commute at all values**: `-1 < 0` at `int` but
not at `unsigned`, `size_t`, `unsigned long long`; `0 < 2^31` at `unsigned`
but not at `int`; `1 < 2^32` at `size_t` and `unsigned long long` but not
at `unsigned` or `int`. -/
theorem lt_no :
    ¬ Comm₂ .lt .uint (.int (-1)) (.int 0) ∧ ¬ Comm₂ .lt .size (.int (-1)) (.int 0) ∧
    ¬ Comm₂ .lt .ull (.int (-1)) (.int 0) ∧ ¬ Comm₂ .lt .int (.uint 0) (.uint 2147483648) ∧
    ¬ Comm₂ .lt .uint (.size 1) (.size 4294967296) ∧
    ¬ Comm₂ .lt .int (.size 1) (.size 4294967296) ∧
    ¬ Comm₂ .lt .uint (.ull 1) (.ull 4294967296) ∧
    ¬ Comm₂ .lt .int (.ull 1) (.ull 4294967296) ∧
    ¬ Comm₂ .lt .int (.size 0) (.size 2147483648) ∧
    ¬ Comm₂ .lt .int (.ull 0) (.ull 2147483648) := by
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩ <;> rintro ⟨r, hr, he⟩ <;> simp [binTy] at hr <;>
    subst hr <;> revert he <;> decide

/-! ### `~` at `int`

`S4` has no `~` at `int`.  The complement of the bits of an `int`, converted
to `unsigned`, is the complement at `unsigned` of the `int` converted, at all
values: the fact under `g(int x) { return ~x; }` beside
`g(unsigned x) { return ~x; }` (`conversion_bits.cpp`). -/
theorem compl_int_uint (x : BitVec 32) :
    castFn .uint (.int (~~~x)) = unFn .compl (castFn .uint (.int x)) := by
  simp only [castFn, unFn, V.toInt, BitVec.ofInt_toInt]

end Jlt.Featherweight.Four
