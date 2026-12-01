/**
 * @file dedekind/algebra/ordered_algebra.cppm
 * @partition :ordered_algebra
 * @brief Ordered-algebra laws and concepts: carriers whose order is
 *        compatible with their group / ring / field structure (#664, #895).
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @section ordered_algebra__Motivation
 *
 * Compatibility of a total order with the algebraic operations is a
 * @f$\forall@f$-law over VALUES, not a property of types or operation
 * signatures.  A concept can only inspect the latter, so the order-
 * compatibility axioms are carried by @b opt-in laws, each stated for the
 * operation it is a law of: O1 as the monotone sections of @c +
 * (@c HasMonotoneAddition), O2 as @c is_scaling_invariant_ordered<T, Mult>,
 * specialised where the arithmetic genuinely preserves the order.  The laws
 * are then composed with the type-indexed algebraic concepts (@c IsAbelianGroup
 * / @c IsCommutativeRing / @c IsField) to give the ordered-algebra concepts
 * (@c IsOrderedAdditiveGroup / @c IsOrderedCommutativeRing /
 * @c IsOrderedMultiplicativeGroup / @c IsStrictlyOrderedSemiring); with a
 * field, O1 and O2 pin an @b ordered (formally real) field (Artin--Schreier).
 *
 * @section ordered_algebra__Consumers
 *
 * These concepts are the algebraic preconditions for halfspace transport
 * and the ordered-numeric carriers: they are consumed by
 * @c :algebra:halfspace_transport, @c :numbers:complex, @c :numbers:rational,
 * @c :numbers:quadratic, @c :numbers:integer, and
 * @c :morphologies:integral.
 *
 * @note This partition was split out of the retired @c :scout_algebra
 *       partition under #895 (scout sunset).  It houses only the live
 *       ordered-algebra concept layer; the symbolic scout-algebra scaffolding
 *       (@c GroupScout et al.) that formerly shared the partition had zero
 *       live consumers and was deleted separately.
 *
 * Wikipedia: Ordered field, Linearly ordered group, Artin-Schreier theory
 *
 * @note "Die Zahlen sind freie Schöpfungen des menschlichen Geistes."
 *       [Trans: "Numbers are free creations of the human mind."]
 *       -- Richard Dedekind, Was sind und was sollen die Zahlen?,
 *          Vorwort (1888)
 */
module;

#include <functional>
#include <type_traits>

export module dedekind.algebra:ordered_algebra;

import dedekind.category; // IsAbelianGroup, IsCommutativeRing, IsField
import dedekind.sets;     // IntExpr
import :group;            // Inverse<G, Op>: the reified group-inverse arrow

namespace dedekind::algebra {

/**
 * @brief O1, translation invariance, is a law of @c + and is stated as one:
 *        every section of @c + (@c b @c ↦ @c a+b, @c category::Section<T,
 *        @c std::plus<T>>) is monotone, @c a≤b ⟹ @c a+c≤b+c
 *        (@c category::monotone_trait, the law of arrows).  Not a marker on
 *        the carrier: a carrier may be ordered compatibly with one operation
 *        and not another.
 *
 * @note The fact it discriminates is @b cyclicity, not boundedness: an exact
 *       carrier (ℤ = @c sets::IntExpr, ℚ) stays order-preserving under
 *       translation; a modular carrier (@c unsigned @c int,
 *       @c sets::ExtensionalCardinal<W>) wraps, reversing the order at the
 *       boundary, and is not registered.  A bounded chain whose @c + saturates
 *       monotonically has it, though it is no group.
 */
export template <typename T>
concept HasMonotoneAddition = dedekind::category::is_monotone_v<
    dedekind::category::Section<T, std::plus<T>>, std::less_equal<>>;

/**
 * @brief The MULTIPLICATIVE order-compatibility axiom (O2): scaling by a
 *        non-negative preserves the order, @c a≤b ∧ @c 0≤c ⟹ @c a·c≤b·c ---
 *        in a ring equivalently the positive cone closed under @c *,
 *        @c 0≤a ∧ @c 0≤b ⟹ @c 0≤a·b; in a semiring without negatives the
 *        cone condition says nothing and this form is the law.  Indexed by the
 * multiplication @c Mult it is a law of.  The multiplicative sibling of @c
 * HasMonotoneAddition (O1, scaling ↔ translation), which reads monotone
 * sections of @c +; here only the sections at a positive are monotone, which no
 * arrow type states.
 *
 * @details Defaults @c false_type; a carrier opts in only when its order is
 * genuinely compatible with its @c Mult: ℚ and ℚ(√D), ordered fields; ℤ and
 * ℕ; the duals over a strictly ordered semiring.  This cannot be a
 * concept check: O2 is a @f$\forall@f$-law over VALUES, and a concept inspects
 * only types / operation signatures --- the same wall that makes
 * @c is_invertible_v / @c is_associative_v opt-in traits, not concept checks.
 *
 * @warning An earlier design leaned on @c order::IsTotallyOrdered<T> to stand
 * in for this axiom ("a separate law would only re-state what the upstream
 * concepts prove").  That is FALSE: @c std::totally_ordered is mere syntactic
 * comparability and does NOT prove O2.  @f$\mathbb{F}_5@f$ orders its
 * representatives @c 0<1<2<3<4 (so it is @c std::totally_ordered) yet
 * @c 1·3=3 > 2·3=1 flips the order and @c −1=2² is a square --- it is a field
 * that is NOT formally real, and @c Complex<𝔽₅> splits into zero divisors.
 * The structural @c <=> check belongs at this opt-in site (per carrier), not
 * in the concept --- exactly as for the additive law.
 */
export template <typename T, typename Mult>
struct is_scaling_invariant_ordered : std::false_type {};

export template <typename T, typename Mult>
inline constexpr bool is_scaling_invariant_ordered_v =
    is_scaling_invariant_ordered<T, Mult>::value;

/** @brief ℤ under @c ×: a product of non-negatives is non-negative (O2). */
export template <>
struct is_scaling_invariant_ordered<dedekind::sets::IntExpr<>,
                                    std::multiplies<dedekind::sets::IntExpr<>>>
    : std::true_type {};

/**
 * @concept IsOrderedAdditiveGroup
 * @brief An additive group whose order is translation-invariant.
 *
 * @details
 * Combines the algebraic gate (@c IsAdditiveGroup) with the @b axiom
 * O1, the monotone sections of @c + (@c HasMonotoneAddition).  This is the
 * right precondition for halfspace-pivot transport: shifting
 * @f$\{x \mid x > k\}@f$ by @c +c yields @f$\{y \mid y > k+c\}@f$
 * exactly when @c c-translation preserves the order, which is what
 * the law certifies.
 *
 * @note No separate order check here: the law carries the order claim
 *       (translation invariance is an axiom of the ordered group, not a
 *       consequence of the carrier being a chain), and the chain itself is
 *       certified where the carrier registers its order laws (ℤ,
 *       @c sets::IntExpr, is a registered @c IsTotallyOrdered chain).
 *
 * Modular carriers (@c unsigned @c int as @f$\mathbb{Z}/2^N\mathbb{Z}@f$)
 * satisfy @c IsAdditiveGroup but NOT this concept --- their sections of
 * @c + are not registered monotone.  Honest Rejection on halfspace-pipe
 * attempts with modular carriers.
 */
export template <typename T>
concept IsOrderedAdditiveGroup =
    dedekind::category::IsAbelianGroup<T, std::plus<T>> &&
    HasMonotoneAddition<T>;

/**
 * @concept IsOrderedMultiplicativeGroup
 * @brief An ordered field --- the textbook home of multiplicative
 *        scaling of halfspaces.
 *
 * @details
 * A field with a total order compatible with BOTH operations.  Composed,
 * symmetrically with the additive sibling, from the field axioms plus the two
 * order-compatibility laws --- NOT from @c order::IsTotallyOrdered:
 *   * @c category::IsField<T, ...> --- the type-indexed field axioms
 *     on @c T (the multiplicative group on the non-zero cone
 *     @c (T \\ {0}, @c *) is abelian with inverses).
 *   * @c HasMonotoneAddition<T> --- O1, the additive compatibility axiom
 *     (@c a≤b ⟹ @c a+c≤b+c).
 *   * @c is_scaling_invariant_ordered_v<T, std::multiplies<T>> --- O2, the
 *     multiplicative compatibility axiom (@c a≤b ∧ 0≤c ⟹ @c a·c≤b·c, in a
 *     ring the positive cone closed under @c ×).
 *
 * O1 ∧ O2 on a field is exactly an ORDERED FIELD, hence (Artin--Schreier)
 * FORMALLY REAL: @c −1 is not a sum of squares.  That is the precondition for
 * halfspace-pivot transport under scaling (@f$\{x \mid x > k\}@f$ scaled by
 * @c k_E>0 yields @f$\{y \mid y > k\cdot k_E\}@f$; @c k_E<0 flips direction),
 * and for @c Complex<T>=T[i]/(x²+1) being a field (@c x²+1 irreducible).
 *
 * @warning Do NOT reintroduce @c order::IsTotallyOrdered here.  It is mere
 * syntactic comparability and does not prove O2: a field can be
 * @c std::totally_ordered by representatives yet have @c −1 a square
 * (@f$\mathbb{F}_5@f$), which this concept must reject.  Compatibility is a
 * value-law, carried by the laws at their per-carrier opt-in sites --- the
 * same design as @c IsOrderedAdditiveGroup.  @c RatExpr and @c QuadraticReal
 * opt into both laws; @c Complex<R> never opts into @c O2 (no
 * order compatible with complex @c *).
 */
export template <typename T>
concept IsOrderedMultiplicativeGroup =
    dedekind::category::IsField<T, std::plus<T>, std::multiplies<T>> &&
    HasMonotoneAddition<T> &&
    is_scaling_invariant_ordered_v<T, std::multiplies<T>>;

/**
 * @brief Law of @c (T, Mult): multiplication by a nonzero is injective,
 *        @c a·c = @c b·c ∧ @c c≠0 ⟹ @c a = @c b (and on the left alike): the
 *        sections of @c Mult away from zero are monic.
 *
 * @details Weaker than inverses: ℤ and ℕ have it and no @c 1/x; a field has
 * it by its inverses and need not state it (@c IsStrictlyOrderedSemiring
 * reads a field's off its field laws).  For a ring it is the absence of zero
 * divisors (an integral domain); for a semiring it is stronger than that, and
 * cancellation is what the order's strictness needs.  The duals have it
 * nowhere: @c ε·ε = @c 0·ε with @c ε ≠ 0.  A primitive law, not a composite:
 * nothing else implies it, so it cannot disagree with another certificate.
 */
export template <typename T, typename Mult>
struct is_nonzero_cancellative : std::false_type {};
/** @brief ℤ under @c ×: an integral domain. */
export template <>
struct is_nonzero_cancellative<dedekind::sets::IntExpr<>,
                               std::multiplies<dedekind::sets::IntExpr<>>>
    : std::true_type {};
/** @brief ℕ under @c ×: a product with a nonzero factor determines the
 *  other. */
export template <>
struct is_nonzero_cancellative<dedekind::sets::NatExpr<>,
                               std::multiplies<dedekind::sets::NatExpr<>>>
    : std::true_type {};
export template <typename T, typename Mult>
inline constexpr bool is_nonzero_cancellative_v =
    is_nonzero_cancellative<T, Mult>::value;

/** @brief ℕ under @c ×: scaling by a non-negative keeps the order (O2). */
export template <>
struct is_scaling_invariant_ordered<dedekind::sets::NatExpr<>,
                                    std::multiplies<dedekind::sets::NatExpr<>>>
    : std::true_type {};

/**
 * @concept IsStrictlyOrderedSemiring
 * @brief @c T under @c (+, ×) a @b strictly ordered semiring: addition and
 *        multiplication by a positive strictly monotone, @c a<b ⟹
 *        @c a+c<b+c and @c a<b ∧ 0<c ⟹ @c a·c<b·c.
 *
 * @details A conjunction of laws stated elsewhere, each for its operation, so
 * that it cannot disagree with them.  Monotone and injective is strictly
 * monotone: O1 (@c HasMonotoneAddition) with additive cancellation
 * (the monic sections of @c +, which a group has by its inverses) gives the
 * first; O2 (@c is_scaling_invariant_ordered) with cancellation by a nonzero
 * (@c is_nonzero_cancellative) the second.  An ordered field has all of it by
 * its field laws.  What the dual numbers over @c T ask to be ordered
 * lexicographically (@c :analysis's @c Dual): the leading coordinate decides,
 * so it must decide strictly.  Multiplication is asked to commute: O2 and the
 * duals' rule are read on one side, and a dual's product multiplies on both.
 * A machine word has it nowhere: wrapping
 * reverses the order, and saturating identifies @c M+1 with @c M+0.  The
 * tropical semiring has it nowhere either: its addition, @c max, is
 * idempotent, not cancellative.
 */
export template <typename T>
concept IsStrictlyOrderedSemiring =
    IsOrderedMultiplicativeGroup<T> ||
    (dedekind::category::IsSemiring<T, std::plus<T>, std::multiplies<T>> &&
     HasMonotoneAddition<T> &&
     (dedekind::category::IsAbelianGroup<T, std::plus<T>> ||
      dedekind::category::IsMonicArrow<
          dedekind::category::Section<T, std::plus<T>>>) &&
     dedekind::category::IsCommutative<T, std::multiplies<T>> &&
     is_scaling_invariant_ordered_v<T, std::multiplies<T>> &&
     is_nonzero_cancellative_v<T, std::multiplies<T>>);

/**
 * @concept IsOrderedCommutativeRing
 * @brief A commutative ring whose order is compatible with both its
 *        operations: O1 for @c +, O2 for @c ×.
 *
 * @details
 * Composes:
 *   * @c category::IsCommutativeRing<T, +, *> --- @c T is an
 *     axiomatic commutative ring.
 *   * @c HasMonotoneAddition<T> --- O1, @c T's order compatible with @c +.
 *   * @c is_scaling_invariant_ordered_v<T, std::multiplies<T>> --- O2,
 *     the positive cone closed under @c ×.  Not implied by O1:
 *     @c Dual<Dual<ℚ>> has O1, yet @c (ε, −1) is positive and its square
 *     @c (0, −2ε) negative (witnessed in @c :analysis's @c Dual).
 *
 * @c ℤ (@c sets::IntExpr) satisfies this; @c ℚ also does (a field
 * is a fortiori a commutative ring), and the two are distinguished by
 * the stronger @c IsOrderedMultiplicativeGroup gate where only the
 * ring structure is available.
 */
export template <typename T>
concept IsOrderedCommutativeRing =
    dedekind::category::IsCommutativeRing<T, std::plus<T>,
                                          std::multiplies<T>> &&
    HasMonotoneAddition<T> &&
    is_scaling_invariant_ordered_v<T, std::multiplies<T>>;

/**
 * @brief The additive inverse @c x @c ↦ @c -x --- the additive instance of the
 *        reified group-inverse arrow @c Inverse (@c :group).
 *
 * @details On an ordered additive group it is @b antitone (order-reversing):
 *          from @c a≤b, add @c (-a-b) to both sides and use translation
 *          invariance to obtain @c -b≤-a.  This is the algebraic witness that a
 *          unary field inverse reverses order (#908 / #959) --- the same
 *          antitone shape as the logic @c NegationArrow's @c ¬ on @c Ω, one
 *          structure down (the additive group's own @c ¬).
 */
export template <typename G>
using AdditiveInverse = Inverse<G, std::plus<G>>;

}  // namespace dedekind::algebra

namespace dedekind::category {
/** @brief ℤ, @c sets::IntExpr: exact, so translation preserves the order
 *  everywhere, with no boundary to escalate at (O1, for @c +). */
template <>
struct monotone_trait<
    Section<dedekind::sets::IntExpr<>, std::plus<dedekind::sets::IntExpr<>>>,
    std::less_equal<>> : std::true_type {};
/** @brief ℕ, @c sets::NatExpr, under @c +: exact, so translation keeps the
 *  order (O1) and is injective (additive cancellation), though ℕ is no
 *  group. */
template <>
struct monotone_trait<
    Section<dedekind::sets::NatExpr<>, std::plus<dedekind::sets::NatExpr<>>>,
    std::less_equal<>> : std::true_type {};
template <>
inline constexpr bool is_monic_arrow_v<
    Section<dedekind::sets::NatExpr<>, std::plus<dedekind::sets::NatExpr<>>>> =
    true;

/**
 * @brief The additive group inverse @c Inverse<G, @c +> is @b antitone exactly
 *        on an ordered additive group (translation invariance is the
 *        hypothesis of the @c -b≤-a step), so the registration is gated on
 *        @c IsOrderedAdditiveGroup --- the algebraic dog-food of the antitone
 *        reification (#959).
 *
 * @note The @b multiplicative inverse @c Inverse<G, @c *> (@c x @c ↦ @c 1/x) is
 *       antitone only on the @b positive cone (@c 0<a≤b @c ⟹ @c 1/b≤1/a);
 *       across @c 0 it is not order-related, so it is NOT registered as a
 *       global antitone arrow.  Additive inversion is the unconditional one.
 */
template <typename G, typename Op>
  requires dedekind::algebra::IsOrderedAdditiveGroup<G>
inline constexpr bool
    is_antimonotone_v<dedekind::algebra::Inverse<G, std::plus<G>>, Op> = true;
}  // namespace dedekind::category

namespace dedekind::algebra {
// Dog-food: ℤ (IntExpr) is an ordered additive group, so its additive
// inverse -x is a certified antitone arrow --- the algebraic mirror of
// NegationArrow's logic ¬.
static_assert(dedekind::category::IsAntiMonotone<
                  AdditiveInverse<dedekind::sets::IntExpr<>>>,
              "the additive inverse -x on ℤ (an ordered additive group) is "
              "antitone: a ≤ b ⟹ -b ≤ -a.");
static_assert(
    dedekind::category::IsVariant<AdditiveInverse<dedekind::sets::IntExpr<>>>,
    "-x has a definite variance (antitone), hence IsVariant.");
// ... and hence a CONTRAVARIANT FUNCTOR (#908), witnessed HERE in :algebra,
// downstream of :adjunction: -x is exactly the order-reversing leg that
// IsGaloisConnection consumes in the antitone witness below. The variance-
// functor concept classifies a real carrier arrow, not a toy.
static_assert(dedekind::category::IsContravariantFunctor<
                  AdditiveInverse<dedekind::sets::IntExpr<>>>,
              "-x on ℤ is a contravariant functor (order-reversing): "
              "variance-functor concept witnessed downstream.");

}  // namespace dedekind::algebra
namespace dedekind::category {
/** @brief The theorem: an antitone involution is self-adjoint,
 *  @f$a \le -b \iff b \le -a@f$.  The law leg of the witness below. */
template <>
inline constexpr bool
    is_adjoint_v<dedekind::algebra::AdditiveInverse<dedekind::sets::IntExpr<>>,
                 dedekind::algebra::AdditiveInverse<dedekind::sets::IntExpr<>>,
                 std::less_equal<>> = true;
}  // namespace dedekind::category
namespace dedekind::algebra {
// The additive inverse is an antitone INVOLUTION (-(-x) = x), hence a
// SELF-ADJOINT antitone Galois connection: a ≤ -b ⟺ b ≤ -a.  It is the same
// arrow on both legs (an endomorphism ℤ → ℤ), so the cross-pair carriers match
// trivially and the antitone disjunct of IsGaloisConnection fires.  This is the
// first ANTITONE witness of IsGaloisConnection (the covariant one is
// IsMeetAsRightAdjoint, #950), arising naturally from the reified group inverse
// (#959).
static_assert(
    dedekind::category::IsGaloisConnection<
        AdditiveInverse<dedekind::sets::IntExpr<>>,
        AdditiveInverse<dedekind::sets::IntExpr<>>>,
    "the additive inverse -x is a self-adjoint antitone Galois connection "
    "(a <= -b iff b <= -a).");
}  // namespace dedekind::algebra
