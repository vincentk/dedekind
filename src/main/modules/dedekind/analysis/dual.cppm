/**
 * @file dedekind/analysis/dual.cppm
 * @partition :dual
 * @brief Dual numbers 𝔻 = a + bε with ε² = 0 — forward-mode AD carrier.
 *
 * @section dual__Partition_Move
 * This file relocated from @c dedekind.numbers:dual to
 * @c dedekind.analysis:dual at PR #513: the construction is algebraically
 * a quotient ring, but its structural meaning is differential ---
 * dual numbers @b are forward-mode automatic differentiation, and
 * the partition's natural neighbours are @c :ftc (numerical
 * derivative bridge), @c :forms (differential one-forms), and
 * @c :hamilton (Hamiltonian flow on Dual-carrier symplectic state).
 * The @c :analysis layer is downstream of @c :numbers in the build
 * graph, so all numeric-carrier consumers (@c RatExpr,
 * @c Complex<R>, @c IEEE<F>) remain reachable.
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @section dual__The_Nilpotent_Basis
 * Reifies Dual Numbers a + bε where ε² = 0.
 * This provides the algebraic foundation for Forward-Mode
 * Automatic Differentiation (AD).
 *
 * @section dual__Carrier_Generality
 * The construction Dual(R) = R[ε]/(ε²) is well-defined over any
 * commutative ring R.  The Dual<F> constraint is `std::semiregular<F>` and not
 * `std::floating_point<F>` (IEEE floats are not a ring): integer carriers
 * (Dual<int>, Dual<IntExpr>) and the unsigned words (Dual<unsigned int>)
 * instantiate cleanly and close the ring-operator surface; over the words
 * × wraps and + saturates by a monotone retraction (@c operator+), so they
 * are no ring.
 *
 * Note on division semantics: @c Dual<F>::operator/ and @c inverse()
 * delegate to @c F's division (@c F{1}/val plus @c -der/(val*val)), so
 * the operator surface @b syntactically compiles for any F that
 * supplies a @c / operator --- including @c F=int, where the
 * integer-division semantics give truncating, non-field results.  The
 * syntactic predicate @c algebra::HasFieldOperators<Dual<F>> is therefore
 * NOT a guarantee that @c Dual<F> is field-shaped at the axiomatic level;
 * it merely reports that the operator surface is closed.  The
 * field-axiomatic distinction is a job for the strict @c category::IsField
 * concept (which is intentionally not specialised on @c Dual<int>);
 * this file pins @c HasFieldOperators<Dual<ℚ>> as a positive
 * witness and the ring-shape concepts (@c HasRingOperators,
 * @c IsAlgebra) as the load-bearing claims for the integer-carrier
 * extensions.
 *
 * The algebraic-geometric reading of dual numbers over an arbitrary
 * base ring --- Spec(R[ε]/(ε²)) as the scheme of tangent vectors at a
 * point --- is the textbook anchor for this generality (Hartshorne,
 * @em Algebraic @em Geometry, Exercise II.2.8; Eisenbud, @em Commutative
 * @em Algebra @em with @em a @em View @em Toward @em Algebraic
 * @em Geometry, §16.5).
 *
 * @section dual__Coherence_With_Numerical_FTC_Bridge
 * Forward-mode AD on Dual<F> is the @b symbolic / @b exact route from
 * a function to its derivative: @c f(x + ε) yields the primal in the
 * value component and the derivative in the tangent component,
 * mechanically, without any numerical approximation.  The @b numerical
 * counterpart is @c dedekind::analysis::ftc::derivative_at (central
 * difference) in @c dedekind.analysis:ftc, which uses a small step
 * @c h on a @c std::floating_point carrier.  The two routes agree on
 * smooth functions.  Their structural
 * divergence: @c :ftc currently gates on
 * @c IsNumericalBridgeScalar @c = @c HasFieldOperators<R> @c && @c
 * std::floating_point<resolved_value_t<R>>, so the analytic side is
 * floating-point-only by design; Dual<F> generalises to discrete
 * carriers without that restriction (the witnesses below pin one
 * rung per supported carrier).  An open architectural question is
 * whether a downstream partition (e.g.\ @c dedekind.analysis:dual_ad)
 * should host the AD-meaning of dual numbers and cross-link both
 * @c :dual and @c :ftc as parallel implementations of "compute the
 * derivative of f at x" --- tracked separately, not in scope for the
 * carrier-witness slice this file currently lands.
 *
 * @note "Musica est exercitium arithmeticae occultum nescientis se numerare
 * animi."
 *       ("Music is the pleasure the human mind experiences from counting
 * without being aware that it is counting.")
 *       -- Gottfried Wilhelm Leibniz, letter to Christian Goldbach (1712)
 *
 * @see <a href="https://github.com/vincentk/dedekind/issues/272">#272
 *     Denotational Automatic Differentiation</a> (work in progress):
 *     @c DualVector<F,N> with a directional seed, and Jacobians computed
 *     from @c Dual.
 * @see <a href="https://github.com/vincentk/dedekind/issues/286">#286
 *     undergraduate calculus</a> (work in progress): a differentiability
 *     concept.
 */

module;
#include <compare>  // the lexicographic order, declared as <=>
#include <concepts>
#include <functional>   // std::plus / std::multiplies in IsAlgebra witnesses
#include <limits>       // the retracted + for unsigned carriers
#include <optional>     // certify_divisor: a unit, or not
#include <type_traits>  // std::bool_constant for the composite exactness trait

export module dedekind.analysis:dual;

import dedekind.algebra;
import dedekind.category;
import dedekind.geometry; // IsTangentBundle (flat-case tangent-bundle concept)
import dedekind.numbers;  // RatExpr<> for the trait-registry witness
import dedekind.sets;

namespace dedekind::analysis {

using namespace dedekind::algebra;
using namespace dedekind::category;
using namespace dedekind::sets;

/**
 * @class Dual
 * @brief Represents f(x) + f'(x)ε.
 *
 * @details Structural C++20 NTTP-compatible layout: primal / tangent fields
 *          are public so the type can be used as a non-type template
 *          parameter (e.g. for compile-time parametric LP).
 *          Backward-compatible accessors `value()` / `derivative()` are
 *          kept for existing call sites.
 */
export template <typename F>
  requires std::semiregular<F> &&
           (!std::floating_point<F>)  // 𝔻 over raw floats is not a ring (IEEE)
struct Dual {
  using value_type = F;

  F val{};  ///< Primal   f(x). Public so the type is NTTP-structural.
  F der{};  ///< Tangent  f'(x). Public so the type is NTTP-structural.

  constexpr Dual() = default;
  constexpr Dual(F v, F d = F{}) : val(v), der(d) {}

  constexpr F value() const { return val; }
  constexpr F derivative() const { return der; }

  /** @section dual__Dual_Arithmetic: ε² = 0 */

  friend constexpr bool operator==(const Dual&, const Dual&) = default;

  /**
   * @brief Lexicographic total order: primal first, tangent breaks ties.
   *
   *  `a < b` iff `a.val < b.val`, or equal primal with `a.der < b.der`,
   *  declared as @c <=>, so that every comparison is the order's and
   *  @c std::totally_ordered says so.  This is a @b total order whose
   *  induced equality is @c operator== (which compares both components), so
   *  trichotomy holds and any order-extremum over @c Dual --- e.g. the
   *  tropical @c ⊕ = @c max --- is @b commutative (a genuine semiring join,
   *  not an argument-order artefact).  On a primal tie the extremum carries
   *  the larger tangent, the @b upper subgradient: a deterministic, valid
   *  selection at a point where @c max is non-differentiable.  The primal
   *  alone still fixes the optimum's @b value (a tie is equal-primal); the
   *  tangent only decides @b which representative is carried out of the
   *  tie, so downstream argmax (e.g. @c dedekind.optimization:lp) keeps the
   *  same optimal value, with degenerate ties now broken deterministically.
   */
  friend constexpr std::strong_ordering operator<=>(const Dual& a,
                                                    const Dual& b)
    requires std::totally_ordered<F>
  {
    if (a.val < b.val) return std::strong_ordering::less;
    if (!(a.val == b.val)) return std::strong_ordering::greater;
    if (a.der < b.der) return std::strong_ordering::less;
    if (!(a.der == b.der)) return std::strong_ordering::greater;
    return std::strong_ordering::equal;
  }

  /** @brief The order's laws, certified as the carrier's: the lexicographic
   *  order on two components is a total order wherever the component's
   *  @c <= is one (@c IsTotalOrder<F>, under the typed or the transparent
   *  @c less_equal, as @c F registers it).  Unlike the componentwise order on
   *  the same pairs, which is no chain, it keeps connexity: two duals differ
   *  first in the primal or else in the tangent, and that component decides.
   *  @tparam Rel the relation, @c <= on @c Dual. */
  template <typename Rel>
  static constexpr bool is_reflexive_v =
      std::same_as<Rel, std::less_equal<Dual>> &&
      (dedekind::category::IsTotalOrder<F> ||
       dedekind::category::IsTotalOrder<F, std::less_equal<>>);
  template <typename Rel>
  static constexpr bool is_transitive_v =
      std::same_as<Rel, std::less_equal<Dual>> &&
      (dedekind::category::IsTotalOrder<F> ||
       dedekind::category::IsTotalOrder<F, std::less_equal<>>);
  template <typename Rel>
  static constexpr bool is_antisymmetric_v =
      std::same_as<Rel, std::less_equal<Dual>> &&
      (dedekind::category::IsTotalOrder<F> ||
       dedekind::category::IsTotalOrder<F, std::less_equal<>>);
  template <typename Rel>
  static constexpr bool is_connex_v =
      std::same_as<Rel, std::less_equal<Dual>> &&
      (dedekind::category::IsTotalOrder<F> ||
       dedekind::category::IsTotalOrder<F, std::less_equal<>>);

  friend constexpr Dual operator+(const Dual& a, const Dual& b) {
    if constexpr (std::unsigned_integral<F>) {
      // The exact sum, retracted onto the representable duals monotonically
      // in the lexicographic order: a primal past the word is above every
      // representable dual, so the top; otherwise the primal is exact and a
      // tangent past the word is clamped at max.  Saturating each component
      // on its own is not monotone: (M-1, 5) < (M, 0), yet adding (1, 0)
      // gave (M, 5) > (M, 0), and the tropical ⊗ failed to distribute.
      // The retraction r commutes with the sum, r(r(u) + z) = r(u + z), and,
      // monotone on a chain, with max: under (+, max), the tropical
      // signature, the bounded carrier is a homomorphic image of the exact
      // one, so every equation of the exact (max, +) semiring holds here.
      // Not under ×, which still wraps.  A clamped result names an up-set of
      // exact ones: (p, M) is the value p exactly with a tangent of at least
      // M; the top (M, M) a primal past the word, or the primal M with a
      // tangent of at least M.  Not a derivative there; a sound
      // over-approximation.
      // Overflow is read before the sum, b > top - a, so that it holds of
      // bool too, whose 1 + 1 converts back to 1 and would hide it.
      constexpr F top = std::numeric_limits<F>::max();
      if (b.val > top - a.val) return {top, top};
      return {static_cast<F>(a.val + b.val),
              b.der > top - a.der ? top : static_cast<F>(a.der + b.der)};
    } else {
      return {canonical(a.val + b.val), canonical(a.der + b.der)};
    }
  }

  /** @brief The canonical form, part by part: the normalisation point of a
   *  computation that stores a dual.  @param d the dual. */
  friend constexpr Dual canonical(const Dual& d) {
    return {canonical(d.val), canonical(d.der)};
  }

  friend constexpr Dual operator-(const Dual& a, const Dual& b) {
    return {canonical(a.val - b.val), canonical(a.der - b.der)};
  }

  constexpr Dual operator-() const {
    return {canonical(-val), canonical(-der)};
  }

  friend constexpr Dual operator*(const Dual& a, const Dual& b) {
    // (a + bε)(c + dε) = ac + (ad + bc)ε + bdε²(→0)
    return {canonical(a.val * b.val),
            canonical((a.val * b.der) + (a.der * b.val))};
  }

  /**
   * @brief Multiplicative inverse: (a + bε)⁻¹ = (1/a) - (b/a²)ε, where the
   * scalar divides by itself (the words, IEEE); valid when a ≠ 0, as there.
   * Where the scalar divides by a certified divisor, the inverse is of a
   * @c DualUnit (below): the units of 𝔻 are the duals whose primal part is
   * one, and a non-zero dual @c {0, t} is not one.
   */
  constexpr Dual inverse() const
    requires std::same_as<dedekind::category::divisor_t<F>, F>
  {
    return {F{1} / val, -der / (val * val)};
  }

  friend constexpr Dual operator/(const Dual& a, const Dual& b)
    requires std::same_as<dedekind::category::divisor_t<F>, F>
  {
    return a * b.inverse();
  }
};

/** @brief A unit of 𝔻 = F[ε]/(ε²): a dual whose primal part is a certified
 *  divisor of @c F.  The certified divisors of @c Dual<F> where @c F
 *  certifies (ℚ); the one check is @c certify_divisor, read by @c :total's
 *  @c divisor.  @tparam F the scalar. */
export template <typename F>
struct DualUnit {
  dedekind::category::divisor_t<F> val;
  F der;
  /** @brief The inclusion into 𝔻. */
  constexpr operator Dual<F>() const { return {F(val), der}; }  // NOLINT
  /** @brief @f$(a + b\varepsilon)^{-1}@f$: a unit's inverse, in 𝔻. */
  constexpr Dual<F> inverse() const {
    const F inv = canonical(F{1} / val);
    return {inv, canonical(-(der * inv * inv))};
  }
};
/** @brief The check into 𝔻's units: the primal part's check.  @param d the
 *  dual. */
export template <typename F>
constexpr std::optional<DualUnit<F>> certify_divisor(const Dual<F>& d) {
  if (const auto v = dedekind::category::divisor(d.val))
    return DualUnit<F>{*v, d.der};
  return std::nullopt;
}
/** @brief @f$(a + b\varepsilon)^{-1} = a^{-1} - b a^{-2} \varepsilon@f$ on a
 *  unit: total.  @param u the unit. */
export template <typename F>
constexpr Dual<F> inverse(const DualUnit<F>& u) {
  return u.inverse();
}
/** @brief Division by a unit: total.  @param a the dividend.  @param u the
 *  unit. */
export template <typename F>
constexpr Dual<F> operator/(const Dual<F>& a, const DualUnit<F>& u) {
  return a * inverse(u);
}
}  // namespace dedekind::analysis

namespace dedekind::category {
/** @brief 𝔻 divides by its units, whatever its scalar: a dual @c {0, t} is
 *  not zero and has no inverse, so non-zero is not the certificate.  Before
 *  any witness reads it: a trait read before its specialisation is fixed. */
template <typename F>
struct divisor_of<dedekind::analysis::Dual<F>> {
  using type = dedekind::analysis::DualUnit<F>;
  static constexpr std::optional<type> check(
      const dedekind::analysis::Dual<F>& d) {
    return dedekind::analysis::certify_divisor(d);
  }
};
}  // namespace dedekind::category

namespace dedekind::analysis {

/** @brief Canonical product projections for @c Dual (the ADL @c component hook
 *  of @c dedekind::category::π_1 / @c π_2): 𝔻's storage is @c val / @c der, not
 * the pair-like @c .first / @c .second the default projection reads, so we
 * provide the overload here.  This is what makes @c Dual satisfy @c IsProduct
 * uniformly with @c Complex (P-leg), while @c value() / @c derivative() stay as
 * the domain-specific aliases that agree with @c π_1 / @c π_2. */
export template <typename F>
constexpr F component(const Dual<F>& d, dedekind::category::At<1>) {
  return d.val;
}
export template <typename F>
constexpr F component(const Dual<F>& d, dedekind::category::At<2>) {
  return d.der;
}

// IsTangentBundle (the flat-case tangent-bundle concept) is defined
// upstream in @c dedekind.geometry:tangent --- co-located with the
// trivial @c TangentVector / @c CotangentVector aliases in
// @c :linear_map, where future non-flat manifold-bundle structure
// (issue \#185) will also land.  @c Dual<F> is the canonical witness;
// the @c static_assert below pins that identification using the
// imported concept (relocated from @c :analysis:dual at PR #513
// reviewer request: a more discoverable home for tangent-bundle
// vocabulary).

/** @section dual__Formal_Verification */

// Basis element ε = Dual(0, 1); the nilpotent axiom ε² = 0.
using 𝔻_ℚ = Dual<dedekind::sets::RatExpr<>>;
using ℚ_ = dedekind::sets::RatExpr<>;
inline constexpr 𝔻_ℚ eps{ℚ_{0}, ℚ_{1}};
static_assert(eps * eps == 𝔻_ℚ{ℚ_{0}, ℚ_{0}}, "Nilpotent axiom: ε² = 0.");

// Forward-mode AD correctness: d/dx(x²)|_{x=3} = 6.
// Dual(3, 1) seeds x with derivative 1; squaring gives value 9, derivative 6.
inline constexpr 𝔻_ℚ x_seed{ℚ_{3}, ℚ_{1}};
static_assert(x_seed * x_seed == 𝔻_ℚ{ℚ_{9}, ℚ_{6}},
              "AD rule: d/dx(x²)|_{x=3} = 6.");

// Dual<ℚ> is field-like: +, -, unary -, *, / are all defined and closed.
static_assert(dedekind::algebra::HasFieldOperators<𝔻_ℚ>,
              "Dual<ℚ> must satisfy the operational field-like witness.");

// Dual(R) = R[ε]/(ε²) is well-defined for any commutative ring R; nothing in
// the +, -, unary -, * fragment needs R to be a field or to be a floating-
// point carrier (cf. issue #504).  The current `Dual<F>` constraint is
// `std::semiregular<F>`, which is permissive enough to admit integer carriers
// and exact rationals; division (`operator/`, `inverse()`) additionally
// requires F to admit `F{1}/val`, which is why `HasFieldOperators<Dual<...>>`
// only fires when F itself is field-shaped.
//
// The ring-shape witnesses below pin one rung of the carrier-strength chain
// per rung the construction supports.  Each is a closure-tier claim under
// the universal-algebra (A, F) reading (algebra:universal): no axioms
// claimed; just that std::plus / std::multiplies on Dual<F> close on the
// carrier.

// Dual<int> — machine-integer-coefficient AD on machine ints.  Pinned at
// the ring shape (+, -, unary -, *) and the universal-algebra (A, F)
// pattern; the field-shape predicate HasFieldOperators is intentionally
// NOT pinned here even though it would syntactically fire (operator/
// compiles via integer division), because the integer-division
// semantics are not field-axiomatic --- the field-shape claim belongs
// only on field-shaped carriers (Dual<Rat>).
//
// Note: ``machine-integer-coefficient'' is the honest framing here.
// Plain @c int is NOT axiomatic-ring-safe in this project (signed-
// overflow UB; cf.\ the @c IsRing rejection on @c int across
// @c algebra:ring and the paper §3.4 footnote a).  For exact
// integer-coefficient AD the right carrier is
// @c Dual<IntExpr> or
// @c Dual<RatExpr> rather than @c Dual<int> --- the witness
// here is structural ("Dual respects whatever the base carrier
// supplies") rather than a claim about ℤ-faithful semantics on
// machine ints.
static_assert(dedekind::algebra::HasRingOperators<Dual<int>>,
              "Dual<int> closes the ring-operator surface.");
static_assert(dedekind::algebra::IsAlgebra<Dual<int>, std::plus<Dual<int>>,
                                           std::multiplies<Dual<int>>>,
              "Dual<int> closes the universal-algebra (A, F) pattern under "
              "(+, *) at the closure tier.");

// Dual<unsigned int> — non-negative AD on the words: × wraps, + saturates by
// the monotone retraction (operator+).  It closes the ring-operator surface,
// the operators' signatures; it is no ring, its + no group.
static_assert(dedekind::algebra::HasRingOperators<Dual<unsigned int>>,
              "Dual<unsigned int> closes the ring-operator surface.");

// The float gate: Dual over an IEEE float is not a type.
template <typename F>
concept dual_admits = requires { typename Dual<F>; };
static_assert(!dual_admits<double> && dual_admits<int>,
              "Dual rejects raw floats (not a ring under IEEE).");

// Nilpotent axiom ε² = 0 carries to any ring carrier — the defining
// relation of Dual is independent of F.
inline constexpr Dual<int> eps_int{0, 1};
static_assert(eps_int * eps_int == Dual<int>{0, 0},
              "Nilpotent axiom ε² = 0 holds on Dual<int>.");

// IsTangentBundle structural identification: Dual<F> IS a first-order
// tangent-bundle carrier over F (Hartshorne, Ex. II.2.8).  Pin one
// witness per shipped carrier so the concept's primary instances are
// mechanical at translation time.
static_assert(dedekind::geometry::IsTangentBundle<𝔻_ℚ>,
              "Dual<ℚ> is a first-order tangent-bundle carrier over ℚ.");
static_assert(
    dedekind::geometry::IsTangentBundle<Dual<int>>,
    "Dual<int> is the discrete-side tangent-bundle (finite-difference) "
    "carrier over the machine integers.");

/** @brief The canonical dual-number universe 𝔻 = 𝔸<Dual<QuadraticReal<2>>,
 *         Boole, ℶ_1> — the coat-hanger 𝔻 = Dual(ℝ) over the
 *         genuine ℝ = ℚ(√2) (mirroring ℝ and ℂ).
 *
 *  @details Per #559's chosen direction (option A): the named species
 *  symbols denote @b universe values (constexpr instances of
 *  @c 𝔸 over the carrier), not classifier-alias types.  All
 *  seven species symbols (𝔹, ℕ, ℤ, ℚ, ℝ, ℂ, 𝔻) carry the canonical
 *  @c element<𝔻> scout spelling.
 *
 *  Post-HSP retarget: the carrier of @c 𝔻 is @c Dual<QuadraticReal<2>> —
 *  the 2nd-order quotient ℝ[ε]/(ε²) over the coat-hanger ℝ.
 *
 *  Cardinality is set explicitly to @c ℶ_1 (continuum) — @c 𝔻 is in
 *  bijection with ℝ × ℝ via the @c (a, @c b) coefficient pair (the
 *  same shape that gives @c ℂ its @c ℶ_1) — overriding @c 𝔸's @c ℵ_0
 *  default.  It is the cardinality of the 𝔻 modelled, not a logic: equality
 *  on ℚ(√2)[ε] is decidable, so @c 𝔻 answers in @c Boole.
 *
 *  Textbook construction: @c 𝔻 @c = @c ℝ[ε]/(ε²), a polynomial quotient:
 *  the H leg of the construction taxonomy, registered as
 *  @c quotient_algebra_base<Dual<F>>::type @c = @c F (below), which forwards
 *  the base's laws to 𝔻.
 */
export inline constexpr auto 𝔻 =
    dedekind::sets::𝔸<Dual<dedekind::numbers::QuadraticReal<2>>, Boole, ℶ_1>{};

static_assert(
    std::same_as<std::remove_cvref_t<decltype(𝔻)>,
                 dedekind::sets::𝔸<Dual<dedekind::numbers::QuadraticReal<2>>,
                                   Boole, ℶ_1>>,
    "𝔻 is the universe 𝔸<Dual<QuadraticReal<2>>, Boole, ℶ_1> — the "
    "coat-hanger 𝔻 = Dual(ℝ) = ℝ[ε]/(ε²) over the genuine ℝ = ℚ(√2), mirroring "
    "ℝ and ℂ.");
static_assert(std::same_as<typename std::remove_cvref_t<decltype(𝔻)>::Domain,
                           Dual<dedekind::numbers::QuadraticReal<2>>>,
              "𝔻's carrier IS Dual<QuadraticReal<2>> — the 2nd-order quotient "
              "ℝ[ε]/(ε²) over the coat-hanger ℝ.");

/**
 * @brief The Birkhoff @b S leg @f$\mathbb{R}\hookrightarrow\mathbb{D}@f$ over
 * the coat-hanger: @c QuadraticReal<2> → @c Dual<QuadraticReal<2>>,
 *        @f$r\mapsto r+0\varepsilon@f$ (primal @c r, tangent @c 0).
 *
 * @details A genuine monic @b ring embedding (an @c EmbedsAsSubalgebra S-leg,
 * the 𝔻 sibling of @c embed_ℝ_ℂ / @c embed_ℚ_ℝ): ℝ is the constant subring
 * @f$\{\,\varepsilon\text{-part}=0\,\}\subset\mathbb{D}@f$ (the value-0-tangent
 * duals).  Witnessed by computation below. */
export inline constexpr auto embed_ℝ_𝔻 =
    dedekind::category::arrow<dedekind::numbers::QuadraticReal<2>,
                              Dual<dedekind::numbers::QuadraticReal<2>>>(
        [](const dedekind::numbers::QuadraticReal<2>& r) noexcept {
          return Dual<dedekind::numbers::QuadraticReal<2>>{
              r, dedekind::numbers::QuadraticReal<2>{}};
        });

}  // namespace dedekind::analysis

// ---------------------------------------------------------------------------
// Quotient-algebra registration for Dual<F> (#498/#499 NEW-A).
//
// Dual<F> = F[ε]/(ε²) is a polynomial-quotient construction (the
// nilpotent ε generator collapses to zero squared).  The single
// declaration below — `quotient_algebra_base<Dual<F>>::type = F` —
// declares the construction: category:total reads Dual<F>'s laws and totality
// off F (× multiplies out, so its laws rest on F's commutative-ring laws).  The
// carrier-
// specific bits (additive identity, additive inverse) live next to it
// as unit_trait / inverse_trait specialisations.
//
// Textbook references: Lang §III.1; Eisenbud §16.5.
// ---------------------------------------------------------------------------

namespace dedekind::category {

template <typename F>
  requires std::semiregular<F>
struct quotient_algebra_base<dedekind::analysis::Dual<F>> {
  using type = F;
};

// F[ε] / (ε^2) is free of rank 2 over F, the pair (value, derivative) under
// componentwise addition and F acting on both: a module, so a semimodule,
// wherever F is a semiring.
template <typename F>
  requires std::semiregular<F> &&
           IsSemiring<F, std::plus<F>, std::multiplies<F>> &&
           (!std::unsigned_integral<
               F>)  // the carrier saturates, the word wraps
struct is_linear_action<dedekind::analysis::Dual<F>, F,
                        std::plus<dedekind::analysis::Dual<F>>, std::plus<F>,
                        std::multiplies<F>, std::multiplies<>>
    : std::true_type {};

// The totality trait the ring/rig rungs require (IsMagma's exactness) is not
// carried by quotient_algebra_base's forwarding, so lift it explicitly from F
// (mirroring Complex<R>).  This is what makes 𝔻 = ℝ[ε]/(ε²) certify as
// category::IsRing (a commutative RING; NOT a field --- ε is nilpotent, see the
// is_invertible_v absence for std::multiplies): exact for F = ℚ(√2), correctly
// not for F = double (IEEE).
template <typename F>
  requires std::semiregular<F>
struct is_exact_total<dedekind::analysis::Dual<F>,
                      std::plus<dedekind::analysis::Dual<F>>>
    : is_exact_total<F, std::plus<F>> {};
// 𝔻's × derivative component uses F's × AND F's +, so exact-total × needs
// BOTH of F's additive and multiplicative exactness (mult alone is not enough).
template <typename F>
  requires std::semiregular<F>
struct is_exact_total<dedekind::analysis::Dual<F>,
                      std::multiplies<dedekind::analysis::Dual<F>>>
    : std::bool_constant<is_exact_total<F, std::multiplies<F>>::value &&
                         is_exact_total<F, std::plus<F>>::value> {};

template <typename F>
  requires std::semiregular<F>
struct unit_trait<dedekind::analysis::Dual<F>,
                  std::plus<dedekind::analysis::Dual<F>>> {
  using value_type = dedekind::analysis::Dual<F>;
  static constexpr value_type value = value_type{F{}, F{}};
};

template <typename F>
  requires std::semiregular<F>
struct unit_trait<dedekind::analysis::Dual<F>,
                  std::multiplies<dedekind::analysis::Dual<F>>> {
  using value_type = dedekind::analysis::Dual<F>;
  static constexpr value_type value = value_type{F{1}, F{}};
};

// A dual's additive inverse is the componentwise one, so it exists exactly
// where F's does; not over the words, whose + saturates (a + (−a) is the top,
// not 0), nor over ℕ, which has none.  Stated for every F, so that the
// syntactic default (a unary minus read as an inverse) never answers for a
// dual.
template <typename F>
  requires std::semiregular<F>
inline constexpr bool is_invertible_v<dedekind::analysis::Dual<F>,
                                      std::plus<dedekind::analysis::Dual<F>>> =
    !std::unsigned_integral<F> && is_invertible_v<F, std::plus<F>>;

template <typename F>
  requires std::semiregular<F>
struct inverse_trait<dedekind::analysis::Dual<F>,
                     std::plus<dedekind::analysis::Dual<F>>> {
  static constexpr bool exists =
      !std::unsigned_integral<F> && is_invertible_v<F, std::plus<F>>;
  using value_type = dedekind::analysis::Dual<F>;
  static constexpr value_type compute(
      const dedekind::analysis::Dual<F>& d) noexcept {
    return -d;
  }
};

// ── S-leg ℝ ↪ 𝔻 (monic) + the HSP legs of the coat-hanger 𝔻 = ℝ[ε]/(ε²) ──────
template <>
inline constexpr bool
    is_monic_arrow_v<std::decay_t<decltype(dedekind::analysis::embed_ℝ_𝔻)>> =
        true;
// P-leg: 𝔻 ≅ ℝ × ℝ.  Now UNIFORM with ℂ --- IsProduct tests the canonical
// projections π_1 / π_2, and 𝔻's val/der overload (above) satisfies them, so
// the concept holds through the coefficient pair despite the non-pair-like
// storage.
static_assert(
    IsProduct<dedekind::analysis::Dual<dedekind::numbers::QuadraticReal<2>>,
              dedekind::numbers::QuadraticReal<2>,
              dedekind::numbers::QuadraticReal<2>>,
    "P-leg: the coat-hanger 𝔻 ≅ ℝ × ℝ (Dual<QuadReal<2>> IsProduct via "
    "π_1/π_2).");
// H-leg: 𝔻 = ℝ[ε]/(ε²) is a quotient algebra over ℝ (quotient_algebra_base
// above).
static_assert(
    IsQuotientAlgebra<
        dedekind::analysis::Dual<dedekind::numbers::QuadraticReal<2>>>,
    "H-leg: the coat-hanger 𝔻 = ℝ[ε]/(ε²) is a quotient algebra over ℝ.");

// Composability: the 2nd-order quotient functors nest over any ring.  Dual is
// the outer functor here, so the cross-functor D<C<Q>> / D<C<R>> and the plain
// D<R> / D<Q> instances are all bona-fide quotient algebras.
static_assert(
    IsQuotientAlgebra<dedekind::analysis::Dual<
        dedekind::numbers::Complex<dedekind::numbers::QuadraticReal<2>>>>,
    "D<C<R>>: Dual over Complex over the coat-hanger ℝ is a quotient algebra.");
static_assert(
    IsQuotientAlgebra<dedekind::analysis::Dual<
        dedekind::numbers::Complex<dedekind::sets::RatExpr<>>>>,
    "D<C<Q>>: Dual over Complex over ℚ is a quotient algebra (functors nest).");
// ...and the other way round: Dual<R> is IsComplexScalar (has {}, +, -, *), so
// Complex<Dual<R>> instantiates too --- the two 2nd-order functors compose in
// EITHER order.
static_assert(
    IsQuotientAlgebra<dedekind::numbers::Complex<
        dedekind::analysis::Dual<dedekind::numbers::QuadraticReal<2>>>>,
    "C<D<R>>: Complex over Dual over the coat-hanger ℝ is a quotient algebra.");

}  // namespace dedekind::category

namespace dedekind::category {
// S-leg: ℝ ↪ 𝔻 is a ring homomorphism (r ↦ r+0ε preserves + and ×; 0 and 1
// are computed) — backed by the computed witnesses below.
template <>
struct is_homomorphism<
    std::decay_t<decltype(dedekind::analysis::embed_ℝ_𝔻)>,
    dedekind::numbers::QuadraticReal<2>,
    std::plus<dedekind::numbers::QuadraticReal<2>>,
    std::plus<dedekind::analysis::Dual<dedekind::numbers::QuadraticReal<2>>>>
    : std::true_type {};
template <>
struct is_homomorphism<std::decay_t<decltype(dedekind::analysis::embed_ℝ_𝔻)>,
                       dedekind::numbers::QuadraticReal<2>,
                       std::multiplies<dedekind::numbers::QuadraticReal<2>>,
                       std::multiplies<dedekind::analysis::Dual<
                           dedekind::numbers::QuadraticReal<2>>>>
    : std::true_type {};
}  // namespace dedekind::category

namespace dedekind::algebra {
/** @section dual__Ordered_Ring  𝔻 = S[ε]/(ε²) under the lexicographic order
 *  is an ordered semiring where @c S is a strictly ordered one
 *  (@c IsStrictlyOrderedSemiring: ℕ, ℤ, every ordered field).  Let
 *  @c (a, a′) @c < @c (b, b′), and multiply by @c (c, c′):
 *  - @c a @c < @c b, @c c @c > @c 0: @c ac @c < @c bc by strictness, so
 *    the leading coordinates decide;
 *  - @c a @c < @c b, @c c @c = @c 0: @c (0, ac′) against @c (0, bc′), by
 *    monotonicity;
 *  - @c a @c = @c b: the tangents differ by @c a′c against @c b′c.
 *  Addition likewise, by cancellation in the leading coordinate.  Strictness
 *  is what the rule needs: in @c Dual<Dual<ℚ>>, @c (ε, −1) is positive and
 *  its square @c (0, −2ε) negative, since @c ε·ε @c = @c 0 with @c ε
 *  @c > @c 0.  The same condition rules out duals over the tropical
 *  semiring, whose @c max is not cancellative.
 *
 *  Over an ordered field it is the one ring order up to the sign of @c ε:
 *  were @c ε ≥ @c r for some @c r @c > @c 0, then @c 0 = @c ε² ≥ @c rε ≥
 *  @c r² @c > @c 0; so @c ε is a positive infinitesimal, and the sign of
 *  @c a+bε is @c a's, or @c b's where @c a = 0.  Unlike ℂ, where
 *  @c i² = @c −1 rules out every order compatible with @c ×, every square of
 *  𝔻 is @c ≥ @c 0.
 *
 *  Registered per operation: under @c +, monotone sections (O1) where @c S
 *  is an ordered group or a strictly ordered semiring, a group or not;
 *  under @c ×, O2 wherever @c S is a strictly ordered semiring. */
template <typename F>
  requires IsStrictlyOrderedSemiring<F>
struct is_scaling_invariant_ordered<
    dedekind::analysis::Dual<F>, std::multiplies<dedekind::analysis::Dual<F>>>
    : std::true_type {};
}  // namespace dedekind::algebra

namespace dedekind::category {
/** @brief Under @c +, every section of a dual's sum is monotone (O1, an
 *  ordered monoid): over an ordered group or a strictly ordered semiring by
 *  cancellation in the leading coordinate; over unsigned words, with neither
 * inverses nor cancellation, by the monotone retraction of the exact sum onto
 * the representable duals
 *  (@c operator+).  Stated for @c + only, the operation it was proved for;
 *  what the tropical @c ⊗ asks to distribute. */
template <typename F>
  requires std::unsigned_integral<F> ||
           dedekind::algebra::IsOrderedAdditiveGroup<F> ||
           dedekind::algebra::IsStrictlyOrderedSemiring<F>
struct monotone_trait<Section<dedekind::analysis::Dual<F>,
                              std::plus<dedekind::analysis::Dual<F>>>,
                      std::less_equal<>> : std::true_type {};
}  // namespace dedekind::category

namespace dedekind::algebra {
namespace detail_dual_order {
using DQ = dedekind::analysis::Dual<dedekind::sets::RatExpr<>>;
using DDQ = dedekind::analysis::Dual<DQ>;
using DZ = dedekind::analysis::Dual<dedekind::sets::IntExpr<>>;
using DN = dedekind::analysis::Dual<dedekind::sets::NatExpr<>>;
}  // namespace detail_dual_order
static_assert(
    IsOrderedAdditiveGroup<detail_dual_order::DQ> &&
        is_scaling_invariant_ordered_v<detail_dual_order::DQ,
                                       std::multiplies<detail_dual_order::DQ>>,
    "Dual<ℚ>, ε a positive infinitesimal, is an ordered ring.");
static_assert(
    IsOrderedAdditiveGroup<detail_dual_order::DDQ> &&
        !is_scaling_invariant_ordered_v<
            detail_dual_order::DDQ, std::multiplies<detail_dual_order::DDQ>>,
    "Dual<Dual<ℚ>> keeps O1 but not O2: (ε, −1) squared is (0, −2ε).");
static_assert(
    IsOrderedAdditiveGroup<detail_dual_order::DZ> &&
        is_scaling_invariant_ordered_v<detail_dual_order::DZ,
                                       std::multiplies<detail_dual_order::DZ>>,
    "Dual<ℤ> is an ordered ring: ℤ is strictly ordered, though no field.");
static_assert(
    IsTropicalCarrier<dedekind::analysis::Dual<dedekind::sets::RatExpr<>>,
                      dedekind::category::Sup>,
    "Dual<ℚ>'s order is certified (ℚ's under the transparent <=).");
static_assert(IsTropical<MaxPlus<detail_dual_order::DQ>, TropicalPlus,
                         std::plus<MaxPlus<detail_dual_order::DQ>>>,
              "so Dual<ℚ> carries a tropical semiring, its ⊗ distributive "
              "by its + monotone.");
static_assert(IsOrderedCommutativeRing<detail_dual_order::DQ> &&
                  IsOrderedCommutativeRing<detail_dual_order::DZ>,
              "Dual<ℚ> and Dual<ℤ> are ordered commutative rings.");
// bool is an unsigned word whose 1 + 1 converts back to 1: the retraction
// reads overflow before the sum, or (0, 1) < (1, 0) would give
// (1, 0) + (0, 1) = (1, 1) > (1, 0) = (1, 0) + (1, 0), and ⊗ would not
// distribute at x = (1, 0), y = (0, 1), z = (1, 0).
static_assert([] {
  using D = dedekind::analysis::Dual<bool>;
  using S = MaxPlus<D>;
  constexpr std::plus<S> mul{};
  constexpr TropicalPlus add{};
  const S x = S::of(D{true, false}), y = S::of(D{false, true}),
          z = S::of(D{true, false});
  return D{true, false} + D{false, true} == D{true, true} &&
         D{true, false} + D{true, false} == D{true, true} &&
         mul(x, add(y, z)) == add(mul(x, y), mul(x, z));
}());
static_assert(HasMonotoneAddition<detail_dual_order::DN> &&
                  !IsOrderedAdditiveGroup<detail_dual_order::DN>,
              "Dual<ℕ> is an ordered monoid under +, though no group: ℕ has "
              "no additive inverses, so neither has Dual<ℕ>.");

// The boundary that broke the tropical ⊗ when each component saturated on its
// own: x ⊗ (y ⊕ z) = (x ⊗ y) ⊕ (x ⊗ z) at x = (1, 0), y = (M−1, 5), z = (M, 0).
static_assert([] {
  using D = dedekind::analysis::Dual<unsigned long long>;
  using S = MaxPlus<D>;
  constexpr unsigned long long m =
      std::numeric_limits<unsigned long long>::max();
  constexpr std::plus<S> mul{};
  constexpr TropicalPlus add{};
  const S x = S::of(D{1, 0}), y = S::of(D{m - 1, 5}), z = S::of(D{m, 0});
  return mul(x, add(y, z)) == add(mul(x, y), mul(x, z));
}());
static_assert(
    IsTropical<
        MaxPlus<dedekind::analysis::Dual<unsigned long long>>, TropicalPlus,
        std::plus<MaxPlus<dedekind::analysis::Dual<unsigned long long>>>>,
    "MaxPlus over duals of words is a certified dioid.");
// The values at the bound, as the homomorphism names them: the top absorbs ⊗
// among finite values and ⊕ as the greatest element; the −∞ sentinel still
// wins under ⊗; a clamped tangent keeps the value exact.
static_assert([] {
  using D = dedekind::analysis::Dual<unsigned long long>;
  using S = MaxPlus<D>;
  constexpr unsigned long long m =
      std::numeric_limits<unsigned long long>::max();
  constexpr std::plus<S> mul{};
  constexpr TropicalPlus add{};
  const S top = S::of(D{m, m});
  const S xs[] = {S::of(D{0, 0}), S::of(D{0, 1}), S::of(D{5, 0}),
                  S::of(D{m - 1, m})};
  bool ok = true;
  for (const S& x : xs)
    ok = ok && mul(top, x) == top && mul(x, top) == top && add(top, x) == top &&
         add(x, top) == top;
  return ok && mul(S{}, top) == S{} && D{3, m} + D{4, 1} == D{7, m} &&
         D{m - 1, 2} + D{1, 3} == D{m, 5};
}());
}  // namespace dedekind::algebra

namespace dedekind::analysis {

// NEW-A trait registry witness (#498/#499): @c Dual<F> is a module
// over @c F.  The witness fires through the quotient-algebra
// propagation in @c dedekind.algebra:quotient.
static_assert(dedekind::algebra::is_module_v<Dual<dedekind::sets::RatExpr<>>,
                                             dedekind::sets::RatExpr<>>,
              "Dual<ℚ> is a module over ℚ — the exact-arithmetic AD instance.");

/** @section dual__ℝ_𝔻_S_Leg_Witnesses
 *  The S-leg ℝ ↪ 𝔻 (r ↦ r+0ε) is a genuine ring homomorphism, @b computed. */
namespace {
using R2_d = dedekind::numbers::QuadraticReal<2>;
using D2_d = Dual<dedekind::numbers::QuadraticReal<2>>;
constexpr R2_d a_d = R2_d{2};
constexpr R2_d b_d = R2_d{3};
static_assert(embed_ℝ_𝔻(a_d + b_d) == embed_ℝ_𝔻(a_d) + embed_ℝ_𝔻(b_d),
              "ℝ ↪ 𝔻 preserves +.");
static_assert(embed_ℝ_𝔻(a_d* b_d) == embed_ℝ_𝔻(a_d) * embed_ℝ_𝔻(b_d),
              "ℝ ↪ 𝔻 preserves ×.");
static_assert(embed_ℝ_𝔻(R2_d{}) == D2_d{}, "ℝ ↪ 𝔻 preserves 0.");
static_assert(embed_ℝ_𝔻(R2_d{1}) == D2_d{R2_d{1}, R2_d{}},
              "ℝ ↪ 𝔻 preserves 1.");
static_assert(a_d != b_d && embed_ℝ_𝔻(a_d) != embed_ℝ_𝔻(b_d),
              "ℝ ↪ 𝔻 is injective (monic).");
static_assert(embed_ℝ_𝔻(a_d).derivative() == R2_d{},
              "image of ℝ ↪ 𝔻 lies in the constant subring {ε-part = 0} ⊂ 𝔻.");
static_assert(
    dedekind::algebra::EmbedsAsSubalgebra<std::decay_t<decltype(embed_ℝ_𝔻)>>,
    "S-leg: ℝ ↪ 𝔻 (embed_ℝ_𝔻) is a Birkhoff S-leg — a monic ring embedding.");

// --- P-leg (computed): the canonical projections π_1 / π_2 recover the (val,
// --- der) coefficients and agree with the value()/derivative() aliases;
// --- reconstruction is the identity.  Corroborates the IsProduct witness
// above.
constexpr D2_d d_pair = D2_d{a_d, b_d};
static_assert(π_1(d_pair) == a_d && π_1(d_pair) == d_pair.value(),
              "P-leg: π_1 recovers the ℝ val (== value()).");
static_assert(π_2(d_pair) == b_d && π_2(d_pair) == d_pair.derivative(),
              "P-leg: π_2 recovers the ℝ der (== derivative()).");
static_assert(D2_d{π_1(d_pair), π_2(d_pair)} == d_pair,
              "P-leg: ⟨π_1, π_2⟩ reconstruction is the identity — 𝔻 ≅ ℝ × ℝ.");
}  // namespace

}  // namespace dedekind::analysis
