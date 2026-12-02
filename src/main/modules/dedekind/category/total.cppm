/**
 * @file dedekind/category/total.cppm
 * @partition :total
 * @brief The Laws of Total Algebra (The Algebraic Hierarchy).
 *
 * @section total__The_Categorical_Foundation
 * « Język jest aparatem wyznaczającym obraz świata. Struktura kategorii
 *   jest fundamentem wszelkiego poznania naukowego. »
 *  (Language is an apparatus that determines the image of the world.
 *   The structure of categories is the foundation of all scientific knowledge.)
 *  — Kazimierz Ajdukiewicz, 'Język i Poznanie' (Language and Cognition)
 *
 * @details
 * This partition defines the "Laws of Harmony" for a single species T under
 * a binary operation Op. Following the Polish School of Logic, we treat
 * these structures as species that "mature" as they gain axioms—moving
 * from the primal Magma to the perfect symmetry of an Abelian Group.
 *
 * @section total__Std_Namespace_Mappings
 * This partition asserts bidirectional mappings between algebraic hierarchy
 * concepts and standard C++ types:
 *
 * | Std type        | Highest algebraic structure                    |
 * |-----------------|------------------------------------------------|
 * | `bool`          | Rig (OR/AND), Boolean Algebra (OR/AND/NOT)     |
 * | `unsigned int`  | Abelian Group (+), Ring (+,*), Ring (XOR,AND)  |
 * | `int`           | Distributive Lattice (max,min)                 |
 * | `double`        | not a lattice: NaN breaks totality (see #934)  |
 *
 * @copyright 2026 The Dedekind Authors
 *
 * @note "I obtained scientific guidance and stimulation mainly through
 * personal mathematical contacts in Erlangen and in Gottingen. Above all I am
 * indebted to E. Fischer, from whom I received the decisive impulse to study
 * abstract algebra from an arithmetical viewpoint."
 *       -- Emmy Noether, Habilitation curriculum vitae (1919)
 *
 * @see <a href="https://github.com/vincentk/dedekind/issues/275">#275
 *     nLab algebra/category hierarchy</a> (work in progress): the quasigroup
 *     beside @c IsLoop.
 */
module;

#include <algorithm>
#include <bit>  // std::bit_width: the binary method's steps
#include <concepts>
#include <cstddef>  // for std::size_t (cyclic_order_v)
#include <functional>
#include <limits>       // for std::numeric_limits (cyclic_order_v)
#include <optional>     // nonzero: a certified divisor, or not
#include <ranges>       // concat: the free monoid's fold over a range
#include <type_traits>  // for std::false_type, std::integral_constant
#include <utility>      // std::pair: the binary method's state

export module dedekind.category:total;

import :discrete;
import :involution;  // Opposite: totality read backwards
import :morphism;
import :mereology;  // Sup / Inf
import :posetal;
import :species;
import :nno;
import :chain;  // the counting chain, for concat on n copies of one value

namespace dedekind::category {

/** @section total__Units
 *  The unit of an operation, the signature's constant: N2887's
 *  @c identity_element(Op), read as @c unit<T>(op).  Here, beside its
 *  consumers @c IsPointed / @c IsUnitalMagma / @c IsMonoid, rather than in
 *  @c :species: no partition upstream reads a unit (a chain's ends, which
 *  the walk in @c :posetal reads, are its step's fixpoints, #1110).  The
 *  registrations follow the reader: the integral and @c bool monoids (from
 *  @c :species), a truth chain's ends as the units of @c Sup / @c Inf (from
 *  @c :mereology and @c :logic), the reversed operation's (from
 *  @c :involution); and the laws that read a unit: @c PreservesUnit (from
 *  @c :morphism), the dagger's (co)isometry (from @c :involution). */

// --- THE STORAGE (Facts) ---
template <typename T, typename Op>
struct unit_registry {};  // Empty box

/** @section species__Lattice Identities */

// Signed/Floating: The Lattice (Max) identity is the absolute floor.
template <typename T, typename Op>
  requires(std::signed_integral<T> || std::floating_point<T>) &&
          (std::same_as<Op, std::ranges::greater> ||
           std::same_as<Op, std::ranges::greater_equal>)
struct unit_registry<T, Op> {
  static constexpr T value = std::numeric_limits<T>::lowest();
};

// Signed/Floating: The Lattice (Min) identity is the absolute floor.
template <typename T, typename Op>
  requires(std::signed_integral<T> || std::floating_point<T>) &&
          (std::same_as<Op, std::ranges::less> ||
           std::same_as<Op, std::ranges::less_equal>)
struct unit_registry<T, Op> {
  static constexpr T value = std::numeric_limits<T>::max();
};

/** @section species__Integral_Pointed_Species */

// The Modulo Group identity is 0.
template <typename T, typename Op>
  requires std::integral<T> &&
           (std::same_as<Op, std::plus<T>> || std::same_as<Op, std::plus<void>>)
struct unit_registry<T, Op> {
  static constexpr T value = T{0};
};

// The Modulo Group identity is 0.
template <typename T, typename Op>
  requires std::integral<T> && (std::same_as<Op, std::multiplies<T>> ||
                                std::same_as<Op, std::multiplies<void>>)
struct unit_registry<T, Op> {
  static constexpr T value = T{1};
};

/** @section species__Bitwise_Pointed_Species */

// 1. Bitwise OR/XOR Identity is 0
template <typename T, typename Op>
  requires std::integral<T> && (std::same_as<Op, std::bit_or<T>> ||
                                std::same_as<Op, std::bit_or<void>>)
struct unit_registry<T, Op> {
  static constexpr T value = T(0);
};

template <typename T, typename Op>
  requires std::integral<T> && (std::same_as<Op, std::bit_xor<T>> ||
                                std::same_as<Op, std::bit_xor<void>>)
struct unit_registry<T, Op> {
  static constexpr T value = T(0);
};

// 2. Bitwise AND Identity is All-Ones (~0)
template <typename T, typename Op>
  requires std::integral<T> && (std::same_as<Op, std::bit_and<T>> ||
                                std::same_as<Op, std::bit_and<void>>)
struct unit_registry<T, Op> {
  static constexpr T value = ~T(0);
};

// 3. Floats under Addition (Zero)
template <typename T>
  requires std::floating_point<T>
struct unit_registry<T, std::plus<T>> {
  static constexpr T value = T(0.0);
};

// 3. Floats under Multiplication (One)
template <typename T>
  requires std::floating_point<T>
struct unit_registry<T, std::multiplies<T>> {
  static constexpr T value = T(1.0);
};

// 1. Boolean 'Addition' (OR) has identity FALSE
// a ∨ false = a
template <typename Op>
  requires std::same_as<Op, std::logical_or<bool>> ||
           std::same_as<Op, std::logical_or<void>>
struct unit_registry<bool, Op> {
  static constexpr bool value = false;
};

// 2. Boolean 'Multiplication' (AND) has identity TRUE
// a ∧ true = a
template <typename Op>
  requires std::same_as<Op, std::logical_and<bool>> ||
           std::same_as<Op, std::logical_and<void>>
struct unit_registry<bool, Op> {
  static constexpr bool value = true;
};

// 3. Boolean 'XOR' (Ring Addition) has identity FALSE
// a ⊕ false = a
template <typename Op>
  requires std::same_as<Op, std::bit_xor<bool>> ||
           std::same_as<Op, std::bit_xor<void>>
struct unit_registry<bool, Op> {
  static constexpr bool value = false;
};

// --- THE LIBRARIAN (Discovery Logic) ---
// Exported so that types defined in other modules (e.g. dedekind.numbers)
// can provide explicit specializations to register their identity elements.
export template <typename T, typename Op, typename = void>
struct unit_trait : unit_registry<T, Op> {};

// Special "Discovery" track for types that define their own identity internally
template <typename T, typename Op>
struct unit_trait<T, Op, std::void_t<decltype(T::template unit_v<Op>)>> {
  static constexpr T value = T::template unit_v<Op>;
};

// --- THE SERVICE DESK (Public API) ---
/**
 * @brief The unit of @c Op at the carrier @c T, read as @c unit<T>(Op{}).
 * @details A function of the operation's value: concepts read it at compile
 *          time, an ordinary call reads it at runtime.  Registration stays
 *          with @c unit_trait / @c unit_registry, since a class template
 *          admits partial specialisation (whole families of carriers, across
 *          modules) and a function template does not.
 * @tparam T  The carrier.
 * @tparam Op The operation (deduced).
 */
export template <typename T, typename Op>
  requires requires { unit_trait<T, Op>::value; }
constexpr T unit(Op) {
  return unit_trait<T, Op>::value;
}

template <>
struct unit_trait<bool, std::bit_xor<bool>> {
  using value_type = bool;
  static constexpr bool value = false;
};

template <std::unsigned_integral T>
struct unit_trait<T, std::plus<>> {
  using value_type = T;
  static constexpr T value = 0;
};

template <std::integral T>
struct unit_trait<T, std::plus<T>> {
  using value_type = T;
  static constexpr T value = 0;
};

template <std::integral T>
struct unit_trait<T, std::multiplies<>> {
  using value_type = T;
  static constexpr T value = 1;
};

template <std::unsigned_integral T>
struct unit_trait<T, std::multiplies<T>> {
  using value_type = T;
  static constexpr T value = 1;
};

template <std::integral T>
struct unit_trait<T, std::bit_xor<T>> {
  using value_type = T;
  static constexpr T value = 0;
};

template <>
struct unit_trait<bool, std::bit_and<bool>> {
  using value_type = bool;
  static constexpr bool value = true;
};

template <std::integral T>
struct unit_trait<T, std::bit_or<>> {
  using value_type = T;
  static constexpr T value = 0;
};

/** @brief The top of the bit lattice: every bit set, @c ~T{} (an unsigned
 *  word's @c & identity; @c true on @c bool). */
template <std::unsigned_integral T>
struct unit_trait<T, std::bit_and<>> {
  using value_type = T;
  static constexpr T value = static_cast<T>(~T{});
};

/**
 * @section morphism__Lifting_2
 * The identity element of the Identity Morphism under composition
 * is the Identity Morphism itself (id ∘ id = id).
 */
template <typename T, typename Op>
struct unit_trait<Identity<T>, Op> {
  static constexpr Identity<T> value{};
};

template <typename T, std::semiregular Op>
struct unit_trait<T, detail_involution::Reversed<Op>> : unit_trait<T, Op> {};

/** @brief @c bool's ends, the identities of @c Sup and @c Inf, declared beside
 *  them: every partition that can ask (a chain walk on @c bool, as
 *  @c :equivalence does) then sees the one definition, before @c :logic's
 *  classifier-answer specialisation could give it a second. */
template <>
struct unit_trait<bool, Sup> {
  using value_type = bool;
  static constexpr bool value = false;
};

template <>
struct unit_trait<bool, Inf> {
  using value_type = bool;
  static constexpr bool value = true;
};

/** @brief A classifier answer's ends are its species' ⊥ and ⊤: the identities
 *  of @c Sup (∨) and @c Inf (∧), derived once for every answer (𝔹, K₃,
 *  @c Percentage, …), the one spelling of a truth chain's bottom and top. */
template <IsClassifierAnswer C>
  requires requires { classifier_logic_t<C>::False; }
struct unit_trait<C, Sup> {
  using value_type = C;
  static constexpr C value = C{classifier_logic_t<C>::False};
};

template <IsClassifierAnswer C>
  requires requires { classifier_logic_t<C>::True; }
struct unit_trait<C, Inf> {
  using value_type = C;
  static constexpr C value = C{classifier_logic_t<C>::True};
};

/** @concept PreservesUnit
 *  @brief A map on @c T carries the unit of @c Op to the unit of @c Op2,
 *  @f$f(e) = e'@f$, computed at the one unit: the comparison is a template
 *  argument, so a map that is no @c constexpr function object is refused
 *  rather than an error.  The unit half of a monoid homomorphism, and of a
 *  homomorphism of any signature whose operations have units.
 *  @tparam F the map.  @tparam T its carrier.  @tparam Op @tparam Op2 the
 *  operations. */
export template <typename F, typename T, typename Op, typename Op2 = Op>
concept PreservesUnit =
    std::default_initializable<std::remove_cvref_t<F>> && requires {
      requires std::bool_constant<(
          std::remove_cvref_t<F>{}(unit<T>(std::remove_cvref_t<Op>{})) ==
          unit<detail_morphism::image_t<F, T>>(
              std::remove_cvref_t<Op2>{}))>::value;
    };

/** @brief The isometry law, @b computed on an arrow @c f:
 *  @f$f^\dagger \circ f = \mathrm{id}@f$ --- the dagger is a @b left inverse.
 *  General over the dagger @c Dagger and composition @c Op (@c id is the
 *  @c Op-identity @c unit_v); @b no linearity.  @c f is an @b endo-arrow
 *  (@c Op a monoid on the single object @c T); a general @f$f:A\to B@f$
 * isometry is the multi-object case, left to the arrow surface. */
export template <typename Dagger, typename Op, typename T>
  requires std::equality_comparable<T> && requires(const T& g) {
    Op{}(Dagger{}(g), g);
    unit<T>(Op{});
  }
constexpr bool is_isometry(const T& f) {
  return Op{}(Dagger{}(f), f) == unit<T>(Op{});
}

/** @brief The coisometry law: @f$f \circ f^\dagger = \mathrm{id}@f$ --- the
 *  dagger is a @b right inverse. */
export template <typename Dagger, typename Op, typename T>
  requires std::equality_comparable<T> && requires(const T& g) {
    Op{}(g, Dagger{}(g));
    unit<T>(Op{});
  }
constexpr bool is_coisometry(const T& f) {
  return Op{}(f, Dagger{}(f)) == unit<T>(Op{});
}

/** @brief The unitary law: isometry @b and coisometry, hence
 *  @f$f^\dagger = f^{-1}@f$ (a dagger-iso).  Generalises the permutation's
 *  P° ; P = Δ check: the @b one predicate reads as "the converse is the
 * inverse" (bijection, @c Mat(𝔹)), "the transpose is the inverse" (orthogonal,
 *  @c Mat(ℝ)) and "the adjoint is the inverse" (unitary, @c Mat(ℂ)) --- the
 *  real / complex face of the same law. */
export template <typename Dagger, typename Op, typename T>
constexpr bool is_unitary(const T& f) {
  return is_isometry<Dagger, Op>(f) && is_coisometry<Dagger, Op>(f);
}

/** @concept IsIsometry
 *  @brief A @b singleton morphism-carrier @c F (its default value @b is the
 *  arrow) whose dagger is a left inverse: the @b named non-linear intermediate
 *  (Heunen &amp; Vicary).  For a value-level carrier, use the @c is_isometry
 *  predicate instead. */
export template <typename F, typename Dagger, typename Op>
concept IsIsometry = IsDagger<Dagger, F, Op> && std::default_initializable<F> &&
                     requires { requires is_isometry<Dagger, Op>(F{}); };

/** @concept IsUnitary
 *  @brief A singleton morphism-carrier whose dagger @b is its inverse (isometry
 *  @b and coisometry) --- a dagger-iso, @f$f^\dagger = f^{-1}@f$.  Hence an
 *  @c IsIsomorphism once lifted into the arrow surface (follow-up). */
export template <typename F, typename Dagger, typename Op>
concept IsUnitary = IsIsometry<F, Dagger, Op> &&
                    requires { requires is_coisometry<Dagger, Op>(F{}); };

static_assert(unit<bool>(std::logical_or<bool>{}) == false,
              "Taxonomy Error: Boolean OR identity must be False (⊥).");

static_assert(unit<bool>(std::logical_and<bool>{}) == true,
              "Taxonomy Error: Boolean AND identity must be True (⊤).");

static_assert(unit<int>(std::plus<int>{}) == 0,
              "Taxonomy Error: Integer additive identity must be 0.");

static_assert(unit<size_t>(std::multiplies<size_t>{}) == 1,
              "Taxonomy Error: Unsigned multiplicative identity must be 1.");

static_assert(unit<bool>(std::logical_or<bool>{}) == false,
              "Logic Error: Boolean Or-Monoid identity must be False.");

static_assert(unit<bool>(std::logical_and<bool>{}) == true,
              "Logic Error: Boolean And-Monoid identity must be True.");

static_assert(unit<int>(std::multiplies<>{}) == 1,
              "Axiom Error: Multiplicative identity must be 1.");

static_assert(unit<int>(std::bit_or<>{}) == 0,
              "Logic Error: Bitwise OR identity must be 0.");

// K₃'s ∨ / ∧ identities are its species' ⊥ / ⊤ (the classifier-answer rule
// above).
static_assert(unit<Ternary>(Sup{}) == Ternary::False,
              "K₃: the ∨-identity is ⊥ = False");

static_assert(unit<Ternary>(Inf{}) == Ternary::True,
              "K₃: the ∧-identity is ⊤ = True");

static_assert(unit<bool>(Sup{}) == false && unit<bool>(Inf{}) == true,
              "𝔹: the ∨ / ∧ identities are ⊥ / ⊤");

static_assert(unit<Truth<Boole>>(Sup{}).value == false &&
                  unit<Truth<Boole>>(Inf{}).value == true,
              "a truth wrapper's ends are its species' ⊥ / ⊤ too");

static_assert(unit<Kleene::Ω>(Kleene::JoinOp{}) == Kleene::False &&
                  unit<Kleene::Ω>(Kleene::MeetOp{}) == Kleene::True,
              "K₃ bounds via op-types: ⊥ = False (∨-id), ⊤ = True (∧-id)");

static_assert(!IsIsometry<int, std::bit_not<int>, std::plus<int>>,
              "int is not an isometry under (bit_not, +).");
static_assert(!IsUnitary<int, std::bit_not<int>, std::plus<int>>,
              "int is not unitary under (bit_not, +): ~0 + 0 = -1 ≠ 0.");

/** @section total__Property_Ledger: Periodicity
 *  A type is periodic if it defines a circular topology where
 *  "stepping off the edge" results in a valid, defined wrap.
 */
export template <typename T, typename Op>
struct is_periodic : std::false_type {};

export template <typename T, typename Op>
inline constexpr bool is_periodic_v = is_periodic<T, Op>::value;

/** @section total__Property_Ledger_2: Saturation
 *  A type is saturating under @c Op if it defines an extended-range
 *  topology where "stepping off the edge" escalates to a saturating
 *  value (e.g.\ the top of a bounded chain) rather than wrapping.  The
 *  archetypal carrier is a finite chain such as K₃, whose join is total
 *  by absorption at ⊤, not by wrap.
 *
 *  Distinct from @c is_idempotent_v, which says the operation is
 *  globally stable (a*a = a for all a).  Saturation is the milder
 *  claim that the operation is total because any out-of-range
 *  result has a defined saturating image.
 */
export template <typename T, typename Op>
struct is_saturating : std::false_type {};

export template <typename T, typename Op>
inline constexpr bool is_saturating_v = is_saturating<T, Op>::value;

/** @brief Path D to totality: the operation is total because the carrier is
 *  @b exact --- arithmetic with no rounding, @c Op(a,b) defined and lossless
 *  up to the carrier's out-of-memory tripwire.  The archetypes are the exact
 * number fields
 *  (@c RatExpr = ℚ, @c QuadraticReal = ℚ(√D)) under @c + and
 *  @c *.  Distinct from the three machine-finite paths, which are total by
 *  staying in a bounded range (wrap / stabilise / saturate); an exact carrier
 * is total because its arithmetic is @b closed and exact.
 *
 *  @note @b Total @b for @b all @b practical @b purposes.  ℕ, ℤ, ℚ (and the
 * reals built on ℚ) are designed so the boundary on a computation is @b
 * physical --- the deployer's chosen carrier precision, exhausted only when the
 * machine runs out of memory --- and @b explicit in the data type, not a silent
 * arithmetic wraparound.  That finite scope is one reading of Eqn 2 (a carrier
 * @b models
 * @f$\le\beth_1@f$ but @b materialises @f$<\aleph_0@f$): responsibility for the
 * boundary rests with whoever deploys, and it is clear from the type.  So this
 * trait certifies exactness-and-totality @b in @b that @b regime; keeping it a
 * distinct EXACT path (rather than folding ℚ into "saturating") records that ℚ
 * is an exact field bounded by physics, not a designed saturating semiring.
 * Opt-in (default false).
 */
export template <typename T, typename Op>
struct is_exact_total : std::false_type {};

export template <typename T, typename Op>
inline constexpr bool is_exact_total_v = is_exact_total<T, Op>::value;

/** @section total__Machine_Carriers  Which algebra each machine type is
 *  The laws of ℕ, ℤ and ℚ are certified on their term algebras
 *  (@c sets::NatExpr, @c IntExpr, @c RatExpr), not on machine types.  A
 *  machine type is the algebra its operations are:
 *  - an unsigned word of @c w bits is the ring @f$\mathbb{Z}/2^w@f$, its
 *    operations periodic (below): @c std::size_t is @f$\mathbb{Z}/2^{64}@f$,
 *    not ℕ, and @c 0 − 1 is its largest value;
 *  - a signed word is the machine's ℤ with undefined behaviour on overflow:
 *    an operator surface (@c Has*Operators), no law;
 *  - @c double and @c float are IEEE 754's arithmetic and carry no law:
 *    @c + is not associative, and @c == is no equivalence (NaN).
 *  @c sets::canonical is the identity on each, so generic code calls it
 *  uniformly; the embeddings into the term algebras are the declared arrows
 *  (@c embed_uint_ℕ_, @c embed_sint_ℤ_, @c sets::from for a double).
 */
/**
 * Unsigned integers are natively periodic under
 * addition/subtraction/multiplication; multiplication where it is defined on
 * the whole word (@c HasTotalProduct: not @c unsigned @c short's).
 **/
// The unsigned words wrap: ℤ/2^w.  bool is std::unsigned_integral too, but
// std::plus<bool> is ∨ (the sum truncates), which saturates and has no
// inverses: bool's rig is spelled logical_or / logical_and below, and
// std::plus<bool> is registered as nothing.
template <typename T>
  requires std::unsigned_integral<T> && (!std::same_as<T, bool>)
struct is_periodic<T, std::plus<T>> : std::true_type {};

template <typename T>
  requires std::unsigned_integral<T> && (!std::same_as<T, bool>)
struct is_periodic<T, std::minus<T>> : std::true_type {};

template <typename T>
  requires std::unsigned_integral<T> && (!std::same_as<T, bool>) &&
           HasTotalProduct<T>
struct is_periodic<T, std::multiplies<T>> : std::true_type {};

// XOR is Periodic (Order 2), ensuring its totality
template <std::integral T>
struct is_periodic<T, std::bit_xor<T>> : std::true_type {};

/**
 * @concept IsPeriodic
 * @brief Taxonomic Decorator: Certifies that an operation is circular (wraps).
 * This is the "Safety Certificate" for machine totality.
 */
export template <typename T, typename Op>
concept IsPeriodic = is_periodic_v<T, Op>;

/**
 * @concept IsSaturating
 * @brief Taxonomic Decorator: certifies that an operation reaches
 *        out-of-range values via a saturating escalation (e.g.\
 *        @f$\pm \aleph_0@f$) rather than wrapping or being undefined.
 *
 * @details The one-op sibling of @c IsAbsorptive.  Where absorption
 * names the law that one operation collapses pairs through another
 * (a lattice fact), saturation names the law that an operation
 * escalates to a fixed sentinel on out-of-range inputs (an
 * extended-range fact).  Both feed @c category:total's
 * @c IsTotal pragmatic certificate via their underlying trait
 * variables; @c IsTotal in @c :total reaches for the trait
 * variable @c is_saturating_v directly so the upstream layer does
 * not depend on this partition's concept-level surface.
 */
export template <typename T, typename Op = std::plus<T>>
concept IsSaturating = is_saturating_v<T, Op>;

/**
 * @concept IsExactTotal
 * @brief Taxonomic Decorator: certifies that an operation is total because it
 *        is exact, with no edge to wrap, saturate or stop at (ℕ's @c NatExpr,
 *        ℤ's @c IntExpr, ℚ).
 *
 * @details The exact sibling of @c IsSaturating, over the trait variable
 * @c is_exact_total_v that @c is_total reads as its arm D.  Where a law
 * holds only if the carrier's @c Op is faithful (the shift arithmetic of a
 * translation graph), this is the gate.
 */
export template <typename T, typename Op = std::plus<T>>
concept IsExactTotal = is_exact_total_v<T, Op>;

/**
 * @concept IsClosedUnder
 * @brief @c (S, @c Op) is closed under a binary operation: @c
 *        Op{}(s_1, @c s_2) returns a value of type @c S for any
 *        @c S-typed operands.  The textbook closure axiom expressed
 *        structurally — no opt-in trait needed because closure is
 *        deducible from the operator's signature.
 *
 *  @b Relationship @b to @b @c IsTotal (defined further down): @c
 *  IsTotal is the @b stronger axiomatic claim that the operation is
 *  total as a function @c S @c × @c S @c → @c S (defined for all
 *  inputs, achieved via one of the periodic / idempotent / saturating /
 *  exact paths).  @c IsClosedUnder is purely about the operator's return
 *  type; it does @b not promise totality.  So @c IsTotal<T, @c Op>
 *  implies @c IsClosedUnder<T, @c Op>, but not vice-versa: @c int
 *  under @c std::plus<> satisfies @c IsClosedUnder (the operator
 *  returns @c int) but not @c IsTotal (signed overflow is UB).  The
 *  three concepts @c IsClosedUnder / @c IsTotal / @c IsClosureForcing
 *  (in @c :total) are siblings:
 *
 *    * @c IsClosedUnder<S, @c Op> — structural: signature returns @c S.
 *    * @c IsTotal<S, @c Op> — axiomatic: defined for all inputs AND
 *      returns @c S.
 *    * @c IsClosureForcing<Op, @c S, @c T> — operation is total with
 *      a @b wider codomain @c T, and @c T is the universal recipient
 *      (the smallest carrier closing @c Op over @c S inputs).
 *
 *  Used positively as a witness ("ℕ is closed under +") and
 *  negatively in @c HasClosureForcingShape ("ℕ is @b not closed
 *  under −").  See @c docs/design/carrier-lattice.md, the
 *  "elementwise dual" section.
 */
export template <typename S, typename Op>
concept IsClosedUnder = requires(const S& a, const S& b) {
  { Op{}(a, b) } -> std::same_as<S>;
};

/**
 * @concept IsClosedUnderUnary
 * @brief Unary closure variant: @c Op{}(s) returns @c S for any
 *        @c S-typed operand.  ℕ has @b no @c IsClosedUnderUnary
 *        for @c std::negate<> (negation of a positive natural would
 *        need to land outside ℕ).
 */
export template <typename S, typename Op>
concept IsClosedUnderUnary = requires(const S& a) {
  { Op{}(a) } -> std::same_as<S>;
};

/** @brief @c (T, @c Op) is closed under @c Op, where @c Op may be either
 *         binary or unary.  Distinct from @c IsClosedUnder (binary) so
 *         call sites that need a specific arity stay typo-proof. */
export template <typename T, typename Op>
concept IsClosedUnderEither = IsClosedUnder<T, Op> || IsClosedUnderUnary<T, Op>;

/** @section total__totality
 *
 *  The totality certificate: a carrier's operation is defined on every pair
 *  (it is a magma).  Five sufficient paths, each a pragmatic certificate and
 *  none a canonical taxonomy boundary.  Four are @b declared by the carrier in
 *  @c :species: periodicity (modular wrap), idempotence (globally stable),
 *  saturation (escalation to an extended-range sentinel), exactness (exact
 *  arithmetic with no rounding, bounded only by the out-of-memory tripwire).
 *  The fifth is @b read @b off @b the @b construction here: a carrier built
 *  from a base algebra computes with the base's operations, so it is total
 *  exactly when those are, by whatever path certified them.
 *
 *  The first three are @b machine-finite (totality by staying in a bounded
 *  range); the fourth lets a genuinely exact number field be a Magma --- and
 *  hence reach @c IsField --- rather than being excluded as
 *  "non-machine-total".  It is registered for @c RatExpr = ℚ and
 *  @c QuadraticReal = ℚ(√D), and for ℕ's @c NatExpr and ℤ's @c IntExpr.
 *  A saturating carrier is total via @c is_saturating instead.  (The two
 *  postures are distinct and a carrier picks exactly one.)  The named
 *  concept @c IsSaturating that wraps @c is_saturating_v lives in
 *  @c dedekind.category:mereology; here we reach for the underlying trait
 *  variables directly so this upstream-foundational layer does not depend on
 *  that partition.
 */

/** @brief A carrier's @b construction: @c D is built from a base algebra and
 *  computes with the base's operations.  @c ::type is the base; @c
 *  ::times_mixes_plus says whether @c D's × multiplies out (a quotient of a
 *  polynomial ring, the Cauchy product: the base's × @b and +) or stays
 *  componentwise (a product, a subalgebra: the base's × alone).  Declared once
 *  per construction leg in @c dedekind.algebra (H / P / S / F), never per
 *  carrier; a carrier declaring two legs is ambiguous here, honestly.
 *  @tparam D the constructed carrier. */
export template <typename D>
struct construction_base {};

/** @brief @c D declares a construction: a base and the shape of its ×.
 *  @tparam D the candidate carrier. */
export template <typename D>
concept IsConstructed = requires {
  typename construction_base<D>::type;
  { construction_base<D>::times_mixes_plus } -> std::convertible_to<bool>;
};

/** @brief Path E to totality: @b by @b construction.  Defined below
 *  @c is_total, which it recurses into on the base.
 *  @tparam T the carrier.
 *  @tparam Op the operation on @c T. */
export template <typename T, typename Op>
struct is_total_by_construction : std::false_type {};

/** @brief Value form of @c is_total_by_construction.
 *  @tparam T the carrier.
 *  @tparam Op the operation on @c T. */
export template <typename T, typename Op>
inline constexpr bool is_total_by_construction_v =
    is_total_by_construction<T, Op>::value;

/** @brief The certificate.  @c Op is taken up to cv/ref (a @c const @c Inf
 *  keys the same registration as @c Inf).
 *  @tparam T the carrier.
 *  @tparam Op the operation on @c T. */
export template <typename T, typename Op>
struct is_total
    : std::bool_constant<
          is_periodic_v<T, std::remove_cvref_t<Op>> ||     // A: wraps
          is_idempotent_v<T, std::remove_cvref_t<Op>> ||   // B: stable
          is_saturating_v<T, std::remove_cvref_t<Op>> ||   // C: escalates
          is_exact_total_v<T, std::remove_cvref_t<Op>> ||  // D: exact
          is_total_by_construction_v<T, std::remove_cvref_t<Op>>  // E: built
          > {};

/** @brief Value form of @c is_total.
 *  @tparam T the carrier.
 *  @tparam Op the operation on @c T. */
export template <typename T, typename Op>
inline constexpr bool is_total_v = is_total<T, Op>::value;
/** @brief The opposite operation is total where the operation is, read off
 *  the value form, which sees registrations on the struct and on the value.
 *  @tparam T the carrier.  @tparam Op the operation. */
template <typename T, std::semiregular Op>
struct is_total<T, detail_involution::Reversed<Op>>
    : std::bool_constant<is_total_v<T, Op>> {};
/** @brief A qualified operation is total where the operation is: the paths
 *  read the unqualified operation, and so does every specialisation.
 *  @tparam T the carrier.  @tparam Op the operation. */
template <typename T, typename Op>
  requires(!std::same_as<Op, std::remove_cvref_t<Op>>)
struct is_total<T, Op>
    : std::bool_constant<is_total_v<T, std::remove_cvref_t<Op>>> {};

// Path E, read off the construction: + is computed with the base's +; × with
// the base's × and, where it multiplies out, the base's + as well.
template <IsConstructed D>
struct is_total_by_construction<D, std::plus<D>>
    : is_total<typename construction_base<D>::type,
               std::plus<typename construction_base<D>::type>> {};

template <IsConstructed D>
struct is_total_by_construction<D, std::multiplies<D>>
    : std::bool_constant<
          is_total_v<typename construction_base<D>::type,
                     std::multiplies<typename construction_base<D>::type>> &&
          (!construction_base<D>::times_mixes_plus ||
           is_total_v<typename construction_base<D>::type,
                      std::plus<typename construction_base<D>::type>>)> {};

// --- Laws by construction ----------------------------------------------------
// The equational laws are read off the construction the same way.  Every
// construction adds componentwise (coefficientwise), so the laws of + are the
// base's.  Where × stays the base's × (a product, a subalgebra) its laws are
// the base's too; where × multiplies out (a quotient of a polynomial ring, the
// Cauchy product) its associativity, commutativity and distributivity rest on
// the base's commutative-ring laws --- + associative and commutative, ×
// associative, × distributive over + --- and commutativity of × on the base's
// as well.  A carrier whose × needs more registers its own, more specialised
// rule (@c Complex<R> gates on @c IsRng<R>), which wins by specialisation.

/** @brief The base's laws that a multiplied-out × rests on.
 *  @tparam B the base carrier. */
template <typename B>
concept CommutativeRingLaws =
    associative<B>(std::plus<B>{}) && commutative<B>(std::plus<B>{}) &&
    associative<B>(std::multiplies<B>{}) &&
    distributive<B>(std::multiplies<B>{}, std::plus<B>{});

template <IsConstructed D>
inline constexpr bool is_associative_v<D, std::plus<D>> =
    associative<typename construction_base<D>::type>(
        std::plus<typename construction_base<D>::type>{});
template <IsConstructed D>
inline constexpr bool is_commutative_v<D, std::plus<D>> =
    commutative<typename construction_base<D>::type>(
        std::plus<typename construction_base<D>::type>{});
template <IsConstructed D>
inline constexpr bool is_associative_v<D, std::multiplies<D>> =
    associative<typename construction_base<D>::type>(
        std::multiplies<typename construction_base<D>::type>{}) &&
    (!construction_base<D>::times_mixes_plus ||
     CommutativeRingLaws<typename construction_base<D>::type>);
template <IsConstructed D>
inline constexpr bool is_commutative_v<D, std::multiplies<D>> =
    commutative<typename construction_base<D>::type>(
        std::multiplies<typename construction_base<D>::type>{}) &&
    (!construction_base<D>::times_mixes_plus ||
     CommutativeRingLaws<typename construction_base<D>::type>);
/** @brief Rule (H, S, P): a construction's @c × distributes over its @c +
 *  where its base's does, @b inferred from the base.
 *  @details Derivation.  @c D is built from a base @c B by a homomorphic
 *  image, a subalgebra or a product, each with @c B's operations: a
 *  quotient computes on representatives, a subalgebra restricts, a product
 *  works componentwise.  Each of the three keeps every identity of @c B
 *  (Birkhoff's HSP theorem, the easy direction), and
 *  @c a·(b+c) = @c a·b + a·c is an identity.  Where @c D's @c × multiplies
 *  out (a quotient of a polynomial ring: its product is a sum of products of
 *  coefficients), expanding both sides uses @c B's commutative-ring laws as
 *  well, so those are premises too.  A carrier whose @c × needs more states
 *  its own, more specialised rule (@c Complex<R> asks @c IsRng<R>).
 *  @tparam D the constructed carrier. */
template <IsConstructed D>
struct infers_distributive<D, std::multiplies<D>, std::plus<D>>
    : std::bool_constant<
          distributes_v<typename construction_base<D>::type,
                        std::multiplies<typename construction_base<D>::type>,
                        std::plus<typename construction_base<D>::type>> &&
          (!construction_base<D>::times_mixes_plus ||
           CommutativeRingLaws<typename construction_base<D>::type>)> {};

/**
 * @concept IsDistributive
 * @brief The "glue" of a rig: @c a*(b+c) = @c a*b + a*c, @b declared or
 *        @b inferred.
 * @details Holds where the law is an axiom of the carrier, declared in the
 * registry and listed in the ledger (@c is_distributive_v, @c :species), or
 * where a rule derives it from other certified facts
 * (@c infers_distributive): the power of an operation over it
 * (@c :species), a construction from its base (above), a chain from its
 * order, @c bool's connectives from its chain and a word's bitwise
 * operations from @c bool's (@c :mereology), ℤ/N from ℤ
 * (@c :morphologies).  The one atom, @c DistributesOver (@c :species), is
 * shared with the lattice concepts upstream, which therefore subsume this
 * one.
 * @tparam T the carrier.  @tparam Mul the operation that distributes.
 * @tparam Add the operation it distributes over.
 */
export template <typename T, typename Mul, typename Add>
concept IsDistributive = DistributesOver<T, Mul, Add>;

/**
 * @concept IsTotal
 * @brief The Master Safety Certificate for Level 0: @c is_total, as a concept.
 */
export template <typename T, typename Op>
concept IsTotal = is_total_v<T, Op>;

/**
 * @concept IsTotalArrow
 * @brief A Morphism whose domain species admits no undefined (hazard) values.
 * @details ∀x ∈ Domain: f(x) is valid (not a hazard).
 *
 * A morphism is "Total" when it is defined for every element of its domain.
 * This corresponds to functions that cannot produce undefined behaviour (e.g.
 * overflow, division by zero). The criterion is structural: the domain species
 * must use `bool` as its logic type, which is only satisfied by species whose
 * arithmetic wraps predictably (e.g. `unsigned int`, `bool`).
 */
export template <typename F>
concept IsTotalArrow =
    IsArrow<F> && std::same_as<typename GetLogic<domain_t<F>>::type::Ω, bool>;

/**
 * @concept IsPointed
 * @brief A type @c T has a chosen identity element under operation @c Op.
 * @details Replaces the missing `HasIdentity` for Level 0.1.  The identity
 *          element is looked up via the @c unit_v trait registered in
 *          @c :species; @c IsPointed pins the existence claim at the concept
 *          level.  Re-homed from @c :species to @c :total under #637 ---
 *          this is universal-algebra content (chosen-element witness for a
 *          (T, Op) pair), conceptually adjacent to @c IsMagma / @c
 *          IsUnitalMagma / @c IsMonoid below, not species-level.
 */
export template <typename T, typename Op>
concept IsPointed = requires {
  { unit_trait<T, Op>::value } -> std::convertible_to<T>;
};

static_assert(IsPointed<bool, std::logical_or<bool>>,
              "Pointed: Booleans must have an additive identity (false).");
static_assert(IsPointed<bool, std::logical_and<bool>>,
              "Pointed: Booleans must have a multiplicative identity (true).");
static_assert(IsPointed<int, std::plus<int>>,
              "Pointed: Integers must have an additive identity (0).");
static_assert(IsPointed<int, std::multiplies<int>>,
              "Pointed: Integers must have a multiplicative identity (1).");
static_assert(IsPointed<double, std::plus<double>>,
              "Pointed: Doubles must have an additive identity (0).");
static_assert(IsPointed<double, std::multiplies<double>>,
              "Pointed: Doubles must have a multiplicative identity (1).");

/** @section total__Pointed_ConstantMorphism_Factories
 *
 * @details Re-homed from @c :discrete under #637 (the constant morphisms
 * here use @c IsPointed, which is universal-algebra content).  The @c
 * ConstantMorphism construct itself stays in @c :discrete; what lives
 * here is the algebra-flavoured layer that picks out the identity
 * element of @c (B, Op) and wraps it as a constant morphism @c A @c → @c B.
 */

/**
 * @brief @c unit_registry specialisation for @c ConstantMorphism<A, B>.
 *        Registers the constant-at-identity-element-of-@c B as the identity
 *        element of @c ConstantMorphism<A, B> under operation @c Op.
 */
template <typename A, typename B, typename Op>
  requires IsPointed<B, Op>
struct unit_registry<ConstantMorphism<A, B>, Op> {
  static constexpr ConstantMorphism<A, B> value{unit<B>(Op{})};
};

/**
 * @brief @c zero<A, B, Op>(): the constant morphism @c A @c → @c B that
 *        maps everything to the @c Op-identity element of @c B.
 *        Defaults to @c std::plus<B> (additive identity, i.e. zero); with
 *        @c std::multiplies<B> it is the constant at one.
 */
export template <typename A, typename B, typename Op = std::plus<B>>
  requires IsPointed<B, Op>
constexpr auto zero() {
  return ConstantMorphism<A, B>{unit<B>(Op{})};
}

static_assert(IsPointed<decltype(zero<int, int>()), std::plus<int>>);
static_assert(IsPointed<decltype(zero<int, int, std::multiplies<int>>()),
                        std::multiplies<int>>);

// Functional correctness: maps to the Op-identity element.
static_assert(
    zero<int, int, std::plus<int>>()(123) == 0,
    "Logic Error: Zero mapping failed to return the identity element.");

/** @section total__Constant_Variance
 *  A constant arrow is monotone and antitone under every @b reflexive order
 *  on its codomain, @c Op(x, @c y) giving @c Op(c, @c c), and neither under
 *  a strict one, @c c @c < @c c failing; so the registration asks the
 *  codomain's reflexivity (@c :mereology).  The converse, that monotone and
 *  antitone make an arrow constant, holds on a connected domain, a chain,
 *  and is not applied (#981).  @c zero() returns a constant arrow and has
 *  these facts with it. */
template <typename A, typename B, typename Op>
  requires is_reflexive_v<B, Op>
inline constexpr bool is_monotone_v<ConstantMorphism<A, B>, Op> = true;
template <typename A, typename B, typename Op>
  requires is_reflexive_v<B, Op>
inline constexpr bool is_antimonotone_v<ConstantMorphism<A, B>, Op> = true;
static_assert(IsConstantArrow<ConstantMorphism<int, int>> &&
                  IsMonotone<ConstantMorphism<int, int>> &&
                  IsAntiMonotone<ConstantMorphism<int, int>>,
              "a constant arrow is monotone and antitone under <=, reflexive");
static_assert(!IsMonotone<ConstantMorphism<int, int>, std::less<>> &&
                  !IsAntiMonotone<ConstantMorphism<int, int>, std::less<>>,
              "and neither under <, strict: c < c fails");
static_assert(
    IsConstantArrow<Compose<Identity<int>, ConstantMorphism<int, int>>> &&
        IsConstantArrow<Compose<ConstantMorphism<int, int>, Identity<int>>> &&
        !IsConstantArrow<Compose<Identity<int>, Identity<int>>>,
    "g ∘ f is constant as soon as either leg is, by the engine");
static_assert(IsConstantArrow<decltype(zero<int, int>())>,
              "zero() is a constant arrow");

// 3. Verify it is a Total Arrow (defined for all x in Domain)
static_assert(IsTotalArrow<decltype(zero<int, int>())>,
              "Totality Error: zero() must be total constant over its domain.");

/**
 * @concept IsMagma
 * @brief T × T → T (The Base Total Species).
 * @details A Magma is the most primitive algebraic structure: a set T together
 * with a binary operation Op that is closed (the result stays in T) and total
 * (defined for every pair of inputs). No further axioms are required.
 *
 * In the Dedekind taxonomy, `unsigned int` with wrapping addition is a Magma,
 * while `int` with standard addition is not (signed overflow is undefined
 * behaviour and therefore a "hazard").
 */
export template <typename T, typename Op>
concept IsMagma = IsTotal<T, Op> && IsClosedUnder<T, Op>;

// REJECTION: Signed addition is NOT a Magma (No Periodicity, No Idempotency).
// It is correctly identified as a Hazard/Partial function.
static_assert(!IsMagma<int, std::plus<int>>);

/**
 * @concept IsUnitalMagma
 * @brief A Magma with a global Identity (0 or 1).
 */
export template <typename T, typename Op>
concept IsUnitalMagma = IsMagma<T, Op> && IsPointed<T, Op>;

/**
 * @concept IsInvertible
 * @brief A pointed (T, Op) where every element has an Op-inverse.
 * @details Re-homed from @c :species under #637, alongside @c IsPointed
 *          which it composes with.  The underlying @c is_invertible_v
 *          trait stays in @c :species as the trait-registry surface.
 */
export template <typename T, typename Op>
concept IsInvertible = IsPointed<T, Op> && is_invertible_v<T, Op>;

/**
 * @concept IsLoop
 * @brief A UnitalMagma with Inverses (-x).
 * @note "A Group without the Associativity Axiom."
 */
export template <typename T, typename Op>
concept IsLoop = IsUnitalMagma<T, Op> && IsInvertible<T, Op>;

/**
 * @concept IsSemigroup
 * @brief An Associative Magma.
 * @details Adds associativity to the Magma: (a ⊕ b) ⊕ c = a ⊕ (b ⊕ c).
 * This is the foundational property that allows operations to be "chained"
 * without ambiguity, enabling sequential composition.
 */
export template <typename T, typename Op>
concept IsSemigroup = IsMagma<T, Op> && IsAssociative<T, Op>;

/**
 * @concept IsCommutativeSemigroup
 * @brief An Associative Magma where the operation is also commutative.
 * @details Extends `IsSemigroup` with the symmetry axiom: a ⊕ b = b ⊕ a.
 */
export template <typename T, typename Op>
concept IsCommutativeSemigroup = IsSemigroup<T, Op> && IsCommutative<T, Op>;

/**
 * @concept IsMonoid
 * @brief A Semigroup with a two-sided Identity element.
 * @details Adds a neutral element `e` such that e ⊕ a = a = a ⊕ e for all a.
 * `bool` with `logical_or` is a Monoid (identity = `false`);
 * `unsigned int` with `plus` is a Monoid (identity = 0).
 */
export template <typename T, typename Op>
concept IsMonoid = IsSemigroup<T, Op> && IsUnitalMagma<T, Op>;

/** @concept IsMonoidHomomorphism
 *  @brief A map between two monoids, @c (T, Op) and its image under @c Op2,
 *  that carries the operation, declared on every pair, and the unit to the
 *  unit, computed (@c :morphism's @c PreservesUnit).  @tparam F the map.
 *  @tparam T its carrier.  @tparam Op @tparam Op2 the operations. */
export template <typename F, typename T, typename Op, typename Op2 = Op>
concept IsMonoidHomomorphism =
    IsMonoid<T, std::remove_cvref_t<Op>> &&
    IsMonoid<detail_morphism::image_t<F, T>, std::remove_cvref_t<Op2>> &&
    IsMagmaHomomorphism<F, T, Op, Op2> && PreservesUnit<F, T, Op, Op2>;

/**
 * @concept IsCommutativeMonoid
 * @brief A Monoid where the operation is commutative.
 * @details Both `bool` (OR, AND) and `unsigned int` (multiplication) satisfy
 * this level. Importantly, `unsigned int` with multiplication is a
 * CommutativeMonoid but not a Group (no multiplicative inverse for 2).
 */
export template <typename T, typename Op>
concept IsCommutativeMonoid = IsMonoid<T, Op> && IsCommutative<T, Op>;

static_assert(IsCommutativeMonoid<bool, std::logical_or<bool>>);
static_assert(IsCommutativeMonoid<bool, std::logical_and<bool>>);

/**
 * @brief The fact that @c Mult on @c T is the @b power of the monoid
 *        @c (T, Add), with @c T's own elements as the counts: two claims.
 *        (i) @c x @c Mult @c n is @c n copies of @c x under @c Add, an
 *        element @c n read as a count; (ii) the counts add under @c Add:
 *        the copies of @c m @c Add @c n are those of @c m and then those of
 *        @c n.
 * @details Claim (ii) is what makes the count's type the carrier, and the
 * rule below uses it: without it the exponent law fails.  On @c bool with
 * @c Add @c = @c && and @c x @c Mult @c n @c = @c n @c ? @c x @c : @c true,
 * the AND-power, claim (i) holds and (ii) does not (@c false @c && @c true
 * counts no copies, @c false and @c true count none and one), and indeed
 * @c && does not distribute over itself so (Copilot on #1256).  Counts are
 * taken in the quotient the action factors through: modulo @f$2^n@f$ in an
 * @c n-bit word, where @f$2^n@f$ copies of any @c x are its unit; and with
 * one copy as many as two where @c Add is idempotent (@c bool under @c ∨).
 * Only a monoid has powers (no copies give its unit), so the fact is read
 * with @c IsMonoid (@c IsPowerOf, below).  A declaration states both claims;
 * three ways it comes to hold:
 * - by construction, where a type's @c Mult is written as that iteration,
 *   or is the map a free monoid's universal property gives (the counts
 *   themselves, the free monoid on one generator): nothing to declare;
 * - by evaluation, on a finite carrier: @c bool's, below, is checked at
 *   every argument;
 * - by declaration, where @c Mult is a primitive, as a machine word's
 *   @c * is: unsigned arithmetic is modulo @f$2^n@f$ (ISO C++
 *   [basic.fundamental]), so @c x*n is the @c n-fold sum of @c x (i) and
 *   the word's @c + is the counts' sum modulo @f$2^n@f$ (ii).  On @c bool,
 *   whose @c + and @c * convert back to @c bool, @c + is @c ∨ and @c * is
 *   @c ∧: no copies of @c a give @c false, one or more give @c a (i), and
 *   @c ∨ adds counts with one copy as many as two (ii).
 * A struct, so that a fact at a family of types is found across modules.
 * @tparam T the carrier.  @tparam Mult the power.  @tparam Add the monoid's
 * operation.
 */
export template <typename T, typename Mult, typename Add>
struct is_power_of : std::false_type {};
export template <typename T, typename Mult, typename Add>
inline constexpr bool is_power_of_v = is_power_of<T, Mult, Add>::value;

/** @brief @c Mult is the power of the monoid @c (T, Add): the fact, where
 *  there is a monoid for it to be a fact about.  The fact is asked first, so
 *  that the monoid is looked for only where a power is claimed. */
export template <typename T, typename Mult, typename Add>
concept IsPowerOf = is_power_of_v<T, Mult, Add> && IsMonoid<T, Add>;

/** @brief Declared: on an unsigned word whose product does not promote past
 *  @c int (@c HasTotalProduct), @c * is the power of @c +. */
template <typename T>
  requires HasTotalProduct<T>
struct is_power_of<T, std::multiplies<T>, std::plus<T>> : std::true_type {};

/** @brief Checked, not declared: on @c bool, AND is the power of XOR, as
 *  @c * is the power of @c + in @f$\mathbb{Z}/2@f$.  Both claims, each at
 *  all four arguments: (i) no copies of @c a under @c ^ give its unit,
 *  @c false, one copy gives @c a; (ii) @c ^ adds counts modulo 2, the
 *  quotient the action factors through (two copies of @c a are
 *  @c a @c ^ @c a @c = @c false). */
template <>
struct is_power_of<bool, std::bit_and<bool>, std::bit_xor<bool>>
    : std::bool_constant<std::bit_and<bool>{}(false, false) == false &&
                         std::bit_and<bool>{}(true, false) == false &&
                         std::bit_and<bool>{}(false, true) == false &&
                         std::bit_and<bool>{}(true, true) == true &&
                         std::bit_xor<bool>{}(false, false) == false &&
                         std::bit_xor<bool>{}(false, true) == true &&
                         std::bit_xor<bool>{}(true, false) == true &&
                         std::bit_xor<bool>{}(true, true) == false> {};

/** @brief Rule (action): the power of a commutative monoid's operation
 *  distributes over it, @b inferred.
 *  @details Derivation.  Let @c (T, +) be a commutative monoid and write
 *  @c x·n for @c n copies of @c x under @c +, none being the unit.
 *  - @c x·(m+n) = @c x·m + x·n: @c m+n copies of @c x are @c m copies and
 *    then @c n copies, by claim (ii) of the fact and associativity (the
 *    exponent law of a monoid; the map @c n @c ↦ @c x·n is the homomorphism
 *    from the counts that sends @c 1 to @c x, unique by the universal
 *    property of the iterator).
 *  - @c (x+y)·n = @c x·n + y·n: @c n copies of @c x+y are regrouped into
 *    the @c x's and the @c y's, by associativity and commutativity (in a
 *    commutative monoid @c x @c ↦ @c x·n is an endomorphism).
 *  Both say that a section of @c Mult is a homomorphism of @c Add, which is
 *  what distributivity is.  The registry's law is the first
 *  (@c a*(b+c) = @c a*b + a*c), which needs the monoid alone; the rule asks
 *  commutativity too and so certifies both sides, as a semiring asks.  The
 *  count's own sum is the carrier's, and the action respects it: in a word
 *  @f$2^n@f$ copies of any @c x sum to zero, so wrap-around does not
 *  disturb it; on @c bool, where @c true+true is @c true, two copies of
 *  @c x are @c x, since @c ∨ is idempotent.  The same uniqueness gives
 *  @c m·n = @c n·m on the counts (both maps preserve @c + in each argument
 *  and agree at @c (1, 1)); that law is not read here.
 *  @tparam T the carrier, which is also the count.  @tparam Mult the power.
 *  @tparam Add the monoid's operation. */
template <typename T, typename Mult, typename Add>
  requires IsPowerOf<T, Mult, Add>
struct infers_distributive<T, Mult, Add>
    : std::bool_constant<IsCommutativeMonoid<T, Add>> {};
/** @brief The same law at the transparent function objects, read off the
 *  typed ones, for the unsigned words alone: there the transparent
 *  operators compute the typed ones up to the conversion back to the word
 *  (@c HasTotalProduct).  Not in general: a transparent operator returns
 *  what the operands' own operator does, which need not be @c T (Copilot on
 *  #1256). */
template <typename T>
  requires HasTotalProduct<T>
struct infers_distributive<T, std::multiplies<>, std::plus<>>
    : std::bool_constant<distributes_v<T, std::multiplies<T>, std::plus<T>>> {};

// A word's * over +: an unsigned word's holds, inferred and not declared; a
// signed one's is refused (its + is no monoid: overflow is undefined).
static_assert(
    !is_distributive_v<unsigned int, std::multiplies<unsigned int>,
                       std::plus<unsigned int>> &&
        distributive<unsigned int>(std::multiplies<unsigned int>{},
                                   std::plus<unsigned int>{}) &&
        distributive<unsigned int>(std::multiplies<>{}, std::plus<>{}),
    "an unsigned word's * distributes over +: inferred, * being the power "
    "of +");
static_assert(!distributive<int>(std::multiplies<int>{}, std::plus<int>{}) &&
                  !distributive<int>(std::multiplies<>{}, std::plus<>{}),
              "a signed word's * over + is refused: signed overflow is "
              "undefined, so (int, +) is no monoid");
static_assert(
    !is_distributive_v<bool, std::bit_and<bool>, std::bit_xor<bool>> &&
        distributive<bool>(std::bit_and<bool>{}, std::bit_xor<bool>{}),
    "on bool, & distributes over ^: inferred, & being the power of ^ "
    "(checked on the four cases)");

// Strictly False: Multiplication on integers is NOT a Total Commutative Monoid
// (integer overflow). It is also NOT a group (no integer inverse for 2).
static_assert(!IsCommutativeMonoid<int, std::multiplies<int>>);
static_assert(IsCommutativeMonoid<unsigned int, std::multiplies<unsigned int>>);

/**
 * @concept IsGroup
 * @brief A Monoid with two-sided Inverses (The Perfect Symmetry).
 * @details Every element a has a unique inverse a⁻¹ such that a ⊕ a⁻¹ = e.
 * `unsigned int` with addition is a Group (modular inverse exists for every
 * element in Z/2ⁿZ). Signed `int` with addition is not, as overflow is
 * undefined behaviour.
 */
export template <typename T, typename Op>
concept IsGroup = IsMonoid<T, Op> && IsLoop<T, Op>;

// REJECTION: subtraction on uint is NOT a Group (no negative results).
// While it is periodic (wraps), it lacks the inverse axiom in the positive
// domain.
static_assert(!IsGroup<unsigned int, std::minus<unsigned int>>);

/**
 * @concept IsAbelianGroup
 * @brief A Commutative Group.
 * @details `unsigned int` with addition (Z/2ⁿZ) is the canonical example:
 * addition wraps, every element has a modular inverse, and a + b = b + a.
 */
export template <typename T, typename Op>
concept IsAbelianGroup = IsGroup<T, Op> && IsCommutative<T, Op>;

// Strictly True: Unsigned addition is a Total Abelian Group (Z/2^nZ).
static_assert(IsAbelianGroup<unsigned int, std::plus<unsigned int>>);

/**
 * @brief Opt-in trait: is @c (T, Op) a \emph{cyclic} abelian group?
 *
 * @details Closes #378.  A cyclic group is an abelian group generated
 * by a single element.  Every cyclic group is isomorphic to
 * @f$\mathbb{Z}/n\mathbb{Z}@f$ for some @f$n \ge 1@f$ (finite cyclic)
 * or to @f$\mathbb{Z}@f$ itself (infinite cyclic).  In this library,
 * all finite cyclic carriers that matter --- @c unsigned int /
 * @c unsigned long / @c size_t under @c std::plus (wrapping at
 * @f$2^w@f$), @c ExtensionalCardinal<W> under @c std::plus,
 * @c morphologies::Modular<N> under @c std::plus --- are cyclic
 * specialisations of the abelian-group case.
 *
 * The trait is struct-backed (@c is_cyclic_group<T, Op>) so
 * SpeciesTraits-based discovery works across module boundaries.
 * Default @c false; carrier author declares finiteness / cyclicity
 * (C++ concepts cannot derive it from a type signature).
 */
export template <typename T, typename Op>
struct is_cyclic_group : std::false_type {};

/** @brief Shorthand access to the @c is_cyclic_group trait. */
export template <typename T, typename Op>
inline constexpr bool is_cyclic_group_v = is_cyclic_group<T, Op>::value;

/**
 * @brief The order @f$n@f$ of a cyclic group (its cardinality).
 *
 * @details A positive value @f$n@f$ signals a finite cyclic group
 * of that order.  The sentinel value @c 0 covers two distinct cases
 * the trait does not distinguish: the infinite cyclic case
 * (isomorphic to @f$\mathbb{Z}@f$) and the finite cyclic case whose
 * order overflows @c std::size_t (e.g.\ @c uint64_t under @c std::plus
 * on a 64-bit platform, where the order @f$2^{64}@f$ is not
 * representable as @c std::size_t).
 */
export template <typename T, typename Op>
struct cyclic_order : std::integral_constant<std::size_t, 0> {};

export template <typename T, typename Op>
inline constexpr std::size_t cyclic_order_v = cyclic_order<T, Op>::value;

/**
 * @concept IsCyclicGroup
 * @brief A cyclic abelian group: the honest concept name for
 * @f$\mathbb{Z}/n\mathbb{Z}@f$ carriers and their machine-backed cousins.
 *
 * @details Composes @c IsAbelianGroup with the finite-cyclicity
 * opt-in @c is_cyclic_group_v.  Does \emph{not} require
 * @c cyclic_order_v > 0 --- that would exclude the infinite cyclic
 * case @f$\mathbb{Z}@f$, which is also genuinely cyclic (generated
 * by 1).
 */
export template <typename T, typename Op>
concept IsCyclicGroup = IsAbelianGroup<T, Op> && is_cyclic_group_v<T, Op>;

/** @section total__IsCyclicGroup_witnesses_for_primitive_unsigned_integrals
 *
 * Every @c std::unsigned_integral @c T under @c std::plus<T> is a
 * cyclic group: addition wraps modulo @c 2^N (with @c N the bit
 * width), and @c T(1) generates the whole group.  Specialisations
 * live here rather than in @c :species because they extend the
 * @c is_cyclic_group / @c cyclic_order struct templates declared
 * in @c :total, so the specialisations must be provided from this
 * partition.
 */
// Exclude bool: `std::plus<bool>(true, true)` is `true` (promotion to
// int gives 2, then conversion back to bool), not `false`, so `true`
// has no additive inverse and (bool, +) isn't a group.  The library
// models bool's additive-group structure via `std::bit_xor<bool>`
// instead (see `:species`).
template <std::unsigned_integral T>
  requires(!std::same_as<T, bool>)
struct is_cyclic_group<T, std::plus<T>> : std::true_type {};

// Order of the (T, +) cyclic group is 2^N where N = bit width of T.
// `std::numeric_limits<T>::digits` gives N for unsigned integral
// types (no sign bit).  For types where 2^N overflows std::size_t
// (e.g. N >= 64 on a 64-bit platform), report 0 ("order not
// representable as std::size_t"); callers treating 0 as "finite but
// oversized" should switch to a wider trait.
template <std::unsigned_integral T>
  requires(!std::same_as<T, bool>)
struct cyclic_order<T, std::plus<T>>
    : std::integral_constant<
          std::size_t, (std::numeric_limits<T>::digits <
                        std::numeric_limits<std::size_t>::digits)
                           ? (std::size_t{1} << std::numeric_limits<T>::digits)
                           : std::size_t{0}> {};

// `unsigned int` under + is the canonical primitive cyclic group.
static_assert(IsCyclicGroup<unsigned int, std::plus<unsigned int>>,
              "unsigned int under + must be a cyclic group (wraps mod 2^N).");

/**
 * @concept IsRig
 * @brief A Semiring without Negatives (Addition is a Monoid).
 * @details A Rig ("Ring without negatives") provides two monoidal operations
 * that distribute over each other. `bool` with (OR, AND) and `unsigned int`
 * with (+, *) are both Rigs. Neither has an additive inverse, so they stop
 * short of a Ring.
 *
 * Textbook note: In standard algebra literature, `semiring` is often used for
 * this structure, while `rig` is the explicit mnemonic "ring without
 * negatives".
 */
export template <typename T, typename Add, typename Mult>
concept IsRig = IsCommutativeMonoid<T, Add> && IsMonoid<T, Mult> &&
                IsDistributive<T, Mult, Add>;

// Strictly True: bool with OR/AND is a Rig (but not a Ring, no subtraction).
static_assert(IsRig<bool, std::logical_or<bool>, std::logical_and<bool>>);
// Strictly True: unsigned int is a Rig (no negative integers).
static_assert(IsRig<unsigned int, std::plus<unsigned int>,
                    std::multiplies<unsigned int>>);

/**
 * @concept IsRng
 * @brief A Ring without Identity (Multiplication is a Semigroup).
 * @details Provides an Abelian Group for addition and a Semigroup for
 * multiplication, with distribution. Called "Rng" (Ring without the
 * multiplicative identity "i").
 *
 * Textbook note: This is also commonly described as a "ring without unity".
 */
export template <typename T, typename Add, typename Mult>
concept IsRng = IsAbelianGroup<T, Add> && IsSemigroup<T, Mult> &&
                IsDistributive<T, Mult, Add>;

/**
 * @concept IsSemiring
 * @brief Alias for `IsRig`: a general multi-operation species.
 * @details The term "semiring" is used in some literature as a synonym for
 * "rig." In this library it is an exact alias for `IsRig`.
 */
export template <typename T, typename Add, typename Mult>
concept IsSemiring = IsRig<T, Add, Mult>;

/**
 * @concept IsRing
 * @brief The Perfect Species (Rig ∩ Rng).
 * @details A Ring combines an Abelian Group for addition and a Monoid for
 * multiplication, with mutual distributivity. `unsigned int` with (+, *)
 * forms a Ring (arithmetic in Z/2ⁿZ). Signed `int` does not satisfy this
 * partition's totality requirements due to undefined overflow.
 */
export template <typename T, typename Add, typename Mult>
concept IsRing = IsRig<T, Add, Mult> && IsRng<T, Add, Mult>;

// Strictly True: int with modular addition/multiplication is a Ring.
// (Assuming we use a modular_plus to stay in the :total partition).
static_assert(IsRing<unsigned int, std::plus<unsigned int>,
                     std::multiplies<unsigned int>>);

// `Modular<N>` is a total ring (axiomatic periodicity) — asserted in
// `morphologies:cyclic`, where the carrier now lives (see #378).

/**
 * @concept IsCommutativeRing
 * @brief A Ring whose multiplication is commutative.
 * @details Every commutative ring satisfies all of @c IsRing plus the
 * requirement that @c a * b == b * a for all @c a, @c b. The rationals
 * @c ℚ, reals @c ℝ, Gaussian rationals @c ℚ(i), and @c Modular<N> for
 * every @c N are commutative rings; @c M_2(ℝ) (2×2 real matrices) is a
 * ring but @emph{not} commutative.
 */
export template <typename T, typename Add, typename Mult>
concept IsCommutativeRing = IsRing<T, Add, Mult> && IsCommutative<T, Mult>;

/**
 * @concept IsField
 * @brief The axiomatic field witness --- a commutative ring
 *        whose multiplicative structure is an abelian group (zero
 *        excluded, by convention on @c is_invertible_v).
 *
 * @details A field is a commutative ring in which every non-zero
 * element has a multiplicative inverse. Canonical examples: @c ℚ,
 * @c ℝ, @c ℂ, and the Gaussian rationals @c ℚ(i).
 *
 * The concept composes two existing pieces of the category tower:
 *
 *   1. @c IsCommutativeRing<T, Add, Mult> --- ring laws plus
 *      commutativity of multiplication.
 *   2. @c IsAbelianGroup<T, Mult> --- the multiplicative structure
 *      is itself an abelian group.
 *
 * The strict mathematical definition --- "every \emph{non-zero}
 * element is multiplicatively invertible" --- cannot be stated in a
 * C++ concept (concepts reason about types, not values). A carrier
 * opts into the multiplicative-group witness by specialising
 * @c is_invertible_v<T, Mult> / @c inverse_trait<T, Mult> to assert
 * the field-level claim; zero is understood excluded.  This is the
 * same mechanism the library already uses for additive inverses
 * (e.g. @c is_invertible_v<Modular<N>, std::plus> = true).
 *
 * @note The concept is deliberately \emph{axiomatic}: no operator
 *       requirements, consistent with the @c category:total layer's
 *       convention that structural concepts check species traits
 *       rather than operator syntax. The operator-bearing witness
 *       --- which additionally requires @c operator/, @c .inverse(),
 *       and @c std::divides --- is @c dedekind::algebra::IsField,
 *       which \emph{builds on} this concept by composing it with
 *       @c IsDivisionRing.
 *
 * Downstream call sites that currently reach for
 * @c dedekind::algebra::HasFieldOperators will retarget to
 * @c IsField<T, Add, Mult> once carriers such as @c RatExpr,
 * @c Complex<R>, and the relevant composites register the full
 * ring- plus multiplicative-group-trait specialisations. That work
 * is tracked under epic #374 and in particular #371 (axiom-hook
 * auto-lifter).
 */
export template <typename T, typename Add, typename Mult>
concept IsField = IsCommutativeRing<T, Add, Mult> && IsAbelianGroup<T, Mult>;

/** @section total__Certified_Divisors  The divisor as a type
 *  A field's division is total on @f$T \times T^*@f$, never on @f$T \times
 *  T@f$: the one value it refuses is certified away by the divisor's type, so
 *  no term denotes @f$1/0@f$ and the refusal has one place, the check into
 *  @f$T^*@f$.  Which type that is, the carrier says: @c divisor_of<T> names
 *  it, @c T itself by default, for the carriers whose division is total
 *  (IEEE: @f$x/0@f$ is a value) or partial by the word's own posture
 *  ([expr.mul]/4); @c NonZero<T> for a field that certifies.  The generic
 *  surface (@c HasGroupOperatorsMul, @c IsDivisionRing, @c IsDense) asks for
 *  division by @c divisor_t<T>. */
export template <typename T>
struct divisor_of {
  using type = T;
  /** @brief The check where the carrier's division takes the whole carrier
   *  (the words, IEEE): the value itself except zero.  The type certifies
   *  nothing there, and a zero divisor is undefined for a word
   *  ([expr.mul]/4) and an infinity for IEEE, neither a quotient a caller
   *  asked for.  @param t the value. */
  static constexpr std::optional<T> check(const T& t)
    requires std::equality_comparable<T> && std::default_initializable<T>
  {
    if (t == T{}) return std::nullopt;
    return t;
  }
};
/** @brief The type of a certified divisor of @c T.  @tparam T the carrier. */
export template <typename T>
using divisor_t = typename divisor_of<T>::type;

/** @brief Whether the refinement @c R of @c T holds only non-zero values, by
 *  its own invariant: a declared law, read by @c NonZero's converting
 *  constructor (ℚ's @c Positive registers itself).  @tparam R the refinement.
 *  @tparam T the carrier. */
export template <typename R, typename T>
struct is_nonzero_refinement : std::false_type {};
export template <typename R, typename T>
inline constexpr bool is_nonzero_refinement_v =
    is_nonzero_refinement<R, T>::value;

/** @brief A value of @c T that is not @c T{}, certified by its type: a
 *  divisor.  Built by @c nonzero (the one check, an optional), by a literal
 *  other than zero (refused by constraint), by a refinement that declares
 *  itself non-zero, or by the closure laws below: in a field a product of
 *  non-zeros is non-zero, an inverse is, a negation is.  Widens to @c T
 *  implicitly, the inclusion @f$T^* \subset T@f$.  @tparam T the carrier. */
export template <typename T>
class NonZero;
export template <typename T>
  requires std::equality_comparable<T> && std::default_initializable<T>
constexpr std::optional<NonZero<T>> nonzero(const T& t);

export template <typename T>
class NonZero {
 public:
  using Domain = T;
  /** @return the value, in @c T. */
  constexpr T value() const { return value_; }
  /** @brief The inclusion @f$T^* \subset T@f$. */
  constexpr operator T() const { return value_; }  // NOLINT
  /** @brief A refinement that declares itself non-zero (@c
   *  is_nonzero_refinement): its value, certified by that law.
   *  @tparam R the refinement.  @param r the value. */
  template <typename R>
    requires is_nonzero_refinement_v<R, T> && requires(const R& r) {
      { r.value() } -> std::convertible_to<T>;
    }
  constexpr NonZero(const R& r) : value_(r.value()) {}  // NOLINT
  /** @brief A literal other than zero: zero is refused by the constraint.
   *  @tparam N the literal. */
  template <auto N>
    requires(N != 0) && requires { T{N}; }
  static consteval NonZero literal() {
    return NonZero{T{N}};
  }
  constexpr bool operator==(const NonZero&) const = default;
  /** @brief In a field, @f$ab \neq 0@f$ for @f$a, b \neq 0@f$: no zero
   *  divisors. */
  friend constexpr NonZero operator*(const NonZero& a, const NonZero& b)
    requires IsField<T, std::plus<T>, std::multiplies<T>> &&
             requires(const T& x, const T& y) {
               { x * y } -> std::convertible_to<T>;
             }
  {
    return NonZero{T(a.value_ * b.value_)};
  }
  /** @brief @f$1/a \neq 0@f$: the field's division by a certified divisor,
   *  applied to its unit. */
  constexpr NonZero inverse() const
    requires requires(const T& t, const NonZero& d) {
      T{1};
      { t / d } -> std::convertible_to<T>;
    }
  {
    return NonZero{T(T{1} / *this)};
  }
  /** @brief @f$a / b = a \cdot b^{-1} \neq 0@f$. */
  friend constexpr NonZero operator/(const NonZero& a, const NonZero& b)
    requires IsField<T, std::plus<T>, std::multiplies<T>>  // inverse applies
  {
    return a * b.inverse();
  }
  /** @brief @f$-a \neq 0@f$: negation is injective and fixes zero. */
  constexpr NonZero operator-() const
    requires requires(const T& t) {
      { -t } -> std::convertible_to<T>;
    }
  {
    return NonZero{T(-value_)};
  }

 private:
  constexpr explicit NonZero(T v) : value_(std::move(v)) {}
  template <typename U>
    requires std::equality_comparable<U> && std::default_initializable<U>
  friend constexpr std::optional<NonZero<U>> nonzero(const U& u);
  T value_;
};

/** @brief The check into @f$T^*@f$: the value, certified, or nothing at zero.
 *  The one refusal point of a field's division.  @param t the value. */
export template <typename T>
  requires std::equality_comparable<T> && std::default_initializable<T>
constexpr std::optional<NonZero<T>> nonzero(const T& t) {
  if (t == T{}) return std::nullopt;
  return NonZero<T>{t};
}

/** @brief The check into a carrier's certified divisors, whatever their type:
 *  the one its @c divisor_of names, by the check that names it (@c nonzero
 *  for @c NonZero<T>, a unit's check for 𝔻, zero refused where the carrier
 *  divides by itself).  One function, so no overload is left for a caller's
 *  constraints to decide.  @param t the value. */
export template <typename T>
  requires requires(const T& t) { divisor_of<T>::check(t); }
constexpr std::optional<divisor_t<T>> divisor(const T& t) {
  return divisor_of<T>::check(t);
}

/**
 * @concept IsJoinSemilattice
 * @brief A Semilattice used as the "join" (least upper bound / ∨) half of a
 * Lattice. In `bool` this is `logical_or`; in `int` it is `max`.
 */
export template <typename T, typename Op = std::bit_or<>>
concept IsJoinSemilattice = IsTotal<T, Op> && IsOrderJoinSemilattice<T, Op>;

/**
 * @concept IsMeetSemilattice
 * @brief A Semilattice used as the "meet" (greatest lower bound / ∧) half of a
 * Lattice. In `bool` this is `logical_and`; in `int` it is `min`.
 */
export template <typename T, typename Op = std::bit_and<>>
concept IsMeetSemilattice = IsTotal<T, Op> && IsOrderMeetSemilattice<T, Op>;

/**
 * @concept IsLattice
 * @brief compatibility alias for order-lattice refinement.
 * @details Combines a JoinSemilattice and a MeetSemilattice with the
 * absorption identities: a ∨ (a ∧ b) = a and a ∧ (a ∨ b) = a.
 * `bool` with (OR, AND) and `int` with (max, min) are Lattices.
 *
 * This alias now delegates order laws to `:posetal`
 * (`IsOrderLatticeOperations`) and keeps `:total` totality guards on the
 * selected operators.
 *
 * The defaults are the operator surface, @c | and @c &
 * (@c std::bit_or<> / @c std::bit_and<>): the lattice as it is spelled.  A
 * chain's (max, min) is named explicitly (@c Sup, @c Inf); on @c int the
 * defaults are the bit lattice 2³², not the order.
 */
export template <typename T, typename Join = std::bit_or<>,
                 typename Meet = std::bit_and<>>
concept IsLattice = IsTotal<T, Join> && IsTotal<T, Meet> &&
                    IsOrderLatticeOperations<T, Join, Meet>;

/**
 * @concept IsDistributiveLattice
 * @brief compatibility alias for distributive order lattices.
 * @details
 * Formal Laws:
 * 1. a ∨ (b ∧ c) = (a ∨ b) ∧ (a ∨ c)  [Join over Meet]
 * 2. a ∧ (b ∨ c) = (a ∧ b) ∨ (a ∧ c)  [Meet over Join]
 *
 * Std namespace mappings:
 * - `bool`   with (`std::logical_or`, `std::logical_and`) is a Distributive
 *            Lattice. This corresponds to the classical two-element Boolean
 *            lattice {false < true}.
 * - `int`    with (`Sup`, `Inf`) is a Distributive
 *            Lattice.  This corresponds to the total order on integers.
 * - `double` is @b not a lattice carrier: NaN breaks reflexivity / totality, so
 *            the `:species` lattice-law blanket is gated on a certified total
 *            order (@c SupInfLattice) and excludes raw floats (see #934).
 *
 * Note: (unsigned int, XOR, AND) is a Ring, not a Lattice, because XOR is not
 * idempotent.
 */
export template <typename T, typename Join = std::bit_or<>,
                 typename Meet = std::bit_and<>>
concept IsDistributiveLattice =
    IsLattice<T, Join, Meet> &&
    IsOrderDistributiveLatticeOperations<T, Join, Meet>;

/**
 * @concept IsBoundedLattice
 * @brief A @ref IsLattice whose join and meet each carry an identity: the
 *        bottom @f$\bot@f$ (@c unit<T>(Join{})) and top @f$\top@f$
 *        (@c unit<T>(Meet{})).
 * @details A lattice is @b bounded when it has a least and a greatest element,
 * @f$a \vee \bot = a@f$ and @f$a \wedge \top = a@f$; equivalently its join- and
 * meet-semilattices are each an @ref IsMonoid (commutativity is already forced
 * by @ref IsLattice, so only the identity is new here).  For @c bool the
 * bounds are @c false (@f$\bot@f$, the @c logical_or identity) and @c true
 * (@f$\top@f$, the @c logical_and identity).  Adding the bounds @b expands the
 * signature from @c Alg(∧,∨) to @c Alg(∧,∨,⊥,⊤) (two nullary constants), so
 * bounded lattices are a variety over the @b expanded signature, not a
 * subvariety of @c Alg(∧,∨) --- compare a unital ring expanding @c Alg(+,×)
 * with the constant @c 1.
 *
 * @note Name disambiguation.  Two siblings carry related names in other
 * partitions: @c dedekind::sets::IsBoundedLattice<S> (1-param, @c :mereology)
 * is the @b IsSet / powerset-specific bounded lattice, and @c
 * dedekind::category::IsBoundedLatticeCategory (@c :lattice) is the
 * @b relation-based categorical reading.  This one is the operation-parametric
 * @b variety concept (matching the un-suffixed ring-ladder names @c IsRing /
 * @c IsField in this partition).  The @c :mereology sibling is only used within
 * @c namespace @c dedekind::sets, where its own declaration wins unqualified
 * lookup, so the shared name does not collide in practice.
 */
export template <typename T, typename Join = std::bit_or<>,
                 typename Meet = std::bit_and<>>
concept IsBoundedLattice =
    IsLattice<T, Join, Meet> && IsMonoid<T, Join> && IsMonoid<T, Meet>;

/**
 * @brief Opt-in complement law: @c T carries a complement @c Not w.r.t. the
 *        bounded lattice @c (Join, Meet), i.e. @f$a \vee \neg a = \top@f$ and
 *        @f$a \wedge \neg a = \bot@f$ for every @c a.
 * @details Like the other algebraic laws (@c is_idempotent_v /
 * @c is_absorptive_v) this is an opt-in trait defaulting to @c false; a carrier
 * registers @c true and @b backs it with a computed witness at the registration
 * site (the complement identity is a per-element fact the concept machinery
 * cannot enumerate generically).  Kept local to @c :total because @ref
 * IsBooleanAlgebra is its only consumer; promote to @c :species if reused.
 */
export template <typename T, typename Join, typename Meet, typename Not>
inline constexpr bool is_complemented_v = false;

/** @brief The bit lattice of an unsigned word is complemented by @c ~:
 *  @c a @c | @c ~a is every bit, @c a @c & @c ~a none.  Not @c bool, whose
 *  @c ~ promotes (@c ~true is @c -2) and is no involution
 *  (@c std::logical_not is @c bool's complement). */
template <std::unsigned_integral T>
  requires(!std::same_as<T, bool>)
inline constexpr bool
    is_complemented_v<T, std::bit_or<>, std::bit_and<>, std::bit_not<>> = true;

/**
 * @concept IsBooleanAlgebra
 * @brief The @b top of the @b Boolean-algebra variety @c Alg(∨,∧,¬,⊥,⊤): a
 *        @b complemented @b distributive bounded lattice --- the ∨/∧/¬ analogue
 *        of @ref IsField topping the (signature-expanded) ring variety.
 * @details @f$(T, \vee, \wedge, \neg, \bot, \top)@f$ with distributivity and
 * complements.  @c bool under @c (logical_or, logical_and, logical_not) is the
 * initial Boolean algebra @f$\mathbb{B} = \{\bot < \top\}@f$.  This is the
 * @b variety reading (operation-parametric, Birkhoff), distinct from the
 * relation-based @c category::IsBooleanLatticeCategory in @c :lattice.
 *
 * @note This is @b not the top of the pure two-operation variety @c Alg(∧,∨)
 * (which tops at @ref IsDistributiveLattice).  Complement @c ¬ and the bounds
 * @c ⊥/⊤ @b expand the signature to @c Alg(∨,∧,¬,⊥,⊤); the pure @c (∧,∨)
 * reducts of Boolean algebras are not even HSP-closed --- a 3-element chain is
 * a @c (∧,∨)-sublattice of the 4-element Boolean algebra yet has no complement.
 *
 * @c Not is required to be a genuine unary operation @c T @c → @c T
 * (@ref IsClosedUnderUnary), not merely a trait key: the @c is_complemented_v
 * certificate alone would let a non-callable @c Not satisfy the concept, so a
 * consumer could not actually @b apply the advertised complement.  The closure
 * clause makes @c ¬a well-formed before the semantic law is trusted.
 */
export template <typename T, typename Join = std::bit_or<>,
                 typename Meet = std::bit_and<>, typename Not = std::bit_not<>>
concept IsBooleanAlgebra =
    IsBoundedLattice<T, Join, Meet> && IsDistributiveLattice<T, Join, Meet> &&
    IsClosedUnderUnary<T, Not> && is_complemented_v<T, Join, Meet, Not>;

// The defaults spell the lattice as | & ~: an unsigned word is the Boolean
// algebra of its bits; a chain's (max, min) is a lattice named explicitly.
static_assert(IsBooleanAlgebra<unsigned>,
              "unsigned under | & ~ is the Boolean algebra 2³²");
static_assert(IsDistributiveLattice<int> &&
                  IsDistributiveLattice<int, Sup, Inf>,
              "int carries two lattices: the bits (the default) and the order");

// Upstream ownership locks: :total aliases must track :posetal refinements.
static_assert(IsMeetSemilattice<int, Inf> ==
              (IsTotal<int, Inf> && IsOrderMeetSemilattice<int, Inf>));
static_assert(IsJoinSemilattice<int, Sup> ==
              (IsTotal<int, Sup> && IsOrderJoinSemilattice<int, Sup>));
static_assert(IsMeetSemilattice<int, Inf> ==
              (IsTotal<int, Inf> && IsOrderMeetSemilattice<int, Inf>));
static_assert(IsLattice<int, Sup, Inf> ==
              (IsTotal<int, Sup> && IsTotal<int, Inf> &&
               IsOrderLatticeOperations<int, Sup, Inf>));
static_assert(IsDistributiveLattice<int, Sup, Inf> ==
              (IsTotal<int, Sup> && IsTotal<int, Inf> &&
               IsOrderLatticeOperations<int, Sup, Inf> &&
               IsOrderDistributiveLatticeOperations<int, Sup, Inf>));

// bool is a Distributive Lattice (AND/OR are both idempotent)
static_assert(
    IsDistributiveLattice<bool, std::logical_or<bool>, std::logical_and<bool>>);

// Lattice laws for integers under max/min (Total Order).
static_assert(IsDistributiveLattice<int, Sup, Inf>);

// The two atoms as semirings and as distributive lattices, each at its own
// signature and with its units, the distributive law inferred in every case
// (the action rule in :species, the chain rule in :mereology) and declared
// in none.
static_assert(
    IsSemiring<std::size_t, std::plus<std::size_t>,
               std::multiplies<std::size_t>> &&
        unit<std::size_t>(std::plus<std::size_t>{}) == 0 &&
        unit<std::size_t>(std::multiplies<std::size_t>{}) == 1 &&
        !is_distributive_v<std::size_t, std::multiplies<std::size_t>,
                           std::plus<std::size_t>>,
    "(size_t, +, ×, 0, 1) is a semiring; × over + is inferred: × is the "
    "power of +");
static_assert(
    IsSemiring<bool, std::logical_or<bool>, std::logical_and<bool>> &&
        unit<bool>(std::logical_or<bool>{}) == false &&
        unit<bool>(std::logical_and<bool>{}) == true &&
        !is_distributive_v<bool, std::logical_and<bool>, std::logical_or<bool>>,
    "(bool, ||, &&, false, true) is a semiring; && over || is inferred from "
    "the chain false < true");
static_assert(
    IsDistributiveLattice<bool, std::logical_or<bool>,
                          std::logical_and<bool>> &&
        IsDistributiveLattice<bool, Sup, Inf> &&
        IsDistributiveLattice<std::size_t, Sup, Inf> &&
        !is_distributive_v<std::size_t, Sup, Inf>,
    "bool under (||, &&) and under (Sup, Inf), and size_t under (Sup, Inf), "
    "are distributive lattices, both laws inferred from the order");
static_assert(
    IsDistributiveLattice<bool> && IsDistributiveLattice<std::size_t> &&
        !is_distributive_v<std::size_t, std::bit_and<>, std::bit_or<>>,
    "and under the bitwise (|, &), the concept's default, from bool's law");

/** @section total__Lattice_Variety_Ladder (#809)
 *
 * The lattice varieties, pinned on @f$\mathbb{B}@f$ = @c bool under
 * @c (logical_or, logical_and, logical_not) --- the ∧/∨ mirror of the ring
 * ladder (@ref IsRng ... @ref IsField) above.  Two orthogonal directions climb
 * here: equational @b refinement within the @b pure signature @c Alg(∧,∨)
 * (Semilattice ⊂ Lattice ⊂ DistributiveLattice), and signature @b expansion
 * (@ref IsBoundedLattice adds the nullary bounds @c ⊥/⊤; @ref IsBooleanAlgebra
 * adds the unary complement @c ¬) --- exactly as the ring ladder expands
 * @c Alg(+,×) with @c 1 and inverses to reach @ref IsField.  The bounds on
 * @c bool are @f$\bot@f$ = @c false (join identity) and @f$\top@f$ = @c true
 * (meet identity).
 */

// bool is complemented under (∨, ∧, ¬): a ∨ ¬a = ⊤ (true), a ∧ ¬a = ⊥ (false).
// The registration below is BACKED by this computed witness over all of bool.
static_assert(std::logical_or<bool>{}(false, std::logical_not<bool>{}(false)) &&
                  std::logical_or<bool>{}(true, std::logical_not<bool>{}(true)),
              "bool complement law: a ∨ ¬a = ⊤ for every a.");
static_assert(!std::logical_and<bool>{}(false,
                                        std::logical_not<bool>{}(false)) &&
                  !std::logical_and<bool>{}(true,
                                            std::logical_not<bool>{}(true)),
              "bool complement law: a ∧ ¬a = ⊥ for every a.");
template <>
inline constexpr bool
    is_complemented_v<bool, std::logical_or<bool>, std::logical_and<bool>,
                      std::logical_not<bool>> = true;

// 𝔹 = bool sits at the top.  The rungs are NOT one linear chain, and they mix
// two kinds of step:
//   * equational refinement, SAME signature Alg(∧,∨):
//         (Join/Meet)Semilattice ⊂ Lattice ⊂ DistributiveLattice
//   * signature EXPANSION (new operations) --- a variety over a LARGER
//     signature, NOT a subvariety of Alg(∧,∨):
//         + bounds ⊥,⊤   → BoundedLattice   over Alg(∧,∨,⊥,⊤)
//         + complement ¬  → BooleanAlgebra   over Alg(∨,∧,¬,⊥,⊤)
// Bounded and Distributive are independent (int/(max,min) is distributive but
// unbounded, see below); BooleanAlgebra is their meet PLUS the ¬ expansion:
//
//        BooleanAlgebra = bounded ∧ distributive ∧ complemented
//        [Alg(∨,∧,¬,⊥,⊤)]
//         /            \
//   BoundedLattice      DistributiveLattice  ← the pure-Alg(∧,∨) top
//   [Alg(∧,∨,⊥,⊤)]  \  / [Alg(∧,∨)]
//                 IsLattice
//                     |
//              (Join/Meet)Semilattice
//
static_assert(IsJoinSemilattice<bool, std::logical_or<bool>>);
static_assert(IsMeetSemilattice<bool, std::logical_and<bool>>);
static_assert(IsLattice<bool, std::logical_or<bool>, std::logical_and<bool>>);
static_assert(
    IsBoundedLattice<bool, std::logical_or<bool>, std::logical_and<bool>>,
    "𝔹 is a bounded lattice: ⊥ = false (∨-identity), ⊤ = true (∧-identity).");
static_assert(IsBooleanAlgebra<bool, std::logical_or<bool>,
                               std::logical_and<bool>, std::logical_not<bool>>,
              "𝔹 is the initial Boolean algebra --- the top of the expanded "
              "signature Alg(∨,∧,¬,⊥,⊤).");

// (No `!IsBooleanAlgebra<int, max, min>` negative: it would not cleanly isolate
// the complement rung --- in this encoding (int, max, min) also lacks
// registered bounds ⊥/⊤, so the rejection is over-determined.  A clean
// "distributive but not complemented" isolation needs a genuinely bounded
// finite chain carrier (e.g. a 3-element chain, where an interior point has no
// complement); not currently a typed carrier, so left to a follow-up rather
// than asserted muddily. The signature-expansion prose above already states
// that DistributiveLattice is the Alg(∧,∨) top and BooleanAlgebra is the
// ¬-expansion.)

/** @section total__Boolean_Ring_Negative_Proof */

using XOR = std::bit_xor<unsigned int>;
using AND = std::bit_and<unsigned int>;

// This MUST be false because XOR is not idempotent.
static_assert(!IsIdempotent<unsigned int, XOR>);

// This MUST be false because a ^ (a & b) != a.
static_assert(
    !IsAbsorptive<unsigned int, XOR, AND>,
    "Taxonomy Error: Boolean Ring operations must NOT be absorptive.");

// The Final Verdict:
static_assert(!IsLattice<unsigned int, XOR, AND>,
              "Taxonomy Error: A Boolean Ring is a Ring, not a Lattice.");

// ===========================================================================
// Closure-forcing operators (concept-only vocabulary, slice of #432)
// ===========================================================================
//
// Textbook reference: when an operation is well-defined on a smaller
// carrier @c S as a function @c S @c × @c S @c → @c T (or @c S @c →
// @c T for the unary case) but @c S itself is @b not closed under it,
// the operation is @b closure-forcing.  The operator's existence with
// the wider codomain @c T @b is the structure-forcing axiom expressed
// in code, and @c T is canonically the @b smallest carrier in the
// lattice that closes the operation — i.e., @c T @c = @c F(S) under
// the relevant free-functor adjunction (Grothendieck construction for
// ℕ → ℤ via @c −; field of fractions for ℤ → ℚ via @c ÷; etc.).
//
// See @c docs/design/carrier-lattice.md for the broader discussion
// and the relationship to the @c :functor / @c :natural / @c :species
// vocabularies.
//
// Concept-only here: structural-shape clause is deducible; the
// universal-property clause (@c T is the @b smallest closing carrier,
// not just @b a closing carrier) lives one layer above the type-
// checker and is carried by the engineer's opt-in trait
// @c is_closure_forcing_v, in the same pattern as @c
// is_associative_v / @c is_saturating.  Concrete trait specialisations
// live next to the carriers they pin.

/**
 * @concept HasClosureForcingShape
 * @brief @b Structural shape: @c Op{} sends @c (A, A) → B (binary)
 *        or @c A → B (unary) with @c A @c ≠ @c B.  Pure deducible
 *        clause of @c IsClosureForcing.  The universal-property side
 *        — that @c B is the @b smallest carrier closing @c Op over
 *        @c A — is carried by the @c is_closure_forcing_v opt-in
 *        trait below.
 *
 *  @c A @c ≠ @c B is the structural witness that something widens; if
 *  @c A @c = @c B the operation is closed and @c IsClosureForcing
 *  doesn't apply.
 */
export template <typename Op, typename A, typename B>
concept HasClosureForcingShape =
    !std::same_as<A, B> &&
    (requires(const A& a) {
      { Op{}(a) } -> std::same_as<B>;
    } || requires(const A& a1, const A& a2) {
      { Op{}(a1, a2) } -> std::same_as<B>;
    });

/**
 * @brief Opt-in trait carrying the universal-property clause of
 *        @c IsClosureForcing — the engineer's honesty obligation that
 *        @c B is the @b canonical (smallest) carrier closing @c Op
 *        over @c A inputs.  C++ concepts cannot quantify universally,
 *        so this part of the witness is asserted, not deduced.
 *        Pattern mirrors @c is_associative_v / @c is_saturating.
 *
 *  Specialise for each concrete @c (Op, A, B) triple where the
 *  universal-property holds — typically next to the carrier
 *  definitions, so the canonicality claim is visible alongside the
 *  carrier choice.
 */
export template <typename Op, typename A, typename B>
inline constexpr bool is_closure_forcing_v = false;

/**
 * @concept IsClosureForcing
 * @brief @b Composite: structural shape + opt-in canonicality.  The
 *        full witness that @c Op @b is the closure-forcing operator
 *        @c A @c → @c B (or @c A @c × @c A @c → @c B), with @c B the
 *        canonical recipient.
 *
 *  Operationally: @c IsClosureForcing<std::negate<>, @c N, @c Z> would
 *  witness that unary minus on ℕ is the Grothendieck embedding's
 *  operator-level shadow, and @c std::minus<> the binary case.
 */
export template <typename Op, typename A, typename B>
concept IsClosureForcing =
    HasClosureForcingShape<Op, A, B> && is_closure_forcing_v<Op, A, B>;

/** @section total__Concat
 *  @brief The free monoid's fold, @c concat, the canonical fold of a monoid:
 *  a range folded under the operation from its unit (the Jlt paper's
 *  Listings 2 to 4).  Its specialisation, licensed by associativity, folds
 *  @c n copies of one value, any @c IsCopies range, by the binary method, one
 * squaring per bit of @c n (Knuth, TAOCP 2 §4.6.3).  Resolution picks it over
 * the plain fold, its parameter being the more specific.  @param r the range.
 * @param op the operation. */
export template <IsBoundedRange R, typename T = std::ranges::range_value_t<R>,
                 typename Op = std::plus<T>>
  requires IsMonoid<T, Op>
constexpr T concat(R r, Op op = {}) {
  return std::ranges::fold_left(std::move(r), unit<T>(op), op);
}
/** @brief The counting chain of @c n under a constant arrow,
 *  @c n >> chain<N>() >> constant(x), is @c n copies of @c x, counted in the
 *  chain's own word.  @param r the chain. */
export template <IsCountWord N, IsConstantArrow F>
constexpr N copies_count(
    const unfold_view<N, Mapped<N, StepCoalgebra<N, Prior<N>>, F>>& r) {
  return r.seed();
}
export template <IsCountWord N, IsConstantArrow F>
constexpr Cod<F> copies_value(
    const unfold_view<N, Mapped<N, StepCoalgebra<N, Prior<N>>, F>>& r) {
  return r.coalgebra().f(N{0});
}
/** @brief The standard's @c views::repeat(x, n) is @c n copies of @c x; its
 *  value is read only where @c n is not zero.  @param r the view. */
export template <std::copy_constructible T, std::integral B>
  requires(!std::same_as<B, bool>)
constexpr std::make_unsigned_t<B> copies_count(
    const std::ranges::repeat_view<T, B>& r) {
  return static_cast<std::make_unsigned_t<B>>(std::ranges::size(r));
}
export template <std::copy_constructible T, std::integral B>
  requires(!std::same_as<B, bool>)
constexpr T copies_value(const std::ranges::repeat_view<T, B>& r) {
  return *std::ranges::begin(r);
}
/** @brief A range of @c n copies of one value, Bird's @c replicate @c n @c x,
 *  whose fold under a monoid is the power @f$x^n@f$; @c n and the value known
 *  without walking it: @c copies_count(r) and @c copies_value(r), which each
 *  model supplies, declared above so that ordinary lookup finds them for
 *  models outside this namespace, the standard's among them.  @tparam R the
 * range. */
export template <typename R>
concept IsCopies = std::ranges::input_range<R> && requires(const R& r) {
  { copies_count(r) } -> IsCountWord;
  { copies_value(r) } -> std::convertible_to<std::ranges::range_value_t<R>>;
};
namespace detail_concat {
/** @brief @f$x^n@f$ by Knuth's right-to-left binary method (TAOCP 2,
 *  §4.6.3, Algorithm A): a fold over the bits of @c n from the bottom, each
 *  step multiplying the product so far by @f$x^{2^i}@f$ where the bit is set,
 *  then squaring.  One step per bit of @c n, @f$\lceil \log_2 (n + 1)
 *  \rceil@f$ in all, licensed by associativity; a bounded fold, no recursion
 *  on the count.  The count is read by @c % 2 and @c / 2, a literal divisor, so
 *  every operator the step uses is total (no shift by a variable).
 *  @param x the value.  @param n the copies.  @param op the operation.
 *  @return the concat of the @c n copies. */
template <typename T, typename Op, IsCountWord N>
  requires IsMonoid<T, Op>
constexpr T power(const T& x, N n, Op op) {
  // n's bits, from the bottom: the product, x^(2^i), and n / 2^i
  struct Step {
    T acc, base;
    N rest;
  };
  const auto bits = static_cast<std::size_t>(std::bit_width(n));
  return fold(std::views::iota(0uz, bits), Step{unit<T>(op), x, n},
              [op](const Step& s, std::size_t) {
                return Step{s.rest % 2 == 1 ? op(s.acc, s.base) : s.acc,
                            s.rest > 1 ? op(s.base, s.base) : s.base,
                            static_cast<N>(s.rest / 2)};
              })
      .acc;
}
}  // namespace detail_concat
/** @brief @c concat on @c n copies of one value: its @c n-th power, by
 *  squaring its first half, licensed by associativity.  The same signature as
 * the plain fold and a stronger constraint, so resolution prefers it wherever
 *  @c IsCopies holds.  The value is read only where there is a copy, as a
 *  model promises it.  @param r the copies.  @param op the operation. */
export template <IsBoundedRange R, typename T = std::ranges::range_value_t<R>,
                 typename Op = std::plus<T>>
  requires IsMonoid<T, Op> && IsCopies<R>
constexpr T concat(R r, Op op = {}) {
  const auto n = copies_count(r);  // no copies: no value to read
  return n == 0 ? unit<T>(op) : detail_concat::power(copies_value(r), n, op);
}
namespace detail_concat_witness {
constexpr std::size_t ten = 10;
constexpr std::size_t seven = 7;
static_assert(concat(ten >> chain<std::size_t>()) == 45 &&
                  concat(ten >> chain<std::size_t>() >>
                         constant<std::size_t>(seven)) == 70 &&
                  concat(std::size_t{0} >> chain<std::size_t>() >>
                         constant<std::size_t>(seven)) == 0 &&
                  concat(std::size_t{100'000'000} >> chain<std::size_t>() >>
                         constant<std::size_t>(seven)) == 700'000'000 &&
                  concat(std::views::repeat(seven, std::size_t{100'000'000})) ==
                      700'000'000 &&
                  concat(std::views::repeat(seven, std::size_t{0})) == 0 &&
                  concat(std::views::repeat(seven, 100'000'000)) ==
                      700'000'000 &&
                  concat(std::views::repeat(true, std::size_t{100'000'000}),
                         std::logical_and<bool>{}) &&
                  !concat(std::views::repeat(false, std::size_t{0}),
                          std::logical_or<bool>{}),
              "concat folds a range from the unit; on n copies of one value it "
              "squares, so 10^8 copies are 27 steps, not 10^8");
}  // namespace detail_concat_witness

}  // namespace dedekind::category
