/**
 * @file dedekind/category/species.cppm
 * @partition :species
 * @brief The Reified Machine (The Taxonomic Bricks).
 *
 * @section species__The_Taxonomy_of_Species
 * This partition performs the formal reification of C++ machine types.
 * Following Joyal’s Theory of Species, we treat each fundamental type
 * not as a set of values, but as a rule for generating structure.
 *
 * @subsection Structuralist_Elevation
 * Raw types (bool, int, double) are elevated to "Species" by attaching
 * algebraic metadata. This ensures that a species carries its own
 * "laws of nature" (associativity, identity) as static constants.
 *
 * @subsection Zero_Overhead_Requirements
 * To satisfy the Stroustrupian ideal, all species definitions must
 * resolve to their underlying machine primitives at compile-time.
 * Categorification here is an act of reasoning, not an act of
 * allocation.
 *
 * @section species__Taxonomic_Traits
 * - unit<T>(Op{})  : The neutral element for a specific operation.
 * - is_associative_v   : Static proof of grouping independence.
 * - is_commutative_v   : Static proof of order independence.
 *
 * @section species__The_Proto_Morphism
 * Defines the skeletal signature of an Arrow (Domain -> Codomain).
 * This provides the mapping metadata required for the Functorial
 * discovery in Level 0b (:category).
 *
 * Wikipedia: Combinatorial species, Type theory, Generic programming
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @note "We now come to a decisive step of mathematical abstraction: we forget
 * about what the symbols stand for."
 *       -- Hermann Weyl, The Mathematical Way of Thinking (1941)
 */

module;

#include <algorithm>
#include <concepts>
#include <functional>
#include <limits>       // HasTotalProduct: the largest product
#include <type_traits>  // std::remove_cvref_t: cv-normalise op keys (#934)

export module dedekind.category:species;

namespace dedekind::category {

/**
 * @tparam T The type (Species) or the Function Object (Arrow).
 * @tparam Args Optional Domain for inference.
 */
export template <typename T, typename... Args>
struct SpeciesTraits;

/** @section species__Primary_Registration_for_Atoms */
// We register the "Species" themselves so they satisfy IsSpecies
template <typename T>
  requires std::integral<T> || std::floating_point<T> || std::same_as<T, bool>
struct SpeciesTraits<T> {
  using Domain = T;
  using machine_type = T;
};

/**
 * @concept IsSpecies
 * @brief Formal verification that a type has been registered in the Atlas.
 * @details The rule of thumb for value constraints across the library:
 * @c std::semiregular by default (the Jlt paper's Rule 1), @c std::regular
 * only where the code needs @c operator==(T, T), since a carrier's @c == is
 * one more operation of its signature.  @c IsSpecies asks @c std::regular: a
 * species' laws are equations, so its @c == belongs to it, and a function
 * object with @c SpeciesTraits (@c std::logical_and<bool>) is an arrow, not a
 * species (#1116).
 */
export template <typename T>
concept IsSpecies =
    std::regular<T> && requires { typename SpeciesTraits<T>::Domain; };

/** @section species__Verification_of_the_Algebraic_Atlas */

// 1. Verify "Atoms" (IsSpecies)
static_assert(IsSpecies<int>, "Atlas Error: int must be a recognized Species.");
static_assert(IsSpecies<double>,
              "Atlas Error: double must be a recognized Species.");
static_assert(IsSpecies<bool>,
              "Atlas Error: bool must be a recognized Species.");

/** @section species__Categorical_Invariant_Traits */

/**
 * @brief Trait to mark an operation as associative: (a ∘ b) ∘ c = a ∘ (b ∘ c)
 **/
export template <typename T, typename Op>
struct is_associative : std::false_type {};

// This "Discovery" specialization looks for a member variable
// named 'is_associative_v' that is parameterized by the Op.
template <typename T, typename Op>
  requires requires { T::template is_associative_v<Op>; }
struct is_associative<T, Op>
    : std::bool_constant<T::template is_associative_v<Op>> {};

export template <typename T, typename Op>
inline constexpr bool is_associative_v = is_associative<T, Op>::value;

/**
 * @brief Trait to mark an operation as commutative: a ∘ b = b ∘ a
 **/
export template <typename T, typename Op>
struct is_commutative : std::false_type {};

template <typename T, typename Op>
  requires requires { T::template is_commutative_v<Op>; }
struct is_commutative<T, Op>
    : std::bool_constant<T::template is_commutative_v<Op>> {};

export template <typename T, typename Op>
inline constexpr bool is_commutative_v = is_commutative<T, Op>::value;

/** @section species__The_Bitwise_Commutativity_Axiom */
template <typename T>
  requires std::is_integral_v<T>
struct is_commutative<T, std::bit_or<T>> : std::true_type {};

template <typename T>
  requires std::is_integral_v<T>
struct is_commutative<T, std::bit_and<T>> : std::true_type {};

/**
 * @brief Trait to mark an operation as idempotent: a ∘ a = a
 **/
export template <typename T, typename Op>
struct is_idempotent : std::false_type {};

template <typename T, typename Op>
  requires requires { T::template is_idempotent_v<Op>; }
struct is_idempotent<T, Op>
    : std::bool_constant<T::template is_idempotent_v<Op>> {};

/** @brief Helper for shorthand access in concepts. */
export template <typename T, typename Op>
inline constexpr bool is_idempotent_v = is_idempotent<T, Op>::value;

// Meet / join idempotence is registered on the value-returning @c Sup / @c Inf
// ops (see @c mereology__Value_Lattice_Ops), gated on @c SupInfLattice<T>.  The
// old @c std::ranges::min / @c max niebloid registrations were retired in #934.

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

// NOTE (#637 re-home): the @c IsPointed concept moved to @c :total, where
// it sits with its consumers @c IsUnitalMagma / @c IsMonoid / @c IsLoop /
// @c IsGroup.  @c IsPointed @em uses the @c unit_v / @c unit_trait
// / @c unit_registry trait machinery defined above (which stays here in
// @c :species as the trait-registry surface), but is conceptually
// universal-algebra rather than species-level.  Consumers reach
// @c IsPointed through @c :total or via @c import dedekind.category.

/**
 * @brief The Characteristic of the Species.
 * @details For a finite ring (like char or int), this is the modulus n
 *          where n * 1 = 0. For infinite fields (Q, R), it is 0.
 */
export template <typename T>
inline constexpr size_t characteristic_v =
    0;  // Default to infinite/characteristic 0

template <>
inline constexpr size_t characteristic_v<unsigned char> = 256;

// --- Booleans: A commutative Abelian Monoid (Lattice) ---
template <typename Op>
  requires std::same_as<Op, std::logical_or<bool>> ||
               std::same_as<Op, std::logical_or<void>>
inline constexpr bool is_commutative_v<bool, Op> = true;

template <typename Op>
  requires std::same_as<Op, std::logical_and<bool>> ||
               std::same_as<Op, std::logical_and<void>>
inline constexpr bool is_commutative_v<bool, Op> = true;

// Dijkstra would appreciate the exhaustiveness here:
// Whether using std::logical_and<bool> or the transparent std::logical_and<>,
// the operation on the species 'bool' is strictly associative.
template <typename Op>
  requires std::same_as<Op, std::logical_and<bool>> ||
               std::same_as<Op, std::logical_and<void>>
inline constexpr bool is_associative_v<bool, Op> = true;

template <typename Op>
  requires std::same_as<Op, std::logical_or<bool>> ||
               std::same_as<Op, std::logical_or<void>>
inline constexpr bool is_associative_v<bool, Op> = true;

/** @section species__Categorical_Inverses: The 'Undo' Bricks */

/** @brief In XOR, every element is its own inverse (Involutive). */
template <std::integral 𝒯>
inline constexpr 𝒯 inverse(𝒯 a, std::bit_xor<𝒯>) {
  return a;
}

/** @brief In Addition, negation is the inverse (Two's Complement wrapping). */
template <std::integral 𝒯>
inline constexpr 𝒯 inverse(𝒯 a, std::plus<𝒯>) {
  return static_cast<𝒯>(-static_cast<std::make_unsigned_t<𝒯>>(a));
}

/** @brief The Master Bridge: Routes the request to specific implementations. */
export template <typename T, typename Op>
  requires requires(T a) {
    { inverse(a, Op{}) } -> std::same_as<T>;
  }
inline constexpr T inverse_v(T a) {
  return inverse(a, Op{});
}

/** @brief The Formal Trait: Hooks the bridge into the Concept system. */
export template <typename T, typename Op>
struct inverse_trait {
  static constexpr bool exists = requires(T a) {
    { inverse(a, Op{}) } -> std::same_as<T>;
  };
};

/**
 * @section species__The_Distributive_Axiom
 * @brief Trait to mark the structural glue between two operators.
 * axiom: a * (b + c) = (a * b) + (a * c)
 * @details Where the law is @b declared: an entry here is an unproved claim,
 * and the ledger (@c tools/jlt-lint/axioms.txt, @c laws.txt) lists it.  A
 * law that follows from other facts is not declared here but inferred
 * (@c infers_distributive, below); a reader asks @c distributive<T>(Mul{},
 * Add{}) or the concept @c IsDistributive (@c :total), which take either.
 */
export template <typename T, typename Mult, typename Add>
inline constexpr bool is_distributive_v = false;

/**
 * @brief The distributive law @b inferred: the conclusion of a rule, a
 *        theorem where @c is_distributive_v is an axiom.
 * @details Each specialisation is one rule, with its derivation stated
 * beside it: the power of an associative, commutative operation distributes
 * over it (the action rule, below); a construction keeps its base's
 * identities (H, S, P: Birkhoff's theorem, @c :total); a certified chain is
 * a distributive lattice, @c bool's connectives are its chain's, and a word's
 * bitwise operations are a power of @c bool's (@c :mereology); ℤ/N is a
 * homomorphic image of ℤ (@c :morphologies's @c Modular).  A rule reads its
 * premises where they are certified facts (a law, an order, a declared
 * @c is_power_of); a premise that is the definition of the carrier or of a
 * built-in operation (that @c Modular<N> reduces modulo @c N; that @c & acts
 * bit by bit) is stated in the rule's derivation and is what a reader of the
 * rule takes on trust.  A struct, so that a rule at a family of types is
 * found across modules.
 * @tparam T the carrier.  @tparam Mult the operation that distributes.
 * @tparam Add the operation it distributes over.
 */
export template <typename T, typename Mult, typename Add>
struct infers_distributive : std::false_type {};

/** @brief Whether @c Mult distributes over @c Add on @c T, declared or
 *  inferred: the value a rule's premise reads, and @c distributive<T>(...)
 *  returns. */
export template <typename T, typename Mult, typename Add>
inline constexpr bool distributes_v =
    is_distributive_v<T, Mult, Add> || infers_distributive<T, Mult, Add>::value;

/**
 * @brief The declared fact that @c Mult on @c T is the @b power of @c Add:
 *        @c x @c Mult @c n is @c n copies of @c x under @c Add, the counts
 *        acting on the monoid @c (T, Add), where the count's type is the
 *        carrier itself.
 * @details True by definition where a type's @c Mult is written as that
 * iteration; declared where it is a primitive, as a machine word's @c * is:
 * unsigned arithmetic is modulo @f$2^n@f$ (ISO C++ [basic.fundamental]), so
 * @c x*n is the @c n-fold sum of @c x in the word.  On @c bool, whose
 * @c + and @c * convert back to @c bool, @c + is @c ∨ and @c * is @c ∧, and
 * the fact still holds: no copies of @c a give @c false, one or more give
 * @c a.  One fact, from which the rule below infers that @c Mult distributes
 * over @c Add.  A struct, so that a fact at a family of types is found
 * across modules; the facts in this partition precede every use.
 * @tparam T the carrier.  @tparam Mult the power.  @tparam Add the monoid's
 * operation.
 */
export template <typename T, typename Mult, typename Add>
struct is_power_of : std::false_type {};
export template <typename T, typename Mult, typename Add>
inline constexpr bool is_power_of_v = is_power_of<T, Mult, Add>::value;

/** @brief Rule (action): where @c Mult is the power of @c Add and @c Add is
 *  associative and commutative, @c Mult distributes over @c Add, @b inferred.
 *  @details Derivation.  Write @c x·n for @c n copies of @c x under @c +.
 *  - @c x·(m+n) = @c x·m + x·n: @c m+n copies of @c x are @c m copies and
 *    then @c n copies, by associativity (the exponent law of a monoid; the
 *    map @c n @c ↦ @c x·n is the homomorphism from the counts that sends
 *    @c 1 to @c x, unique by the universal property of the iterator).
 *  - @c (x+y)·n = @c x·n + y·n: @c n copies of @c x+y are regrouped into
 *    the @c x's and the @c y's, by associativity and commutativity (in a
 *    commutative monoid @c x @c ↦ @c x·n is an endomorphism).
 *  Both say that a section of @c Mult is a homomorphism of @c Add, which is
 *  what distributivity is.  The registry's law is the first
 *  (@c a*(b+c) = @c a*b + a*c), which needs associativity alone; the rule
 *  reads commutativity too and so certifies both sides, as a semiring asks.
 *  The count's own sum is the carrier's, and the action respects it: in a
 *  word @f$2^n@f$ copies of any @c x sum to zero, so wrap-around does not
 *  disturb it; on @c bool, where @c true+true is @c true, two copies of
 *  @c x are @c x, since @c ∨ is idempotent.  The same uniqueness gives
 *  @c m·n = @c n·m on the counts (both maps preserve @c + in each argument
 *  and agree at @c (1, 1)); that law is not read here.
 *  @tparam T the carrier, which is also the count.  @tparam Mult the power.
 *  @tparam Add the operation. */
template <typename T, typename Mult, typename Add>
  requires is_power_of_v<T, Mult, Add>
struct infers_distributive<T, Mult, Add>
    : std::bool_constant<is_associative_v<T, Add> && is_commutative_v<T, Add>> {
};

/**
 * @brief The laws as functions of the operation: @c associative<T>(Op{}),
 *        @c commutative<T>(Op{}), @c idempotent<T>(Op{}) and
 *        @c distributive<T>(Mul{}, Add{}).
 * @details Same split as @c unit: the @c is_*_v variable templates store the
 *          facts (partial specialisation, across modules), these functions
 *          read them, at compile time and at runtime alike.
 * @tparam T The carrier.
 */
export template <typename T, typename Op>
constexpr bool associative(Op) {
  return is_associative_v<T, Op>;
}

export template <typename T, typename Op>
constexpr bool commutative(Op) {
  return is_commutative_v<T, Op>;
}

export template <typename T, typename Op>
constexpr bool idempotent(Op) {
  return is_idempotent_v<T, Op>;
}

/** @brief The atom every concept that asks the distributive law is built
 *  from (@c IsDistributive in @c :total, the lattice concepts in
 *  @c :mereology and @c :posetal), so that one subsumes another where it
 *  asks more.  cv-strips the operation types, so that a const-qualified one
 *  (the @c decltype of a @c constexpr object) keys the same entry as the
 *  bare type (#934). */
template <typename T, typename Mul, typename Add>
concept DistributesOver =
    distributes_v<T, std::remove_cvref_t<Mul>, std::remove_cvref_t<Add>>;

/** @brief Whether @c Mul distributes over @c Add on @c T: declared
 *  (@c is_distributive_v) or inferred by a rule (@c infers_distributive). */
export template <typename T, typename Mul, typename Add>
constexpr bool distributive(Mul, Add) {
  return distributes_v<T, Mul, Add>;
}

// FIXME(#981): read as functions so far: the unit and the four laws above
// (what the Jlt paper shows).  Still read as variable templates:
// partial_unit_v, is_invertible_v, is_periodic_v, is_total_v.  The
// member-template registrations (T::template unit_v<Op>, ...) are storage
// and stay.

/** @brief The Shorthand for the Registry. */
export template <typename T, typename Op>
inline constexpr bool is_invertible_v = inverse_trait<T, Op>::exists;

// --- Booleans: The Perfect Symmetry ---

/**
 * @brief XOR on bool is the additive composition of the Boolean Ring.
 * It is bit-perfect, associative, and total.
 */
template <>
inline constexpr bool is_associative_v<bool, std::bit_xor<bool>> = true;

/**
 * @brief Every boolean is its own inverse (x ^ x = false).
 * There is no Lipschitz boundary breach here.
 */
template <>
inline constexpr bool is_invertible_v<bool, std::bit_xor<bool>> = true;

template <>
struct unit_trait<bool, std::bit_xor<bool>> {
  using value_type = bool;
  static constexpr bool value = false;
};

// --- Integers: The finite ring (Z, +, *) ---

/**
 * @brief Associativity is only total for unsigned types (modular arithmetic).
 * For signed types, it is REJECTED here due to the re-ordering hazard (UB).
 */
template <std::unsigned_integral T>
inline constexpr bool is_associative_v<T, std::plus<>> = true;
template <std::unsigned_integral T>
inline constexpr bool is_associative_v<T, std::plus<T>> = true;

template <std::signed_integral T>
inline constexpr bool is_associative_v<T, std::plus<>> = false;
template <std::signed_integral T>
inline constexpr bool is_associative_v<T, std::plus<T>> = false;

/**
 * @brief Commutativity remains a total property (order-independence).
 */
template <std::integral T>
inline constexpr bool is_commutative_v<T, std::plus<>> = true;
template <std::integral T>
inline constexpr bool is_commutative_v<T, std::plus<T>> = true;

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

/**
 * @concept HasTotalProduct
 * @brief Whether @c T's product is defined on all of @c T: a word narrower
 *        than @c int multiplies after promotion to @c int, and the largest
 *        product must fit it.  @c unsigned @c char's does (255 · 255);
 *        @c unsigned @c short's does not (65535 · 65535 overflows @c int,
 *        undefined as @c -INT_MIN is), so it is refused as @c int is.
 *        Decided by the compiler: undefined behaviour is no constant
 *        expression.  Unsigned words only: there the product grows with its
 *        factors, so the largest is the one that may overflow, and
 *        @c numeric_limits names it (a type without limits has @c max()
 *        @c == @c T{}, and the probe would check only @c 0 · @c 0).
 * @tparam T the carrier, an unsigned word.
 */
export template <typename T>
concept HasTotalProduct = std::unsigned_integral<T> && requires {
  typename std::bool_constant<(static_cast<void>(std::numeric_limits<T>::max() *
                                                 std::numeric_limits<T>::max()),
                               true)>;
};
static_assert(HasTotalProduct<unsigned char> && HasTotalProduct<unsigned> &&
              HasTotalProduct<unsigned long long> && HasTotalProduct<bool> &&
              !HasTotalProduct<unsigned short> && !HasTotalProduct<char16_t>);

/**
 * @brief Multiplication is ONLY associative for types with defined (modular)
 * overflow. Signed integers fail this at Level 0 due to the UB hazard, and so
 * does a word whose product overflows @c int after promotion
 * (@c HasTotalProduct).
 */
template <std::unsigned_integral T>
  requires HasTotalProduct<T>
inline constexpr bool is_associative_v<T, std::multiplies<T>> = true;

template <std::unsigned_integral T>
inline constexpr bool is_commutative_v<T, std::multiplies<T>> = true;

template <std::signed_integral T>
inline constexpr bool is_associative_v<T, std::multiplies<T>> = false;

template <std::unsigned_integral T>
struct unit_trait<T, std::multiplies<T>> {
  using value_type = T;
  static constexpr T value = 1;
};

/**
 * @brief Modulus is NOT associative nor commutative, and has no identity.
 * @details This is because (a mod n) mod n = a mod n, but (a mod n) mod m != a
 * mod m in general. Also, a mod n != n mod a in general.
 */
template <std::integral T>
inline constexpr bool is_associative_v<T, std::modulus<T>> = false;

template <std::integral T>
inline constexpr bool is_commutative_v<T, std::modulus<T>> = false;

/** @section species__Bitwise_Certifications: (Z, ^) and (Z, &) */

// 1. Bitwise XOR (^) is Associative, Commutative, and has Identity 0.
template <std::integral T>
inline constexpr bool is_associative_v<T, std::bit_xor<T>> = true;

template <std::integral T>
inline constexpr bool is_commutative_v<T, std::bit_xor<T>> = true;

template <std::integral T>
struct unit_trait<T, std::bit_xor<T>> {
  using value_type = T;
  static constexpr T value = 0;
};

// 2. Bitwise AND: Associative and Commutative.
// Note: We intentionally omit unit_v for (int, &).
template <std::integral T>
inline constexpr bool is_associative_v<T, std::bit_and<T>> = true;

template <std::integral T>
inline constexpr bool is_commutative_v<T, std::bit_and<T>> = true;

// 2. Boolean AND (Conjunction)
template <>
inline constexpr bool is_associative_v<bool, std::bit_and<bool>> = true;
template <>
inline constexpr bool is_commutative_v<bool, std::bit_and<bool>> = true;
template <>
struct unit_trait<bool, std::bit_and<bool>> {
  using value_type = bool;
  static constexpr bool value = true;
};

/**
 * @brief On the multiplicative group @f$\mathbb{F}_2^\times =
 * \{\mathtt{true}\}@f$, the only non-zero element is self-inverse: @c true @c
 * & @c true @c = @c true (the registered operator is @c std::bit_and<bool>,
 * the bitwise AND).  Zero (i.e.\ @c false) is excluded by convention on
 * @c is_invertible_v, so the trait can be declared at the type level without
 * quantifying over values. Together with the XOR additive group, this witnesses
 * @c dedekind::category::IsField<bool, std::bit_xor<bool>, std::bit_and<bool>>:
 * @c bool @em is the Galois field @f$\mathbb{F}_2@f$ under its natural bitwise
 * operators.
 */
template <>
inline constexpr bool is_invertible_v<bool, std::bit_and<bool>> = true;

/** @brief On @c bool, AND is the power of XOR: @c a&n is @c n copies of
 *  @c a under @c ^ (none for @c n false, one for @c n true), as @c * is the
 *  power of @c + in @f$\mathbb{Z}/2@f$.  The field's distributivity is
 *  inferred from it (the action rule), no longer declared. */
template <>
struct is_power_of<bool, std::bit_and<bool>, std::bit_xor<bool>>
    : std::true_type {};

/** @section species__Transparent_Bridges */

// 1. Bitwise OR (|)
template <std::integral T>
inline constexpr bool is_idempotent_v<T, std::bit_or<>> = true;

template <std::integral T>
inline constexpr bool is_commutative_v<T, std::bit_or<>> = true;

template <std::integral T>
inline constexpr bool is_associative_v<T, std::bit_or<>> = true;

template <std::integral T>
struct unit_trait<T, std::bit_or<>> {
  using value_type = T;
  static constexpr T value = 0;
};

// 2. Bitwise AND (&)
template <std::integral T>
inline constexpr bool is_idempotent_v<T, std::bit_and<>> = true;

template <std::integral T>
inline constexpr bool is_associative_v<T, std::bit_and<>> = true;

template <std::integral T>
inline constexpr bool is_commutative_v<T, std::bit_and<>> = true;

/** @brief The top of the bit lattice: every bit set, @c ~T{} (an unsigned
 *  word's @c & identity; @c true on @c bool). */
template <std::unsigned_integral T>
struct unit_trait<T, std::bit_and<>> {
  using value_type = T;
  static constexpr T value = static_cast<T>(~T{});
};

// 3. Multiplication (*)
template <std::unsigned_integral T>
  requires HasTotalProduct<T>
inline constexpr bool is_associative_v<T, std::multiplies<>> = true;

template <std::signed_integral T>
inline constexpr bool is_associative_v<T, std::multiplies<>> = false;

/** @brief On an unsigned word whose product does not promote past @c int
 *  (@c HasTotalProduct), @c * is the power of @c +: the word's arithmetic is
 *  modulo @f$2^n@f$ (on @c bool, @c ∧ is the power of @c ∨).  Its
 *  distributivity is inferred from this (the action rule), no longer
 *  declared. */
template <typename T>
  requires HasTotalProduct<T>
struct is_power_of<T, std::multiplies<T>, std::plus<T>> : std::true_type {};

/**
 * @section species__Taxonomic_Validation
 * @brief Self-verifying the structural integrity of the reified species.
 */
static_assert(unit<bool>(std::logical_or<bool>{}) == false,
              "Taxonomy Error: Boolean OR identity must be False (⊥).");

static_assert(unit<bool>(std::logical_and<bool>{}) == true,
              "Taxonomy Error: Boolean AND identity must be True (⊤).");

static_assert(unit<int>(std::plus<int>{}) == 0,
              "Taxonomy Error: Integer additive identity must be 0.");

static_assert(unit<size_t>(std::multiplies<size_t>{}) == 1,
              "Taxonomy Error: Unsigned multiplicative identity must be 1.");

static_assert(
    !associative<int>(std::plus<int>{}),
    "Honesty Check: Signed addition is NOT associative due to UB hazards.");

/**
 * @section species__Ring_like_distributivity_for_unsigned_integrals
 * The @c Modular<N> carrier and its trait specialisations moved to
 * @c dedekind.morphologies:cyclic as part of #378; see that partition
 * for the finite-cyclic-ring story.  For @c std::unsigned_integral carriers
 * (@c unsigned int / @c unsigned long / @c size_t) the fact stated here is
 * that @c * is the power of @c +; their distributivity is inferred from it.
 */
/** @brief The same fact at the transparent function objects. */
template <typename T>
  requires HasTotalProduct<T>
struct is_power_of<T, std::multiplies<>, std::plus<>> : std::true_type {};

static_assert(
    characteristic_v<unsigned char> == 256,
    "Taxonomy Error: 8-bit unsigned species must have characteristic 256.");

/** @section species__Logic_Species_Specializations */

// Theorem: Truth is Idempotent. (True ∧ True = True)
template <>
struct is_idempotent<bool, std::logical_and<bool>> : std::true_type {};

// Theorem: Presence is Idempotent. (True ∨ True = True)
template <>
struct is_idempotent<bool, std::logical_or<bool>> : std::true_type {};

// Theorem: Bitwise Logic is Idempotent.
template <typename T>
  requires std::is_integral_v<T>
struct is_idempotent<T, std::bit_and<T>> : std::true_type {};

template <typename T>
  requires std::is_integral_v<T>
struct is_idempotent<T, std::bit_or<T>> : std::true_type {};

template <typename T>
  requires std::is_integral_v<T>
struct is_associative<T, std::bit_or<T>> : std::true_type {};

// bool's ∧ over ∨ and ∨ over ∧ are inferred from its chain, false < true,
// in :mereology, where the order's laws and Sup / Inf are; a word's & over |
// follows there from bool's.  Neither is declared here.

// Finite and transfinite species are mutually exclusive.

/** @brief Primary trait for Transfiniteness. */
export template <typename T>
struct is_transfinite : std::false_type {};  // Default: The world is Finite.

/** @brief Shorthand helper. */
export template <typename T>
inline constexpr bool is_transfinite_v = is_transfinite<T>::value;

/** @brief Primary trait: The distinguished 'Point' of a species. */
export template <typename T>
struct origin_trait {
  // Empty by default.
};

/** @brief Atomic Proof: Integrals are pointed at 0. */
template <std::integral T>
struct origin_trait<T> {
  static constexpr T value = 0;
};

/** @brief Atomic Proof: Floating-point types are pointed at 0. */
template <std::floating_point T>
struct origin_trait<T> {
  static constexpr T value = 0.0;
};

/** @section species__The_Decorator_Concepts */

/** @concept IsTransfinite: A species that exceeds any terminal ordinal. */
export template <typename T>
concept IsTransfinite =
    is_transfinite_v<T> || requires { typename T::is_transfinite_tag; };

/** @concept IsFinite: The "Pedestrian" reality of terminating sets. */
export template <typename T>
concept IsFinite = !IsTransfinite<T>;

// The concept wrappers strip cv from @c Op: a @c constexpr / @c const op object
// has a @c const-qualified @c decltype (e.g. @c decltype(meet) for
// @c constexpr @c Inf @c meet is @c const @c Inf), but the law traits are keyed
// on the bare op type, so we normalise here so both spellings resolve (#934).
// The concepts read the registrations BY TYPE and never construct @c Op: a
// library operation may carry state (a capturing comparator, a product order
// of two orders) or lack a constexpr default constructor.  The value-taking
// readers @c associative<T>(Op{}) etc. are for operations that are empty
// types, as every operation of the Jlt paper (#981) is.
export template <typename T, typename Op>
concept IsAssociative = is_associative_v<T, std::remove_cvref_t<Op>>;

export template <typename T, typename Op>
concept IsCommutative = is_commutative_v<T, std::remove_cvref_t<Op>>;

/** @section species__Commutative Verification: The Symmetry Law */

// Proof: (int, &) is Commutative (even though it's not a SmallCategory).
// This allows a compiler to reorder bitwise AND masks.
static_assert(IsCommutative<int, std::bit_and<int>>,
              "Commutative: Integer AND must allow operand swapping.");

// Proof: (int, +) is Commutative.
static_assert(IsCommutative<int, std::plus<int>>,
              "Commutative: Integer addition is symmetric.");

// Proof: (bool, ||) is Commutative.
static_assert(IsCommutative<bool, std::logical_or<bool>>,
              "Commutative: Boolean OR is symmetric.");

// Negative Proof: (int, -) is NOT Commutative: 5 - 2 != 2 - 5.
static_assert(!IsCommutative<int, std::minus<int>>,
              "Commutative: Subtraction must fail the symmetry proof.");

// Negative Proof: (int, /) is NOT Commutative.
static_assert(!IsCommutative<int, std::divides<int>>,
              "Commutative: Division must fail the symmetry proof.");

export template <typename T, typename Op>
concept IsIdempotent = is_idempotent_v<T, std::remove_cvref_t<Op>>;

// NOTE (#637 re-home): @c IsInvertible moved to @c :total alongside @c
// IsPointed (which it composes with).  The @c is_invertible_v trait
// stays here in @c :species as the trait-registry surface; only the
// concept layer moves.

/**
 * @brief The Absorber Trait (Axiom: a ∨ (a ∧ b) = a).
 * Represents the structural tethering between two dual operations.
 *
 * @note (#387 lift) The named concept @c IsAbsorptive that wraps
 * this trait, plus the audit witnesses, live in
 * @c dedekind.category:mereology (per #387's lift; the original
 * draft considered a separate @c morphologies:absorption partition
 * but settled on @c :mereology since the consumer concepts already
 * live there).  The opt-in specialisations for the canonical
 * operator pairs ((logical_or, logical_and), the (bit_xor, bit_and)
 * Boolean-ring non-witness) stay here, alongside
 * the trait-variable template, so that other concepts in
 * @c category (e.g.\ @c IsLattice in @c :total,
 * @c IsMereologicalSkewLattice in @c :mereology,
 * @c IsOrderLatticeOperations in @c :posetal) can reach them via
 * the direct trait check without creating a circular dependency on
 * @c :mereology.
 */
export template <typename T, typename Op1, typename Op2>
inline constexpr bool is_absorptive_v = false;

/** @section species__Lattice_Absorber_Registration */

// 1. Integers (and any certified-total-order carrier): Sup/Inf mutual
// absorption is registered on the value-returning ops (see
// @c mereology__Value_Lattice_Ops); the retired #934 niebloid form lived here.

// 2. Boolean / Kleene logic: OR/AND mutual absorption.
template <typename T>
inline constexpr bool
    is_absorptive_v<T, std::logical_or<T>, std::logical_and<T>> = true;
template <typename T>
inline constexpr bool
    is_absorptive_v<T, std::logical_and<T>, std::logical_or<T>> = true;

// 3. The bit lattice: | and & absorb each other bit by bit.
template <std::integral T>
inline constexpr bool is_absorptive_v<T, std::bit_or<>, std::bit_and<>> = true;
template <std::integral T>
inline constexpr bool is_absorptive_v<T, std::bit_and<>, std::bit_or<>> = true;

/** @section species__Boolean_Ring_Morphisms (XOR, AND) */

// 1. XOR (std::bit_xor) is NOT idempotent (a ^ a = 0)
template <typename T>
inline constexpr bool is_idempotent_v<T, std::bit_xor<T>> = false;

// 2. AND (std::bit_and) IS idempotent
template <typename T>
inline constexpr bool is_idempotent_v<T, std::bit_and<T>> = true;

// 3. The Absorption Failure (the "Boolean Ring is not a Lattice"
//    pin); explicit specialisations against rogue downstream
//    re-specialisation.
template <typename T>
inline constexpr bool is_absorptive_v<T, std::bit_xor<T>, std::bit_and<T>> =
    false;

template <typename T>
inline constexpr bool is_absorptive_v<T, std::bit_and<T>, std::bit_xor<T>> =
    false;

/** @section species__Atomic_Floor_Verification */

static_assert(!associative<int>(std::plus<int>{}),
              "Honesty Check: Signed addition is NOT associative due to UB.");

// 1. Verify "Species" Registration (Section 2.2.1)
static_assert(IsSpecies<int>,
              "Taxonomy Error: int must be a registered Species.");
static_assert(IsSpecies<bool>,
              "Taxonomy Error: bool must be a registered Species.");

// 2. Verify Algebraic Invariants (The "Feature Cube", Table 2)
static_assert(idempotent<bool>(std::logical_or<bool>{}),
              "Axiom Error: Boolean 'OR' must be idempotent.");

static_assert(idempotent<bool>(std::logical_and<bool>{}),
              "Axiom Error: Boolean 'AND' must be idempotent.");

static_assert(idempotent<unsigned int>(std::bit_and<unsigned int>{}),
              "Axiom Error: Bitwise 'AND' must be idempotent for integrals.");

static_assert(commutative<int>(std::bit_or<int>{}),
              "Axiom Error: Bitwise 'OR' must be commutative.");

static_assert(unit<bool>(std::logical_or<bool>{}) == false,
              "Logic Error: Boolean Or-Monoid identity must be False.");

static_assert(unit<bool>(std::logical_and<bool>{}) == true,
              "Logic Error: Boolean And-Monoid identity must be True.");

// 5. Verify Material Constants
static_assert(characteristic_v<unsigned char> == 256,
              "Modulus Error: unsigned char must have characteristic 256.");
static_assert(
    characteristic_v<double> == 0,
    "Field Error: Continuous species (double) must have characteristic 0.");

// Unsigned is modular and safe (Associative)
static_assert(associative<unsigned int>(std::multiplies<>{}),
              "Axiom Error: Unsigned multiplication must be associative.");

// Signed is rejected due to UB overflow hazard
static_assert(
    !associative<int>(std::multiplies<>{}),
    "Honesty Check: Signed multiplication is NOT associative due to UB.");

static_assert(unit<int>(std::multiplies<>{}) == 1,
              "Axiom Error: Multiplicative identity must be 1.");

// Bitwise OR
static_assert(idempotent<int>(std::bit_or<>{}),
              "Axiom Error: Bitwise OR must be idempotent.");
static_assert(commutative<int>(std::bit_or<>{}),
              "Axiom Error: Bitwise OR must be commutative.");
static_assert(unit<int>(std::bit_or<>{}) == 0,
              "Logic Error: Bitwise OR identity must be 0.");

// Bitwise AND
static_assert(idempotent<int>(std::bit_and<>{}),
              "Axiom Error: Bitwise AND must be idempotent.");
static_assert(associative<int>(std::bit_and<>{}),
              "Axiom Error: Bitwise AND must be associative.");

static_assert(!associative<int>(std::modulus<>{}),
              "Axiom Error: Modulus is not associative.");
static_assert(!commutative<int>(std::modulus<>{}),
              "Axiom Error: Modulus is not commutative.");

/** @section species__Distributive_Certifications */

// 1. Unsigned: Multiplicative Distribution over Addition is Total.
static_assert(
    !is_distributive_v<unsigned int, std::multiplies<>, std::plus<>> &&
        distributive<unsigned int>(std::multiplies<>{}, std::plus<>{}),
    "Axiom Error: Unsigned * must distribute over +.");

// 2. Signed: Multiplicative Distribution over Addition is REJECTED.
static_assert(!distributive<int>(std::multiplies<>{}, std::plus<>{}),
              "Honesty Check: Signed * does NOT distribute over + due to UB.");

// Modular<N>'s distributivity static_assert lives in morphologies:cyclic
// (the carrier moved there as part of #378).

// 3. Bitwise distributivity (AND over OR) is inferred in :mereology, from
// bool's chain; its witness is there.

// 4. Verification: Multiplication does NOT distribute over bitwise OR.
// (a * (b | c) != (a * b) | (a * c) in general).
static_assert(
    !distributive<int>(std::multiplies<>{}, std::bit_or<>{}),
    "Logic Error: Multiplication should not distribute over bitwise OR.");

// The `is_cyclic_group` / `cyclic_order` specialisations for
// `std::unsigned_integral` carriers live in `dedekind.category:total`
// alongside the `IsCyclicGroup` concept itself (the struct templates
// are defined there; `:species` is below `:total` in the DAG).

}  // namespace dedekind::category
