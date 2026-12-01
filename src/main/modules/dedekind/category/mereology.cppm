/**
 * @file dedekind/category/mereology.cppm
 * @partition :mereology
 * @brief Embryonic Mereology (Part-Whole and Skew Algebraic Core).
 *
 * Following the formal axiomatization of Stanisław Leśniewski, this partition
 * introduces the "Part-Whole" relation as a foundational structural primitive.
 * In this stage we define:
 * 1) the primitive part-whole relation (and its order-style axioms), and
 * 2) the non-commutative (skew) maturation ladder for meet/join operations.
 *
 * Commutative, order-theoretic semilattice/lattice refinements are layered in
 * `:posetal` to keep order-theory nomenclature and laws localized there.
 *
 * @section mereology__Axioms
 * 1. Reflexivity: Everything is a part of itself.
 * 2. Transitivity: A part of a part is a part of the whole.
 * 3. Antisymmetry: Two distinct things cannot be parts of each other.
 *
 * @see Leśniewski-style mereology overview:
 * https://plato.stanford.edu/entries/mereology/
 * @see Skew lattice background (non-commutative generalization):
 * https://en.wikipedia.org/wiki/Skew_lattice
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @note "It remains to discuss briefly what general requirements may be justly
 * laid down for the solution of a mathematical problem. I should say first of
 * all, this: that it shall be possible to establish the correctness of the
 * solution by means of a finite number of steps."
 *       -- David Hilbert, Mathematical Problems (1900)
 */
module;

#include <algorithm>
#include <concepts>
#include <cstddef>  // std::size_t: the walk budget
#include <functional>
#include <limits>
#include <optional>  // negative witness: std::optional<double> (NaN-containing order)
#include <ranges>
#include <type_traits>  // std::remove_cvref_t: cv-normalise op keys (#934)

export module dedekind.category:mereology;

import :species;
import :morphism;

namespace dedekind::category {

/**
 * @concept IsTruthObject
 * @brief @c Ω may carry a relation's answer in the laws below: it has a top
 *        @c ⊤, the value a law asserts (reflexivity is @c rel(a, @c a) @c = @c
 *        ⊤).  @c bool (top @c true) is the default; @c Ternary names its
 *        @c Ω::True, a value type with a species (@c Percentage, the bounded
 *        chains) finds it on the species.  A statement of
 *        intent, not a certificate: the laws come before logic, so the truth
 *        objects are only certified downstream (@c :logic, @c IsΩ).
 */
export template <typename Ω>
concept IsTruthObject = std::same_as<Ω, bool> || requires { Ω::True; } ||
                        requires { Ω::logic_species::True; };

/**
 * @brief Trait to mark a relation as reflexive: a ~ a = True
 **/
export template <typename T, typename Rel>
struct is_reflexive : std::false_type {};

// Discovery: Look for a member variable 'is_reflexive_v'
template <typename T, typename Rel>
  requires requires { T::template is_reflexive_v<Rel>; }
struct is_reflexive<T, Rel>
    : std::bool_constant<T::template is_reflexive_v<Rel>> {};

// The Bridge (The "v" helper)
export template <typename T, typename Rel>
inline constexpr bool is_reflexive_v = is_reflexive<T, Rel>::value;

/** @section mereology__The_Reflexivity_Axiom */
// The built-in integral / @c bool @c <= is reflexive; the same rule as
// transitivity and antisymmetry below (#1043).  @c std::totally_ordered<T> is
// no certificate: it is syntactic, and @c double satisfies it although
// @c NaN @c <= @c NaN is false.  Any other carrier registers its own order.
template <typename T>
  requires std::is_integral_v<T> || std::is_same_v<T, bool>
struct is_reflexive<T, std::less_equal<T>> : std::true_type {};

/**
 * @concept IsReflexive
 * @brief Formal verification of the identity relation.
 */
export template <typename T, typename Rel, typename Ω = bool>
concept IsReflexive =
    IsTruthObject<Ω> &&
    requires(const std::remove_cvref_t<Rel>& rel, const T& a) {
      { rel(a, a) } -> std::convertible_to<Ω>;
    } && requires { requires is_reflexive_v<T, std::remove_cvref_t<Rel>>; };

/** @section mereology__Transitivity: (a <= b && b <= c) => a <= c */
export template <typename T, typename Rel>
struct is_transitive : std::false_type {};

template <typename T, typename Rel>
  requires requires { T::template is_transitive_v<Rel>; }
struct is_transitive<T, Rel>
    : std::bool_constant<T::template is_transitive_v<Rel>> {};

export template <typename T, typename Rel>
inline constexpr bool is_transitive_v = is_transitive<T, Rel>::value;

// The built-in integral / @c bool @c <= is a genuine total order, hence
// transitive (and antisymmetric, below).  Enums are DELIBERATELY excluded: a
// scoped enum may supply an ADL @c operator<= / @c operator<=> that is neither
// transitive nor antisymmetric, so a blanket over @c is_enum_v<T> would
// unsoundly certify ARBITRARY enums as partial orders.  A specific enum carrier
// whose order is known (e.g. @c Ternary) hand-registers both legs at its home
// partition (@c :logic).  @c double is neither integral nor @c bool, so the
// raw-float rejection is preserved (#933 / #934).
template <typename T>
  requires std::is_integral_v<T> || std::is_same_v<T, bool>
struct is_transitive<T, std::less_equal<T>> : std::true_type {};

/**
 * @concept IsTransitive
 * @brief Formal verification: (a ≤ b ∧ b ≤ c) ⇒ a ≤ c.
 */
export template <typename T, typename Rel, typename Ω = bool>
concept IsTransitive =
    IsTruthObject<Ω> &&
    requires(const std::remove_cvref_t<Rel>& rel, const T& a, const T& b) {
      { rel(a, b) } -> std::convertible_to<Ω>;
    } && requires { requires is_transitive_v<T, std::remove_cvref_t<Rel>>; };

/** @section mereology__Antisymmetry: (a <= b && b <= a) => a == b */
export template <typename T, typename Rel>
struct is_antisymmetric : std::false_type {};

template <typename T, typename Rel>
  requires requires { T::template is_antisymmetric_v<Rel>; }
struct is_antisymmetric<T, Rel>
    : std::bool_constant<T::template is_antisymmetric_v<Rel>> {};

export template <typename T, typename Rel>
inline constexpr bool is_antisymmetric_v = is_antisymmetric<T, Rel>::value;

// Enums are excluded for the same reason as transitivity: an enum's ADL @c <=
// may fail antisymmetry, so blanketing @c is_enum_v<T> is unsound.  A known
// enum carrier (@c Ternary) hand-registers this leg at @c :logic; @c double is
// neither integral nor @c bool, preserving the raw-float rejection (#933/#934).
template <typename T>
  requires std::is_integral_v<T> || std::is_same_v<T, bool>
struct is_antisymmetric<T, std::less_equal<T>> : std::true_type {};

/**
 * @concept IsAntisymmetric
 * @brief Formal verification: (a ≤ b ∧ b ≤ a) ⇒ a = b.
 */
export template <typename T, typename Rel, typename Ω = bool>
concept IsAntisymmetric =
    IsTruthObject<Ω> &&
    requires(const std::remove_cvref_t<Rel>& rel, const T& a, const T& b) {
      { rel(a, b) } -> std::convertible_to<Ω>;
    } && requires { requires is_antisymmetric_v<T, std::remove_cvref_t<Rel>>; };

/** @section mereology__Connexity: a <= b || b <= a
 *  Any two elements are comparable: the law that makes a partial order a
 *  chain.  In Rel it reads @c ⊤ @c ≤ @c R @c ∪ @c R°; its disjunction is why
 *  the componentwise order does not inherit it: a product of chains under
 *  that order is no chain once two factors have two elements each, (0,1) and
 *  (1,0) being incomparable.  The same carrier under another order may be
 *  one: the lexicographic order on pairs, or on words over an ordered
 *  alphabet, is a chain whenever the factors are.  So it is certified per
 *  carrier and order, never derived componentwise.  Distinct from
 *  @c is_total_v (@c :total), the totality of an @b operation. */
export template <typename T, typename Rel>
struct is_connex : std::false_type {};

template <typename T, typename Rel>
  requires requires { T::template is_connex_v<Rel>; }
struct is_connex<T, Rel> : std::bool_constant<T::template is_connex_v<Rel>> {};

export template <typename T, typename Rel>
inline constexpr bool is_connex_v = is_connex<T, Rel>::value;

// The built-in integral / @c bool @c <= is a chain.
template <typename T>
  requires std::is_integral_v<T> || std::is_same_v<T, bool>
struct is_connex<T, std::less_equal<T>> : std::true_type {};

/**
 * @concept IsConnex
 * @brief Formal verification: a ≤ b ∨ b ≤ a.
 */
export template <typename T, typename Rel, typename Ω = bool>
concept IsConnex =
    IsTruthObject<Ω> &&
    requires(const std::remove_cvref_t<Rel>& rel, const T& a, const T& b) {
      { rel(a, b) } -> std::convertible_to<Ω>;
    } && requires { requires is_connex_v<T, std::remove_cvref_t<Rel>>; };

/** @section mereology__The_Laws_At_A_Point
 *  Each law of a relation, read on a @b value at given points: the same
 *  statement the trait certifies for every point, decidable here for one.
 *  A relation over a finite carrier is checked exhaustively by these; a
 *  run-time relation (@c relational:rows) reads them as well (#1045: one
 *  definition per property, read on both sides).  @c Ω @c = @c bool here;
 *  the many-valued reading is the run-time side's. */

export template <typename Rel, typename T>
  requires requires(const Rel& r, const T& x) {
    { r(x, x) } -> std::convertible_to<bool>;
  }
constexpr bool reflexive_at(const Rel& rel, const T& a) {
  return static_cast<bool>(rel(a, a));
}
export template <typename Rel, typename T>
  requires requires(const Rel& r, const T& x) {
    { r(x, x) } -> std::convertible_to<bool>;
  }
constexpr bool transitive_at(const Rel& rel, const T& a, const T& b,
                             const T& c) {
  return !(rel(a, b) && rel(b, c)) || rel(a, c);
}
export template <typename Rel, typename T>
  requires requires(const Rel& r, const T& x) {
    { r(x, x) } -> std::convertible_to<bool>;
    { x == x } -> std::convertible_to<bool>;
  }
constexpr bool antisymmetric_at(const Rel& rel, const T& a, const T& b) {
  return !(rel(a, b) && rel(b, a)) || a == b;
}
export template <typename Rel, typename T>
  requires requires(const Rel& r, const T& x) {
    { r(x, x) } -> std::convertible_to<bool>;
  }
constexpr bool connex_at(const Rel& rel, const T& a, const T& b) {
  return rel(a, b) || rel(b, a);
}

/** @section mereology__The_Laws_On_A_Chain
 *  Each law over a whole discrete chain, decided: the law at a point, at every
 *  point (pair, triple) from @c lo to @c hi, the chain walked by the carrier's
 *  own @c successor (found by argument-dependent lookup).  @c constexpr, so the
 *  compiler decides a certificate with them and the program a run-time
 *  relation with the same functions.  Precondition: @c hi is reached from
 *  @c lo by the step (the rules below check it before calling). */
/** @brief The walk budget of a discrete bounded chain: a chain is decided
 *  only when its top is reached from its bottom within this many steps (a
 *  machine word is a discrete bounded chain too, but 2⁶⁴ steps is no
 *  compile-time decision). */
inline constexpr std::size_t chain_walk_budget = 1024;
/** @brief Where a walk from @c lo ends: the last value reached and how many
 *  values it took.  @c reached_hi says whether it stopped at @c hi (rather
 *  than at a saturating top short of it, or at the end of the budget). */
template <typename T>
struct ChainWalk {
  T last;
  std::size_t length;
  bool ended;
  bool reached_hi;
  constexpr bool operator==(const ChainWalk&) const = default;
};
/** @brief One step of the walk: the next value, or the walk itself once it
 *  has ended, which makes an ended walk the fixed point @c iterate stops at. */
template <typename T>
struct ChainStep {
  T hi;
  constexpr ChainWalk<T> operator()(const ChainWalk<T>& w) const {
    if (w.ended) return w;
    if (w.last == hi) return {w.last, w.length + 1, true, true};
    const T next = successor(w.last);
    if (next == w.last) return {w.last, w.length + 1, true, false};
    return {next, w.length + 1, false, false};
  }
};
/** @brief The walk from @c lo towards @c hi by the carrier's @c successor,
 *  within @c chain_walk_budget: the fixed point of one step, reached where the
 *  chain ends (at @c hi, or at a fixpoint of the step), so it stops there. */
template <typename T>
  requires requires(const T& t) {
    { successor(t) } -> std::convertible_to<T>;
    { t == t } -> std::convertible_to<bool>;
  }
constexpr ChainWalk<T> walk_chain(const T& lo, const T& hi,
                                  std::size_t budget = chain_walk_budget) {
  // One more step than values, to see the ended walk stand still.
  const std::size_t steps =
      budget == std::numeric_limits<std::size_t>::max() ? budget : budget + 1;
  return iterate(ChainStep<T>{hi}, ChainWalk<T>{lo, 0, false, false}, steps);
}
/** @brief A law of @c Arity points, at every tuple of points from @c lo to
 *  @c hi: the one walk every law below reads. */
template <std::size_t Arity, typename Law, typename Rel, typename T,
          typename... Fixed>
  requires(sizeof...(Fixed) != Arity) ||
          std::predicate<const Law&, const Rel&, const Fixed&...>
constexpr bool holds_on_walk(Law law, const Rel& rel, const T& lo,
                             std::size_t length, const Fixed&... fixed) {
  if constexpr (sizeof...(Fixed) == Arity) {
    return law(rel, fixed...);
  } else {
    // The walk's values, one per step of iterate: the state stops changing at
    // the first counterexample or at the end of the walk, and iterate stops
    // there. The length is computed once by holds_on, not re-walked at every
    // arity.
    struct At {
      T a;
      std::size_t left;
      bool holds;
      constexpr bool operator==(const At&) const = default;
    };
    return iterate(
               [=](const At& at) {  // by value: the step escapes no reference
                 if (!at.holds || at.left == 0) return at;
                 // The law at this point first; advance only if it holds and
                 // another point remains (no successor past the last one).
                 if (!holds_on_walk<Arity>(law, rel, lo, length, fixed...,
                                           at.a))
                   return At{at.a, at.left - 1, false};
                 if (at.left == 1) return At{at.a, 0, true};
                 return At{successor(at.a), at.left - 1, true};
               },
               At{lo, length, true}, length + 1)
        .holds;
  }
}
template <std::size_t Arity, typename Law, typename Rel, typename T>
constexpr bool holds_on(Law law, const Rel& rel, const T& lo, const T& hi) {
  // The whole chain: the exported *_on laws are run-time APIs too, and only
  // the compile-time decisions are gated to chains within the walk budget.
  return holds_on_walk<Arity>(
      law, rel, lo,
      walk_chain(lo, hi, std::numeric_limits<std::size_t>::max()).length);
}
export template <typename Rel, typename T>
  requires requires(const Rel& r, const T& x) {
    { r(x, x) } -> std::convertible_to<bool>;
    { successor(x) } -> std::convertible_to<T>;
  }
constexpr bool reflexive_on(const Rel& rel, const T& lo, const T& hi) {
  return holds_on<1>(reflexive_at<Rel, T>, rel, lo, hi);
}
export template <typename Rel, typename T>
  requires requires(const Rel& r, const T& x) {
    { r(x, x) } -> std::convertible_to<bool>;
    { successor(x) } -> std::convertible_to<T>;
  }
constexpr bool antisymmetric_on(const Rel& rel, const T& lo, const T& hi) {
  return holds_on<2>(antisymmetric_at<Rel, T>, rel, lo, hi);
}
export template <typename Rel, typename T>
  requires requires(const Rel& r, const T& x) {
    { r(x, x) } -> std::convertible_to<bool>;
    { successor(x) } -> std::convertible_to<T>;
  }
constexpr bool connex_on(const Rel& rel, const T& lo, const T& hi) {
  return holds_on<2>(connex_at<Rel, T>, rel, lo, hi);
}
export template <typename Rel, typename T>
  requires requires(const Rel& r, const T& x) {
    { r(x, x) } -> std::convertible_to<bool>;
    { successor(x) } -> std::convertible_to<T>;
  }
constexpr bool transitive_on(const Rel& rel, const T& lo, const T& hi) {
  return holds_on<3>(transitive_at<Rel, T>, rel, lo, hi);
}

/**
 * @brief Proof: @c <= on the integral types is a total order (reflexive,
 * transitive, antisymmetric, connex), under the transparent spelling as under
 * the typed one above.
 * @note Floating-point types are excluded: NaN breaks reflexivity and
 * connexity.  The NaN-free carrier is @c safe_float (@c :morphologies).
 */
template <std::integral T>
inline constexpr bool is_reflexive_v<T, std::less_equal<>> = true;

template <std::integral T>
inline constexpr bool is_transitive_v<T, std::less_equal<>> = true;

template <std::integral T>
inline constexpr bool is_antisymmetric_v<T, std::less_equal<>> = true;

template <std::integral T>
inline constexpr bool is_connex_v<T, std::less_equal<>> = true;

/** @section mereology__Lattice_Op_Gate (Sup / Inf law gate)
 *
 * @details The value-returning @c Sup / @c Inf order-lattice law blanket below
 * is gated on @c SupInfLattice<T> so it never over-certifies a carrier on which
 * the ops are not honest lattice ops.  The gate is defined here, upstream of
 * the blanket.  (#934 retired the parallel @c std::ranges::max / @c
 * std::ranges::min niebloid blanket that this gate used to guard as well.)
 *
 * @par Either @c std::less_equal spelling, complete per relation.
 * Carriers register their order traits under one of two conventions: the typed
 * @c std::less_equal<T> (@c int / @c bool via the integral blanket, @c Ternary)
 * or the transparent @c std::less_equal<> (@c safe_float<F>, @c RatExpr,
 * @c Cut<Q>, cardinals).  Both are @c :species traits (no DAG dependency on
 * @c :order, which is downstream), so the gate accepts a certificate under
 * @b either spelling.  The three laws are grouped @b per @b relation and the
 * two @b complete certificates are OR'd, @b not OR'd law-by-law: a mixed
 * carrier (antisymmetry certified typed, transitivity only transparent) has all
 * four laws under @b neither single relation, so it must not pass.
 *
 * @par A chain, not a poset (#1043).
 * The certificate is a @b total order: reflexive, transitive, antisymmetric
 * @b and connex.  @c Sup / @c Inf are @c max / @c min, honest lattice ops only
 * on a chain: on a poset, @c Sup of incomparable @c a, @c b is order-dependent,
 * so @c commutative<T>(Sup{}) would be false.  Connexity is certified per
 * carrier (@c is_connex_v), not read off the syntactic
 * @c std::totally_ordered<T>, which @c double satisfies. */

/**
 * @concept SupInfOperand
 * @brief A carrier on which @c Sup / @c Inf (and @c max / @c min) are a
 * genuine, usable value op: totally ordered (for @c <) and copy-constructible
 * (the winner is @b returned @b by @b value).  This is the CALL gate: @c
 * Sup{}(1.0, 2.0) is a valid call that returns a value, so raw floats are @b
 * not excluded here; only the lattice @b laws fail on them (see @c
 * SupInfLattice).
 * @tparam T The candidate carrier type.
 */
export template <typename T>
concept SupInfOperand = std::totally_ordered<T> && std::copy_constructible<T>;

/**
 * @concept SupInfLattice
 * @brief A carrier on which @c max / @c min (and @c Sup / @c Inf) are honest
 *        @b lattice ops: usable (@c SupInfOperand) @b and carrying a certified
 *        order.
 * @details Requires a @b complete total-order certificate (reflexive,
 * transitive, antisymmetric, connex) under @b one @c std::less_equal spelling
 * --- typed @c std::less_equal<T> @b or transparent @c std::less_equal<> (see
 * @c mereology__Lattice_Op_Gate for why the legs are grouped per relation).
 * @tparam T The candidate carrier type.
 */
export template <typename T>
concept SupInfLattice =
    SupInfOperand<T> &&
    ((IsReflexive<T, std::less_equal<T>> &&
      IsTransitive<T, std::less_equal<T>> &&
      IsAntisymmetric<T, std::less_equal<T>> &&
      IsConnex<T, std::less_equal<T>>) ||
     (IsReflexive<T, std::less_equal<>> && IsTransitive<T, std::less_equal<>> &&
      IsAntisymmetric<T, std::less_equal<>> && IsConnex<T, std::less_equal<>>));

// #934: the ref-returning @c std::ranges::max / @c std::ranges::min niebloid
// lattice-law blanket was retired here.  Its semilattice / distributive laws
// now live solely on the value-returning @c Sup / @c Inf ops (see
// @c mereology__Value_Lattice_Ops), still gated on @c SupInfLattice<T>.

/** @section mereology__Value_Lattice_Ops (Sup / Inf)
 *
 * @brief Value-returning chain lattice ops --- the honest @c T @c × @c T @c →
 *        @c T meet / join.
 *
 * @details The @c std::ranges::max / @c std::ranges::min niebloids @b select
 * and @b alias an argument: they return @c const @c T&, not a fresh @c T.  So
 * @c IsClosedUnder<T, Op> (which demands @c { @c Op{}(a,b) @c } @c -> @c
 * same_as<T>) rejects them, and the strict monoid / bounded-lattice ladder
 * (@c IsMonoid @c → @c IsMagma @c → @c IsClosedUnder in @c :total) is
 * unreachable through the niebloid --- only the lenient @c
 * IsOrderLatticeOperations path (which checks @c convertible_to<T>) admits it.
 * @c Sup / @c Inf return a @b copy of the winner, so they are honest @c
 * T @c × @c T @c → @c T ops that reach the whole ladder and never dangle on
 * temporaries.  They compute the ternary directly (no niebloid inside).
 *
 * @b Sole @b lattice @b ops (#934): @c Sup / @c Inf are now the @b only
 * carriers of the order-lattice laws (idempotence, associativity,
 * commutativity, distributivity, absorption).  The ref-returning @c
 * std::ranges::max /
 * @c std::ranges::min niebloids no longer carry any lattice-law registration
 * --- every carrier lattice-op site (defaults + concept template args across
 * @c :lattice / @c :mereology / @c :posetal / @c :total / @c :order) was
 * migrated to @c Sup / @c Inf, retiring the pre-existing niebloid blanket.
 * Reaching the strict monoid / bounded-lattice rung (@c IsClosedUnder needs @c
 * same_as<T>) may flip a carrier's bounded-lattice status (see #941 for @c
 * Chain<int>). The law blanket stays gated on the @c SupInfLattice certificate
 * (see
 * @c mereology__Lattice_Op_Gate above). */

/** @brief Join @c ∨: the least upper bound on a chain (@c max), returned
 *  @b by value as an honest @c T @c × @c T @c → @c T. */
export struct Sup {
  /** @brief Value-returning join: returns @c max(a,b) by value (a copy of the
   *  winner), never a reference into an argument. */
  template <SupInfOperand T>
  constexpr T operator()(const T& a, const T& b) const {
    return a < b ? b : a;
  }
};
/** @brief Meet @c ∧: the greatest lower bound on a chain (@c min), returned
 *  @b by value.  Value-returning sibling of @c Sup. */
export struct Inf {
  /** @brief Value-returning meet: returns @c min(a,b) by value (a copy of the
   *  winner), never a reference into an argument. */
  template <SupInfOperand T>
  constexpr T operator()(const T& a, const T& b) const {
    return a < b ? a : b;
  }
};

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

/** @brief The evaluation budget of a law: a law of @c k variables on a chain
 *  of @c n values costs @c nᵏ evaluations, and is decided only within this
 *  (reflexivity on a long chain, transitivity only on a short one). */
inline constexpr std::size_t law_evaluation_budget = std::size_t{1} << 16;

/** @brief The number of values from @c lo to @c hi by the carrier's
 *  @c successor; 0 when @c hi is not reached within @c chain_walk_budget (the
 *  top, a fixpoint of the step, short of @c hi). */
template <typename T>
constexpr std::size_t chain_length(const T& lo, const T& hi) {
  const ChainWalk<T> w = walk_chain(lo, hi);
  return w.reached_hi ? w.length : 0;
}
/** @brief Whether a law of @c arity variables on a chain of @c n values fits
 *  @c law_evaluation_budget. */
constexpr bool fits_budget(std::size_t n, std::size_t arity) {
  if (n == 0) return false;
  // n^arity, capped one past the budget so the product cannot overflow
  // (n <= chain_walk_budget): a fold over arity copies of n (Rule 3).
  return std::ranges::fold_left(std::views::repeat(n, arity), std::size_t{1},
                                [](std::size_t cost, std::size_t m) {
                                  return std::min<std::size_t>(
                                      cost * m, law_evaluation_budget + 1);
                                }) <= law_evaluation_budget;
}

/** @concept IsWalkableChain
 *  @brief @c Rel is a stateless relation on a discrete bounded chain @c T on
 *  which a law of @c Arity variables can be decided: a step (@c successor, by
 *  argument-dependent lookup, as for @c HasNNOStep), a least and a greatest
 *  value (the identities of @c Sup and @c Inf), the top reached from the
 *  bottom within @c chain_walk_budget, and @c nᴬʳⁱᵗʸ within
 *  @c law_evaluation_budget, all as constant expressions (what cannot be
 *  evaluated at compile time is simply not decided here, rather than an
 *  error).
 *  @note The step must be the chain's @b cover, so the walk visits every
 *  value: that is what makes the chain discrete, the carrier's obligation,
 *  not checked here.  @b Order: a carrier's step and bounds must be declared
 *  before anything asks about one of its relations (as for every trait
 *  registration: an answer, once instantiated, is fixed). */
export template <typename T, typename Rel, std::size_t Arity>
concept IsWalkableChain =
    std::default_initializable<Rel> && std::is_empty_v<Rel> && requires {
      unit<T>(Sup{});
      unit<T>(Inf{});
    } && requires(const Rel& r, const T& x) {
      { r(x, x) } -> std::convertible_to<bool>;
      { successor(x) } -> std::convertible_to<T>;
      { x == x } -> std::convertible_to<bool>;
    } && requires {
      typename std::integral_constant<
          std::size_t, chain_length(unit<T>(Sup{}), unit<T>(Inf{}))>;
    } && fits_budget(chain_length(unit<T>(Sup{}), unit<T>(Inf{})), Arity);

/** @brief Each law, stated once for every relation on a walkable chain: the
 *  certificate the concept reads @b is the law over the whole chain, for
 *  @c ≤, @c ≥, @c ==, or any stateless relation, decided and never registered
 *  per operator.  A carrier that answers through its own member keeps that
 *  answer; a law the compiler cannot evaluate is not decided here.  Exported
 *  conditions, so a rule elsewhere can yield to these. */
export template <typename T, typename Rel>
concept IsChainDecidedReflexive = IsWalkableChain<T, Rel, 1> && !requires {
  T::template is_reflexive_v<Rel>;
} && requires {
  typename std::bool_constant<reflexive_on(Rel{}, unit<T>(Sup{}),
                                           unit<T>(Inf{}))>;
};
export template <typename T, typename Rel>
concept IsChainDecidedAntisymmetric = IsWalkableChain<T, Rel, 2> && !requires {
  T::template is_antisymmetric_v<Rel>;
} && requires {
  typename std::bool_constant<antisymmetric_on(Rel{}, unit<T>(Sup{}),
                                               unit<T>(Inf{}))>;
};
export template <typename T, typename Rel>
concept IsChainDecidedConnex = IsWalkableChain<T, Rel, 2> && !requires {
  T::template is_connex_v<Rel>;
} && requires {
  typename std::bool_constant<connex_on(Rel{}, unit<T>(Sup{}), unit<T>(Inf{}))>;
};
export template <typename T, typename Rel>
concept IsChainDecidedTransitive = IsWalkableChain<T, Rel, 3> && !requires {
  T::template is_transitive_v<Rel>;
} && requires {
  typename std::bool_constant<transitive_on(Rel{}, unit<T>(Sup{}),
                                            unit<T>(Inf{}))>;
};

template <typename T, typename Rel>
  requires IsChainDecidedReflexive<T, Rel>
struct is_reflexive<T, Rel>
    : std::bool_constant<reflexive_on(Rel{}, unit<T>(Sup{}), unit<T>(Inf{}))> {
};
template <typename T, typename Rel>
  requires IsChainDecidedAntisymmetric<T, Rel>
struct is_antisymmetric<T, Rel> : std::bool_constant<antisymmetric_on(
                                      Rel{}, unit<T>(Sup{}), unit<T>(Inf{}))> {
};
template <typename T, typename Rel>
  requires IsChainDecidedConnex<T, Rel>
struct is_connex<T, Rel>
    : std::bool_constant<connex_on(Rel{}, unit<T>(Sup{}), unit<T>(Inf{}))> {};
template <typename T, typename Rel>
  requires IsChainDecidedTransitive<T, Rel>
struct is_transitive<T, Rel>
    : std::bool_constant<transitive_on(Rel{}, unit<T>(Sup{}), unit<T>(Inf{}))> {
};

namespace detail_mereology {
/** @brief A discrete bounded chain of @c N values that is no enum: a class
 *  with a cover step and two bounds, nothing registered about its relations.
 */
template <int N>
struct Dial {
  int v;
  friend constexpr auto operator<=>(const Dial&, const Dial&) = default;
  friend constexpr Dial successor(Dial d) {
    return {d.v < N - 1 ? d.v + 1 : d.v};
  }
};
}  // namespace detail_mereology
template <int N>
struct unit_trait<detail_mereology::Dial<N>, Sup> {
  static constexpr detail_mereology::Dial<N> value{0};
};
template <int N>
struct unit_trait<detail_mereology::Dial<N>, Inf> {
  static constexpr detail_mereology::Dial<N> value{N - 1};
};
namespace detail_mereology {
using D4 = Dial<4>;
using D100 = Dial<100>;
}  // namespace detail_mereology
namespace detail_mereology {
template <typename Rel>
inline constexpr bool chain_order =
    IsReflexive<D4, Rel> && IsTransitive<D4, Rel> && IsAntisymmetric<D4, Rel> &&
    IsConnex<D4, Rel>;
}  // namespace detail_mereology
static_assert(
    detail_mereology::chain_order<std::less_equal<detail_mereology::D4>> &&
        detail_mereology::chain_order<std::greater_equal<detail_mereology::D4>>,
    "a 4-value chain that is no enum: ≤ and ≥ are reflexive, "
    "transitive, antisymmetric and connex, every law decided, nothing "
    "registered");
static_assert(
    IsTransitive<detail_mereology::D4, std::less<detail_mereology::D4>> &&
        IsAntisymmetric<detail_mereology::D4,
                        std::less<detail_mereology::D4>> &&
        !IsReflexive<detail_mereology::D4, std::less<detail_mereology::D4>> &&
        !IsConnex<detail_mereology::D4, std::less<detail_mereology::D4>>,
    "< on it: transitive and antisymmetric, neither reflexive nor connex, "
    "each decided by its law");
static_assert(
    IsAntisymmetric<detail_mereology::D100,
                    std::less_equal<detail_mereology::D100>> &&
        IsConnex<detail_mereology::D100,
                 std::less_equal<detail_mereology::D100>> &&
        !IsTransitive<detail_mereology::D100,
                      std::less_equal<detail_mereology::D100>>,
    "a 100-value chain: the laws of two variables are decided (10⁴ "
    "evaluations), transitivity is not (10⁶, past the budget: uncertified, "
    "not refuted)");
static_assert(
    !IsReflexive<detail_mereology::Dial<5000>,
                 std::less_equal<detail_mereology::Dial<5000>>>,
    "a chain longer than the walk budget gets no certificate from the law "
    "(uncertified, not refuted)");

// Sup (∨) / Inf (∧) are the SOLE carriers of the order-lattice laws (#934
// retired the parallel std::ranges::max / min niebloid blanket); registered
// here since the concepts are trait-gated (IsIdempotent / IsCommutative / ...
// look up is_*_v, they are not structural).
//
// The SupInfLattice<T> gate is load-bearing, NOT decoration.  The trait check
// never instantiates Sup/Inf, so an unconstrained blanket would certify laws
// for types where the op is not even a usable value function or where the laws
// fail:
//   * non-totally_ordered / non-copyable T: Sup/Inf can't be called at all
//     (e.g. commutative<void>(Sup{}) would spuriously be true);
//   * any carrier whose order contains NaN: raw double, but ALSO wrappers like
//     std::optional<double> (totally_ordered + copyable + NOT floating_point),
//     where max/min are non-commutative (Sup{}(NaN,x)=NaN vs Sup{}(x,NaN)=x).
// SupInfLattice certifies POSITIVELY via the repo's total-order traits
// (reflexive/transitive/antisymmetric under std::less_equal<T>) rather than a
// negative !floating_point proxy: a genuine total order cannot contain NaN, so
// double AND optional<double> --- which never register those traits --- are
// both excluded, whereas integrals / scoped-enum chains register them and pass.
// Without the gate this blanket would falsely certify
// IsDistributiveLattice<double, ...> / <optional<double>, ...>, contradicting
// the library's raw-float rejection.
template <typename T>
  requires SupInfLattice<T>
inline constexpr bool is_idempotent_v<T, Sup> = true;
template <typename T>
  requires SupInfLattice<T>
inline constexpr bool is_associative_v<T, Sup> = true;
template <typename T>
  requires SupInfLattice<T>
inline constexpr bool is_commutative_v<T, Sup> = true;
template <typename T>
  requires SupInfLattice<T>
inline constexpr bool is_idempotent_v<T, Inf> = true;
template <typename T>
  requires SupInfLattice<T>
inline constexpr bool is_associative_v<T, Inf> = true;
template <typename T>
  requires SupInfLattice<T>
inline constexpr bool is_commutative_v<T, Inf> = true;
/** @brief Rule (chain): on a certified chain, @c Sup distributes over
 *  @c Inf and @c Inf over @c Sup, @b inferred from the order.
 *  @details Derivation.  Let @c ≤ be a total order (@c SupInfLattice: its
 *  four laws certified), @c ∨ = @c max and @c ∧ = @c min.  For
 *  @c x ∧ (y ∨ z) = @c (x ∧ y) ∨ (x ∧ z), by connexity assume @c y ≤ z (the
 *  other case is symmetric); the left side is @c x ∧ z.  On the right,
 *  @c x ∧ y ≤ x ∧ z since @c ∧ is monotone, so the join is @c x ∧ z.  The
 *  dual law follows by reversing the order, itself a chain.  Every chain is
 *  a distributive lattice (Birkhoff, @e Lattice @e Theory); nothing is
 *  declared.  @tparam T the chain's carrier. */
template <typename T>
  requires SupInfLattice<T>
struct infers_distributive<T, Sup, Inf> : std::true_type {};
template <typename T>
  requires SupInfLattice<T>
struct infers_distributive<T, Inf, Sup> : std::true_type {};
static_assert(!is_distributive_v<int, Sup, Inf> &&
                  distributive<int>(Sup{}, Inf{}) &&
                  distributive<std::size_t>(Sup{}, Inf{}) &&
                  distributive<std::size_t>(Inf{}, Sup{}) &&
                  distributive<bool>(Inf{}, Sup{}),
              "max distributes over min on a chain: inferred from the "
              "order, not declared");

/** @brief Rule (identification): on @c bool, @c ∧ distributes over @c ∨ and
 *  @c ∨ over @c ∧, @b inferred from its chain.
 *  @details Derivation.  With @c false @c < @c true, @c a∧b is the smaller
 *  of the two and @c a∨b the larger: @c logical_and is @c Inf and
 *  @c logical_or is @c Sup on @c bool, operation for operation (four cases
 *  each, checked by the assertion below: a law of a finite structure,
 *  decided by evaluating it everywhere).  So their laws are the chain's,
 *  and the chain rule above gives both distributive laws.  Nothing about
 *  @c bool's connectives is declared for this. */
static_assert(Inf{}(false, false) == (false && false) &&
                  Inf{}(false, true) == (false && true) &&
                  Inf{}(true, false) == (true && false) &&
                  Inf{}(true, true) == (true && true) &&
                  Sup{}(false, false) == (false || false) &&
                  Sup{}(false, true) == (false || true) &&
                  Sup{}(true, false) == (true || false) &&
                  Sup{}(true, true) == (true || true),
              "on bool, && is Inf and || is Sup: all four cases of each, so "
              "the identification the rule below rests on is checked, not "
              "taken on trust");
template <>
struct infers_distributive<bool, std::logical_and<bool>, std::logical_or<bool>>
    : std::bool_constant<distributes_v<bool, Inf, Sup>> {};
template <>
struct infers_distributive<bool, std::logical_or<bool>, std::logical_and<bool>>
    : std::bool_constant<distributes_v<bool, Sup, Inf>> {};

/** @brief Rule (P): bitwise AND distributes over bitwise OR, and OR over AND,
 *  on every integral type, @b inferred from @c bool's.
 *  @details Derivation.  A word of @c w bits is the @c w-fold power of
 *  @c bool, and @c & and @c | act on it bit by bit: for each position @c i,
 *  @c (x&y)_i = @c x_i ∧ y_i and @c (x|y)_i = @c x_i ∨ y_i.  An identity
 *  holds in a product exactly when it holds in every factor (Birkhoff: a
 *  variety is closed under products).  So
 *  @c (x&(y|z))_i = @c x_i ∧ (y_i ∨ z_i) = @c (x_i ∧ y_i) ∨ (x_i ∧ z_i)
 *  = @c ((x&y)|(x&z))_i for every @c i, by @c bool's law, and dually.  The
 *  premise read is @c bool's distributivity of @c ∧ over @c ∨ (and back),
 *  itself inferred above; that @c & and @c | act bit by bit is the
 *  standard's definition of them (ISO C++ [expr.bit.and], [expr.or]),
 *  stated here and not read; a word's law is not declared.
 *  @tparam T the integral type. */
template <std::integral T>
struct infers_distributive<T, std::bit_and<T>, std::bit_or<T>>
    : std::bool_constant<
          distributes_v<bool, std::logical_and<bool>, std::logical_or<bool>>> {
};
template <std::integral T>
struct infers_distributive<T, std::bit_or<T>, std::bit_and<T>>
    : std::bool_constant<
          distributes_v<bool, std::logical_or<bool>, std::logical_and<bool>>> {
};
/** @brief The same, at the transparent function objects. */
template <std::integral T>
struct infers_distributive<T, std::bit_and<>, std::bit_or<>>
    : std::bool_constant<distributes_v<T, std::bit_and<T>, std::bit_or<T>>> {};
template <std::integral T>
struct infers_distributive<T, std::bit_or<>, std::bit_and<>>
    : std::bool_constant<distributes_v<T, std::bit_or<T>, std::bit_and<T>>> {};
static_assert(
    !is_distributive_v<bool, std::logical_and<bool>, std::logical_or<bool>> &&
        distributive<bool>(std::logical_and<bool>{}, std::logical_or<bool>{}) &&
        distributive<bool>(std::logical_or<bool>{}, std::logical_and<bool>{}),
    "bool's ∧ and ∨ distribute over each other: inferred from the chain "
    "false < true, not declared");
static_assert(
    !is_distributive_v<unsigned, std::bit_and<unsigned>,
                       std::bit_or<unsigned>> &&
        distributive<unsigned>(std::bit_and<unsigned>{},
                               std::bit_or<unsigned>{}) &&
        distributive<unsigned int>(std::bit_and<>{}, std::bit_or<>{}),
    "a word's & distributes over |: inferred from bool's law, not declared");
template <typename T>
  requires SupInfLattice<T>
inline constexpr bool is_absorptive_v<T, Sup, Inf> = true;
template <typename T>
  requires SupInfLattice<T>
inline constexpr bool is_absorptive_v<T, Inf, Sup> = true;

// Negative witnesses (co-located; :species is upstream of :total, so assert the
// trait directly, not IsDistributiveLattice).
// (1) Raw floats: NaN breaks reflexivity and connexity of <= (NaN <= NaN and
// NaN <= x are false), so double carries no order law under either spelling
// (#1043: std::totally_ordered<double> holds, and certifies nothing).
static_assert(!IsReflexive<double, std::less_equal<double>> &&
                  !IsReflexive<double, std::less_equal<>> &&
                  !IsConnex<double, std::less_equal<double>> &&
                  !IsConnex<double, std::less_equal<>> &&
                  !SupInfLattice<double>,
              "<= on double is not reflexive (NaN <= NaN is false), so double "
              "carries no order certificate under either spelling");
static_assert(!commutative<double>(Sup{}),
              "raw floats rejected: NaN breaks max/min commutativity (no "
              "double lattice carrier)");
static_assert(!commutative<double>(Inf{}),
              "raw floats rejected: NaN breaks max/min commutativity (no "
              "double lattice carrier)");
// (2) A float-CONTAINING wrapper: std::optional<double> is totally_ordered +
// copyable + NOT floating_point, so a !floating_point proxy would have leaked
// it in.  The positive certified-order gate excludes it (it registers the
// transitive/antisymmetric order traits under NEITHER std::less_equal spelling)
// --- this pins that the ORDER cert, not a type-category float check, is doing
// the work.
static_assert(SupInfOperand<std::optional<double>> &&
                  !SupInfLattice<std::optional<double>>,
              "optional<double> IS a usable Sup/Inf operand (ordered + "
              "copyable) yet fails the certified-order gate --- so the ORDER "
              "cert, not a !floating_point proxy, is what excludes it");
static_assert(!commutative<std::optional<double>>(Sup{}),
              "float-containing wrappers rejected: optional<double>'s order "
              "contains NaN, so it is not a lattice carrier");
// (3) Non-usable carriers: the trait check never instantiates Sup/Inf, so
// without SupInfLattice a type on which the op cannot even be called (not
// totally_ordered / not copy_constructible --- here void) would be spuriously
// certified.
static_assert(!commutative<void>(Sup{}),
              "SupInfLattice gate: a non-usable carrier (void: neither ordered "
              "nor copyable) is not a Sup/Inf lattice carrier");
// Positive-preserved witness: every certified chain keeps the laws (int and
// the scoped-enum Ternary carrier alike).
static_assert(SupInfLattice<int> && commutative<int>(Sup{}) &&
                  idempotent<int>(Inf{}),
              "int (and every SupInfLattice carrier) keeps the Sup/Inf lattice "
              "laws");

/**
 * @concept IsPartRelation
 * @brief Verifies that a binary operator satisfies Leśniewski's mereological
 * axioms.
 *
 * @details
 * Textbook term: this is the axiomatic core of a partial-order style
 * parthood relation used in formal mereology.
 *
 * @tparam Op The parthood operator (defaults to `std::less_equal<T>`).
 * @tparam T The type being reasoned about.
 * @tparam Ω The truth-value codomain (default: classical two-valued logic).
 *
 * @note Textbook alignment:
 * - Parthood/partial-order axioms: reflexive, transitive, antisymmetric.
 * - Default comparator `std::less_equal<T>` corresponds to the usual
 *   order-theoretic relation symbol `<=`.
 *
 * @see Structural mereology overview (Stanford Encyclopedia):
 * https://plato.stanford.edu/entries/mereology/
 * @see Lambek & Scott (1988), Introduction to Higher-Order Categorical Logic.
 * @see McLarty (1992), Elementary Categories, Elementary Toposes.
 */
export template <typename T, typename Op = std::less_equal<T>,
                 typename Ω = bool>
concept IsPartRelation = requires(Op op, T a, T b, T c) {
  { op(a, b) } -> std::same_as<Ω>;  // The operator must return a truth value

  // Mereological Axiom 1: Reflexivity (∀x, x ≤ x)
  // Axiom 2: Transitivity (∀x,y,z: x ≤ y ∧ y ≤ z ⇒ x ≤ z)
  // Axiom 3: Antisymmetry (∀x,y: x ≤ y ∧ y ≤ x ⇒ x = y)
  requires is_reflexive_v<T, Op>;
  requires is_transitive_v<T, Op>;
  requires is_antisymmetric_v<T, Op>;
};

/**
 * @concept IsPartialOrder
 * @brief Named stage for the partial-order maturity level of parthood.
 *
 * @details
 * This is an explicit taxonomy rung in the order ladder:
 * parthood relation -> partial order -> total order.
 */
export template <typename T, typename Rel = std::less_equal<T>,
                 typename Ω = bool>
concept IsPartialOrder = IsPartRelation<T, Rel, Ω>;

/**
 * @concept IsTotalOrder
 * @brief Linear/total refinement of `IsPartialOrder`.
 *
 * @details
 * A total order is a partial order where any two elements are comparable:
 * @c Rel on @c T is connex (@c is_connex_v), certified per carrier like the
 * other three laws, never read off the syntactic @c std::totally_ordered<T>
 * (#1043).
 */
export template <typename T, typename Rel = std::less_equal<T>,
                 typename Ω = bool>
concept IsTotalOrder = IsPartialOrder<T, Rel, Ω> && is_connex_v<T, Rel> &&
                       requires(Rel rel, T a, T b) {
                         { rel(a, b) } -> std::same_as<Ω>;
                         { rel(b, a) } -> std::same_as<Ω>;
                       };

/**
 * @concept IsPartOfRelation
 * @brief Minimal core part-whole relation yielding Omega.
 *
 * @details
 * Textbook term: primitive binary parthood predicate (often written
 * `part <= whole` or `part ⊑ whole` depending on formalism).
 *
 * This concept accepts three equivalent encodings used across partitions:
 * - Order-style: `part <= whole`
 * - Predicate-style: `whole(part)`
 * - Indexer-style: `whole[part]`
 *
 * The canonical default in `IsPartRelation` remains order-style (`<=`),
 * while topoi/set layers may present parthood through characteristic
 * predicates (`operator()`) or lookup/index syntax (`operator[]`).
 *
 * Richer mereological structure (species routing, ambient checks, lattice
 * refinements) should be layered by downstream partitions.
 *
 * @see https://en.wikipedia.org/wiki/Mereology
 */
export template <typename Part, typename Whole, typename Ω = bool>
concept IsPartOfRelation = requires(const Part& part, const Whole& whole) {
  requires(
      requires {
        { part <= whole } -> std::same_as<Ω>;
      } ||
      requires {
        { whole(part) } -> std::same_as<Ω>;
      } ||
      requires {
        { whole[part] } -> std::same_as<Ω>;
      });
};

/**
 * @concept IsMereologicalJoinMagma
 * @brief Stage 0 for join-like algebra: closure only.
 *
 * @details
 * Default witness is `Sup`, matching the canonical join witness
 * on totally ordered carriers.
 */
export template <typename T, typename Join = Sup>
concept IsMereologicalJoinMagma = requires(Join join, T a, T b) {
  { join(a, b) } -> std::convertible_to<T>;
};

/**
 * @concept IsMereologicalMeetMagma
 * @brief Stage 0 for meet-like algebra: closure only.
 *
 * @details
 * Default witness is `Inf`, matching the canonical meet witness
 * on totally ordered carriers.
 */
export template <typename T, typename Meet = Inf>
concept IsMereologicalMeetMagma = requires(Meet meet, T a, T b) {
  { meet(a, b) } -> std::convertible_to<T>;
};

/**
 * @concept IsMereologicalJoinSemigroup
 * @brief Stage 1 for join-like algebra: magma + associativity.
 *
 * @details
 * Maturation ladder in this partition:
 * magma -> semigroup -> band -> skew lattice.
 */
export template <typename T, typename Join = Sup>
concept IsMereologicalJoinSemigroup =
    IsMereologicalJoinMagma<T, Join> && IsAssociative<T, Join>;

/**
 * @concept IsMereologicalMeetSemigroup
 * @brief Stage 1 for meet-like algebra: magma + associativity.
 *
 * @details
 * Maturation ladder in this partition:
 * magma -> semigroup -> band -> skew lattice.
 */
export template <typename T, typename Meet = Inf>
concept IsMereologicalMeetSemigroup =
    IsMereologicalMeetMagma<T, Meet> && IsAssociative<T, Meet>;

/**
 * @concept IsMereologicalMeetBand
 * @brief Non-commutative meet-like operation (associative + idempotent).
 *
 * @details
 * Textbook term: this is the band-level (possibly non-commutative) fragment
 * underlying skew lattice formulations.
 */
export template <typename T, typename Meet = Inf>
concept IsMereologicalMeetBand =
    IsMereologicalMeetSemigroup<T, Meet> && IsIdempotent<T, Meet>;

/**
 * @concept IsMereologicalJoinBand
 * @brief Non-commutative join-like operation (associative + idempotent).
 *
 * @details
 * Textbook term: this is the dual band-level fragment used in skew lattice
 * formulations.
 */
export template <typename T, typename Join = Sup>
concept IsMereologicalJoinBand =
    IsMereologicalJoinSemigroup<T, Join> && IsIdempotent<T, Join>;

/**
 * @concept IsAbsorptive
 * @brief Mutual absorption and internal idempotency for a pair of
 *        operations.
 *
 * @details Verifies that @c Op1 and @c Op2 are dual partners:
 *   1. @c Op1 absorbs @c Op2: @f$a \vee (a \wedge b) = a@f$
 *   2. @c Op2 absorbs @c Op1: @f$a \wedge (a \vee b) = a@f$
 *   3. Both are idempotent (inherent in absorption, but verified for
 *      rigor).
 *
 * Hosted here in @c :mereology (lifted from @c :species under #387)
 * because absorption is a lattice-shaped fact about pairs of
 * operations, not a tier-zero trait of single operations --- the
 * downstream lattice concepts in @c :mereology / @c :posetal /
 * @c :total are the natural consumers.  The underlying trait
 * variable @c is_absorptive_v stays in @c :species (where the rest
 * of the trait registry lives, and where carriers opt in).
 */
export template <typename T, typename Op1, typename Op2>
concept IsAbsorptive =
    IsIdempotent<T, Op1> && IsIdempotent<T, Op2> &&
    // cv-strip the op types so a const-qualified op (decltype of a constexpr
    // object) keys the same is_absorptive_v registration as the bare type
    // (#934); the IsIdempotent wrappers already normalise internally.
    is_absorptive_v<T, std::remove_cvref_t<Op1>, std::remove_cvref_t<Op2>> &&
    is_absorptive_v<T, std::remove_cvref_t<Op2>, std::remove_cvref_t<Op1>>;

/**
 * @concept IsMereologicalSkewLattice
 * @brief Non-commutative lattice-style operations (skew lattice fragment).
 *
 * @details
 * Requires associative + idempotent join/meet operations connected by
 * absorption. Commutativity is intentionally not required.
 */
export template <typename T, typename Join = Sup, typename Meet = Inf>
concept IsMereologicalSkewLattice =
    IsMereologicalJoinBand<T, Join> && IsMereologicalMeetBand<T, Meet> &&
    IsAbsorptive<T, Join, Meet>;

/**
 * @concept IsMereologicalLatticeOperations
 * @brief Compatibility lattice alias over the skew core + absorption.
 *
 * @details
 * This compatibility alias only requires paired join and meet bands, possibly
 * non-commutative (a semilattice is a commutative band, in `:posetal`).
 * Strict absorption-based lattice certification is hosted in `:posetal`
 * (`IsOrderLatticeOperations`) so order-theoretic laws and references live in
 * the order partition.
 *
 * Non-commutative variants are captured by
 * `IsMereologicalSkewLattice`.
 *
 * @see https://en.wikipedia.org/wiki/Skew_lattice
 */
export template <typename T, typename Join = Sup, typename Meet = Inf>
concept IsMereologicalLatticeOperations =
    IsMereologicalJoinBand<T, Join> && IsMereologicalMeetBand<T, Meet>;

/**
 * @concept IsMereologicalDistributiveLatticeOperations
 * @brief Mature distributive stage: lattice operations with mutual
 * distribution.
 */
export template <typename T, typename Join = Sup, typename Meet = Inf>
concept IsMereologicalDistributiveLatticeOperations =
    IsMereologicalLatticeOperations<T, Join, Meet> &&
    DistributesOver<T, Join, Meet> && DistributesOver<T, Meet, Join>;

/**
 * @concept HasExtrema
 * @brief Structural requirement for Dedekind completeness witnesses.
 *
 * @details
 * A type satisfies `HasExtrema` when it exposes both a supremum (least upper
 * bound) and an infimum (greatest lower bound) operation. This is the
 * structural prerequisite for `IsDedekindComplete` in the order partition.
 *
 * @tparam S A carrier type (set or interval species).
 *
 * @see Dedekind (1872), Stetigkeit und irrationale Zahlen.
 * @see McLarty (1992), Elementary Categories, Elementary Toposes, ch. 4.
 */
export template <typename S>
concept HasExtrema = requires(S s) {
  /** @brief Computes the least upper bound of a bounded subset. */
  { s.supremum() };
  /** @brief Computes the greatest lower bound of a bounded subset. */
  { s.infimum() };
};

/**
 * @concept IsMereologicalCutCandidate
 * @brief Transitional bridge contract for the soft-to-hard structural cut.
 *
 * @details
 * Models the structural pruning semantics of Leśniewski-style mereological
 * cuts: a `Shell` filters a `Manifold` to a `FilteredSpace` that is a
 * mereological part of the manifold (verified via `IsPartOfRelation`). This
 * concept captures the "soft" half of the full `IsMereologicalCut` described
 * in `nn_notes/mereological_cut.cppm`, without introducing a dependency on
 * `:pullback`.
 *
 * The full `IsMereologicalCut` additionally requires the filtered inclusion to
 * be a pullback limit (unique factorization). That Axiom 7 / Issue #195
 * constraint is intentionally deferred here.
 *
 * @note TODO(Issue #195): strengthen to `IsSubobject<FilteredSpace, Manifold>`
 *       and add `IsPullbackLimit` uniqueness once the `:pullback` partition
 *       naming is stable.
 *
 * @tparam Shell    The filtering agent (e.g. a learned sieve or pruning mask).
 * @tparam Manifold The ambient space being partitioned.
 * @tparam Ω        The truth-value codomain (default: `bool`).
 *
 * @see https://plato.stanford.edu/entries/mereology/
 * @see Lawvere & Schanuel (2009), Conceptual Mathematics, ch. 4 (subobjects).
 */
export template <typename Shell, typename Manifold, typename Ω = bool>
concept IsMereologicalCutCandidate = requires(Shell s, Manifold m) {
  // The filtered subspace must be a declared type alias.
  typename Shell::FilteredSpace;

  // The filtered subspace must be a mereological part of the manifold.
  requires IsPartOfRelation<typename Shell::FilteredSpace, Manifold, Ω>;

  // The shell must expose a filter operation producing the FilteredSpace.
  { s.filter(m) } -> std::same_as<typename Shell::FilteredSpace>;
};

/**
 * @concept Parthood
 * @brief Skeletal part-whole contract at the concept level.
 *
 * @details
 * This concept is the concept-only replacement for the former `Parthood`
 * witness struct. At this embryonic stage, we encode parthood directly as the
 * self-carrier primitive relation contract (`T` as both part and whole).
 */
export template <typename T>
concept Parthood = IsPartOfRelation<T, T, bool>;

/**
 * @brief Generic opt-in drill-down projector for part-whole wrappers.
 *
 * @details
 * This is the upstream projector primitive used by downstream partitions
 * (`:posetal`, `:limit`, and others) to express functional part access via
 * `operator->` while preserving explicit opt-in semantics.
 *
 * Overloads support both wrapper types exposing a member `operator->` and
 * raw pointers.
 */
export template <typename Whole>
constexpr auto arrow_drill_down(const Whole& whole)
  requires requires { whole.operator->(); }
{
  return *whole.operator->();
}

/** @brief Pointer overload for generic drill-down projection. */
export template <typename T>
constexpr T arrow_drill_down(const T* whole) {
  return *whole;
}

// Compiler-validated documentation witnesses for the mereological ladder.
static_assert(
    IsPartRelation<int>,
    "Parthood axioms must hold for the canonical integer order witness.");
static_assert(Parthood<int>,
              "Parthood concept must hold for the canonical integer witness.");
static_assert(
    requires(const int* p) {
      { arrow_drill_down(p) } -> std::same_as<int>;
    },
    "Pointer drill-down overload returns the pointed-to value, not a "
    "reference into it (Jlt Rule 1, #1061).");
static_assert(IsPartialOrder<int>,
              "Partial-order stage must refine the parthood axioms.");
static_assert(IsTotalOrder<int>,
              "Total-order stage must refine partial-order parthood.");
static_assert(!IsTotalOrder<double>,
              "<= on double is no total order: NaN is comparable with nothing "
              "(#1043; std::totally_ordered<double> certifies nothing)");

static_assert(IsMereologicalMeetMagma<int, Inf>);
static_assert(IsMereologicalJoinMagma<int, Sup>);
static_assert(IsMereologicalMeetSemigroup<int, Inf>);
static_assert(IsMereologicalJoinSemigroup<int, Sup>);
static_assert(IsMereologicalMeetBand<int, Inf>);
static_assert(IsMereologicalJoinBand<int, Sup>);
static_assert(IsMereologicalSkewLattice<int, Sup, Inf>);

namespace detail {
// Minimal positive witness for IsMereologicalCutCandidate.
struct merc_filtered {
  constexpr bool operator<=(const int&) const { return true; }
};
struct merc_shell {
  using FilteredSpace = merc_filtered;
  constexpr merc_filtered filter(const int&) const { return {}; }
};
}  // namespace detail

static_assert(
    IsMereologicalCutCandidate<detail::merc_shell, int>,
    "Transitional cut candidate must hold for the canonical demo witness "
    "(Issue #195).");

}  // namespace dedekind::category
