/**
 * @file dedekind/category/posetal.cppm
 * @partition :posetal
 * @brief Posetal categories — categories derived from partial orders.
 *
 * @section posetal__Categorical_Definition
 * A Posetal Category is a category where for any two objects A and B, there is
 * **at most one** morphism from A to B. In this framework:
 * - Objects are elements of the set.
 * - Morphisms represent the relation (a ≤ b).
 * - Identity morphisms correspond to Reflexivity (a ≤ a).
 * - Composition corresponds to Transitivity (a ≤ b and b ≤ c implies a ≤ c).
 * - Skeletality in the category corresponds to Antisymmetry (a ≤ b and b ≤ a
 * implies a = b).
 *
 * @section posetal__Order_Structure
 * This structure corresponds to a **Partially Ordered Set (Poset)**. Unlike a
 * Preorder, a Posetal Category is skeletal, meaning isomorphic objects are
 * identical.
 *
 * Textbook defaults in this partition:
 * - Relation defaults to `std::less_equal<T>` (the canonical order witness).
 * - Logic defaults to `Boole` (Boolean Ω).
 *
 * @quote
 * "In a sense, the most basic category is a partially ordered set;
 *  the arrows are just the instances of the order relation."
 *  — Saunders Mac Lane, *Categories for the Working Mathematician*
 *
 * @see https://en.wikipedia.org/wiki/Partially_ordered_set
 * @see https://en.wikipedia.org/wiki/Preorder
 *
 * @tparam T The type of objects in the poset.
 * @tparam Rel The relation defining the order (the Morphism Generator).
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @note "Science, in other words, is a system of relations."
 *       -- Henri Poincare, The Value of Science (1905)
 */
module;

#include <algorithm>
#include <array>  // the laws of a function, enumerated
#include <concepts>
#include <cstddef>  // std::size_t: the walk budget
#include <functional>
#include <limits>
#include <ranges>
#include <type_traits>  // std::bool_constant: the monotone witness
#include <utility>
#include <variant>  // the ordinal sum: std::variant's own order

export module dedekind.category:posetal;

import :logic;
import :mereology;
import :species;
import :involution;  // IsInvolution: the law the engine reads, as the iso hook
                     // does
import :morphism;    // IsArrow / IsBijectiveArrow / Identity (gates for
                     // IsMonotone / IsAntiMonotone / IsOrderIsomorphism)
import :chain;       // the step and the bounds a law walks
import :thin;        // IsThinCategory — the faithful row-1 inclusion that
                     // IsPosetal explicitly imports per #698 Slice 1.

namespace dedekind::category {

/** @section posetal__The_Laws_On_A_Chain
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

/** @brief K₃'s total order under @c <=.  @c Ternary is the 3-chain
 *  @c False @c < @c Unknown @c < @c True; a scoped enum, so no blanket over
 *  types covers it (an arbitrary enum's @c <=> may fail the laws; #946
 *  review).  Nothing registered here: */
// K₃ is a discrete bounded chain (its step above,
// its bounds the identities of Sup / Inf), so each order law is decided by
// its law for every relation on K₃ (the laws on a chain, above).

static_assert(is_reflexive_v<Ternary, std::less_equal<>> &&
                  is_transitive_v<Ternary, std::less_equal<>> &&
                  is_antisymmetric_v<Ternary, std::less_equal<>>,
              "K₃ is a partial (indeed total) order under <=");

/** @brief K₃'s total order under the @b typed relation @c std::less_equal<T>.
 *  The @c order:: concepts (@c IsPreOrdered / @c IsTotallyOrdered) query the
 *  @b transparent @c std::less_equal<> registered above, but the @c category::
 *  order concepts (@c IsPartRelation / @c IsPosetal / @c IsTotalOrder / @c
 *  IsThinCategory) default @c Rel to the @b typed @c std::less_equal<Ternary>
 *  and query the traits for @b that exact type, so the transparent form does
 *  not reach them.  Each law is decided by its law, for every relation on
 *  K₃ (the laws on a chain, above), nothing registered for THIS carrier, and
 * never by
 *  @c std::totally_ordered (#1043).  It
 *  is also the order the @c :mereology @c SupInfLattice gate certifies against
 * (a genuine total order cannot contain NaN). */

static_assert(is_reflexive_v<Ternary, std::less_equal<Ternary>> &&
                  is_transitive_v<Ternary, std::less_equal<Ternary>> &&
                  is_antisymmetric_v<Ternary, std::less_equal<Ternary>>,
              "K₃ is a total order under the typed std::less_equal<Ternary> "
              "(every order law decided along the chain)");

// One law, every relation on K₃: ≤ (both spellings), ≥ and == are reflexive,
// <, > and != are not, with no registration per operator.
static_assert(IsReflexive<Ternary, std::less_equal<Ternary>> &&
                  IsReflexive<Ternary, std::less_equal<>> &&
                  IsReflexive<Ternary, std::greater_equal<Ternary>> &&
                  IsReflexive<Ternary, std::equal_to<Ternary>>,
              "≤, ≥ and == on K₃ are reflexive: the law decides each");
static_assert(IsTotalOrder<Ternary, std::greater_equal<Ternary>> &&
                  IsReflexive<Ternary, std::equal_to<Ternary>> &&
                  IsTransitive<Ternary, std::equal_to<Ternary>> &&
                  IsAntisymmetric<Ternary, std::equal_to<Ternary>>,
              "≥ on K₃ is a total order, == reflexive, transitive and "
              "antisymmetric: every law decided, none registered");
static_assert(!IsReflexive<Ternary, std::less<Ternary>> &&
                  !IsReflexive<Ternary, std::greater<Ternary>> &&
                  !IsReflexive<Ternary, std::not_equal_to<Ternary>>,
              "<, > and != on K₃ are not reflexive: the law refutes each");

// K₃'s lattice laws through its species' op-types (moved from :logic, where
// the order Sup / Inf read is not yet decided).
static_assert(distributive<Kleene::Ω>(Kleene::JoinOp{}, Kleene::MeetOp{}) &&
                  distributive<Kleene::Ω>(Kleene::MeetOp{}, Kleene::JoinOp{}),
              "K₃: the OR/AND op-types distribute (Sup / Inf on Ternary)");
static_assert(is_absorptive_v<Kleene::Ω, Kleene::JoinOp, Kleene::MeetOp>,
              "K₃: the OR/AND op-types are mutually absorptive");

/**
 * @concept IsPosetal
 * @brief A Category where morphisms are governed by a specific Logic Species
 * (Ω).
 *
 * This definition reifies the Poset as a skeletal category over a Topos L.
 * By default, it assumes Classical (Boolean) logic, but it can be
 * parameterized to support intuitionistic or fuzzy relations.
 *
 * @details
 * @c IsPosetal is the strict refinement of @c IsThinCategory (#698 row 1):
 * a posetal category is a thin category that is @b also @b skeletal
 * (antisymmetric).  The faithful inclusion @c IsPosetal @c ⊊
 * @c IsThinCategory is encoded definitionally in the signature per the
 * project's @em "faithful specialization in the type signature from day
 * one" posture (#698).
 *
 * @tparam T   The Domain (Objects).
 * @tparam Rel The Relation (Morphisms).
 * @tparam L   The Logic Species (The Subobject Classifier).
 */
export template <typename T, typename Rel = std::less_equal<T>,
                 typename L = Boole>
concept IsPosetal =
    IsThinCategory<T, Rel, L> &&  // Faithful inclusion: every poset IS thin
                                  // (preorder + antisymmetric); #698 Slice 1.
    IsPartialOrder<T, Rel, typename L::Ω> && requires(Rel rel, T a, T b) {
      // The relation must yield a result from the logical classifier
      { rel(a, b) } -> std::same_as<typename L::Ω>;
    };

/**
 * @concept IsTotallyOrderedPosetal
 * @brief Posetal refinement where the underlying order is total/linear.
 */
export template <typename T, typename Rel = std::less_equal<T>,
                 typename L = Boole>
concept IsTotallyOrderedPosetal =
    IsPosetal<T, Rel, L> && IsTotalOrder<T, Rel, typename L::Ω>;

/**
 * @concept IsOrderMeetSemilattice
 * @brief Order-theoretic meet-semilattice as a commutative refinement.
 *
 * @details
 * In the module hierarchy, `:mereology` provides the upstream associative +
 * idempotent meet band. `:posetal` refines that structure with commutativity,
 * yielding the order-theoretic meet-semilattice notion.
 *
 * @note Naming history: an `IsOrderMeetSemilatticeSignature` shape mixin
 * was previously bundled into this concept's body; it was retired
 * because @c IsMereologicalMeetBand transitively requires
 * @c IsMereologicalMeetMagma, which already checks the operator
 * surface (@c meet(a, b) @c -> @c convertible_to<T>).  Callsites that
 * need just the operator-surface check use the magma concept directly.
 */
export template <typename T, typename Meet = Inf>
concept IsOrderMeetSemilattice =
    IsMereologicalMeetBand<T, Meet> && IsCommutative<T, Meet>;

/**
 * @concept IsCertifiedOrderMeetSemilattice
 * @brief Trait-certified meet-semilattice (associative + idempotent +
 * commutative).
 */
export template <typename T, typename Meet = Inf>
concept IsCertifiedOrderMeetSemilattice = IsOrderMeetSemilattice<T, Meet>;

/**
 * @concept IsOrderJoinSemilattice
 * @brief Order-theoretic join-semilattice as a commutative refinement.
 *
 * @details
 * In the module hierarchy, `:mereology` provides the upstream associative +
 * idempotent join band. `:posetal` refines that structure with commutativity,
 * yielding the order-theoretic join-semilattice notion.
 *
 * @note Naming history: an `IsOrderJoinSemilatticeSignature` shape mixin
 * was previously bundled into this concept's body; it was retired
 * because @c IsMereologicalJoinBand transitively requires
 * @c IsMereologicalJoinMagma, which already checks the operator
 * surface (@c join(a, b) @c -> @c convertible_to<T>).  Callsites that
 * need just the operator-surface check use the magma concept directly.
 */
export template <typename T, typename Join = Sup>
concept IsOrderJoinSemilattice =
    IsMereologicalJoinBand<T, Join> && IsCommutative<T, Join>;

/**
 * @concept IsCertifiedOrderJoinSemilattice
 * @brief Trait-certified join-semilattice (associative + idempotent +
 * commutative).
 */
export template <typename T, typename Join = Sup>
concept IsCertifiedOrderJoinSemilattice = IsOrderJoinSemilattice<T, Join>;

/**
 * @concept IsOrderLatticeOperations
 * @brief Order-theoretic lattice operations as commutative + absorptive
 * refinement over upstream mereological lattice operations.
 *
 * @note Naming history: this concept previously bundled an
 * @c IsOrderLatticeOperationsSignature signature mixin alongside the
 * semantic clauses, mixing syntax (operator surface check) with
 * semantics (axiomatic lattice claims).  The signature mixin was
 * removed (and the now-unused signature concept retired) because
 * @c IsOrderJoinSemilattice / @c IsOrderMeetSemilattice already imply
 * the operator surface through their upstream mereological magma
 * concepts (@c IsMereologicalJoinMagma / @c IsMereologicalMeetMagma).
 * The bundled concept here is purely semantic.
 */
export template <typename T, typename Join = Sup, typename Meet = Inf>
concept IsOrderLatticeOperations =
    IsMereologicalLatticeOperations<T, Join, Meet> &&
    IsOrderJoinSemilattice<T, Join> && IsOrderMeetSemilattice<T, Meet> &&
    IsAbsorptive<T, Join, Meet>;

/**
 * @concept IsCertifiedOrderLatticeOperations
 * @brief Trait-certified lattice operations (commutative semilattices +
 * absorption).
 */
export template <typename T, typename Join = Sup, typename Meet = Inf>
concept IsCertifiedOrderLatticeOperations =
    IsOrderLatticeOperations<T, Join, Meet>;

/**
 * @concept IsOrderDistributiveLatticeOperations
 * @brief Distributive lattice refinement over `IsOrderLatticeOperations`.
 *
 * @see https://en.wikipedia.org/wiki/Distributive_lattice
 */
export template <typename T, typename Join = Sup, typename Meet = Inf>
concept IsOrderDistributiveLatticeOperations =
    IsOrderLatticeOperations<T, Join, Meet> && DistributesOver<T, Join, Meet> &&
    DistributesOver<T, Meet, Join>;

/**
 * @concept IsCertifiedOrderDistributiveLatticeOperations
 * @brief Trait-certified distributive lattice refinement.
 */
export template <typename T, typename Join = Sup, typename Meet = Inf>
concept IsCertifiedOrderDistributiveLatticeOperations =
    IsOrderDistributiveLatticeOperations<T, Join, Meet>;

using DefaultJoin = Sup;
using DefaultMeet = Inf;

/**
 * @concept IsPathProjection
 * @brief Projection contract used by `check_path` to map objects into an
 * orderable relation carrier.
 */
export template <typename Project, typename T, typename Rel, typename Ω>
concept IsPathProjection = requires(Project project, T x, Rel rel) {
  { project(x) };
  { rel(project(x), project(x)) } -> std::same_as<Ω>;
};

// Upstream/downstream alignment: posetal concepts refine mereological ones.
static_assert(IsOrderMeetSemilattice<int, DefaultMeet>);
static_assert(IsMereologicalMeetBand<int, DefaultMeet>);
static_assert(IsOrderJoinSemilattice<int, DefaultJoin>);
static_assert(IsMereologicalJoinBand<int, DefaultJoin>);
static_assert(IsOrderLatticeOperations<int, DefaultJoin, DefaultMeet>);
static_assert(IsMereologicalLatticeOperations<int, DefaultJoin, DefaultMeet>);
static_assert(
    IsOrderDistributiveLatticeOperations<int, DefaultJoin, DefaultMeet>);

// Compatibility aliases are intentionally locked to the refined concepts.
static_assert(IsCertifiedOrderMeetSemilattice<int, DefaultMeet>);
static_assert(IsCertifiedOrderMeetSemilattice<int, DefaultMeet> ==
              IsOrderMeetSemilattice<int, DefaultMeet>);
static_assert(IsCertifiedOrderJoinSemilattice<int, DefaultJoin>);
static_assert(IsCertifiedOrderJoinSemilattice<int, DefaultJoin> ==
              IsOrderJoinSemilattice<int, DefaultJoin>);
static_assert(IsCertifiedOrderLatticeOperations<int, DefaultJoin, DefaultMeet>);
static_assert(
    IsCertifiedOrderLatticeOperations<int, DefaultJoin, DefaultMeet> ==
    IsOrderLatticeOperations<int, DefaultJoin, DefaultMeet>);
static_assert(IsCertifiedOrderDistributiveLatticeOperations<int, DefaultJoin,
                                                            DefaultMeet>);
static_assert(
    IsCertifiedOrderDistributiveLatticeOperations<int, DefaultJoin,
                                                  DefaultMeet> ==
    IsOrderDistributiveLatticeOperations<int, DefaultJoin, DefaultMeet>);

/**
 * @brief Verify that a two-step path A→B→C exists in the posetal category.
 *
 * @details
 * This helper checks a two-edge witness `A→B` and `B→C` using the supplied
 * relation and projector. The result is expressed in the truth-value codomain
 * Ω of the chosen Logic species L, so it works uniformly for Classical,
 * Ternary, or any other pluggable logical universe — no `bool` hard-codes.
 *
 * If `Rel` also models a posetal relation for the projected carrier,
 * transitivity gives the direct edge `A→C` as a derived fact.
 *
 * @tparam T   Object type.
 * @tparam Rel Relation type used to witness each edge.
 * @tparam L   Logic species providing `AND` and the `Ω` codomain.
 */
export template <typename T, typename Rel = std::less_equal<T>,
                 typename L = Boole, typename Project = std::identity>
  requires IsPathProjection<Project, T, Rel, typename L::Ω>
constexpr typename L::Ω check_path(T a, T b, T c, Project project = {}) {
  const auto rel = Rel{};
  // A two-step path exists iff both edges are present.
  // Transitivity (axiom of IsPosetal) guarantees the direct edge A→C.
  return L::AND(rel(project(a), project(b)), rel(project(b), project(c)));
}

static_assert(check_path<int, std::less_equal<int>>(1, 2, 3));
static_assert(!check_path<int, std::less_equal<int>>(3, 2, 1));

/**
 * @brief Opt-in drill-down projector for min/max result carriers.
 *
 * @details
 * This helper specializes the upstream `arrow_drill_down` projector from
 * `:mereology` to extract the `min` component used as an order witness.
 *
 * @tparam Whole Carrier type accepted by `arrow_drill_down(whole)` where the
 *         projected object exposes a `min` field.
 * @param whole The projected carrier.
 * @return Reference to the `min` component used as the relation witness.
 */
export template <typename Whole>
constexpr auto arrow_drill_down_min(const Whole& whole)
  requires requires { arrow_drill_down(whole).min; }
{
  return arrow_drill_down(whole).min;
}

constexpr std::ranges::min_max_result<int> p1{1, 0};
constexpr std::ranges::min_max_result<int> p2{2, 0};
constexpr std::ranges::min_max_result<int> p3{3, 0};

static_assert(
    IsPathProjection<
        decltype(arrow_drill_down_min<const std::ranges::min_max_result<int>*>),
        const std::ranges::min_max_result<int>*, std::less_equal<int>, bool>);

static_assert(
    check_path<const std::ranges::min_max_result<int>*, std::less_equal<int>,
               Boole>(
        &p1, &p2, &p3,
        arrow_drill_down_min<const std::ranges::min_max_result<int>*>),
    "Opt-in operator-> drill-down must preserve posetal path semantics.");

// ---------------------------------------------------------------------------
// Order-aware morphism classes (#664 acceptance criteria, 2026-05-14).
//
// Sibling vocabulary to @c :morphism's @c IsMonicArrow / @c IsEpicArrow /
// @c IsBijectiveArrow: those are the order-FREE morphism classes (injective /
// surjective / bijective predicates on a single arrow @c F).  The classes
// below add the order-AWARE classes (monotone / anti-monotone / order-
// isomorphism / order-anti-isomorphism), parameterised by the ambient
// order relation @c Op.  Per Mac Lane CWM ("the arrows are just the
// instances of the order relation"), monotone maps are the arrows between
// posetal categories — this is their natural home.
//
// Pattern: same as @c :morphism's @c is_monic_arrow_v / @c IsMonicArrow
// pair — an opt-in trait that defaults to @c false plus a concept that
// gates on @c IsArrow @c && the trait.  White-list witnesses where the
// proof is reachable at landing time; downstream partitions late-bind
// additional proofs by adding their own trait specialisations.  No wrapper
// structs (Juliet posture): the trait carries the structural claim
// without an extra type.
//
// Variance as a LOGIC PROGRAM (#908).  Read together, these specialisations
// form a small Datalog-style rule base whose engine is the compiler's own
// template resolution: a CONSTRAINED partial specialisation IS a Horn clause,
// its @c requires clause the body, its head the trait it sets.  So variance is
// almost never TAGGED per type; it is INFERRED by the same "inference composes,
// tagging explodes" discipline as the rest of the library.  The base facts are
// the irreducible leaves --- @c is_monotone_v<Identity,Op> (covariant) and
// @c is_antimonotone_v<NegationArrow,Op> (contravariant) --- and every
// structured arrow derives its variance from its parts:
//   Copy   @c Δ:A→A×A   monotone  ∀ carrier/order (pairing of monotone legs);
//   Merge  @c ∧:A×A→A   monotone  ⟸ @c IsOrderMeetSemilattice (glb is
//   monotone); Tensor @c R⊗S       monotone  ⟸ @c IsMonotone(R) @c ∧ @c
//   IsMonotone(S), and
//                        antitone  ⟸ both legs antitone (⊗ is a bifunctor).
//   Compose @c g∘f    variance MULTIPLIES: @c co∘co=co, @c anti∘anti=co,
//                      @c co∘anti=anti (registered below, on @c :morphism's
//                      reified @c Compose<F,G>).
// (The Copy / Merge / Tensor clauses live in @c :cartesian_bicategory, next to
// the arrows they classify.)  With composition seated on @c Compose, the rule
// base is closed under the categorical operations (identity, composition,
// product); atomic maps remain the only white-listed base facts.
//
// User's mnemonic ("iso / mono => enabling"): order-isos enable clean
// halfspace-pivot transport (result is again a halfspace); monos-without-
// inverse enable image-with-witness transport (halfspace + a divisibility
// witness on the preimage, e.g.\ scaling on a ring that is not a field).
// The vocabulary below names the enabling shapes so order-transport can
// dispatch on them rather than on per-case positive/negative branching.
// ---------------------------------------------------------------------------

/**
 * @brief User-declared monotonicity witness for an arrow type @c F
 *        with respect to the ambient order relation @c Op.
 *
 * @details Monotonicity cannot be verified at compile time in general
 *          (it quantifies over all input pairs); users specialise this
 *          to @c true to declare that @c F preserves the order @c Op
 *          (∀ @c x, @c y: @c Op(x, @c y) @c ⇒ @c Op(F(x), @c F(y))).
 *          The compiler trusts the declaration; the public review
 *          process is the audit trail.  Mirrors @c is_monic_arrow_v
 *          in @c :morphism (same opt-in pattern).
 *
 *          Default relation @c std::less_equal<> matches the partition
 *          convention (see partition header).
 */
/** @brief The trait behind @c is_monotone_v, a struct so that a downstream
 *  module can state the fact for a whole arrow @b family at once (a partial
 *  specialisation on the family's pattern; a variable-template partial
 *  specialisation does not fire across module boundaries, a struct's does):
 *  the theorem that every @c Preimage<F> preserves inclusion is stated once,
 *  not tagged per instance. */
export template <typename F, typename Op>
struct monotone_trait : std::false_type {};
export template <typename F, typename Op = std::less_equal<>>
inline constexpr bool is_monotone_v =
    monotone_trait<std::remove_cvref_t<F>, Op>::value;

/**
 * @concept IsMonotone
 * @brief An arrow @c F declared to be @b order-preserving with respect
 *        to the ambient order relation @c Op.
 *
 * @details ∀ @c x, @c y in @c Dom<F>: @c Op(x, @c y) @c ⇒ @c
 *          Op(F(x), @c F(y)).  Per Mac Lane, this is the canonical
 *          shape of an arrow between posetal categories.
 */
export template <typename F, typename Op = std::less_equal<>>
concept IsMonotone = IsArrow<F> && is_monotone_v<std::remove_cvref_t<F>, Op>;

/**
 * @brief User-declared anti-monotonicity witness for an arrow type
 *        @c F with respect to the ambient order relation @c Op.
 *
 * @details ∀ @c x, @c y: @c Op(x, @c y) @c ⇒ @c Op(F(y), @c F(x))
 *          (order @b reversed).  Mirrors @c is_monotone_v; same
 *          opt-in trait pattern.  Composition rule (audit-trail
 *          property): @c IsAntiMonotone @c ∘ @c IsAntiMonotone @c =
 *          @c IsMonotone (two flips cancel).
 */
/** @brief The trait behind @c is_antimonotone_v; a struct, as @c
 * monotone_trait, for the family-wide facts stated downstream. */
export template <typename F, typename Op>
struct antimonotone_trait : std::false_type {};
export template <typename F, typename Op = std::less_equal<>>
inline constexpr bool is_antimonotone_v =
    antimonotone_trait<std::remove_cvref_t<F>, Op>::value;

/**
 * @concept IsAntiMonotone
 * @brief An arrow @c F declared to be @b order-reversing with respect
 *        to the ambient order relation @c Op.
 */
export template <typename F, typename Op = std::less_equal<>>
concept IsAntiMonotone =
    IsArrow<F> && is_antimonotone_v<std::remove_cvref_t<F>, Op>;

/**
 * @concept IsVariant
 * @brief An arrow with a @b definite variance: order-preserving
 *        (@c IsMonotone) or order-reversing (@c IsAntiMonotone).  The
 *        leg-shape of a Galois connection, whose adjoints are always one or
 *        the other.  Mirrors @c :limit::IsBoundaryObject's @c "X @c || @c dual"
 *        disjunction shape.
 * @note Variance is DERIVED for the structured arrows and ASSERTED for the
 *       irreducible leaf maps (#908).  Derived: @c Identity and the negation
 *       @c NegationArrow (below), and the spider @c Copy / @c Merge whose
 *       monotonicity is a theorem gated on @c IsOrderMeetSemilattice
 *       (@c :cartesian_bicategory).  Asserted: atomic order-preserving maps
 *       (the @c ℕ↪ℤ / @c sint / @c uint embeddings) register @c is_monotone_v
 *       directly, since their variance is a fact about that specific map, not a
 *       consequence of its type ("inference composes, tagging explodes": tag
 *       only the irreducible leaves).  A general op-derived
 * variance-composition law (@c co∘co=co, @c antitone∘antitone=monotone) awaits
 * a reified composition arrow; the two-axis (contravariant-domain /
 *       covariant-codomain) reading is the hyperdoctrine extension.
 */
export template <typename F, typename Op = std::less_equal<>>
concept IsVariant =
    // F is an arrow (each disjunct below also implies it, but stated up front
    // so the @c Dom<F> / @c Cod<F> ties are well-formed; the @c &&
    // short-circuits before they are evaluated for a non-arrow).
    IsArrow<F> &&
    // @c Op is not arbitrary: variance is measured against a homogeneous binary
    // relation living on one of the arrow's OWN carriers --- its domain @b or
    // its codomain.  The disjunction is load-bearing: @c Copy<A>'s order is the
    // product order @c ≤× on its @b codomain @c A×A, not an order on its domain
    // @c A, so a domain-only tie would wrongly reject it.
    (
        requires(Op op, Dom<F> a) { op(a, a); } ||
        requires(Op op, Cod<F> c) { op(c, c); }) &&
    (IsMonotone<F, Op> || IsAntiMonotone<F, Op>);

/**
 * @concept IsOrderIsomorphism
 * @brief An arrow that is both an order-preserving map and a bijection.
 *
 * @details Composes the categorical bijection certificate
 *          (@c :morphism::IsBijectiveArrow @c = @c IsMonicArrow @c &&
 *          @c IsEpicArrow) with the order-preservation trait above.
 *          This is the textbook "enabling" class for clean halfspace-
 *          pivot transport in @c :algebra:halfspace_transport: the image
 *          of a halfspace under an order-iso is again a halfspace.
 */
export template <typename F, typename Op = std::less_equal<>>
concept IsOrderIsomorphism = IsBijectiveArrow<F> && IsMonotone<F, Op>;

/**
 * @concept IsOrderAntiIsomorphism
 * @brief An arrow that is both an order-reversing map and a bijection.
 *
 * @details Composes @c IsBijectiveArrow with @c IsAntiMonotone.  Under
 *          this class, halfspace-pivot transport remains clean but the
 *          direction (Upward / Downward) is @b flipped — the structural
 *          reason multiplicative scaling by a negative scalar on an
 *          ordered field flips the halfspace's direction.
 */
export template <typename F, typename Op = std::less_equal<>>
concept IsOrderAntiIsomorphism = IsBijectiveArrow<F> && IsAntiMonotone<F, Op>;

// Identity arrows are monotone under any relation: id(x) = x, so
// Op(x, y) ⇒ Op(id(x), id(y)) holds trivially.
template <typename T, typename Op>
inline constexpr bool is_monotone_v<Identity<T>, Op> = true;

// Identity arrows are therefore order-isomorphisms (they are bijective
// via the @c :morphism registration AND monotone via the above).
static_assert(IsMonotone<Identity<int>>,
              "Identity must be recognised as a monotone arrow.");
static_assert(IsOrderIsomorphism<Identity<int>>,
              "Identity must be recognised as an order-isomorphism "
              "(bijection + monotone).");

// Antitone mirror of the Identity monotone witness above: the logic negation
// arrow @c NegationArrow<L> (¬ = @c L::RFL on the truth object @c Ω, reified in
// @c :logic beside @c logic_complement) is @b order-reversing on the truth
// chain --- @c Op(a,b) @c ⇒ @c Op(¬b,¬a) --- so it grounds @c IsAntiMonotone /
// @c IsVariant the way @c Identity grounds @c IsMonotone (#908).  Registered
// for every @c Op, the antitone analogue of the universal
// @c is_monotone_v<Identity<T>,Op>.  (¬¬=id makes it an involution, morally an
// order-anti-isomorphism; the bijection certificate lives on @c :involution, so
// this claims only the variance.)
template <typename L, typename Op>
inline constexpr bool is_antimonotone_v<NegationArrow<L>, Op> = true;

static_assert(IsAntiMonotone<NegationArrow<Boole>>,
              "Logic negation ¬ is the canonical order-reversing arrow "
              "(the antitone mirror of Identity's monotone witness).");
static_assert(IsAntiMonotone<NegationArrow<Kleene>>,
              "K₃ negation reflects the chain about Unknown: order-reversing.");
static_assert(IsVariant<NegationArrow<Boole>>,
              "¬ has a definite variance (antitone), hence IsVariant.");

// Covariant mirror of the negation witness: the dominance inclusion
// @c ι:𝔹↪Ω (@c LiftLogic<L>, reified in @c :logic beside @c lift_logic) is
// @b order-PRESERVING --- @c ⊥≤⊤ embeds as @c False≤True in @c Ω --- so it
// grounds @c IsMonotone / @c IsVariant on the CODOMAIN axis of a classifier
// @c χ:A→Ω the way @c NegationArrow grounds the antitone case (#908).  It is
// the covariant leg the two-axis reading (#894/#897) postcomposes onto.
// Registered for every @c Op, the covariant analogue of the universal
// @c is_monotone_v<Identity<T>,Op>.
template <typename L, typename Op>
inline constexpr bool is_monotone_v<LiftLogic<L>, Op> = true;

static_assert(IsMonotone<LiftLogic<Boole>>,
              "The dominance inclusion 𝔹↪Ω is order-preserving (⊥↦False, "
              "⊤↦True): the covariant codomain axis.");
static_assert(IsMonotone<LiftLogic<Kleene>>,
              "𝔹↪K₃ embeds bool as {False,True}, order-preserving.");
static_assert(IsVariant<LiftLogic<Boole>>,
              "ι has a definite variance (covariant), hence IsVariant.");

// The COMPOSITION clause of the variance logic program (#908), registered on
// the reified composition arrow @c Compose<F,G> = @c g∘f (@c :morphism).  The
// classic sign rule: variance MULTIPLIES along composition, so two definite
// variances compose to a definite one and two flips cancel.
//   co∘co   = co        (monotone ∘ monotone)
//   anti∘anti = co       (two order-reversals cancel)
//   co∘anti = anti,  anti∘co = anti
// The sign table is a fact of the law engine (@c :logic, @c infer): each trait
// below reads it on the legs' profiles, one rule for both readers (#1049). This
// is the rule that was MISSING while composition was only the ad-hoc @c
// operator>>; reifying @c Compose seated it.
// ---------------------------------------------------------------------------
// A profile: one answer in K₃ per law (#1049)
// ---------------------------------------------------------------------------

/** @brief The laws an arrow is known to have, one answer in K₃ per law:
 *  @c True where certified, @c Unknown where not, never @c False (a profile
 *  certifies, it does not refute).  The pointwise lift Ω^E of the truth chain
 *  to the laws (@c lattice__Omega_First_Pointwise_Lift), restricted to its
 *  sub-chain Σ = {Unknown < True}: combined law by law with @c Inf / @c Sup.
 *  Read by the laws of functions below and by the laws of relations
 *  (@c relational:dyadic).  @tparam E the laws, an enumeration
 *  0 … N − 1.  @tparam N how many. */
export template <typename E, std::size_t N>
struct Profile {
  std::array<Ternary, N> of{};  // value-initialised: every law Unknown
  constexpr Ternary operator[](E w) const {
    return of[static_cast<std::size_t>(w)];
  }
  /** @brief This profile with law @c w certified: a new profile, this one
   *  unchanged.  @param w the law. */
  constexpr Profile with(E w) const {
    Profile p = *this;
    p.of[static_cast<std::size_t>(w)] = Ternary::True;
    return p;
  }
  constexpr bool operator==(const Profile&) const = default;
  /** @brief The profile whose answer at each law is @c f(law): the one loop
   *  every engine runs, law by law.  @param f the answer per law. */
  template <typename F>
    requires std::invocable<const F&, E>
  static constexpr Profile tabulate(const F& f) {
    return [&f]<std::size_t... I>(std::index_sequence<I...>) {
      return Profile{std::array<Ternary, N>{f(static_cast<E>(I))...}};
    }(std::make_index_sequence<N>{});
  }
};
static_assert(Ternary{} == Ternary::Unknown,
              "a value-initialised profile certifies nothing");

// ---------------------------------------------------------------------------
// The laws of a function: one engine, read by type and by value (#1049)
// ---------------------------------------------------------------------------

/** @section posetal__The_Laws_Of_A_Function
 *  A law of a function (injective, surjective, monotone, antitone,
 *  involutive, constant) is a class of arrows; an arrow's @b profile (@c
 * Profile,
 *  @c :logic) is the laws it is known to have.  The profiles are a finite
 *  algebra over the formers of arrows (∘, ×, +, ⟨,⟩, [,]): per law a
 *  homomorphism into (Σ, ∧) where the law is closed under the former, the
 *  sign product where it is a variance (the group {+, −} of #908, with an
 *  absorbing "unknown"), and an entailment that saturates a profile (a
 *  closure operator).  The profile of an arrow term is the unique
 *  homomorphism out of the term algebra (initial-algebra semantics: a fold,
 *  @c LawAlgebra for @c cata in @c :f_algebra), sound because each former's
 *  rule soundly abstracts the former (abstract interpretation: inferred ≤
 *  true).  Read twice: by the traits on @c Compose at compile time (below),
 *  by a fold over a term built at runtime.  Monotone and antitone are read
 *  under an order @c Op; a former over a product reads each leg under its
 *  own order and combines the profiles here. */
export enum class ArrowLaw : unsigned {
  Injective,
  Surjective,
  Monotone,
  Antitone,
  Involutive,
  Constant  // every argument to one value: monotone and antitone, under any
            // order, and on a chain exactly that (the Jlt paper's Figure 2)
};
export inline constexpr std::array<ArrowLaw, 6> every_arrow_law{
    ArrowLaw::Injective, ArrowLaw::Surjective, ArrowLaw::Monotone,
    ArrowLaw::Antitone,  ArrowLaw::Involutive, ArrowLaw::Constant};
/** @brief The formers of arrows: g ∘ f, f × g, f + g, ⟨f, g⟩, [f, g]. */
export enum class ArrowNode { Compose, Product, Sum, Pairing, Copairing };
/** @brief The profile of a function. */
export using ArrowLaws = Profile<ArrowLaw, every_arrow_law.size()>;

/** @brief What a profile says about monotonicity: the law read off the
 *  fold's result, in K₃ (@c True where certified, @c Unknown where not). */
export constexpr Ternary monotone(ArrowLaws p) { return p[ArrowLaw::Monotone]; }

/** @brief The engine at one law: a former's answer from its legs' profiles,
 *  their laws combined by the chain's own @c Inf (both legs) and @c Sup
 *  (either leg).  The facts, each a theorem about functions:
 *  - @b closure: injective and surjective functions are closed under ∘, ×,
 *    +; involutive ones under × and +; constant ones under × and ⟨,⟩, and
 *    g ∘ f is constant as soon as either leg is, while f + g never is (it
 *    lands in two summands); monotone ones under × (the
 *    componentwise order) and + (@c std::variant's order, by summand first);
 *    antitone ones under × only (a sum's order keeps inl < inr, it does not
 *    reverse it);
 *  - @b the @b sign @b table: variance multiplies along ∘ (monotone ∘
 *    monotone and antitone ∘ antitone are monotone; mixed, antitone);
 *  - @b duality: ⟨f, g⟩ is injective when either leg is, [f, g] surjective
 *    when either leg is; ⟨f, g⟩ keeps a variance both legs share, [f, g]
 *    none (it compares across summands, which neither leg governs).
 *  A variance is read under an order; these facts are about the former's own
 *  order (componentwise, by summand), and a fold under another order drops
 *  them (@c without_variance).
 *  The formers are in @c :cartesian: ⟨,⟩ and [,] as arrow types, × and + by
 *  their defining forms (f × g = ⟨f ∘ π₁, g ∘ π₂⟩, f + g = [ι₁ ∘ f, ι₂ ∘ g]),
 *  recognised by the readers so the facts on × and + keep their precision.
 *  @param w the law.  @param n the former.  @param a
 *  @param b the legs' profiles (for ∘, @c a is the first arrow applied). */
export constexpr Ternary infer(ArrowLaw w, ArrowNode n, const ArrowLaws& a,
                               const ArrowLaws& b) {
  using L = ArrowLaw;
  switch (n) {
    case ArrowNode::Compose:
      switch (w) {
        case L::Injective:
        case L::Surjective:
          return Inf{}(a[w], b[w]);
        case L::Monotone:
          return Sup{}(Inf{}(a[L::Monotone], b[L::Monotone]),
                       Inf{}(a[L::Antitone], b[L::Antitone]));
        case L::Antitone:
          return Sup{}(Inf{}(a[L::Monotone], b[L::Antitone]),
                       Inf{}(a[L::Antitone], b[L::Monotone]));
        case L::Involutive:
          return Ternary::Unknown;
        case L::Constant:  // g ∘ f is constant as soon as either leg is
          return Sup{}(a[w], b[w]);
      }
      break;
    case ArrowNode::Product:
      return Inf{}(a[w], b[w]);
    case ArrowNode::Sum:  // f + g lands in two summands: never constant
      if (w == L::Antitone || w == L::Constant) return Ternary::Unknown;
      return Inf{}(a[w], b[w]);
    case ArrowNode::Pairing:
      if (w == L::Injective) return Sup{}(a[w], b[w]);
      if (w == L::Monotone || w == L::Antitone || w == L::Constant)
        return Inf{}(a[w], b[w]);
      return Ternary::Unknown;
    case ArrowNode::Copairing:
      if (w == L::Surjective) return Sup{}(a[w], b[w]);
      return Ternary::Unknown;
  }
  return Ternary::Unknown;
}
/** @brief Entailment, a closure operator on profiles: an involution is its
 *  own inverse, so a bijection.  Nothing is entailed about a constant arrow's
 *  variance here: it is monotone and antitone under a reflexive order and
 *  neither under a strict one, and a profile is read under an arbitrary
 *  order; the typed reader has the fact where the order is in reach
 *  (@c :total).  Nor the converse, monotone and antitone entailing constant,
 *  which holds on a connected domain only.  The engine applies the
 *  entailment to values; a typed arrow already has it through the iso hook
 *  (@c :involution). */
export constexpr ArrowLaws saturated(ArrowLaws p) {
  if (p[ArrowLaw::Involutive] == Ternary::True)
    p = p.with(ArrowLaw::Injective).with(ArrowLaw::Surjective);
  return p;
}
/** @brief The laws that do not depend on an order: a profile read under an
 *  order the former's variance facts are not about. */
export constexpr ArrowLaws without_variance(ArrowLaws p) {
  p.of[static_cast<std::size_t>(ArrowLaw::Monotone)] = Ternary::Unknown;
  p.of[static_cast<std::size_t>(ArrowLaw::Antitone)] = Ternary::Unknown;
  return p;
}
/** @brief The engine at one former and one law, as a function of the law. */
struct ArrowNodeAt {
  ArrowNode n;
  ArrowLaws a, b;
  constexpr Ternary operator()(ArrowLaw w) const { return infer(w, n, a, b); }
};
/** @brief The engine at a former, law by law, its legs and its answer
 *  saturated. */
export constexpr ArrowLaws arrow_node(ArrowNode n, const ArrowLaws& a,
                                      const ArrowLaws& b) {
  return saturated(
      ArrowLaws::tabulate(ArrowNodeAt{n, saturated(a), saturated(b)}));
}

/** @brief A type that names its domain: @c Dom<F> is formed.  The guard
 *  under which @c IsInvolution<F> may be asked at all.
 *  @tparam F the candidate arrow. */
export template <typename F>
concept HasDomain = requires { typename std::remove_cvref_t<F>::Domain; };

/** @brief The profile of a typed arrow, its variances under @c Op.  Read off
 *  the concepts (an iso, hence an involution, is already monic and epic).
 *  @tparam F the arrow.  @tparam Op the order. */
template <typename F, typename Op>
constexpr ArrowLaws declared_arrow_laws() {
  ArrowLaws p;
  if constexpr (IsMonicArrow<F>) p = p.with(ArrowLaw::Injective);
  if constexpr (IsEpicArrow<F>) p = p.with(ArrowLaw::Surjective);
  if constexpr (IsMonotone<F, Op>) p = p.with(ArrowLaw::Monotone);
  if constexpr (IsAntiMonotone<F, Op>) p = p.with(ArrowLaw::Antitone);
  if constexpr (IsConstantArrow<F>) p = p.with(ArrowLaw::Constant);
  if constexpr (HasDomain<F>)
    if constexpr (IsInvolution<F>) p = p.with(ArrowLaw::Involutive);
  return p;
}
export template <typename F, typename Op = std::less_equal<>>
inline constexpr ArrowLaws arrow_laws_v = declared_arrow_laws<F, Op>();

// The readers on composition, one engine for all four traits: g ∘ f is
// monic / epic / monotone / antitone by the engine on its legs' profiles.
template <IsArrow F, IsArrow G>
inline constexpr bool is_monic_arrow_v<Compose<F, G>> =
    arrow_node(ArrowNode::Compose, arrow_laws_v<F>,
               arrow_laws_v<G>)[ArrowLaw::Injective] == Ternary::True;
template <IsArrow F, IsArrow G>
inline constexpr bool is_epic_arrow_v<Compose<F, G>> =
    arrow_node(ArrowNode::Compose, arrow_laws_v<F>,
               arrow_laws_v<G>)[ArrowLaw::Surjective] == Ternary::True;
template <typename F, typename G, typename Op>
inline constexpr bool is_monotone_v<Compose<F, G>, Op> =
    arrow_node(ArrowNode::Compose, arrow_laws_v<F, Op>,
               arrow_laws_v<G, Op>)[ArrowLaw::Monotone] == Ternary::True;
template <typename F, typename G, typename Op>
inline constexpr bool is_antimonotone_v<Compose<F, G>, Op> =
    arrow_node(ArrowNode::Compose, arrow_laws_v<F, Op>,
               arrow_laws_v<G, Op>)[ArrowLaw::Antitone] == Ternary::True;
template <IsArrow F, IsArrow G>
inline constexpr bool is_constant_arrow_v<Compose<F, G>> =
    arrow_node(ArrowNode::Compose, arrow_laws_v<F>,
               arrow_laws_v<G>)[ArrowLaw::Constant] == Ternary::True;

namespace detail_arrow_laws_witness {
static_assert(IsMonicArrow<Compose<Identity<int>, Identity<int>>> &&
                  IsEpicArrow<Compose<Identity<int>, Identity<int>>>,
              "id ∘ id is monic and epic: the closure facts on its legs");
static_assert(
    arrow_node(ArrowNode::Compose, ArrowLaws{}.with(ArrowLaw::Antitone),
               ArrowLaws{}.with(ArrowLaw::Antitone))[ArrowLaw::Monotone] ==
        Ternary::True,
    "the sign table: antitone ∘ antitone is monotone");
static_assert(arrow_node(ArrowNode::Compose,
                         ArrowLaws{}.with(ArrowLaw::Injective),
                         ArrowLaws{})[ArrowLaw::Injective] == Ternary::Unknown,
              "closure needs both legs: nothing from one");
static_assert(arrow_node(ArrowNode::Pairing,
                         ArrowLaws{}.with(ArrowLaw::Injective),
                         ArrowLaws{})[ArrowLaw::Injective] == Ternary::True,
              "⟨f, g⟩ is injective as soon as one leg is");
static_assert(
    arrow_node(ArrowNode::Copairing, ArrowLaws{},
               ArrowLaws{}.with(ArrowLaw::Surjective))[ArrowLaw::Surjective] ==
        Ternary::True,
    "[f, g] is surjective as soon as one leg is: the dual");
static_assert(saturated(ArrowLaws{}.with(
                  ArrowLaw::Involutive))[ArrowLaw::Surjective] == Ternary::True,
              "entailment: an involution is a bijection");
static_assert(
    saturated(ArrowLaws{}.with(ArrowLaw::Constant))[ArrowLaw::Monotone] ==
            Ternary::Unknown &&
        saturated(ArrowLaws{}
                      .with(ArrowLaw::Monotone)
                      .with(ArrowLaw::Antitone))[ArrowLaw::Constant] ==
            Ternary::Unknown,
    "no entailment between constant and the variances at the value level: a "
    "profile's order is any, strict or discrete");
static_assert(arrow_node(ArrowNode::Compose,
                         ArrowLaws{}.with(ArrowLaw::Constant),
                         ArrowLaws{})[ArrowLaw::Constant] == Ternary::True,
              "g ∘ f is constant as soon as either leg is");
static_assert(
    arrow_node(ArrowNode::Sum, ArrowLaws{}.with(ArrowLaw::Antitone),
               ArrowLaws{}.with(ArrowLaw::Antitone))[ArrowLaw::Antitone] ==
            Ternary::Unknown &&
        arrow_node(ArrowNode::Copairing, ArrowLaws{}.with(ArrowLaw::Monotone),
                   ArrowLaws{}.with(ArrowLaw::Monotone))[ArrowLaw::Monotone] ==
            Ternary::Unknown,
    "a sum keeps inl < inr, so no antitone; a copairing compares "
    "across summands, so no variance at all");
}  // namespace detail_arrow_laws_witness

/** @brief The involutions of a codomain, pointwise on the arrows into it:
 *  @c ~f and @c -f are @c f then the reflection of the chain, respectively
 *  unary minus, @c (-f)(x) @c = @c -f(x) as for functions in analysis; on an
 *  identity the composite's normal form is the involution itself (the unit
 *  law, @c :f_algebra).  @c !f, for the arrows into a truth object, is in
 *  @c :topoi.  Unsigned only: @c -INT_MIN is not a function on @c int
 *  (@c :involution); and not @c bool, which C++ counts as unsigned, so a set's
 *  characteristic arrow keeps the complement of @c :sets.  @param f the arrow.
 */
export template <IsArrow F>
  requires std::unsigned_integral<Cod<F>> && (!std::same_as<Cod<F>, bool>)
constexpr auto operator~(const F& f) {
  return f >> NegationArrow<Chain<Cod<F>>>{};
}
export template <IsArrow F>
  requires std::unsigned_integral<Cod<F>> && (!std::same_as<Cod<F>, bool>)
constexpr auto operator-(const F& f) {
  return f >> endo<Cod<F>>(std::negate<Cod<F>>{});
}

static_assert(IsMonotone<Compose<Identity<int>, Identity<int>>>,
              "co∘co=co: identity composed with itself is monotone.");
static_assert(IsMonotone<Compose<NegationArrow<Boole>, NegationArrow<Boole>>>,
              "anti∘anti=co: double negation ¬∘¬ is order-PRESERVING (two "
              "flips cancel).");
static_assert(IsAntiMonotone<Compose<Identity<bool>, NegationArrow<Boole>>>,
              "co∘anti=anti: ¬ after id is order-reversing.");

// ---------------------------------------------------------------------------
// The product of posets is a poset (componentwise order lift).
//
// The order on @c std::pair<A,B> is the COMPONENTWISE product order
//   (a,c) ≤× (b,d)  :⟺  a ≤ b  ∧  c ≤ d,
// NOT the lexicographic @c std::less_equal<std::pair<...>>.  @c ProductLeq is
// the introduction rule ("from a≤b and c≤d infer (a,c)≤(b,d)"): it ANDs the two
// component comparisons and returns the classifier's @c Ω.  The posetal axioms
// then lift componentwise --- a product of reflexive / transitive /
// antisymmetric relations is again reflexive / transitive / antisymmetric ---
// so
// @c IsPosetal<std::pair<A,B>, ≤×> is INFERRED whenever both components are
// posetal, exactly as @c :numbers lifts species traits componentwise onto a
// composite carrier.  Downstream (@c :cartesian_bicategory) the comonoid's
// copy / merge legs are declared monotone against THIS order, not the lex one.
// ---------------------------------------------------------------------------

/** @brief Componentwise product order on @c std::pair @c ≤×: @c (a,c)≤(b,d)
 *         @c :⟺ @c a≤b @c ∧ @c c≤d.  The order-theoretic product of two posets,
 *         @b not the lexicographic @c std::less_equal on the pair.
 *  @tparam LeqA the order on the first component.
 *  @tparam LeqB the order on the second component. */
export template <typename LeqA, typename LeqB>
struct ProductLeq {
  /** @brief AND the two component comparisons.
   *  @param x the left pair @c (a,c).
   *  @param y the right pair @c (b,d).
   *  @return @c a≤b @c && @c c≤d, the componentwise product-order verdict. */
  template <typename A, typename B>
    requires std::predicate<LeqA, const A&, const A&> &&
             std::predicate<LeqB, const B&, const B&>
  constexpr bool operator()(const std::pair<A, B>& x,
                            const std::pair<A, B>& y) const {
    return LeqA{}(x.first, y.first) && LeqB{}(x.second, y.second);
  }
};

// The three posetal axioms lift componentwise onto the pair under @c ≤×.
template <typename A, typename B, typename LeqA, typename LeqB>
inline constexpr bool is_reflexive_v<std::pair<A, B>, ProductLeq<LeqA, LeqB>> =
    IsReflexive<A, LeqA> && IsReflexive<B, LeqB>;
template <typename A, typename B, typename LeqA, typename LeqB>
inline constexpr bool is_transitive_v<std::pair<A, B>, ProductLeq<LeqA, LeqB>> =
    IsTransitive<A, LeqA> && IsTransitive<B, LeqB>;
template <typename A, typename B, typename LeqA, typename LeqB>
inline constexpr bool
    is_antisymmetric_v<std::pair<A, B>, ProductLeq<LeqA, LeqB>> =
        IsAntisymmetric<A, LeqA> && IsAntisymmetric<B, LeqB>;

// The ORDINAL SUM X ⊕ Y: @c std::variant's own comparisons compare the index
// first, then within the summand, so all of @c X lies below all of @c Y.  The
// three posetal axioms lift from the summands law by law, as the product's
// lift componentwise, each spelling of @c ≤ on the sum from the SAME spelling
// on the summands (the transparent @c std::less_equal<> from the transparent,
// the typed from the typed: no certificate crosses a spelling), through the
// algebraic per-law concepts @c IsReflexive / @c IsTransitive /
// @c IsAntisymmetric, not the stdlib's syntactic ones.  Of two chains it is a
// chain (@c IsTotallyOrderedPosetal, below).  This is the carrier's order,
// not the coproduct of posets (the summands side by side, incomparable),
// under which a sum has no meet across its summands: which order the set
// grammar's @c < across carriers follows is open (#1039).
template <typename X, typename Y>
inline constexpr bool is_reflexive_v<std::variant<X, Y>, std::less_equal<>> =
    IsReflexive<X, std::less_equal<>> && IsReflexive<Y, std::less_equal<>>;
template <typename X, typename Y>
inline constexpr bool is_transitive_v<std::variant<X, Y>, std::less_equal<>> =
    IsTransitive<X, std::less_equal<>> && IsTransitive<Y, std::less_equal<>>;
template <typename X, typename Y>
inline constexpr bool
    is_antisymmetric_v<std::variant<X, Y>, std::less_equal<>> =
        IsAntisymmetric<X, std::less_equal<>> &&
        IsAntisymmetric<Y, std::less_equal<>>;
template <typename X, typename Y>
inline constexpr bool
    is_reflexive_v<std::variant<X, Y>, std::less_equal<std::variant<X, Y>>> =
        IsReflexive<X, std::less_equal<X>> &&
        IsReflexive<Y, std::less_equal<Y>>;
template <typename X, typename Y>
inline constexpr bool
    is_transitive_v<std::variant<X, Y>, std::less_equal<std::variant<X, Y>>> =
        IsTransitive<X, std::less_equal<X>> &&
        IsTransitive<Y, std::less_equal<Y>>;
template <typename X, typename Y>
inline constexpr bool is_antisymmetric_v<std::variant<X, Y>,
                                         std::less_equal<std::variant<X, Y>>> =
    IsAntisymmetric<X, std::less_equal<X>> &&
    IsAntisymmetric<Y, std::less_equal<Y>>;
template <typename X, typename Y>
inline constexpr bool is_connex_v<std::variant<X, Y>, std::less_equal<>> =
    IsConnex<X, std::less_equal<>> && IsConnex<Y, std::less_equal<>>;
template <typename X, typename Y>
inline constexpr bool
    is_connex_v<std::variant<X, Y>, std::less_equal<std::variant<X, Y>>> =
        IsConnex<X, std::less_equal<X>> && IsConnex<Y, std::less_equal<Y>>;
namespace detail_ordinal_sum {
struct Unordered {};  // no order at all: certifies no law
}  // namespace detail_ordinal_sum
static_assert(
    IsTotallyOrderedPosetal<std::variant<bool, int>, std::less_equal<>> &&
        !IsReflexive<std::variant<bool, detail_ordinal_sum::Unordered>,
                     std::less_equal<>>,
    "the ordinal sum of two certified chains is a chain; a summand without a "
    "certified order certifies none");

// Product-of-posets is a poset: the componentwise lift makes @c ≤× a certified
// order, so the pair carrier the comonoid copies into is a genuine poset.
static_assert(
    IsPosetal<std::pair<int, int>,
              ProductLeq<std::less_equal<int>, std::less_equal<int>>>,
    "ℤ×ℤ under the componentwise product order ≤× is a poset (product of "
    "posets is a poset).");
// ... but not a chain: connexity is the one order law the componentwise order
// does not inherit ((0,1) and (1,0) are incomparable), so it is never derived
// componentwise (#1043).  The lexicographic order on the same pairs is a
// chain; it is another order, not the product's.
static_assert(
    !IsTotalOrder<std::pair<int, int>,
                  ProductLeq<std::less_equal<int>, std::less_equal<int>>>,
    "ℤ×ℤ under ≤× is no total order: (0,1) and (1,0) are incomparable");

}  // namespace dedekind::category
