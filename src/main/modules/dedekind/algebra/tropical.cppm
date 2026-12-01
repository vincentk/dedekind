/**
 * @file dedekind/algebra/tropical.cppm
 * @partition :tropical
 * @brief The tropical semiring @c Tropical<T> = T ∪ {∞}, a dioid.
 *
 * @copyright 2026 The Dedekind Authors
 * Licensed under the Apache License, Version 2.0.
 *
 * @section tropical__Overview
 * @c Tropical<T, Ext> layers over a totally-ordered monoid @c T: the
 * multiplication @c ⊗ is @c T's own @c + (exposed as @c operator+), and the
 * addition @c ⊕ is the order-extremum @c Ext, @c Sup (max) or @c Inf (min),
 * named by its type as the Jlt paper's Listing 1 names an operation
 * (@c op_of<All> = @c logical_and), with the sentinel @c ∞ as its identity
 * (@c −∞ for max, @c +∞ for min).  It
 * is an idempotent semiring --- a @b dioid --- since @c ⊕ is a semilattice.
 * @c MaxPlus / @c MinPlus alias the two directions; @c MaxPlus (longest path)
 * is the critical-path carrier.
 *
 * The multiplication is the naturals' addition (Maslov dequantization:
 * @c ×↦+, @c +↦max, @c 1↦0, @c 0↦−∞); @c ℕ and @c Tropical branch on the
 * idempotence of @c ⊕.
 */
module;

#include <concepts>
#include <functional>
#include <limits>

export module dedekind.algebra:tropical;

import dedekind.category; // trait registry + IsSemiring, is_idempotent_v
import :universal;  // semiring_ops: the seam the tropical carrier specialises

namespace dedekind::algebra {

export struct TropicalPlus;  // ⊕ (defined below; only its identity is used
                             // here)

/**
 * @concept IsTropicalCarrier
 * @brief What a tropical semiring asks of its carrier @c T and its extremum
 *        @c Ext: a semiregular @c T with an addition, whose order is a
 *        certified total order (@c SupInfLattice: reflexive, transitive,
 *        antisymmetric and connex, not read off the syntax), and @c Ext the
 *        extremum of the order, @c Sup or @c Inf, called at two values of
 *        @c T.  @tparam T the carrier.  @tparam Ext the extremum.
 */
export template <typename T, typename Ext>
concept IsTropicalCarrier =
    dedekind::category::SupInfLattice<T> && std::semiregular<T> &&
    (std::same_as<Ext, dedekind::category::Sup> ||
     std::same_as<Ext, dedekind::category::Inf>) &&
    requires(const T& a, const T& b) {
      { a + b } -> std::same_as<T>;
      { Ext{}(a, b) } -> std::same_as<T>;
    };

/**
 * @brief Tropical carrier @c T ∪ {∞}.  @c finite==false is the @c ⊕-identity
 *        sentinel (@c −∞ for @c Sup, @c +∞ for @c Inf), absorbing under @c ⊗.
 *        @c operator+ is @c ⊗ (honest addition); @c ⊕ is @ref TropicalPlus.
 * @tparam T a carrier with an addition and a certified total order.  @tparam
 * Ext the extremum of its order that @c ⊕ takes, @c Sup or @c Inf.
 */
export template <typename T, typename Ext = dedekind::category::Sup>
  requires IsTropicalCarrier<T, Ext>
struct Tropical {
  bool finite = false;
  T val = T{};

  /** @brief All @c ∞ representations are equal: @c val is dead when
   *  @c !finite, so a non-canonical @c {false, k} still compares equal to the
   *  @c {false, T{}} sentinel (preserving the additive-identity law). */
  friend constexpr bool operator==(const Tropical& a, const Tropical& b) {
    if (a.finite != b.finite) return false;
    return !a.finite || a.val == b.val;  // both ∞, or both finite w/ equal val
  }

  /** @brief @c ⊗ = @c + (the naturals' addition), @b saturating so it stays
   *  monotone over @c ⊕ and hence @b distributive; @c ∞ absorbs.  For unsigned
   *  @c T the finite sum clamps at @c max on overflow --- the bounded max-plus
   *  dioid --- which is what makes the @c IsSemiring distributivity certificate
   *  honest rather than false at the wraparound boundary. */
  friend constexpr Tropical operator+(const Tropical& a, const Tropical& b) {
    if (!a.finite || !b.finite) return Tropical{false, T{}};
    if constexpr (std::unsigned_integral<T>) {
      const T s = a.val + b.val;
      return Tropical{true, s < a.val ? std::numeric_limits<T>::max() : s};
    } else {
      return Tropical{true, a.val + b.val};
    }
  }

  static constexpr Tropical of(T v) { return Tropical{true, v}; }
};

/** @brief @c ⊕: the tropical addition, the order-extremum @c Ext (a
 *  semilattice join for @c Sup, meet for @c Inf).  Named, not an operator, so
 *  @c a+b never silently means @c max. */
export struct TropicalPlus {
  template <typename T, typename Ext>
    requires IsTropicalCarrier<T, Ext>
  constexpr Tropical<T, Ext> operator()(const Tropical<T, Ext>& a,
                                        const Tropical<T, Ext>& b) const {
    if (!a.finite) return b;
    if (!b.finite) return a;
    return Tropical<T, Ext>{true, Ext{}(a.val, b.val)};
  }
};

export template <typename T>
using MaxPlus = Tropical<T, dedekind::category::Sup>;
export template <typename T>
using MinPlus = Tropical<T, dedekind::category::Inf>;

}  // namespace dedekind::algebra

// --- Register the tropical algebra with the :species trait registry. ---
namespace dedekind::category {

/** @brief @c ⊕-identity is the @c ∞ sentinel. */
template <typename T, typename Ext>
struct unit_trait<dedekind::algebra::Tropical<T, Ext>,
                  dedekind::algebra::TropicalPlus, void> {
  static constexpr dedekind::algebra::Tropical<T, Ext> value{false, T{}};
};
/** @brief @c ⊗-identity is @c 0. */
template <typename T, typename Ext>
struct unit_trait<dedekind::algebra::Tropical<T, Ext>,
                  std::plus<dedekind::algebra::Tropical<T, Ext>>, void> {
  static constexpr dedekind::algebra::Tropical<T, Ext> value{true, T{}};
};
/** @brief @c ⊗ (= T's @c + with the @c ∞ sentinel absorbing) is total exactly
 *  when T's own @c + is total: the @c ∞ boundary saturates, and the finite part
 *  inherits T's totality.  Gated on @c IsMagma<T> so the certificate is @b
 *  honest --- @c true for a periodic carrier such as @c unsigned (defined
 *  wraparound, no UB), @c false for @c long long (signed overflow is not a
 *  magma; cf. the @c !IsMagma<int,+> rejection in @c category/total.cppm). */
template <typename T, typename Ext>
struct is_saturating<dedekind::algebra::Tropical<T, Ext>,
                     std::plus<dedekind::algebra::Tropical<T, Ext>>>
    : std::bool_constant<dedekind::category::IsMagma<T, std::plus<T>>> {};
/** @brief @c ⊕, the extremum of a certified chain (@c IsTropicalCarrier):
 *  associative, commutative and idempotent, a semilattice, by the order
 *  alone. */
template <typename T, typename Ext>
struct is_associative<dedekind::algebra::Tropical<T, Ext>,
                      dedekind::algebra::TropicalPlus> : std::true_type {};
template <typename T, typename Ext>
struct is_commutative<dedekind::algebra::Tropical<T, Ext>,
                      dedekind::algebra::TropicalPlus> : std::true_type {};
template <typename T, typename Ext>
struct is_idempotent<dedekind::algebra::Tropical<T, Ext>,
                     dedekind::algebra::TropicalPlus> : std::true_type {};
/** @brief @c ⊗, @c T's @c + with @c ∞ absorbing: associative and commutative
 *  where @c T's @c + is, or for an unsigned word, whose @c + this carrier
 *  saturates itself on a bounded chain.  Not from the order: a monotone,
 *  commutative @c + need not associate. */
template <typename T, typename Ext>
struct is_associative<dedekind::algebra::Tropical<T, Ext>,
                      std::plus<dedekind::algebra::Tropical<T, Ext>>>
    : std::bool_constant<std::unsigned_integral<T> ||
                         is_associative_v<T, std::plus<T>>> {};
template <typename T, typename Ext>
struct is_commutative<dedekind::algebra::Tropical<T, Ext>,
                      std::plus<dedekind::algebra::Tropical<T, Ext>>>
    : std::bool_constant<std::unsigned_integral<T> ||
                         is_commutative_v<T, std::plus<T>>> {};
/** @brief @c ⊗ distributes over @c ⊕ exactly where @c ⊗ is monotone over the
 *  order, since an extremum commutes with a monotone map: an unsigned word,
 *  whose @c ⊗ this carrier saturates itself, or a carrier whose @c + is
 *  certified monotone, every section @c Section<T, +> an order-preserving
 *  arrow (@c IsMonotone): a law of @c +, the operation @c ⊗ is, not of the
 *  carrier alone.  Not for every @c T: a signed
 *  word's overflow is undefined, and a saturation that is not monotone in
 *  the order breaks it at the bound. */
template <typename T, typename Ext>
inline constexpr bool
    is_distributive_v<dedekind::algebra::Tropical<T, Ext>,
                      std::plus<dedekind::algebra::Tropical<T, Ext>>,
                      dedekind::algebra::TropicalPlus> =
        std::unsigned_integral<T> || IsMonotone<Section<T, std::plus<T>>>;

}  // namespace dedekind::category

namespace dedekind::algebra {

/**
 * @concept IsTropical
 * @brief A dioid: an @c IsSemiring whose additive monoid @c Add is idempotent
 *        (a semilattice).  This is the algebraic gate for the tropical
 *        carriers, refining @c IsSemiring exactly by @c ⊕-idempotence.
 */
export template <typename S, typename Add, typename Mult>
concept IsTropical = dedekind::category::IsSemiring<S, Add, Mult> &&
                     dedekind::category::idempotent<S>(Add{});

/** @brief The tropical semiring's operations, @c (⊕ = TropicalPlus, ⊗ = +):
 *  its own, not the ring's, registered on @c :universal's @c semiring_ops. */
template <typename T, typename Ext>
struct semiring_ops<Tropical<T, Ext>> {
  using add = TropicalPlus;
  using mult = std::plus<Tropical<T, Ext>>;
};

// Cross-partition invariant: the tropical carrier is a certified dioid over an
// honestly-total (periodic) carrier.  Unsigned states the non-negative domain;
// signed long long is correctly NOT certifiable (overflow is not a magma).
static_assert(IsTropical<MaxPlus<unsigned long long>, TropicalPlus,
                         std::plus<MaxPlus<unsigned long long>>>);

// Distributivity holds even at the overflow boundary, because the saturating
// ⊗ is monotone over ⊕ (the Copilot #768 counterexample x=1, y=max, z=0, which
// wrapping would break, now satisfies a ⊗ (b ⊕ c) == (a ⊗ b) ⊕ (a ⊗ c)).
static_assert([] {
  using S = MaxPlus<unsigned long long>;
  constexpr std::plus<S> mul{};
  constexpr TropicalPlus add{};
  const S x = S::of(1), z = S::of(0);
  const S y{true, std::numeric_limits<unsigned long long>::max()};
  return mul(x, add(y, z)) == add(mul(x, y), mul(x, z));
}());

}  // namespace dedekind::algebra
