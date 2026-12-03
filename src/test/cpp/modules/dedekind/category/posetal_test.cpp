/** @file test/cpp/modules/dedekind/category/posetal_test.cpp */
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <compare>
#include <cstddef>     // std::byte
#include <functional>  // std::less_equal (default order relation for the
                       // IsMonotone family below)

import dedekind.category;

using namespace dedekind::category;

TEST_CASE("Posetal: textbook default relation", "[category][posetal][order]") {
  SECTION("Default witness is <= over classical Omega") {
    STATIC_CHECK(IsPosetal<int>);
  }

  SECTION("Path composition follows transitivity") {
    CHECK(check_path<int, std::less_equal<int>>(1, 2, 3));
    CHECK_FALSE(check_path<int, std::less_equal<int>>(3, 2, 1));
  }

  SECTION("Semilattice and lattice laws for min/max are validated in tests") {
    const int a = 7;
    const int b = 3;
    const int c = 9;

    const auto meet = Inf{};
    const auto join = Sup{};

    CHECK(meet(a, b) == meet(b, a));
    CHECK(join(a, b) == join(b, a));

    CHECK(meet(meet(a, b), c) == meet(a, meet(b, c)));
    CHECK(join(join(a, b), c) == join(a, join(b, c)));

    CHECK(meet(a, a) == a);
    CHECK(join(a, a) == a);

    CHECK(join(a, meet(a, b)) == a);
    CHECK(meet(a, join(a, b)) == a);

    CHECK(join(a, meet(b, c)) == meet(join(a, b), join(a, c)));
    CHECK(meet(a, join(b, c)) == join(meet(a, b), meet(a, c)));
  }

  SECTION(
      "Certified semilattice and lattice concepts verify commutativity and "
      "associativity") {
    STATIC_CHECK(IsCertifiedOrderMeetSemilattice<int, Inf>);
    STATIC_CHECK(IsCertifiedOrderJoinSemilattice<int, Sup>);
    STATIC_CHECK(IsCertifiedOrderLatticeOperations<int, Sup, Inf>);

    const int x = 5;
    const int y = 12;
    const int z = 3;

    const auto meet = Inf{};
    const auto join = Sup{};

    STATIC_CHECK(IsCertifiedOrderMeetSemilattice<int, decltype(meet)>);
    STATIC_CHECK(IsCertifiedOrderJoinSemilattice<int, decltype(join)>);
    STATIC_CHECK(IsOrderLatticeOperations<int, decltype(join), decltype(meet)>);

    // Verify certified properties are correct for int
    CHECK(meet(x, y) == std::min(x, y));
    CHECK(join(x, y) == std::max(x, y));

    CHECK(meet(x, meet(y, z)) == meet(meet(x, y), z));
    CHECK(join(x, join(y, z)) == join(join(x, y), z));

    CHECK(join(x, meet(x, y)) == x);
    CHECK(meet(x, join(x, y)) == x);

    CHECK(join(x, meet(y, z)) == meet(join(x, y), join(x, z)));
    CHECK(meet(x, join(y, z)) == join(meet(x, y), meet(x, z)));
  }
}

// ===========================================================================
// Order-aware morphism vocabulary (#664 acceptance criteria).
//
// Confirms the new concepts behave as advertised:
//   * default trait state is @c false (Honest stance: no claim is the safe
//     claim);
//   * @c Identity registers monotone (and therefore order-iso, since it is
//     also bijective via @c :morphism);
//   * the synonym pair @c IsBijective / @c IsBijectiveArrow agrees with
//     the new order-iso concepts on the Identity arrow.
// Per-arrow witnesses on the @c embed_* family are exercised in their
// home partitions' static_asserts (e.g.\ @c morphologies/uint.cppm and
// @c sint.cppm; @c sets/cardinality.cppm) so the test surface here stays
// upstream-of-numbers and the @c :category test layer doesn't reach
// across the module DAG.
// ===========================================================================

TEST_CASE("Posetal: order-aware morphism vocabulary defaults (#664)",
          "[category][posetal][morphism][monotone][negative]") {
  SECTION("is_monotone_v / is_antimonotone_v default to false") {
    STATIC_CHECK(!is_monotone_v<int, std::less_equal<>>);
    STATIC_CHECK(!is_antimonotone_v<int, std::less_equal<>>);
  }

  SECTION("IsMonotone / IsAntiMonotone gate on IsArrow + the trait") {
    // Non-arrow types refuse the concept even if the trait were set —
    // the @c IsArrow gate is structural.
    STATIC_CHECK(!IsMonotone<int>);
    STATIC_CHECK(!IsAntiMonotone<int>);
  }
}

TEST_CASE("Posetal: Identity is the canonical monotone witness (#664)",
          "[category][posetal][morphism][monotone][identity]") {
  SECTION("Identity is monotone under the default <= relation") {
    STATIC_CHECK(IsMonotone<Identity<int>>);
    STATIC_CHECK(IsMonotone<Identity<int>, std::less_equal<>>);
  }

  SECTION("Identity is bijective via :morphism") {
    // Sanity: the existing @c IsBijective registration on Identity is
    // load-bearing for the IsOrderIsomorphism composition below.
    STATIC_CHECK(IsBijectiveArrow<Identity<int>>);
    STATIC_CHECK(IsBijective<Identity<int>>);
  }

  SECTION("Identity is therefore an order-isomorphism (composed concept)") {
    // The composition IsBijectiveArrow && IsMonotone fires for free once
    // both ingredients hold — no separate is_order_iso_v opt-in needed.
    STATIC_CHECK(IsOrderIsomorphism<Identity<int>>);
  }

  SECTION("Identity is NOT anti-monotone (it preserves order, not reverses)") {
    STATIC_CHECK(!IsAntiMonotone<Identity<int>>);
    STATIC_CHECK(!IsOrderAntiIsomorphism<Identity<int>>);
  }
}

TEST_CASE("Posetal: negation is the canonical antitone witness (#908)",
          "[category][posetal][morphism][antitone][negation]") {
  SECTION("NegationArrow is anti-monotone (order-reversing) and IsVariant") {
    STATIC_CHECK(IsAntiMonotone<NegationArrow<Boole>>);
    STATIC_CHECK(IsAntiMonotone<NegationArrow<Kleene>>);
    STATIC_CHECK(IsVariant<NegationArrow<Boole>>);
    STATIC_CHECK(IsVariant<NegationArrow<Kleene>>);
  }

  SECTION("NegationArrow is NOT monotone (it reverses order, not preserves)") {
    STATIC_CHECK(!IsMonotone<NegationArrow<Boole>>);
    STATIC_CHECK(!IsMonotone<NegationArrow<Kleene>>);
  }

  SECTION("Boole: ¬ reverses the two-point chain false <= true") {
    constexpr NegationArrow<Boole> neg{};
    STATIC_CHECK(neg(true) == false);
    STATIC_CHECK(neg(false) == true);
    // Order-reversal: false <= true, so ¬true <= ¬false (false <= true).
    STATIC_CHECK(neg(true) <= neg(false));
  }

  SECTION("Kleene: ¬ reflects the K₃ chain False < Unknown < True") {
    constexpr NegationArrow<Kleene> neg{};
    STATIC_CHECK(neg(Ternary::True) == Ternary::False);
    STATIC_CHECK(neg(Ternary::False) == Ternary::True);
    STATIC_CHECK(neg(Ternary::Unknown) == Ternary::Unknown);  // fixed point
    // Order-reversal across the chain: False < True, so ¬True <= ¬False.
    STATIC_CHECK(neg(Ternary::True) <= neg(Ternary::False));
  }
}

// ---------------------------------------------------------------------------
// The laws on a chain (the walk): a class carrier, no enum, nothing
// registered about its relations.  Each law is certified at compile time
// within the budget (the static_asserts), and the same deciders run at run
// time, where no budget applies.

namespace dedekind::category {
namespace posetal_witness {
/** @brief A discrete bounded chain of @c N values: the covering step both
 *  ways, saturating at 0 and at N - 1, its ends (nothing registered). */
template <int N>
struct Dial {
  int v;
  friend constexpr auto operator<=>(const Dial&, const Dial&) = default;
  friend constexpr Dial successor(Dial d) {
    return {d.v < N - 1 ? d.v + 1 : d.v};
  }
  friend constexpr Dial predecessor(Dial d) { return {d.v > 0 ? d.v - 1 : 0}; }
};
/** @brief A relation the compiler cannot evaluate: its call is not
 *  constexpr. */
struct RuntimeLe {
  template <int N>
  bool operator()(const Dial<N>& a, const Dial<N>& b) const {
    return a <= b;
  }
};
}  // namespace posetal_witness
// A chain whose == is also certified equality: the chain law and the
// equality rule would both answer; the equality rule yields (:equivalence),
// so there is one answer and no ambiguity.
template <>
struct is_equality<posetal_witness::Dial<3>,
                   std::equal_to<posetal_witness::Dial<3>>> : std::true_type {};
}  // namespace dedekind::category

namespace {
using dedekind::category::posetal_witness::Dial;
using dedekind::category::posetal_witness::RuntimeLe;
using D4 = Dial<4>;
using D16 = Dial<16>;
using D100 = Dial<100>;
using D5000 = Dial<5000>;

template <typename T, typename Rel>
constexpr bool chain_order = IsReflexive<T, Rel> && IsTransitive<T, Rel> &&
                             IsAntisymmetric<T, Rel> && IsConnex<T, Rel>;
}  // namespace

TEST_CASE("Posetal: the laws on a chain, decided by the walk",
          "[category][posetal][chain]") {
  SECTION("certified at compile time, within the budget") {
    STATIC_CHECK(chain_order<D4, std::less_equal<D4>>);
    STATIC_CHECK(chain_order<D4, std::greater_equal<D4>>);
    STATIC_CHECK(IsTransitive<D4, std::less<D4>>);
    STATIC_CHECK(IsAntisymmetric<D4, std::less<D4>>);
    STATIC_CHECK(!IsReflexive<D4, std::less<D4>>);
    STATIC_CHECK(!IsConnex<D4, std::less<D4>>);
    // The evaluation budget, 2⁸: on 16 values the laws of two variables
    // cost 256 evaluations, decided; transitivity costs 4096, past the
    // budget: uncertified, not refuted.
    STATIC_CHECK(IsAntisymmetric<D16, std::less_equal<D16>>);
    STATIC_CHECK(IsConnex<D16, std::less_equal<D16>>);
    STATIC_CHECK(!IsTransitive<D16, std::less_equal<D16>>);
    // On 100 values reflexivity is decided (100), the laws of two variables
    // are not (10⁴).
    STATIC_CHECK(IsReflexive<D100, std::less_equal<D100>>);
    STATIC_CHECK(!IsAntisymmetric<D100, std::less_equal<D100>>);
    // 256 values, the most either budget admits: reflexivity decided; 257
    // values: no certificate at all.
    STATIC_CHECK(IsReflexive<Dial<256>, std::less_equal<Dial<256>>>);
    STATIC_CHECK(!IsReflexive<Dial<257>, std::less_equal<Dial<257>>>);
    // A type with a saturating step and no registration is walked too:
    // std::byte, 256 values, reflexivity decided at the budget.
    STATIC_CHECK(IsReflexive<std::byte, std::less_equal<std::byte>>);
    STATIC_CHECK(!IsAntisymmetric<std::byte, std::less_equal<std::byte>>);
    // Far longer than the walk budget: nothing either.
    STATIC_CHECK(!IsReflexive<D5000, std::less_equal<D5000>>);
    // A relation that is no constant expression is not decided: uncertified,
    // and no compile error.
    STATIC_CHECK(!IsReflexive<D4, RuntimeLe>);
    STATIC_CHECK(!IsTransitive<D4, RuntimeLe>);
    // == on a chain that is also equality: reflexive, once.
    STATIC_CHECK(IsReflexive<Dial<3>, std::equal_to<Dial<3>>>);
    STATIC_CHECK(IsEquivalence<Dial<3>, std::equal_to<Dial<3>>>);
  }

  SECTION("the same deciders at run time, on the same chain") {
    const D4 lo{0};
    const D4 hi{3};
    CHECK(reflexive_on(std::less_equal<D4>{}, lo, hi));
    CHECK(antisymmetric_on(std::less_equal<D4>{}, lo, hi));
    CHECK(connex_on(std::less_equal<D4>{}, lo, hi));
    CHECK(transitive_on(std::less_equal<D4>{}, lo, hi));
    CHECK_FALSE(reflexive_on(std::less<D4>{}, lo, hi));
    CHECK_FALSE(connex_on(std::less<D4>{}, lo, hi));
    CHECK(transitive_on(std::less<D4>{}, lo, hi));
    CHECK(reflexive_on(RuntimeLe{}, lo, hi));
  }

  SECTION("at run time no budget applies: what was uncertified holds") {
    CHECK(transitive_on(std::less_equal<D16>{}, D16{0}, D16{15}));
    CHECK(antisymmetric_on(std::less_equal<D100>{}, D100{0}, D100{99}));
    CHECK(reflexive_on(std::less_equal<D5000>{}, D5000{0}, D5000{4999}));
  }

  SECTION("K₃, the library's chain, at run time") {
    using dedekind::category::Ternary;
    CHECK(transitive_on(std::less_equal<Ternary>{}, Ternary::False,
                        Ternary::True));
    CHECK(antisymmetric_on(std::greater_equal<Ternary>{}, Ternary::False,
                           Ternary::True));
    CHECK_FALSE(reflexive_on(std::not_equal_to<Ternary>{}, Ternary::False,
                             Ternary::True));
  }
}
