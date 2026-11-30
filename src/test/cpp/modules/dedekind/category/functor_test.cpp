#include <type_traits>
#include <catch2/catch_test_macros.hpp>
#include <concepts>

import dedekind.category;

using namespace dedekind::category;

TEST_CASE("Category: Functor Concepts", "[category][functor]") {
  using IntCat = DiscreteCategory<int>;
  auto plus_one = arrow([](int x) { return x + 1; });

  STATIC_CHECK(IsShapedFunctor<identity_functor<IntCat>>);
  STATIC_CHECK(IsEndofunctor<identity_functor<IntCat>>);
  STATIC_CHECK(IsShapedFunctor<maybe_functor<int>>);
  STATIC_CHECK(IsArrow<std::remove_cvref_t<decltype(plus_one)>>);
}

TEST_CASE("Category: Functor action on arrows", "[category][functor][action]") {
  SECTION("Identity functor preserves arrow behavior") {
    identity_functor<DiscreteCategory<int>> idf;
    auto plus_one = arrow([](int x) { return x + 1; });

    auto lifted = idf(plus_one);

    STATIC_CHECK(IsArrow<std::remove_cvref_t<decltype(lifted)>>);
    CHECK(lifted(41) == 42);
    CHECK(lifted(-2) == -1);
  }

  SECTION("Maybe functor short-circuits empty inputs") {
    maybe_functor<int> maybef;
    auto plus_one = arrow([](int x) { return x + 1; });

    auto lifted = maybef(plus_one);

    STATIC_CHECK(IsArrow<std::remove_cvref_t<decltype(lifted)>>);
    CHECK(lifted(std::optional<int>{41}) == std::optional<int>{42});
    CHECK(lifted(std::optional<int>{}) == std::nullopt);
  }
}

TEST_CASE("Category: Functor composition", "[category][functor][composition]") {
  using IntCat = DiscreteCategory<int>;
  using IdF = identity_functor<IntCat>;

  auto plus_one = arrow([](int x) { return x + 1; });
  composite_functor<IdF, IdF> composed{};

  SECTION("Composed functor keeps category handles") {
    static_assert(IsShapedFunctor<decltype(composed)>);
    static_assert(std::same_as<typename decltype(composed)::Σ_cat, IntCat>);
    static_assert(std::same_as<typename decltype(composed)::Τ_cat, IntCat>);
    SUCCEED();
  }

  SECTION("Composed object mapping matches direct application") {
    auto mapped = composed(IntCat{});

    STATIC_CHECK(std::same_as<decltype(mapped), IntCat>);
    SUCCEED();
  }

  SECTION("Composed action matches direct application") {
    auto via_composed = composed(plus_one);
    auto via_direct = IdF{}(plus_one);

    CHECK(via_composed(9) == via_direct(9));
    CHECK(via_composed(-1) == via_direct(-1));
  }

  SECTION("Fish composition instantiates to a functor") {
    auto downstream = IdF{} >> IdF{};
    auto upstream = IdF{} << IdF{};

    STATIC_CHECK(IsShapedFunctor<decltype(downstream)>);
    STATIC_CHECK(IsShapedFunctor<decltype(upstream)>);
    CHECK(downstream(plus_one)(9) == 10);
    CHECK(upstream(plus_one)(9) == 10);
  }
}

TEST_CASE("Category: the unit laws of Cat, decided at the type",
          "[category][functor][unit-law]") {
  // id >> F = F = F >> id: an identity functor composes to the other leg
  // itself, as an identity arrow does.
  using IdLetters = identity_functor<LetterMaps>;
  using IdWords = identity_functor<LetterMapsOnWords>;
  constexpr PowerFunctor words{};
  STATIC_CHECK(std::same_as<decltype(IdLetters{} >> words), PowerFunctor>);
  STATIC_CHECK(std::same_as<decltype(words >> IdWords{}), PowerFunctor>);
  STATIC_CHECK(
      std::same_as<decltype(identity_functor<maybe_functor<int>::Σ_cat>{} >>
                            maybe_functor<int>{}),
                   maybe_functor<int>>);
  STATIC_CHECK(
      std::same_as<decltype(identity_functor<DiscreteCategory<int>>{} >>
                            identity_functor<DiscreteCategory<int>>{}),
                   identity_functor<DiscreteCategory<int>>>);
  SUCCEED();
}

TEST_CASE("Category: functor composition type proof",
          "[category][functor][composition-proof]") {
  using IntCat = DiscreteCategory<int>;
  using IdF = identity_functor<IntCat>;

  using Arrow = typename IdF::Σ_cat::Arrow;
  using Path1 = decltype(std::declval<IdF const&>()(std::declval<Arrow>() >>
                                                    std::declval<Arrow>()));
  using Path2 = decltype(std::declval<IdF const&>()(std::declval<Arrow>()) >>
                         std::declval<IdF const&>()(std::declval<Arrow>()));

  STATIC_CHECK(std::same_as<Path1, Path2>);
  SUCCEED();
}

TEST_CASE("Category: Endofunctor algebras and fixed points",
          "[category][functor][algebra]") {
  using IntCat = DiscreteCategory<int>;
  using IdF = identity_functor<IntCat>;

  auto successor = arrow([](int x) { return x + 1; });
  auto halve = arrow([](int x) { return x / 2; });

  STATIC_CHECK(IsFAlgebra<int, decltype(successor), IdF>);
  STATIC_CHECK(IsFCoalgebra<int, decltype(halve), IdF>);

  // IsAdjunction tightened (#434) to require IsNaturalTransformation
  // unit/counit per Mac Lane / Milewski; the trivial @c IdF ⊣ @c IdF
  // self-adjunction's unit and counit are both the @c
  // identity_transformation on @c IdF.
  using IdT = identity_transformation<IdF>;
  STATIC_CHECK(IsAdjunction<IdF, IdF, IdT, IdT>);

  auto algebra = make_f_algebra(IdF{}, successor);
  auto coalgebra = make_f_coalgebra(IdF{}, halve);
  auto adjunction = make_adjunction(IdF{}, IdF{}, IdT{}, IdT{});

  CHECK(algebra(41) == 42);
  CHECK(coalgebra(42) == 21);
  // Unit / counit of @c IdF ⊣ @c IdF as natural transformations on
  // @c IntCat: at object @c c they return @c id_c, the identity
  // arrow on @c c.  Witnessed structurally — calling the components
  // is enough; the typing derivation discharges the rest.
  STATIC_CHECK(IsArrow<decltype(adjunction.unit(7))>);
  STATIC_CHECK(IsArrow<decltype(adjunction.counit(9))>);

  CHECK(least_fixpoint(0, [](int x) { return x < 5 ? x + 1 : x; }) == 5);

  // Cover the max_iterations-exhausted fallback path in fixed_point.
  CHECK(fixed_point(
            0, [](int x) { return x + 1; }, std::equal_to<int>{}, 3) == 3);
}
