/** @file dedekind/category/involutive_endofunctor_test.cpp
 *
 * Unit coverage for @c :category::lattice::IsInvolutiveEndofunctor
 * (#698 Slice 5).
 *
 * An involutive endofunctor on @c T is a callable @c F @c : @c T @c → @c T
 * with @c F² @c ≅ @c Id.  Canonical witnesses:
 *
 *   - @c std::logical_not<bool> on @c bool ( @c !!x @c = @c x ).
 *   - @c std::bit_not<T> on integral @c T ( @c ~~x @c = @c x ).
 *   - @c std::bit_not<std::byte> on a byte, checked at every value.
 *
 * Used by @c IsBooleanLatticeCategory (#698 Slice 7) with @c F the
 * lattice complement.
 *
 * The certificates live in @c :involution; @c :lattice names the concept.
 */

#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <concepts>
#include <cstddef>
#include <functional>
#include <limits>
#include <ranges>

import dedekind.category;

using namespace dedekind::category;

TEST_CASE("category:lattice — std::logical_not<bool> is the Boolean involution",
          "[category][lattice][involution][bool]") {
  /** @brief The element-level complement on @c bool: @c !!x @c = @c x
   *         for all @c x @c ∈ @c {false, @c true}.  This is the
   *         canonical 2-element Boolean involution. */
  STATIC_CHECK(IsInvolutiveEndofunctor<std::logical_not<bool>, bool>);
  STATIC_CHECK(is_involutive_v<std::logical_not<bool>, bool>);

  /** @brief Runtime witnesses — @c !!x @c = @c x for both values. */
  constexpr std::logical_not<bool> not_op{};
  STATIC_CHECK(not_op(not_op(false)) == false);
  STATIC_CHECK(not_op(not_op(true)) == true);
}

TEST_CASE("category:lattice — std::bit_not is involutive on integral carriers",
          "[category][lattice][involution][bitwise]") {
  /** @brief Bitwise complement: @c ~~x @c = @c x for all integral
   *         @c T.  This is the involution on the bitwise Boolean
   *         algebra on @c size_t / @c int / @c unsigned. */
  STATIC_CHECK(IsInvolutiveEndofunctor<std::bit_not<int>, int>);
  STATIC_CHECK(IsInvolutiveEndofunctor<std::bit_not<unsigned>, unsigned>);
  STATIC_CHECK(IsInvolutiveEndofunctor<std::bit_not<std::size_t>, std::size_t>);

  /** @brief Runtime witnesses. */
  constexpr std::bit_not<int> bit_not_int{};
  STATIC_CHECK(bit_not_int(bit_not_int(42)) == 42);
  STATIC_CHECK(bit_not_int(bit_not_int(-1)) == -1);
  STATIC_CHECK(bit_not_int(bit_not_int(0)) == 0);
}

namespace {
/** @brief @c ~~b @c == @c b at the byte of value @c i, folded over a count:
 *  the step of the exhaustive witness below. */
struct FlipsBack {
  constexpr bool operator()(bool ok, std::size_t i) const {
    const std::byte b = static_cast<std::byte>(i);
    return ok && std::bit_not<std::byte>{}(std::bit_not<std::byte>{}(b)) == b;
  }
};
}  // namespace

TEST_CASE("category:lattice — std::bit_not is involutive on a byte",
          "[category][lattice][involution][bitwise][byte]") {
  /** @brief @c std::byte is no integral type, so it has a certificate of its
   *         own.  Its @c ~ gives a byte, where @c ~ on @c unsigned @c char
   *         promotes to @c int. */
  STATIC_CHECK(IsInvolutiveEndofunctor<std::bit_not<std::byte>, std::byte>);
  STATIC_CHECK(is_involutive_v<std::bit_not<std::byte>, std::byte>);

  /** @brief The evidence, at every value of a byte, however wide. */
  constexpr std::size_t values = std::size_t{1}
                                 << std::numeric_limits<unsigned char>::digits;
  STATIC_CHECK(
      std::ranges::fold_left(std::views::iota(0uz, values), true, FlipsBack{}));
}

TEST_CASE(
    "category:lattice — opt-in registration is required (no default true)",
    "[category][lattice][involution][negative][opt-in]") {
  /** @brief Sanity: the @c is_involutive trait is @b opt-in.  Absence
   *         of an explicit specialisation means @c is_involutive_v is
   *         @c false_type by default, and @c IsInvolutiveEndofunctor
   *         fails closed.
   *
   *  @note @c std::negate<unsigned> @b is involutive (unsigned arithmetic
   *  is modulo, so @c -(-x) @c == @c x) and is registered as such in
   *  @c :involution.  @c std::negate<int> is NOT registered, on purpose:
   *  @c -INT_MIN is undefined behaviour, so it is an involution on all
   *  values but one, and that one makes it not a function on @c int.  It
   *  is the witness here that the trait fails closed. */
  STATIC_CHECK(IsInvolutiveEndofunctor<std::negate<unsigned>, unsigned>);
  STATIC_CHECK_FALSE(IsInvolutiveEndofunctor<std::negate<int>, int>);
  STATIC_CHECK_FALSE(is_involutive_v<std::negate<int>, int>);
}
