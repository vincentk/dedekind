// One operation, ~ on a count, followed through the four small
// listings of the Jlt paper's Section 2 and the program of its Table 1
// (#1110).  Every printed line is here, with the std:: qualifiers the paper
// drops; what a listing omits is marked "not printed".  The paper's table
// of levels is generated from this file, and jlt_listings_test.cpp includes
// it, sets it beside the library and calls it at run time.
//
// What it shows:
//   - one operation, two signatures: flip given a reference it may write to
//     has no value to be replaced by and no image; flip given a value (a
//     const reference, which is sugar for one) has both;
//   - a signature that lies: flip opened to every T, whose ~ undoes itself
//     on size_t and does not even negate on bool, where ~ promotes to int and
//     the result converts back to true; and beside it endo, which names
//     what its body uses: an arrow f on T, passed as an argument;
//   - a trait: the declared inverse of an arrow, inverse_of<F>, a type and
//     not a truth value; an involution is an arrow declared its own inverse.
//     The compiler finds the declaration by the arrow's name and takes on
//     trust that the inverse inverts;
//   - a bounded recursion: an arrow applied n times, as the counted loop
//     one writes and as the kernel's fold it is read as; and a second case
//     for an involution, which looks only at the parity of n and is right
//     only if the declared inverse inverts;
//   - a homomorphism: "is odd" carries ++ and ~ on counts to ! on truth
//     values, so a flag toggled n times is set exactly when n is odd.
//
// Standalone, no imports, so it is checked without the build.
#include <algorithm>
#include <bit>
#include <concepts>
#include <cstddef>
#include <functional>
#include <limits>
#include <ranges>

namespace jlt_paper {
using std::size_t;

// ---- Listing 1, Rule 1: two functions of one name.  Both are constexpr; only
// the second has a value.  A call with a variable reaches the first and a call
// with a value the second, so a variable cannot be replaced by its value.
constexpr void flip(size_t& x) { x = ~x; }
constexpr size_t flip(const size_t& x) { return ~x; }
static_assert(flip(flip(5uz)) == 5uz);

// ---- Listing 2, Rule 2: the guess, and what was meant.  The first is flip
// with its type opened to every T: nothing in its signature names the ~ of
// its body.
template <typename T>
constexpr T flip(T x) {
  return ~x;
}
static_assert(flip(true) == true);
// Not printed.
static_assert(flip<size_t>(flip<size_t>(5uz)) == 5uz);
static_assert(flip(false) == true);

// The second names what its body uses: an arrow f on T, passed as an
// argument.
template <typename F, typename T>
concept IsEndomorphism = std::copyable<T> && requires(F f, T a) {
  { f(a) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T endo(F f, T x) {
  return f(x);
}
static_assert(endo(std::bit_not<size_t>{}, 5uz) == ~5uz);
// Not printed.  Structure does not say that an arrow undoes itself: ~ at bool
// is an arrow on bool all the same.
static_assert(IsEndomorphism<std::bit_not<bool>, bool> &&
              endo(std::bit_not<bool>{}, true) == true);

// ---- Listing 3, a trait: a function on types, found by name.  What structure
// cannot say, that an arrow undoes itself, is declared: the inverse of an
// arrow, as a type.  The compiler finds the declaration and does not check it.
template <typename F>
struct inverse_of {};
template <typename F>
using inv = typename inverse_of<F>::type;

template <typename F, typename T>
concept IsInvolution = IsEndomorphism<F, T> && std::same_as<inv<F>, F>;

template <>
struct inverse_of<std::bit_not<size_t>> {
  using type = std::bit_not<size_t>;
};
// Nobody declared an inverse of ~ on bool, where it has none.
static_assert(IsInvolution<std::bit_not<size_t>, size_t> &&
              !IsInvolution<std::bit_not<bool>, bool>);

// Not printed: names for the two arrows the tests use, the declaration for
// ! on a truth value, and ++ and -- on a count, which wraps and so has no
// exception.
using Flip = std::bit_not<size_t>;
using Not = std::logical_not<bool>;
template <>
struct inverse_of<Not> {
  using type = Not;
};
struct Succ {
  constexpr size_t operator()(size_t x) const { return x + 1; }
};
struct Pred {
  constexpr size_t operator()(size_t x) const { return x - 1; }
};
// ++ is an arrow on a count and nobody declared it an inverse.
static_assert(IsInvolution<Not, bool> && IsEndomorphism<Succ, size_t> &&
              !IsInvolution<Succ, size_t>);

// ---- Listing 4, Rule 3: an arrow applied n times, in two cases.  The first
// is a counted loop, which with the local it writes is sugar.
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T times(F f, T x, size_t n) {
  for (size_t i = 0; i < n; ++i) x = f(x);
  return x;
}
// The second is for an involution and looks only at the parity of n.  The
// compiler chooses it by the declaration of Listing 3, and it is right only
// if that declaration is true.
template <typename F, typename T>
  requires IsInvolution<F, T>
constexpr T times(F f, T x, size_t n) {
  return (n & 1) == 1 ? f(x) : x;
}
static_assert(times(std::bit_not<size_t>{}, 5uz, 1000000000000uz) == 5uz);
// Not printed.  The loop, at an arrow that is no involution; and a flag
// toggled n times is set exactly when n is odd.
static_assert(times(Succ{}, 5uz, 3uz) == 8uz);
constexpr bool odd(size_t n) { return (n & 1) == 1; }
static_assert(times(Not{}, false, 7uz) == odd(7uz));

// ---- Table 1: flip by const reference, which is sugar, and its reading in
// the kernel, by value.  Not printed under this name.
constexpr size_t top = std::numeric_limits<size_t>::max();
constexpr size_t flip_as_read(size_t x) { return ~x; }
// At 0 every bit of the result is set, whatever the width of a count.
static_assert(std::popcount(flip(0uz)) == std::numeric_limits<size_t>::digits);
// Not printed.
static_assert(flip(0uz) == top && flip_as_read(0uz) == flip(0uz) &&
              flip(5uz) == top - 5uz);

// Not printed: the loop's reading in the kernel, a fold over the counts
// below n whose step drops the index; the two agree, at an arrow that is no
// involution, where the loop is the case chosen.
template <typename F, typename T>
  requires IsEndomorphism<F, T>
struct Step {
  F f;
  constexpr T operator()(T s, size_t) const { return f(s); }
};
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T times_as_read(F f, T x, size_t n) {
  return std::ranges::fold_left(std::views::iota(0uz, n), x, Step<F, T>{f});
}
static_assert(times_as_read(Succ{}, 5uz, 3uz) == times(Succ{}, 5uz, 3uz) &&
              times_as_read(Flip{}, 5uz, 3uz) == times(Flip{}, 5uz, 3uz) &&
              times_as_read(Not{}, false, 7uz) == times(Not{}, false, 7uz));

// ---- Kept in the test, not printed: what stands behind the prose.
// ++ and -- undo each other at every count, the wrap included.
static_assert(Pred{}(Succ{}(top)) == top && Succ{}(Pred{}(0uz)) == 0uz);
// "Is odd" carries ++ and ~ on counts to ! on truth values.
static_assert(odd(Succ{}(6uz)) == Not{}(odd(6uz)) &&
              odd(Flip{}(6uz)) == Not{}(odd(6uz)));
// So it carries ++ applied three times to ! applied three times: the free
// theorem of times (the paper's Section 3.4), at one point, with the loop on
// the left.  The same at ~, where both sides are the second case.
static_assert(odd(times(Succ{}, 6uz, 3uz)) == times(Not{}, odd(6uz), 3uz) &&
              odd(times(Flip{}, 6uz, 3uz)) == times(Not{}, odd(6uz), 3uz));
// The conversion to bool, "is nonzero", does not, which is why the guessed
// flip fails at bool.
constexpr bool nonzero(size_t x) { return x != 0; }
static_assert(nonzero(Flip{}(5uz)) != Not{}(nonzero(5uz)) &&
              nonzero(Succ{}(5uz)) != Not{}(nonzero(5uz)));
// ++ after ~ is unary minus, the two's complement; ~ turns ++ into --.
static_assert(Succ{}(Flip{}(5uz)) == -5uz && Succ{}(Flip{}(top)) == -top);
static_assert(Flip{}(Succ{}(Flip{}(5uz))) == Pred{}(5uz));
// "Is odd" forgets all but the lowest bit (onto, not one to one); the
// inclusion of a truth value among the counts is one to one, not onto.
// "Is odd" after the inclusion is the identity; the other order is not.
constexpr size_t include(bool b) { return b ? 1uz : 0uz; }
static_assert(odd(include(true)) == true && odd(include(false)) == false &&
              include(odd(6uz)) != 6uz);
}  // namespace jlt_paper
