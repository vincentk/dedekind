// Involutions and the successor, on the kernel's two atoms: the five small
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
//     the result converts back to true; and beside it flip with the operation
//     named in its signature, as an arrow F on T;
//   - one concept, an isomorphism: an arrow F on T with a declared inverse,
//     inverse_of<F>, whose inverse is F again; an involution is the
//     isomorphism that is its own inverse.  The declaration is a type, not a
//     truth value: the compiler checks that the two declarations agree, and
//     takes on trust that the inverse inverts;
//   - the instances: ++ and -- on size_t, ~ on size_t, ! on bool;
//   - a bounded recursion: an involution applied n times, as the counted
//     loop one writes and as the kernel's fold it is read as;
//   - a homomorphism: "is odd" carries ++ and ~ on counts to ! on truth
//     values, so a flag toggled n times is set exactly when n is odd.
//
// Standalone, no imports, so it is checked without the build.
#include <algorithm>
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

// ---- Listing 2, Rule 2: two templates of the same name.  The first is the
// guess, flip with its type opened to every T: nothing in its signature names
// the ~ of its body.
template <typename T>
constexpr T flip(T x) {
  return ~x;
}
static_assert(flip(true) == true);
// Not printed.
static_assert(flip<size_t>(flip<size_t>(5uz)) == 5uz);
static_assert(flip(false) == true);

// The second names what its body uses: an arrow F on T.
template <typename F, typename T>
concept IsEndomorphism = std::copyable<T> && requires(T a) {
  { F{}(a) } -> std::same_as<T>;
};
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T flip(T x) {
  return F{}(x);
}
static_assert(flip<std::bit_not<size_t>, size_t>(5uz) == ~5uz);
// Not printed.  Structure does not say that an arrow undoes itself: ~ at bool
// is an arrow on bool all the same.
static_assert(IsEndomorphism<std::bit_not<bool>, bool> &&
              flip<std::bit_not<bool>, bool>(true) == true);

// ---- Listing 3, the concept.  The inverse of an arrow is declared, as a
// type; an isomorphism's inverse has the arrow as its own inverse.
template <typename F>
struct inverse_of {};
template <typename F>
using inv = typename inverse_of<F>::type;

template <typename F, typename T>
concept IsIsomorphism =
    std::copyable<T> && std::same_as<inv<inv<F>>, F> && requires(T a) {
      { F{}(a) } -> std::same_as<T>;
      { inv<F>{}(a) } -> std::same_as<T>;
    };
template <typename F, typename T>
concept IsInvolution = IsIsomorphism<F, T> && std::same_as<inv<F>, F>;

// ---- Listing 4, the instances.  ++ and -- on a count, which wraps and so
// has no exception; ~ on a count; ! on a truth value.
struct Succ {
  constexpr size_t operator()(size_t x) const { return x + 1; }
};
struct Pred {
  constexpr size_t operator()(size_t x) const { return x - 1; }
};
using Flip = std::bit_not<size_t>;
using Not = std::logical_not<bool>;

template <>
struct inverse_of<Succ> {
  using type = Pred;
};
template <>
struct inverse_of<Pred> {
  using type = Succ;
};
template <>
struct inverse_of<Flip> {
  using type = Flip;
};
template <>
struct inverse_of<Not> {
  using type = Not;
};

// ++ is not its own inverse, and nobody declared an inverse of ~ on bool,
// where it has none.
static_assert(IsIsomorphism<Succ, size_t> && IsInvolution<Not, bool> &&
              !IsInvolution<Succ, size_t> &&
              !IsInvolution<std::bit_not<bool>, bool>);
// Not printed.
static_assert(IsIsomorphism<Pred, size_t> && IsInvolution<Flip, size_t>);

// ---- Listing 5, the loop: an involution applied n times.  The counted loop
// and the local it writes are sugar.
template <typename F, typename T>
  requires IsInvolution<F, T>
constexpr T times(T x, size_t n) {
  for (size_t i = 0; i < n; ++i) x = F{}(x);
  return x;
}
constexpr bool odd(size_t n) { return (n & 1) == 1; }
// A flag toggled n times is set exactly when n is odd.
static_assert(times<Not, bool>(false, 7uz) == odd(7uz));

// ---- Figure 2, one step of that loop at Not: the function with the alias,
// which is sugar, and its reading in the kernel.
constexpr bool toggle(bool b) { return Not{}(b); }
constexpr bool toggle_as_read(bool b) { return std::logical_not<bool>{}(b); }
static_assert(toggle(true) == false && toggle_as_read(true) == toggle(true));

// Not printed: the loop's reading in the kernel, a fold over the counts
// below n whose step drops the index; the two agree.
template <typename F, typename T>
  requires IsInvolution<F, T>
struct Step {
  constexpr T operator()(T s, size_t) const { return F{}(s); }
};
template <typename F, typename T>
  requires IsInvolution<F, T>
constexpr T times_as_read(T x, size_t n) {
  return std::ranges::fold_left(std::views::iota(0uz, n), x, Step<F, T>{});
}
static_assert(times_as_read<Not, bool>(false, 7uz) ==
                  times<Not, bool>(false, 7uz) &&
              times_as_read<Flip, size_t>(5uz, 3uz) ==
                  times<Flip, size_t>(5uz, 3uz) &&
              times<Flip, size_t>(5uz, 2uz) == 5uz);

// ---- Kept in the test, not printed: what stands behind the prose.
constexpr size_t top = std::numeric_limits<size_t>::max();
// ++ and -- undo each other at every count, the wrap included.
static_assert(Pred{}(Succ{}(top)) == top && Succ{}(Pred{}(0uz)) == 0uz);
// "Is odd" carries ++ and ~ on counts to ! on truth values.
static_assert(odd(Succ{}(6uz)) == Not{}(odd(6uz)) &&
              odd(Flip{}(6uz)) == Not{}(odd(6uz)));
// So it carries ~ applied three times to ! applied three times: the free
// theorem of times (the paper's Section 3.4), at one point.
static_assert(odd(times<Flip, size_t>(6uz, 3uz)) ==
              times<Not, bool>(odd(6uz), 3uz));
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
