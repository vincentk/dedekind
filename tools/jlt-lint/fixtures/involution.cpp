// One operation, ~ on a byte, followed through the three small listings of the
// Jlt paper's Section 2, the one of its Section 3 and the program of its
// Table 1 (#1110), with ! on a truth value beside it.  Every printed line is
// here, with the std:: qualifiers the paper drops; what a listing omits is
// marked "not printed".
// The paper's table of levels is generated from this file, and
// jlt_listings_test.cpp includes it, sets it beside the library and calls it
// at run time.
//
// Why a byte: it has 256 values, so that what is said of every value can be
// checked at every value, and ~ on it is ! on each of its eight bits.  Its ~
// gives a byte, where ~ on an unsigned char, a char or a bool promotes to int.
//
// What it shows:
//   - one operation, two signatures: flip given a reference it may write to
//     has no value to be replaced by and no image; flip given a value (a
//     const reference, which is sugar for one) has both;
//   - a signature that lies: flip opened to every T, whose ~ undoes itself
//     on a byte and does not even negate on bool, where ~ promotes to int and
//     the result converts back to true; and beside it the flip whose
//     constraint names the ~ of its body, which is not there at bool;
//   - recursion, unbounded and bounded: Euclid's algorithm as a loop with no
//     stated end and no image, and with a bound and an early exit; and an
//     arrow applied n times, as the counted loop one writes and as the
//     kernel's fold it is read as; and the case for ~ at a byte, a branch on the parity of n,
//     which agrees with the loop because ~ twice is no change;
//   - not printed, a trait: the declared inverse of an arrow, inverse_of<F>,
//     a type and not a truth value; an involution is an arrow declared its
//     own inverse.  The compiler finds the declaration by the arrow's name
//     and takes on trust that the inverse inverts; at a byte and at a truth
//     value the tests below check it at every value.  And a second case of
//     "n times" for an involution, which looks only at the parity of n and
//     is right only if the declared inverse inverts;
//   - a homomorphism: "the lowest bit" carries ~ on bytes to ! on truth
//     values, at every byte, and "is odd" carries ++ on counts to !.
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
using std::byte;
using std::size_t;

// Not printed: a byte written as a number, 0_b.  A byte has no literal of its
// own.
constexpr byte operator""_b(unsigned long long n) {
  return static_cast<byte>(n);
}

// ---- Listing 1, Rule 1: two functions of one name.  Both are constexpr; only
// the second has a value.  A call with a variable reaches the first and a call
// with a value the second, so a variable cannot be replaced by its value.
constexpr void flip(byte& x) { x = ~x; }
constexpr byte flip(const byte& x) { return ~x; }
static_assert(flip(flip(0_b)) == 0_b);
// Not printed.  The same at another byte.
static_assert(flip(flip(5_b)) == 5_b);

// ---- Listing 2, Rule 2: the guess, and what was meant.  The first is flip
// with its type opened to every T: nothing in its signature names the ~ of
// its body.
template <typename T>
constexpr T flip(T x) {
  return ~x;
}
// A flip that gives one answer at both truth values.
static_assert(flip(true) == flip(false));
// Not printed: the answer is true.
static_assert(flip(true) == true && flip(false) == true);

// The second names what its body uses, and no more: ~ on a T, giving a T, and
// the copy that passing a T and returning one take.
template <typename T>
concept HasBitFlip = std::copy_constructible<T> && requires(T a) {
  { ~a } -> std::same_as<T>;
};
template <HasBitFlip T>
constexpr T flip(T x) {
  return ~x;
}
static_assert(flip<byte>(flip<byte>(0_b)) == 0_b && !HasBitFlip<bool>);
// Not printed.  ~ gives an int at every type narrower than one.
static_assert(!HasBitFlip<unsigned char> && !HasBitFlip<char> &&
              HasBitFlip<size_t>);
// Not printed.  A template with a specialisation, used at the caller's type
// parameter: no constraint names it, and the answer varies with the type.
template <typename T>
constexpr bool is_truth(T) {
  return false;
}
template <>
constexpr bool is_truth<bool>(bool) {
  return true;
}
template <std::copy_constructible T>
constexpr bool asks(T x) {
  return is_truth(x);
}
static_assert(asks(true) && !asks(0_b));
// Named by the constraint, it is a field of the record.
template <typename T>
concept HasTruth = std::copy_constructible<T> && requires(T a) {
  { is_truth(a) } -> std::same_as<bool>;
};
template <HasTruth T>
constexpr bool asks_named(T x) {
  return is_truth(x);
}

// ---- Listing 3, Rule 3: an arrow applied n times, and Euclid's algorithm
// without and with a stated bound.  An arrow is a value that can be called on
// a T and gives a T; the loop assigns, so the concept asks for a copy of T,
// and the fold that the loop is read as holds the arrow, so for one of F,
// and calls it through const, so the concept asks for that call.
template <typename F, typename T>
concept IsEndomorphism = std::copy_constructible<F> && std::copyable<T> &&
                         requires(const F f, T a) {
  { f(a) } -> std::same_as<T>;
};
// Not printed: an arrow applied until nothing changes.  The loop has no stated
// end: at ~ it never ends, since no byte is its own complement.
template <typename F, typename T>
  requires IsEndomorphism<F, T> && std::equality_comparable<T>
constexpr T fix(F f, T x) {
  while (f(x) != x) x = f(x);
  return x;
}
// Printed: a counted loop, which with the local it writes is sugar.
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T times(const F f, T x, size_t n) {
  for (size_t i = 0; i < n; ++i) x = f(x);
  return x;
}
// Printed.  It ends at every argument, but that takes a proof, and the loop
// states no bound.
constexpr unsigned gcd_loop(unsigned a, unsigned b) {
  while (b != 0u) {
    unsigned r = a % b;
    a = b;
    b = r;
  }
  return a;
}
// Printed.  The same steps, counted, with a bound and an early exit: each
// step makes b smaller, so b steps bring it to 0, and the loop ends once it
// is 0.  Sugar by three readings (docs/paper/jlt/lean/Jlt/Exit.lean): the
// early exit is the counted loop with the step p = p.b != 0u ? Pair{...} : p,
// where the remainder is behind the test of its divisor; the result read
// after the loop; and the braced local, Pair p = Pair{a, b}.
struct Pair {
  unsigned a;
  unsigned b;
};
constexpr unsigned gcd(unsigned a, unsigned b) {
  Pair p{a, b};
  for (size_t i = 0; i < b && p.b != 0u; ++i)
    p = Pair{p.b, p.a % p.b};
  return p.a;
}
static_assert(gcd(12u, 18u) == 6u);
// Not printed.  Where b is 0 from the start, and at consecutive Fibonacci
// numbers, which take the most steps.
static_assert(gcd(5u, 0u) == 5u && gcd(0u, 5u) == 5u && gcd(2971215073u, 1836311903u) == 1u &&
              gcd(1836311903u, 2971215073u) == 1u && gcd_loop(12u, 18u) == 6u);
// ---- Listing 4, in the paper's Section 3: the case of times for ~ at a
// byte.  An overload, which the compiler prefers to the template, and an if,
// which is sugar for the conditional.  It agrees with the loop because ~
// twice is no change.  It stands above every call it could be chosen for, so
// the order of declarations does not change what is selected: declared below the call of Listing 3, it would take that
// call from the loop.
constexpr byte times(std::bit_not<byte>, byte x, size_t n) {
  if ((n & 1) == 1) return ~x;
  else return x;
}
// Listing 3's assertion, which with the overload above reaches the branch.
static_assert(times(std::bit_not<byte>{}, 0_b, 2uz) == 0_b);
// Listing 4's.  The loop takes several steps for each count, more in all than
// the compiler's limit on the steps of a constant evaluation (clang's default
// is 1048576), so the loop could not answer this while compiling.
static_assert(times(std::bit_not<byte>{}, 0_b, 1'000'000uz) == 0_b);
// Not printed.  The loop, reached by naming the template's arguments, and the
// branch, side by side: at Listing 3's point, and at an odd and an even count.
static_assert(times<std::bit_not<byte>, byte>({}, 0_b, 2uz) == 0_b &&
              times<std::bit_not<byte>, byte>({}, 6_b, 3uz) ==
                  times(std::bit_not<byte>{}, 6_b, 3uz) &&
              times<std::bit_not<byte>, byte>({}, 6_b, 4uz) ==
                  times(std::bit_not<byte>{}, 6_b, 4uz));
// Not printed.  Where an arrow has a fixed point that it reaches, fix ends.
struct Zero {
  constexpr size_t operator()(size_t) const { return 0uz; }
};
static_assert(fix(Zero{}, 5uz) == 0uz);

// ---- Not printed, a trait: a function on types, found by name.  What
// structure cannot say, that an arrow undoes itself, is declared: the inverse
// of an arrow, as a type.  The compiler finds the declaration and does not
// check it.
template <typename F>
struct inverse_of {};

template <typename F, typename T>
concept IsInvolution = IsEndomorphism<F, T> &&
                       std::same_as<typename inverse_of<F>::type, F>;

template <>
struct inverse_of<std::bit_not<byte>> {
  using type = std::bit_not<byte>;
};
template <>
struct inverse_of<std::logical_not<bool>> {
  using type = std::logical_not<bool>;
};
// Nobody declared an inverse of ~ on bool, where it has none.
static_assert(IsInvolution<std::bit_not<byte>, byte> &&
              IsInvolution<std::logical_not<bool>, bool> &&
              !IsInvolution<std::bit_not<bool>, bool>);

// Not printed: names for the two arrows the tests use, and ++ and -- on a
// count, which wraps and so has no exception.
using Flip = std::bit_not<byte>;
using Not = std::logical_not<bool>;
struct Succ {
  constexpr size_t operator()(size_t x) const { return x + 1; }
};
struct Pred {
  constexpr size_t operator()(size_t x) const { return x - 1; }
};
// ++ is an arrow on a count and nobody declared it an inverse; ~ at bool is an
// arrow on bool all the same.
static_assert(IsEndomorphism<Succ, size_t> && !IsInvolution<Succ, size_t> &&
              IsEndomorphism<std::bit_not<bool>, bool>);

// Not printed: the free theorem of times (the paper's Section 3.4) at one
// point, with the loop on both sides: "is odd" carries ++ on counts to ! on
// truth values, so it carries three steps of one to three of the other.  It
// stands above the case for an involution, which would answer on the right.
constexpr bool odd(size_t n) { return (n & 1) == 1; }
static_assert(odd(times(Succ{}, 6uz, 3uz)) == times(Not{}, odd(6uz), 3uz));

// ---- Not printed: a second case of times, for an involution, which looks
// only at the parity of n.  The compiler chooses it by the declaration above,
// and it is right only if that declaration is true.
template <typename F, typename T>
  requires IsInvolution<F, T>
constexpr T times(const F f, T x, size_t n) {
  return (n & 1) == 1 ? f(x) : x;
}
// At a truth value this case answers what the loop could not while compiling:
// times(Succ{}, 0uz, 1'000'000uz) is no constant expression.
static_assert(times(std::logical_not<bool>{}, true, 1'000'000uz) == true);
// The same at a small count; the loop, at an arrow that is no
// involution; and a flag toggled n times is set exactly when n is odd.
static_assert(times(std::logical_not<bool>{}, true, 3uz) == false);
static_assert(times(Succ{}, 5uz, 3uz) == 8uz);
static_assert(times(Not{}, false, 7uz) == odd(7uz));

// ---- Table 1: flip by const reference, whose parameter has the image of a
// byte, and the same function by value.  Not printed under this name.
constexpr byte flip_as_read(byte x) { return ~x; }
// At 0 every bit of the result is set.
static_assert(flip(0_b) == 0xFF_b);
// Not printed.
static_assert(flip_as_read(0_b) == flip(0_b) && flip(5_b) == 0xFA_b &&
              std::numeric_limits<unsigned char>::digits == 8);

// Not printed: the loop's reading in the kernel, a fold over the counts
// below n whose step drops the index; the two agree at arrows that are no
// involution, where the loop is the case the compiler chooses (at Flip it
// chooses the branch of Listing 4, at Not the case for an involution).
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
              times_as_read(Pred{}, 5uz, 3uz) == times(Pred{}, 5uz, 3uz) &&
              times_as_read(Succ{}, 5uz, 0uz) == times(Succ{}, 5uz, 0uz));

// Not printed: a counted loop whose body reads its index, beside its reading
// (the paper's Appendix C), where the step receives the index.
constexpr size_t sum_below(size_t n) {
  size_t x = 0;
  for (size_t i = 0; i < n; ++i) x = x + i;
  return x;
}
struct AddIndex {
  constexpr size_t operator()(size_t x, size_t i) const { return x + i; }
};
constexpr size_t sum_below_as_read(size_t n) {
  return std::ranges::fold_left(std::views::iota(0uz, n), 0uz, AddIndex{});
}
static_assert(sum_below_as_read(5uz) == sum_below(5uz) &&
              sum_below(5uz) == 10uz && sum_below_as_read(0uz) == 0uz);

// ---- Kept in the test, not printed: what stands behind the prose.
// "The lowest bit", from a byte to a truth value.
constexpr bool low(byte b) { return (b & 1_b) == 1_b; }
// At every byte: ~ undoes itself, which is what the trait declares and the
// compiler takes on trust; and the lowest bit carries ~ to !.  A fold over
// the 256 counts, each read as a byte.
struct HoldsAt {
  constexpr bool operator()(bool ok, size_t i) const {
    return ok && Flip{}(Flip{}(static_cast<byte>(i))) == static_cast<byte>(i) &&
           low(Flip{}(static_cast<byte>(i))) == Not{}(low(static_cast<byte>(i)));
  }
};
static_assert(std::ranges::fold_left(std::views::iota(0uz, 256uz), true,
                                     HoldsAt{}));
// At both truth values, ! undoes itself.
static_assert(Not{}(Not{}(true)) == true && Not{}(Not{}(false)) == false);
// So the lowest bit carries ~ applied three times to ! applied three times:
// the free theorem of times (the paper's Section 3.4), at one point, both
// sides the second case.  The same for "is odd" and ++, with the loop on the
// left.
static_assert(low(times(Flip{}, 6_b, 3uz)) == times(Not{}, low(6_b), 3uz) &&
              odd(times(Succ{}, 6uz, 3uz)) == times(Not{}, odd(6uz), 3uz));
// ++ and -- undo each other at every count, the wrap included.
constexpr size_t top = std::numeric_limits<size_t>::max();
static_assert(Pred{}(Succ{}(top)) == top && Succ{}(Pred{}(0uz)) == 0uz);
// "Is odd" carries ++ on counts to ! on truth values.
static_assert(odd(Succ{}(6uz)) == Not{}(odd(6uz)));
// The conversion to bool, "is nonzero", carries neither, which is why the
// guessed flip fails at bool.
constexpr bool nonzero(size_t x) { return x != 0; }
static_assert(nonzero(~5uz) != Not{}(nonzero(5uz)) &&
              nonzero(Succ{}(5uz)) != Not{}(nonzero(5uz)));
// ++ after ~ is unary minus, the two's complement; ~ turns ++ into --.
static_assert(Succ{}(~5uz) == -5uz && Succ{}(~top) == -top);
static_assert(~Succ{}(~5uz) == Pred{}(5uz));
// "Is odd" forgets all but the lowest bit (onto, not one to one); the
// inclusion of a truth value among the counts is one to one, not onto.
// "Is odd" after the inclusion is the identity; the other order is not.
constexpr size_t include(bool b) { return b ? 1uz : 0uz; }
static_assert(odd(include(true)) == true && odd(include(false)) == false &&
              include(odd(6uz)) != 6uz);
}  // namespace jlt_paper
