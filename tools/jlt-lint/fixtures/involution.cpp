// Involutions and the successor, on the kernel's two atoms: the example the
// Jlt paper's listing is to be built on (#1110, comment of 2026-12-05).
// A candidate, not yet printed: every line of scope for it is `report`, so
// the build prints the linter's verdicts and holds none.
//
// What it has to show:
//   - a signature that lies: guessed_flip, whose ~ undoes itself on size_t
//     and does not even negate on bool, where ~ promotes to int and the
//     result converts back to true;
//   - one concept with one law, an isomorphism, "F and G undo each other on
//     T", and three instances: ++ and -- on size_t, ~ on size_t, ! on bool,
//     an involution being the isomorphism that is its own inverse;
//   - a bounded recursion, F applied n times, as the kernel's fold over the
//     counts below n and as the counted loop that is sugar for it;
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

namespace jlt_listing {
using std::size_t;

// ---- The guess: nothing in the signature names the ~ the body uses.
template <typename T>
constexpr T guessed_flip(T x) {
  return ~x;
}
static_assert(guessed_flip(guessed_flip(5uz)) == 5uz);
static_assert(guessed_flip(true) == true && guessed_flip(false) == true);

// ---- The concept: F and G undo each other on T.  The law, that G undoes F,
// is declared, false by default, and asked both ways.
template <typename F, typename G, typename T>
constexpr bool undoes = false;
template <typename F, typename G, typename T>
concept IsIsomorphism = std::copyable<T> && requires(T a) {
  { F{}(a) } -> std::same_as<T>;
  { G{}(a) } -> std::same_as<T>;
} && undoes<F, G, T> && undoes<G, F, T>;
// An involution is its own inverse.
template <typename F, typename T>
concept IsInvolution = IsIsomorphism<F, F, T>;

// ---- The instances.  ++ and -- on a count, which wraps and so has no
// exception; ~ on a count; ! on a truth value.
struct Succ {
  constexpr size_t operator()(size_t x) const { return x + 1uz; }
};
struct Pred {
  constexpr size_t operator()(size_t x) const { return x - 1uz; }
};
using Flip = std::bit_not<size_t>;
using Not = std::logical_not<bool>;
template <>
constexpr bool undoes<Succ, Pred, size_t> = true;
template <>
constexpr bool undoes<Pred, Succ, size_t> = true;
template <>
constexpr bool undoes<Flip, Flip, size_t> = true;
template <>
constexpr bool undoes<Not, Not, bool> = true;

static_assert(IsIsomorphism<Succ, Pred, size_t> && IsInvolution<Flip, size_t> &&
              IsInvolution<Not, bool>);
// The shape alone does not make an instance: ++ does not undo itself, and
// nobody declared that ~ undoes itself on bool, where it does not.
static_assert(!IsInvolution<Succ, size_t> &&
              !IsInvolution<std::bit_not<bool>, bool>);

// ---- F applied n times: the kernel's fold over the counts below n.
template <typename F, typename G, typename T>
  requires IsIsomorphism<F, G, T>
struct Step {
  constexpr T operator()(T s, size_t) const { return F{}(s); }
};
template <typename F, typename G, typename T>
  requires IsIsomorphism<F, G, T>
constexpr T times(T x, size_t n) {
  return std::ranges::fold_left(std::views::iota(0uz, n), x, Step<F, G, T>{});
}
// The same in place: the counted loop and the local it writes are sugar.
template <typename F, typename G, typename T>
  requires IsIsomorphism<F, G, T>
constexpr T times_in_place(T x, size_t n) {
  for (size_t i = 0; i < n; ++i) x = F{}(x);
  return x;
}
// n steps forth and n steps back: where the law is tested at a point.
template <typename F, typename G, typename T>
  requires IsIsomorphism<F, G, T>
constexpr T forth_and_back(T x, size_t n) {
  return times<G, F, T>(times<F, G, T>(x, n), n);
}

constexpr size_t top = std::numeric_limits<size_t>::max();
static_assert(times<Succ, Pred, size_t>(0uz, 7uz) == 7uz &&
              times<Flip, Flip, size_t>(5uz, 2uz) == 5uz &&
              times<Not, Not, bool>(false, 7uz) == true);
static_assert(times_in_place<Succ, Pred, size_t>(0uz, 7uz) ==
                  times<Succ, Pred, size_t>(0uz, 7uz) &&
              times_in_place<Not, Not, bool>(false, 7uz) ==
                  times<Not, Not, bool>(false, 7uz));
static_assert(forth_and_back<Succ, Pred, size_t>(top, 3uz) == top &&
              forth_and_back<Not, Not, bool>(true, 3uz) == true);

// ---- A homomorphism: the lowest bit of a count.
constexpr bool odd(size_t x) { return (x & 1uz) == 1uz; }
static_assert(odd(Succ{}(6uz)) == Not{}(odd(6uz)) &&
              odd(Flip{}(6uz)) == Not{}(odd(6uz)));
// The free theorem of times at this homomorphism, at one point: a flag
// toggled n times is set exactly when n is odd.
static_assert(odd(times<Succ, Pred, size_t>(0uz, 7uz)) ==
              times<Not, Not, bool>(odd(0uz), 7uz));
static_assert(odd(times<Flip, Flip, size_t>(4uz, 3uz)) ==
              times<Not, Not, bool>(odd(4uz), 3uz));
// The conversion to bool, "is nonzero", is no such homomorphism, which is
// why guessed_flip fails at bool.
constexpr bool nonzero(size_t x) { return x != 0uz; }
static_assert(nonzero(Flip{}(5uz)) != Not{}(nonzero(5uz)));

// ---- Kept in the test, not printed: what the instances compose to, and the
// two functions between the atoms.
// ++ after ~ is unary minus, the two's complement; ~ turns ++ into --.
static_assert(Succ{}(Flip{}(5uz)) == -5uz && Succ{}(Flip{}(0uz)) == -0uz &&
              Succ{}(Flip{}(top)) == -top);
static_assert(Flip{}(Succ{}(Flip{}(5uz))) == Pred{}(5uz) &&
              Flip{}(Succ{}(Flip{}(0uz))) == Pred{}(0uz));
// "Is odd" forgets all but the lowest bit (onto, not one to one); the
// inclusion of a truth value among the counts is one to one, not onto.
// "Is odd" after the inclusion is the identity; the other order is not.
constexpr size_t include(bool b) { return b ? 1uz : 0uz; }
static_assert(odd(include(true)) == true && odd(include(false)) == false &&
              include(odd(6uz)) != 6uz);
}  // namespace jlt_listing
