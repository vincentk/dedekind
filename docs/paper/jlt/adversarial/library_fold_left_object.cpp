// expect: accept
// A call of the library, parametric at the use.  times of Listing 3 written
// with ranges::fold_left over views::iota and a step object in a variable.
// The standard specifies the fold's effect as code ([alg.fold]/7), and that
// code uses T and F only through what IsEndomorphism names: copying, and f(a).
// A form of Jlt by its reading as the counted loop (Fold.fold_eval).
// Refused by: the grammar of FJlt, which has no clause for the call.
// The includes stand for `import std;`, which the test driver does not build.
#include <concepts>
#include <cstddef>
#include <functional>
#include <algorithm>
#include <ranges>
namespace n {
constexpr std::byte operator""_b(unsigned long long k) { return static_cast<std::byte>(k); }
template <typename F, typename T>
concept IsEndomorphism =
  std::copy_constructible<F> && std::copyable<T> &&
  requires(const F f, T a) { { f(a) } -> std::same_as<T>; };
template <typename F, typename T>
  requires IsEndomorphism<F, T>
struct Step {
  F f;
  constexpr T operator()(T a, std::size_t k) const { return f(a); } };
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T times(const F f, T x, std::size_t n) {
  Step<F, T> s = Step<F, T>{f};
  return std::ranges::fold_left(std::views::iota(0uz, n), x, s); }
static_assert(n::times(std::bit_not<std::byte>{}, 0_b, 2uz) == 0_b);
static_assert(n::times(std::bit_not<std::byte>{}, 0_b, 3uz) == 255_b);
}
