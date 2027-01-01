// expect: accept
// transform maps each count on its own and cannot pass a state along, so
// here it yields n copies of f, which a fold then applies.  The pipe is an
// operator at a type that depends on F and that no constraint names.
// Refused by: clause 2a at the pipe, and the grammar of FJlt.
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
constexpr T times(const F f, T x, std::size_t n) {
  auto r = std::views::iota(0uz, n)
         | std::views::transform([f](std::size_t) { return f; });
  return std::ranges::fold_left(r, x, [](T a, F g) { return g(a); }); }
static_assert(n::times(std::bit_not<std::byte>{}, 0_b, 2uz) == 0_b);
static_assert(n::times(std::bit_not<std::byte>{}, 0_b, 3uz) == 255_b);
}
