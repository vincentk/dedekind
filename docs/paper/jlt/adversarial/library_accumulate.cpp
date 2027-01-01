// expect: accept
// std::accumulate states no constraint: "where the template parameters are
// not constrained, the names of template parameters are used to express type
// requirements" ([algorithms.requirements]/4).  It is judged at the use, by
// the effect the standard specifies in words ([accumulate]/2): the loop
// acc = op(acc, *i), which uses T and F through what IsEndomorphism names.
// The iterators of the view are addresses of no object of the program.
// Refused by: the grammar of FJlt (member calls begin and end, the call).
// The includes stand for `import std;`, which the test driver does not build.
#include <concepts>
#include <cstddef>
#include <functional>
#include <numeric>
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
  const auto r = std::views::iota(0uz, n);
  return std::accumulate(r.begin(), r.end(), x,
    [f](T a, std::size_t) { return f(a); }); }
static_assert(n::times(std::bit_not<std::byte>{}, 0_b, 2uz) == 0_b);
static_assert(n::times(std::bit_not<std::byte>{}, 0_b, 3uz) == 255_b);
}
