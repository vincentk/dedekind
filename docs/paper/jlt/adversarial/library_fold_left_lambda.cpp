// expect: accept
// As library_fold_left_object.cpp, with the step a lambda written at the
// call: three readings, of the lambda, of its parameter without a name and
// of the fold.  The mechanised reading of the fold asks that the step be a
// variable, so this one is stated and tested.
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
constexpr T times(const F f, T x, std::size_t n) {
  return std::ranges::fold_left(std::views::iota(0uz, n), x,
    [f](T a, std::size_t) { return f(a); }); }
static_assert(n::times(std::bit_not<std::byte>{}, 0_b, 2uz) == 0_b);
static_assert(n::times(std::bit_not<std::byte>{}, 0_b, 3uz) == 255_b);
}
