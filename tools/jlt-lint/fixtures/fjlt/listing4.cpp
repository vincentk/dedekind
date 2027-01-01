// expect: admitted
// Listing 4 (lst:branch): Listing 3's times with the overload for bit_not<byte>.
#include <concepts>
#include <cstddef>
#include <functional>
namespace listing4 {
constexpr std::byte operator""_b(unsigned long long n) { return static_cast<std::byte>(n); }
template <typename F, typename T>
concept IsEndomorphism =
  std::copy_constructible<F> && std::copyable<T> &&
  requires(const F f, T a) {
    { f(a) } -> std::same_as<T>; };
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T times(const F f, T x, std::size_t n) {
  for (std::size_t i = 0; i < n; ++i)
    x = f(x);
  return x; }
constexpr std::byte times(std::bit_not<std::byte>, std::byte x,
                          std::size_t n) {
  if ((n & 1) == 1) return ~x;
  else return x; }
static_assert(listing4::times(std::bit_not<std::byte>{},
  0_b, 1'000'000uz) == 0_b);
}
