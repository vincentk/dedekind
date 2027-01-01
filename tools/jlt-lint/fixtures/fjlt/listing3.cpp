// expect: admitted
// Listing 3 (lst:loop), times and the bounded gcd (the right column; gcd_loop,
// which has no meaning, is in listing3_gcd_loop.cpp).
#include <concepts>
#include <cstddef>
#include <functional>
namespace listing3 {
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
static_assert(
  listing3::times(std::bit_not<std::byte>{}, 0_b, 2uz) == 0_b);
struct Pair { unsigned a; unsigned b; };
struct Euclid {
  constexpr Pair operator()(Pair p) const {
    return Pair{
      p.b == 0u ? p.a : p.b,
      p.b == 0u ? 0u : p.a % p.b}; } };
constexpr unsigned gcd(
    unsigned a, unsigned b) {
  return listing3::times(
    Euclid{}, Pair{a, b}, 64uz).a; }
static_assert(listing3::gcd(12u, 18u) == 6u);
}
