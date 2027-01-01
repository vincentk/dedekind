// expect: admitted
// Listing 2 (lst:guess), the constrained flip.
#include <concepts>
#include <cstddef>
namespace listing2 {
constexpr std::byte operator""_b(unsigned long long n) { return static_cast<std::byte>(n); }
template <typename T>
concept HasBitFlip =
  std::copy_constructible<T> &&
  requires(T a) { { ~a } -> std::same_as<T>; };
template <HasBitFlip T>
constexpr T flip(T x) { return ~x; }
static_assert(
  listing2::flip<std::byte>(listing2::flip<std::byte>(0_b)) == 0_b &&
  !HasBitFlip<bool>);
}
