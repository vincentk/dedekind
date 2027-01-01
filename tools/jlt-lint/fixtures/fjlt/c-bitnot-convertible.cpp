// expect: refused
// finding: a result required with convertible_to used without its cast
// The caller requires ~ at T with convertible_to: the result of the call,
// as that of ~x, is used without its cast.
#include <concepts>
#include <functional>
namespace t {
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) { { ~a } -> std::convertible_to<T>; };
template <typename T>
  requires HasBitFlip<T>
constexpr T flip(T x) { return std::bit_not<T>{}(x); }
}
