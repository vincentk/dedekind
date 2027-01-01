// expect: refused
// finding: is no use that a constraint names
// std::bit_not<T> called at a value of another type parameter U: the call
// converts it to T, which no constraint names.
#include <concepts>
#include <functional>
namespace t {
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) { { ~a } -> std::same_as<T>; };
template <typename T, typename U>
  requires HasBitFlip<T> && std::copyable<U>
constexpr T flip(T x, U y) { return std::bit_not<T>{}(y); }
}
