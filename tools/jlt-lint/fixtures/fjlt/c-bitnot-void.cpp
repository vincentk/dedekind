// expect: refused
// finding: a call of something other than a function or an object
// The transparent std::bit_not<void>, at a type parameter: not read.
#include <concepts>
#include <cstddef>
#include <functional>
namespace t {
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) { { ~a } -> std::same_as<T>; };
template <typename T>
  requires HasBitFlip<T>
constexpr T flip(T x) { return std::bit_not<>{}(x); }
static_assert(t::flip(static_cast<std::byte>(0)) == static_cast<std::byte>(255));
}
