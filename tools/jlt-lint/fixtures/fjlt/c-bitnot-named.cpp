// expect: admitted
// A call of std::bit_not at a type parameter, parametric at the use: the code
// the standard makes equivalent to it is ~x ([bitwise.operations.not]), and
// the caller's constraint names ~ at T.
#include <concepts>
#include <cstddef>
#include <functional>
namespace t {
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) { { ~a } -> std::same_as<T>; };
template <typename T>
  requires HasBitFlip<T>
constexpr T flip(T x) { return std::bit_not<T>{}(x); }
static_assert(t::flip(static_cast<std::byte>(0)) == static_cast<std::byte>(255));
}
