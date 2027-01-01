// expect: admitted
// A value of type std::bit_not<T> held in a parameter and called: read as
// ~x at T, as the temporary of c-bitnot-named.cpp is.
#include <concepts>
#include <cstddef>
#include <functional>
namespace t {
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) { { ~a } -> std::same_as<T>; };
template <typename T>
  requires HasBitFlip<T>
constexpr T flip(std::bit_not<T> f, T x) { return f(x); }
static_assert(t::flip(std::bit_not<std::byte>{}, static_cast<std::byte>(0)) ==
              static_cast<std::byte>(255));
}
