// expect: refused
// finding: no constraint names (ocall/1)
// A bit_not of the program, not the standard library's, which returns its
// argument: its call is not read as ~x, though the caller's constraint names
// ~ at T.
#include <concepts>
#include <cstddef>
namespace u {
template <typename T> struct bit_not { constexpr T operator()(T x) const { return x; } };
}
namespace t {
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) { { ~a } -> std::same_as<T>; };
template <typename T>
  requires HasBitFlip<T>
constexpr T flip(T x) { return u::bit_not<T>{}(x); }
static_assert(t::flip(static_cast<std::byte>(0)) == static_cast<std::byte>(0));
}
