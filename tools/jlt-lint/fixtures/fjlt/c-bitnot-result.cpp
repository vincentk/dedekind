// expect: admitted
// The result of the call has the type the requirement of ~ gives it
// (T-Req): unsigned, where + is in the operator table.
#include <concepts>
#include <functional>
namespace t {
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) { { ~a } -> std::same_as<unsigned>; };
template <typename T>
  requires HasBitFlip<T>
constexpr unsigned flip(T x) { return std::bit_not<T>{}(x) + 1u; }
static_assert(t::flip(0u) == 0u);
}
