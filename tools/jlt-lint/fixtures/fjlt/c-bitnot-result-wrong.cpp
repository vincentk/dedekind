// expect: refused
// finding: the operator - at
// The result of the call has the type the requirement of ~ gives it
// (T-Req), bool, where unary - is not in the operator table.
#include <concepts>
#include <functional>
namespace t {
template <typename T>
concept HasBitFlip = std::copyable<T> && requires(T a) { { ~a } -> std::same_as<bool>; };
template <typename T>
  requires HasBitFlip<T>
constexpr int flip(T x) { return -std::bit_not<T>{}(x); }
}
