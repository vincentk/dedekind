// expect: admitted
// the rules and the standard agree: at unsigned, and on a required bool
#include <concepts>
namespace n { template <typename T> concept Sub = requires(T a, T b) { { a - b } -> std::same_as<T>; { a < b } -> std::same_as<bool>; }; template <typename T> requires Sub<T> constexpr bool nonneg(T y) { T z = y - y; return !((z - y) < z); } constexpr bool k(unsigned y) { return n::nonneg(y); } static_assert(n::k(1u) == true && !Sub<bool>); }
