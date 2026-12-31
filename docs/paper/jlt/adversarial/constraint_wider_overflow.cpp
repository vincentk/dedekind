// expect: reject
// As constraint_wider.cpp, where the definition the standard selects overflows int,
// which is undefined and so no constant expression ([expr.const]/5.8),
// while the rules would derive a value through the other definition.
#include <climits>
#include <concepts>
namespace n {
using std::same_as;
template <typename T>
concept Ring = requires(T a, T b) { { a + b } -> same_as<T>; { a - b } -> same_as<T>; };
template <typename T> requires Ring<T>
constexpr T id(T x) { T y = x + x; return y - x; }
template <typename T>
constexpr T id(T x) { return x; }
constexpr int k2(int x) { return n::id(x); }
constexpr int c = n::k2(INT_MAX);
}
