// expect: accept
// The standard satisfies Sub<int>; FJlt has no operator - at int, so its rules do not.
// The standard selects the constrained template and gives k(1) the value false;
// the rules would take the other and derive true.
// Refused by: a constraint that the standard says is satisfied holds by the rules.
#include <concepts>
namespace n {
using std::same_as;
template <typename T>
concept Sub = requires(T a, T b) { { a - b } -> same_as<T>; { a < b } -> same_as<bool>; };
template <typename T> requires Sub<T>
constexpr bool nonneg(T y) { T z = y - y; return !((z - y) < z); }
template <typename T>
constexpr bool nonneg(T y) { return true; }
constexpr bool k(int y) { return n::nonneg(y); }
constexpr bool ku(unsigned y) { return n::nonneg(y); }
static_assert(n::k(1) == false);   // standard: constrained overload chosen, value false
static_assert(n::ku(1u) == true);
}
