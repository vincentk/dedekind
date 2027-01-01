// expect: refused
// finding: whose constraints the rules do not derive
#include <concepts>
namespace n { template <typename T> concept Sub = requires(T a, T b) { { a - b } -> std::same_as<T>; }; template <typename T> requires Sub<T> constexpr T d(T y) { return y - y; } constexpr int k(int y) { return n::d(y); } }
