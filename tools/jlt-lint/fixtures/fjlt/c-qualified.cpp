// expect: refused
// finding: is named by a qualified name
#include <concepts>
namespace n { template <typename T> requires std::copyable<T> constexpr T g(T x) { return x; } template <typename T> requires std::copyable<T> constexpr T f(T x) { return g(x); } }
