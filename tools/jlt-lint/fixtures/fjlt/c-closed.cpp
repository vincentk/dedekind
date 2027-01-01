// expect: refused
// finding: has closed types as its arguments
#include <concepts>
namespace n { template <typename T> requires std::copyable<T> constexpr bool f(T x) { return std::copyable<T>; } }
