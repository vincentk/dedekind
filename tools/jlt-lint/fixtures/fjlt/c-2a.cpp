// expect: refused
// finding: uses what its constraints do not name
#include <concepts>
namespace n { template <typename T> requires std::copyable<T> constexpr T f(T x) { return ~x; } }
