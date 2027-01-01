// expect: refused
// finding: can be deduced
#include <concepts>
namespace n { template <typename T> requires std::copyable<T> constexpr unsigned f(unsigned x) { return x; } }
