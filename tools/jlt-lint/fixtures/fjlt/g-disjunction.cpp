// expect: refused
// finding: a disjunction of constraints
#include <concepts>
namespace n { template <typename T> concept C = std::copyable<T> || std::copy_constructible<T>; }
