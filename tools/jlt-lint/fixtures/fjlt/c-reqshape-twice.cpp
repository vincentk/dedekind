// expect: refused
// finding: applied to the parameters of its requires, in order
#include <concepts>
namespace n { template <typename T> concept C = requires(T a) { { a + a } -> std::same_as<T>; }; }
