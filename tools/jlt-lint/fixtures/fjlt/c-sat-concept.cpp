// expect: refused
// finding: the rules say the opposite
#include <concepts>
namespace n { template <typename T> concept Sub = requires(T a, T b) { { a - b } -> std::same_as<T>; }; static_assert(Sub<int>); }
