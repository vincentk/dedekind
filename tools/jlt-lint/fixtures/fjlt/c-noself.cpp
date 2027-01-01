// expect: refused
// finding: does not call that template
#include <concepts>
namespace a { template <typename T> struct O { T v; }; struct E { unsigned v; }; constexpr E g(E x) { return x; } template <typename T> requires requires (T b) { { a::g(b) } -> std::same_as<T>; } constexpr O<T> g(O<T> x) { return x; } }
