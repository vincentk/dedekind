// expect: accept
// The same with the call unqualified: argument-dependent lookup finds the template
// at instantiation. Refused by the condition on qualified calls.
#include <concepts>
namespace a {
template <typename T> struct O { T v; };
struct E { unsigned v; };
constexpr E g(E x) { return x; }
template <typename T> requires requires (T a) { { g(a) } -> std::same_as<T>; }
constexpr O<T> g(O<T> x) { return x; }
static_assert(a::g(O<E>{E{1u}}).v.v == 1u);
static_assert(a::g(O<O<E>>{O<E>{E{1u}}}).v.v.v == 1u);
}
