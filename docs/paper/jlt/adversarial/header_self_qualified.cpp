// expect: reject
// A template that calls itself in the requires-clause of its own header.
// It is not declared there ([basic.scope.pdecl]/1), so the use at O<O<E>> fails.
// A typing that looks the name up in the whole program would accept it.
// Refused by: a required expression of a template does not call that template.
#include <concepts>
namespace a {
template <typename T> struct O { T v; };
struct E { unsigned v; };
constexpr E g(E x) { return x; }
template <typename T> requires requires (T a) { { a::g(a) } -> std::same_as<T>; }
constexpr O<T> g(O<T> x) { return x; }
static_assert(a::g(O<E>{E{1u}}).v.v == 1u);
static_assert(a::g(O<O<E>>{O<E>{E{1u}}}).v.v.v == 1u);
}
