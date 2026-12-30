// expect: reject
// A later overload of f, found at instantiation by argument-dependent lookup
// ([basic.lookup.argdep]/4), closes a circle g -> f -> g that no definition shows.
// The rules of FJlt would bind f(x) among the declarations before g.
// Refused by: a call at a dependent argument is named by a qualified name.
#include <concepts>
namespace a { namespace b { struct X { unsigned v; };
template <typename T> requires std::copy_constructible<T> constexpr T f(T x) { return x; }
template <typename T> requires std::copy_constructible<T> constexpr T g(T x) { return f(x); } } }
namespace a { namespace b { constexpr X f(X x) { return g(x); } } }
static_assert(a::b::g(a::b::X{1u}).v == 1u);
