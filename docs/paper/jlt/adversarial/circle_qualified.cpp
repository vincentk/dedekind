// expect: accept
// The same program with the call qualified: the later overload is not found
// ([basic.lookup.argdep]/1), and the standard binds the call as the rules do.
#include <concepts>
namespace a { namespace b { struct X { unsigned v; };
template <typename T> requires std::copy_constructible<T> constexpr T f(T x) { return x; }
template <typename T> requires std::copy_constructible<T> constexpr T g(T x) { return a::b::f(x); } } }
namespace a { namespace b { constexpr X f(X x) { return g(x); } } }
static_assert(a::b::g(a::b::X{1u}).v == 1u);
