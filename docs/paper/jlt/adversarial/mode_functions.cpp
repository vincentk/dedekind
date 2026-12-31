// expect: accept
// Two functions that differ only in that a parameter is by value in the one and by
// reference to const in the other. They are two functions [dcl.fct]/5, and neither is
// better at any call [over.ics.ref]/1, [over.ics.rank]/3. A call is ill-formed
// (mode_functions_call.cpp); in a required expression it is not satisfied
// [expr.prim.req.general]/5, where the rules, which do not read the mode, say that it is.
// Refused by: of two definitions of a name that accept the same argument types, one is the better function.
#include <concepts>
namespace n {
using std::same_as;
constexpr unsigned f(unsigned x) { return x; }
constexpr unsigned f(const unsigned& x) { return x; }
template <typename T> concept C = requires(T a) { { n::f(a) } -> same_as<T>; };
static_assert(!C<unsigned>);
}
