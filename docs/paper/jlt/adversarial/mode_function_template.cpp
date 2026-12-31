// expect: accept
// A function by value beside a template by reference to const: the function is the
// better function [over.match.best.general]/2.4, so the pair is admitted.
#include <concepts>
namespace n {
using std::same_as;
constexpr unsigned f(unsigned x) { return x; }
template <typename T> constexpr T f(const T& x) { return x; }
template <typename T> concept C = requires(T a) { { n::f(a) } -> same_as<T>; };
static_assert(C<unsigned>);
static_assert(n::f(1u) == 1u);
}
