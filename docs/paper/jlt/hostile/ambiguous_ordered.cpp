// expect: accept
// The same with B more constrained than A, and a parameter O<T> beside T:
// the standard selects the more specialised ([over.match.best.general]/2.5, [temp.func.order]/6.4).
#include <concepts>
namespace n {
using std::same_as;
template <typename T> concept A = requires(T a) { { ~a } -> same_as<T>; };
template <typename T> concept B = A<T> && requires(T a, T b) { { a + b } -> same_as<T>; };
template <typename T> requires A<T> constexpr T g(T x) { return x; }
template <typename T> requires B<T> constexpr T g(T x) { return x; }
template <typename T> requires A<T> constexpr T h(T x) { return n::g(x); }
static_assert(n::h(1u) == 1u);
template <typename T> struct O { T v; };
template <typename T> constexpr unsigned q(T) { return 1u; }
template <typename T> constexpr unsigned q(O<T>) { return 2u; }
static_assert(n::q(O<unsigned>{1u}) == 2u);
}
