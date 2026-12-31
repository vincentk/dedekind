// expect: reject
// Two templates of one name with unrelated constraints. h is checked against A alone,
// and unsigned satisfies A, yet the call of g in h<unsigned> is ambiguous.
// Refused by: of two templates of a name, one is more specialised ([temp.func.order]).
#include <concepts>
namespace n {
using std::same_as;
template <typename T> concept A = requires(T a) { { ~a } -> same_as<T>; };
template <typename T> concept B = requires(T a, T b) { { a + b } -> same_as<T>; };
template <typename T> requires A<T> constexpr T g(T x) { return x; }
template <typename T> requires B<T> constexpr T g(T x) { return x; }
template <typename T> requires A<T> constexpr T h(T x) { return n::g(x); }
static_assert(n::h(1u) == 1u);
}
