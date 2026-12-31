// expect: accept
// Two templates of one name, one more constrained, return the structs P and Q,
// whose values are the same tuple (1, 2) with the fields in another order.
// The body of h is checked against the first g, where g(x).a is field 0 of P.
// The standard resolves g(x) again at the instance, selects the second, and reads field 1 of Q.
// Refused by: two definitions of a name that accept the same argument types give the same result type.
#include <concepts>
#include <cstddef>
namespace n {
using std::same_as;
struct P { unsigned a; unsigned b; };
struct Q { unsigned b; unsigned a; };
template <typename T> concept A = requires(T a) { { ~a } -> same_as<T>; };
template <typename T> concept B = A<T> && requires(T a, T b) { { a + b } -> same_as<T>; };
template <typename T> requires A<T> constexpr P g(T x) { return P{1u, 2u}; }
template <typename T> requires B<T> constexpr Q g(T x) { return Q{1u, 2u}; }
template <typename T> requires A<T> constexpr unsigned h(T x) { return n::g(x).a; }
static_assert(n::h(1u) == 2u);            // Q is selected: the rules would derive 1
static_assert(n::h(std::byte{1}) == 1u);  // only A holds: P
}
