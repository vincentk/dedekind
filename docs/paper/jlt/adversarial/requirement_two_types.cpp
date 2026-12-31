// expect: accept
// A concept requires one expression at two types. It holds only where they are one type,
// so no instance has two; in the body the expression is typed at either.
// Refused by: two requirements of a declaration that accept the same argument types give the same result type.
#include <concepts>
#include <cstddef>
namespace n {
using std::same_as;
template <typename T, typename U>
concept Two = requires(T a) { { ~a } -> same_as<T>; { ~a } -> same_as<U>; };
template <typename T, typename U> requires Two<T, U>
constexpr U f(T x, U y) { return ~x; }
static_assert(Two<unsigned, unsigned>);
static_assert(!Two<unsigned, std::size_t>);
static_assert(n::f(1u, 2u) == ~1u);
}
