// expect: accept
// As result_type_differs.cpp, with one result type: the check and the instance agree.
#include <concepts>
#include <cstddef>
namespace n {
using std::same_as;
struct P { unsigned a; unsigned b; };
template <typename T> concept A = requires(T a) { { ~a } -> same_as<T>; };
template <typename T> concept B = A<T> && requires(T a, T b) { { a + b } -> same_as<T>; };
template <typename T> requires A<T> constexpr P g(T x) { return P{1u, 2u}; }
template <typename T> requires B<T> constexpr P g(T x) { return P{1u, 2u}; }
template <typename T> requires A<T> constexpr unsigned h(T x) { return n::g(x).a; }
static_assert(n::h(1u) == 1u);
static_assert(n::h(std::byte{1}) == 1u);
}
