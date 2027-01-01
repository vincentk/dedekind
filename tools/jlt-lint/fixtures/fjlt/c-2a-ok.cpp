// expect: admitted
// a use that the constraint names
#include <concepts>
namespace n { template <typename T> concept C = requires(T a, T b) { { a + b } -> std::same_as<T>; }; template <typename T> requires C<T> constexpr T f(T x, T y) { return x + y; } static_assert(n::f(1u, 2u) == 3u); }
