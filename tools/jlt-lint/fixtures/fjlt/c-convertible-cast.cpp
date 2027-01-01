// expect: admitted
// a convertible_to result under its cast
#include <concepts>
namespace n { template <typename T> concept C = requires(T a) { { ~a } -> std::convertible_to<unsigned>; }; template <typename T> requires C<T> constexpr unsigned f(T x) { return static_cast<unsigned>(~x); } static_assert(n::f(0u) == ~0u); }
