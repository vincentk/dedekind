// expect: accept
// The template whose instances at int and at unsigned are the two functions
// of conversion_bits.cpp.  A deduced parameter converts nothing
// ([temp.deduct.call]/1), so at g(0) only the instance at int applies and at
// g(0u) only that at unsigned: one definition, and clause 2b asks nothing.
#include <concepts>
namespace n {
template <typename T> concept C = requires(T a) { { ~a } -> std::same_as<T>; };
template <typename T> requires C<T> constexpr T g(T x) { return ~x; }
static_assert(n::g(0) == ~0);  // -1
static_assert(n::g(0u) == 4294967295u);
}
