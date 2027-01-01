// expect: refused
// finding: uses ~ at a type whose constraints do not name it
// The call of c-bitnot-named.cpp under a constraint that does not name ~: the
// code equivalent to the call, ~x, uses ~ at T (clause 2a at the caller).
#include <concepts>
#include <cstddef>
#include <functional>
namespace t {
template <typename T>
  requires std::copyable<T>
constexpr T flip(T x) { return std::bit_not<T>{}(x); }
static_assert(t::flip(static_cast<std::byte>(0)) == static_cast<std::byte>(255));
}
