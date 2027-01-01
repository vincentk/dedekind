// expect: admitted
// A call of std::bit_not at byte, in a function that is no template: the
// library's function object at a closed type, as in Listing 3.
#include <cstddef>
#include <functional>
namespace t {
constexpr std::byte flip(std::byte x) { return std::bit_not<std::byte>{}(x); }
static_assert(t::flip(static_cast<std::byte>(0)) == static_cast<std::byte>(255));
}
