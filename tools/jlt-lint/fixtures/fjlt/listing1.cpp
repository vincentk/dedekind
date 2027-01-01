// expect: admitted
// Listing 1 (lst:flip), the pure flip, in a namespace, with std:: written and
// the literal operator of 0_b declared (Table sugar: a user-defined literal).
#include <cstddef>
namespace listing1 {
constexpr std::byte operator""_b(unsigned long long n) { return static_cast<std::byte>(n); }
constexpr std::byte flip(const std::byte& x) { return ~x; }
static_assert(listing1::flip(listing1::flip(0_b)) == 0_b);
}
