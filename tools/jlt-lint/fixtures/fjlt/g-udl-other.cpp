// expect: refused
// finding: a literal operator other than
#include <cstddef>
namespace n { constexpr std::byte operator""_b(unsigned long long n) { return static_cast<std::byte>(n + 1u); } }
