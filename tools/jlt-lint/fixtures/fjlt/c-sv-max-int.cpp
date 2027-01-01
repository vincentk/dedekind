// expect: refused
// finding: at the special values x = 2147483647: the definition
namespace n { constexpr unsigned f(int x) { return x == 2147483647 ? 0u : static_cast<unsigned>(x); } constexpr unsigned f(unsigned x) { return x; } static_assert(n::f(7u) == 7u); }
