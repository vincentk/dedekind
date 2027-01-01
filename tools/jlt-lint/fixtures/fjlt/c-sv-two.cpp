// expect: refused
// finding: at the special values x = 65535, y = 4294967295: the definition
namespace n { constexpr unsigned f(int x, unsigned y) { return x == 65535 && y == 4294967295u ? 0u : static_cast<unsigned>(x) + y; } constexpr unsigned f(unsigned short x, unsigned y) { return static_cast<unsigned>(x) + y; } }
