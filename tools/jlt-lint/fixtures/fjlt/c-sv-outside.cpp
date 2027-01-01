// expect: admitted
// finding: agrees at the special values tested, x in {0, 1, 254, 255}
namespace n { constexpr unsigned f(int x) { return x < 0 || x == 256 ? 7u : static_cast<unsigned>(x); } constexpr unsigned f(unsigned char x) { return static_cast<unsigned>(x); } }
