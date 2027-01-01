// expect: refused
// finding: at the special values x = 255: the definition at 3:34 gives 0, and the one at 3:115 at the converted arguments gives 255, not 0
namespace n { constexpr unsigned f(int x) { return x == 255 ? 0u : static_cast<unsigned>(x); } constexpr unsigned f(unsigned char x) { return static_cast<unsigned>(x); } }
