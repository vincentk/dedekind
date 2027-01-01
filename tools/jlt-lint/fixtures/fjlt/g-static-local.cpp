// expect: refused
// finding: a static local
namespace n { constexpr unsigned f(unsigned x) { static const unsigned k = 1u; return x; } }
