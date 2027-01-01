// expect: refused
// finding: if without else
namespace n { constexpr unsigned f(unsigned x) { if (x == 0u) return 1u; return x; } }
