// expect: refused
// finding: an implicit conversion from unsigned int to _Bool
namespace n { constexpr unsigned f(unsigned k) { if (k) return 1u; else return 0u; } }
