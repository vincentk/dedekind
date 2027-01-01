// expect: refused
// finding: n is not of type size_t
namespace n { constexpr unsigned f(unsigned x, unsigned n) { for (unsigned long i = 0; i < n; ++i) x = x + 1u; return x; } }
