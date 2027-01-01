// expect: refused
// finding: in a template
namespace n { template <typename T> constexpr unsigned long f(T, unsigned long n) { unsigned long x = 0u; for (unsigned long i = 0; i < n; ++i) x = x + 1u; return x + 1u; } }
