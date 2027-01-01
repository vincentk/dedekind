// expect: refused
// finding: in a call operator
namespace n { struct S { unsigned long n; constexpr unsigned long operator()(unsigned long y) const { unsigned long m = n; unsigned long x = y; for (unsigned long i = 0; i < m; ++i) x = x + 1u; return x + 1u; } }; }
