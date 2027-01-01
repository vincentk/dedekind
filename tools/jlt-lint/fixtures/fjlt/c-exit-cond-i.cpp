// expect: refused
// finding: the exit condition names i
// Once c is false it stays false only if c does not name i.
namespace n { constexpr unsigned long f(unsigned long x, unsigned long n) { for (unsigned long i = 0; i < n && i != 3u; ++i) x = x + 1u; return x; } }
