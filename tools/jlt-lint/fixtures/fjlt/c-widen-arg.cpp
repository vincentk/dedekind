// expect: admitted
namespace n { constexpr unsigned long f(unsigned long x) { return x; } constexpr unsigned long g(unsigned k) { return f(k); } }
