// expect: refused
// finding: arithmetic at a signed
namespace n { constexpr int f(int x) { return x + x; } }
