// expect: refused
// finding: LambdaExpr
namespace n { constexpr unsigned f(unsigned x) { return [=]() { return x; }(); } }
