// expect: refused
// finding: an unnamed or inline namespace
namespace { constexpr unsigned f(unsigned x) { return x; } }
