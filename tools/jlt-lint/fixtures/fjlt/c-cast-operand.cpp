// expect: admitted
namespace n { constexpr bool f(int i, unsigned k) { return static_cast<unsigned>(i) == k; } }
