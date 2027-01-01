// expect: admitted
// finding: is not of the form return e;
namespace n { constexpr unsigned f(unsigned x) { unsigned y = x; return y; } constexpr unsigned f(int x) { return 3u; } static_assert(n::f(3) == 3u); }
