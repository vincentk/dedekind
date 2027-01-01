// expect: admitted
// finding: agrees at the special values tested, x in {0, 1, 4294967294, 4294967295}
namespace n { template <typename T> constexpr T f(T x) { return x; } constexpr unsigned f(unsigned x) { return x; } static_assert(n::f<unsigned>(1u) == 1u); }
