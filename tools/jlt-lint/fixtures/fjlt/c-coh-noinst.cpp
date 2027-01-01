// expect: admitted
// finding: not tested at the special values: the template at 3:49 has no instance in the tree
namespace n { template <typename T> constexpr T f(T x) { return x; } constexpr unsigned f(unsigned x) { return x == 4294967295u ? 0u : x; } static_assert(n::f(1u) == 1u); }
