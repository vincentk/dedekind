// expect: refused
// finding: stated as if by conjunction
namespace n { template <typename T> requires (sizeof(T) <= 8) constexpr unsigned h(T) { return 1u; } }
