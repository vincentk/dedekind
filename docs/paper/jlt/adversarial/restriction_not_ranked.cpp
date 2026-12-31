// expect: reject
// Two templates of the same parameter type.  The second applies only where
// the first does, yet neither is more constrained: one constraint subsumes
// another only through identical atomic constraints [temp.constr.order]/1.2,
// [temp.constr.atomic]/2.  The call is ambiguous [over.match.best.general]/3.
namespace n {
template <typename T> requires (sizeof(T) <= 8) constexpr int h(T) { return 1; }
template <typename T> requires (sizeof(T) <= 4) constexpr int h(T) { return 1; }
static_assert(n::h(1) == 1);
}
