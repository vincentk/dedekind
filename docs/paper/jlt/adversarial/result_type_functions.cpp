// expect: reject
// Two functions with the same parameter types are one entity, which has one type
// [basic.link]/8, /11.1: the standard itself refuses the pair.
namespace n {
constexpr int  f(unsigned x) { return 1; }
constexpr long f(unsigned x) { return 2; }
}
