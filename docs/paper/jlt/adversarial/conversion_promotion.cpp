// expect: accept
// Two functions of one name at bool and at int, where bool promotes to int
// ([conv.prom]/6) and every value of bool is a value of int.
// At true the first gives 1 and the second, at the promoted value 1, gives 2.
// Clause 2b: at the use h(true) the standard selects h(bool) by exact match,
// and h(int) is viable by promotion.
// Under discussion: coherence of overloads where an argument converts.
namespace n {
constexpr int h(bool x) { return 1; }
constexpr int h(int x) { return 2; }
static_assert(n::h(true) == 1);
static_assert(n::h(1) == 2);
}
