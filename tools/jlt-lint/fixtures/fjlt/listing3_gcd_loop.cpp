// expect: refused
// Listing 3, left: Euclid's algorithm without a stated bound (no meaning).
namespace listing3 {
constexpr unsigned gcd_loop(
    unsigned a, unsigned b) {
  while (b != 0u) {
    unsigned r = a % b;
    a = b;
    b = r; }
  return a; }
}
