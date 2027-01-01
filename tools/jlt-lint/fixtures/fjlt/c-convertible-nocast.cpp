// expect: refused
// finding: convertible_to used without its cast
#include <concepts>
namespace n { template <typename T> concept C = requires(T a) { { ~a } -> std::convertible_to<unsigned>; }; template <typename T> requires C<T> constexpr unsigned f(T x) { return ~x; } }
