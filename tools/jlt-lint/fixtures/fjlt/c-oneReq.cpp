// expect: refused
// finding: they give the same result type
#include <concepts>
namespace n { template <typename T, typename U> concept Two = requires(T a) { { ~a } -> std::same_as<T>; { ~a } -> std::same_as<U>; }; }
