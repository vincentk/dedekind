#include <catch2/catch_test_macros.hpp>
#include <functional>
#include <type_traits>

import dedekind.category;

// Negative witnesses moved out of the module (#1061): each type here breaks
// Rule 1 on purpose, to prove that a concept rejects it.  A witness of a
// rejection is a test, so it lives in the tests, where the Jlt linter's gate
// does not judge it.

namespace dedekind::category {

namespace mereology_witness {
/** @brief A certified relation callable only on a mutable object: the law
 *  concepts' const-callability contract rejects it under every reference
 *  qualification. */
struct MutableOnly {
  bool operator()(int, int) { return true; }
};
}  // namespace mereology_witness
template <>
struct is_reflexive<int, mereology_witness::MutableOnly> : std::true_type {};
static_assert(!IsReflexive<int, mereology_witness::MutableOnly> &&
                  !IsReflexive<int, mereology_witness::MutableOnly&>,
              "a mutable-only call is no relation, by value or by reference");

}  // namespace dedekind::category

TEST_CASE("Mereology: negative witnesses compile", "[category][mereology]") {
  SUCCEED("the static_asserts above are the test");
}
