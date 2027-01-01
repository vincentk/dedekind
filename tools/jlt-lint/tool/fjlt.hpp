// fjlt.hpp: the FJlt mode of jlt-lint (--fjlt), a membership check for the
// grammar of FJlt (docs/paper/jlt/sections/2-fjlt.tex, fig:kernel-syntax) and
// the conditions of admission that are read off the resolved tree
// (a-fjlt.tex, tab:kernel-conditions).  See fjlt.cpp.
#pragma once

#include "clang/Tooling/Tooling.h"

namespace fjlt {

/// Runs the FJlt mode on the tool's files: one verdict per file,
/// "FJlt: admitted up to coherence (N obligations)" or "FJlt: refused".
/// Returns 0 when every file is admitted up to coherence, 1 when one is
/// refused, 2 when one does not parse.
int run(clang::tooling::ClangTool& tool);

}  // namespace fjlt
