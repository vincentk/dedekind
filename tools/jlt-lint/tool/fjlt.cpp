// fjlt.cpp: the FJlt mode of jlt-lint (--fjlt).
//
// A membership check for FJlt on Clang's resolved tree: is the file a program
// of the grammar of Figure fig:kernel-syntax (docs/paper/jlt/sections/2-fjlt.tex),
// and does it meet the conditions of Table tab:kernel-conditions
// (docs/paper/jlt/sections/a-fjlt.tex) that are read off the tree?  The third
// group of that table, coherence (clause 2b), is not decided: its pairs of
// definitions are listed as obligations.  Of its row coherentSq (two
// definitions related by the conversion of a literal, or of a value that
// widens) the result types are decided, and the square at the calls of the
// file at literals, by Clang's constant evaluator; every other value is
// listed.  Each pair of either row is also tested, by the same evaluator, at
// special values of its parameter types (0, 1, the largest value less one,
// the largest, and for the row coherent and at a widened value the least
// value of a signed type): a difference refuses, an agreement is a test, not
// a decision, and the pair stays an obligation.
//
// The check is a whitelist.  It walks the declarations written in the main
// file, form by form, and every node that is not a form of the grammar, or
// an implicit node that Clang inserts for one, is a finding: its kind, its
// place, and the row of tab:posture-excludes, tab:kernel-absent or tab:kernel-notyet where one
// applies.  Template patterns are judged as written; their instantiations
// are derived and are not walked.
//
// Output, per file: one line per finding, "path:line:col: fjlt: <what>", one
// line per obligation, and a verdict:
//   FJlt: admitted up to coherence (N obligations)
//   FJlt: refused (K findings)
// The exit status is 0 when every file is admitted up to coherence, 1 when a
// file is refused, 2 when the tool fails.
#include "fjlt.hpp"

#include <algorithm>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <vector>

#include "clang/AST/APValue.h"
#include "clang/AST/ASTConsumer.h"
#include "clang/AST/ASTContext.h"
#include "clang/AST/Decl.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclTemplate.h"
#include "clang/AST/Expr.h"
#include "clang/AST/ExprCXX.h"
#include "clang/AST/ExprConcepts.h"
#include "clang/AST/RecursiveASTVisitor.h"
#include "clang/AST/Stmt.h"
#include "clang/AST/StmtCXX.h"
#include "clang/Basic/SourceManager.h"
#include "clang/Frontend/CompilerInstance.h"
#include "clang/Frontend/FrontendAction.h"
#include "clang/Lex/Lexer.h"
#include "llvm/ADT/APSInt.h"
#include "llvm/ADT/FoldingSet.h"
#include "llvm/Support/raw_ostream.h"

namespace fjlt {
namespace {

using namespace clang;

// The rows of the paper's tables that a finding names.
constexpr const char* kAbsAddress =
    "tab:posture-excludes: a result that depends on where an object is stored (1a)";
constexpr const char* kAbsGlobal =
    "tab:posture-excludes: reading a mutable global, keeping state between calls (1a)";
constexpr const char* kAbsWriteParam =
    "tab:posture-excludes: writing through a parameter: a reference not to const, an "
    "rvalue reference, a pointer (1b)";
constexpr const char* kAbsVoid = "tab:posture-excludes: a function returning void (1b)";
constexpr const char* kAbsThrow =
    "tab:posture-excludes: input and output, an exception thrown (1b)";
constexpr const char* kAbs2a =
    "tab:posture-excludes: a template of the program whose body uses what its constraints do not name (2a)";
constexpr const char* kAbsLoop =
    "tab:posture-excludes: a loop on a condition with no bound stated before its first step, a recursion without a bound (3)";
constexpr const char* kAbsSigned =
    "tab:kernel-absent: arithmetic at a signed or a floating type";
constexpr const char* kAbsDivision =
    "tab:kernel-absent: division and remainder by a variable outside a guard, a shift "
    "by a variable";
constexpr const char* kNyIndex =
    "tab:kernel-notyet: taking an address that is not observed: indexing a sequence, a view";
constexpr const char* kNyField = "tab:kernel-notyet: assignment to a field";
constexpr const char* kNyLoops = "tab:kernel-notyet: nested loops";
constexpr const char* kNyConstDiv =
    "tab:kernel-notyet: division and remainder by a constant without a guard, a shift by "
    "a constant";
constexpr const char* kNyIf = "tab:kernel-notyet: if without else, an early return";
constexpr const char* kNyConv =
    "tab:kernel-notyet: implicit conversions that narrow, other than of a literal that fits "
    "and those in the signature of an operator, casts at floating types and from byte";
constexpr const char* kNyOr = "tab:kernel-notyet: disjunction and negation of constraints";
constexpr const char* kNyTypeMember = "tab:kernel-notyet: type members of a struct";
constexpr const char* kNyCtad =
    "tab:kernel-notyet: a struct template named without its arguments";
constexpr const char* kNyPrivate =
    "tab:kernel-notyet: private members, a specialisation with other fields";
constexpr const char* kNyMembers =
    "tab:kernel-notyet: other member functions, constructors, inheritance, virtual functions";
constexpr const char* kNyAlloc = "tab:kernel-notyet: dynamic allocation";
constexpr const char* kNyNamespace =
    "tab:kernel-notyet: a using directive, an unnamed or an inline namespace";
constexpr const char* kNySugar =
    "tab:kernel-notyet: the general for loop, the range-based for, a lambda, a "
    "constrained or auto parameter (Jlt sugar)";

// The conditions of tab:kernel-conditions, by their wording.
constexpr const char* kCAssign =
    "condition (1b): a body assigns only to its own locals and to its parameters passed "
    "by value";
constexpr const char* kCQualified =
    "condition (2a): a function called at an argument whose type depends on a type "
    "parameter is named by a qualified name";
constexpr const char* kCNoSelf =
    "condition (2a): a required expression of a template does not call that template";
constexpr const char* kCReqShape =
    "condition (2a): a required expression is one operator or one function, applied to "
    "the parameters of its requires, in order, each once";
constexpr const char* kCOneReq =
    "condition (2b): where two requirements of a declaration accept the same argument "
    "types, they give the same result type";
constexpr const char* kCConj =
    "condition (2b): the constraints of a declaration are stated as if by conjunction";
constexpr const char* kCLoop =
    "condition (3): in a loop, n is a variable of type size_t other than x and i, and i "
    "is other than x";
constexpr const char* kCBefore = "condition (3): a definition calls only definitions before it";
// The readings of Jlt/Exit.lean, not yet rows of tab:sugar.
constexpr const char* kCExit =
    "reading of the early exit (Exit.lean, SExit.Names): in 'for (size_t i = 0; i < N && c; "
    "++i) x = s;', N names neither i nor x, c does not name i, and the step is 'x = s;'";
constexpr const char* kCTail =
    "reading of a result after the loop (Exit.lean, STail): in a function that is no template, "
    "'B; return e;' after the loop of x, where x is a local of B and e names only x and the "
    "parameters";
constexpr const char* kCReqBefore =
    "condition (3): a required expression calls only functions declared before it, and no "
    "function of such a name is declared after it";
constexpr const char* kCExact =
    "condition: an initialiser, an assignment, an argument and a returned value have "
    "exactly the type asked for";
constexpr const char* kCWiden =
    "condition: an integral value may stand where the standard converts it implicitly to "
    "another integral atom, if that atom represents every value of its type (the conversion "
    "does not narrow); otherwise a cast is written";
constexpr const char* kCLiteral =
    "condition: an integer literal of type int may stand where the standard converts it "
    "to another integral type, if its value fits there";
constexpr const char* kCFresh =
    "condition: a local has a name that is not in scope where it is declared";
constexpr const char* kCDeducible =
    "condition: every type parameter of a function template can be deduced from the "
    "types of its parameters";
constexpr const char* kCGuard =
    "condition: an operator that has no value at a zero divisor occurs only in the branch "
    "of a choice that tests that divisor against zero";
constexpr const char* kCCast =
    "condition: a cast is from a type to itself, from an integral atom to an integral atom "
    "or to byte, or of an expression required with convertible_to, to the type required";
constexpr const char* kCSat =
    "condition: at each use of a name, a constraint that the standard says is satisfied "
    "holds by the rules of Section sec:fjlt (checked at the definition the standard selects, "
    "for required operators at atoms)";
constexpr const char* kCClosed =
    "condition: a concept that stands as an expression has closed types as its arguments";
constexpr const char* kCSquare =
    "condition (2b): two definitions of a name that apply at one argument, one of them by the "
    "conversion of a literal or of a value that widens, agree there, and the conversion between "
    "their result types is injective";
constexpr const char* kCCoherent =
    "condition (2b): two definitions of a name give the same result at any arguments that both "
    "accept by number and by type, whether or not their constraints hold there";

// ---------------------------------------------------------------------------
// atoms and the library declarations the listings use
// ---------------------------------------------------------------------------

/// Whether a declaration sits directly in namespace std (or libc++'s inline
/// namespace inside it).
bool inStd(const Decl* d) {
  for (const DeclContext* c = d->getDeclContext(); c; c = c->getParent())
    if (const auto* ns = dyn_cast<NamespaceDecl>(c))
      if (!ns->isInline()) return ns->getName() == "std" &&
                                  isa<TranslationUnitDecl>(ns->getParent()->getRedeclContext());
  return false;
}

bool isByte(QualType t) {
  if (const auto* e = t.getCanonicalType()->getAs<EnumType>())
    return e->getDecl()->getName() == "byte" && inStd(e->getDecl());
  return false;
}

/// The kinds of atom the operator table (tab:bits) distinguishes.
enum class AK { None, Bool, Char, SInt, UNarrow, UWide, Float, Byte };

AK atomKind(QualType t) {
  t = t.getCanonicalType().getUnqualifiedType();
  if (isByte(t)) return AK::Byte;
  const auto* b = t->getAs<BuiltinType>();
  if (!b) return AK::None;
  switch (b->getKind()) {
    case BuiltinType::Bool: return AK::Bool;
    case BuiltinType::Char_S: case BuiltinType::Char_U: case BuiltinType::SChar:
    case BuiltinType::UChar: case BuiltinType::WChar_S: case BuiltinType::WChar_U:
    case BuiltinType::Char8: case BuiltinType::Char16: case BuiltinType::Char32:
      return AK::Char;
    case BuiltinType::Short: case BuiltinType::Int: case BuiltinType::Long:
    case BuiltinType::LongLong:
      return AK::SInt;
    case BuiltinType::UShort: return AK::UNarrow;
    case BuiltinType::UInt: case BuiltinType::ULong: case BuiltinType::ULongLong:
      return AK::UWide;
    case BuiltinType::Float: case BuiltinType::Double: case BuiltinType::LongDouble:
      return AK::Float;
    default: return AK::None;
  }
}

bool integral(AK k) {
  return k == AK::Char || k == AK::SInt || k == AK::UNarrow || k == AK::UWide;
}

/// The library declarations that the Lean program declares beside the
/// listings (2-fjlt.tex, the paragraph after "They are admitted as their
/// resolved trees"): the concepts copy_constructible and copyable, and the
/// function object bit_not.  same_as and convertible_to are the grammar's R.
bool libraryConcept(const ConceptDecl* c) {
  return c && inStd(c) &&
         (c->getName() == "copy_constructible" || c->getName() == "copyable");
}
bool requiredResult(const ConceptDecl* c, bool& same) {
  if (!c || !inStd(c)) return false;
  if (c->getName() == "same_as") { same = true; return true; }
  if (c->getName() == "convertible_to") { same = false; return true; }
  return false;
}
bool libraryStruct(const CXXRecordDecl* r) {
  if (!r) return false;
  if (const auto* s = dyn_cast<ClassTemplateSpecializationDecl>(r))
    r = s->getSpecializedTemplate()->getTemplatedDecl();
  return inStd(r) && r->getName() == "bit_not";
}
bool libraryStructTemplate(const TemplateDecl* t) {
  return t && inStd(t) && t->getName() == "bit_not";
}

std::string kindName(const Stmt* s) { return s->getStmtClassName(); }

// ---------------------------------------------------------------------------
// the check
// ---------------------------------------------------------------------------

struct Finding {
  SourceLocation loc;
  std::string what;
};

/// A requirement that the constraints of a template name: its shape (the
/// operator or the callee and the number of operands) and how its result is
/// required.
struct Named {
  std::string key;
  bool same;
  std::string type;  // the required type, as written
  QualType qt;       // the required type
};

/// What is in scope in a definition.
struct Scope {
  const Decl* def = nullptr;        // the definition, for "before"
  std::string name;                 // its qualified name (noSelf)
  const TemplateParameterList* params = nullptr;
  std::vector<Named> named;         // what its constraints name
  const CXXRecordDecl* record = nullptr;  // the struct of a call operator
  std::set<std::string> inScope;    // names of params, fields, locals (fresh)
  std::set<const ValueDecl*> vars;  // the variables it may read
  std::set<const VarDecl*> assignable;
  bool inTemplate = false;
};

using Guards = std::vector<const Expr*>;

class Checker {
 public:
  explicit Checker(ASTContext& c) : ctx(c), sm(c.getSourceManager()) {}

  std::vector<Finding> findings;
  std::vector<std::string> obligations;
  /// Readings applied that the paper's tables do not list.
  std::vector<Finding> readings;

  void program() {
    Calls calls(*this);
    for (Decl* d : ctx.getTranslationUnitDecl()->noload_decls()) {
      if (d->isImplicit() || !mainFile(d)) continue;
      member(d);  // P ::= (D | t | N)...
      calls.TraverseDecl(d);
    }
    listObligations();
    listSquares(calls.found);
  }

 private:
  /// The calls by name written in the file whose callee the compiler
  /// resolved (not in a template pattern: there the callee may be open).
  struct Calls : RecursiveASTVisitor<Calls> {
    const Checker& c;
    std::vector<const CallExpr*> found;
    explicit Calls(const Checker& c) : c(c) {}
    bool VisitCallExpr(CallExpr* e) {
      if (isa<CXXOperatorCallExpr>(e) || isa<CXXMemberCallExpr>(e) || e->isValueDependent() ||
          e->isTypeDependent() || !e->getDirectCallee())
        return true;
      if (c.sm.isWrittenInMainFile(c.sm.getExpansionLoc(e->getBeginLoc()))) found.push_back(e);
      return true;
    }
  };

  ASTContext& ctx;
  const SourceManager& sm;
  std::set<const FunctionDecl*> literalOperators;
  /// Program functions and function templates by qualified name, in order.
  std::vector<const FunctionDecl*> functions;

  bool mainFile(const Decl* d) const {
    return sm.isWrittenInMainFile(sm.getExpansionLoc(d->getLocation()));
  }
  bool program(const Decl* d) const {
    return d && mainFile(d) && !inStd(d);
  }
  void refuse(SourceLocation l, std::string what) {
    findings.push_back({l, std::move(what)});
  }
  void refuse(SourceLocation l, const std::string& what, const char* row) {
    refuse(l, what + " [" + row + "]");
  }
  void notForm(const Stmt* s, const std::string& where, const char* row = nullptr) {
    std::string w = "not a form of FJlt: " + kindName(s) + " " + where;
    if (row) w += std::string(" [") + row + "]";
    refuse(s->getBeginLoc(), w);
  }
  bool before(const Decl* d, const Decl* user) const {
    if (!d || !user) return true;
    return sm.isBeforeInTranslationUnit(d->getEndLoc(), user->getBeginLoc());
  }

  // ----- declarations -------------------------------------------------------

  void namespaceDecl(const NamespaceDecl* ns) {
    if (ns->isAnonymousNamespace() || ns->isInline())
      refuse(ns->getLocation(), "not a form of FJlt: an unnamed or inline namespace",
             kNyNamespace);
    for (const Decl* d : ns->decls()) {
      if (d->isImplicit() || !mainFile(d)) continue;
      member(d);
    }
  }

  void member(const Decl* d) {
    if (const auto* ns = dyn_cast<NamespaceDecl>(d)) return namespaceDecl(ns);
    if (const auto* c = dyn_cast<ConceptDecl>(d)) return conceptDecl(c);
    if (const auto* ft = dyn_cast<FunctionTemplateDecl>(d))
      return function(ft->getTemplatedDecl(), ft->getTemplateParameters(), ft);
    if (const auto* ct = dyn_cast<ClassTemplateDecl>(d))
      return structDecl(ct->getTemplatedDecl(), ct->getTemplateParameters(), ct);
    if (isa<ClassTemplatePartialSpecializationDecl>(d) ||
        isa<ClassTemplateSpecializationDecl>(d))
      return refuse(d->getLocation(), "not a form of FJlt: a specialisation of a struct template",
                    kNyPrivate);
    if (const auto* r = dyn_cast<CXXRecordDecl>(d)) return structDecl(r, nullptr, r);
    if (const auto* f = dyn_cast<FunctionDecl>(d)) return function(f, nullptr, f);
    if (const auto* t = dyn_cast<StaticAssertDecl>(d)) return test(t);
    if (isa<TypedefNameDecl>(d) || isa<NamespaceAliasDecl>(d))
      return;  // tab:sugar: an alias, a namespace alias
    if (isa<UsingDirectiveDecl>(d))
      return refuse(d->getLocation(), "not a form of FJlt: a using directive", kNyNamespace);
    if (const auto* v = dyn_cast<VarDecl>(d)) {
      if (!v->getType().isConstQualified() && !v->isConstexpr())
        return refuse(d->getLocation(), "not a form of FJlt: a variable at namespace scope",
                      kAbsGlobal);
      return refuse(d->getLocation(),
                    "not a form of FJlt: a constant at namespace scope (no row of "
                    "tab:posture-excludes, tab:kernel-absent or tab:kernel-notyet names it)");
    }
    refuse(d->getLocation(),
           std::string("not a form of FJlt: ") + d->getDeclKindName() + " declaration");
  }

  /// `template <typename ᾱ>`: type parameters only, no pack, no default;
  /// a type-constraint is the sugar `template <C T>` (tab:sugar), read as a
  /// conjunct of the requires.
  void header(const TemplateParameterList* tpl, std::vector<const Expr*>& qs, bool report = true) {
    for (const NamedDecl* p : *tpl) {
      const auto* tp = dyn_cast<TemplateTypeParmDecl>(p);
      if (!report) {
        if (tp)
          if (const TypeConstraint* tc = tp->getTypeConstraint())
            if (const Expr* e = tc->getImmediatelyDeclaredConstraint()) qs.push_back(e);
        continue;
      }
      if (!tp) {
        refuse(p->getLocation(), "not a form of FJlt: a template parameter that is not a type");
        continue;
      }
      if (tp->isParameterPack())
        refuse(p->getLocation(), "not a form of FJlt: a template parameter pack");
      if (tp->hasDefaultArgument())
        refuse(p->getLocation(), "not a form of FJlt: a default template argument");
      if (const TypeConstraint* tc = tp->getTypeConstraint())
        if (const Expr* e = tc->getImmediatelyDeclaredConstraint()) qs.push_back(e);
    }
    if (const Expr* r = tpl->getRequiresClause()) conjuncts(r, qs);
  }

  /// Q̄ joined by &&.
  void conjuncts(const Expr* e, std::vector<const Expr*>& qs) {
    if (const auto* b = dyn_cast<BinaryOperator>(e); b && b->getOpcode() == BO_LAnd) {
      conjuncts(b->getLHS(), qs);
      conjuncts(b->getRHS(), qs);
      return;
    }
    qs.push_back(e);
  }

  /// The requirements a constraint names, followed through the concepts of
  /// the program (by shape: no substitution of arguments).
  void namedBy(const Expr* q, std::vector<Named>& out, int depth = 0) {
    if (depth > 16) return;
    if (const auto* cs = dyn_cast<ConceptSpecializationExpr>(q)) {
      const ConceptDecl* c = cs->getNamedConcept();
      if (program(c)) {
        std::vector<const Expr*> qs;
        conjuncts(c->getConstraintExpr(), qs);
        for (const Expr* e : qs) namedBy(e, out, depth + 1);
      }
      return;
    }
    if (const auto* re = dyn_cast<RequiresExpr>(q))
      for (const concepts::Requirement* r : re->getRequirements())
        if (const auto* er = dyn_cast<concepts::ExprRequirement>(r)) {
          if (er->isExprSubstitutionFailure()) continue;
          bool same = true;
          std::string type;
          QualType qt;
          const auto& rt = er->getReturnTypeRequirement();
          if (rt.isTypeConstraint()) {
            const TypeConstraint* tc = rt.getTypeConstraint();
            requiredResult(llvm::dyn_cast_or_null<ConceptDecl>(tc->getNamedConcept()), same);
            if (const auto* args = tc->getTemplateArgsAsWritten())
              if (args->NumTemplateArgs == 1) {
                qt = args->getTemplateArgs()[0].getArgument().getAsType();
                type = qt.getAsString();
              }
          }
          if (auto k = shapeKey(er->getExpr())) out.push_back({*k, same, type, qt});
        }
  }

  /// The key of a required expression or of a use at an abstract type.
  std::optional<std::string> shapeKey(const Expr* e) {
    e = e->IgnoreParens();
    if (const auto* u = dyn_cast<UnaryOperator>(e))
      return "un:" + UnaryOperator::getOpcodeStr(u->getOpcode()).str();
    if (const auto* b = dyn_cast<BinaryOperator>(e))
      return "bin:" + BinaryOperator::getOpcodeStr(b->getOpcode()).str();
    if (const auto* o = dyn_cast<CXXOperatorCallExpr>(e)) {
      std::string sp = getOperatorSpelling(o->getOperator());
      if (o->getOperator() == OO_Call) return "ocall/" + std::to_string(o->getNumArgs() - 1);
      return (o->getNumArgs() == 1 ? "un:" : "bin:") + sp;
    }
    if (const auto* c = dyn_cast<CallExpr>(e)) {
      const Expr* callee = c->getCallee()->IgnoreParenImpCasts();
      if (const auto* ul = dyn_cast<UnresolvedLookupExpr>(callee))
        return "call:" + calleeName(ul) + "/" + std::to_string(c->getNumArgs());
      if (const auto* dr = dyn_cast<DeclRefExpr>(callee)) {
        if (const auto* f = dyn_cast<FunctionDecl>(dr->getDecl()))
          return "call:" + f->getQualifiedNameAsString() + "/" + std::to_string(c->getNumArgs());
        return "ocall/" + std::to_string(c->getNumArgs());
      }
      return "ocall/" + std::to_string(c->getNumArgs());
    }
    return std::nullopt;
  }

  std::string calleeName(const UnresolvedLookupExpr* ul) {
    if (ul->getNumDecls() > 0)
      return (*ul->decls_begin())->getUnderlyingDecl()->getQualifiedNameAsString();
    return ul->getName().getAsString();
  }

  /// The operands of a required expression, in order.
  std::vector<const Expr*> operands(const Expr* e) {
    e = e->IgnoreParens();
    if (const auto* u = dyn_cast<UnaryOperator>(e)) return {u->getSubExpr()};
    if (const auto* b = dyn_cast<BinaryOperator>(e)) return {b->getLHS(), b->getRHS()};
    if (const auto* c = dyn_cast<CallExpr>(e)) {
      std::vector<const Expr*> out;
      const Expr* callee = c->getCallee()->IgnoreParenImpCasts();
      const bool byName = isa<UnresolvedLookupExpr>(callee) ||
                          (isa<DeclRefExpr>(callee) &&
                           isa<FunctionDecl>(cast<DeclRefExpr>(callee)->getDecl()));
      if (isa<CXXOperatorCallExpr>(c)) {
        for (const Expr* a : c->arguments()) out.push_back(a);
        return out;
      }
      if (!byName) out.push_back(callee);
      for (const Expr* a : c->arguments()) out.push_back(a);
      return out;
    }
    return {};
  }

  /// Q ::= C<τ̄> | requires (p̄) { {e} -> R<τ>; ... }
  void constraint(const Expr* q, Scope& s) {
    q = q->IgnoreImplicit();
    if (const auto* cs = dyn_cast<ConceptSpecializationExpr>(q)) {
      const ConceptDecl* c = cs->getNamedConcept();
      if (!libraryConcept(c) && !program(c))
        refuse(q->getBeginLoc(), "not a form of FJlt: a concept that is neither the program's "
                                 "nor one the listings declare (" + c->getQualifiedNameAsString() + ")");
      else if (program(c) && !before(c, s.def))
        refuse(q->getBeginLoc(), "a concept used before its definition", kCBefore);
      for (const TemplateArgument& a : cs->getTemplateArguments())
        templateArg(a, q->getBeginLoc(), s);
      return;
    }
    if (const auto* re = dyn_cast<RequiresExpr>(q)) return requiresExpr(re, s);
    if (const auto* b = dyn_cast<BinaryOperator>(q); b && b->getOpcode() == BO_LOr)
      return refuse(q->getBeginLoc(), "not a form of FJlt: a disjunction of constraints", kNyOr);
    if (const auto* u = dyn_cast<UnaryOperator>(q); u && u->getOpcode() == UO_LNot)
      return refuse(q->getBeginLoc(), "not a form of FJlt: a negation of a constraint", kNyOr);
    if (isa<ParenExpr>(q))
      return refuse(q->getBeginLoc(),
                    "not a form of FJlt: an atomic constraint in parentheses (Q ::= C<τ> | "
                    "requires ...)",
                    kCConj);
    notForm(q, "as a constraint (Q ::= C<τ> | requires (p) { {e} -> R<τ>; })");
  }

  void templateArg(const TemplateArgument& a, SourceLocation l, Scope& s) {
    if (a.getKind() == TemplateArgument::Type) return type(a.getAsType(), l, s, "a template argument");
    if (a.getKind() == TemplateArgument::Pack) {
      for (const TemplateArgument& p : a.pack_elements()) templateArg(p, l, s);
      return;
    }
    refuse(l, "not a form of FJlt: a template argument that is not a type");
  }

  void requiresExpr(const RequiresExpr* re, Scope& s) {
    std::vector<const ParmVarDecl*> ps(re->getLocalParameters().begin(),
                                       re->getLocalParameters().end());
    for (const ParmVarDecl* p : ps) param(p, s, /*record=*/false);
    std::map<std::string, std::string> results;  // oneReq
    for (const concepts::Requirement* r : re->getRequirements()) {
      const auto* er = dyn_cast<concepts::ExprRequirement>(r);
      if (!er || er->isSimple()) {
        refuse(re->getBeginLoc(), "not a form of FJlt: a requirement that is not "
                                  "{ e } -> R<τ>; (a simple, type or nested requirement)");
        continue;
      }
      if (er->isExprSubstitutionFailure()) {
        refuse(re->getBeginLoc(), "not a form of FJlt: a required expression the compiler "
                                  "cannot form");
        continue;
      }
      if (er->hasNoexceptRequirement())
        refuse(er->getNoexceptLoc(), "not a form of FJlt: noexcept in a requirement");
      const Expr* e = er->getExpr();
      const auto& rt = er->getReturnTypeRequirement();
      bool same = true;
      std::string rtype;
      if (!rt.isTypeConstraint() ||
          !requiredResult(llvm::dyn_cast_or_null<ConceptDecl>(rt.getTypeConstraint()->getNamedConcept()), same)) {
        refuse(e->getBeginLoc(), "not a form of FJlt: a required result other than "
                                 "same_as<τ> or convertible_to<τ> (R)");
      } else if (const auto* args = rt.getTypeConstraint()->getTemplateArgsAsWritten()) {
        if (args->NumTemplateArgs != 1)
          refuse(e->getBeginLoc(), "not a form of FJlt: R<τ> with other than one argument");
        else {
          QualType t = args->getTemplateArgs()[0].getArgument().getAsType();
          type(t, e->getBeginLoc(), s, "a required type");
          rtype = t.getCanonicalType().getAsString();
        }
      }
      // The shape: one operator or one function, at the parameters in order.
      const std::optional<std::string> key = shapeKey(e);
      std::vector<const Expr*> ops = operands(e);
      bool ok = key.has_value() && ops.size() == ps.size();
      for (size_t i = 0; ok && i < ops.size(); ++i) {
        const auto* dr = dyn_cast<DeclRefExpr>(ops[i]->IgnoreParenImpCasts());
        ok = dr && dr->getDecl() == ps[i];
      }
      if (key && key->rfind("un:", 0) == 0 && ok) ok = fjltOperator(*key, 1);
      if (key && key->rfind("bin:", 0) == 0 && ok) ok = fjltOperator(*key, 2);
      if (!ok) refuse(e->getBeginLoc(), "this required expression", kCReqShape);
      // A call by name: qualified, not of the template itself, declared before.
      const auto* call = dyn_cast<CallExpr>(e->IgnoreParens());
      if (call && !isa<CXXOperatorCallExpr>(call)) {
        if (const auto* ul =
                dyn_cast<UnresolvedLookupExpr>(call->getCallee()->IgnoreParenImpCasts())) {
          if (!ul->getQualifier()) refuse(ul->getBeginLoc(), "a call in a requirement", kCQualified);
          const std::string n = calleeName(ul);
          if (!s.name.empty() && n == s.name)
            refuse(ul->getBeginLoc(), "the requirement calls " + n, kCNoSelf);
          requiredBefore(n, ul->getBeginLoc(), re);
        } else if (const auto* dr =
                       dyn_cast<DeclRefExpr>(call->getCallee()->IgnoreParenImpCasts())) {
          if (const auto* f = dyn_cast<FunctionDecl>(dr->getDecl())) {
            // One candidate, bound where the requirement is written.
            if (!dr->getQualifier()) refuse(dr->getBeginLoc(), "a call in a requirement", kCQualified);
            const std::string n = f->getQualifiedNameAsString();
            if (!s.name.empty() && n == s.name)
              refuse(dr->getBeginLoc(), "the requirement calls " + n, kCNoSelf);
            requiredBefore(n, dr->getBeginLoc(), re);
          }
        }
      }
      // oneReq: the same shape at the same parameter types, one result type.
      if (key) {
        std::string at = *key + "(";
        for (const ParmVarDecl* p : ps)
          at += p->getType().getCanonicalType().getNonReferenceType().getUnqualifiedType()
                    .getAsString() + ",";
        at += ")";
        auto [it, fresh] = results.emplace(at, rtype);
        if (!fresh && it->second != rtype)
          refuse(e->getBeginLoc(), "results " + it->second + " and " + rtype, kCOneReq);
      }
    }
  }

  /// Whether an operator spelling is an operator of FJlt's grammar at all
  /// (its atoms are decided at the use).
  static bool fjltOperator(const std::string& key, int arity) {
    const std::string op = key.substr(key.find(':') + 1);
    static const std::set<std::string> un = {"~", "!", "+", "-"};
    static const std::set<std::string> bin = {"+", "-", "*", "/", "%", "&", "|", "^",
                                              "==", "!=", "<", "<=", ">", ">=", "&&", "||"};
    return arity == 1 ? un.count(op) > 0 : bin.count(op) > 0;
  }

  /// No function of the name is declared after the requirement (the compiler
  /// has checked that one is declared before, where the lookup is not
  /// dependent).
  void requiredBefore(const std::string& name, SourceLocation at, const Expr* where) {
    for (Decl* d : ctx.getTranslationUnitDecl()->noload_decls()) (void)d;
    std::vector<const FunctionDecl*> all;
    collectFunctions(ctx.getTranslationUnitDecl(), all);
    for (const FunctionDecl* f : all)
      if (f->getQualifiedNameAsString() == name &&
          !sm.isBeforeInTranslationUnit(f->getBeginLoc(), where->getBeginLoc()))
        refuse(at, "a function " + name + " is declared after it", kCReqBefore);
  }

  void collectFunctions(const DeclContext* dc, std::vector<const FunctionDecl*>& out) {
    for (const Decl* d : dc->decls()) {
      if (!mainFile(d)) continue;
      if (const auto* ns = dyn_cast<NamespaceDecl>(d)) collectFunctions(ns, out);
      else if (const auto* ft = dyn_cast<FunctionTemplateDecl>(d)) out.push_back(ft->getTemplatedDecl());
      else if (const auto* f = dyn_cast<FunctionDecl>(d)) out.push_back(f);
    }
  }

  void conceptDecl(const ConceptDecl* c) {
    Scope s;
    s.def = c;
    s.params = c->getTemplateParameters();
    s.inTemplate = true;
    std::vector<const Expr*> qs;
    header(c->getTemplateParameters(), qs);
    conjuncts(c->getConstraintExpr(), qs);
    for (const Expr* q : qs) constraint(q, s);
  }

  /// τ ::= α | b | O | O<τ̄>, with the declarations it names before `s.def`.
  void type(QualType t, SourceLocation l, Scope& s, const std::string& what) {
    if (t.isNull()) return;
    if (t->getContainedDeducedType()) {
      if (isa<DeducedTemplateSpecializationType>(t->getContainedDeducedType()))
        return refuse(l, "not a form of FJlt: " + what + " named without its arguments", kNyCtad);
      return refuse(l, "not a form of FJlt: " + what + " written auto or decltype(auto)", kNySugar);
    }
    if (t.hasQualifiers() || t.getLocalFastQualifiers())
      return refuse(l, "not a form of FJlt: a qualified type " + t.getAsString() + " as " + what);
    if (const auto* tt = t->getAs<TemplateTypeParmType>()) {
      (void)tt;
      if (!s.inTemplate) refuse(l, "a type parameter outside its template");
      return;
    }
    if (t->isReferenceType() || t->isPointerType() || t->isMemberPointerType())
      return refuse(l, "not a form of FJlt: " + what + " of type " + t.getAsString(), kAbsWriteParam);
    if (t->isVoidType()) return refuse(l, "not a form of FJlt: void as " + what, kAbsVoid);
    if (t->isArrayType() || t->isFunctionType())
      return refuse(l, "not a form of FJlt: " + what + " of type " + t.getAsString());
    if (const auto* ts = t->getAs<TemplateSpecializationType>()) {
      const TemplateDecl* td = ts->getTemplateName().getAsTemplateDecl();
      if (!td || (!program(td) && !libraryStructTemplate(td)) || !isa<ClassTemplateDecl>(td))
        return refuse(l, "not a form of FJlt: " + what + " of type " + t.getAsString() +
                             " (not a struct template of the program)");
      if (program(td) && !before(td, s.def) && !enclosing(td, s))
        refuse(l, "a struct template used before its definition", kCBefore);
      for (const TemplateArgument& a : ts->template_arguments()) templateArg(a, l, s);
      return;
    }
    if (t->isDependentType()) {
      if (t->getAs<DependentNameType>())
        return refuse(l, "not a form of FJlt: " + what + " " + t.getAsString(), kNyTypeMember);
      return refuse(l, "not a form of FJlt: " + what + " of dependent type " + t.getAsString());
    }
    QualType c = t.getCanonicalType();
    if (atomKind(c) != AK::None) return;
    if (const auto* r = c->getAsCXXRecordDecl()) {
      if (libraryStruct(r)) return;
      const CXXRecordDecl* pattern = r;
      if (const auto* sp = dyn_cast<ClassTemplateSpecializationDecl>(r))
        pattern = sp->getSpecializedTemplate()->getTemplatedDecl();
      if (!program(pattern) || !r->isStruct())
        return refuse(l, "not a form of FJlt: " + what + " of type " + t.getAsString() +
                             " (not a struct of the program)");
      if (!before(pattern, s.def) && !enclosing(pattern, s))
        refuse(l, "a struct used before its definition", kCBefore);
      return;
    }
    refuse(l, "not a form of FJlt: " + what + " of type " + t.getAsString() +
                  (c->isEnumeralType() ? " (an enumeration other than byte)" : ""));
  }
  bool enclosing(const Decl* d, const Scope& s) const {
    if (!s.record) return false;
    const Decl* r = s.record;
    if (const auto* ct = s.record->getDescribedClassTemplate()) r = ct;
    return d == r || d == s.record;
  }

  /// p ::= τ x | const τ x | const τ& x
  void param(const ParmVarDecl* p, Scope& s, bool record) {
    (void)record;
    s.vars.insert(p);
    if (const IdentifierInfo* id = p->getIdentifier()) s.inScope.insert(id->getName().str());
    QualType t = p->getType();
    if (const auto* r = t->getAs<LValueReferenceType>()) {
      QualType to = r->getPointeeType();
      if (!to.isConstQualified())
        return refuse(p->getLocation(), "a parameter by reference not to const", kAbsWriteParam);
      type(to.getUnqualifiedType(), p->getLocation(), s, "a parameter");
    } else if (t->isRValueReferenceType()) {
      return refuse(p->getLocation(), "a parameter by rvalue reference", kAbsWriteParam);
    } else if (t->isPointerType()) {
      return refuse(p->getLocation(), "a parameter by pointer", kAbsWriteParam);
    } else {
      type(t.getUnqualifiedType(), p->getLocation(), s, "a parameter");
      if (!t.isConstQualified()) s.assignable.insert(p);
    }
    if (p->hasDefaultArg())
      refuse(p->getLocation(), "not a form of FJlt: a default argument");
    if (p->isParameterPack()) refuse(p->getLocation(), "not a form of FJlt: a parameter pack");
  }

  void function(const FunctionDecl* f, const TemplateParameterList* tpl, const Decl* def) {
    if (f->getLiteralIdentifier()) return literalOperator(f);
    if (f->isOverloadedOperator())
      return refuse(f->getLocation(), "not a form of FJlt: an operator function");
    if (!f->doesThisDeclarationHaveABody())
      return refuse(f->getLocation(), "not a form of FJlt: a declaration without a definition");
    if (f->isDeleted() || f->isDefaulted())
      return refuse(f->getLocation(), "not a form of FJlt: a deleted or defaulted function");
    Scope s;
    s.def = def;
    s.name = f->getQualifiedNameAsString();
    functions.push_back(f);
    std::vector<const Expr*> qs;
    if (tpl) {
      s.inTemplate = true;
      s.params = tpl;
      header(tpl, qs);
    }
    if (const Expr* tr = f->getTrailingRequiresClause().ConstraintExpr) conjuncts(tr, qs);
    if (!qs.empty() && !tpl)
      refuse(f->getLocation(), "not a form of FJlt: a requires-clause on a function that is no template");
    for (const Expr* q : qs) {
      constraint(q, s);
      namedBy(q, s.named);
    }
    if (!f->isConstexprSpecified() || f->isConsteval())
      refuse(f->getLocation(), "not a form of FJlt: a function that is not constexpr");
    if (f->isVariadic()) refuse(f->getLocation(), "not a form of FJlt: a variadic function");
    if (f->getStorageClass() != SC_None)
      refuse(f->getLocation(), "not a form of FJlt: a storage class on a function");
    if (isa<CXXMethodDecl>(f))
      return refuse(f->getLocation(), "not a form of FJlt: a member function", kNyMembers);
    const QualType ret = f->getReturnType();
    if (ret->isVoidType()) refuse(f->getLocation(), "a function returning void", kAbsVoid);
    else type(ret, f->getLocation(), s, "a result");
    for (const ParmVarDecl* p : f->parameters()) param(p, s, false);
    if (tpl) deducible(f, tpl);
    body(f->getBody(), s, ret);
  }

  /// tab:sugar, a user-defined literal: its literal operator is defined as
  /// static_cast<byte>(n).
  void literalOperator(const FunctionDecl* f) {
    bool ok = f->isConstexprSpecified() && f->getNumParams() == 1 &&
              isByte(f->getReturnType()) && f->hasBody();
    if (ok) {
      const auto* p = f->getParamDecl(0);
      ok = p->getType().getCanonicalType() == ctx.UnsignedLongLongTy;
      const auto* cs = dyn_cast<CompoundStmt>(f->getBody());
      const ReturnStmt* r = cs && cs->size() == 1 ? dyn_cast<ReturnStmt>(cs->body_front()) : nullptr;
      const auto* c = r ? dyn_cast<CXXStaticCastExpr>(r->getRetValue()) : nullptr;
      const auto* dr = c ? dyn_cast<DeclRefExpr>(c->getSubExpr()->IgnoreImpCasts()) : nullptr;
      ok = ok && c && isByte(c->getType()) && dr && dr->getDecl() == p;
    }
    if (!ok)
      return refuse(f->getLocation(), "not a form of FJlt: a literal operator other than the "
                                      "reading of tab:sugar (static_cast<byte>(n))");
    literalOperators.insert(f);
  }

  /// Every type parameter occurs in the type of a parameter.
  void deducible(const FunctionDecl* f, const TemplateParameterList* tpl) {
    std::set<const TemplateTypeParmDecl*> seen;
    for (const ParmVarDecl* p : f->parameters()) occurring(p->getType(), seen);
    for (const NamedDecl* d : *tpl)
      if (const auto* tp = dyn_cast<TemplateTypeParmDecl>(d); tp && !seen.count(tp))
        refuse(tp->getLocation(), "the type parameter " + tp->getName().str(), kCDeducible);
  }
  void occurring(QualType t, std::set<const TemplateTypeParmDecl*>& seen) {
    t = t.getNonReferenceType();
    if (const auto* tt = t->getAs<TemplateTypeParmType>()) {
      if (tt->getDecl()) seen.insert(tt->getDecl());
      return;
    }
    if (const auto* ts = t->getAs<TemplateSpecializationType>())
      for (const TemplateArgument& a : ts->template_arguments())
        if (a.getKind() == TemplateArgument::Type) occurring(a.getAsType(), seen);
  }

  /// struct O { τ̄ y; [constexpr τ operator()(p̄) const { B }] };
  void structDecl(const CXXRecordDecl* r, const TemplateParameterList* tpl, const Decl* def) {
    if (!r->isThisDeclarationADefinition())
      return refuse(r->getLocation(), "not a form of FJlt: a declaration of a struct without its definition");
    if (!r->isStruct())
      return refuse(r->getLocation(), "not a form of FJlt: a class, union or enum (only struct)",
                    kNyPrivate);
    Scope s;
    s.def = def;
    s.record = r;
    std::vector<const Expr*> qs;
    if (tpl) {
      s.inTemplate = true;
      s.params = tpl;
      header(tpl, qs);
      for (const Expr* q : qs) {
        constraint(q, s);
        namedBy(q, s.named);
      }
    }
    if (r->getNumBases() > 0)
      refuse(r->getLocation(), "not a form of FJlt: a base", kNyMembers);
    const CXXMethodDecl* call = nullptr;
    for (const Decl* d : r->decls()) {
      if (d->isImplicit()) continue;
      if (const auto* fd = dyn_cast<FieldDecl>(d)) {
        type(fd->getType(), fd->getLocation(), s, "a field");
        if (fd->isMutable()) refuse(fd->getLocation(), "not a form of FJlt: a mutable field", kAbsGlobal);
        if (fd->isBitField()) refuse(fd->getLocation(), "not a form of FJlt: a bit-field");
        if (fd->hasInClassInitializer())
          refuse(fd->getLocation(), "not a form of FJlt: a default member initialiser");
        if (fd->getAccess() != AS_public)
          refuse(fd->getLocation(), "not a form of FJlt: a private field", kNyPrivate);
        s.inScope.insert(fd->getName().str());
        continue;
      }
      if (const auto* m = dyn_cast<CXXMethodDecl>(d)) {
        if (m->getOverloadedOperator() == OO_Call && !isa<CXXConstructorDecl>(m) && !call) {
          call = m;
          continue;
        }
        refuse(m->getLocation(), std::string("not a form of FJlt: a member function ") +
                                     m->getNameAsString(), kNyMembers);
        continue;
      }
      if (isa<AccessSpecDecl>(d)) {
        if (cast<AccessSpecDecl>(d)->getAccess() != AS_public)
          refuse(d->getLocation(), "not a form of FJlt: private members", kNyPrivate);
        continue;
      }
      if (isa<TypeDecl>(d) || isa<TypedefNameDecl>(d)) {
        refuse(d->getLocation(), "not a form of FJlt: a type member", kNyTypeMember);
        continue;
      }
      if (const auto* v = dyn_cast<VarDecl>(d)) {
        refuse(v->getLocation(), "not a form of FJlt: a static data member",
               v->getType().isConstQualified() ? kNyMembers : kAbsGlobal);
        continue;
      }
      refuse(d->getLocation(), std::string("not a form of FJlt: ") + d->getDeclKindName() +
                                   " in a struct");
    }
    if (call) callOperator(call, s);
  }

  void callOperator(const CXXMethodDecl* m, Scope s) {
    if (!m->isConstexprSpecified())
      refuse(m->getLocation(), "not a form of FJlt: a call operator that is not constexpr");
    if (!m->isConst() || m->isVolatile() || m->getRefQualifier() != RQ_None || m->isStatic())
      refuse(m->getLocation(), "not a form of FJlt: a call operator that is not "
                               "'constexpr τ operator()(p) const'");
    if (m->getDescribedFunctionTemplate())
      refuse(m->getLocation(), "not a form of FJlt: a call operator that is a template", kNySugar);
    if (!m->doesThisDeclarationHaveABody())
      return refuse(m->getLocation(), "not a form of FJlt: a call operator without a body");
    for (const FieldDecl* f : s.record->fields()) s.vars.insert(f);
    const QualType ret = m->getReturnType();
    if (ret->isVoidType()) refuse(m->getLocation(), "a call operator returning void", kAbsVoid);
    else type(ret, m->getLocation(), s, "a result");
    for (const ParmVarDecl* p : m->parameters()) {
      // A parameter may have the name of a field ([class.mfct.non.static]/2).
      s.inScope.erase(p->getName().str());
      param(p, s, true);
    }
    body(m->getBody(), s, ret);
  }

  void test(const StaticAssertDecl* t) {
    if (t->getMessage())
      refuse(t->getLocation(), "not a form of FJlt: static_assert with a message (t ::= static_assert(e);)");
    Scope s;
    s.def = t;
    const Expr* e = t->getAssertExpr();
    if (const auto* ce = dyn_cast<ConstantExpr>(e)) e = ce->getSubExpr();
    if (atomKind(e->IgnoreImplicit()->getType()) != AK::Bool && !e->isTypeDependent())
      refuse(e->getBeginLoc(), "a test not of type bool", kCExact);
    expr(e, s, {});
  }

  // ----- bodies -------------------------------------------------------------

  /// A local: τ x = e;
  void local(const DeclStmt* ds, Scope& s) {
    if (!ds->isSingleDecl())
      return notForm(ds, "declaring several names (τ x = e;)");
    const auto* v = dyn_cast<VarDecl>(ds->getSingleDecl());
    if (!v) return notForm(ds, std::string("declaring a ") + ds->getSingleDecl()->getDeclKindName());
    if (v->isStaticLocal() || v->hasExternalStorage())
      return refuse(v->getLocation(), "a static local", kAbsGlobal);
    if (v->isConstexpr())
      refuse(v->getLocation(), "not a form of FJlt: a constexpr local (τ x = e;)");
    if (v->getType().isConstQualified())
      refuse(v->getLocation(), "not a form of FJlt: a const local (τ x = e;)");
    if (v->getType()->isReferenceType())
      return refuse(v->getLocation(), "not a form of FJlt: a reference local", kAbsAddress);
    type(v->getType().getUnqualifiedType(), v->getLocation(), s, "a local");
    // τ x{ē}; at an aggregate of the program, read as τ x = τ{ē};
    // ([dcl.init.list]/3.4 and [dcl.init.general]/16.6.1 initialise x the same way).
    const auto* il = v->hasInit() && v->getInitStyle() == VarDecl::ListInit
                         ? dyn_cast<InitListExpr>(v->getInit()->IgnoreImplicit())
                         : nullptr;
    const CXXRecordDecl* agg = v->getType()->isDependentType() ? nullptr : v->getType()->getAsCXXRecordDecl();
    if (il && agg && agg->isAggregate() && program(agg) && !libraryStruct(agg)) {
      const size_t before = findings.size();
      aggregate(v->getType().getUnqualifiedType(), il, v->getLocation(), s, {});
      const std::string t = v->getType().getUnqualifiedType().getAsString(), x = v->getNameAsString();
      if (findings.size() == before)
        readings.push_back({v->getLocation(), t + " " + x + "{...}; read as " + t + " " + x + " = " + t +
                                                  "{...}; ([dcl.init.list]/3.4; not yet in tab:sugar)"});
    } else {
      if (!v->hasInit() || v->getInitStyle() != VarDecl::CInit)
        refuse(v->getLocation(), "not a form of FJlt: a local not initialised by '= e'");
      if (v->getInit()) expr(v->getInit(), s, {});
    }
    fresh(v, s);
    s.vars.insert(v);
    s.assignable.insert(v);
  }

  void fresh(const VarDecl* v, Scope& s) {
    const std::string n = v->getName().str();
    if (s.inScope.count(n)) refuse(v->getLocation(), "the local " + n, kCFresh);
    s.inScope.insert(n);
  }

  /// The single statement of a branch, in braces or not.
  const Stmt* single(const Stmt* st) {
    if (const auto* c = dyn_cast_or_null<CompoundStmt>(st))
      return c->size() == 1 ? c->body_front() : nullptr;
    return st;
  }

  /// B ::= τ x = e; ... return e;
  ///     | τ x = e; ... if (e) return e; else return e;
  ///     | τ x = e; ... for (size_t i = 0; i < n; ++i) s return x;
  /// where τ x{ē}; may stand for τ x = τ{ē};, and the loop may have the
  /// exit i < N && c and be followed by return e; (the readings of loop()).
  void body(const Stmt* b, Scope& s, QualType ret) {
    const auto* cs = dyn_cast_or_null<CompoundStmt>(b);
    if (!cs) return refuse(b ? b->getBeginLoc() : SourceLocation(), "not a form of FJlt: a body that is not { B }");
    std::vector<const Stmt*> st(cs->body_begin(), cs->body_end());
    size_t i = 0;
    std::vector<const VarDecl*> locals;
    while (i < st.size() && isa<DeclStmt>(st[i])) {
      const auto* ds = cast<DeclStmt>(st[i++]);
      local(ds, s);
      for (const Decl* d : ds->decls())
        if (const auto* v = dyn_cast<VarDecl>(d)) locals.push_back(v);
    }
    const size_t rest = st.size() - i;
    if (rest == 1 && isa<ReturnStmt>(st[i])) return returned(cast<ReturnStmt>(st[i]), s, {});
    if (rest == 1 && isa<IfStmt>(st[i])) return branch(cast<IfStmt>(st[i]), s);
    if (rest == 2 && isa<ForStmt>(st[i]) && isa<ReturnStmt>(st[i + 1]))
      return loop(cast<ForStmt>(st[i]), cast<ReturnStmt>(st[i + 1]), s, locals);
    // Not one of the three: name the first statement out of place.
    for (size_t k = i; k < st.size(); ++k) {
      const Stmt* x = st[k];
      if (isa<WhileStmt>(x) || isa<DoStmt>(x))
        return notForm(x, "in a body", kAbsLoop);
      if (isa<CXXForRangeStmt>(x)) return notForm(x, "in a body", kNySugar);
      if (const auto* f = dyn_cast<ForStmt>(x)) {
        if (k + 1 < st.size() && isa<ForStmt>(st[k + 1]))
          return notForm(x, "followed by another loop", kNyLoops);
        return notForm(f, "not followed by 'return x;' alone", kNySugar);
      }
      if (const auto* ifs = dyn_cast<IfStmt>(x)) {
        if (!ifs->getElse() || k + 1 < st.size())
          return notForm(x, "without else, or before more statements", kNyIf);
        continue;
      }
      if (isa<ReturnStmt>(x) && k + 1 < st.size())
        return notForm(x, "before more statements", kNyIf);
      if (isa<DeclStmt>(x)) return notForm(x, "after a statement that is no declaration");
      if (const auto* e = dyn_cast<Expr>(x)) {
        if (isa<CXXThrowExpr>(e->IgnoreImplicit())) return notForm(e, "in a body", kAbsThrow);
        if (const auto* bo = dyn_cast<BinaryOperator>(e->IgnoreImplicit()); bo && bo->isAssignmentOp())
          return notForm(x, "an assignment outside the step of a loop");
        return notForm(x, "as a statement");
      }
      if (!isa<ReturnStmt>(x)) return notForm(x, "in a body");
    }
    if (rest == 0) return refuse(cs->getRBracLoc(), "not a form of FJlt: a body without a return");
    notForm(st[i], "in a body");
  }

  void returned(const ReturnStmt* r, Scope& s, const Guards& g) {
    if (!r->getRetValue()) return refuse(r->getBeginLoc(), "a return without a value", kAbsVoid);
    expr(r->getRetValue(), s, g);
  }

  /// The divisors that a condition `d == 0` or `d != 0` makes safe in the
  /// branches (Featherweight.lean, `guards`): the zero on the right.
  std::pair<Guards, Guards> guards(const Expr* c) {
    const auto* b = dyn_cast<BinaryOperator>(c->IgnoreParenImpCasts());
    if (!b || (b->getOpcode() != BO_EQ && b->getOpcode() != BO_NE)) return {};
    const auto* z = dyn_cast<IntegerLiteral>(b->getRHS()->IgnoreParenImpCasts());
    if (!z || z->getValue() != 0) return {};
    const Expr* d = b->getLHS();
    if (b->getOpcode() == BO_EQ) return {{}, {d}};
    return {{d}, {}};
  }
  bool sameExpr(const Expr* a, const Expr* b) const {
    llvm::FoldingSetNodeID x, y;
    a->IgnoreParenImpCasts()->Profile(x, ctx, true);
    b->IgnoreParenImpCasts()->Profile(y, ctx, true);
    return x == y;
  }

  void condition(const Expr* c, Scope& s) {
    if (!c->isTypeDependent() && atomKind(c->getType()) != AK::Bool)
      refuse(c->getBeginLoc(), "a condition not of type bool", kCExact);
    expr(c, s, {});
  }

  void branch(const IfStmt* ifs, Scope& s) {
    if (ifs->isConstexpr() || ifs->isConsteval() || ifs->getInit() || ifs->getConditionVariable())
      return notForm(ifs, "(if constexpr, if consteval, or an if with an initialiser)");
    if (!ifs->getElse()) return notForm(ifs, "without else", kNyIf);
    const auto* t = dyn_cast_or_null<ReturnStmt>(single(ifs->getThen()));
    const auto* e = dyn_cast_or_null<ReturnStmt>(single(ifs->getElse()));
    if (!t || !e) return notForm(ifs, "whose branches are not 'return e;' (B ::= ... if (e) return e; else return e;)");
    condition(ifs->getCond(), s);
    auto [gt, ge] = guards(ifs->getCond());
    returned(t, s, gt);
    returned(e, s, ge);
  }

  const VarDecl* varOf(const Expr* e) {
    e = e->IgnoreParenImpCasts();
    // The copy or move of a struct that `return x;` makes.
    if (const auto* ce = dyn_cast<CXXConstructExpr>(e))
      if (ce->getNumArgs() == 1 && ce->getConstructor()->isCopyOrMoveConstructor())
        e = ce->getArg(0)->IgnoreParenImpCasts();
    if (const auto* d = dyn_cast<DeclRefExpr>(e))
      return dyn_cast<VarDecl>(d->getDecl());
    return nullptr;
  }

  /// Whether e names the variable v.
  static bool names(const Stmt* e, const ValueDecl* v) {
    if (!e) return false;
    if (const auto* d = dyn_cast<DeclRefExpr>(e); d && d->getDecl() == v) return true;
    for (const Stmt* c : e->children())
      if (names(c, v)) return true;
    return false;
  }

  /// A break, continue or return in the body of a loop.
  static const Stmt* jump(const Stmt* st) {
    if (!st) return nullptr;
    if (isa<BreakStmt>(st) || isa<ContinueStmt>(st) || isa<ReturnStmt>(st)) return st;
    for (const Stmt* c : st->children())
      if (const Stmt* j = jump(c)) return j;
    return nullptr;
  }

  /// The variable a step x = e; or if (e) x = e; else x = e; assigns.
  const VarDecl* target(const Stmt* st) {
    if (const auto* ifs = dyn_cast_or_null<IfStmt>(st)) st = single(ifs->getThen());
    const auto* e = dyn_cast_or_null<Expr>(st);
    if (!e) return nullptr;
    e = e->IgnoreImplicit();
    const Expr* lhs = nullptr;
    if (const auto* b = dyn_cast<BinaryOperator>(e); b && b->getOpcode() == BO_Assign) lhs = b->getLHS();
    else if (const auto* o = dyn_cast<CXXOperatorCallExpr>(e); o && o->getOperator() == OO_Equal && o->getNumArgs() == 2)
      lhs = o->getArg(0);
    const auto* d = lhs ? dyn_cast<DeclRefExpr>(lhs->IgnoreParens()) : nullptr;
    return d ? dyn_cast<VarDecl>(d->getDecl()) : nullptr;
  }

  /// for (size_t i = 0; i < n; ++i) s return x;
  /// with two readings (Jlt/Exit.lean): the early exit, i < N && c, read as
  /// the counted loop with the step x = c ? s : x (SExit); and a result after
  /// the loop, return e;, read as a function of its own holding the locals
  /// and the loop, called for x (STail).
  void loop(const ForStmt* f, const ReturnStmt* r, Scope& s, const std::vector<const VarDecl*>& locals) {
    if (!r->getRetValue()) return notForm(r, "after a loop that is not 'return x;'");
    const VarDecl* ret = varOf(r->getRetValue());
    // for (size_t i = 0; ...)
    const auto* init = dyn_cast_or_null<DeclStmt>(f->getInit());
    const VarDecl* i = init && init->isSingleDecl() ? dyn_cast<VarDecl>(init->getSingleDecl()) : nullptr;
    const QualType size = ctx.getSizeType();
    if (!i || i->getType().getCanonicalType() != size.getCanonicalType() || !i->getInit())
      return notForm(f, "whose init is not 'size_t i = 0'", kNySugar);
    const auto* zero = dyn_cast<IntegerLiteral>(i->getInit()->IgnoreParenImpCasts());
    if (!zero || zero->getValue() != 0) return notForm(f, "whose init is not 'size_t i = 0'", kNySugar);
    if (f->getConditionVariable()) return notForm(f, "with a condition variable", kNySugar);
    // i < n, or i < N && c
    const auto* cb = dyn_cast_or_null<BinaryOperator>(f->getCond());
    const BinaryOperator* lt = cb;
    const Expr* exit = nullptr;
    if (cb && cb->getOpcode() == BO_LAnd) {
      lt = dyn_cast<BinaryOperator>(cb->getLHS()->IgnoreParens());
      exit = cb->getRHS();
    }
    const VarDecl* n = lt && !exit ? varOf(lt->getRHS()) : nullptr;
    if (!lt || lt->getOpcode() != BO_LT || varOf(lt->getLHS()) != i || (!exit && !n))
      return notForm(f, "whose condition is not 'i < n' or 'i < N && c'", kNySugar);
    // ++i
    const auto* inc = dyn_cast_or_null<UnaryOperator>(f->getInc());
    if (!inc || inc->getOpcode() != UO_PreInc || varOf(inc->getSubExpr()) != i)
      return notForm(f, "whose increment is not '++i'", kNySugar);
    // The loop ends only by its condition.
    if (const Stmt* j = jump(f->getBody()))
      return notForm(j, "in the body of a loop (the loop ends only by its condition, i < n or i < N && c)", kNyIf);
    // s ::= x = e; | if (e) x = e; else x = e;
    const Stmt* step = single(f->getBody());
    if (!step) {
      if (const auto* blk = dyn_cast_or_null<CompoundStmt>(f->getBody()); blk && blk->size() > 1)
        return notForm(blk, "as the step of a loop: a block over several variables is sugar of Jlt "
                            "that the mode does not read", kNySugar);
      return notForm(f->getBody(), "as the step of a loop (one statement)", kNySugar);
    }
    // x: the variable of the return; where the return is no variable, the
    // variable the step assigns, and the return is read after the loop.
    const VarDecl* x = ret;
    const bool tail = !ret;
    if (tail) x = target(step);
    if (!x) return notForm(r, "after a loop that is not 'return x;'");
    const size_t before = findings.size();  // a reading is reported where its conditions hold
    if (exit) {
      const Expr* bound = lt->getRHS();
      if (names(bound, i)) refuse(bound->getBeginLoc(), "the bound names i", kCExit);
      if (names(bound, x))
        refuse(bound->getBeginLoc(), "the bound names " + x->getNameAsString() +
                                         ", the variable of the loop (the standard reads the bound at "
                                         "each test, the reading once)", kCExit);
      if (names(exit, i)) refuse(exit->getBeginLoc(), "the exit condition names i", kCExit);
    } else if (n->getType().getCanonicalType().getUnqualifiedType() != size.getCanonicalType()) {
      refuse(n->getLocation(), "n is not of type size_t", kCLoop);
    }
    if (n && n == x) refuse(n->getLocation(), "n is x", kCLoop);
    if (i == x) refuse(i->getLocation(), "i is x", kCLoop);
    if (n && !s.vars.count(n)) refuse(n->getLocation(), "n is not a variable of the body", kCLoop);
    if (!s.vars.count(x)) refuse(x->getLocation(), "x is not a variable of the body", kCLoop);
    // i is fresh but may hide a parameter (a-fjlt.tex, T-Loop paragraph).
    Scope inner = s;
    for (const ValueDecl* v : s.vars)
      if (const auto* p = dyn_cast<ParmVarDecl>(v))
        if (p->getName() == i->getName()) inner.inScope.erase(p->getName().str());
    fresh(i, inner);
    inner.vars.insert(i);
    if (exit) {
      // i < N, with N of size_t or an integral atom that widens to it; c of
      // type bool; the step x = s, guarded as the branch of c ? s : x.
      expr(lt, inner, {});
      condition(exit, inner);
      if (isa<IfStmt>(step))
        return notForm(step, "as the step of a loop with an exit (x = s; only)", kCExit);
      assignment(step, x, inner, guards(exit).first);
      if (findings.size() == before)
        readings.push_back({f->getBeginLoc(), "the loop with the exit i < N && c read as size_t n = N; "
                                            "and the counted loop with the step x = c ? s : x "
                                            "(Exit.lean, SExit; not yet in tab:sugar)"});
    } else if (const auto* ifs = dyn_cast<IfStmt>(step)) {
      if (ifs->isConstexpr() || ifs->getInit() || ifs->getConditionVariable() || !ifs->getElse())
        return notForm(ifs, "as a step (if (e) x = e; else x = e;)", kNyIf);
      const Stmt* a = single(ifs->getThen());
      const Stmt* b = single(ifs->getElse());
      condition(ifs->getCond(), inner);
      auto [gt, ge] = guards(ifs->getCond());
      assignment(a, x, inner, gt);
      assignment(b, x, inner, ge);
    } else {
      assignment(step, x, inner, {});
    }
    if (!tail) return expr(r->getRetValue(), s, {});  // return x;
    // return e; after the loop: e names only x and the parameters.
    const Expr* e = r->getRetValue();
    if (s.record)
      refuse(r->getBeginLoc(), "a result after the loop in a call operator (the reading is stated for "
                               "functions)", kCTail);
    if (s.inTemplate)
      refuse(r->getBeginLoc(), "a result after the loop in a template (the reading is stated for "
                               "functions that are no template)", kCTail);
    if (std::find(locals.begin(), locals.end(), x) == locals.end())
      refuse(r->getBeginLoc(), "a result after the loop of " + x->getNameAsString() +
                                   ", which is no local of the body (the reading declares it)", kCTail);
    for (const VarDecl* y : locals)
      if (y != x && names(e, y))
        refuse(e->getBeginLoc(), "the result after the loop names the local " + y->getNameAsString() +
                                     ", neither the variable of the loop nor a parameter", kCTail);
    expr(e, s, {});
    if (findings.size() == before)
      readings.push_back({r->getBeginLoc(), "the body B; return e; after the loop of " + x->getNameAsString() +
                                              " read as a function of its own with the body B; return " +
                                              x->getNameAsString() + ";, called for " + x->getNameAsString() +
                                              " (Exit.lean, STail; not yet in tab:sugar)"});
  }

  /// x = e; with x the variable of the return.
  void assignment(const Stmt* st, const VarDecl* x, Scope& s, const Guards& g) {
    const Expr* e = dyn_cast_or_null<Expr>(st);
    if (!e) return notForm(st, "as a step (x = e;)");
    e = e->IgnoreImplicit();
    const Expr* lhs = nullptr;
    const Expr* rhs = nullptr;
    if (const auto* b = dyn_cast<BinaryOperator>(e); b && b->getOpcode() == BO_Assign) {
      lhs = b->getLHS();
      rhs = b->getRHS();
    } else if (const auto* o = dyn_cast<CXXOperatorCallExpr>(e);
               o && o->getOperator() == OO_Equal && o->getNumArgs() == 2) {
      const auto* m = dyn_cast_or_null<CXXMethodDecl>(o->getDirectCallee());
      if (m && !m->isImplicit())
        return refuse(o->getBeginLoc(), "not a form of FJlt: a user-declared assignment operator", kNyMembers);
      lhs = o->getArg(0);
      rhs = o->getArg(1);
    } else {
      return notForm(e, "as a step (x = e;)");
    }
    const auto* target = dyn_cast<DeclRefExpr>(lhs->IgnoreParens());
    if (!target) {
      if (isa<MemberExpr>(lhs->IgnoreParenImpCasts()))
        return refuse(lhs->getBeginLoc(), "an assignment to a field", kNyField);
      return notForm(lhs, "as the target of an assignment");
    }
    const auto* v = dyn_cast<VarDecl>(target->getDecl());
    if (!v || !s.assignable.count(v))
      refuse(lhs->getBeginLoc(), "an assignment to " + target->getDecl()->getNameAsString(), kCAssign);
    else if (v != x)
      refuse(lhs->getBeginLoc(), "the step assigns " + v->getNameAsString() +
                                     ", not the variable of the return (fig:kernel-syntax caption)", kCLoop);
    // A prvalue assigned at a struct is materialised to bind the implicit
    // operator= (MaterializeTemporaryExpr): part of the assignment.
    expr(rhs, s, g);
  }

  // ----- expressions ----------------------------------------------------------

  /// The operand of an operator with the operator's own conversions
  /// (promotions, usual arithmetic conversions) taken off: the type it has
  /// before them, and whether it is an int literal that the operator
  /// converts (the literal condition).
  struct Operand {
    const Expr* e;
    QualType type;
    bool literal = false;
  };
  Operand operand(const Expr* e) {
    Operand o{e, e->getType()};
    while (const auto* ic = dyn_cast<ImplicitCastExpr>(o.e)) {
      if (ic->getCastKind() != CK_IntegralCast) break;
      const Expr* sub = ic->getSubExpr();
      if (const auto* lit = dyn_cast<IntegerLiteral>(sub->IgnoreParens())) {
        if (!fits(lit, ic->getType()))
          refuse(lit->getBeginLoc(), "the literal does not fit " + ic->getType().getAsString(), kCLiteral);
        o = {lit, ic->getType(), true};
        return o;
      }
      o = {sub, sub->getType()};
    }
    return o;
  }

  bool fits(const IntegerLiteral* lit, QualType to) const {
    const llvm::APInt v = lit->getValue();
    if (to->isBooleanType()) return v.ule(1);
    if (isByte(to)) return v.ule(255);
    const unsigned w = ctx.getIntWidth(to);
    if (v.getActiveBits() > w) return false;
    if (to->isSignedIntegerOrEnumerationType()) return v.getActiveBits() < w;
    return true;
  }

  /// A call of the standard library's function object bit_not at a type
  /// parameter: `std::bit_not<τ>{}(e)`, the temporary made and called in
  /// place, or `f(e)` with f a variable or a parameter of type
  /// std::bit_not<τ>, where τ is dependent.  `exact`: e is of type τ.
  struct BitNot {
    QualType tau;
    const Expr* arg;
    bool exact;
  };
  std::optional<BitNot> bitNotCall(const Expr* e) const {
    const auto* c = dyn_cast<CallExpr>(e->IgnoreParens());
    if (!c || isa<CXXOperatorCallExpr>(c) || isa<CXXMemberCallExpr>(c) || c->getNumArgs() != 1)
      return std::nullopt;
    const Expr* cal = c->getCallee()->IgnoreParens();
    QualType ft;
    if (const auto* uc = dyn_cast<CXXUnresolvedConstructExpr>(cal)) {
      if (!uc->isListInitialization()) return std::nullopt;
      const auto* il = uc->getNumArgs() == 1 ? dyn_cast<InitListExpr>(uc->getArg(0)) : nullptr;
      if (uc->getNumArgs() > 1 || (uc->getNumArgs() == 1 && (!il || il->getNumInits() != 0)))
        return std::nullopt;
      ft = uc->getTypeAsWritten();
    } else if (const auto* dr = dyn_cast<DeclRefExpr>(cal->IgnoreParenImpCasts())) {
      const auto* v = dyn_cast<VarDecl>(dr->getDecl());
      if (!v) return std::nullopt;
      ft = v->getType().getNonReferenceType().getUnqualifiedType();
    } else {
      return std::nullopt;
    }
    const auto* ts = ft->getAs<TemplateSpecializationType>();
    if (!ts || !libraryStructTemplate(ts->getTemplateName().getAsTemplateDecl()) ||
        ts->template_arguments().size() != 1 ||
        ts->template_arguments()[0].getKind() != TemplateArgument::Type)
      return std::nullopt;
    const QualType tau = ts->template_arguments()[0].getAsType();
    if (!tau->isDependentType() || tau.hasQualifiers() || tau->isReferenceType()) return std::nullopt;
    const Expr* a = c->getArg(0);
    const QualType at = a->getType().getNonReferenceType().getCanonicalType().getUnqualifiedType();
    return BitNot{tau, a, at == tau.getCanonicalType()};
  }

  /// The key of a use at an abstract type: a call of bit_not at τ is read as
  /// ~e at τ ([bitwise.operations.not]: operator()(x) returns ~x).
  std::optional<std::string> useKey(const Expr* e) {
    if (const auto b = bitNotCall(e->IgnoreParenImpCasts()); b && b->exact) return "un:~";
    return shapeKey(e);
  }

  /// A use at an abstract type: an operator or a call that the constraints
  /// name (T-Req, T-Conv), with convertible_to only under its cast.
  void abstractUse(const Expr* e, Scope& s, bool underCast) {
    const std::optional<std::string> key = useKey(e);
    bool found = false, foundSame = false;
    if (key)
      for (const Named& n : s.named)
        if (n.key == *key) {
          found = true;
          foundSame = foundSame || n.same;
        }
    if (!found && bitNotCall(e))
      return refuse(e->getBeginLoc(),
                    "the code equivalent to this call of std::bit_not<" +
                        bitNotCall(e)->tau.getAsString() +
                        "> ([bitwise.operations.not]), ~e at " + bitNotCall(e)->tau.getAsString() +
                        ", uses ~ at a type whose constraints do not name it (un:~)", kAbs2a);
    if (!found)
      return refuse(e->getBeginLoc(),
                    "a use at an abstract type that no constraint names (" +
                        key.value_or(kindName(e)) + ")", kAbs2a);
    if (!foundSame && !underCast)
      refuse(e->getBeginLoc(), "a result required with convertible_to used without its cast",
             kCCast);
  }

  // ----- the constraints by the rules, at closed types (partly) -------------

  enum class Tri { False, True, Unknown };

  /// τ under [σ̄/ᾱ] for the template parameters of depth 0, where the result
  /// is closed; null otherwise.
  QualType subst(QualType t, const std::vector<QualType>& a) const {
    QualType u = t.getNonReferenceType().getUnqualifiedType();
    if (const auto* tt = u->getAs<TemplateTypeParmType>()) {
      if (tt->getDepth() == 0 && tt->getIndex() < a.size() && !a[tt->getIndex()].isNull())
        return a[tt->getIndex()].getCanonicalType();
      return {};
    }
    if (u->isDependentType()) return {};
    return u.getCanonicalType();
  }

  QualType promoted(QualType t) const {
    return ctx.isPromotableIntegerType(t) ? ctx.getPromotedIntegerType(t) : t;
  }

  /// The common type of two integral operands by the usual arithmetic
  /// conversions ([expr.arith.conv]/1.5), for operands whose types Clang
  /// has not converted (a type the rules give a dependent operand).
  QualType arithCommon(QualType a, QualType b) const {
    a = promoted(stripped(a));
    b = promoted(stripped(b));
    if (ctx.hasSameType(a, b)) return a;
    const bool ua = a->isUnsignedIntegerType(), ub = b->isUnsignedIntegerType();
    if (ua == ub) return ctx.getIntegerTypeOrder(a, b) >= 0 ? a : b;
    const QualType u = ua ? a : b, s = ua ? b : a;
    if (ctx.getIntegerTypeOrder(u, s) >= 0) return u;
    if (ctx.getIntWidth(s) > ctx.getIntWidth(u)) return s;
    return ctx.getCorrespondingUnsignedType(s);
  }

  /// The result type of an operator of tab:bits at closed atoms; null where
  /// the table has no signature; `unknown` where this check cannot say.
  QualType opResult(const std::string& key, const std::vector<QualType>& ts, bool& unknown) const {
    const std::string op = key.substr(key.find(':') + 1);
    std::vector<AK> k;
    for (const QualType& t : ts) k.push_back(atomKind(t));
    for (AK x : k)
      if (x == AK::None) { unknown = true; return {}; }
    if (ts.size() == 1) {
      if ((op == "~" || op == "+") && integral(k[0])) return promoted(ts[0]);
      if (op == "~" && k[0] == AK::Byte) return ts[0];
      if (op == "-" && k[0] == AK::UWide) return ts[0];
      if (op == "!" && k[0] == AK::Bool) return ctx.BoolTy;
      return {};
    }
    if (ts.size() != 2) { unknown = true; return {}; }
    static const std::set<std::string> cmp = {"==", "!=", "<", "<=", ">", ">="};
    if (cmp.count(op)) {
      if ((k[0] == AK::Byte && k[1] == AK::Byte) ||
          ((integral(k[0]) || k[0] == AK::Bool) && (integral(k[1]) || k[1] == AK::Bool)))
        return ctx.BoolTy;
      return {};
    }
    if (op == "&" || op == "|" || op == "^") {
      if (k[0] == AK::Byte && k[1] == AK::Byte) return ts[0];
      if (integral(k[0]) && integral(k[1])) {
        if (promoted(ts[0]) == promoted(ts[1])) return promoted(ts[0]);
        unknown = true;
      }
      return {};
    }
    if (op == "&&" || op == "||") return k[0] == AK::Bool && k[1] == AK::Bool ? ctx.BoolTy : QualType();
    if (op == "+" || op == "-" || op == "*" || op == "/" || op == "%") {
      if (k[0] == AK::UWide && k[1] == AK::UWide) {
        if (ts[0] == ts[1]) return ts[0];
        unknown = true;
      }
      return {};
    }
    unknown = true;
    return {};
  }

  /// Whether Δ ⊩ Q at closed types by the rules (Q-Concept, Q-Req, Q-Conv):
  /// decided for concepts and for required operators at atoms; a required
  /// call is not decided.
  Tri holds(const Expr* q, const std::vector<QualType>& a, int depth = 0) {
    if (depth > 16) return Tri::Unknown;
    q = q->IgnoreParenImpCasts();
    if (const auto* b = dyn_cast<BinaryOperator>(q); b && b->getOpcode() == BO_LAnd) {
      const Tri l = holds(b->getLHS(), a, depth), r = holds(b->getRHS(), a, depth);
      if (l == Tri::False || r == Tri::False) return Tri::False;
      return l == Tri::True && r == Tri::True ? Tri::True : Tri::Unknown;
    }
    if (const auto* cs = dyn_cast<ConceptSpecializationExpr>(q)) {
      const ConceptDecl* c = cs->getNamedConcept();
      if (libraryConcept(c)) return Tri::True;
      if (!program(c)) return Tri::Unknown;
      std::vector<QualType> inner;
      if (!cs->getTemplateArgsAsWritten()) return Tri::Unknown;
      for (const TemplateArgumentLoc& t : cs->getTemplateArgsAsWritten()->arguments()) {
        if (t.getArgument().getKind() != TemplateArgument::Type) return Tri::Unknown;
        QualType u = subst(t.getArgument().getAsType(), a);
        if (u.isNull()) return Tri::Unknown;
        inner.push_back(u);
      }
      return holds(c->getConstraintExpr(), inner, depth + 1);
    }
    if (const auto* re = dyn_cast<RequiresExpr>(q)) {
      std::vector<QualType> pt;
      for (const ParmVarDecl* p : re->getLocalParameters()) {
        QualType u = subst(p->getType(), a);
        if (u.isNull()) return Tri::Unknown;
        pt.push_back(u);
      }
      Tri all = Tri::True;
      for (const concepts::Requirement* r : re->getRequirements()) {
        const auto* er = dyn_cast<concepts::ExprRequirement>(r);
        if (!er || er->isExprSubstitutionFailure()) return Tri::Unknown;
        const auto key = shapeKey(er->getExpr());
        if (!key || (key->rfind("un:", 0) != 0 && key->rfind("bin:", 0) != 0)) {
          all = Tri::Unknown;
          continue;
        }
        const auto& rt = er->getReturnTypeRequirement();
        bool same = true;
        if (!rt.isTypeConstraint() ||
            !requiredResult(llvm::dyn_cast_or_null<ConceptDecl>(rt.getTypeConstraint()->getNamedConcept()), same))
          return Tri::Unknown;
        const auto* args = rt.getTypeConstraint()->getTemplateArgsAsWritten();
        if (!args || args->NumTemplateArgs != 1) return Tri::Unknown;
        const QualType want = subst(args->getTemplateArgs()[0].getArgument().getAsType(), a);
        if (want.isNull()) return Tri::Unknown;
        bool unknown = false;
        const QualType got = opResult(*key, pt, unknown);
        if (unknown) { all = Tri::Unknown; continue; }
        if (got.isNull()) return Tri::False;
        const bool ok = same ? got == want
                             : (got == want || ((integral(atomKind(got)) || atomKind(got) == AK::Bool) &&
                                                (integral(atomKind(want)) || atomKind(want) == AK::Bool)));
        if (!ok) return Tri::False;
      }
      return all;
    }
    return Tri::Unknown;
  }

  /// At a call that the standard resolves to an instance of a constrained
  /// template, the standard says the constraints hold: so must the rules.
  void satisfied(const FunctionDecl* f, SourceLocation at) {
    const FunctionTemplateDecl* pt = f->getPrimaryTemplate();
    if (!pt) return;
    const TemplateArgumentList* targs = f->getTemplateSpecializationArgs();
    std::vector<QualType> as;
    for (const TemplateArgument& t : targs->asArray())
      as.push_back(t.getKind() == TemplateArgument::Type ? t.getAsType() : QualType());
    std::vector<const Expr*> qs;
    header(pt->getTemplateParameters(), qs, /*report=*/false);
    if (const Expr* tr = pt->getTemplatedDecl()->getTrailingRequiresClause().ConstraintExpr)
      conjuncts(tr, qs);
    for (const Expr* q : qs)
      if (holds(q, as) == Tri::False)
        refuse(at, "the standard selects " + f->getQualifiedNameAsString() +
                       " here, whose constraints the rules do not derive at its arguments", kCSat);
  }

  /// The type T-Req gives a use at an abstract type where its requirement
  /// states a closed type with same_as (`{ a < b } -> same_as<bool>`).
  std::optional<QualType> requiredType(const Expr* e, const Scope& s) {
    const std::optional<std::string> key = useKey(e->IgnoreParenImpCasts());
    if (!key) return std::nullopt;
    for (const Named& n : s.named)
      if (n.key == *key && n.same && !n.qt.isNull() && !n.qt->isDependentType()) return n.qt;
    return std::nullopt;
  }
  /// The type an operand has by the rules, where that is a closed type: its
  /// own, or the one T-Req gives it.
  std::optional<QualType> closedType(const Expr* e, const Scope& s) {
    if (!e->isTypeDependent()) return e->getType();
    return requiredType(e, s);
  }

  void args(const CallExpr* c, Scope& s, const Guards& g) {
    for (const Expr* a : c->arguments()) expr(a, s, g);
  }

  /// A call by name of a function of the program, defined before.
  void callee(const FunctionDecl* f, SourceLocation at, Scope& s) {
    const FunctionDecl* def = f;
    const Decl* whole = f;
    if (const FunctionTemplateDecl* pt = f->getPrimaryTemplate()) {
      def = pt->getTemplatedDecl();
      whole = pt;
    }
    if (!program(def))
      return refuse(at, "not a form of FJlt: a call of " + f->getQualifiedNameAsString() +
                            ", which is not a function of the program");
    if (whole == s.def || def == s.def)
      return refuse(at, "a call of the definition itself", kCBefore);
    if (!before(whole, s.def)) refuse(at, "a call of " + f->getQualifiedNameAsString(), kCBefore);
  }

  /// Template arguments written at a call (tab:sugar): they are the ones
  /// that deduction gives, checked where a parameter is written as α.
  void explicitArgs(const DeclRefExpr* dr, const CallExpr* c) {
    const auto* f = dyn_cast<FunctionDecl>(dr->getDecl());
    if (!f || !f->getPrimaryTemplate()) return;
    const FunctionDecl* pattern = f->getPrimaryTemplate()->getTemplatedDecl();
    const TemplateArgumentList* as = f->getTemplateSpecializationArgs();
    for (unsigned k = 0; k < pattern->getNumParams() && k < c->getNumArgs(); ++k) {
      QualType pt = pattern->getParamDecl(k)->getType().getNonReferenceType().getUnqualifiedType();
      const auto* tt = pt->getAs<TemplateTypeParmType>();
      if (!tt || tt->getIndex() >= as->size()) continue;
      const QualType written = as->get(tt->getIndex()).getAsType().getCanonicalType();
      const Operand o = operand(c->getArg(k)->IgnoreImplicit());
      const QualType arg = o.e->IgnoreImplicit()->getType().getCanonicalType().getUnqualifiedType();
      if (!o.literal && arg != written)
        refuse(dr->getBeginLoc(), "template arguments written at a call that deduction "
                                  "does not give (tab:sugar)");
    }
  }

  void expr(const Expr* e, Scope& s, const Guards& g, bool underCast = false) {
    if (!e) return;
    // Nodes that Clang inserts and that mean nothing here.
    if (const auto* x = dyn_cast<ConstantExpr>(e)) return expr(x->getSubExpr(), s, g, underCast);
    if (const auto* x = dyn_cast<ExprWithCleanups>(e)) return expr(x->getSubExpr(), s, g, underCast);
    if (const auto* x = dyn_cast<ParenExpr>(e)) return expr(x->getSubExpr(), s, g, underCast);
    if (const auto* x = dyn_cast<MaterializeTemporaryExpr>(e)) return expr(x->getSubExpr(), s, g);
    if (const auto* x = dyn_cast<CXXBindTemporaryExpr>(e)) return expr(x->getSubExpr(), s, g);

    if (const auto* ic = dyn_cast<ImplicitCastExpr>(e)) {
      switch (ic->getCastKind()) {
        case CK_LValueToRValue:  // reading a variable or a field
        case CK_NoOp:            // const added to bind const τ&, or the xvalue of a return
          return expr(ic->getSubExpr(), s, g, underCast);
        case CK_IntegralCast:
        case CK_IntegralToBoolean:
        case CK_BooleanToSignedIntegral:
        case CK_IntegralToFloating: {
          const Operand o = operand(ic);
          if (o.literal) return;
          if (const auto* lit = dyn_cast<IntegerLiteral>(ic->getSubExpr()->IgnoreParens())) {
            if (!fits(lit, ic->getType()))
              refuse(lit->getBeginLoc(), "the literal does not fit " + ic->getType().getAsString(), kCLiteral);
            return;
          }
          // The conversion of a value between integral atoms, read as the
          // cast written: admitted where it does not narrow.
          if (ic->getCastKind() == CK_IntegralCast && sqIntegral(stripped(ic->getSubExpr()->getType())) &&
              sqIntegral(stripped(ic->getType()))) {
            if (widens(ic->getSubExpr()->getType(), ic->getType())) return expr(ic->getSubExpr(), s, g);
            refuse(ic->getBeginLoc(), "an implicit conversion from " +
                                          ic->getSubExpr()->getType().getAsString() + " to " +
                                          ic->getType().getAsString() + " narrows: write static_cast<" +
                                          ic->getType().getAsString() + ">",
                   kCWiden);
            return expr(ic->getSubExpr(), s, g);
          }
          refuse(ic->getBeginLoc(), "an implicit conversion from " +
                                        ic->getSubExpr()->getType().getAsString() + " to " +
                                        ic->getType().getAsString(), kCExact);
          return expr(ic->getSubExpr(), s, g);
        }
        case CK_ArrayToPointerDecay:
          refuse(ic->getBeginLoc(), "an array to pointer conversion", kNyIndex);
          return;
        default:
          refuse(ic->getBeginLoc(), std::string("an implicit conversion (") +
                                        ic->getCastKindName() + ") from " +
                                        ic->getSubExpr()->getType().getAsString() + " to " +
                                        ic->getType().getAsString(), kCExact);
          return expr(ic->getSubExpr(), s, g);
      }
    }

    // c
    if (isa<IntegerLiteral>(e) || isa<CXXBoolLiteralExpr>(e) || isa<CharacterLiteral>(e) ||
        isa<FloatingLiteral>(e))
      return;
    if (const auto* ud = dyn_cast<UserDefinedLiteral>(e)) {
      const auto* op = ud->getDirectCallee();
      const auto* lit = dyn_cast_or_null<IntegerLiteral>(ud->getCookedLiteral());
      if (!op || !literalOperators.count(op) || !lit)
        return notForm(e, "(a user-defined literal other than the reading of tab:sugar)");
      if (!lit->getValue().ule(255))
        refuse(e->getBeginLoc(), "the literal does not fit byte (tab:sugar)", kCLiteral);
      return;
    }

    // x
    if (const auto* dr = dyn_cast<DeclRefExpr>(e)) {
      const ValueDecl* d = dr->getDecl();
      if (const auto* v = dyn_cast<VarDecl>(d)) {
        if (s.vars.count(v)) return;
        if (!v->hasLocalStorage())
          return refuse(e->getBeginLoc(), "a read of the variable " + v->getNameAsString() +
                                              " at namespace scope", kAbsGlobal);
        return refuse(e->getBeginLoc(), "a read of " + v->getNameAsString() + ", not in scope");
      }
      if (isa<FunctionDecl>(d))
        return refuse(e->getBeginLoc(), "not a form of FJlt: a function named as a value", kAbsAddress);
      return notForm(e, std::string("(a reference to a ") + d->getDeclKindName() + ")");
    }

    // e.y and a field read in a call operator
    if (const auto* me = dyn_cast<MemberExpr>(e)) {
      if (me->isArrow() && !(isa<CXXThisExpr>(me->getBase()) &&
                             cast<CXXThisExpr>(me->getBase())->isImplicit()))
        return refuse(e->getBeginLoc(), "not a form of FJlt: ->", kAbsWriteParam);
      const auto* fd = dyn_cast<FieldDecl>(me->getMemberDecl());
      if (!fd) return refuse(e->getBeginLoc(), "not a form of FJlt: a member function", kNyMembers);
      if (const auto* th = dyn_cast<CXXThisExpr>(me->getBase())) {
        if (!th->isImplicit()) return refuse(e->getBeginLoc(), "not a form of FJlt: this", kAbsAddress);
        if (!s.vars.count(fd)) return refuse(e->getBeginLoc(), "a field not of this struct");
        return;
      }
      return expr(me->getBase(), s, g);
    }
    if (const auto* dm = dyn_cast<CXXDependentScopeMemberExpr>(e)) {
      if (dm->isArrow() || dm->isImplicitAccess())
        return notForm(e, "(a member access through this or ->)");
      QualType bt = dm->getBaseType();
      if (const auto* ts = bt->getAs<TemplateSpecializationType>()) {
        const auto* ct = dyn_cast_or_null<ClassTemplateDecl>(ts->getTemplateName().getAsTemplateDecl());
        bool field = false;
        if (ct && program(ct))
          for (const FieldDecl* f : ct->getTemplatedDecl()->fields())
            field = field || f->getDeclName() == dm->getMember();
        if (field) return expr(dm->getBase(), s, g);
      }
      // e.y on a call by name whose definitions return a struct with the
      // field y: T-Use types the call by a definition it sees.
      if (const auto* c = dyn_cast<CallExpr>(dm->getBase()->IgnoreParens()))
        if (const auto* ul = dyn_cast<UnresolvedLookupExpr>(c->getCallee()->IgnoreParenImpCasts())) {
          bool all = ul->getNumDecls() > 0;
          for (const NamedDecl* d : ul->decls()) {
            const Decl* u = d->getUnderlyingDecl();
            const FunctionDecl* f = dyn_cast<FunctionDecl>(u);
            if (const auto* ft = dyn_cast<FunctionTemplateDecl>(u)) f = ft->getTemplatedDecl();
            const CXXRecordDecl* r = f ? f->getReturnType()->getAsCXXRecordDecl() : nullptr;
            bool field = false;
            if (r && program(r))
              for (const FieldDecl* x : r->fields()) field = field || x->getDeclName() == dm->getMember();
            all = all && field;
          }
          if (all) return expr(dm->getBase(), s, g);
        }
      return refuse(e->getBeginLoc(), "a member of a value of abstract type", kAbs2a);
    }

    // ⊖ e
    if (const auto* u = dyn_cast<UnaryOperator>(e)) {
      const UnaryOperatorKind op = u->getOpcode();
      if (op == UO_AddrOf) return refuse(e->getBeginLoc(), "not a form of FJlt: &", kAbsAddress);
      if (op == UO_Deref) return refuse(e->getBeginLoc(), "not a form of FJlt: *", kAbsWriteParam);
      if (u->isIncrementDecrementOp())
        return notForm(e, "(++ and -- only as the increment of the loop)");
      Operand o{u->getSubExpr(), u->getSubExpr()->getType()};
      if (u->getSubExpr()->isTypeDependent()) {
        const std::optional<QualType> t = closedType(u->getSubExpr(), s);
        if (!t) {
          abstractUse(u, s, underCast);
          return expr(u->getSubExpr(), s, g);
        }
        o.type = *t;  // an operator at the atom that a requirement gives (T-Req, then T-Un)
      } else {
        o = operand(u->getSubExpr());
      }
      const AK k = atomKind(o.type);
      bool ok = false;
      if (op == UO_LNot) ok = k == AK::Bool;
      else if (op == UO_Not || op == UO_Plus) ok = integral(k);
      else if (op == UO_Minus) ok = k == AK::UWide;
      if (!ok)
        refuse(e->getBeginLoc(), "the operator " + UnaryOperator::getOpcodeStr(op).str() + " at " +
                                     o.type.getAsString() + " (tab:bits)",
               op == UO_Minus ? kAbsSigned : kCExact);
      return expr(o.e, s, g);
    }

    // e ⊕ e, e ⊘ e
    if (const auto* b = dyn_cast<BinaryOperator>(e)) {
      const BinaryOperatorKind op = b->getOpcode();
      const std::string sp = BinaryOperator::getOpcodeStr(op).str();
      if (b->isAssignmentOp() || b->isCompoundAssignmentOp())
        return notForm(e, "(an assignment inside an expression)");
      if (op == BO_Comma) return notForm(e, "(the comma)");
      if (op == BO_PtrMemD || op == BO_PtrMemI) return notForm(e, "(a pointer to member)", kAbsAddress);
      Operand l{b->getLHS(), b->getLHS()->getType()}, r{b->getRHS(), b->getRHS()->getType()};
      if (b->getLHS()->isTypeDependent() || b->getRHS()->isTypeDependent()) {
        const std::optional<QualType> tl = closedType(b->getLHS(), s), tr = closedType(b->getRHS(), s);
        if (!tl || !tr) {
          abstractUse(b, s, underCast);
          expr(b->getLHS(), s, g);
          return expr(b->getRHS(), s, g);
        }
        l.type = *tl;
        r.type = *tr;
        if (!b->getLHS()->isTypeDependent()) l = operand(b->getLHS());
        if (!b->getRHS()->isTypeDependent()) r = operand(b->getRHS());
      } else {
        l = operand(b->getLHS());
        r = operand(b->getRHS());
      }
      if (op == BO_Cmp) return refuse(e->getBeginLoc(), "<=>: its result is not an atom (tab:bits)");
      // Operands of two integral atoms: the usual arithmetic conversions
      // bring both to a common type ([expr.arith.conv]), read as casts
      // written where they do not narrow, and the table is read there, as
      // the Lean's binTy types an operator at one atom.  Operands of one
      // atom are judged at it (a promotion changes no value).
      if (op != BO_Shl && op != BO_Shr && op != BO_LAnd && op != BO_LOr && sqIntegral(l.type) &&
          sqIntegral(r.type) && !ctx.hasSameType(stripped(l.type), stripped(r.type))) {
        const QualType c = b->getLHS()->isTypeDependent() || b->getRHS()->isTypeDependent()
                               ? arithCommon(l.type, r.type)
                               : stripped(b->getLHS()->getType());
        for (const Operand* o : {&l, &r})
          if (!o->literal && !widens(o->type, c))
            refuse(o->e->getBeginLoc(), "an implicit conversion from " + stripped(o->type).getAsString() +
                                            " to " + c.getAsString() + " narrows: write static_cast<" +
                                            c.getAsString() + ">",
                   kCWiden);
        l.type = r.type = c;
      }
      AK kl = atomKind(l.type), kr = atomKind(r.type);
      const char* row = kCExact;
      bool ok = false;
      if (op == BO_Shl || op == BO_Shr) {
        ok = false;
        row = isa<IntegerLiteral>(r.e->IgnoreParenImpCasts()) ? kNyConstDiv : kAbsDivision;
      } else if (b->isComparisonOp()) {
        ok = (kl == AK::Byte && kr == AK::Byte) ||
             ((integral(kl) || kl == AK::Bool) && (integral(kr) || kr == AK::Bool));
        if (kl == AK::Float || kr == AK::Float) row = "tab:bits: not in FJlt (comparison at a floating type)";
      } else if (op == BO_And || op == BO_Or || op == BO_Xor) {
        ok = integral(kl) && integral(kr);
      } else if (op == BO_LAnd || op == BO_LOr) {
        ok = kl == AK::Bool && kr == AK::Bool;
      } else if (op == BO_Add || op == BO_Sub || op == BO_Mul) {
        ok = kl == AK::UWide && kr == AK::UWide;
        if (!ok) row = kAbsSigned;
      } else if (op == BO_Div || op == BO_Rem) {
        ok = kl == AK::UWide && kr == AK::UWide;
        if (!ok) row = kAbsSigned;
        bool guarded = false;
        for (const Expr* d : g) guarded = guarded || sameExpr(d, b->getRHS());
        if (ok && !guarded)
          refuse(e->getBeginLoc(), "the divisor of " + sp + " is not guarded",
                 isa<IntegerLiteral>(r.e->IgnoreParenImpCasts()) ? kNyConstDiv : kCGuard);
      }
      if (!ok)
        refuse(e->getBeginLoc(), "the operator " + sp + " at " + l.type.getAsString() + " and " +
                                     r.type.getAsString() + " (tab:bits)", row);
      expr(l.e, s, g);
      return expr(r.e, s, g);
    }

    // e ? e : e
    if (const auto* c = dyn_cast<ConditionalOperator>(e)) {
      condition(c->getCond(), s);
      auto [gt, ge] = guards(c->getCond());
      Guards a = g, bb = g;
      a.insert(a.end(), gt.begin(), gt.end());
      bb.insert(bb.end(), ge.begin(), ge.end());
      expr(c->getTrueExpr(), s, a);
      return expr(c->getFalseExpr(), s, bb);
    }

    // static_cast<τ>(e)
    if (const auto* sc = dyn_cast<CXXStaticCastExpr>(e)) {
      const QualType to = sc->getTypeAsWritten();
      type(to, e->getBeginLoc(), s, "the type of a cast");
      const Expr* from = sc->getSubExpr();
      while (const auto* ic = dyn_cast<ImplicitCastExpr>(from))
        if (ic->isPartOfExplicitCast() || ic->getCastKind() == CK_LValueToRValue ||
            ic->getCastKind() == CK_NoOp)
          from = ic->getSubExpr();
        else
          break;
      if (to->isDependentType() || from->isTypeDependent()) {
        const Expr* inner = from->IgnoreParens();
        bool ok = false;
        if (auto key = useKey(inner))
          for (const Named& n : s.named)
            ok = ok || (n.key == *key && !n.same &&
                        n.type == to.getAsString());
        if (!ok && to.getCanonicalType() != from->getType().getCanonicalType())
          refuse(e->getBeginLoc(), "a cast at an abstract type", kCCast);
        return expr(from, s, g, /*underCast=*/true);
      }
      const AK kt = atomKind(to), kf = atomKind(from->getType());
      const bool same = to.getCanonicalType().getUnqualifiedType() ==
                        from->getType().getCanonicalType().getUnqualifiedType();
      const bool intToInt = (integral(kt) || kt == AK::Bool) && (integral(kf) || kf == AK::Bool);
      const bool toByte = kt == AK::Byte && (integral(kf) || kf == AK::Bool);
      if (!same && !intToInt && !toByte)
        refuse(e->getBeginLoc(), "static_cast from " + from->getType().getAsString() + " to " +
                                     to.getAsString(),
               (kf == AK::Float || kt == AK::Float || kf == AK::Byte) ? kNyConv : kCCast);
      return expr(from, s, g);
    }
    if (isa<ExplicitCastExpr>(e) && !isa<CXXFunctionalCastExpr>(e))
      return notForm(e, "(a cast other than static_cast)");

    // τ{ē}, and b{c} read as a constant
    if (const auto* fc = dyn_cast<CXXFunctionalCastExpr>(e)) {
      const auto* il = dyn_cast<InitListExpr>(fc->getSubExpr()->IgnoreImplicit());
      if (!il) return notForm(e, "(a functional cast; τ{e} only)");
      return aggregate(fc->getTypeAsWritten(), il, e->getBeginLoc(), s, g);
    }
    if (const auto* uc = dyn_cast<CXXUnresolvedConstructExpr>(e)) {
      if (!uc->isListInitialization()) return notForm(e, "(a functional cast; τ{e} only)");
      const QualType t = uc->getTypeAsWritten();
      type(t, e->getBeginLoc(), s, "the type of an aggregate");
      if (t->getAs<TemplateTypeParmType>())
        refuse(e->getBeginLoc(), "a value made at an abstract type", kAbs2a);
      for (const Expr* a : uc->arguments()) {
        if (const auto* il = dyn_cast<InitListExpr>(a))
          for (const Expr* x : il->inits()) expr(x, s, g);
        else expr(a, s, g);
      }
      return;
    }
    if (const auto* il = dyn_cast<InitListExpr>(e)) {
      if (il->isTypeDependent()) {
        for (const Expr* x : il->inits()) expr(x, s, g);
        return;
      }
      return notForm(e, "(a braced list without its type; τ{e} only)");
    }
    if (const auto* ce = dyn_cast<CXXConstructExpr>(e)) {
      // A copy or a move of a struct of the grammar: reading the value.
      const CXXConstructorDecl* k = ce->getConstructor();
      if (!isa<CXXTemporaryObjectExpr>(ce) && k && k->isCopyOrMoveConstructor() && k->isImplicit() &&
          ce->getNumArgs() == 1)
        return expr(ce->getArg(0), s, g);
      return notForm(e, "(a constructor call)", kNyMembers);
    }

    // C<τ̄> as a truth value
    if (const auto* cs = dyn_cast<ConceptSpecializationExpr>(e)) {
      const ConceptDecl* c = cs->getNamedConcept();
      if (!libraryConcept(c) && !program(c))
        return refuse(e->getBeginLoc(), "not a form of FJlt: the concept " + c->getQualifiedNameAsString());
      if (program(c) && !before(c, s.def)) refuse(e->getBeginLoc(), "a concept used before its definition", kCBefore);
      if (cs->isValueDependent()) refuse(e->getBeginLoc(), "its arguments", kCClosed);
      else {
        const Tri r = holds(cs, {});
        if (r != Tri::Unknown && (r == Tri::True) != cs->isSatisfied())
          refuse(e->getBeginLoc(), std::string("the standard says ") + c->getNameAsString() +
                                       (cs->isSatisfied() ? " holds" : " does not hold") +
                                       ", the rules say the opposite", kCSat);
      }
      for (const TemplateArgument& a : cs->getTemplateArguments()) templateArg(a, e->getBeginLoc(), s);
      return;
    }

    // e(ē) on an object, and the operators of byte from the library
    if (const auto* oc = dyn_cast<CXXOperatorCallExpr>(e)) {
      const OverloadedOperatorKind op = oc->getOperator();
      if (oc->isTypeDependent() || llvm::any_of(oc->arguments(), [](const Expr* a) { return a->isTypeDependent(); })) {
        if (op == OO_Call) {
          abstractUse(oc, s, underCast);
        } else {
          abstractUse(oc, s, underCast);
        }
        for (const Expr* a : oc->arguments()) expr(a, s, g);
        return;
      }
      const FunctionDecl* f = oc->getDirectCallee();
      if (op == OO_Call) {
        const auto* m = dyn_cast_or_null<CXXMethodDecl>(f);
        const CXXRecordDecl* r = m ? m->getParent() : nullptr;
        if (!r || (!libraryStruct(r) && !program(r)))
          return notForm(e, "(a call of an object that is not a struct of the program)");
        for (const Expr* a : oc->arguments()) expr(a, s, g);
        return;
      }
      if (op == OO_Equal) return notForm(e, "(an assignment inside an expression)");
      if (f && inStd(f) && oc->getNumArgs() <= 2) {
        // The operators of byte ([support.types.byteops]).
        bool byte = true;
        for (const Expr* a : oc->arguments()) byte = byte && isByte(a->getType());
        const bool byteOp = op == OO_Tilde || op == OO_Amp || op == OO_Pipe || op == OO_Caret;
        if (byte && byteOp && (op == OO_Tilde) == (oc->getNumArgs() == 1)) {
          for (const Expr* a : oc->arguments()) expr(a, s, g);
          return;
        }
        if (byte && (op == OO_LessLess || op == OO_GreaterGreater))
          return refuse(e->getBeginLoc(), "a shift at byte", kAbsDivision);
      }
      return notForm(e, std::string("(the operator ") + getOperatorSpelling(op) +
                            " of " + (f ? f->getQualifiedNameAsString() : std::string("?")) + ")");
    }

    // f(ē), e(ē)
    if (const auto* c = dyn_cast<CallExpr>(e)) {
      // std::bit_not<τ>{}(e) at a type parameter τ: sugar, parametric at
      // the use; the code equivalent to it is ~e at τ ([bitwise.operations.not]),
      // judged as ~e is there (T-Req), its result included.
      if (const std::optional<BitNot> b = bitNotCall(c)) {
        if (!b->exact)
          refuse(e->getBeginLoc(), "a call of std::bit_not<" + b->tau.getAsString() +
                                       "> at an argument of type " + b->arg->getType().getAsString() +
                                       ": its conversion to " + b->tau.getAsString() +
                                       " is no use that a constraint names", kAbs2a);
        else {
          readings.push_back({e->getBeginLoc(), "a call of std::bit_not<" + b->tau.getAsString() +
                                                    "> at e read as ~e at " + b->tau.getAsString() +
                                                    ", the code the standard makes equivalent to "
                                                    "the call ([bitwise.operations.not])"});
          abstractUse(c, s, underCast);
        }
        expr(c->getCallee(), s, g);
        return args(c, s, g);
      }
      if (isa<CXXMemberCallExpr>(c)) return notForm(e, "(a member function call)", kNyMembers);
      const Expr* cal = c->getCallee()->IgnoreParens();
      if (const auto* ic = dyn_cast<ImplicitCastExpr>(cal); ic && ic->getCastKind() == CK_FunctionToPointerDecay)
        cal = ic->getSubExpr()->IgnoreParens();
      if (const auto* ul = dyn_cast<UnresolvedLookupExpr>(cal)) {
        bool dependent = false;
        for (const Expr* a : c->arguments()) dependent = dependent || a->isTypeDependent();
        if (dependent && !ul->getQualifier()) refuse(ul->getBeginLoc(), "the call of " + calleeName(ul), kCQualified);
        if (ul->hasExplicitTemplateArgs())
          refuse(ul->getBeginLoc(), "template arguments written at a dependent call (tab:sugar's "
                                    "condition is not checked there)");
        // A required function, or a definition of the program before.
        const std::optional<std::string> key = shapeKey(c);
        bool required = false;
        for (const Named& n : s.named) required = required || (key && n.key == *key);
        if (!required)
          for (const NamedDecl* d : ul->decls()) {
            const Decl* u = d->getUnderlyingDecl();
            const Decl* pattern = u;
            if (const auto* ft = dyn_cast<FunctionTemplateDecl>(u)) pattern = ft->getTemplatedDecl();
            if (!program(pattern))
              refuse(ul->getBeginLoc(), "a call that may reach " +
                                            cast<NamedDecl>(u)->getQualifiedNameAsString() +
                                            ", which is not a function of the program");
            else if (!before(u, s.def) || u == s.def)
              refuse(ul->getBeginLoc(), "the call of " + calleeName(ul), kCBefore);
          }
        return args(c, s, g);
      }
      if (const auto* dr = dyn_cast<DeclRefExpr>(cal)) {
        if (const auto* f = dyn_cast<FunctionDecl>(dr->getDecl())) {
          bool dependent = false;
          for (const Expr* a : c->arguments()) dependent = dependent || a->isTypeDependent();
          if (dependent && !dr->getQualifier())
            refuse(dr->getBeginLoc(), "the call of " + f->getQualifiedNameAsString(), kCQualified);
          callee(f, dr->getBeginLoc(), s);
          if (!dependent) satisfied(f, dr->getBeginLoc());
          if (dr->hasExplicitTemplateArgs()) explicitArgs(dr, c);
          return args(c, s, g);
        }
      }
      if (cal->isTypeDependent()) {
        // e(ē) at an abstract type: a call that the constraints name.
        abstractUse(c, s, underCast);
        expr(cal, s, g);
        return args(c, s, g);
      }
      return notForm(e, "(a call of something other than a function or an object)");
    }

    if (isa<LambdaExpr>(e)) return notForm(e, "", kNySugar);
    if (isa<CXXThrowExpr>(e)) return notForm(e, "", kAbsThrow);
    if (isa<CXXNewExpr>(e) || isa<CXXDeleteExpr>(e)) return notForm(e, "", kNyAlloc);
    if (isa<ArraySubscriptExpr>(e)) return notForm(e, "", kNyIndex);
    if (isa<CXXThisExpr>(e)) return notForm(e, "", kAbsAddress);
    if (isa<UnaryExprOrTypeTraitExpr>(e) || isa<TypeTraitExpr>(e) || isa<CXXTypeidExpr>(e))
      return notForm(e, "(an observation of a type)", e->isValueDependent() ? kAbs2a : nullptr);
    notForm(e, "as an expression");
  }

  void aggregate(QualType t, const InitListExpr* il, SourceLocation l, Scope& s, const Guards& g) {
    const QualType c = t.getCanonicalType();
    const AK k = atomKind(c);
    if (k != AK::None) {
      // b{c}: byte{c} is read as a constant (tab:plugs); another atom
      // written so is read the same way here, which the paper does not say.
      const Expr* x = il->getNumInits() == 1 ? il->getInit(0)->IgnoreImpCasts() : nullptr;
      const auto* lit = dyn_cast_or_null<IntegerLiteral>(x);
      if (!lit) return refuse(l, "not a form of FJlt: " + t.getAsString() + "{...} other than of one literal");
      if (k != AK::Byte)
        readings.push_back({l, t.getAsString() + "{c} read as the constant c of " + t.getAsString() +
                                   " (tab:plugs reads only byte{c} so)"});
      if (!fits(lit, c)) refuse(l, "the literal does not fit " + t.getAsString(), kCLiteral);
      return;
    }
    type(t, l, s, "the type of an aggregate");
    if (const auto* r = c->getAsCXXRecordDecl()) {
      if (libraryStruct(r)) return;
      unsigned n = 0;
      for (const FieldDecl* f : r->fields()) (void)f, ++n;
      if (il->getNumInits() != n)
        refuse(l, "not a form of FJlt: an aggregate with " + std::to_string(il->getNumInits()) +
                      " of its " + std::to_string(n) + " fields");
    }
    for (const Expr* x : il->inits()) expr(x, s, g);
  }

  // ----- obligations (clause 2b, not decided) --------------------------------

  struct Term {
    enum K { Var, Con, App } k;
    std::string name;
    std::vector<Term> args;
    QualType qt{};  // of a Con: the type
  };
  Term term(QualType t, const std::string& tag) {
    t = t.getNonReferenceType().getUnqualifiedType();
    if (const auto* tt = t->getAs<TemplateTypeParmType>())
      return {Term::Var, tag + std::to_string(tt->getIndex()), {}};
    if (const auto* ts = t->getAs<TemplateSpecializationType>()) {
      Term a{Term::App, ts->getTemplateName().getAsTemplateDecl()->getQualifiedNameAsString(), {}};
      for (const TemplateArgument& x : ts->template_arguments())
        a.args.push_back(x.getKind() == TemplateArgument::Type ? term(x.getAsType(), tag)
                                                               : Term{Term::Con, "?", {}});
      return a;
    }
    const QualType c = t.getCanonicalType();
    if (const auto* sp = dyn_cast_or_null<ClassTemplateSpecializationDecl>(c->getAsCXXRecordDecl())) {
      Term a{Term::App, sp->getSpecializedTemplate()->getQualifiedNameAsString(), {}};
      for (const TemplateArgument& x : sp->getTemplateArgs().asArray())
        a.args.push_back(x.getKind() == TemplateArgument::Type ? term(x.getAsType(), tag)
                                                               : Term{Term::Con, "?", {}});
      return a;
    }
    return {Term::Con, c.getAsString(ctx.getPrintingPolicy()), {}, c};
  }
  using Subst = std::map<std::string, Term>;
  Term walk(const Term& t, const Subst& s) {
    if (t.k == Term::Var) {
      auto it = s.find(t.name);
      if (it != s.end()) return walk(it->second, s);
    }
    return t;
  }
  bool unify(const Term& a0, const Term& b0, Subst& s) {
    const Term a = walk(a0, s), b = walk(b0, s);
    if (a.k == Term::Var && b.k == Term::Var && a.name == b.name) return true;
    if (a.k == Term::Var) { s[a.name] = b; return true; }
    if (b.k == Term::Var) { s[b.name] = a; return true; }
    if (a.k != b.k || a.name != b.name || a.args.size() != b.args.size()) return false;
    for (size_t i = 0; i < a.args.size(); ++i)
      if (!unify(a.args[i], b.args[i], s)) return false;
    return true;
  }
  std::string show(const Term& t0, const Subst& s) {
    const Term t = walk(t0, s);
    if (t.args.empty()) return t.name;
    std::string r = t.name + "<";
    for (size_t i = 0; i < t.args.size(); ++i) r += (i ? "," : "") + show(t.args[i], s);
    return r + ">";
  }

  std::string where(const Decl* d) const {
    const PresumedLoc p = sm.getPresumedLoc(d->getLocation());
    return std::to_string(p.getLine()) + ":" + std::to_string(p.getColumn());
  }

  /// The pairs of definitions of one name, of one number of parameters,
  /// whose parameter types unify: there both accept the same argument
  /// types, and the three rows of clause 2b ask of them.
  void listObligations() {
    for (size_t i = 0; i < functions.size(); ++i)
      for (size_t j = i + 1; j < functions.size(); ++j) {
        const FunctionDecl* a = functions[i];
        const FunctionDecl* b = functions[j];
        if (a->getQualifiedNameAsString() != b->getQualifiedNameAsString() ||
            a->getNumParams() != b->getNumParams())
          continue;
        Subst s;
        bool ok = true;
        for (unsigned k = 0; ok && k < a->getNumParams(); ++k)
          ok = unify(term(a->getParamDecl(k)->getType(), "a"), term(b->getParamDecl(k)->getType(), "b"), s);
        if (!ok) continue;
        const std::string ra = show(term(a->getReturnType(), "a"), s);
        const std::string rb = show(term(b->getReturnType(), "b"), s);
        const std::string pair = a->getQualifiedNameAsString() + " at " + where(a) + " and at " +
                                 where(b);
        // Row coherent, tested at the special values of the types both accept.
        const Tested t = atSpecials(a, b, std::vector<bool>(a->getNumParams(), false),
                                    std::vector<QualType>(a->getNumParams()), /*lowest=*/true);
        if (t.differ > 0) {
          refuse(a->getLocation(), pair + ": " + t.first, kCCoherent);
          continue;
        }
        obligations.push_back(pair + ": both accept (" + paramsShown(a, s, "a") +
                              "); rows oneBest, oneType, coherent of tab:kernel-conditions" +
                              (ra == rb ? "" : "; note: result types " + ra + " and " + rb +
                                                   " differ there (row oneType)") +
                              "; " + t.note());
      }
  }
  std::string paramsShown(const FunctionDecl* f, const Subst& s, const std::string& tag) {
    std::string r;
    for (unsigned k = 0; k < f->getNumParams(); ++k)
      r += (k ? ", " : "") + show(term(f->getParamDecl(k)->getType(), tag), s);
    return r;
  }

  // ----- clause 2b at a converted argument (row coherentSq) ------------------
  //
  // As the Lean's `CoherentSq` (Jlt/Instances.lean) asks it: two definitions
  // f and g of one name, as many parameters, related by `SqRel` (at each
  // position the same type, or `ConvAdm`: f at int and g declared at another
  // integral atom, or f at an integral atom that widens to g's, at one
  // position at least); then `ResConv` (the result types equal, or integral
  // atoms with g's at least as wide), decided here; and the square, g at the
  // converted arguments gives f's result converted, decided at the calls of
  // f written in the file at literals that g represents, and listed as an
  // obligation for every other value.

  /// The Lean's `integral`: bool, the character and the integer types; not
  /// byte, not a floating type.
  static bool sqIntegral(QualType t) {
    if (t.isNull()) return false;
    const AK k = atomKind(t);
    return k == AK::Bool || integral(k);
  }
  /// The width in bits of an integral atom on the target; bool has two values.
  unsigned width(QualType t) const { return t->isBooleanType() ? 1 : ctx.getIntWidth(t); }
  static QualType stripped(QualType t) {
    return t.getNonReferenceType().getCanonicalType().getUnqualifiedType();
  }
  bool isInt(QualType t) const { return ctx.hasSameType(stripped(t), ctx.IntTy); }
  /// The Lean's `Atoms.Widens`: a and b are integral atoms and every value of
  /// a is a value of b on the target, so the conversion from a to b does not
  /// narrow ([dcl.init.list]/7.4).  bool is an integer type with the values
  /// 0 and 1 ([basic.fundamental]/11): it widens to every integral atom, and
  /// nothing but bool widens to bool.
  bool widens(QualType a, QualType b) const {
    a = stripped(a);
    b = stripped(b);
    if (!sqIntegral(a) || !sqIntegral(b)) return false;
    if (ctx.hasSameType(a, b) || a->isBooleanType()) return true;
    if (b->isBooleanType()) return false;
    const unsigned wa = width(a), wb = width(b);
    const bool ua = a->isUnsignedIntegerType(), ub = b->isUnsignedIntegerType();
    if (ua == ub) return wa <= wb;
    return ua && wa < wb;
  }
  /// The Lean's `Atoms.ConvAdm`: a converted literal (a is int, b another
  /// integral atom), or a value that widens.
  bool convAdm(QualType a, QualType b) const {
    a = stripped(a);
    b = stripped(b);
    if (ctx.hasSameType(a, b)) return false;
    return (isInt(a) && sqIntegral(b)) || widens(a, b);
  }
  /// The type t represents the integer v.
  bool represents(QualType t, const llvm::APSInt& v) const {
    if (t->isBooleanType()) return v == 0 || v == 1;
    const unsigned w = width(t);
    const bool u = t->isUnsignedIntegerOrEnumerationType();
    return llvm::APSInt::compareValues(v, llvm::APSInt::getMinValue(w, u)) >= 0 &&
           llvm::APSInt::compareValues(v, llvm::APSInt::getMaxValue(w, u)) <= 0;
  }

  /// f and g, related at the positions conv, with the substitution s of
  /// their type parameters ("a" f's, "b" g's); at a position of conv, from
  /// is f's type there (int where a type parameter of f stands at int).
  struct Square {
    const FunctionDecl* f;
    const FunctionDecl* g;
    std::vector<bool> conv;
    Subst s;
    std::vector<QualType> from;
  };

  /// The ways `SqRel` relates f to g, at each position of conv by
  /// `ConvAdm`: f at int and g declared at another integral atom (a
  /// literal), or f at an integral atom that widens to g's.  A type
  /// parameter of f stands at int where it converts (its instance at int),
  /// and each instance of f in the tree at an atom that widens is related
  /// too (a deduced parameter converts nothing: the instance is at the
  /// argument's type); one of g converts nothing.
  std::vector<Square> related(const FunctionDecl* f, const FunctionDecl* g) {
    std::vector<Square> out = relatedAs(f, g, nullptr);
    if (const FunctionTemplateDecl* ft = f->getDescribedFunctionTemplate())
      for (const FunctionDecl* fi : ft->specializations())
        for (Square& q : relatedAs(fi, g, f)) out.push_back(std::move(q));
    return out;
  }
  /// The squares of f (a definition, or with pattern an instance of the
  /// template pattern) and g.  Of an instance only those where a position at
  /// which the pattern has a type parameter converts from another type than
  /// int: the others are the pattern's own squares.
  std::vector<Square> relatedAs(const FunctionDecl* f, const FunctionDecl* g,
                                const FunctionDecl* pattern) {
    std::vector<Square> out;
    const unsigned n = f->getNumParams();
    if (pattern && pattern->getNumParams() != n) return out;
    std::vector<unsigned> cand;
    std::vector<Term> tf, tg;
    std::vector<QualType> from(n);
    for (unsigned k = 0; k < n; ++k) {
      const QualType pf = f->getParamDecl(k)->getType(), pg = g->getParamDecl(k)->getType();
      tf.push_back(term(pf, "a"));
      tg.push_back(term(pg, "b"));
      if (tg[k].k != Term::Con || !sqIntegral(stripped(pg))) continue;
      if (tf[k].k == Term::Var) {
        if (isInt(pg)) continue;
        from[k] = ctx.IntTy;
      } else if (tf[k].k == Term::Con && sqIntegral(stripped(pf)) && convAdm(pf, pg)) {
        from[k] = stripped(pf);
      } else {
        continue;
      }
      cand.push_back(k);
    }
    if (cand.empty() || cand.size() > 12) return out;
    for (unsigned m = 1; m < (1u << cand.size()); ++m) {
      std::vector<bool> conv(n, false);
      bool fresh = !pattern;
      for (unsigned i = 0; i < cand.size(); ++i)
        if (m & (1u << i)) {
          conv[cand[i]] = true;
          fresh = fresh || (term(pattern->getParamDecl(cand[i])->getType(), "a").k == Term::Var &&
                            !isInt(from[cand[i]]));
        }
      if (!fresh) continue;
      Subst s;
      bool ok = true;
      std::vector<QualType> fr(n);
      for (unsigned k = 0; ok && k < n; ++k) {
        if (!conv[k]) {
          ok = unify(tf[k], tg[k], s);
          continue;
        }
        fr[k] = from[k];
        ok = unify(tf[k], Term{Term::Con, from[k].getAsString(ctx.getPrintingPolicy()), {}, from[k]}, s);
      }
      if (ok) out.push_back({f, g, conv, s, fr});
    }
    return out;
  }

  /// `ResConv`, decided on the result types at the square's substitution.
  bool resConv(const Square& q, std::string& why) {
    const Term a = walk(term(q.f->getReturnType(), "a"), q.s);
    const Term b = walk(term(q.g->getReturnType(), "b"), q.s);
    const std::string ra = show(a, q.s), rb = show(b, q.s);
    if (ra == rb) return true;
    if (a.k == Term::Con && b.k == Term::Con && a.args.empty() && b.args.empty() &&
        sqIntegral(a.qt) && sqIntegral(b.qt)) {
      if (width(a.qt) <= width(b.qt)) return true;
      why = "the conversion of the result from " + ra + " to " + rb +
            " is to a narrower type, and is not injective";
      return false;
    }
    why = "the result types " + ra + " and " + rb + " are neither equal nor two integral atoms";
    return false;
  }

  /// A literal, under the unary operators -, + and ~, implicit casts and
  /// parentheses; the expression of int that stands there.
  static const Expr* literalShaped(const Expr* e) {
    e = e->IgnoreImplicit()->IgnoreParenImpCasts();
    const Expr* x = e;
    while (const auto* u = dyn_cast<UnaryOperator>(x)) {
      if (u->getOpcode() != UO_Minus && u->getOpcode() != UO_Plus && u->getOpcode() != UO_Not)
        return nullptr;
      x = u->getSubExpr()->IgnoreParenImpCasts();
    }
    return isa<IntegerLiteral>(x) ? e : nullptr;
  }

  std::string text(const Expr* e) const {
    return Lexer::getSourceText(CharSourceRange::getTokenRange(e->getSourceRange()), sm,
                                ctx.getLangOpts())
        .str();
  }

  /// The value of a definition of the shape `return e;` at the arguments,
  /// by Clang's constant evaluator (Expr::EvaluateWithSubstitution).
  std::optional<APValue> evalReturn(const FunctionDecl* fn, ArrayRef<const Expr*> args,
                                    std::string& why) {
    const FunctionDecl* def = nullptr;
    if (!fn->hasBody(def) || !def) {
      why = "the definition at " + where(fn) + " has no body in the tree";
      return std::nullopt;
    }
    const auto* cs = dyn_cast_or_null<CompoundStmt>(def->getBody());
    const auto* r = cs && cs->size() == 1 ? dyn_cast<ReturnStmt>(cs->body_front()) : nullptr;
    if (!r || !r->getRetValue()) {
      why = "the body at " + where(def) + " is not of the form return e;";
      return std::nullopt;
    }
    APValue v;
    if (!r->getRetValue()->EvaluateWithSubstitution(v, ctx, def, args)) {
      why = "the constant evaluator gives no value for the body at " + where(def);
      return std::nullopt;
    }
    return v;
  }

  /// The outcome of the square at one call.
  struct Use {
    std::string text;
    int state;  // 0 agrees, 1 differs, 2 not evaluated
    std::string why;
  };

  /// The square at the call c, if c is a call of the square's f at
  /// literals (of f's type at each converted position) that g represents.
  std::optional<Use> squareAt(const Square& q, const CallExpr* c) {
    const FunctionDecl* cf = c->getDirectCallee();
    if (const FunctionTemplateDecl* ft = q.f->getDescribedFunctionTemplate()) {
      if (!cf->getPrimaryTemplate() ||
          cf->getPrimaryTemplate()->getCanonicalDecl() != ft->getCanonicalDecl())
        return std::nullopt;
    } else if (cf->getCanonicalDecl() != q.f->getCanonicalDecl()) {
      return std::nullopt;
    }
    const unsigned n = q.f->getNumParams();
    if (cf->getNumParams() != n || c->getNumArgs() != n) return std::nullopt;
    Use u{text(c), 2, ""};
    // The instance of g: its type parameters from the call's argument types.
    Subst sg;
    std::vector<llvm::APSInt> vals(n);
    for (unsigned k = 0; k < n; ++k) {
      const QualType pc = cf->getParamDecl(k)->getType();
      if (q.conv[k]) {
        if (!ctx.hasSameType(stripped(pc), q.from[k])) return std::nullopt;  // another instance of f
        const Expr* lit = literalShaped(c->getArg(k));
        if (!lit) return std::nullopt;  // no literal there: not a literal use
        Expr::EvalResult res;
        if (!lit->EvaluateAsInt(res, ctx)) return std::nullopt;
        vals[k] = res.Val.getInt();
        if (!represents(stripped(q.g->getParamDecl(k)->getType()), vals[k])) return std::nullopt;
      } else if (!unify(term(pc, "c"), term(q.g->getParamDecl(k)->getType(), "b"), sg)) {
        return std::nullopt;  // another instance of f, not related so
      }
    }
    const FunctionDecl* gi = q.g;
    if (const FunctionTemplateDecl* gt = q.g->getDescribedFunctionTemplate()) {
      llvm::SmallVector<TemplateArgument, 4> targs;
      for (const NamedDecl* p : *gt->getTemplateParameters()) {
        const auto* tp = dyn_cast<TemplateTypeParmDecl>(p);
        const Term t = tp ? walk(Term{Term::Var, "b" + std::to_string(tp->getIndex()), {}}, sg)
                          : Term{Term::Var, "?", {}};
        if (t.k != Term::Con || t.qt.isNull()) {
          u.why = "the instance of the definition at " + where(q.g) + " is not determined";
          return u;
        }
        targs.push_back(TemplateArgument(t.qt));
      }
      void* pos = nullptr;
      gi = const_cast<FunctionTemplateDecl*>(gt)->findSpecialization(targs, pos);
      if (!gi) {
        u.why = "the instance of the definition at " + where(q.g) + " does not exist in the tree";
        return u;
      }
    }
    // The arguments of g: the literals converted, the others as written.
    std::vector<const Expr*> af, ag;
    for (unsigned k = 0; k < n; ++k) {
      af.push_back(c->getArg(k));
      const QualType pg = gi->getParamDecl(k)->getType();
      if (!q.conv[k]) {
        if (pg->isReferenceType() != cf->getParamDecl(k)->getType()->isReferenceType()) {
          u.why = "a parameter is passed by value in one definition and by reference in the other";
          return u;
        }
        ag.push_back(c->getArg(k));
        continue;
      }
      ag.push_back(argAt(pg, vals[k], c->getArg(k)->getBeginLoc()));
    }
    const Compared o = compare(cf, af, gi, ag);
    u.why = o.why;
    u.state = o.state;
    if (o.state == 1)
      u.why = "at the call " + u.text + " the definition at " + where(q.f) + " gives " + o.vf +
              ", and the one at " + where(q.g) + " at the converted arguments gives " + o.vg +
              ", not " + o.d;
    return u;
  }

  /// A constant of the parameter type `param` with the value v, as an
  /// argument: a literal of the type (true or false at bool), materialised
  /// where the parameter is a reference.  Not program text: v may be
  /// negative at a signed type.
  Expr* argAt(QualType param, const llvm::APSInt& v, SourceLocation l) {
    const QualType t = stripped(param);
    Expr* lit;
    if (t->isBooleanType())
      lit = new (ctx) CXXBoolLiteralExpr(!v.isZero(), t, l);
    else
      lit = IntegerLiteral::Create(ctx, v.extOrTrunc(width(t)), t, l);
    if (param->isReferenceType())
      lit = new (ctx) MaterializeTemporaryExpr(param.getNonReferenceType(), lit, true);
    return lit;
  }

  /// Two definitions evaluated at their arguments, the first's value
  /// converted to the second's result type (the conversion d of the square;
  /// at equal result types, none).
  struct Compared {
    int state;  // 0 agrees, 1 differs, 2 not evaluated
    std::string why, vf, vg, d;
  };
  Compared compare(const FunctionDecl* fi, ArrayRef<const Expr*> af, const FunctionDecl* gi,
                   ArrayRef<const Expr*> ag) {
    Compared o{2, "", "", "", ""};
    const std::optional<APValue> vf = evalReturn(fi, af, o.why);
    if (!vf) return o;
    const std::optional<APValue> vg = evalReturn(gi, ag, o.why);
    if (!vg) return o;
    if (!vf->isInt() || !vg->isInt()) {
      o.why = "the results are not atoms, and are not compared";
      return o;
    }
    const QualType tg = stripped(gi->getReturnType());
    llvm::APSInt d = vf->getInt();
    if (tg->isBooleanType())
      d = llvm::APSInt(llvm::APInt(1, d.isZero() ? 0 : 1), true);
    else if (tg->isIntegerType()) {
      d = d.extOrTrunc(width(tg));
      d.setIsUnsigned(tg->isUnsignedIntegerOrEnumerationType());
    }
    o.vf = llvm::toString(vf->getInt(), 10);
    o.vg = llvm::toString(vg->getInt(), 10);
    o.d = llvm::toString(d, 10);
    o.state = llvm::APSInt::isSameValue(d, vg->getInt()) ? 0 : 1;
    return o;
  }

  // ----- clause 2b at special values (a test) --------------------------------
  //
  // Each pair of definitions that a row of coherence asks about is evaluated
  // at special values of its parameter types, whether or not the file calls
  // it: at an integral atom 0, 1, the largest value less one and the largest.
  // At a position where a literal is converted (row coherentSq, f at int, g
  // at an atom that int does not widen to) the largest is also an int, as a
  // literal is (127 at signed char, 2147483647 at unsigned), and no value is
  // negative.  At a position where a value widens (f at a, g at b, every
  // value of a a value of b) the domain is every value of a: its special
  // values, and the least value of a signed a and the one after it.  At the
  // row coherent the least value of a signed type is added.  The argument is
  // a constant of the tree, not program text.  The instances compared are
  // those the tree defines.

  static constexpr size_t kMaxTuples = 256;

  /// The special values of the integral atom t, at t's width and signedness;
  /// at most `cap` where one is given; with `lowest`, the least value of a
  /// signed type.
  std::vector<llvm::APSInt> specials(QualType t, const std::optional<llvm::APSInt>& cap,
                                     bool lowest, bool lowestPlusOne = false) const {
    if (t->isBooleanType())
      return {llvm::APSInt(llvm::APInt(1, 0), true), llvm::APSInt(llvm::APInt(1, 1), true)};
    const unsigned w = width(t);
    const bool u = t->isUnsignedIntegerOrEnumerationType();
    llvm::APSInt max = llvm::APSInt::getMaxValue(w, u);
    if (cap && llvm::APSInt::compareValues(*cap, max) < 0) {
      max = cap->extOrTrunc(w);
      max.setIsUnsigned(u);
    }
    const llvm::APSInt one(llvm::APInt(w, 1), u);
    std::vector<llvm::APSInt> out;
    if (lowest && !u) out.push_back(llvm::APSInt::getMinValue(w, false));
    if (lowestPlusOne && !u) out.push_back(llvm::APSInt::getMinValue(w, false) + one);
    for (const llvm::APSInt& v : {llvm::APSInt(llvm::APInt(w, 0), u), one, max - one, max}) {
      bool seen = false;
      for (const llvm::APSInt& x : out) seen = seen || llvm::APSInt::isSameValue(x, v);
      if (!seen) out.push_back(v);
    }
    return out;
  }

  /// The instances of f and g that the tree defines and that the row asks
  /// about: at the positions conv f's at the type from and g's declared at
  /// another integral atom, elsewhere both at the same types.
  std::vector<std::pair<const FunctionDecl*, const FunctionDecl*>> instances(
      const FunctionDecl* f, const FunctionDecl* g, const std::vector<bool>& conv,
      const std::vector<QualType>& from, std::string& why) {
    std::vector<std::pair<const FunctionDecl*, const FunctionDecl*>> out;
    std::vector<const FunctionDecl*> fs;
    if (const FunctionTemplateDecl* ft = f->getDescribedFunctionTemplate()) {
      for (const FunctionDecl* sp : ft->specializations()) fs.push_back(sp);
      if (fs.empty()) why = "the template at " + where(f) + " has no instance in the tree";
    } else {
      fs.push_back(f);
    }
    const unsigned n = f->getNumParams();
    for (const FunctionDecl* fi : fs) {
      if (fi->getNumParams() != n) continue;
      Subst sg;
      bool ok = true;
      for (unsigned k = 0; ok && k < n; ++k) {
        const QualType pf = fi->getParamDecl(k)->getType();
        ok = conv[k] ? ctx.hasSameType(stripped(pf), from[k])
                     : unify(term(pf, "c"), term(g->getParamDecl(k)->getType(), "b"), sg);
      }
      if (!ok) continue;  // an instance of f that the row does not relate to g
      const FunctionDecl* gi = g;
      if (const FunctionTemplateDecl* gt = g->getDescribedFunctionTemplate()) {
        llvm::SmallVector<TemplateArgument, 4> targs;
        for (const NamedDecl* p : *gt->getTemplateParameters()) {
          const auto* tp = dyn_cast<TemplateTypeParmDecl>(p);
          const Term t = tp ? walk(Term{Term::Var, "b" + std::to_string(tp->getIndex()), {}}, sg)
                            : Term{Term::Var, "?", {}};
          if (t.k != Term::Con || t.qt.isNull()) {
            ok = false;
            break;
          }
          targs.push_back(TemplateArgument(t.qt));
        }
        void* pos = nullptr;
        gi = ok ? const_cast<FunctionTemplateDecl*>(gt)->findSpecialization(targs, pos) : nullptr;
        if (!gi) {
          why = "the instance of the definition at " + where(g) + " is not determined or not in the tree";
          continue;
        }
      }
      out.push_back({fi, gi});
    }
    if (out.empty() && why.empty())
      why = "the tree has no instance of the definition at " + where(f) +
            " at the types the row relates to the one at " + where(g);
    return out;
  }

  /// The outcome of the test of one pair at its special values.
  struct Tested {
    size_t agree = 0, differ = 0, skipped = 0, total = 0;
    bool truncated = false;
    std::string first;  // the first difference, as a finding
    std::string why;    // why a tuple, or the pair, was not evaluated
    std::vector<std::string> sets;
    std::string note() const {
      if (agree == 0)
        return "not tested at the special values" + (why.empty() ? std::string() : ": " + why);
      std::string r = "agrees at the special values tested, ";
      for (size_t i = 0; i < sets.size(); ++i) r += (i ? "; " : "") + sets[i];
      r += " (" + std::to_string(agree) + " tuples";
      if (skipped) r += ", " + std::to_string(skipped) + " more not evaluated: " + why;
      if (truncated) r += ", the first " + std::to_string(kMaxTuples) + " of their product";
      return r + ")";
    }
  };

  /// The pair f and g at the special values of each position: at the
  /// positions conv f at its type there and g at the converted argument (the
  /// square), elsewhere both at the same value.
  Tested atSpecials(const FunctionDecl* f, const FunctionDecl* g, const std::vector<bool>& conv,
                    const std::vector<QualType>& from, bool lowest) {
    Tested t;
    const unsigned n = f->getNumParams();
    const bool anyConv = std::find(conv.begin(), conv.end(), true) != conv.end();
    const llvm::APSInt intMax = llvm::APSInt::getMaxValue(ctx.getIntWidth(ctx.IntTy), false);
    for (const auto& [fi, gi] : instances(f, g, conv, from, t.why)) {
      if (!anyConv && !ctx.hasSameType(stripped(fi->getReturnType()), stripped(gi->getReturnType()))) {
        t.why = "the result types differ";
        continue;
      }
      std::vector<std::vector<llvm::APSInt>> at(n);
      std::string set;
      bool ok = true;
      for (unsigned k = 0; ok && k < n; ++k) {
        // At a widened position every value of f's type is in the domain;
        // at a converted literal the literals of int that g's type represents.
        const bool wide = conv[k] && widens(from[k], gi->getParamDecl(k)->getType());
        const QualType pt = stripped((conv[k] && !wide ? gi : fi)->getParamDecl(k)->getType());
        if (!sqIntegral(pt)) {
          t.why = "a parameter at " + pt.getAsString(ctx.getPrintingPolicy()) +
                  ", which is no integral atom";
          ok = false;
          break;
        }
        if (wide)
          at[k] = specials(pt, std::nullopt, /*lowest=*/true, /*lowestPlusOne=*/true);
        else
          at[k] = specials(pt, conv[k] ? std::optional<llvm::APSInt>(intMax) : std::nullopt,
                           lowest && !conv[k]);
        set += std::string(k ? ", " : "") + paramName(fi, k) + " in {";
        for (size_t i = 0; i < at[k].size(); ++i) set += (i ? ", " : "") + llvm::toString(at[k][i], 10);
        set += "}";
      }
      if (!ok) continue;
      t.sets.push_back(set);
      // The product of the values, position by position, at most kMaxTuples.
      std::vector<size_t> idx(n, 0);
      for (bool more = true; more;) {
        if (t.total == kMaxTuples) {
          t.truncated = true;
          break;
        }
        ++t.total;
        std::vector<const Expr*> af, ag;
        std::string tuple;
        for (unsigned k = 0; k < n; ++k) {
          const llvm::APSInt& v = at[k][idx[k]];
          af.push_back(argAt(fi->getParamDecl(k)->getType(), v, f->getLocation()));
          ag.push_back(argAt(gi->getParamDecl(k)->getType(), v, g->getLocation()));
          tuple += std::string(k ? ", " : "") + paramName(fi, k) + " = " + llvm::toString(v, 10);
        }
        const Compared o = compare(fi, af, gi, ag);
        if (o.state == 0) {
          ++t.agree;
        } else if (o.state == 1) {
          if (t.differ++ == 0)
            t.first = "at the special values " + tuple + ": the definition at " + where(f) +
                      " gives " + o.vf + ", and the one at " + where(g) +
                      (anyConv ? " at the converted arguments gives " + o.vg + ", not " + o.d
                               : " gives " + o.vg);
        } else if (t.skipped++ == 0) {
          t.why = "at " + tuple + " " + o.why;
        }
        more = false;
        for (unsigned k = n; k-- > 0;) {
          if (++idx[k] < at[k].size()) {
            more = true;
            break;
          }
          idx[k] = 0;
        }
      }
    }
    if (t.differ > 1)
      t.first += "; " + std::to_string(t.differ) + " of the " + std::to_string(t.total) +
                 " tuples tested differ";
    return t;
  }

  static std::string paramName(const FunctionDecl* f, unsigned k) {
    const IdentifierInfo* id = f->getParamDecl(k)->getIdentifier();
    return id ? id->getName().str() : "#" + std::to_string(k + 1);
  }

  void listSquares(const std::vector<const CallExpr*>& calls) {
    for (const FunctionDecl* f : functions)
      for (const FunctionDecl* g : functions) {
        if (f == g || f->getQualifiedNameAsString() != g->getQualifiedNameAsString() ||
            f->getNumParams() != g->getNumParams())
          continue;
        for (const Square& q : related(f, g)) {
          const std::string name = f->getQualifiedNameAsString();
          const std::string pair = name + " at " + where(q.f) + " and at " + where(q.g) + ", at (" +
                                   paramsShown(q.f, q.s, "a") + ") and at (" +
                                   paramsShown(q.g, q.s, "b") + ")";
          std::string why;
          if (!resConv(q, why)) {
            refuse(f->getLocation(), pair + ": " + why, kCSquare);
            continue;
          }
          std::vector<std::string> agrees, open;
          std::set<std::string> seen;
          bool differs = false;
          for (const CallExpr* c : calls) {
            const std::optional<Use> u = squareAt(q, c);
            if (!u || !seen.insert(u->text + "\n" + std::to_string(u->state) + u->why).second) continue;
            if (u->state == 1) {
              refuse(c->getBeginLoc(), pair + ": " + u->why, kCSquare);
              differs = true;
            } else if (u->state == 0) {
              agrees.push_back(u->text);
            } else {
              open.push_back("at " + u->text + ": " + u->why);
            }
          }
          if (differs) continue;
          const Tested t = atSpecials(q.f, q.g, q.conv, q.from, /*lowest=*/false);
          if (t.differ > 0) {
            refuse(f->getLocation(), pair + ": " + t.first, kCSquare);
            continue;
          }
          std::string note;
          if (!agrees.empty()) {
            note = "agrees at the literals used:";
            for (size_t i = 0; i < agrees.size(); ++i) note += (i ? ", " : " ") + agrees[i];
          }
          for (const std::string& o : open) note += (note.empty() ? "not evaluated " : "; not evaluated ") + o;
          if (note.empty()) note = "no call at a literal that the second represents";
          obligations.push_back(pair + ": the second at the converted arguments gives the "
                                       "result of the first, converted; row coherentSq of "
                                       "tab:kernel-conditions; " + note + "; " + t.note());
        }
      }
  }
};

// ---------------------------------------------------------------------------
// the action
// ---------------------------------------------------------------------------

int worst = 0;

class Consumer : public ASTConsumer {
 public:
  explicit Consumer(CompilerInstance& ci) : ci(ci) {}
  void HandleTranslationUnit(ASTContext& ctx) override {
    const SourceManager& sm = ctx.getSourceManager();
    const OptionalFileEntryRef main = sm.getFileEntryRefForID(sm.getMainFileID());
    const std::string file = main ? main->getName().str() : "?";
    llvm::raw_ostream& os = llvm::outs();
    os << "== fjlt " << file << '\n';
    if (ci.getDiagnostics().hasErrorOccurred()) {
      os << "FJlt: refused (not a program of C++23: the compiler reports an error)\n";
      worst = std::max(worst, 1);
      return;
    }
    Checker c(ctx);
    c.program();
    for (const Finding& f : c.findings) {
      const PresumedLoc p = f.loc.isValid() ? sm.getPresumedLoc(f.loc) : PresumedLoc();
      if (p.isValid()) os << p.getFilename() << ':' << p.getLine() << ':' << p.getColumn();
      else os << file << ":-";
      os << ": fjlt: " << f.what << '\n';
    }
    for (const Finding& f : c.readings) {
      const PresumedLoc p = sm.getPresumedLoc(f.loc);
      os << p.getFilename() << ':' << p.getLine() << ':' << p.getColumn() << ": reading: " << f.what << '\n';
    }
    for (const std::string& o : c.obligations) os << "obligation: " << o << '\n';
    os << "not decided here: typing by the static rules beyond exact types and the "
          "operator table; T-Use's entailment (a template it calls requires no more); "
          "the row on constraints the standard says are satisfied, beyond the definition "
          "the standard selects and required operators at atoms; coherence (clause 2b)\n";
    if (c.findings.empty()) {
      os << "FJlt: admitted up to coherence (" << c.obligations.size() << " obligations)\n";
    } else {
      os << "FJlt: refused (" << c.findings.size() << " findings)\n";
      worst = std::max(worst, 1);
    }
  }

 private:
  CompilerInstance& ci;
};

class Action : public ASTFrontendAction {
 public:
  std::unique_ptr<ASTConsumer> CreateASTConsumer(CompilerInstance& ci, llvm::StringRef) override {
    return std::make_unique<Consumer>(ci);
  }
};

}  // namespace

int run(clang::tooling::ClangTool& tool) {
  const int r = tool.run(clang::tooling::newFrontendActionFactory<Action>().get());
  // A file the compiler rejects is refused, not a failure of the tool.
  if (r != 0 && worst == 0) return 2;
  return worst;
}

}  // namespace fjlt
