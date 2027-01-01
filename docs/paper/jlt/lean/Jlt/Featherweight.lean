/-!
# Featherweight Jlt: the calculus of the paper's figures

One calculus, written to be read beside Section 4 of the paper
(`sections/2-fjlt.tex`): the grammar of Figure `fig:kernel-syntax`, the
conditions of Table `tab:kernel-conditions`, the static rules of Figures
`fig:fjlt-static` and `fig:fjlt-static-decl` and the dynamic rules of Figure
`fig:fjlt-dynamic`.  Each constructor of a relation carries the name of the
paper's rule it writes, as Table `tab:transcription` of `sections/a-fjlt.tex`
pairs them; a constructor that writes a rule at a struct template, or at an
operator `⊘`, says so; a constructor that writes no rule of the figures is
marked **Not in the figures**.

Stage 1 of the formalisation: definitions and the listings as examples.  No
theorem about the calculus is stated here.

Three choices, decided before this file was written:

1. **Two stages.**  A use of a template is evaluated through its instance
   (`Decl.inst`), the declaration with types put for its type parameters,
   which is then called as an ordinary function (`E_Use`).
2. **Atoms abstract.**  The calculus is parametrised by a signature of atoms
   (`Atoms`), and `Four` is one instance, with `byte`, `unsigned`, `size_t`
   and `bool`.
3. **Struct values are tuples.**  A value is an atom's value or a list of
   values (`Value`); it carries no class name.

Where the static type of a subexpression decides what is called or read (a
call, a call of an object, a member access), the term carries that type as an
annotation, as the compiler's resolved tree does; see the doc comment of
`Expr`.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

/-- Names of variables, functions, concepts, structs and type parameters. -/
abbrev Name := String

/-! ## The signature of atoms -/

/-- The atoms `b` of the grammar, abstractly: their names, their values, the
operators `⊖` and `⊕` that have a value at every argument, the operators that
have no value at a zero divisor (`%`), `bool` with its two values, `size_t`
with what the counted loop needs, and the casts.

An operator symbol is one symbol of the source (`~`, `==`, `%`), overloaded
over the atoms: `unTy u b` is the result atom of `u` at an argument of atom
`b`, if `u` is typed there.  Its function `unFn u` is total on all values;
where `unTy` declares it, the law `unTy_ok` gives the result its atom.  Atom
values are tagged with their atom (`atomOf`), so an operator symbol is
resolved at run time by the values it is applied to. -/
structure Atoms where
  /-- The names of the atoms. -/
  A : Type
  /-- The values of all atoms together; `atomOf` says whose a value is. -/
  V : Type
  [decA : DecidableEq A]
  [decV : DecidableEq V]
  atomOf : V → A
  /-- Unary operator symbols `⊖`. -/
  USym : Type
  /-- Binary operator symbols `⊕`, total at every argument. -/
  BSym : Type
  /-- Binary operator symbols with no value at a zero divisor. -/
  PSym : Type
  unTy : USym → A → Option A
  unFn : USym → V → V
  binTy : BSym → A → A → Option A
  binFn : BSym → V → V → V
  pbinTy : PSym → A → A → Option A
  pbinFn : PSym → V → V → Option V
  /-- `zeroTest o z = some true`: `d o z` holds exactly when `d` is zero (as
  `d == 0`); `some false`: exactly when it is not (as `d != 0`). -/
  zeroTest : BSym → V → Option Bool
  bool : A
  tt : V
  ff : V
  /-- `size_t`, the type of the loop's counter and bound. -/
  size : A
  zero : V
  inc : V → V
  /-- The number a value of `size_t` denotes. -/
  count : V → Nat
  /-- The integral atoms ([basic.fundamental]/11), among them `bool`. -/
  integral : A → Bool
  /-- `castable b' b`: `b'` casts to `b`, so `static_cast<b>` is typed at an
  argument of atom `b'`. -/
  castable : A → A → Bool
  /-- `conv_b(v)`, total: `v` at its own atom, at `bool` whether `v` is not
  zero, at another atom `v` modulo `2^N`. -/
  castFn : A → V → V
  tt_bool : atomOf tt = bool
  ff_bool : atomOf ff = bool
  /-- `true` and `false` differ (added in stage 2: determinism of E-True
  against E-False). -/
  tt_ne_ff : tt ≠ ff
  /-- `true` and `false` are the only values of `bool` (added in stage 2:
  progress of a choice). -/
  bool_cases : ∀ v, atomOf v = bool → v = tt ∨ v = ff
  zero_size : atomOf zero = size
  inc_size : ∀ v, atomOf v = size → atomOf (inc v) = size
  unTy_ok : ∀ u v b, unTy u (atomOf v) = some b → atomOf (unFn u v) = b
  binTy_ok : ∀ o v w b, binTy o (atomOf v) (atomOf w) = some b → atomOf (binFn o v w) = b
  pbinTy_ok : ∀ o v w b r, pbinTy o (atomOf v) (atomOf w) = some b → pbinFn o v w = some r →
    atomOf r = b
  /-- Where the test of a divisor against zero says it is not zero, the
  partial operator has a value. -/
  pbin_guard : ∀ p t z (g : Bool) x y b, zeroTest t z = some g →
    binFn t y z = (if g then ff else tt) →
    pbinTy p (atomOf x) (atomOf y) = some b → (pbinFn p x y).isSome = true
  cast_ok : ∀ a v, castable (atomOf v) a = true → atomOf (castFn a v) = a
  /-- An atom casts to itself ([expr.static.cast]/4). -/
  castable_refl : ∀ a, castable a a = true
  /-- An integral atom casts to every integral atom ([conv.prom],
  [conv.integral], [conv.bool]). -/
  castable_integral : ∀ a b, integral a = true → integral b = true → castable a b = true
  /-- The conversion of a value to its own atom is the value. -/
  castFn_self : ∀ v, castFn (atomOf v) v = v
  /-- `int`, the type of an integer literal with no suffix whose value it
  represents ([lex.icon]/3).  Such a literal may stand where the standard
  converts it to another integral type, if its value fits there (Table
  `tab:transcription`); the resolved program writes the constant at that
  type, and `CoherentSq` compares the definitions both apply at (added for
  clause 2b at a converted literal).  A value converts where it does not
  narrow (`Atoms.Widens`). -/
  lit : A
  lit_integral : integral lit = true
  /-- The integer an integral value denotes. -/
  toInt : V → Int
  /-- Two values of one atom that denote one integer are one value. -/
  toInt_inj : ∀ v w, atomOf v = atomOf w → toInt v = toInt w → v = w
  /-- Where the integral atom of `w` represents the integer of the integral
  value `v`, the conversion of `v` to that atom is `w`: "if the value can be
  represented by the destination type, it is unchanged" ([conv.integral]/3;
  at `bool`, `0` and `1` are `false` and `true`, [conv.bool],
  [conv.prom]/6). -/
  castFn_fits : ∀ v w, integral (atomOf v) = true → integral (atomOf w) = true →
    toInt w = toInt v → castFn (atomOf w) v = w

attribute [instance] Atoms.decA Atoms.decV

/-- The atom `b` represents the integer of the value `c`. -/
def Atoms.Rep (S : Atoms) (c : S.V) (b : S.A) : Prop :=
  ∃ w, S.atomOf w = b ∧ S.toInt w = S.toInt c

/-- The conversion to `b` is injective on the values of `a`. -/
def Atoms.ConvInj (S : Atoms) (a b : S.A) : Prop :=
  ∀ x y, S.atomOf x = a → S.atomOf y = a → S.castFn b x = S.castFn b y → x = y

/-- **The admitted implicit conversion of a value**: from the integral atom `a`
to the integral atom `b`, where `b` represents every value of `a`.  That is a
conversion that does not narrow: "from an integer type … to an integer type
that cannot represent all the values of the original type" is narrowing
([dcl.init.list]/7.4), and an integer type is an integral type, `bool`
among them ([basic.fundamental]/11).  Such an expression may stand where the
standard converts it to `b` (Table `tab:transcription`), as a converted
literal does; the resolved program writes the conversion as the cast
`static_cast<b>(e)` (`Typed.T_Widen`), whose value is that of `e`
(`Eval.widen`), and `CoherentSq` compares the definitions both apply at.

C++ also converts a value that narrows, in copy-initialisation
([dcl.init.general]/16.9), and counts such a conversion in overload resolution
([over.best.ics.general]/1, [over.ics.scs]/3).  FJlt does not admit it: an implicit
narrowing conversion of a value has no reading, and is written as a cast or
not at all.  That is the posture's restriction, not the standard's. -/
def Atoms.Widens (S : Atoms) (a b : S.A) : Prop :=
  S.integral a = true ∧ S.integral b = true ∧ ∀ x, S.atomOf x = a → S.Rep x b

/-- **A represented value converts to its integer**: where the integral atom
`b` represents the integer of the integral value `c`, the conversion of `c`
to `b` is of atom `b` and denotes that integer. -/
theorem Atoms.castFn_rep (S : Atoms) {c : S.V} {b : S.A} (hc : S.integral (S.atomOf c) = true)
    (hb : S.integral b = true) (h : S.Rep c b) :
    S.atomOf (S.castFn b c) = b ∧ S.toInt (S.castFn b c) = S.toInt c := by
  obtain ⟨w, rfl, hw⟩ := h
  rw [S.castFn_fits c w hc hb hw]
  exact ⟨rfl, hw⟩

/-- So the conversion is injective on the values of an atom that `b`
represents: two of them that convert to one value are one. -/
theorem Atoms.castFn_rep_inj (S : Atoms) {x y : S.V} {b : S.A}
    (hxy : S.atomOf x = S.atomOf y) (hx : S.integral (S.atomOf x) = true)
    (hb : S.integral b = true) (rx : S.Rep x b) (ry : S.Rep y b)
    (h : S.castFn b x = S.castFn b y) : x = y := by
  have ex := (S.castFn_rep hx hb rx).2
  have ey := (S.castFn_rep (hxy ▸ hx) hb ry).2
  exact S.toInt_inj x y hxy (by rw [← ex, ← ey, h])

/-- Where `b` represents every value of the integral atom `a`, the conversion
from `a` to `b` is injective. -/
theorem Atoms.convInj_of_rep (S : Atoms) {a b : S.A} (ha : S.integral a = true)
    (hb : S.integral b = true) (h : ∀ x, S.atomOf x = a → S.Rep x b) : S.ConvInj a b :=
  fun x y hx hy he => S.castFn_rep_inj (hx.trans hy.symm) (hx ▸ ha) hb (h x hx) (h y hy) he

/-- The value of `size_t` that the counter has after `k` increments. -/
def Atoms.index (S : Atoms) (k : Nat) : S.V := Nat.repeat S.inc k S.zero

/-- The value of `bool` for a truth value. -/
def Atoms.ofBool (S : Atoms) (b : Bool) : S.V := if b then S.tt else S.ff

theorem Atoms.ofBool_bool (S : Atoms) (b : Bool) : S.atomOf (S.ofBool b) = S.bool := by
  cases b
  · exact S.ff_bool
  · exact S.tt_bool

variable {S : Atoms}

/-! ## Syntax (Figure `fig:kernel-syntax`) -/

/-- `τ ::= α | b | O | O<τ̄>`. -/
inductive Ty (S : Atoms) where
  /-- `α`, a type parameter. -/
  | var : Name → Ty S
  /-- `b`, an atom. -/
  | atom : S.A → Ty S
  /-- `O`, a struct that is no template. -/
  | str : Name → Ty S
  /-- `O<τ̄>`, a struct template applied. -/
  | app : Name → List (Ty S) → Ty S

/-- The three forms of a parameter. -/
inductive Mode where
  /-- `τ x` -/
  | val
  /-- `const τ x` -/
  | const
  /-- `const τ& x` -/
  | cref
deriving DecidableEq

/-- `p ::= τ x | const τ x | const τ& x`. -/
structure Param (S : Atoms) where
  mode : Mode
  ty : Ty S
  name : Name

/-- `e`, the expressions.

Three forms carry a type that the source does not write, the type the static
rules give a subexpression:

* `call f ts es`, `f(ē)`: `ts` are the types of the arguments.  They select
  the declarations of `f` that apply (`T_Call`, `T_Use`, `E_Call`, `E_Use`).
* `ocall τ e es`, `e(ē)`: `τ` is the type of `e`, the struct whose call
  operator is called.
* `mem τ e y`, `e.y`: `τ` is the type of `e`, whose fields give `y` its index.

The values carry no class name (`Value`), so without these the dynamic rules
could not tell which call operator to run or which component to read.  In a
template's body an annotation may name a type parameter; the instance puts
the argument for it, and so resolves the required expression (`Decl.inst`). -/
inductive Expr (S : Atoms) where
  /-- `x` -/
  | var : Name → Expr S
  /-- `c`, a constant of an atom, written at its type. -/
  | const : S.V → Expr S
  /-- `⊖ e` -/
  | un : S.USym → Expr S → Expr S
  /-- `e ⊕ e` -/
  | bin : S.BSym → Expr S → Expr S → Expr S
  /-- `e ⊘ e`, an operator with no value at a zero divisor (`%`): the
  grammar's `⊕` excludes it, Table `tab:kernel-conditions` conditions it. -/
  | pbin : S.PSym → Expr S → Expr S → Expr S
  /-- `e ? e : e` -/
  | cond : Expr S → Expr S → Expr S → Expr S
  /-- `f(ē)`, annotated with the types of the arguments. -/
  | call : Name → List (Ty S) → List (Expr S) → Expr S
  /-- `e(ē)`, annotated with the type of `e`. -/
  | ocall : Ty S → Expr S → List (Expr S) → Expr S
  /-- `τ{ē}` -/
  | agg : Ty S → List (Expr S) → Expr S
  /-- `e.y`, annotated with the type of `e`. -/
  | mem : Ty S → Expr S → Name → Expr S
  /-- `static_cast<τ>(e)` -/
  | cast : Ty S → Expr S → Expr S
  /-- `C<τ̄>`, a concept as an expression of type `bool` ([temp.names]/9, "A
  concept-id is a prvalue of type bool"), annotated with its
  value: whether the constraint is satisfied where it is written.  The
  condition `Expr.Sat` asks that the annotation be that of `⊩` there. -/
  | cid : Name → List (Ty S) → Bool → Expr S

/-- `R ::= same_as | convertible_to`, the required result. -/
inductive RRes where
  | sameAs
  | convertibleTo
deriving DecidableEq

/-- `{ e } -> R<τ>;`, a required expression, its required result and its
type. -/
structure Req (S : Atoms) where
  expr : Expr S
  res : RRes
  ty : Ty S

/-- `Q ::= C<τ̄> | requires (p̄) { {e} -> R<τ>; … }`. -/
inductive Constr (S : Atoms) where
  | concept : Name → List (Ty S) → Constr S
  | requires : List (Param S) → List (Req S) → Constr S

/-- `template <typename ᾱ> [requires Q̄]`: the type parameters and the
constraints, joined by `&&`; no `requires` is an empty list. -/
structure Header (S : Atoms) where
  params : List Name
  reqs : List (Constr S)

/-- `s ::= x = e; | if (e) x = e; else x = e;`.  The caption's condition, that
the three `x` are one variable, that of the `return`, is asked by `T_Loop`. -/
inductive Step (S : Atoms) where
  | assign : Name → Expr S → Step S
  | ite : Expr S → Name → Expr S → Name → Expr S → Step S

/-- `B`, the three forms of a body.  The sequence of declarations
`τ x = e;` in front of each is written as a chain of `decl`. -/
inductive Body (S : Atoms) where
  /-- `τ x = e;` followed by the rest of the body. -/
  | decl : Ty S → Name → Expr S → Body S → Body S
  /-- `return e;` -/
  | ret : Expr S → Body S
  /-- `if (e) return e; else return e;` -/
  | ite : Expr S → Expr S → Expr S → Body S
  /-- `for (size_t i = 0; i < n; ++i) s return x;`, as `loop i n s x`. -/
  | loop : Name → Name → Step S → Name → Body S

/-- `constexpr τ operator()(p̄) const { B }`. -/
structure CallOp (S : Atoms) where
  ret : Ty S
  params : List (Param S)
  body : Body S

/-- `D`, the declarations. -/
inductive Decl (S : Atoms) where
  /-- `template <typename ᾱ> concept C = Q̄;` -/
  | concept : List Name → Name → List (Constr S) → Decl S
  /-- `[template <typename ᾱ> [requires Q̄]] constexpr τ f(p̄) { B }`; `none` for a
  function, `some` for a template. -/
  | func : Option (Header S) → Ty S → Name → List (Param S) → Body S → Decl S
  /-- `[template <typename ᾱ> [requires Q̄]] struct O { τ̄ y; [call] };` -/
  | struct : Option (Header S) → Name → List (Ty S × Name) → Option (CallOp S) → Decl S

/-- `t ::= static_assert(e);` -/
abbrev Test (S : Atoms) := Expr S

/-- An item of a program: a declaration or a test. -/
inductive Item (S : Atoms) where
  | decl : Decl S → Item S
  | test : Test S → Item S

/-- `P ::= (D | t)…`: declarations and tests, interleaved; each is read in
the declarations before it. -/
structure Program (S : Atoms) where
  items : List (Item S)

/-- The declarations of a sequence of items, in order. -/
def Item.decls : List (Item S) → List (Decl S)
  | [] => []
  | .decl d :: is => d :: Item.decls is
  | .test _ :: is => Item.decls is

/-- The declarations of a program. -/
def Program.decls (p : Program S) : List (Decl S) := Item.decls p.items

/-! ## Substitution -/

/-- A substitution of types for type parameters, `[σ̄/ᾱ]`. -/
abbrev TSubst (S : Atoms) := List (Name × Ty S)

/-- `[σ̄/ᾱ]` -/
def TSubst.mk (αs : List Name) (σs : List (Ty S)) : TSubst S := αs.zip σs

mutual
def Ty.subst (θ : TSubst S) : Ty S → Ty S
  | .var α => (θ.lookup α).getD (.var α)
  | .atom b => .atom b
  | .str O => .str O
  | .app O τs => .app O (Ty.substL θ τs)
/-- `Ty.subst` on each; written out, so that it reduces. -/
def Ty.substL (θ : TSubst S) : List (Ty S) → List (Ty S)
  | [] => []
  | τ :: τs => τ.subst θ :: Ty.substL θ τs
end

def Param.subst (θ : TSubst S) (p : Param S) : Param S := ⟨p.mode, p.ty.subst θ, p.name⟩

mutual
/-- Types put into the annotations, aggregates and casts of an expression. -/
def Expr.subst (θ : TSubst S) : Expr S → Expr S
  | .var x => .var x
  | .const c => .const c
  | .un u e => .un u (e.subst θ)
  | .bin o a b => .bin o (a.subst θ) (b.subst θ)
  | .pbin o a b => .pbin o (a.subst θ) (b.subst θ)
  | .cond c a b => .cond (c.subst θ) (a.subst θ) (b.subst θ)
  | .call f ts es => .call f (Ty.substL θ ts) (Expr.substL θ es)
  | .ocall τ e es => .ocall (τ.subst θ) (e.subst θ) (Expr.substL θ es)
  | .agg τ es => .agg (τ.subst θ) (Expr.substL θ es)
  | .mem τ e y => .mem (τ.subst θ) (e.subst θ) y
  | .cast τ e => .cast (τ.subst θ) (e.subst θ)
  | .cid C σs b => .cid C (Ty.substL θ σs) b
def Expr.substL (θ : TSubst S) : List (Expr S) → List (Expr S)
  | [] => []
  | e :: es => e.subst θ :: Expr.substL θ es
end

def Req.subst (θ : TSubst S) (r : Req S) : Req S := ⟨r.expr.subst θ, r.res, r.ty.subst θ⟩

def Constr.subst (θ : TSubst S) : Constr S → Constr S
  | .concept C τs => .concept C (Ty.substL θ τs)
  | .requires ps rs => .requires (ps.map (Param.subst θ)) (rs.map (Req.subst θ))

def Step.subst (θ : TSubst S) : Step S → Step S
  | .assign x e => .assign x (e.subst θ)
  | .ite c x a y b => .ite (c.subst θ) x (a.subst θ) y (b.subst θ)

def Body.subst (θ : TSubst S) : Body S → Body S
  | .decl τ x e B => .decl (τ.subst θ) x (e.subst θ) (B.subst θ)
  | .ret e => .ret (e.subst θ)
  | .ite c a b => .ite (c.subst θ) (a.subst θ) (b.subst θ)
  | .loop i n s x => .loop i n (s.subst θ) x

def CallOp.subst (θ : TSubst S) (c : CallOp S) : CallOp S :=
  ⟨c.ret.subst θ, c.params.map (Param.subst θ), c.body.subst θ⟩

/-- A substitution on a declaration, its header left out: what is under a
header is its scope, and the header's own parameters are what `θ` is for. -/
def Decl.subst (θ : TSubst S) : Decl S → Decl S
  | .concept αs C Qs => .concept αs C (Qs.map (Constr.subst θ))
  | .func h τ f ps B => .func h (τ.subst θ) f (ps.map (Param.subst θ)) (B.subst θ)
  | .struct h O fs c => .struct h O (fs.map fun f => (f.1.subst θ, f.2)) (c.map (CallOp.subst θ))

/-- **The instance** of a template at `σ̄`: the declaration with `σ̄` put for
`ᾱ`, and no header.  A required expression is resolved at `σ̄` by the
substitution: an operator by the atoms of its operands at run time, a call by
its annotated argument types, a call of an object by its annotated type.  For
a declaration that is no template, or at the wrong number of types, none. -/
def Decl.inst (σs : List (Ty S)) : Decl S → Option (Decl S)
  | .func (some h) τ f ps B =>
    if σs.length = h.params.length then
      some ((Decl.func none τ f ps B).subst (TSubst.mk h.params σs))
    else none
  | .struct (some h) O fs c =>
    if σs.length = h.params.length then
      some ((Decl.struct none O fs c).subst (TSubst.mk h.params σs))
    else none
  | _ => none

mutual
/-- `r[ē/ā]`: expressions put for variables. -/
def Expr.substVars (ρ : List (Name × Expr S)) : Expr S → Expr S
  | .var x => (ρ.lookup x).getD (.var x)
  | .const c => .const c
  | .un u e => .un u (e.substVars ρ)
  | .bin o a b => .bin o (a.substVars ρ) (b.substVars ρ)
  | .pbin o a b => .pbin o (a.substVars ρ) (b.substVars ρ)
  | .cond c a b => .cond (c.substVars ρ) (a.substVars ρ) (b.substVars ρ)
  | .call f ts es => .call f ts (Expr.substVarsL ρ es)
  | .ocall τ e es => .ocall τ (e.substVars ρ) (Expr.substVarsL ρ es)
  | .agg τ es => .agg τ (Expr.substVarsL ρ es)
  | .mem τ e y => .mem τ (e.substVars ρ) y
  | .cast τ e => .cast τ (e.substVars ρ)
  | .cid C σs b => .cid C σs b
def Expr.substVarsL (ρ : List (Name × Expr S)) : List (Expr S) → List (Expr S)
  | [] => []
  | e :: es => e.substVars ρ :: Expr.substVarsL ρ es
end

/-! ## Contexts and lookups -/

/-- `Γ`, the types of the variables in scope; the first entry for a name
is the one in scope. -/
abbrev Ctx (S : Atoms) := List (Name × Ty S)

/-- `x̄ : τ̄`, the parameters as a context. -/
def ctx (ps : List (Param S)) : Ctx S := ps.map fun p => (p.name, p.ty)

/-- The fields of a struct as a context: in the body of its call operator a
field is named by its name, as `this->y`. -/
def fieldCtx (fs : List (Ty S × Name)) : Ctx S := fs.map fun f => (f.2, f.1)

/-- The type of the field `y`. -/
def fieldTy : List (Ty S × Name) → Name → Option (Ty S)
  | [], _ => none
  | f :: fs, y => if f.2 = y then some f.1 else fieldTy fs y

/-- The index `k` of the field `y`, counted from 0. -/
def fieldIdx : List (Ty S × Name) → Name → Option Nat
  | [], _ => none
  | f :: fs, y => if f.2 = y then some 0 else (fieldIdx fs y).map (· + 1)

/-! ## Conversions

A type converts to itself, and an integral atom to every integral atom
([conv.prom], [conv.integral], [conv.bool]).  A type casts to a type it
converts to, and an integral atom to `byte` ([expr.static.cast]); at atoms
`S.castable` says which. -/

/-- `τ'` converts to `τ`. -/
inductive Converts : Ty S → Ty S → Prop
  | refl (τ : Ty S) : Converts τ τ
  | integral {a b : S.A} : S.integral a = true → S.integral b = true →
      Converts (.atom a) (.atom b)

/-- `τ'` casts to `τ`: at atoms as `S.castable` says, at any other type only
to itself. -/
inductive Casts : Ty S → Ty S → Prop
  | atom {a b : S.A} : S.castable a b = true → Casts (.atom a) (.atom b)
  | var (α : Name) : Casts (.var α) (.var α)
  | str (O : Name) : Casts (.str O) (.str O)
  | app (O : Name) (σs : List (Ty S)) : Casts (.app O σs) (.app O σs)

theorem Casts.refl : ∀ τ : Ty S, Casts τ τ
  | .atom a => .atom (S.castable_refl a)
  | .var α => .var α
  | .str O => .str O
  | .app O σs => .app O σs

/-- A type casts to a type it converts to. -/
theorem Converts.casts {τ' τ : Ty S} : Converts τ' τ → Casts τ' τ
  | .refl τ => Casts.refl τ
  | .integral ha hb => .atom (S.castable_integral _ _ ha hb)

/-- At an atom, the type cast from is an atom. -/
theorem Casts.atom_inv {τ' : Ty S} {b : S.A} (h : Casts τ' (.atom b)) :
    ∃ a, τ' = .atom a ∧ S.castable a b = true := by
  cases h with
  | atom h => exact ⟨_, rfl, h⟩

/-- At a type that is no atom, the type cast from is that type. -/
theorem Casts.eq_of_not_atom {τ' τ : Ty S} (h : Casts τ' τ) (hτ : ∀ b, τ ≠ .atom b) : τ' = τ := by
  cases h with
  | atom => exact absurd rfl (hτ _)
  | _ => rfl

/-- **The admitted implicit conversions are among those `convertible_to`
accepts** (Q-Conv, `ReqsOK.conv`): where `b` widens `a`, `a` converts to
`b`.  Not the other way: `Converts` holds between any two integral atoms,
narrowing ones too, as [concept.convertible] does. -/
theorem Converts.of_widens {a b : S.A} (hw : S.Widens a b) : Converts (S := S) (.atom a) (.atom b) :=
  .integral hw.1 hw.2.1

/-- Converting is kept by putting types for type parameters. -/
theorem Converts.subst (θ : TSubst S) {τ' τ : Ty S} : Converts τ' τ → Converts (τ'.subst θ) (τ.subst θ)
  | .refl τ => .refl _
  | .integral ha hb => .integral ha hb

/-- Casting is kept by putting types for type parameters. -/
theorem Casts.subst (θ : TSubst S) {τ' τ : Ty S} : Casts τ' τ → Casts (τ'.subst θ) (τ.subst θ)
  | .atom h => .atom h
  | .var α => Casts.refl _
  | .str O => .str O
  | .app O σs => .app O _

/-! ## Static rules (Figures `fig:fjlt-static` and `fig:fjlt-static-decl`)

`Typed P Δ Γ e τ` is `Δ;Γ ⊢ e : τ`, and `Ent P Δ Q` is `Δ ⊩ Q`.  `P` is the
list of declarations before the one being checked, so that a definition calls
only definitions before it (Table `tab:kernel-conditions`, clause 3). -/

/-- `Δ` names `Q`: `Q` is one of the constraints `Δ`, or one of those of a
concept that `Δ` names, at its arguments.  The paper defines "names" in the
prose of Section 4, without a rule, and uses it in T-Req, T-Conv and Q-Named;
Table `tab:transcription` lists `Names` in the row of Q-Named. -/
inductive Names (P : List (Decl S)) (Δ : List (Constr S)) : Constr S → Prop
  | here {Q : Constr S} : Q ∈ Δ → Names P Δ Q
  | unfold {C : Name} {σs : List (Ty S)} {αs : List Name} {Qs : List (Constr S)} {Q Q' : Constr S} :
      Names P Δ (.concept C σs) → Decl.concept αs C Qs ∈ P → Q ∈ Qs →
      Q' = Q.subst (TSubst.mk αs σs) → Names P Δ Q'

/-- A type is formed: its type parameters among `αs`, its structs declared
before, a struct template applied to as many types as it has parameters.  The
paper has no rule for it; the caption of Figure `fig:fjlt-static-decl` says
"formed" in "`ᾱ` abstract", and Table `tab:transcription` lists `TyOK.app` in
the row "struct template, written with its arguments". -/
inductive TyOK (P : List (Decl S)) (αs : List Name) : Ty S → Prop
  /-- **Not in the figures**: a type parameter in scope. -/
  | var {α : Name} : α ∈ αs → TyOK P αs (.var α)
  /-- **Not in the figures**: an atom. -/
  | atom {b : S.A} : TyOK P αs (.atom b)
  /-- **Not in the figures**: a struct declared before. -/
  | str {O : Name} {fs : List (Ty S × Name)} {c : Option (CallOp S)} :
      Decl.struct none O fs c ∈ P → TyOK P αs (.str O)
  /-- **Not in the figures**: a struct template declared before, applied to as
  many formed types as it has parameters: the row "struct template, written with its arguments" of
  Table `tab:transcription`. -/
  | app {O : Name} {σs : List (Ty S)} {h : Header S} {fs : List (Ty S × Name)}
      {c : Option (CallOp S)} :
      Decl.struct (some h) O fs c ∈ P → σs.length = h.params.length →
      (∀ σ ∈ σs, TyOK P αs σ) → TyOK P αs (.app O σs)

mutual
/-- `Δ;Γ ⊢ e : τ`. -/
inductive Typed (P : List (Decl S)) (Δ : List (Constr S)) : Ctx S → Expr S → Ty S → Prop
  /-- **T-Var** -/
  | T_Var {Γ : Ctx S} {x : Name} {τ : Ty S} :
      Γ.lookup x = some τ → Typed P Δ Γ (.var x) τ
  /-- **T-Const**: `c` a constant of `b`. -/
  | T_Const {Γ : Ctx S} {c : S.V} {b : S.A} :
      S.atomOf c = b → Typed P Δ Γ (.const c) (.atom b)
  /-- **T-Un**: `⊖ : b₁ → b`. -/
  | T_Un {Γ : Ctx S} {u : S.USym} {e : Expr S} {b₁ b : S.A} :
      S.unTy u b₁ = some b → Typed P Δ Γ e (.atom b₁) → Typed P Δ Γ (.un u e) (.atom b)
  /-- **T-Op**: `⊕ : b₁ × b₂ → b`. -/
  | T_Op {Γ : Ctx S} {o : S.BSym} {e₁ e₂ : Expr S} {b₁ b₂ b : S.A} :
      S.binTy o b₁ b₂ = some b → Typed P Δ Γ e₁ (.atom b₁) → Typed P Δ Γ e₂ (.atom b₂) →
      Typed P Δ Γ (.bin o e₁ e₂) (.atom b)
  /-- **T-Div**: `⊘`, an operator with no value at a zero divisor, typed as
  T-Op types `⊕`.  That it occurs only under a guard is the condition
  `Expr.Guarded`. -/
  | T_Div {Γ : Ctx S} {o : S.PSym} {e₁ e₂ : Expr S} {b₁ b₂ b : S.A} :
      S.pbinTy o b₁ b₂ = some b → Typed P Δ Γ e₁ (.atom b₁) → Typed P Δ Γ e₂ (.atom b₂) →
      Typed P Δ Γ (.pbin o e₁ e₂) (.atom b)
  /-- **T-Choice** -/
  | T_Choice {Γ : Ctx S} {e₀ e₁ e₂ : Expr S} {τ : Ty S} :
      Typed P Δ Γ e₀ (.atom S.bool) → Typed P Δ Γ e₁ τ → Typed P Δ Γ e₂ τ →
      Typed P Δ Γ (.cond e₀ e₁ e₂) τ
  /-- **T-Cast**: `τ'` casts to `τ`. -/
  | T_Cast {Γ : Ctx S} {e : Expr S} {τ τ' : Ty S} :
      Typed P Δ Γ e τ' → Casts τ' τ → Typed P Δ Γ (.cast τ e) τ
  /-- **T-Call**: `τ f(τ̄ x̄)`, with the annotation the parameter types. -/
  | T_Call {Γ : Ctx S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {τ : Ty S}
      {ps : List (Param S)} {B : Body S} :
      Decl.func none τ f ps B ∈ P → ts = ps.map Param.ty → TArgs P Δ Γ es ts →
      Typed P Δ Γ (.call f ts es) τ
  /-- **T-Use**: `template<ᾱ> requires Q̄ τ f(τ̄ x̄)`, `Δ ⊩ Q̄[σ̄/ᾱ]`,
  `|σ̄| = |ᾱ|`, `Δ;Γ ⊢ eᵢ : τᵢ[σ̄/ᾱ]`; the annotation is `τ̄[σ̄/ᾱ]`. -/
  | T_Use {Γ : Ctx S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {τ' τ : Ty S}
      {αs : List Name} {Qs : List (Constr S)} {ps : List (Param S)} {B : Body S}
      {σs : List (Ty S)} :
      Decl.func (some ⟨αs, Qs⟩) τ f ps B ∈ P → σs.length = αs.length →
      EntAll P Δ (Qs.map (Constr.subst (TSubst.mk αs σs))) →
      ts = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) → TArgs P Δ Γ es ts →
      τ' = τ.subst (TSubst.mk αs σs) → Typed P Δ Γ (.call f ts es) τ'
  /-- **T-Req**: `{ r } -> same_as<τ>` over `τ̄ a` is named by `Δ`,
  `Δ;Γ ⊢ eᵢ : τᵢ`, and the expression is `r[ē/ā]`. -/
  | T_Req {Γ : Ctx S} {e : Expr S} {ps : List (Param S)} {rs : List (Req S)} {r : Expr S}
      {τ : Ty S} {es : List (Expr S)} :
      Names P Δ (.requires ps rs) → (⟨r, .sameAs, τ⟩ : Req S) ∈ rs → TArgs P Δ Γ es (ps.map Param.ty) →
      e = r.substVars ((ps.map Param.name).zip es) → Typed P Δ Γ e τ
  /-- **T-Conv**: `{ r } -> convertible_to<τ>` over `τ̄ a` is named by `Δ`,
  `Δ;Γ ⊢ eᵢ : τᵢ`, and the expression is `static_cast<τ>(r[ē/ā])`. -/
  | T_Conv {Γ : Ctx S} {e : Expr S} {ps : List (Param S)} {rs : List (Req S)} {r : Expr S}
      {τ : Ty S} {es : List (Expr S)} :
      Names P Δ (.requires ps rs) → (⟨r, .convertibleTo, τ⟩ : Req S) ∈ rs →
      TArgs P Δ Γ es (ps.map Param.ty) →
      e = .cast τ (r.substVars ((ps.map Param.name).zip es)) → Typed P Δ Γ e τ
  /-- **T-Obj**: `e(ē)` at a struct `O`, the call of its call operator. -/
  | T_Obj {Γ : Ctx S} {O : Name} {e : Expr S} {es : List (Expr S)}
      {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S} :
      Typed P Δ Γ e (.str O) → Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ P →
      TArgs P Δ Γ es (ps.map Param.ty) → Typed P Δ Γ (.ocall (.str O) e es) τ
  /-- **T-ObjUse**: T-Obj at a struct template, `e(ē)` at `O<σ̄>`, with the
  constraints of `O` as in T-Use. -/
  | T_ObjUse {Γ : Ctx S} {O : Name} {σs : List (Ty S)} {e : Expr S} {es : List (Expr S)}
      {αs : List Name} {Qs : List (Constr S)} {fs : List (Ty S × Name)} {τ τ' : Ty S}
      {ps : List (Param S)} {B : Body S} :
      Typed P Δ Γ e (.app O σs) → Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩) ∈ P →
      σs.length = αs.length → EntAll P Δ (Qs.map (Constr.subst (TSubst.mk αs σs))) →
      TArgs P Δ Γ es (ps.map (fun p => p.ty.subst (TSubst.mk αs σs))) →
      τ' = τ.subst (TSubst.mk αs σs) → Typed P Δ Γ (.ocall (.app O σs) e es) τ'
  /-- **T-Agg**: `struct O { τ̄ y; }`. -/
  | T_Agg {Γ : Ctx S} {O : Name} {es : List (Expr S)} {fs : List (Ty S × Name)}
      {c : Option (CallOp S)} :
      Decl.struct none O fs c ∈ P → TArgs P Δ Γ es (fs.map Prod.fst) →
      Typed P Δ Γ (.agg (.str O) es) (.str O)
  /-- **T-AggUse**: T-Agg at a struct template, `O<σ̄>{ē}`, with the constraints of
  `O` as in T-Use.  The arguments `σ̄` are written, so each is a formed type (`TyOK`):
  its structs declared before, each struct template in it applied to as many
  types as it has parameters.  The judgement carries no list of the type
  parameters in scope, so the type parameters of `σ̄` are any (`∃ βs`). -/
  | T_AggUse {Γ : Ctx S} {O : Name} {σs : List (Ty S)} {es : List (Expr S)}
      {αs : List Name} {Qs : List (Constr S)} {fs : List (Ty S × Name)} {c : Option (CallOp S)} :
      Decl.struct (some ⟨αs, Qs⟩) O fs c ∈ P → σs.length = αs.length →
      (∀ σ ∈ σs, ∃ βs, TyOK P βs σ) → EntAll P Δ (Qs.map (Constr.subst (TSubst.mk αs σs))) →
      TArgs P Δ Γ es (fs.map (fun f => f.1.subst (TSubst.mk αs σs))) →
      Typed P Δ Γ (.agg (.app O σs) es) (.app O σs)
  /-- **T-Mem**: `τ y` a field of `O`. -/
  | T_Mem {Γ : Ctx S} {O : Name} {e : Expr S} {y : Name} {fs : List (Ty S × Name)}
      {c : Option (CallOp S)} {τ : Ty S} :
      Typed P Δ Γ e (.str O) → Decl.struct none O fs c ∈ P → fieldTy fs y = some τ →
      Typed P Δ Γ (.mem (.str O) e y) τ
  /-- **T-MemUse**: T-Mem at a struct template, `e.y` at `O<σ̄>`; as many `σ̄` as `O`
  has parameters, as in `T_AggUse` (added in stage 3). -/
  | T_MemUse {Γ : Ctx S} {O : Name} {σs : List (Ty S)} {e : Expr S} {y : Name}
      {h : Header S} {fs : List (Ty S × Name)} {c : Option (CallOp S)} {τ τ' : Ty S} :
      Typed P Δ Γ e (.app O σs) → Decl.struct (some h) O fs c ∈ P →
      σs.length = h.params.length → fieldTy fs y = some τ →
      τ' = τ.subst (TSubst.mk h.params σs) → Typed P Δ Γ (.mem (.app O σs) e y) τ'
  /-- **T-Cid**: `C<σ̄>` at `bool`, a concept declared before, at as many
  types as it has parameters.  Its annotation is asked by `Expr.Sat`. -/
  | T_Cid {Γ : Ctx S} {C : Name} {σs : List (Ty S)} {b : Bool} {αs : List Name}
      {Qs : List (Constr S)} :
      Decl.concept αs C Qs ∈ P → σs.length = αs.length → Typed P Δ Γ (.cid C σs b) (.atom S.bool)

/-- `Δ;Γ ⊢ eᵢ : τᵢ` for each `i`, the premises that the rules write with a
bar. -/
inductive TArgs (P : List (Decl S)) (Δ : List (Constr S)) : Ctx S → List (Expr S) → List (Ty S) → Prop
  | nil {Γ : Ctx S} : TArgs P Δ Γ [] []
  | cons {Γ : Ctx S} {e : Expr S} {es : List (Expr S)} {τ : Ty S} {τs : List (Ty S)} :
      Typed P Δ Γ e τ → TArgs P Δ Γ es τs → TArgs P Δ Γ (e :: es) (τ :: τs)

/-- `Δ ⊩ Q`, the rules Q-Named, Q-Concept, Q-Req and Q-Conv of Figure
`fig:fjlt-static-decl`. -/
inductive Ent (P : List (Decl S)) (Δ : List (Constr S)) : Constr S → Prop
  /-- **Q-Named**: at type parameters, because `Δ` names it. -/
  | Q_Named {Q : Constr S} : Names P Δ Q → Ent P Δ Q
  /-- **Q-Concept**: a concept holds where its constraints hold at its
  arguments. -/
  | Q_Concept {C : Name} {σs : List (Ty S)} {αs : List Name} {Qs : List (Constr S)} :
      Decl.concept αs C Qs ∈ P → σs.length = αs.length →
      EntAll P Δ (Qs.map (Constr.subst (TSubst.mk αs σs))) → Ent P Δ (.concept C σs)
  /-- **Q-Req**, with **Q-Conv** for its `convertible_to` requirements: a
  `requires` holds where each required expression is typed over its
  parameters, at the type it states (`same_as`, `ReqsOK.cons`) or at a type
  that converts to it (`convertible_to`, `ReqsOK.conv`). -/
  | Q_Req {ps : List (Param S)} {rs : List (Req S)} :
      ReqsOK P Δ (ctx ps) rs → Ent P Δ (.requires ps rs)

/-- `Δ ⊩ Q̄`, each of them, the premise of T-Use and Q-Concept written with
a bar. -/
inductive EntAll (P : List (Decl S)) (Δ : List (Constr S)) : List (Constr S) → Prop
  | nil : EntAll P Δ []
  | cons {Q : Constr S} {Qs : List (Constr S)} : Ent P Δ Q → EntAll P Δ Qs → EntAll P Δ (Q :: Qs)

/-- Each required expression typed as its required result asks, the premises
of Q-Req and Q-Conv, one requirement at a time. -/
inductive ReqsOK (P : List (Decl S)) (Δ : List (Constr S)) : Ctx S → List (Req S) → Prop
  /-- **Not in the figures**: no requirement left. -/
  | nil {Γ : Ctx S} : ReqsOK P Δ Γ []
  /-- **Q-Req**, one requirement: `{ r } -> same_as<τ>;`, `r` at `τ`. -/
  | cons {Γ : Ctx S} {r : Expr S} {τ : Ty S} {rs : List (Req S)} :
      Typed P Δ Γ r τ → ReqsOK P Δ Γ rs → ReqsOK P Δ Γ (⟨r, .sameAs, τ⟩ :: rs)
  /-- **Q-Conv**: `{ r } -> convertible_to<τ>;`, `r` at a `τ'` that converts
  to `τ`. -/
  | conv {Γ : Ctx S} {r : Expr S} {τ τ' : Ty S} {rs : List (Req S)} :
      Typed P Δ Γ r τ' → Converts τ' τ → ReqsOK P Δ Γ rs →
      ReqsOK P Δ Γ (⟨r, .convertibleTo, τ⟩ :: rs)
end

/-- **The implicit conversion of a value, a derived rule** (not in the
figures): where `e` is of the integral atom `a` and `b` represents every value
of `a` (`Atoms.Widens`), the conversion to `b` that the standard makes where
`b` is asked for (an argument, an initialiser, a returned value, an element
of an aggregate, an assigned value, an operand under the usual arithmetic
conversions) is written in the resolved program as `static_cast<b>(e)`, typed
by T-Cast at `b`.  Each rule then sees the type it asks for, exactly. -/
theorem Typed.T_Widen {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} {e : Expr S}
    {a b : S.A} (h : Typed P Δ Γ e (.atom a)) (hw : S.Widens a b) :
    Typed P Δ Γ (.cast (.atom b) e) (.atom b) :=
  .T_Cast h (.atom (S.castable_integral a b hw.1 hw.2.1))

/-- `Δ;Γ ⊢ s : τ`, the step of a loop that assigns `x`. -/
inductive TStep (P : List (Decl S)) (Δ : List (Constr S)) : Ctx S → Name → Step S → Ty S → Prop
  /-- **T-Assign**: `x = e;`. -/
  | T_Assign {Γ : Ctx S} {x : Name} {e : Expr S} {τ : Ty S} :
      Typed P Δ Γ e τ → TStep P Δ Γ x (.assign x e) τ
  /-- **T-StepIf**: `if (e) x = e; else x = e;`. -/
  | T_StepIf {Γ : Ctx S} {x : Name} {e₀ e₁ e₂ : Expr S} {τ : Ty S} :
      Typed P Δ Γ e₀ (.atom S.bool) → Typed P Δ Γ e₁ τ → Typed P Δ Γ e₂ τ →
      TStep P Δ Γ x (.ite e₀ x e₁ x e₂) τ

/-- `Δ;Γ ⊢ B : τ`, used by D-Fun, D-Struct and D-Template. -/
inductive TBody (P : List (Decl S)) (Δ : List (Constr S)) : Ctx S → Body S → Ty S → Prop
  /-- **T-Decl**: `σ x = e;`, the initialiser has exactly the type declared. -/
  | T_Decl {Γ : Ctx S} {σ : Ty S} {x : Name} {e : Expr S} {B : Body S} {τ : Ty S} :
      Typed P Δ Γ e σ → TBody P Δ ((x, σ) :: Γ) B τ → TBody P Δ Γ (.decl σ x e B) τ
  /-- **T-Return**: `return e;`. -/
  | T_Return {Γ : Ctx S} {e : Expr S} {τ : Ty S} :
      Typed P Δ Γ e τ → TBody P Δ Γ (.ret e) τ
  /-- **T-Branch**: `if (e) return e; else return e;`, like T-Choice. -/
  | T_Branch {Γ : Ctx S} {e₀ e₁ e₂ : Expr S} {τ : Ty S} :
      Typed P Δ Γ e₀ (.atom S.bool) → Typed P Δ Γ e₁ τ → Typed P Δ Γ e₂ τ →
      TBody P Δ Γ (.ite e₀ e₁ e₂) τ
  /-- **T-Loop**, for both forms of the step. -/
  | T_Loop {Γ : Ctx S} {i n x : Name} {s : Step S} {τ : Ty S} :
      Γ.lookup n = some (.atom S.size) → Γ.lookup x = some τ →
      TStep P Δ ((i, .atom S.size) :: Γ) x s τ → TBody P Δ Γ (.loop i n s x) τ

/-! ### Declarations -/

/-- Table `tab:kernel-conditions`, clause 2a: a required expression is one
operator or one function applied to the parameters of its `requires`, in
order, each once.  A call of a parameter `f` that is an object is the call
of one function. -/
def ReqShape (ps : List (Param S)) : Expr S → Prop
  | .un _ (.var a) => ps.map Param.name = [a]
  | .bin _ (.var a) (.var b) => ps.map Param.name = [a, b]
  | .call _ ts es => ts = ps.map Param.ty ∧ es = ps.map (fun p => .var p.name)
  | .ocall τ (.var a) es =>
      ∃ p rest, ps = p :: rest ∧ a = p.name ∧ τ = p.ty ∧ es = rest.map (fun p => .var p.name)
  | _ => False

/-- A constraint is formed, as "`ᾱ` abstract" in the caption of Figure
`fig:fjlt-static-decl` asks, by no rule of the figures: a concept declared
before, at as many types as it has parameters; a `requires` whose parameters have distinct
names (added in stage 3: two parameters of one name in one scope are
ill-formed C++),
whose types are formed and whose required expressions have the shape of
clause 2a. -/
inductive QOK (P : List (Decl S)) (αs : List Name) : Constr S → Prop
  | concept {C : Name} {σs : List (Ty S)} {βs : List Name} {Qs : List (Constr S)} :
      Decl.concept βs C Qs ∈ P → σs.length = βs.length → (∀ σ ∈ σs, TyOK P αs σ) →
      QOK P αs (.concept C σs)
  | requires {ps : List (Param S)} {rs : List (Req S)} :
      (ps.map Param.name).Nodup → (∀ p ∈ ps, TyOK P αs p.ty) →
      (∀ r ∈ rs, TyOK P αs r.ty ∧ ReqShape ps r.expr) → QOK P αs (.requires ps rs)

/-- The call operator of a struct, if it has one, typed over its parameters
and the fields, under the struct's constraints: the premise of D-Struct
(Table `tab:transcription` lists `CallOK` in its row). -/
inductive CallOK (P : List (Decl S)) (αs : List Name) (Δ : List (Constr S))
    (fs : List (Ty S × Name)) : Option (CallOp S) → Prop
  | none : CallOK P αs Δ fs none
  | some {τ : Ty S} {ps : List (Param S)} {B : Body S} :
      (∀ p ∈ ps, TyOK P αs p.ty) → TyOK P αs τ → TBody P Δ (ctx ps ++ fieldCtx fs) B τ →
      CallOK P αs Δ fs (some ⟨τ, ps, B⟩)

/-- `⊢ D ok`, in the declarations `P` before `D`. -/
inductive DeclOK (P : List (Decl S)) : Decl S → Prop
  /-- **D-Concept**, not in the figures: a concept, its parameters distinct
  and its constraints formed. -/
  | D_Concept {αs : List Name} {C : Name} {Qs : List (Constr S)} :
      αs.Nodup → (∀ Q ∈ Qs, QOK P αs Q) → DeclOK P (.concept αs C Qs)
  /-- **D-Fun**: `∅; x̄:τ̄ ⊢ B : τ`.  That the types are formed is added. -/
  | D_Fun {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S} :
      (∀ p ∈ ps, TyOK P [] p.ty) → TyOK P [] τ → TBody P [] (ctx ps) B τ →
      DeclOK P (.func none τ f ps B)
  /-- **D-Template**: `Q̄; x̄:τ̄ ⊢ B : τ` and `ᾱ` abstract.  "`ᾱ` abstract" is
  written as: `ᾱ` distinct, and every type of the declaration formed over
  `ᾱ`.  That no operator is typed at `α` is in T-Op, whose operands are
  atoms. -/
  | D_Template {αs : List Name} {Qs : List (Constr S)} {τ : Ty S} {f : Name}
      {ps : List (Param S)} {B : Body S} :
      αs.Nodup → (∀ Q ∈ Qs, QOK P αs Q) → (∀ p ∈ ps, TyOK P αs p.ty) → TyOK P αs τ →
      TBody P Qs (ctx ps) B τ → DeclOK P (.func (some ⟨αs, Qs⟩) τ f ps B)
  /-- **D-Struct**: a struct and its call. -/
  | D_Struct {O : Name} {fs : List (Ty S × Name)} {c : Option (CallOp S)} :
      (∀ f ∈ fs, TyOK P [] f.1) → CallOK P [] [] fs c → DeclOK P (.struct none O fs c)
  /-- **D-StructTemplate**: D-Struct at a struct template, a struct template
  and its call, under its constraints, like D-Template. -/
  | D_StructTemplate {αs : List Name} {Qs : List (Constr S)} {O : Name}
      {fs : List (Ty S × Name)} {c : Option (CallOp S)} :
      αs.Nodup → (∀ Q ∈ Qs, QOK P αs Q) → (∀ f ∈ fs, TyOK P αs f.1) → CallOK P αs Qs fs c →
      DeclOK P (.struct (some ⟨αs, Qs⟩) O fs c)

/-- A test (the row "a test" of Table `tab:transcription`):
`static_assert(e)` with `∅;∅ ⊢ e : bool`, in the declarations `P` before
it. -/
def TestOK (P : List (Decl S)) (t : Test S) : Prop := Typed P [] [] t (.atom S.bool)

/-- "A declaration is ok, and a test is typed at `bool`, among the
declarations before it": `pre` are the declarations before the items. -/
def ItemsOK : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => DeclOK pre d ∧ ItemsOK (pre ++ [d]) is
  | pre, .test t :: is => TestOK pre t ∧ ItemsOK pre is

/-- The program's rules, each item in the declarations before it. -/
def Program.ok (p : Program S) : Prop := ItemsOK [] p.items

/-! ### The conditions of Table `tab:kernel-conditions`

Written in the rules: exact types (every rule asks for the type itself); a
template's body uses a value of type `α` only through its constraints (no
operator is typed at `α`); a template it calls requires no more (`T_Use`
asks `Δ ⊩ Q̄[σ̄/ᾱ]`); a required expression's shape (`ReqShape`, in `QOK`);
constraints joined by `&&` (a list); a definition calls only definitions before it (`ItemsOK`); the cast
(`Casts`).

Written below: the guard of an operator with no value at zero; a body assigns
only its own locals and its parameters by value; the variables of a loop; a
local has a name not in scope where it is declared; the type parameters of a
function template deducible; a function called in a required expression
declared before, and none of its name after.

The three rows of clause 2b (one better function, one result type, one
value) are stated in `Jlt.Instances`, with `Unique3`; `Program.admitted` there
holds all of them.  The struct-template row is a theorem there
(`Program.admitted.written_applied`): every type written is formed, the
arguments of an aggregate `O<σ̄>{ē}` by `T_AggUse`. -/

/-- The divisors a test makes safe in its two branches: `d == 0` in the
`else`, `d != 0` in the `then`. -/
def guards (c : Expr S) : List (Expr S) × List (Expr S) :=
  match c with
  | .bin o d (.const z) =>
    match S.zeroTest o z with
    | some true => ([], [d])
    | some false => ([d], [])
    | none => ([], [])
  | _ => ([], [])

mutual
/-- "An operator that has no value at a zero divisor occurs only in the branch
of a choice that tests that divisor against zero": `G` holds the divisors
tested, and the divisor is written the same. -/
def Expr.Guarded (G : List (Expr S)) : Expr S → Prop
  | .var _ => True
  | .const _ => True
  | .un _ e => e.Guarded G
  | .bin _ a b => a.Guarded G ∧ b.Guarded G
  | .pbin _ a d => a.Guarded G ∧ d.Guarded G ∧ d ∈ G
  | .cond c a b => c.Guarded G ∧ a.Guarded ((guards c).1 ++ G) ∧ b.Guarded ((guards c).2 ++ G)
  | .call _ _ es => Expr.GuardedL G es
  | .ocall _ e es => e.Guarded G ∧ Expr.GuardedL G es
  | .agg _ es => Expr.GuardedL G es
  | .mem _ e _ => e.Guarded G
  | .cast _ e => e.Guarded G
  | .cid _ _ _ => True
def Expr.GuardedL (G : List (Expr S)) : List (Expr S) → Prop
  | [] => True
  | e :: es => e.Guarded G ∧ Expr.GuardedL G es
end

def Step.Guarded : Step S → Prop
  | .assign _ e => e.Guarded []
  | .ite c _ a _ b => c.Guarded [] ∧ a.Guarded (guards c).1 ∧ b.Guarded (guards c).2

/-- The conditions on a body: guards (above); "a body assigns only to its own
locals and to its parameters passed by value" (clause 1b), with `ro` the
names it may not assign; "in a loop, `n` is a variable … other than `x` and
`i`, and `i` is other than `x`" (clause 3). -/
def Body.Cond (ro : List Name) : Body S → Prop
  | .decl _ x e B => e.Guarded [] ∧ B.Cond (ro.filter (· ≠ x))
  | .ret e => e.Guarded []
  | .ite c a b => c.Guarded [] ∧ a.Guarded (guards c).1 ∧ b.Guarded (guards c).2
  | .loop i n s x => x ∉ ro ∧ n ≠ x ∧ n ≠ i ∧ i ≠ x ∧ s.Guarded

/-- The parameters a body may not assign: those not passed by value. -/
def readOnly (ps : List (Param S)) : List Name :=
  (ps.filter (fun p => p.mode ≠ .val)).map Param.name

/-- The conditions on a declaration.  The fields are read only in a call
operator, which is `const`. -/
def Decl.Cond : Decl S → Prop
  | .func _ _ _ ps B => B.Cond (readOnly ps)
  | .struct _ _ fs (some c) => c.body.Cond (readOnly c.params ++ fs.map Prod.snd)
  | _ => True

/-- "A local has a name that is not in scope where it is declared", with `sc`
the names in scope: the parameters, the fields of the enclosing struct, the
locals before.  The name of a local is in scope in its own initialiser
([basic.scope.pdecl]/1), while `T_Decl` types the initialiser before binding
the name; the condition keeps the two readings of a name the same.  The
counter `i` of a loop is not asked: its initialiser is `0`, which names no
variable, and in the step `T_Loop` and `E_Loop` bind it as C++ does. -/
def Body.Fresh (sc : List Name) : Body S → Prop
  | .decl _ x _ B => x ∉ sc ∧ B.Fresh (x :: sc)
  | _ => True

/-- The names in scope of each body of a declaration fresh: in a function its
parameters, in a call operator its parameters and the fields. -/
def Decl.Fresh : Decl S → Prop
  | .func _ _ _ ps B => B.Fresh (ps.map Param.name)
  | .struct _ _ fs (some c) => c.body.Fresh (c.params.map Param.name ++ fs.map Prod.snd)
  | _ => True

mutual
/-- The type parameter `α` occurs in `τ`. -/
def Ty.Occurs (α : Name) : Ty S → Prop
  | .var β => β = α
  | .atom _ => False
  | .str _ => False
  | .app _ τs => Ty.OccursL α τs
/-- `α` occurs in one of `τs`. -/
def Ty.OccursL (α : Name) : List (Ty S) → Prop
  | [] => False
  | τ :: τs => τ.Occurs α ∨ Ty.OccursL α τs
end

/-- Table `tab:kernel-conditions`: "every type parameter of a function
template can be deduced from the types of its parameters".  A call `f(ē)` names no template arguments,
so C++ deduces them from the arguments, and "if a template parameter is used
only in non-deduced contexts and is not explicitly specified, template
argument deduction fails" ([temp.deduct.type]/4); in a requires-expression
that makes the requirement false, not ill-formed ([expr.prim.req.general]/5),
while `T_Use` accepts any `σ̄`.  The non-deduced contexts of
[temp.deduct.type]/5 (a nested-name-specifier, a `decltype`, a non-type
argument, a default argument, …) cannot be written in the types of FJlt,
`α | b | O | O<τ̄>`, and `T` and `O<T̄>` are forms of /8 from which `T` is
deduced; so "deducible" is "occurs in the type of some parameter".

The call operator of a struct template needs no such condition: it is no
template of its own ([temp.mem.func]), its type parameters are those of the
struct, fixed by the type `O<σ̄>` of the object (`T_ObjUse`), and `O<σ̄>{ē}`
writes `σ̄` (`T_AggUse`). -/
def Decl.Deducible : Decl S → Prop
  | .func (some h) _ _ ps _ => ∀ α ∈ h.params, ∃ p ∈ ps, p.ty.Occurs α
  | _ => True

/-- The functions called in the required expressions of a constraint. -/
def Constr.reqCalls : Constr S → List Name
  | .concept _ _ => []
  | .requires _ rs => rs.filterMap fun r => match r.expr with
    | .call g _ _ => some g
    | _ => none

/-- The functions called in the required expressions of a declaration: of a
concept's constraints, or of a template's header. -/
def Decl.reqCalls : Decl S → List Name
  | .concept _ _ Qs => Qs.flatMap Constr.reqCalls
  | .func (some h) _ _ _ _ => h.reqs.flatMap Constr.reqCalls
  | .struct (some h) _ _ _ => h.reqs.flatMap Constr.reqCalls
  | _ => []

/-- The name of a function or function template. -/
def Decl.fname : Decl S → Option Name
  | .func _ _ f _ _ => some f
  | _ => none

/-- Table `tab:kernel-conditions`, clause 3: "A definition calls only
definitions before it", for the calls in required expressions: `Ent` checks a requirement in the declarations
before the point where it is asked, not before the concept or template that
states it.  So each function called in a required expression is declared
before the declaration that states it, and no function of that name is
declared after it: a later overload would be reached by `Ent` but, at an atom,
not by C++'s lookup from the concept's definition ([temp.dep.candidate]). -/
def ItemsReq : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is =>
    (∀ g ∈ d.reqCalls, ∃ e ∈ pre, e.fname = some g) ∧
    (∀ g, d.fname = some g → ∀ e ∈ pre, g ∉ e.reqCalls) ∧ ItemsReq (pre ++ [d]) is
  | pre, .test _ :: is => ItemsReq pre is

mutual
/-- The rows of Table `tab:kernel-conditions` on a concept that stands as an
expression, "A concept that stands as an expression has closed types as its
arguments" and, there, "a constraint that the standard says is satisfied
holds by the rules": each `C<σ̄>` of the expression is at closed types, and its annotation is `true`
exactly where `⊩ C<σ̄>` holds in the declarations `P` before it.  Satisfaction
is decided at the point of the concept-id; a program where it would differ at
another point is ill-formed, no diagnostic required ([temp.constr.atomic]/3). -/
def Expr.Sat (P : List (Decl S)) : Expr S → Prop
  | .var _ => True
  | .const _ => True
  | .un _ e => e.Sat P
  | .bin _ a b => a.Sat P ∧ b.Sat P
  | .pbin _ a b => a.Sat P ∧ b.Sat P
  | .cond c a b => c.Sat P ∧ a.Sat P ∧ b.Sat P
  | .call _ _ es => Expr.SatL P es
  | .ocall _ e es => e.Sat P ∧ Expr.SatL P es
  | .agg _ es => Expr.SatL P es
  | .mem _ e _ => e.Sat P
  | .cast _ e => e.Sat P
  | .cid C σs b => (∀ σ ∈ σs, TyOK P [] σ) ∧ (b = true ↔ Ent P [] (.concept C σs))
def Expr.SatL (P : List (Decl S)) : List (Expr S) → Prop
  | [] => True
  | e :: es => e.Sat P ∧ Expr.SatL P es
end

def Step.Sat (P : List (Decl S)) : Step S → Prop
  | .assign _ e => e.Sat P
  | .ite c _ a _ b => c.Sat P ∧ a.Sat P ∧ b.Sat P

def Body.Sat (P : List (Decl S)) : Body S → Prop
  | .decl _ _ e B => e.Sat P ∧ B.Sat P
  | .ret e => e.Sat P
  | .ite c a b => c.Sat P ∧ a.Sat P ∧ b.Sat P
  | .loop _ _ s _ => s.Sat P

/-- The concept-ids of a declaration, in the declarations `P` before it. -/
def Decl.Sat (P : List (Decl S)) : Decl S → Prop
  | .func _ _ _ _ B => B.Sat P
  | .struct _ _ _ (some c) => c.body.Sat P
  | _ => True

/-- `Expr.Sat` for each declaration and each test, among the declarations
before it. -/
def ItemsSat : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => d.Sat pre ∧ ItemsSat (pre ++ [d]) is
  | pre, .test t :: is => t.Sat pre ∧ ItemsSat pre is

/-- No function template names itself in the required expressions of its
own header.  In C++ the name of a function template is declared after its
declarator ([basic.scope.pdecl]/1), so the requires-clause in the
template-head, which precedes the declarator, does not find the template
itself; `ItemsReq` asks that every function so called be declared before, and
none of its name after, but does not exclude the declaration itself. -/
def NoSelfReq (ds : List (Decl S)) : Prop :=
  ∀ d ∈ ds, ∀ g, d.fname = some g → g ∉ d.reqCalls

/-- `NoSelfReq`, checked by computation. -/
def noSelfCheck (ds : List (Decl S)) : Bool :=
  ds.all fun d => match d.fname with
    | some g => !(d.reqCalls.contains g)
    | none => true

theorem noSelf_of_check {ds : List (Decl S)} (h : noSelfCheck ds = true) : NoSelfReq ds := by
  intro d hd g hg hm
  have := List.all_eq_true.1 h d hd
  rw [hg] at this
  simp only [Bool.not_eq_true'] at this
  have hc : d.reqCalls.contains g = true := List.elem_eq_true_of_mem hm
  rw [hc] at this
  exact Bool.noConfusion this

/-- The tests of a sequence of items, in order. -/
def Item.tests : List (Item S) → List (Test S)
  | [] => []
  | .decl _ :: is => Item.tests is
  | .test t :: is => t :: Item.tests is

/-! ### What deducibility buys -/

mutual
/-- Where two substitutions give a type the same instance, they agree on each
type parameter that occurs in it. -/
theorem Ty.subst_agree {θ θ' : TSubst S} {α : Name} :
    ∀ τ : Ty S, τ.subst θ = τ.subst θ' → τ.Occurs α →
      (θ.lookup α).getD (.var α) = (θ'.lookup α).getD (.var α)
  | .var β, h, ho => by
    simp only [Ty.Occurs] at ho; subst ho; simpa only [Ty.subst] using h
  | .atom _, _, ho => ho.elim
  | .str _, _, ho => ho.elim
  | .app _ τs, h, ho => by
    simp only [Ty.subst, Ty.app.injEq, true_and] at h
    exact Ty.substL_agree τs h ho
theorem Ty.substL_agree {θ θ' : TSubst S} {α : Name} :
    ∀ τs : List (Ty S), Ty.substL θ τs = Ty.substL θ' τs → Ty.OccursL α τs →
      (θ.lookup α).getD (.var α) = (θ'.lookup α).getD (.var α)
  | [], _, ho => ho.elim
  | τ :: τs, h, ho => by
    simp only [Ty.substL, List.cons.injEq] at h
    rcases ho with ho | ho
    · exact Ty.subst_agree τ h.1 ho
    · exact Ty.substL_agree τs h.2 ho
end

/-- At as many types as parameters, `[σ̄/ᾱ]` has an entry for each `α ∈ ᾱ`. -/
theorem TSubst.lookup_mk {α : Name} :
    ∀ {αs : List Name} {σs : List (Ty S)}, α ∈ αs → σs.length = αs.length →
      ∃ σ, (TSubst.mk αs σs).lookup α = some σ
  | β :: αs, σ :: σs, hα, hl => by
    by_cases h : α = β
    · subst h; exact ⟨σ, by simp [TSubst.mk]⟩
    · have hα' : α ∈ αs := by simpa [h] using hα
      obtain ⟨σ', hσ'⟩ := TSubst.lookup_mk (σs := σs) hα' (by simpa using hl)
      have hb : (α == β) = false := beq_false_of_ne h
      exact ⟨σ', by simpa [TSubst.mk, List.lookup, hb] using hσ'⟩
  | [], _, hα, _ => nomatch hα
  | _ :: _, [], _, hl => nomatch hl

/-- At distinct parameters, `[σ̄/ᾱ]` is determined by its entries. -/
theorem TSubst.mk_inj :
    ∀ {αs : List Name} {σs σs' : List (Ty S)}, αs.Nodup → σs.length = αs.length →
      σs'.length = αs.length →
      (∀ α ∈ αs, (TSubst.mk αs σs).lookup α = (TSubst.mk αs σs').lookup α) → σs = σs'
  | [], [], [], _, _, _, _ => rfl
  | α :: αs, σ :: σs, σ' :: σs', hnd, hl, hl', h => by
    have hnd' := List.nodup_cons.mp hnd
    have h0 := h α (List.Mem.head _)
    simp only [TSubst.mk, List.zip_cons_cons, List.lookup, beq_self_eq_true,
      Option.some.injEq] at h0
    subst h0
    congr 1
    refine TSubst.mk_inj hnd'.2 (by simpa using hl) (by simpa using hl') fun β hβ => ?_
    have hne : β ≠ α := fun e => hnd'.1 (e ▸ hβ)
    have hb : (β == α) = false := beq_false_of_ne hne
    have := h β (List.Mem.tail _ hβ)
    simpa [TSubst.mk, List.lookup, hb] using this

/-- **Deduction is unique.**  For a deducible template, two substitutions of
types for its type parameters that give its parameters the same types agree
on every type parameter. -/
theorem deduce_agree {h : Header S} {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hD : (Decl.func (some h) τ f ps B).Deducible) {σs σs' : List (Ty S)}
    (hl : σs.length = h.params.length) (hl' : σs'.length = h.params.length)
    (heq : ps.map (fun p => p.ty.subst (TSubst.mk h.params σs)) =
      ps.map (fun p => p.ty.subst (TSubst.mk h.params σs'))) :
    ∀ α ∈ h.params, (TSubst.mk h.params σs).lookup α = (TSubst.mk h.params σs').lookup α := by
  intro α hα
  obtain ⟨p, hp, ho⟩ := hD α hα
  have hagree := Ty.subst_agree p.ty (List.map_inj_left.mp heq p hp) ho
  obtain ⟨σ, hσ⟩ := TSubst.lookup_mk hα hl
  obtain ⟨σ', hσ'⟩ := TSubst.lookup_mk hα hl'
  rw [hσ, hσ'] at hagree ⊢
  simpa using hagree

/-- **Deduction is unique**, at distinct type parameters (as `D_Template`
asks): the types `σ̄` are determined by the types of the parameters. -/
theorem deduce_unique {h : Header S} {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hD : (Decl.func (some h) τ f ps B).Deducible) (hnd : h.params.Nodup) {σs σs' : List (Ty S)}
    (hl : σs.length = h.params.length) (hl' : σs'.length = h.params.length)
    (heq : ps.map (fun p => p.ty.subst (TSubst.mk h.params σs)) =
      ps.map (fun p => p.ty.subst (TSubst.mk h.params σs'))) : σs = σs' :=
  TSubst.mk_inj hnd hl hl' (deduce_agree hD hl hl' heq)

/-- **Corollary for `T_Use`.**  The annotation `ts` of a call, the types of
its arguments (`TArgs P Δ Γ es ts`), fixes the `σ̄` at which `T_Use` types the
call by a deducible template with distinct type parameters, and so the type
it gives the call. -/
theorem use_unique {αs : List Name} {Qs : List (Constr S)} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S}
    (hD : (Decl.func (some ⟨αs, Qs⟩) τ f ps B).Deducible) (hnd : αs.Nodup)
    {ts σs σs' : List (Ty S)} (hl : σs.length = αs.length) (hl' : σs'.length = αs.length)
    (h₁ : ts = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)))
    (h₂ : ts = ps.map (fun p => p.ty.subst (TSubst.mk αs σs'))) :
    σs = σs' ∧ τ.subst (TSubst.mk αs σs) = τ.subst (TSubst.mk αs σs') := by
  have := deduce_unique (h := ⟨αs, Qs⟩) hD hnd hl hl' (h₁ ▸ h₂)
  subst this
  exact ⟨rfl, rfl⟩

/-! ## Dynamic rules (Figure `fig:fjlt-dynamic`) -/

/-- `v ::= c | (v̄)`: a constant of an atom, or a tuple.  The paper writes
`O{v̄}`; here the value carries no class name. -/
inductive Value (S : Atoms) where
  | atom : S.V → Value S
  | tuple : List (Value S) → Value S

/-- `conv_τ(v)`: at an atom `S.castFn`, at any other type `v`. -/
def Value.conv : Value S → Ty S → Value S
  | .atom c, .atom b => .atom (S.castFn b c)
  | v, _ => v

/-- `conv_τ(v)` is `v` at the type of `v`. -/
theorem Value.conv_self (c : S.V) : (Value.atom c).conv (.atom (S.atomOf c)) = .atom c := by
  simp only [Value.conv, S.castFn_self]

/-- The value of a required expression where its result is used: `v` for
`same_as`, `conv_τ(v)` for `convertible_to<τ>`. -/
def Req.out (r : Req S) (v : Value S) : Value S :=
  match r.res with
  | .sameAs => v
  | .convertibleTo => v.conv r.ty

/-- **Where the required expression's atom widens to the required type**, the
value of a `convertible_to<b>` requirement where its result is used, the
conversion `conv_b`, denotes the integer of the expression's value, of atom
`b` ([conv.integral]/3). -/
theorem Req.out_widen (r : Req S) {c : S.V} {b : S.A} (hr : r.res = .convertibleTo)
    (hτ : r.ty = .atom b) (hw : S.Widens (S.atomOf c) b) :
    r.out (.atom c) = .atom (S.castFn b c) ∧ S.atomOf (S.castFn b c) = b ∧
      S.toInt (S.castFn b c) = S.toInt c := by
  refine ⟨?_, S.castFn_rep hw.1 hw.2.1 (hw.2.2 c rfl)⟩
  simp only [Req.out, hr, hτ, Value.conv]

/-- `η`, the values of the variables in scope. -/
abbrev Env (S : Atoms) := List (Name × Value S)

/-- `[x̄ ↦ v̄]` -/
def bindParams (ps : List (Param S)) (vs : List (Value S)) : Env S := (ps.map Param.name).zip vs

/-- The fields of an object, by name, in the body of its call operator. -/
def bindFields (fs : List (Ty S × Name)) (ws : List (Value S)) : Env S := (fs.map Prod.snd).zip ws

/-- The struct a type names. -/
def Ty.head : Ty S → Option Name
  | .str O => some O
  | .app O _ => some O
  | _ => none

mutual
/-- `η ⊢ e ⇓ v`. -/
inductive Eval (P : List (Decl S)) : Env S → Expr S → Value S → Prop
  /-- **E-Var** -/
  | E_Var {η : Env S} {x : Name} {v : Value S} :
      η.lookup x = some v → Eval P η (.var x) v
  /-- **E-Const** -/
  | E_Const {η : Env S} {c : S.V} : Eval P η (.const c) (.atom c)
  /-- **E-Un**: `v = ⊖ v₁`. -/
  | E_Un {η : Env S} {u : S.USym} {e : Expr S} {v w : S.V} :
      Eval P η e (.atom v) → w = S.unFn u v → Eval P η (.un u e) (.atom w)
  /-- **E-Op**: `v = v₁ ⊕ v₂`. -/
  | E_Op {η : Env S} {o : S.BSym} {e₁ e₂ : Expr S} {v₁ v₂ v : S.V} :
      Eval P η e₁ (.atom v₁) → Eval P η e₂ (.atom v₂) → v = S.binFn o v₁ v₂ →
      Eval P η (.bin o e₁ e₂) (.atom v)
  /-- **E-Div**: `⊘`, an operator with no value at a zero divisor, evaluated
  as E-Op evaluates `⊕` where it has a value: it has one here. -/
  | E_Div {η : Env S} {o : S.PSym} {e₁ e₂ : Expr S} {v₁ v₂ v : S.V} :
      Eval P η e₁ (.atom v₁) → Eval P η e₂ (.atom v₂) → S.pbinFn o v₁ v₂ = some v →
      Eval P η (.pbin o e₁ e₂) (.atom v)
  /-- **E-True** -/
  | E_True {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      Eval P η e₀ (.atom S.tt) → Eval P η e₁ v → Eval P η (.cond e₀ e₁ e₂) v
  /-- **E-False** -/
  | E_False {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      Eval P η e₀ (.atom S.ff) → Eval P η e₂ v → Eval P η (.cond e₀ e₁ e₂) v
  /-- **E-Call**: `τ f(τ̄ x̄) { B }`, a function whose parameter types are the
  annotation. -/
  | E_Call {η : Env S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {τ : Ty S}
      {ps : List (Param S)} {B : Body S} {vs : List (Value S)} {v : Value S} :
      Decl.func none τ f ps B ∈ P → ts = ps.map Param.ty → EArgs P η es vs →
      EBody P (bindParams ps vs) B v → Eval P η (.call f ts es) v
  /-- **E-Use**: `B'` the instance of `f` at `σ̄`, here the instance of the
  whole declaration, whose parameter types are the annotation; then as
  E-Call. -/
  | E_Use {η : Env S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {h : Header S}
      {τ₀ : Ty S} {ps₀ : List (Param S)} {B₀ : Body S}
      {σs : List (Ty S)} {τ : Ty S} {ps : List (Param S)} {B' : Body S}
      {vs : List (Value S)} {v : Value S} :
      Decl.func (some h) τ₀ f ps₀ B₀ ∈ P →
      (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f ps B') →
      ts = ps.map Param.ty →
      EArgs P η es vs → EBody P (bindParams ps vs) B' v → Eval P η (.call f ts es) v
  /-- **E-Obj**: `e(ē)` at a struct `O`, its call operator, with the fields
  and the parameters in scope. -/
  | E_Obj {η : Env S} {O : Name} {e : Expr S} {es : List (Expr S)} {ws : List (Value S)}
      {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
      {vs : List (Value S)} {v : Value S} :
      Eval P η e (.tuple ws) → Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ P →
      EArgs P η es vs → EBody P (bindParams ps vs ++ bindFields fs ws) B v →
      Eval P η (.ocall (.str O) e es) v
  /-- **E-ObjUse**: E-Obj at a struct template, `e(ē)` at `O<σ̄>`, the call
  operator of the instance. -/
  | E_ObjUse {η : Env S} {O : Name} {σs : List (Ty S)} {e : Expr S} {es : List (Expr S)}
      {ws : List (Value S)} {h : Header S} {fs₀ : List (Ty S × Name)} {c₀ : Option (CallOp S)}
      {fs : List (Ty S × Name)} {τ : Ty S}
      {ps : List (Param S)} {B : Body S} {vs : List (Value S)} {v : Value S} :
      Eval P η e (.tuple ws) → Decl.struct (some h) O fs₀ c₀ ∈ P →
      (Decl.struct (some h) O fs₀ c₀).inst σs = some (.struct none O fs (some ⟨τ, ps, B⟩)) →
      EArgs P η es vs → EBody P (bindParams ps vs ++ bindFields fs ws) B v →
      Eval P η (.ocall (.app O σs) e es) v
  /-- **E-Agg**, with a tuple for `O{v̄}`. -/
  | E_Agg {η : Env S} {τ : Ty S} {es : List (Expr S)} {vs : List (Value S)} :
      EArgs P η es vs → Eval P η (.agg τ es) (.tuple vs)
  /-- **E-Mem**: `y` the `k`th field of `O`, `O` from the annotation. -/
  | E_Mem {η : Env S} {τ : Ty S} {e : Expr S} {y : Name} {vs : List (Value S)} {O : Name}
      {h : Option (Header S)} {fs : List (Ty S × Name)} {c : Option (CallOp S)} {k : Nat}
      {v : Value S} :
      Eval P η e (.tuple vs) → τ.head = some O → Decl.struct h O fs c ∈ P →
      fieldIdx fs y = some k → vs[k]? = some v → Eval P η (.mem τ e y) v
  /-- **E-Cast**: `conv_τ(v)`. -/
  | E_Cast {η : Env S} {τ : Ty S} {e : Expr S} {v w : Value S} :
      Eval P η e v → w = v.conv τ → Eval P η (.cast τ e) w
  /-- **E-Cid**: `C<σ̄>`, the value of its annotation. -/
  | E_Cid {η : Env S} {C : Name} {σs : List (Ty S)} {b : Bool} :
      Eval P η (.cid C σs b) (.atom (S.ofBool b))

/-- `η ⊢ eᵢ ⇓ vᵢ` for each `i`, the premises that the rules write with a
bar. -/
inductive EArgs (P : List (Decl S)) : Env S → List (Expr S) → List (Value S) → Prop
  | nil {η : Env S} : EArgs P η [] []
  | cons {η : Env S} {e : Expr S} {es : List (Expr S)} {v : Value S} {vs : List (Value S)} :
      Eval P η e v → EArgs P η es vs → EArgs P η (e :: es) (v :: vs)

/-- `η ⊢ s ⇓ v`, the value a step assigns. -/
inductive EStep (P : List (Decl S)) : Env S → Step S → Value S → Prop
  /-- **E-Assign** -/
  | E_Assign {η : Env S} {x : Name} {e : Expr S} {v : Value S} :
      Eval P η e v → EStep P η (.assign x e) v
  /-- **E-StepTrue**: E-True at a step with a branch. -/
  | E_StepTrue {η : Env S} {e₀ e₁ e₂ : Expr S} {x y : Name} {v : Value S} :
      Eval P η e₀ (.atom S.tt) → Eval P η e₁ v → EStep P η (.ite e₀ x e₁ y e₂) v
  /-- **E-StepFalse**: E-False at a step with a branch. -/
  | E_StepFalse {η : Env S} {e₀ e₁ e₂ : Expr S} {x y : Name} {v : Value S} :
      Eval P η e₀ (.atom S.ff) → Eval P η e₂ v → EStep P η (.ite e₀ x e₁ y e₂) v

/-- `η ⊢ B ⇓ v`. -/
inductive EBody (P : List (Decl S)) : Env S → Body S → Value S → Prop
  /-- **E-Decl**: `σ x = e;`. -/
  | E_Decl {η : Env S} {σ : Ty S} {x : Name} {e : Expr S} {B : Body S} {v w : Value S} :
      Eval P η e v → EBody P ((x, v) :: η) B w → EBody P η (.decl σ x e B) w
  /-- **E-Return**: `return e;`. -/
  | E_Return {η : Env S} {e : Expr S} {v : Value S} :
      Eval P η e v → EBody P η (.ret e) v
  /-- **E-BranchTrue**: E-True at a body with a branch,
  `if (e) return e; else return e;`. -/
  | E_BranchTrue {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      Eval P η e₀ (.atom S.tt) → Eval P η e₁ v → EBody P η (.ite e₀ e₁ e₂) v
  /-- **E-BranchFalse**: E-False at a body with a branch. -/
  | E_BranchFalse {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      Eval P η e₀ (.atom S.ff) → Eval P η e₂ v → EBody P η (.ite e₀ e₁ e₂) v
  /-- **E-Loop**: `η(n) = m`, `w₀ = η(x)`, and
  `η[x ↦ w_k, i ↦ k] ⊢ s ⇓ w_{k+1}` for `k < m`; the value is `w_m`.  The
  paper's `m` is a value of `size_t` and also the number of steps; here
  `S.count c` is the number, and `S.index k` the value of `i`. -/
  | E_Loop {η : Env S} {i n x : Name} {s : Step S} {c : S.V} {w : Nat → Value S} {v : Value S} :
      η.lookup n = some (.atom c) → η.lookup x = some (w 0) →
      (∀ k, k < S.count c → EStep P ((i, .atom (S.index k)) :: (x, w k) :: η) s (w (k + 1))) →
      v = w (S.count c) → EBody P η (.loop i n s x) v
end

/-- **The value of an implicit conversion that does not narrow** (with
`Typed.T_Widen`): the cast `static_cast<b>(e)` of a value `c` of an atom that
`b` widens has a value, of atom `b`, that denotes the integer of `c`, as
[conv.integral]/3 says ("if the value can be represented by the destination
type, it is unchanged"). -/
theorem Eval.widen {P : List (Decl S)} {η : Env S} {e : Expr S} {c : S.V} {b : S.A}
    (hw : S.Widens (S.atomOf c) b) (he : Eval P η e (.atom c)) :
    Eval P η (.cast (.atom b) e) (.atom (S.castFn b c)) ∧ S.atomOf (S.castFn b c) = b ∧
      S.toInt (S.castFn b c) = S.toInt c :=
  ⟨.E_Cast he rfl, S.castFn_rep hw.1 hw.2.1 (hw.2.2 c rfl)⟩

/-- A test holds (the row "a test" of Table `tab:transcription`):
`∅ ⊢ e ⇓ true`, in the declarations `P` before it. -/
def TestHolds (P : List (Decl S)) (t : Test S) : Prop := Eval P [] t (.atom S.tt)

/-- "A test is evaluated among the declarations before it." -/
def ItemsHold : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => ItemsHold (pre ++ [d]) is
  | pre, .test t :: is => TestHolds pre t ∧ ItemsHold pre is

/-- Every test of the program holds, each in the declarations before it. -/
def Program.holds (p : Program S) : Prop := ItemsHold [] p.items


/-! ## One instance: `byte`, `unsigned`, `size_t`, `bool`, `unsigned long long`, `int`

`byte` is `BitVec 8`, `unsigned` is
`BitVec 32`, `size_t` and `unsigned long long` are `BitVec 64`, arithmetic
modulo `2^N`
([basic.fundamental]/2).  `int` is `BitVec 32` too, the bits of its value
in two's complement ([basic.fundamental]/1, [conv.integral]/3), with the
width of `unsigned` ([basic.fundamental]/2); it has `==`, `!=`
and `<`, and no arithmetic, whose overflow is undefined ([expr.pre]/4). -/

namespace Four

/-- `byte`, `unsigned`, `size_t`, `bool`, and `unsigned long long` (`ull`),
the parameter type of a numeric literal operator ([over.literal]/3); `ull` is a type of its own, though here of 64 bits as `size_t`;
and `int`, the one signed atom. -/
inductive A where
  | byte | uint | size | bool | ull | int
deriving DecidableEq, Repr

inductive V where
  | byte (x : BitVec 8)
  | uint (x : BitVec 32)
  | size (x : BitVec 64)
  | bool (b : Bool)
  | ull (x : BitVec 64)
  | int (x : BitVec 32)
deriving DecidableEq, Repr

def V.atom : V → A
  | .byte _ => .byte
  | .uint _ => .uint
  | .size _ => .size
  | .bool _ => .bool
  | .ull _ => .ull
  | .int _ => .int

/-- `~` (at `byte`, `unsigned`, `size_t`), unary `-` (at the unsigned
integers), `!` (at `bool`).  `~` at `bool` promotes to `int`
([expr.unary.op]/10, [conv.prom]/6); it is not typed here, though `int` is an
atom (Listing 2's `!HasBitFlip<bool>`, whose `same_as<bool>` an `int` would
not meet either). -/
inductive U where
  | compl | neg | not

/-- `==`, `!=` (at each atom), `<` (the integers but `bool`), `&` (`byte` and the
unsigned integers), `+`, `-` (unsigned integers), `&&` (`bool`, both operands
evaluated: under the guard condition no operand lacks a value). -/
inductive B where
  | eq | ne | lt | band | add | sub | land

/-- `%`, with no value at a zero divisor ([expr.mul]/4). -/
inductive Pt where
  | mod

def unTy : U → A → Option A
  | .compl, .byte => some .byte
  | .compl, .uint => some .uint
  | .compl, .size => some .size
  | .compl, .ull => some .ull
  | .neg, .uint => some .uint
  | .neg, .size => some .size
  | .neg, .ull => some .ull
  | .not, .bool => some .bool
  | _, _ => none

def unFn : U → V → V
  | .compl, .byte x => .byte (~~~x)
  | .compl, .uint x => .uint (~~~x)
  | .compl, .size x => .size (~~~x)
  | .compl, .ull x => .ull (~~~x)
  | .neg, .uint x => .uint (-x)
  | .neg, .size x => .size (-x)
  | .neg, .ull x => .ull (-x)
  | .not, .bool b => .bool (!b)
  | _, v => v

def binTy : B → A → A → Option A
  | .eq, a, b => if a = b then some .bool else none
  | .ne, a, b => if a = b then some .bool else none
  | .lt, .uint, .uint => some .bool
  | .lt, .size, .size => some .bool
  | .lt, .ull, .ull => some .bool
  | .lt, .int, .int => some .bool
  | .band, .byte, .byte => some .byte
  | .band, .uint, .uint => some .uint
  | .band, .size, .size => some .size
  | .band, .ull, .ull => some .ull
  | .add, .uint, .uint => some .uint
  | .add, .size, .size => some .size
  | .add, .ull, .ull => some .ull
  | .sub, .uint, .uint => some .uint
  | .sub, .size, .size => some .size
  | .sub, .ull, .ull => some .ull
  | .land, .bool, .bool => some .bool
  | _, _, _ => none

/-- The number a value denotes, at `int` the number its bits denote
unsigned. -/
def V.toNat : V → Nat
  | .byte x => x.toNat
  | .uint x => x.toNat
  | .size x => x.toNat
  | .bool b => b.toNat
  | .ull x => x.toNat
  | .int x => x.toNat

/-- The integer a value denotes: at `int` its bits read in two's complement
([basic.fundamental]/1), at any other atom `V.toNat`. -/
def V.toInt : V → Int
  | .int x => x.toInt
  | v => v.toNat

/-- Total; off the declared atoms the value is of no account, except that `==`
and `!=` of two atoms compare the numbers they denote, so that a divisor the
test against zero rejects is no zero whatever its atom (`pbin_guard`). -/
def binFn : B → V → V → V
  | .eq, .byte x, .byte y => .bool (decide (x = y))
  | .eq, .uint x, .uint y => .bool (decide (x = y))
  | .eq, .size x, .size y => .bool (decide (x = y))
  | .eq, .bool x, .bool y => .bool (decide (x = y))
  | .eq, .ull x, .ull y => .bool (decide (x = y))
  | .eq, .int x, .int y => .bool (decide (x = y))
  | .eq, a, b => .bool (decide (a.toNat = b.toNat))
  | .ne, .byte x, .byte y => .bool (!decide (x = y))
  | .ne, .uint x, .uint y => .bool (!decide (x = y))
  | .ne, .size x, .size y => .bool (!decide (x = y))
  | .ne, .bool x, .bool y => .bool (!decide (x = y))
  | .ne, .ull x, .ull y => .bool (!decide (x = y))
  | .ne, .int x, .int y => .bool (!decide (x = y))
  | .ne, a, b => .bool (!decide (a.toNat = b.toNat))
  | .lt, .uint x, .uint y => .bool (BitVec.ult x y)
  | .lt, .size x, .size y => .bool (BitVec.ult x y)
  | .lt, .ull x, .ull y => .bool (BitVec.ult x y)
  | .lt, .int x, .int y => .bool (BitVec.slt x y)
  | .lt, _, _ => .bool false
  | .band, .byte x, .byte y => .byte (x &&& y)
  | .band, .uint x, .uint y => .uint (x &&& y)
  | .band, .size x, .size y => .size (x &&& y)
  | .band, .ull x, .ull y => .ull (x &&& y)
  | .add, .uint x, .uint y => .uint (x + y)
  | .add, .size x, .size y => .size (x + y)
  | .add, .ull x, .ull y => .ull (x + y)
  | .sub, .uint x, .uint y => .uint (x - y)
  | .sub, .size x, .size y => .size (x - y)
  | .sub, .ull x, .ull y => .ull (x - y)
  | .land, .bool x, .bool y => .bool (x && y)
  | .land, _, _ => .bool false
  | _, v, _ => v

def pbinTy : Pt → A → A → Option A
  | .mod, .uint, .uint => some .uint
  | .mod, .size, .size => some .size
  | .mod, .ull, .ull => some .ull
  | _, _, _ => none

def pbinFn : Pt → V → V → Option V
  | .mod, .uint x, .uint y => if y = 0 then none else some (.uint (x % y))
  | .mod, .size x, .size y => if y = 0 then none else some (.size (x % y))
  | .mod, .ull x, .ull y => if y = 0 then none else some (.ull (x % y))
  | _, _, _ => none

def zeroTest : B → V → Option Bool
  | .eq, .uint z => if z = 0 then some true else none
  | .eq, .size z => if z = 0 then some true else none
  | .ne, .uint z => if z = 0 then some false else none
  | .ne, .size z => if z = 0 then some false else none
  | .eq, .ull z => if z = 0 then some true else none
  | .ne, .ull z => if z = 0 then some false else none
  | _, _ => none

def inc : V → V
  | .size x => .size (x + 1)
  | v => v

def count : V → Nat
  | .size x => x.toNat
  | _ => 0

/-- The integral atoms: all but `byte`, an enumeration ([cstddef.syn]). -/
def integral : A → Bool
  | .byte => false
  | _ => true

/-- An atom to itself, an integral atom to an integral atom or to `byte`. -/
def castable (a b : A) : Bool := a == b || (integral a && (integral b || b == .byte))

/-- `v mod 2^N`, of the integer `v` denotes ([conv.integral]/3, for a signed
and an unsigned target alike; for `byte`, [expr.static.cast]/10), at `bool`
whether `v` is not zero ([conv.bool]); `false` and `true` are `0` and `1`
([conv.prom]/6).  At `int` the result is the `N`-bit representation of that
value; `v` is not zero when its bits are not, so `bool` reads `V.toNat`. -/
def castFn : A → V → V
  | .byte, v => .byte (BitVec.ofInt 8 v.toInt)
  | .uint, v => .uint (BitVec.ofInt 32 v.toInt)
  | .size, v => .size (BitVec.ofInt 64 v.toInt)
  | .bool, v => .bool (v.toNat != 0)
  | .ull, v => .ull (BitVec.ofInt 64 v.toInt)
  | .int, v => .int (BitVec.ofInt 32 v.toInt)

theorem unTy_ok (u : U) (v : V) (b : A) (h : unTy u v.atom = some b) : (unFn u v).atom = b := by
  cases u <;> cases v <;> simp [unTy, unFn, V.atom] at h ⊢ <;> exact h

theorem binTy_ok (o : B) (v w : V) (b : A) (h : binTy o v.atom w.atom = some b) :
    (binFn o v w).atom = b := by
  cases o <;> cases v <;> cases w <;> simp [binTy, binFn, V.atom] at h ⊢ <;> exact h

theorem pbinTy_ok (o : Pt) (v w : V) (b : A) (r : V) (h : pbinTy o v.atom w.atom = some b)
    (hr : pbinFn o v w = some r) : r.atom = b := by
  cases o <;> cases v <;> cases w <;> simp [pbinTy, pbinFn, V.atom] at h hr <;>
    obtain ⟨_, rfl⟩ := hr <;> simp [V.atom] <;> exact h

theorem pbin_guard (p : Pt) (t : B) (z : V) (g : Bool) (x y : V) (b : A)
    (hz : zeroTest t z = some g) (ht : binFn t y z = (if g then .bool false else .bool true))
    (hb : pbinTy p x.atom y.atom = some b) :
    (pbinFn p x y).isSome = true := by
  cases p <;> cases t <;> cases z <;> cases y <;> cases x <;>
    simp_all [zeroTest, binFn, pbinTy, pbinFn, V.atom, V.toNat]
  all_goals (rintro rfl; simp at ht)

theorem cast_ok (a : A) (v : V) (h : castable v.atom a = true) : (castFn a v).atom = a := by
  cases a <;> cases v <;> simp [castable, castFn, V.atom] at h ⊢

theorem castable_refl (a : A) : castable a a = true := by
  cases a <;> rfl

theorem castable_integral (a b : A) (ha : integral a = true) (hb : integral b = true) :
    castable a b = true := by
  cases a <;> cases b <;> simp_all [castable, integral]

theorem castFn_self (v : V) : castFn v.atom v = v := by
  cases v <;> simp [castFn, V.atom, V.toNat, V.toInt]
  rename_i b; cases b <;> rfl

theorem toInt_inj (v w : V) (h : v.atom = w.atom) (h' : v.toInt = w.toInt) : v = w := by
  cases v <;> cases w <;> simp [V.atom] at h <;> simp [V.toInt, V.toNat] at h' ⊢
  all_goals first
    | exact BitVec.eq_of_toNat_eq (by omega)
    | exact BitVec.toInt_inj.1 h'
    | (rename_i a b; cases a <;> cases b <;> simp_all)

/-- [conv.integral]/3 at the atoms: a value converts unchanged to an
integral atom that represents it. -/
theorem castFn_fits (v w : V) (hv : integral v.atom = true) (hw : integral w.atom = true)
    (h : w.toInt = v.toInt) : castFn w.atom v = w := by
  cases w <;> simp [integral, V.atom] at hw <;> simp only [V.atom, castFn, ← h]
  all_goals first
    | simp [V.toInt, V.toNat]
    | skip
  rename_i b
  cases v <;> simp [integral, V.atom] at hv <;> simp [V.toInt, V.toNat] at h ⊢
  all_goals first
    | (cases b <;> simp at h ⊢ <;> omega)
    | (rename_i x; rw [BitVec.toInt_eq_toNat_cond] at h; cases b <;> simp at h ⊢ <;>
        split at h <;> omega)
    | (rename_i c; cases b <;> cases c <;> simp_all)

/-- At `byte`, the bits suffice: `2^8` divides `2^32`, so the value of an
`int` and its bits read unsigned are congruent modulo `2^8`. -/
theorem castFn_byte (v : V) : castFn .byte v = .byte (BitVec.ofNat 8 v.toNat) := by
  cases v <;> simp [castFn, V.toInt, V.toNat]
  rename_i x
  apply BitVec.eq_of_toNat_eq
  rw [BitVec.toNat_ofInt, BitVec.toNat_setWidth, BitVec.toInt_eq_toNat_cond]
  have := x.isLt
  split <;> omega

end Four

/-- The signature of `Four`, with six atoms; the name is that of its first
four. -/
@[reducible] def S4 : Atoms where
  A := Four.A
  V := Four.V
  atomOf := Four.V.atom
  USym := Four.U
  BSym := Four.B
  PSym := Four.Pt
  unTy := Four.unTy
  unFn := Four.unFn
  binTy := Four.binTy
  binFn := Four.binFn
  pbinTy := Four.pbinTy
  pbinFn := Four.pbinFn
  zeroTest := Four.zeroTest
  bool := .bool
  tt := .bool true
  ff := .bool false
  size := .size
  zero := .size 0
  inc := Four.inc
  count := Four.count
  integral := Four.integral
  castable := Four.castable
  castFn := Four.castFn
  tt_bool := rfl
  ff_bool := rfl
  tt_ne_ff := by decide
  bool_cases := by intro v h; cases v <;> simp_all [Four.V.atom]
  zero_size := rfl
  inc_size := by intro v h; cases v <;> simp_all [Four.V.atom, Four.inc]
  unTy_ok := Four.unTy_ok
  binTy_ok := Four.binTy_ok
  pbinTy_ok := Four.pbinTy_ok
  pbin_guard := by
    intro p t z g x y b hz ht hb
    exact Four.pbin_guard p t z g x y b hz (by cases g <;> exact ht) hb
  cast_ok := Four.cast_ok
  castable_refl := Four.castable_refl
  castable_integral := Four.castable_integral
  castFn_self := Four.castFn_self
  lit := .int
  lit_integral := rfl
  toInt := Four.V.toInt
  toInt_inj := Four.toInt_inj
  castFn_fits := Four.castFn_fits


/-! ## User-defined literals -/

/-- `constexpr b operator""_X(a n) { return static_cast<b>(n); }`, a literal
operator, with `a` the atom of its parameter. -/
abbrev litOp (X : Name) (a b : S.A) : Decl S :=
  .func none (.atom b) X [⟨.val, .atom a, "n"⟩] (.ret (.cast (.atom b) (.var "n")))

/-- `n_X`, read as `operator""_X(nULL)` ([lex.ext]/3): a call of
the literal operator `X` at the constant `c` of the atom `a` of its parameter. -/
abbrev Expr.udl (X : Name) (a : S.A) (c : S.V) : Expr S := .call X [.atom a] [.const c]

/-! ## The listings

Each listing that the grammar derives, as a program in the order the fixture
(`tools/jlt-lint/fixtures/involution.cpp`) has it, where Listings 3 and 4
have the read declarations of `gcd` (`Jlt.Exit`) in place of the fixture's
`Euclid` and `gcd`; that it is ok by the static rules, and that its tests
hold by the dynamic rules, each item among the declarations before it.

The terms are the resolved program.  A literal is a constant of the type the
context asks for: `2uz` is a constant of `size_t`, `0u` one of
`unsigned`, and the `1` of `(n & 1) == 1`, at `size_t`, is the constant
`uz 1`.  `0_b` is `operator""_b(0ULL)` (`lb 0`), its literal operator
declared first (`litD`), as in the fixture. -/

namespace Listings
open Four

/-- `∀ x ∈ []`. -/
theorem fa_nil {α : Type} {p : α → Prop} : ∀ x ∈ ([] : List α), p x := fun _ h => nomatch h

/-- `∀ x ∈ a :: l`. -/
theorem fa_cons {α : Type} {p : α → Prop} {a : α} {l : List α} (ha : p a) (hl : ∀ x ∈ l, p x) :
    ∀ x ∈ a :: l, p x := by
  intro x hx
  cases hx with
  | head => exact ha
  | tail _ h => exact hl x h

/-- A declaration found in a list. -/
macro "mem" : tactic =>
  `(tactic| ((repeat (first | exact List.Mem.head _ | apply List.Mem.tail)) <;> done))

/-- Search for a derivation by the static rules, one constructor per rule,
with backtracking.  T-Use, T-Req and T-Conv are not tried: their `σ̄` and `ē` are not
determined by the goal; a derivation of either is given beforehand and found
by `assumption`. -/
syntax "ft" : tactic
macro_rules
  | `(tactic| ft) => `(tactic| first
      | assumption
      | rfl
      | trivial
      | decide
      | mem
      | (apply Typed.T_Var; rfl)
      | (apply Typed.T_Const; rfl)
      | (apply Typed.T_Un; rotate_left; all_goals ft)
      | (apply Typed.T_Op; rotate_left; all_goals ft)
      | (apply Typed.T_Div; rotate_left; all_goals ft)
      | (apply Typed.T_Choice <;> ft)
      | (apply Typed.T_Cast <;> ft)
      | (apply Casts.atom; rfl)
      | exact Casts.refl _
      | exact Converts.refl _
      | (apply Converts.integral <;> rfl)
      | (apply Typed.T_Call <;> ft)
      | (apply Typed.T_Obj <;> ft)
      | (apply Typed.T_ObjUse <;> ft)
      | (apply Typed.T_Agg <;> ft)
      | (apply Typed.T_AggUse <;> ft)
      | (apply Typed.T_Mem <;> ft)
      | (apply Typed.T_MemUse <;> ft)
      | (apply Typed.T_Cid <;> ft)
      | apply TArgs.nil
      | (apply TArgs.cons <;> ft)
      | (apply Ent.Q_Named; apply Names.here; mem)
      | (apply Ent.Q_Concept <;> ft)
      | (apply Ent.Q_Req <;> ft)
      | apply EntAll.nil
      | (apply EntAll.cons <;> ft)
      | apply ReqsOK.nil
      | (apply ReqsOK.cons <;> ft)
      | (apply ReqsOK.conv <;> ft)
      | (apply TStep.T_Assign <;> ft)
      | (apply TStep.T_StepIf <;> ft)
      | (apply TBody.T_Decl <;> ft)
      | (apply TBody.T_Return <;> ft)
      | (apply TBody.T_Branch <;> ft)
      | (apply TBody.T_Loop <;> ft)
      | (apply TyOK.var; mem)
      | apply TyOK.atom
      | (apply TyOK.str; mem)
      | (apply TyOK.app <;> ft)
      | (refine ⟨[], ?_⟩; ft)
      | (apply QOK.concept <;> ft)
      | (apply QOK.requires <;> ft)
      | apply CallOK.none
      | (apply CallOK.some <;> ft)
      | (apply DeclOK.D_Concept <;> ft)
      | (apply DeclOK.D_Fun <;> ft)
      | (apply DeclOK.D_Template <;> ft)
      | (apply DeclOK.D_Struct <;> ft)
      | (apply DeclOK.D_StructTemplate <;> ft)
      | exact fa_nil
      | (refine fa_cons ?_ ?_ <;> ft)
      | (apply And.intro <;> ft)
      | (simp only [ReqShape]
         first | done | rfl | exact ⟨rfl, rfl⟩ | exact ⟨_, _, rfl, rfl, rfl, rfl⟩))

/-- Search for a derivation by the dynamic rules, with backtracking (E-True
before E-False).  E-Use and E-Loop are not tried: the types `σ̄` of a use and
the values `w` of a loop are given by hand. -/
syntax "fe" : tactic
macro_rules
  | `(tactic| fe) => `(tactic| first
      | assumption
      | rfl
      | mem
      | (apply Eval.E_Var; rfl)
      | apply Eval.E_Const
      | (apply Eval.E_Un <;> fe)
      | (apply Eval.E_Op <;> fe)
      | (apply Eval.E_Div <;> fe)
      | (apply Eval.E_True <;> fe)
      | (apply Eval.E_False <;> fe)
      | (apply Eval.E_Call <;> fe)
      | (apply Eval.E_Obj <;> fe)
      | (apply Eval.E_ObjUse <;> fe)
      | (apply Eval.E_Agg <;> fe)
      | (apply Eval.E_Mem <;> fe)
      | (apply Eval.E_Cast <;> fe)
      | apply Eval.E_Cid
      | apply EArgs.nil
      | (apply EArgs.cons <;> fe)
      | (apply EStep.E_Assign <;> fe)
      | (apply EStep.E_StepTrue <;> fe)
      | (apply EStep.E_StepFalse <;> fe)
      | (apply EBody.E_Decl <;> fe)
      | (apply EBody.E_Return <;> fe)
      | (apply EBody.E_BranchTrue <;> fe)
      | (apply EBody.E_BranchFalse <;> fe))

/-- Open `Program.ok`, `Program.holds` into one goal per item. -/
macro "items" : tactic =>
  `(tactic| (simp only [Program.ok, Program.holds, ItemsOK, ItemsHold, List.nil_append,
    List.cons_append, and_true]; repeat' apply And.intro))

/-! ### Shorthands -/

abbrev tByte : Ty S4 := .atom .byte
abbrev tUint : Ty S4 := .atom .uint
abbrev tSize : Ty S4 := .atom .size
abbrev tBool : Ty S4 := .atom .bool
abbrev tv (α : Name) : Ty S4 := .var α
/-- `τ x` -/
abbrev val (τ : Ty S4) (x : Name) : Param S4 := ⟨.val, τ, x⟩
/-- `const τ x` -/
abbrev cst (τ : Ty S4) (x : Name) : Param S4 := ⟨.const, τ, x⟩
/-- `const τ& x` -/
abbrev cref (τ : Ty S4) (x : Name) : Param S4 := ⟨.cref, τ, x⟩
abbrev var (x : Name) : Expr S4 := .var x
/-- `n_b`, a byte -/
abbrev b8 (n : Nat) : Expr S4 := .const (.byte (BitVec.ofNat 8 n))
/-- `nu`, an `unsigned` -/
abbrev u32 (n : Nat) : Expr S4 := .const (.uint (BitVec.ofNat 32 n))
/-- `nuz`, a `size_t` -/
abbrev uz (n : Nat) : Expr S4 := .const (.size (BitVec.ofNat 64 n))
abbrev eq (a b : Expr S4) : Expr S4 := .bin .eq a b

/-- `constexpr byte operator""_b(unsigned long long n) { return static_cast<byte>(n); }` -/
def litD : Decl S4 := litOp "operator\"\"_b" .ull .byte
/-- `n_b`, as written: `operator""_b(nULL)`. -/
abbrev lb (n : Nat) : Expr S4 := Expr.udl "operator\"\"_b" .ull (.ull (BitVec.ofNat 64 n))

/-- `n_b` evaluates to the byte `n`, where `litD` is declared. -/
theorem lb_eval (P : List (Decl S4)) (hL : litD ∈ P) (η : Env S4) (n : Nat) (hn : n < 2 ^ 64) :
    Eval P η (lb n) (.atom (.byte (BitVec.ofNat 8 n))) := by
  apply Eval.E_Call hL rfl (.cons .E_Const .nil)
  apply EBody.E_Return
  apply Eval.E_Cast (Eval.E_Var rfl)
  show Value.atom (S := S4) (Four.V.byte _) = Value.atom (Four.castFn .byte _)
  rw [Four.castFn_byte]
  simp [Four.V.toNat, BitVec.toNat_ofNat, Nat.mod_eq_of_lt hn]

/-! ### Library concepts

`std::copy_constructible` and `std::copyable` are concepts of the library,
whose definitions are outside the grammar.  Each is written as a concept with
no constraint: a truth-valued trait read as a concept with an empty record. -/

def copyConstructibleD : Decl S4 := .concept ["T"] "copy_constructible" []
def copyableD : Decl S4 := .concept ["T"] "copyable" []

/-! ### Listing 1, bottom: `flip` by const reference

```
constexpr byte flip(const byte& x) { return ~x; }
static_assert(flip(flip(0_b)) == 0_b);
```
The top of Listing 1, `constexpr void flip(byte& x) { x = ~x; }`, is not
derived by the grammar: `void`, a parameter `byte&`, and a body that is an
assignment are none of its forms. -/

def flipD : Decl S4 := .func none tByte "flip" [cref tByte "x"] (.ret (.un .compl (var "x")))
def flipTest : Test S4 := eq (.call "flip" [tByte] [.call "flip" [tByte] [lb 0]]) (lb 0)
abbrev listing1 : Program S4 := ⟨[.decl litD, .decl flipD, .test flipTest]⟩

theorem listing1_ok : listing1.ok := by
  items
  · ft
  · ft
  · unfold TestOK; ft

theorem listing1_holds : listing1.holds := by
  items; unfold TestHolds; fe


/-! ### Listing 2: the guess, and `flip` under `HasBitFlip`

```
template <typename T>
constexpr T flip(T x) { return ~x; }
```
The guess is a template without `requires`, an empty list of constraints.
It is not ok (`guess_not_ok`): at the abstract `T` no operator is typed, and
no constraint names `~`.  So it is no item of the program below.

```
template <typename T>
concept HasBitFlip = copy_constructible<T> && requires(T a) { { ~a } -> same_as<T>; };
template <HasBitFlip T>
constexpr T flip(T x) { return ~x; }
static_assert(flip<byte>(flip<byte>(0_b)) == 0_b && !HasBitFlip<bool>);
```
`template <HasBitFlip T>` is written `template <typename T> requires
HasBitFlip<T>`, its reading (`Listings.flipTD_read` in `Jlt.Readings`).
`flip<byte>(e)` is the call annotated with the parameter type at `byte`, the
reading of explicit template arguments (`Listings.flip_explicit`; for the
whole test, `Listings.flipTTest_read`); `0_b` is the call `lb 0` of the
literal operator (`Listings.lb_iff2`); `!HasBitFlip<bool>` is `!` of the
concept-id annotated `false`, which `⊩` refutes (`not_hasBitFlip_decls2`).
The fixture has Listing 1 before this; the program here is Listing 2 alone,
in the fixture's order. -/

def flipGuessD : Decl S4 :=
  .func (some ⟨["T"], []⟩) (tv "T") "flip" [val (tv "T") "x"] (.ret (.un .compl (var "x")))

def hasBitFlipD : Decl S4 := .concept ["T"] "HasBitFlip"
  [.concept "copy_constructible" [tv "T"],
   .requires [val (tv "T") "a"] [⟨.un .compl (var "a"), .sameAs, tv "T"⟩]]

def flipTD : Decl S4 :=
  .func (some ⟨["T"], [.concept "HasBitFlip" [tv "T"]]⟩) (tv "T") "flip" [val (tv "T") "x"]
    (.ret (.un .compl (var "x")))

def flipTTest : Test S4 :=
  .bin .land (eq (.call "flip" [tByte] [.call "flip" [tByte] [lb 0]]) (lb 0))
    (.un .not (.cid "HasBitFlip" [tBool] false))

abbrev decls2 : List (Decl S4) := [litD, copyConstructibleD, hasBitFlipD, flipTD]
abbrev listing2 : Program S4 :=
  ⟨[.decl litD, .decl copyConstructibleD, .decl hasBitFlipD, .decl flipTD, .test flipTTest]⟩

/-- Under no constraint nothing is named. -/
theorem names_nil {P : List (Decl S4)} {Q : Constr S4} (h : Names P [] Q) : False := by
  induction h with
  | here h => exact nomatch h
  | unfold _ _ _ _ ih => exact ih

/-- The guess is not ok: `~x` at `T` has no rule. -/
theorem guess_not_ok : ¬ DeclOK [] flipGuessD := by
  intro h
  cases h with
  | D_Template _ _ _ _ hB =>
    cases hB with
    | T_Return he =>
      cases he with
      | T_Req hN _ _ _ => exact names_nil hN
      | T_Conv hN _ _ _ => exact names_nil hN

/-- `!HasBitFlip<bool>`: `~` is not typed at `bool`. -/
theorem not_hasBitFlip_bool : ¬ Ent [copyConstructibleD, hasBitFlipD] [] (.concept "HasBitFlip" [tBool]) := by
  intro h
  cases h with
  | Q_Named hN => exact names_nil hN
  | Q_Concept hd _ hQ =>
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hd
    rcases hd with hd | hd
    · simp [copyConstructibleD] at hd
    · cases hd
      cases hQ with
      | cons _ hQ =>
        cases hQ with
        | cons hR _ =>
          cases hR with
          | Q_Named hN => exact names_nil hN
          | Q_Req hrs =>
            cases hrs with
            | cons he _ =>
              cases he with
              | T_Un hu ha =>
                cases ha with
                | T_Var hl => cases hl; simp [S4, Four.unTy] at hu
                | T_Req hN _ _ _ => exact names_nil hN
                | T_Conv hN _ _ _ => exact names_nil hN
              | T_Req hN _ _ _ => exact names_nil hN
              | T_Conv hN _ _ _ => exact names_nil hN

/-- `!HasBitFlip<bool>` among the declarations of Listing 2. -/
theorem not_hasBitFlip_decls2 : ¬ Ent decls2 [] (.concept "HasBitFlip" [tBool]) := by
  intro h
  cases h with
  | Q_Named hN => exact names_nil hN
  | Q_Concept hd _ hQ =>
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hd
    rcases hd with hd | hd | hd | hd
    · simp [litD] at hd
    · simp [copyConstructibleD] at hd
    · cases hd
      cases hQ with
      | cons _ hQ =>
        cases hQ with
        | cons hR _ =>
          cases hR with
          | Q_Named hN => exact names_nil hN
          | Q_Req hrs =>
            cases hrs with
            | cons he _ =>
              cases he with
              | T_Un hu ha =>
                cases ha with
                | T_Var hl => cases hl; simp [S4, Four.unTy] at hu
                | T_Req hN _ _ _ => exact names_nil hN
                | T_Conv hN _ _ _ => exact names_nil hN
              | T_Req hN _ _ _ => exact names_nil hN
              | T_Conv hN _ _ _ => exact names_nil hN
    · simp [flipTD] at hd

/-- `HasBitFlip<size_t>`, not printed: `~` is typed at `size_t`. -/
theorem hasBitFlip_size : Ent decls2 [] (.concept "HasBitFlip" [tSize]) := by
  ft

/-- The body of `flip` at its constraint: `~x` by T-Req, the required
expression `~a` of `HasBitFlip` at `a := x`. -/
theorem flip_body_req :
    Typed [litD, copyConstructibleD, hasBitFlipD] [.concept "HasBitFlip" [tv "T"]]
      (ctx [val (tv "T") "x"]) (.un .compl (var "x")) (tv "T") :=
  Typed.T_Req (ps := [val (tv "T") "a"]) (rs := [⟨.un .compl (var "a"), .sameAs, tv "T"⟩]) (es := [var "x"])
    (Names.unfold (Names.here (by mem)) (by mem) (List.Mem.tail _ (List.Mem.head _)) rfl) (by mem)
    (by ft) rfl

/-- `flip(0_b)`, a use at `byte`. -/
theorem flip_use_typed (Γ : Ctx S4) (e : Expr S4) (he : Typed decls2 [] Γ e tByte) :
    Typed decls2 [] Γ (.call "flip" [tByte] [e]) tByte := by
  apply Typed.T_Use (σs := [tByte]) <;> ft

theorem listing2_ok : listing2.ok := by
  have := flip_body_req
  items
  · ft
  · ft
  · ft
  · ft
  · unfold TestOK
    have h0 := flip_use_typed [] (lb 0) (by ft)
    have h1 := flip_use_typed [] _ h0
    ft

/-- `flip(e)` at `byte`, through the instance of the template. -/
theorem flip_use_eval (η : Env S4) (e : Expr S4) (x : BitVec 8)
    (he : Eval decls2 η e (.atom (.byte x))) :
    Eval decls2 η (.call "flip" [tByte] [e]) (.atom (.byte (~~~x))) := by
  apply Eval.E_Use (σs := [tByte]) <;> fe

theorem listing2_holds : listing2.holds := by
  items; unfold TestHolds
  have h0 := flip_use_eval [] (lb 0) _ (lb_eval decls2 (by mem) [] 0 (by decide))
  have h1 := flip_use_eval [] _ _ h0
  fe


/-! ### Listing 3: `times`, `Pair`, `gcd`

```
template <typename F, typename T>
concept IsEndomorphism = copy_constructible<F> && copyable<T> &&
  requires(const F f, T a) { { f(a) } -> same_as<T>; };
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T times(const F f, T x, size_t n) {
  for (size_t i = 0; i < n; ++i) x = f(x);
  return x; }
static_assert(times(bit_not<byte>{}, 0_b, 2uz) == 0_b);
struct Pair { unsigned a; unsigned b; };
constexpr unsigned gcd(unsigned a, unsigned b) {
  Pair p{a, b};
  for (size_t i = 0uz; i < b && p.b != 0u; ++i)
    p = Pair{p.b, p.a % p.b};
  return p.a; }
static_assert(gcd(12u, 18u) == 6u);
```
`gcd_loop` is not derived: `while` and a body of several assignments are no
forms of the grammar.  `gcd` is derived by two readings (`Jlt.Exit`): the
loop with an early exit is read as a loop with the bound
`size_t n = static_cast<size_t>(b);` and the step
`p = p.b != 0u ? Pair{p.b, p.a % p.b} : p;`, and the body that goes on after
its loop as a call of a function of its own, `gcd_steps`, declared before
`gcd`.  `Pair p{a, b};` is written `Pair p = Pair{a, b};`.  So the read
declarations are

```
constexpr Pair gcd_steps(unsigned a, unsigned b) {
  Pair p = Pair{a, b};
  size_t n = static_cast<size_t>(b);
  for (size_t i = 0; i < n; ++i) p = p.b != 0u ? Pair{p.b, p.a % p.b} : p;
  return p; }
constexpr unsigned gcd(unsigned a, unsigned b) {
  Pair p = gcd_steps(a, b);
  return p.a; }
```

The program is the literal operator, the library (`copy_constructible`,
`copyable`, `HasBitFlip`, `bit_not`), then `IsEndomorphism`, `times`,
`Pair`, `gcd_steps`, `gcd` and the test of `gcd`.  The test of `times` is
placed after the overload of Listing 4 (`listing4`); the paper prints it
after `times`, where no overload is declared, and there it reaches the
template only (`times_before_overload`).

`bit_not<byte>` is the library's function object for `~`, and `bitNotD` is
that entity read at its uses.  The standard's declaration states no
constraint and gives the call the value `~x` ([bitwise.operations.not]).
Judged at the use, the call needs the caller to name `~` on `T`, which the
constraint `HasBitFlip` on this declaration enforces (`useNamed_admitted`,
`useUnnamed_not_admitted` in `Jlt.Instances`). -/

def isEndoD : Decl S4 := .concept ["F", "T"] "IsEndomorphism"
  [.concept "copy_constructible" [tv "F"], .concept "copyable" [tv "T"],
   .requires [cst (tv "F") "f", val (tv "T") "a"] [⟨.ocall (tv "F") (var "f") [var "a"], .sameAs, tv "T"⟩]]

/-- The step `x = f(x)`: `f(x)` at the type `F` of `f`. -/
abbrev timesStep : Step S4 := .assign "x" (.ocall (tv "F") (var "f") [var "x"])

def timesD : Decl S4 :=
  .func (some ⟨["F", "T"], [.concept "IsEndomorphism" [tv "F", tv "T"]]⟩) (tv "T") "times"
    [cst (tv "F") "f", val (tv "T") "x", val tSize "n"]
    (.loop "i" "n" timesStep "x")

/-- `template <typename T> requires HasBitFlip<T>
struct bit_not { constexpr T operator()(const T& x) const { return ~x; } };` -/
def bitNotD : Decl S4 :=
  .struct (some ⟨["T"], [.concept "HasBitFlip" [tv "T"]]⟩) "bit_not" []
    (some ⟨tv "T", [cref (tv "T") "x"], .ret (.un .compl (var "x"))⟩)

abbrev tBitNot : Ty S4 := .app "bit_not" [tByte]

def pairD : Decl S4 := .struct none "Pair" [(tUint, "a"), (tUint, "b")] none
abbrev tPair : Ty S4 := .str "Pair"
abbrev pA : Expr S4 := .mem tPair (var "p") "a"
abbrev pB : Expr S4 := .mem tPair (var "p") "b"

abbrev gcdPs : List (Param S4) := [val tUint "a", val tUint "b"]

/-- The read step, `p = p.b != 0u ? Pair{p.b, p.a % p.b} : p;`. -/
abbrev gcdStep : Step S4 := .assign "p" (.cond (.bin .ne pB (u32 0)) (.agg tPair [pB, .pbin .mod pA pB]) (var "p"))

/-- The read loop, `size_t n = static_cast<size_t>(b);` and the loop. -/
abbrev gcdLoop : Body S4 := .decl tSize "n" (.cast tSize (var "b")) (.loop "i" "n" gcdStep "p")

/-- The body of `gcd_steps`: `Pair p = Pair{a, b};` and the read loop. -/
abbrev gcdStepsB : Body S4 := .decl tPair "p" (.agg tPair [var "a", var "b"]) gcdLoop

/-- The read body of `gcd`: `Pair p = gcd_steps(a, b); return p.a;`. -/
abbrev gcdB : Body S4 := .decl tPair "p" (.call "gcd_steps" [tUint, tUint] [var "a", var "b"]) (.ret pA)

def gcdStepsD : Decl S4 := .func none tPair "gcd_steps" gcdPs gcdStepsB
def gcdD : Decl S4 := .func none tUint "gcd" gcdPs gcdB

def timesTest : Test S4 :=
  eq (.call "times" [tBitNot, tByte, tSize] [.agg tBitNot [], lb 0, uz 2]) (lb 0)
def gcdTest : Test S4 := eq (.call "gcd" [tUint, tUint] [u32 12, u32 18]) (u32 6)

abbrev decls3 : List (Decl S4) :=
  [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, gcdStepsD, gcdD]
abbrev listing3 : Program S4 :=
  ⟨[.decl litD, .decl copyConstructibleD, .decl copyableD, .decl hasBitFlipD, .decl bitNotD, .decl isEndoD,
    .decl timesD, .decl pairD, .decl gcdStepsD, .decl gcdD, .test gcdTest]⟩

/-- `~x` in the call operator of `bit_not`, by T-Req under `HasBitFlip<T>`. -/
theorem bitNot_body_req :
    Typed [litD, copyConstructibleD, copyableD, hasBitFlipD] [.concept "HasBitFlip" [tv "T"]]
      (ctx [cref (tv "T") "x"] ++ fieldCtx []) (.un .compl (var "x")) (tv "T") :=
  Typed.T_Req (ps := [val (tv "T") "a"]) (rs := [⟨.un .compl (var "a"), .sameAs, tv "T"⟩]) (es := [var "x"])
    (Names.unfold (Names.here (by mem)) (by mem) (List.Mem.tail _ (List.Mem.head _)) rfl) (by mem)
    (by ft) rfl

/-- `f(x)` in the body of `times`, by T-Req under `IsEndomorphism<F, T>`. -/
theorem times_step_req (P : List (Decl S4)) (hP : isEndoD ∈ P) :
    Typed P [.concept "IsEndomorphism" [tv "F", tv "T"]]
      (("i", tSize) :: ctx [cst (tv "F") "f", val (tv "T") "x", val tSize "n"])
      (.ocall (tv "F") (var "f") [var "x"]) (tv "T") :=
  Typed.T_Req (ps := [cst (tv "F") "f", val (tv "T") "a"])
    (rs := [⟨.ocall (tv "F") (var "f") [var "a"], .sameAs, tv "T"⟩]) (es := [var "f", var "x"])
    (Names.unfold (Names.here (by mem)) hP (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))) rfl)
    (by mem) (by ft) rfl

/-- A use of `times`, typed by T-Use at `σ̄`. -/
theorem times_use_typed (P : List (Decl S4)) (hT : timesD ∈ P) (Γ : Ctx S4) (F T : Ty S4)
    (es : List (Expr S4)) (hQ : Ent P [] (.concept "IsEndomorphism" [F, T]))
    (hes : TArgs P [] Γ es [F, T, tSize]) :
    Typed P [] Γ (.call "times" [F, T, tSize] es) T := by
  apply Typed.T_Use (σs := [F, T])
  · exact hT
  · rfl
  · exact EntAll.cons hQ EntAll.nil
  · rfl
  · exact hes
  · rfl

theorem listing3_ok : listing3.ok := by
  items
  · ft
  · ft
  · ft
  · ft
  · have := bitNot_body_req; ft
  · ft
  · have := times_step_req [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD]
      (by mem)
    ft
  · ft
  · ft
  · ft
  · unfold TestOK; ft

/-! #### Evaluation of the tests of Listing 3 -/

/-- `~` applied `k` times. -/
def complN (k : Nat) (x : BitVec 8) : BitVec 8 := Nat.repeat (fun y => ~~~y) k x

/-- One step of `times` at `bit_not<byte>`: `x = f(x)` gives `~x`. -/
theorem bitNot_step (P : List (Decl S4)) (hP : bitNotD ∈ P) (η : Env S4) (i : Value S4)
    (x : BitVec 8) (hf : η.lookup "f" = some (.tuple [])) :
    EStep P (("i", i) :: ("x", .atom (.byte x)) :: η)
      (timesStep.subst (TSubst.mk ["F", "T"] [tBitNot, tByte])) (.atom (.byte (~~~x))) := by
  apply EStep.E_Assign
  apply Eval.E_ObjUse
  · apply Eval.E_Var; simpa [List.lookup] using hf
  · exact hP
  · rfl
  · fe
  · fe

/-- The use in `times(bit_not<byte>{}, e, n)`, `e` a byte `0`: `~` applied
`n` times. -/
theorem times_bitNot_at (P : List (Decl S4)) (hT : timesD ∈ P) (hB : bitNotD ∈ P) (η : Env S4)
    (e : Expr S4) (he : Eval P η e (.atom (.byte 0))) (n : Nat) (hn : n < 2 ^ 64) :
    Eval P η (.call "times" [tBitNot, tByte, tSize] [.agg tBitNot [], e, uz n])
      (.atom (.byte (complN n 0))) := by
  apply Eval.E_Use (σs := [tBitNot, tByte]) hT rfl rfl
  · fe
  · apply EBody.E_Loop (c := Four.V.size (BitVec.ofNat 64 n))
      (w := fun k => .atom (Four.V.byte (complN k 0)))
    · rfl
    · rfl
    · intro k _
      exact bitNot_step P hB _ _ _ (by rfl)
    · show _ = Value.atom (S := S4) (Four.V.byte (complN (BitVec.ofNat 64 n).toNat 0))
      rw [BitVec.toNat_ofNat, Nat.mod_eq_of_lt hn]

/-- The use in `times(bit_not<byte>{}, 0_b, n)`. -/
theorem times_bitNot (P : List (Decl S4)) (hT : timesD ∈ P) (hB : bitNotD ∈ P) (hL : litD ∈ P)
    (η : Env S4) (n : Nat) (hn : n < 2 ^ 64) :
    Eval P η (.call "times" [tBitNot, tByte, tSize] [.agg tBitNot [], lb 0, uz n])
      (.atom (.byte (complN n 0))) :=
  times_bitNot_at P hT hB η _ (lb_eval P hL η 0 (by decide)) n hn

/-- One step of Euclid's algorithm, as the step of `gcd` computes it. -/
def euclid (p : BitVec 32 × BitVec 32) : BitVec 32 × BitVec 32 :=
  if p.2 = 0 then (p.1, 0) else (p.2, p.1 % p.2)

abbrev pairV (p : BitVec 32 × BitVec 32) : Value S4 := .tuple [.atom (.uint p.1), .atom (.uint p.2)]

/-- `static_cast<size_t>(b)` counts `b` steps. -/
theorem count_b (b : BitVec 32) : S4.count (Four.castFn .size (.uint b)) = b.toNat := by
  have := b.isLt
  simp [Four.count, Four.castFn, Four.V.toInt, Four.V.toNat]
  omega

/-- One step of the read loop, `p = p.b != 0u ? Pair{p.b, p.a % p.b} : p;`,
is a step of `euclid`, at both branches. -/
theorem gcdEx_step (P : List (Decl S4)) (hP : pairD ∈ P) (η : Env S4) (i c : Value S4)
    (q : BitVec 32 × BitVec 32) :
    EStep P (("i", i) :: ("p", pairV q) :: ("n", c) :: η) gcdStep (pairV (euclid q)) := by
  obtain ⟨a, b⟩ := q
  apply EStep.E_Assign
  by_cases hb : b = 0
  · subst hb
    have e : euclid (a, 0) = (a, 0) := rfl
    rw [e]
    refine .E_False (.E_Op (.E_Mem (k := 1) (.E_Var rfl) rfl hP rfl rfl) .E_Const rfl) (.E_Var rfl)
  · have htt : S4.tt = S4.binFn .ne (.uint b) (.uint 0) := by
      simp only [S4, Four.binFn, Four.V.bool.injEq]; simpa using hb
    have hmod : S4.pbinFn .mod (.uint a) (.uint b) = some (.uint (a % b)) := by
      show (if b = 0 then none else some (Four.V.uint (a % b))) = _
      exact ite_eq_right_of_eq_false _ _ (eq_false hb)
    simp only [euclid, hb, ite_false]
    exact .E_True (.E_Op (.E_Mem (k := 1) (.E_Var rfl) rfl hP rfl rfl) .E_Const htt)
      (.E_Agg (.cons (.E_Mem (k := 1) (.E_Var rfl) rfl hP rfl rfl)
        (.cons (.E_Div (.E_Mem (k := 0) (.E_Var rfl) rfl hP rfl rfl)
          (.E_Mem (k := 1) (.E_Var rfl) rfl hP rfl rfl) hmod) .nil)))

abbrev gcdEnv (a b : BitVec 32) : Env S4 := bindParams gcdPs [.atom (.uint a), .atom (.uint b)]

/-- The read loop, from `p = (a, b)`: `b` steps of `euclid`. -/
theorem gcdEx_loop (P : List (Decl S4)) (hP : pairD ∈ P) (a b : BitVec 32) :
    EBody P (("p", pairV (a, b)) :: gcdEnv a b) gcdLoop (pairV (Nat.repeat euclid b.toNat (a, b))) := by
  refine .E_Decl (.E_Cast (.E_Var rfl) rfl) ?_
  refine .E_Loop (c := Four.castFn .size (.uint b))
    (w := fun k => pairV (Nat.repeat euclid k (a, b))) rfl rfl
    (fun k _ => gcdEx_step P hP _ _ _ _) ?_
  show _ = pairV (Nat.repeat euclid (S4.count (Four.castFn .size (.uint b))) (a, b))
  rw [count_b]

/-- The body of `gcd_steps`. -/
theorem gcdSteps_body (P : List (Decl S4)) (hP : pairD ∈ P) (a b : BitVec 32) :
    EBody P (gcdEnv a b) gcdStepsB (pairV (Nat.repeat euclid b.toNat (a, b))) :=
  .E_Decl (.E_Agg (.cons (.E_Var rfl) (.cons (.E_Var rfl) .nil))) (gcdEx_loop P hP a b)

/-- The read body of `gcd`. -/
theorem gcdEx_body (P : List (Decl S4)) (hP : pairD ∈ P) (hS : gcdStepsD ∈ P) (a b : BitVec 32) :
    EBody P (gcdEnv a b) gcdB (.atom (.uint (Nat.repeat euclid b.toNat (a, b)).1)) :=
  .E_Decl (.E_Call hS rfl (.cons (.E_Var rfl) (.cons (.E_Var rfl) .nil)) (gcdSteps_body P hP a b))
    (.E_Return (.E_Mem (k := 0) (.E_Var rfl) rfl hP rfl rfl))

/-- `gcd(a, b)` is the first component after `b` steps. -/
theorem gcdEx_eval (P : List (Decl S4)) (hP : pairD ∈ P) (hS : gcdStepsD ∈ P) (hG : gcdD ∈ P)
    (η : Env S4) (a b : BitVec 32) :
    Eval P η (.call "gcd" [tUint, tUint] [.const (.uint a), .const (.uint b)])
      (.atom (.uint (Nat.repeat euclid b.toNat (a, b)).1)) :=
  .E_Call hG rfl (.cons .E_Const (.cons .E_Const .nil)) (gcdEx_body P hP hS a b)

/-- `gcd(12u, 18u) == 6u`, among the declarations of Listing 3. -/
theorem gcdTest_holds : TestHolds decls3 gcdTest := by
  unfold TestHolds
  have := gcdEx_eval decls3 (by mem) (by mem) (by mem) [] (BitVec.ofNat 32 12) (BitVec.ofNat 32 18)
  have h6 : S4.tt = S4.binFn .eq (.uint (Nat.repeat euclid (BitVec.ofNat 32 18).toNat
      (BitVec.ofNat 32 12, BitVec.ofNat 32 18)).1) (.uint (BitVec.ofNat 32 6)) := by decide +kernel
  fe

theorem listing3_holds : listing3.holds := by
  items; exact gcdTest_holds

/-- Listing 3's test of `times` as the paper prints it, after `times` and
before any overload: typed and evaluated among the declarations of
Listing 3, where `times` has no declaration but the template, so only T-Use
and E-Use reach it. -/
theorem times_before_overload :
    TestOK decls3 timesTest ∧ TestHolds decls3 timesTest ∧
      ∀ τ ps B, Decl.func none τ "times" ps B ∉ decls3 := by
  refine ⟨?_, ?_, ?_⟩
  · unfold TestOK
    have := times_use_typed decls3 (by mem) [] tBitNot tByte [.agg tBitNot [], lb 0, uz 2]
      (by ft) (by ft)
    ft
  · unfold TestHolds
    have := times_bitNot decls3 (by mem) (by mem) (by mem) [] 2 (by decide)
    have h0 := lb_eval decls3 (by mem) [] 0 (by decide)
    fe
  · intro τ ps B h
    simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD,
      gcdStepsD, gcdD] at h


/-! ### Listing 4: the case of `times` for `~` at a byte

```
constexpr byte times(bit_not<byte>, byte x, size_t n) {
  if ((n & 1) == 1) return ~x;
  else return x; }
static_assert(times(bit_not<byte>{}, 0_b, 1'000'000uz) == 0_b);
```
Not derived as printed: the first parameter has no name; it is given one.
The literal `1` is the constant `uz 1`, at the `size_t` its context asks for.

The program is that of Listing 3, then the overload, then Listing 3's test
of `times` (placed here, below the overload) and Listing 4's.  The test of `gcd` comes before the overload;
the tests after it may reach either definition
(`listing4_both`). -/

def timesOverD : Decl S4 := .func none tByte "times" [val tBitNot "unused", val tByte "x", val tSize "n"]
  (.ite (eq (.bin .band (var "n") (uz 1)) (uz 1)) (.un .compl (var "x")) (var "x"))

def listing4Test : Test S4 :=
  eq (.call "times" [tBitNot, tByte, tSize] [.agg tBitNot [], lb 0, uz 1000000]) (lb 0)

abbrev decls4 : List (Decl S4) := decls3 ++ [timesOverD]
abbrev listing4 : Program S4 :=
  ⟨[.decl litD, .decl copyConstructibleD, .decl copyableD, .decl hasBitFlipD, .decl bitNotD,
    .decl isEndoD, .decl timesD, .decl pairD, .decl gcdStepsD, .decl gcdD, .test gcdTest,
    .decl timesOverD, .test timesTest, .test listing4Test]⟩

theorem listing4_ok : listing4.ok := by
  have h3 := listing3_ok
  items
  all_goals first
    | exact h3.1 | exact h3.2.1 | exact h3.2.2.1 | exact h3.2.2.2.1 | exact h3.2.2.2.2.1
    | exact h3.2.2.2.2.2.1 | exact h3.2.2.2.2.2.2.1 | exact h3.2.2.2.2.2.2.2.1
    | exact h3.2.2.2.2.2.2.2.2.1 | exact h3.2.2.2.2.2.2.2.2.2.1 | exact h3.2.2.2.2.2.2.2.2.2.2
    | ft
    | (unfold TestOK; ft)

theorem listing4_holds : listing4.holds := by
  items
  · exact gcdTest_holds
  · unfold TestHolds; fe
  · unfold TestHolds; fe

/-- Clause 2b at one point: below the overload, the use in Listing 3's test
of `times` has two derivations, by the overload (E-Call) and by the template
(E-Use), and they give the same value. -/
theorem listing4_both :
    Eval decls4 [] (.call "times" [tBitNot, tByte, tSize] [.agg tBitNot [], lb 0, uz 2])
      (.atom (.byte 0)) ∧
    Eval decls4 [] (.call "times" [tBitNot, tByte, tSize] [.agg tBitNot [], lb 0, uz 2])
      (.atom (.byte (complN 2 0))) ∧
    complN 2 0 = 0 := by
  refine ⟨?_, times_bitNot decls4 (by mem) (by mem) (by mem) [] 2 (by decide), by decide⟩
  have h0 := lb_eval decls4 (by mem) [] 0 (by decide)
  apply Eval.E_Call (ps := [val tBitNot "unused", val tByte "x", val tSize "n"]) (by mem) rfl <;> fe

/-! ### Not printed: `sum_below`, a loop whose step reads its counter

```
constexpr size_t sum_below(size_t n) {
  size_t x = 0;
  for (size_t i = 0; i < n; ++i) x = x + i;
  return x; }
static_assert(sum_below(5uz) == 10uz);
```
The literal `0` is the constant `uz 0`, at the declared `size_t`. -/

def sumBelowD : Decl S4 := .func none tSize "sum_below" [val tSize "n"]
  (.decl tSize "x" (uz 0) (.loop "i" "n" (.assign "x" (.bin .add (var "x") (var "i"))) "x"))

def sumTest : Test S4 := eq (.call "sum_below" [tSize] [uz 5]) (uz 10)

abbrev sumProg : Program S4 := ⟨[.decl sumBelowD, .test sumTest]⟩

theorem sum_ok : sumProg.ok := by
  items
  · ft
  · unfold TestOK; ft

/-- The accumulator after `k` steps. -/
def sumW : Nat → S4.V
  | 0 => S4.zero
  | k + 1 => S4.binFn .add (sumW k) (S4.index k)

theorem sum_holds : sumProg.holds := by
  items; unfold TestHolds
  have h : Eval [sumBelowD] [] (.call "sum_below" [tSize] [uz 5]) (.atom (sumW 5)) := by
    refine Eval.E_Call (τ := tSize) (ps := [val tSize "n"])
      (B := .decl tSize "x" (uz 0) (.loop "i" "n" (.assign "x" (.bin .add (var "x") (var "i"))) "x"))
      (vs := [.atom (.size 5)]) (List.Mem.head _) rfl ?_ ?_
    · fe
    · apply EBody.E_Decl Eval.E_Const
      apply EBody.E_Loop (c := Four.V.size 5) (w := fun k => .atom (sumW k))
      · rfl
      · rfl
      · intro k _
        apply EStep.E_Assign
        fe
      · rfl
  have h10 : S4.tt = S4.binFn .eq (sumW 5) (.size 10) := by decide
  fe

/-! ### Not printed: a local named as a field

```
struct O { unsigned y;
  constexpr unsigned operator()() const { unsigned y = y; return y; } };
```
By `T_Decl` the initialiser `y` is the field; in C++ it is the local itself,
not yet initialised ([basic.scope.pdecl]/1).  The rules accept the struct; the
condition `Decl.Fresh` refuses it. -/

def selfInitD : Decl S4 :=
  .struct none "O" [(tUint, "y")] (some ⟨tUint, [], .decl tUint "y" (var "y") (.ret (var "y"))⟩)

abbrev selfInitProg : Program S4 := ⟨[.decl selfInitD]⟩

theorem selfInit_ok : selfInitProg.ok := by
  items; ft

/-! ### Not printed: a predicate whose call converts to `bool`

```
template <typename F>
concept IsPredicate = copy_constructible<F> &&
  requires(const F p, unsigned a) { { p(a) } -> convertible_to<bool>; };
struct IsOdd { constexpr unsigned operator()(unsigned x) const { return x & 1u; } };
template <typename F> requires IsPredicate<F>
constexpr bool holds(const F p, unsigned x) { return static_cast<bool>(p(x)); }
static_assert(holds(IsOdd{}, 3u) && !holds(IsOdd{}, 4u));
```
The call of `IsOdd` returns `unsigned`, which converts to `bool`
([conv.bool]).  In the body of `holds`, `p(x)` is typed only under the cast,
by T-Conv (`holds_body_conv`); without the cast the body is not typed
(`holds_without_cast_not_ok`).  The literal `1u` is the constant `u32 1`. -/

def isPredD : Decl S4 := .concept ["F"] "IsPredicate"
  [.concept "copy_constructible" [tv "F"],
   .requires [cst (tv "F") "p", val tUint "a"]
     [⟨.ocall (tv "F") (var "p") [var "a"], .convertibleTo, tBool⟩]]

def isOddD : Decl S4 := .struct none "IsOdd" []
  (some ⟨tUint, [val tUint "x"], .ret (.bin .band (var "x") (u32 1))⟩)
abbrev tIsOdd : Ty S4 := .str "IsOdd"

/-- `p(x)` at the type `F` of `p`. -/
abbrev predCall : Expr S4 := .ocall (tv "F") (var "p") [var "x"]

def holdsD : Decl S4 :=
  .func (some ⟨["F"], [.concept "IsPredicate" [tv "F"]]⟩) tBool "holds"
    [cst (tv "F") "p", val tUint "x"] (.ret (.cast tBool predCall))

/-- `holds(IsOdd{}, n)`, annotated at `F := IsOdd`. -/
abbrev holdsAt (e : Expr S4) : Expr S4 := .call "holds" [tIsOdd, tUint] [.agg tIsOdd [], e]

def predTest : Test S4 := .bin .land (holdsAt (u32 3)) (.un .not (holdsAt (u32 4)))

abbrev declsP : List (Decl S4) := [copyConstructibleD, isPredD, isOddD, holdsD]
abbrev predProg : Program S4 :=
  ⟨[.decl copyConstructibleD, .decl isPredD, .decl isOddD, .decl holdsD, .test predTest]⟩

/-- The body of `holds` at its constraint: `static_cast<bool>(p(x))` by
T-Conv, the required expression `p(a)` of `IsPredicate` at `p, a := p, x`. -/
theorem holds_body_conv :
    Typed [copyConstructibleD, isPredD, isOddD] [.concept "IsPredicate" [tv "F"]]
      (ctx [cst (tv "F") "p", val tUint "x"]) (.cast tBool predCall) tBool :=
  Typed.T_Conv (ps := [cst (tv "F") "p", val tUint "a"])
    (rs := [⟨.ocall (tv "F") (var "p") [var "a"], .convertibleTo, tBool⟩]) (es := [var "p", var "x"])
    (Names.unfold (Names.here (by mem)) (by mem) (List.Mem.tail _ (List.Mem.head _)) rfl) (by mem)
    (by ft) rfl

/-- `holds(IsOdd{}, e)`, a use at `IsOdd`: `IsPredicate<IsOdd>` holds by
Q-Conv, the call of `IsOdd` typed at `unsigned`. -/
theorem holds_use_typed (Γ : Ctx S4) (e : Expr S4) (he : Typed declsP [] Γ e tUint) :
    Typed declsP [] Γ (holdsAt e) tBool := by
  apply Typed.T_Use (σs := [tIsOdd]) <;> ft

theorem pred_ok : predProg.ok := by
  have := holds_body_conv
  items
  · ft
  · ft
  · ft
  · ft
  · unfold TestOK
    have h3 := holds_use_typed [] (u32 3) (by ft)
    have h4 := holds_use_typed [] (u32 4) (by ft)
    ft

/-- `holds(IsOdd{}, e)` at an `e` of value `n`: whether `n & 1` is not zero. -/
theorem holds_eval (η : Env S4) (e : Expr S4) (x : BitVec 32)
    (he : Eval declsP η e (.atom (.uint x))) :
    Eval declsP η (holdsAt e) (.atom (.bool ((x &&& 1).toNat != 0))) := by
  apply Eval.E_Use (σs := [tIsOdd]) <;> fe

theorem pred_holds : predProg.holds := by
  items; unfold TestHolds
  have h3 := holds_eval [] (u32 3) _ .E_Const
  have h4 := holds_eval [] (u32 4) _ .E_Const
  apply Eval.E_Op h3 (Eval.E_Un h4 rfl)
  decide

/-- The body of `holds` without the cast. -/
def holdsNoCastD : Decl S4 :=
  .func (some ⟨["F"], [.concept "IsPredicate" [tv "F"]]⟩) tBool "holds"
    [cst (tv "F") "p", val tUint "x"] (.ret predCall)

/-- Under `IsPredicate<F>`, each required expression named is required with
`convertible_to`. -/
theorem names_pred {Q : Constr S4}
    (h : Names [copyConstructibleD, isPredD, isOddD] [.concept "IsPredicate" [tv "F"]] Q) :
    ∀ ps rs, Q = .requires ps rs → ∀ r ∈ rs, r.res = .convertibleTo := by
  induction h with
  | here hm => intro ps rs e; subst e; simp at hm
  | unfold _ hc hq hQ _ =>
    intro ps rs e r hr
    subst hQ
    simp only [List.mem_cons, List.mem_nil_iff, or_false, copyConstructibleD, isPredD, isOddD,
      Decl.concept.injEq, reduceCtorEq] at hc
    rcases hc with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩
    · exact absurd hq (List.not_mem_nil)
    · simp only [List.mem_cons, List.mem_nil_iff, or_false] at hq
      rcases hq with rfl | rfl
      · simp [Constr.subst] at e
      · simp only [Constr.subst, Constr.requires.injEq] at e
        obtain ⟨-, rfl⟩ := e
        simp only [List.map_cons, List.map_nil, List.mem_cons, List.mem_nil_iff, or_false] at hr
        subst hr
        rfl

/-- **The same body without the cast is not typed**: `p(x)` at `bool` would
need T-Req, and `IsPredicate` requires `p(a)` only with `convertible_to`. -/
theorem holds_without_cast_not_ok :
    ¬ DeclOK [copyConstructibleD, isPredD, isOddD] holdsNoCastD := by
  intro h
  cases h with
  | D_Template _ _ _ _ hB =>
    cases hB with
    | T_Return he =>
      cases he with
      | T_Req hN hr _ _ => exact nomatch (names_pred hN _ _ rfl _ hr)
      | T_Conv _ _ _ he => cases he

/-! ### Not printed: conversions to and from `int`

```
static_assert(static_cast<int>(3u) < static_cast<int>(4u));
static_assert(static_cast<int>(4294967295u) < static_cast<int>(0u));
static_assert(static_cast<int>(3u) == 3);
static_assert(static_cast<unsigned>(static_cast<int>(4294967295u)) == 4294967295u);
static_assert(static_cast<unsigned long long>(static_cast<int>(4294967295u)) ==
              18446744073709551615ull);
static_assert(static_cast<bool>(static_cast<int>(2u)));
```
`4294967295u` converts to the `int` congruent to it modulo `2^32`, `-1`
([conv.integral]/3), which is less than `0` in the order of `int`, not in
that of its bits; back at `unsigned` it is `4294967295u`, at `unsigned long
long` it is `2^64 - 1`, the value congruent to `-1` modulo `2^64`.  The
literal `3` is the constant `i32 3` of `int`. -/

/-- `n`, an `int` (here `n < 2^31`). -/
abbrev i32 (n : Nat) : Expr S4 := .const (.int (BitVec.ofNat 32 n))
abbrev tInt : Ty S4 := .atom .int
/-- `static_cast<int>(e)` -/
abbrev toInt (e : Expr S4) : Expr S4 := .cast tInt e

abbrev intProg : Program S4 :=
  ⟨[.test (.bin .lt (toInt (u32 3)) (toInt (u32 4))),
    .test (.bin .lt (toInt (u32 4294967295)) (toInt (u32 0))),
    .test (eq (toInt (u32 3)) (i32 3)),
    .test (eq (.cast tUint (toInt (u32 4294967295))) (u32 4294967295)),
    .test (eq (.cast (.atom .ull) (toInt (u32 4294967295)))
      (.const (.ull (BitVec.ofNat 64 (2 ^ 64 - 1))))),
    .test (.cast tBool (toInt (u32 2)))]⟩

theorem int_ok : intProg.ok := by
  items <;> unfold TestOK <;> ft

theorem int_holds : intProg.holds := by
  items <;> unfold TestHolds <;> fe

/-! ### Not printed: a type parameter that cannot be deduced

```
template <typename U> constexpr unsigned g(unsigned x) { return x; }
template <typename T> concept P = requires (T a) { { g(a) } -> same_as<T>; };
static_assert(!P<unsigned>);
```
In C++ `g(a)` deduces no `U` ([temp.deduct.type]/4), so the requirement is
false ([expr.prim.req.general]/5) and the test holds.  `T_Use` types `g(a)` at
any `σ̄` (`undeducible_ent`), so `⊩ P<unsigned>`, and the concept-id is
annotated `true` as `Expr.Sat` asks.  The program meets every condition but
`Decl.Deducible` (`undeducible_rules`), which refuses it
(`undeducible_not_admitted`). -/

def gUndD : Decl S4 := .func (some ⟨["U"], []⟩) tUint "g" [val tUint "x"] (.ret (var "x"))
def pUndD : Decl S4 := .concept ["T"] "P"
  [.requires [val (tv "T") "a"] [⟨.call "g" [tv "T"] [var "a"], .sameAs, tv "T"⟩]]
def undTest : Test S4 := .un .not (.cid "P" [tUint] true)
abbrev undProg : Program S4 := ⟨[.decl gUndD, .decl pUndD, .test undTest]⟩

/-- `⊩ P<unsigned>` in the calculus: `g(a)` by `T_Use` at any `U`, here
`bool`. -/
theorem undeducible_ent : Ent [gUndD, pUndD] [] (.concept "P" [tUint]) := by
  have hg : Typed [gUndD, pUndD] [] [("a", tUint)] (.call "g" [tUint] [var "a"]) tUint := by
    apply Typed.T_Use (σs := [tBool]) <;> ft
  ft

/-- Every condition read off the tree but deducibility holds. -/
theorem undeducible_rules :
    undProg.ok ∧ (∀ d ∈ undProg.decls, d.Cond) ∧ (∀ t ∈ Item.tests undProg.items, t.Guarded []) ∧
      (∀ d ∈ undProg.decls, d.Fresh) ∧ ItemsSat [] undProg.items ∧ ItemsReq [] undProg.items ∧
      NoSelfReq undProg.decls := by
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl⟩
  · items
    · ft
    · ft
    · unfold TestOK; ft
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, gUndD, pUndD]
  · simp [Item.tests, Expr.Guarded, undTest]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, gUndD, pUndD]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, gUndD, pUndD, undTest]
    exact ⟨TyOK.atom, undeducible_ent⟩
  · simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, gUndD, pUndD]

end Listings

end Jlt.Featherweight
