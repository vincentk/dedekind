import Jlt.Featherweight

/-!
# A lambda as sugar: a closure read as an object of a struct

The surface form, a lambda that captures by copy and is neither `mutable`
nor generic,

```
[=](U a) { return e; }
```

is read as an object of a struct with a field for each variable it captures
and a `const` call operator whose body is `return e;`,

```
struct L { T₁ c₁; …; Tₖ cₖ;
  constexpr τ operator()(U a) const { return e; } };
… L{c₁, …, cₖ} …
```

The standard describes the closure type as a unique, unnamed non-union class
([expr.prim.lambda.closure]/1), with an unnamed non-static data member for
each entity captured by copy ([expr.prim.lambda.capture]/10), initialised
from it where the lambda is evaluated ([expr.prim.lambda.capture]/15 (to
verify)), and a function call operator that is `const` unless the lambda is
`mutable` ([expr.prim.lambda.closure]/5).  In the body a captured variable
names the member ([expr.prim.lambda.capture]/11 (to verify)), as a field of
the implied object does in FJlt (`fieldCtx`, `bindFields`).

What is and is not the same.  The closure type is not an aggregate
([expr.prim.lambda.closure]/2); with a capture it has no default constructor
and a deleted copy assignment ([expr.prim.lambda.closure]/14), and its
members are unnamed.  The struct `L` is an aggregate with named fields, so a
program could write `L{…}` with other values, `L{}`, or an assignment to an
`L`, none of which a closure allows.  What the reading keeps is the value of
the lambda where it stands and the value of each call of it: the members
hold the captured values, and a call evaluates the body with the parameters
and those values (`lambda_call_eval`, `lambda_call_inv`).  The reading is
sound for a program that uses `L` only through `SLambda.expr` and its calls;
that the closure's name is fresh and used nowhere else is the caller's
obligation, not checked here.

The reading adds a declaration.  The readings of `Jlt.Readings` rewrite an
expression or a header in place and add none, so this one is a function on
programs, written anew (`SLambda.readAt`): the struct goes just before the
item where the lambda stands, which then writes `SLambda.expr` for it.  The
captures and the parameters are named by the reading's caller; that a
captured variable is one in scope at the lambda is the hypothesis of
`lambda_typed`.

* `lambda_decl_ok`: the struct is ok where the body is typed over the
  parameters and the captures.
* `lambda_typed`, `lambda_call_typed`: the lambda is typed at its closure
  type where its captured variables are in scope at their types; its call is
  typed at the result type.
* `lambda_eval`, `lambda_call_eval`: the lambda's value is the tuple of the
  values of its captures; its call has the value of the body at the
  arguments and the captured values.  `lambda_call_inv`: the converse, where
  the struct is the only one of its name.
* `Listings.addTo_eval`: `[=](unsigned c) { return a + c; }(b)` at `a = 3`,
  `b = 4` is `7`.

Not covered: a capture by reference, `mutable`, a generic lambda, a lambda in
a template whose captures have a type parameter for type (the struct would
be a struct template), a lambda with no capture converted to a pointer to
function.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-- A lambda `[=](p̄) { return e; }` as written, with the name `closure` the
reading gives its closure type and the variables it captures, with their
types, in the order of the members. -/
structure SLambda (S : Atoms) where
  closure : Name
  caps : List (Ty S × Name)
  ret : Ty S
  params : List (Param S)
  body : Expr S

/-- The struct the reading declares: a field for each capture, the call
operator `const` with the lambda's parameters and body. -/
def SLambda.decl (l : SLambda S) : Decl S :=
  .struct none l.closure l.caps (some ⟨l.ret, l.params, .ret l.body⟩)

/-- The lambda-expression, read: `L{c₁, …, cₖ}`. -/
def SLambda.expr (l : SLambda S) : Expr S :=
  .agg (.str l.closure) (l.caps.map fun c => .var c.2)

/-- **The reading of a program with a lambda**: the closure's struct put
before item `k`, the item where the lambda stands. -/
def SLambda.readAt (l : SLambda S) (p : Program S) (k : Nat) : Program S :=
  ⟨p.items.take k ++ .decl l.decl :: p.items.drop k⟩

/-- The struct is ok where its field types, parameter types and result type
are formed and the body is typed over the parameters and the captures. -/
theorem lambda_decl_ok {P : List (Decl S)} (l : SLambda S)
    (hcaps : ∀ c ∈ l.caps, TyOK P [] c.1) (hps : ∀ p ∈ l.params, TyOK P [] p.ty)
    (hτ : TyOK P [] l.ret) (hb : Typed P [] (ctx l.params ++ fieldCtx l.caps) l.body l.ret) :
    DeclOK P l.decl :=
  .D_Struct hcaps (.some hps hτ (.T_Return hb))

theorem caps_typed {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} :
    ∀ (cs : List (Ty S × Name)), (∀ c ∈ cs, Γ.lookup c.2 = some c.1) →
      TArgs P Δ Γ (cs.map fun c => .var c.2) (cs.map Prod.fst)
  | [], _ => .nil
  | c :: cs, h => .cons (.T_Var (h c (List.mem_cons_self ..)))
      (caps_typed cs (fun c' hc => h c' (List.mem_cons_of_mem _ hc)))

/-- The lambda is typed at its closure type where each captured variable is
in scope at its type. -/
theorem lambda_typed {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (l : SLambda S)
    (hd : l.decl ∈ P) (hcap : ∀ c ∈ l.caps, Γ.lookup c.2 = some c.1) :
    Typed P Δ Γ l.expr (.str l.closure) :=
  .T_Agg hd (caps_typed l.caps hcap)

/-- A call of the lambda is typed at its result type where its arguments are
typed at its parameter types. -/
theorem lambda_call_typed {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (l : SLambda S)
    (hd : l.decl ∈ P) (hcap : ∀ c ∈ l.caps, Γ.lookup c.2 = some c.1) {args : List (Expr S)}
    (ha : TArgs P Δ Γ args (l.params.map Param.ty)) :
    Typed P Δ Γ (.ocall (.str l.closure) l.expr args) l.ret :=
  .T_ObjCall (lambda_typed l hd hcap) hd ha

/-- The value of the lambda: the tuple of the values of its captures, taken
where it is evaluated. -/
theorem lambda_eval {P : List (Decl S)} {η : Env S} (l : SLambda S) {ws : List (Value S)}
    (hw : EArgs P η (l.caps.map fun c => .var c.2) ws) : Eval P η l.expr (.tuple ws) :=
  .E_Agg hw

/-- **The value of a call of the lambda**: the value of its body with the
parameters bound to the arguments' values and each capture to the value it
had where the lambda was evaluated. -/
theorem lambda_call_eval {P : List (Decl S)} {η : Env S} (l : SLambda S) (hd : l.decl ∈ P)
    {ws : List (Value S)} (hw : EArgs P η (l.caps.map fun c => .var c.2) ws)
    {args : List (Expr S)} {vs : List (Value S)} (ha : EArgs P η args vs) {v : Value S}
    (hb : Eval P (bindParams l.params vs ++ bindFields l.caps ws) l.body v) :
    Eval P η (.ocall (.str l.closure) l.expr args) v :=
  .E_ObjCall (lambda_eval l hw) hd ha (.E_Return hb)

/-- The converse, where the closure's struct is the only struct of its name:
every value of the call is such a value of the body. -/
theorem lambda_call_inv {P : List (Decl S)} {η : Env S} (l : SLambda S)
    (hu : ∀ fs c, Decl.struct none l.closure fs c ∈ P →
      fs = l.caps ∧ c = some ⟨l.ret, l.params, .ret l.body⟩)
    {args : List (Expr S)} {v : Value S} (h : Eval P η (.ocall (.str l.closure) l.expr args) v) :
    ∃ ws vs, EArgs P η (l.caps.map fun c => .var c.2) ws ∧ EArgs P η args vs ∧
      Eval P (bindParams l.params vs ++ bindFields l.caps ws) l.body v := by
  cases h with
  | E_ObjCall he hm ha hb =>
    obtain ⟨rfl, hc⟩ := hu _ _ hm
    simp only [Option.some.injEq, CallOp.mk.injEq] at hc
    obtain ⟨rfl, rfl, rfl⟩ := hc
    cases hb with
    | E_Return hr =>
      unfold SLambda.expr at he
      cases he with
      | E_Agg hw => exact ⟨_, _, hw, ha, hr⟩

/-! ## An example at `S4`

```
constexpr unsigned add_to(unsigned a, unsigned b) {
  return [=](unsigned c) { return a + c; }(b); }
static_assert(add_to(3u, 4u) == 7u);
```
read with the closure

```
struct Lam { unsigned a;
  constexpr unsigned operator()(unsigned c) const { return a + c; } };
constexpr unsigned add_to(unsigned a, unsigned b) { return Lam{a}(b); }
```
-/

namespace Listings
open Four

/-- `[=](unsigned c) { return a + c; }`, capturing `a`. -/
def lam : SLambda S4 := ⟨"Lam", [(tUint, "a")], tUint, [val tUint "c"], .bin .add (var "a") (var "c")⟩

def addToD : Decl S4 := .func none tUint "add_to" [val tUint "a", val tUint "b"]
  (.ret (.ocall (.str lam.closure) lam.expr [var "b"]))

def addToTest : Test S4 := eq (.call "add_to" [tUint, tUint] [u32 3, u32 4]) (u32 7)

/-- The program as written, the lambda standing in `add_to`. -/
abbrev addToProg : Program S4 := ⟨[.decl addToD, .test addToTest]⟩

/-- Its reading: the closure declared before `add_to`. -/
theorem addTo_read :
    lam.readAt addToProg 0 = ⟨[.decl lam.decl, .decl addToD, .test addToTest]⟩ := rfl

theorem lam_ok : DeclOK [] lam.decl :=
  lambda_decl_ok lam (by ft) (by ft) (by ft) (by ft)

/-- The read program is ok by the static rules, `add_to`'s body by
`lambda_call_typed`. -/
theorem addTo_ok : (lam.readAt addToProg 0).ok := by
  rw [addTo_read]
  items
  · exact lam_ok
  · refine .D_Fun (by ft) (by ft) (.T_Return ?_)
    exact lambda_call_typed lam (List.Mem.head _) (by ft) (by ft)
  · unfold TestOK; ft

/-- **`add_to(3u, 4u)` is `7u`**, by `lambda_call_eval`. -/
theorem addTo_eval :
    Eval [lam.decl, addToD] [] (.call "add_to" [tUint, tUint] [u32 3, u32 4]) (.atom (.uint 7)) := by
  refine .E_Call (List.Mem.tail _ (List.Mem.head _)) rfl (.cons .E_Const (.cons .E_Const .nil))
    (.E_Return ?_)
  exact lambda_call_eval lam (List.Mem.head _) (.cons (.E_Var rfl) .nil) (.cons (.E_Var rfl) .nil)
    (.E_Op (.E_Var rfl) (.E_Var rfl) (by decide))

/-- The test of the read program holds. -/
theorem addTo_holds : (lam.readAt addToProg 0).holds := by
  rw [addTo_read]
  items
  unfold TestHolds
  have h := addTo_eval
  fe

end Listings

end Jlt.Featherweight
