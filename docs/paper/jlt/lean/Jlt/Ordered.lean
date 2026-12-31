import Jlt.Bound

/-!
# Calls resolved where a definition stands

`Eval` reaches, at a call `f(ē)` annotated `ts`, any definition of `f` among
**all** the declarations of the program (`E_Call`, `E_Use`, see `Picks`).
C++ does not: a call in the body of a definition is bound among the
declarations before that definition, except that a call in a template body
whose arguments depend on a type parameter is also looked up where the
template is instantiated, in the namespaces associated with the argument types
([basic.lookup.argdep]/4).  The paper adds the
condition "a function called at arguments whose types depend on a type
parameter is named by a qualified name", under which the standard binds every
call by name in a definition among the declarations before it ([temp.res.general]/1,
[basic.lookup.argdep]/1).  This module defines that ordered choice and
shows that it always has a value, the value `Eval` gives.

## Stage A: the circle (`Listings.circleProg`)

```cpp
struct X { unsigned v; };
template <typename T> requires std::copy_constructible<T> constexpr T f(T x) { return x; }
template <typename T> requires std::copy_constructible<T> constexpr T g(T x) { return f(x); }
constexpr X f(X x) { return g(x); }      // later overload of f, calls g
static_assert(g(X{1u}).v == 1u);
```
`circle_stageA`: the program (with the concept first) is admitted, its row
`Coherent` by `circle_coherent` (by induction over the call depth
of `Bound.lean`'s costed derivations: every derivation of a call at `x` gives
`x`), and its test evaluates by `Eval` to `true`.  `Eval` does not see the
order: for every `k` the test has a derivation of call depth at least `k`
(`circle_deep`), built through the later function `f` `k` times.  Unqualified,
clang goes round that circle without end; `Eval` keeps only the finite
derivations, and some of them go round it as often as one likes.

## Stage B: ordered evaluation

`EvalO P m η e v`, `EArgsO`, `EStepO`, `EBodyO`: the rules of `Eval`,
`EArgs`, `EStep`, `EBody`, constructor by constructor, with one more index
`m`, the number of declarations visible where the expression stands.  Every
constructor passes `m` unchanged to its premises, except four:

* `E_Call`: the function is the `i`th declaration of `P` (`P[i]?`) with
  `i < m` (one of `P.take m`); its body is evaluated with `m := i`, the
  declarations before it, where C++ binds the names of that body.
* `E_Use`: likewise for the template at position `i < m`; the body of its
  instance is evaluated with `m := i` ([temp.res.general]/1: the names of
  the instance are those bound at the template's definition, under the
  paper's condition).
* `E_ObjCall`, `E_ObjUse`: a call of an object is no lookup of a name; the
  call operator is that of the struct (template) at any position `i` of `P`,
  and its body is evaluated with `m := i`, the position of the struct.

`E_Mem` is unchanged: a member of the class of the object is found in that
class ([basic.lookup.qual.general]/2), not by a lookup of a name where the
expression stands; under `Unique3` there is one struct of a name.  `E_Agg`
looks nothing up.  A test whose items before it hold `j` declarations is
evaluated with `m := j` (`TestsO`).  Requirements and entailment are typing
and are untouched.

* (B1) `EvalO.forget` (and `EArgsO`, `EStepO`, `EBodyO`): every ordered
  evaluation is an evaluation.
* (B2) `program_totalO`: each declaration of an admitted program is total in
  order at its position
  (`TotalO`).  `functionsO_total`, `templatesO_total`,
  `call_operatorsO_total`, `struct_templatesO_total`: at values of its
  parameter types the body has an ordered evaluation among the declarations
  before the definition, of the type it returns, and it is the one value of
  `functions_total` (...).  `tests_ordered`: every test has an ordered
  evaluation among the declarations before it.
* (B3) `tests_ordered` also gives, for each test,
  `∀ v, Eval pre [] t v ↔ EvalO P pre.length [] t v`; `functionsO_iff`,
  `templatesO_iff`, `call_operatorsO_iff` the same for bodies.
* (B4) `circle_f_in_g`: among the `3` declarations before `g`, a call of `f`
  at `X` has exactly the evaluations by the template `f` (position `2`); the
  function `f` (position `4`) is not among them.  `circle_ordered`: the
  ordered value of the test is `true`, and no other.

The proof reuses the totality proof of `Jlt.Instances` for everything but
existence: `progO_e` follows the typing as `prog3_e` does, takes from
`prog3_e` the values, their types and their uniqueness, and rebuilds each
call with the definition the typing found, which is among the declarations
before the point (`HypO.pre`) and total in order at its own position
(`HypO.total`, by induction over the positions, `program_totalO`).  The
constraints of a template are entailed at the point of use, among more
declarations than those before the template; their meaning in order
(`SemO`) is moved back to the template's position by `SemO.restrict`, which
needs that every function called by name in a required expression has all its
definitions before the template (`Below`, `below_all`).  That is where the
program's conditions enter:

* the second conjunct of `ItemsReq` (no function of the name declared after
  the declaration that calls it in a required expression), which no earlier
  proof used, gives all those definitions before the concept or template;
* `NoSelfReq`, a condition of admission: a function template does not call
  itself in the required expressions of its own header, which `ItemsReq` does
  not exclude.  In C++ the template is not visible in the requires-clause of
  its template-head, which precedes its declarator ([basic.scope.pdecl]/1).

No axiom beyond those of core Lean (`propext`, `Classical.choice`,
`Quot.sound`; `seq_exists` uses choice).
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## Ordered evaluation -/

mutual
/-- `η ⊢ₘ e ⇓ v`: the rules of `Eval`, with `m` the number of declarations
visible where `e` stands.  Each constructor is the one of `Eval` of the same
name; only `E_Call`, `E_Use`, `E_ObjCall`, `E_ObjUse` differ (see the module
doc). -/
inductive EvalO (P : List (Decl S)) : Nat → Env S → Expr S → Value S → Prop
  | E_Var {m : Nat} {η : Env S} {x : Name} {v : Value S} :
      η.lookup x = some v → EvalO P m η (.var x) v
  | E_Const {m : Nat} {η : Env S} {c : S.V} : EvalO P m η (.const c) (.atom c)
  | E_Un {m : Nat} {η : Env S} {u : S.USym} {e : Expr S} {v w : S.V} :
      EvalO P m η e (.atom v) → w = S.unFn u v → EvalO P m η (.un u e) (.atom w)
  | E_Op {m : Nat} {η : Env S} {o : S.BSym} {e₁ e₂ : Expr S} {v₁ v₂ v : S.V} :
      EvalO P m η e₁ (.atom v₁) → EvalO P m η e₂ (.atom v₂) → v = S.binFn o v₁ v₂ →
      EvalO P m η (.bin o e₁ e₂) (.atom v)
  | E_POp {m : Nat} {η : Env S} {o : S.PSym} {e₁ e₂ : Expr S} {v₁ v₂ v : S.V} :
      EvalO P m η e₁ (.atom v₁) → EvalO P m η e₂ (.atom v₂) → S.pbinFn o v₁ v₂ = some v →
      EvalO P m η (.pbin o e₁ e₂) (.atom v)
  | E_True {m : Nat} {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      EvalO P m η e₀ (.atom S.tt) → EvalO P m η e₁ v → EvalO P m η (.cond e₀ e₁ e₂) v
  | E_False {m : Nat} {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      EvalO P m η e₀ (.atom S.ff) → EvalO P m η e₂ v → EvalO P m η (.cond e₀ e₁ e₂) v
  /-- **Changed.**  The function is the `i`th declaration, one of the first
  `m`; its body is evaluated among the `i` declarations before it. -/
  | E_Call {m i : Nat} {η : Env S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {τ : Ty S}
      {ps : List (Param S)} {B : Body S} {vs : List (Value S)} {v : Value S} :
      P[i]? = some (Decl.func none τ f ps B) → i < m → ts = ps.map Param.ty →
      EArgsO P m η es vs → EBodyO P i (bindParams ps vs) B v → EvalO P m η (.call f ts es) v
  /-- **Changed.**  The template is the `i`th declaration, one of the first
  `m`; the body of its instance is evaluated among the `i` declarations
  before it. -/
  | E_Use {m i : Nat} {η : Env S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)}
      {h : Header S} {τ₀ : Ty S} {ps₀ : List (Param S)} {B₀ : Body S}
      {σs : List (Ty S)} {τ : Ty S} {ps : List (Param S)} {B' : Body S}
      {vs : List (Value S)} {v : Value S} :
      P[i]? = some (Decl.func (some h) τ₀ f ps₀ B₀) → i < m →
      (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f ps B') →
      ts = ps.map Param.ty →
      EArgsO P m η es vs → EBodyO P i (bindParams ps vs) B' v → EvalO P m η (.call f ts es) v
  /-- **Changed.**  The struct is the `i`th declaration, at any position: the
  call of an object is no lookup of a name; its call operator is evaluated
  among the `i` declarations before the struct. -/
  | E_ObjCall {m i : Nat} {η : Env S} {O : Name} {e : Expr S} {es : List (Expr S)}
      {ws : List (Value S)} {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
      {vs : List (Value S)} {v : Value S} :
      EvalO P m η e (.tuple ws) → P[i]? = some (Decl.struct none O fs (some ⟨τ, ps, B⟩)) →
      EArgsO P m η es vs → EBodyO P i (bindParams ps vs ++ bindFields fs ws) B v →
      EvalO P m η (.ocall (.str O) e es) v
  /-- **Changed.**  As `E_ObjCall`, for the instance of a struct template. -/
  | E_ObjUse {m i : Nat} {η : Env S} {O : Name} {σs : List (Ty S)} {e : Expr S}
      {es : List (Expr S)} {ws : List (Value S)} {h : Header S} {fs₀ : List (Ty S × Name)}
      {c₀ : Option (CallOp S)} {fs : List (Ty S × Name)} {τ : Ty S}
      {ps : List (Param S)} {B : Body S} {vs : List (Value S)} {v : Value S} :
      EvalO P m η e (.tuple ws) → P[i]? = some (Decl.struct (some h) O fs₀ c₀) →
      (Decl.struct (some h) O fs₀ c₀).inst σs = some (.struct none O fs (some ⟨τ, ps, B⟩)) →
      EArgsO P m η es vs → EBodyO P i (bindParams ps vs ++ bindFields fs ws) B v →
      EvalO P m η (.ocall (.app O σs) e es) v
  | E_Agg {m : Nat} {η : Env S} {τ : Ty S} {es : List (Expr S)} {vs : List (Value S)} :
      EArgsO P m η es vs → EvalO P m η (.agg τ es) (.tuple vs)
  | E_Mem {m : Nat} {η : Env S} {τ : Ty S} {e : Expr S} {y : Name} {vs : List (Value S)}
      {O : Name} {h : Option (Header S)} {fs : List (Ty S × Name)} {c : Option (CallOp S)}
      {k : Nat} {v : Value S} :
      EvalO P m η e (.tuple vs) → τ.head = some O → Decl.struct h O fs c ∈ P →
      fieldIdx fs y = some k → vs[k]? = some v → EvalO P m η (.mem τ e y) v
  | E_Cast {m : Nat} {η : Env S} {τ : Ty S} {e : Expr S} {v w : Value S} :
      EvalO P m η e v → w = v.conv τ → EvalO P m η (.cast τ e) w
  | E_Cid {m : Nat} {η : Env S} {C : Name} {σs : List (Ty S)} {b : Bool} :
      EvalO P m η (.cid C σs b) (.atom (S.ofBool b))

inductive EArgsO (P : List (Decl S)) : Nat → Env S → List (Expr S) → List (Value S) → Prop
  | nil {m : Nat} {η : Env S} : EArgsO P m η [] []
  | cons {m : Nat} {η : Env S} {e : Expr S} {es : List (Expr S)} {v : Value S}
      {vs : List (Value S)} :
      EvalO P m η e v → EArgsO P m η es vs → EArgsO P m η (e :: es) (v :: vs)

inductive EStepO (P : List (Decl S)) : Nat → Env S → Step S → Value S → Prop
  | E_Assign {m : Nat} {η : Env S} {x : Name} {e : Expr S} {v : Value S} :
      EvalO P m η e v → EStepO P m η (.assign x e) v
  | E_StepTrue {m : Nat} {η : Env S} {e₀ e₁ e₂ : Expr S} {x y : Name} {v : Value S} :
      EvalO P m η e₀ (.atom S.tt) → EvalO P m η e₁ v → EStepO P m η (.ite e₀ x e₁ y e₂) v
  | E_StepFalse {m : Nat} {η : Env S} {e₀ e₁ e₂ : Expr S} {x y : Name} {v : Value S} :
      EvalO P m η e₀ (.atom S.ff) → EvalO P m η e₂ v → EStepO P m η (.ite e₀ x e₁ y e₂) v

inductive EBodyO (P : List (Decl S)) : Nat → Env S → Body S → Value S → Prop
  | E_Decl {m : Nat} {η : Env S} {σ : Ty S} {x : Name} {e : Expr S} {B : Body S} {v w : Value S} :
      EvalO P m η e v → EBodyO P m ((x, v) :: η) B w → EBodyO P m η (.decl σ x e B) w
  | E_Return {m : Nat} {η : Env S} {e : Expr S} {v : Value S} :
      EvalO P m η e v → EBodyO P m η (.ret e) v
  | E_BranchTrue {m : Nat} {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      EvalO P m η e₀ (.atom S.tt) → EvalO P m η e₁ v → EBodyO P m η (.ite e₀ e₁ e₂) v
  | E_BranchFalse {m : Nat} {η : Env S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      EvalO P m η e₀ (.atom S.ff) → EvalO P m η e₂ v → EBodyO P m η (.ite e₀ e₁ e₂) v
  | E_Loop {m : Nat} {η : Env S} {i n x : Name} {s : Step S} {c : S.V} {w : Nat → Value S}
      {v : Value S} :
      η.lookup n = some (.atom c) → η.lookup x = some (w 0) →
      (∀ k, k < S.count c → EStepO P m ((i, .atom (S.index k)) :: (x, w k) :: η) s (w (k + 1))) →
      v = w (S.count c) → EBodyO P m η (.loop i n s x) v
end

/-! ## (B1) The order forgotten -/

mutual
/-- **(B1)** Every ordered evaluation is an evaluation. -/
theorem EvalO.forget {P : List (Decl S)} {m : Nat} {η : Env S} {e : Expr S} {v : Value S}
    (h : EvalO P m η e v) : Eval P η e v :=
  match h with
  | .E_Var hl => .E_Var hl
  | .E_Const => .E_Const
  | .E_Un h1 hw => .E_Un (EvalO.forget h1) hw
  | .E_Op h1 h2 hv => .E_Op (EvalO.forget h1) (EvalO.forget h2) hv
  | .E_POp h1 h2 hv => .E_POp (EvalO.forget h1) (EvalO.forget h2) hv
  | .E_True h0 h1 => .E_True (EvalO.forget h0) (EvalO.forget h1)
  | .E_False h0 h2 => .E_False (EvalO.forget h0) (EvalO.forget h2)
  | .E_Call hi _ hts ha hb =>
    .E_Call (List.mem_of_getElem? hi) hts (EArgsO.forget ha) (EBodyO.forget hb)
  | .E_Use hi _ hin hts ha hb =>
    .E_Use (List.mem_of_getElem? hi) hin hts (EArgsO.forget ha) (EBodyO.forget hb)
  | .E_ObjCall he hi ha hb =>
    .E_ObjCall (EvalO.forget he) (List.mem_of_getElem? hi) (EArgsO.forget ha) (EBodyO.forget hb)
  | .E_ObjUse he hi hin ha hb =>
    .E_ObjUse (EvalO.forget he) (List.mem_of_getElem? hi) hin (EArgsO.forget ha)
      (EBodyO.forget hb)
  | .E_Agg ha => .E_Agg (EArgsO.forget ha)
  | .E_Mem he hO hm hk hv => .E_Mem (EvalO.forget he) hO hm hk hv
  | .E_Cast h1 hw => .E_Cast (EvalO.forget h1) hw
  | .E_Cid => .E_Cid
termination_by structural h
theorem EArgsO.forget {P : List (Decl S)} {m : Nat} {η : Env S} {es : List (Expr S)}
    {vs : List (Value S)} (h : EArgsO P m η es vs) : EArgs P η es vs :=
  match h with
  | .nil => .nil
  | .cons he ha => .cons (EvalO.forget he) (EArgsO.forget ha)
termination_by structural h
theorem EStepO.forget {P : List (Decl S)} {m : Nat} {η : Env S} {s : Step S} {v : Value S}
    (h : EStepO P m η s v) : EStep P η s v :=
  match h with
  | .E_Assign he => .E_Assign (EvalO.forget he)
  | .E_StepTrue h0 h1 => .E_StepTrue (EvalO.forget h0) (EvalO.forget h1)
  | .E_StepFalse h0 h2 => .E_StepFalse (EvalO.forget h0) (EvalO.forget h2)
termination_by structural h
theorem EBodyO.forget {P : List (Decl S)} {m : Nat} {η : Env S} {B : Body S} {v : Value S}
    (h : EBodyO P m η B v) : EBody P η B v :=
  match h with
  | .E_Decl he hB => .E_Decl (EvalO.forget he) (EBodyO.forget hB)
  | .E_Return he => .E_Return (EvalO.forget he)
  | .E_BranchTrue h0 h1 => .E_BranchTrue (EvalO.forget h0) (EvalO.forget h1)
  | .E_BranchFalse h0 h2 => .E_BranchFalse (EvalO.forget h0) (EvalO.forget h2)
  | .E_Loop hn hx hst hv => .E_Loop hn hx (fun k hk => EStepO.forget (hst k hk)) hv
termination_by structural h
end

/-! ## What ordered totality is about -/

/-- Every definition named `g` (a function or a function template) is one of
the first `i` declarations of `Pf`. -/
def DefsBefore (Pf : List (Decl S)) (g : Name) (i : Nat) : Prop :=
  ∀ j d, Pf[j]? = some d → d.fname = some g → j < i

theorem DefsBefore.mono {Pf : List (Decl S)} {g : Name} {i i' : Nat} (h : DefsBefore Pf g i)
    (hi : i ≤ i') : DefsBefore Pf g i' := fun j d hj hd => Nat.lt_of_lt_of_le (h j d hj hd) hi

/-- The constraints a declaration states: of a concept, or in the header of a
template or a struct template. -/
def Decl.hdr : Decl S → List (Constr S)
  | .concept _ _ Qs => Qs
  | .func (some h) _ _ _ _ => h.reqs
  | .struct (some h) _ _ _ => h.reqs
  | _ => []

/-- A closed constraint holds by its meaning **in order**: a concept where its
constraints do; a `requires` where each required expression, at any values of
the types of its parameters, has an ordered evaluation among the first `m`
declarations. -/
inductive SemO (Pf : List (Decl S)) (m : Nat) : Constr S → Prop
  | concept {C : Name} {σs : List (Ty S)} {αs : List Name} {Qs : List (Constr S)} :
      Decl.concept αs C Qs ∈ Pf → σs.length = αs.length →
      (∀ Q ∈ Qs, SemO Pf m (Q.subst (TSubst.mk αs σs))) → SemO Pf m (.concept C σs)
  | requires {ps : List (Param S)} {rs : List (Req S)} :
      (∀ r ∈ rs, ∀ vs, VTys Pf vs (ps.map Param.ty) →
        ∃ v, EvalO Pf m (bindParams ps vs) r.expr v) →
      SemO Pf m (.requires ps rs)

/-- The required expressions of a constraint, unfolded through its concepts,
have the shape of clause 2a, and each function they call by name has all its
definitions among the first `i` declarations. -/
inductive Below (Pf : List (Decl S)) (i : Nat) : Constr S → Prop
  | concept {C : Name} {σs : List (Ty S)} :
      (∀ αs Qs, Decl.concept αs C Qs ∈ Pf → σs.length = αs.length →
        ∀ Q ∈ Qs, Below Pf i (Q.subst (TSubst.mk αs σs))) → Below Pf i (.concept C σs)
  | requires {ps : List (Param S)} {rs : List (Req S)} :
      (∀ r ∈ rs, ReqShape ps r.expr ∧
        ∀ g ts es, r.expr = .call g ts es → DefsBefore Pf g i) → Below Pf i (.requires ps rs)

theorem Below.mono {Pf : List (Decl S)} {i i' : Nat} (hi : i ≤ i') {Q : Constr S}
    (h : Below Pf i Q) : Below Pf i' Q := by
  induction h with
  | concept _ ih => exact .concept fun αs Qs hc hl Q hQ => ih αs Qs hc hl Q hQ
  | requires h => exact .requires fun r hr => ⟨(h r hr).1, fun g ts es he => ((h r hr).2 g ts es he).mono hi⟩

/-- A declaration is total **in order**, at its position `i`: its body has an
ordered evaluation among the `i` declarations before it, at any values of the
types of its parameters (and of its fields); a template at every `σ̄` at which
its constraints hold by their meaning and by their meaning in order. -/
def TotalO (Pf : List (Decl S)) (i : Nat) : Decl S → Prop
  | .func none _ _ ps B => ∀ vs, VTys Pf vs (ps.map Param.ty) → ∃ v, EBodyO Pf i (bindParams ps vs) B v
  | .func (some h) _ _ ps B => ∀ σs, σs.length = h.params.length →
      (∀ Q ∈ h.reqs, Sem Pf (Q.subst (TSubst.mk h.params σs))) →
      (∀ Q ∈ h.reqs, SemO Pf i (Q.subst (TSubst.mk h.params σs))) →
      ∀ vs, VTys Pf vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty) →
      ∃ v, EBodyO Pf i (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v
  | .struct none _ fs (some c) => ∀ ws vs, VTys Pf ws (fs.map Prod.fst) →
      VTys Pf vs (c.params.map Param.ty) →
      ∃ v, EBodyO Pf i (bindParams c.params vs ++ bindFields fs ws) c.body v
  | .struct (some h) _ fs (some c) => ∀ σs, σs.length = h.params.length →
      (∀ Q ∈ h.reqs, Sem Pf (Q.subst (TSubst.mk h.params σs))) →
      (∀ Q ∈ h.reqs, SemO Pf i (Q.subst (TSubst.mk h.params σs))) →
      ∀ ws vs, VTys Pf ws ((fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)).map Prod.fst) →
      VTys Pf vs ((c.params.map (Param.subst (TSubst.mk h.params σs))).map Param.ty) →
      ∃ v, EBodyO Pf i (bindParams (c.params.map (Param.subst (TSubst.mk h.params σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)) ws)
        (c.body.subst (TSubst.mk h.params σs)) v
  | _ => True

/-- The hypotheses of ordered progress at a point with `m` declarations
before it, `P` those declarations: each of them total in order at its
position, and the constraints of every declaration of `Pf` `Below` its
position. -/
structure HypO (Pf P : List (Decl S)) (m : Nat) : Prop where
  pre : P = Pf.take m
  total : ∀ j d, j < m → Pf[j]? = some d → TotalO Pf j d
  below : ∀ j d, Pf[j]? = some d → ∀ Q ∈ d.hdr, ∀ θ : TSubst S, Below Pf j (Q.subst θ)

/-! ## Required expressions in order -/

theorem EArgsO.length {P : List (Decl S)} {m : Nat} {η : Env S} :
    ∀ {es : List (Expr S)} {vs : List (Value S)}, EArgsO P m η es vs → es.length = vs.length
  | _, _, .nil => rfl
  | _, _, .cons _ h => by simp [EArgsO.length h]

/-- Variables have their values whatever the declarations visible. -/
theorem argsO_vars {P : List (Decl S)} {m m' : Nat} {η : Env S} :
    ∀ {ps : List (Param S)} {vs : List (Value S)},
      EArgsO P m η (ps.map fun p => .var p.name) vs → EArgsO P m' η (ps.map fun p => .var p.name) vs
  | [], _, h => by cases h; exact .nil
  | _ :: _, _, h => by
    cases h with
    | cons h0 hs =>
      cases h0 with
      | E_Var hl => exact .cons (.E_Var hl) (argsO_vars hs)

/-- **Restriction.**  A required expression of the shape of clause 2a, each of
whose calls by name reaches only definitions among the first `i`, has an
ordered evaluation among the first `i` wherever it has one among more: its
only lookup is that of its own call, the bodies it reaches are evaluated at
their own positions. -/
theorem restrictO {Pf : List (Decl S)} {m i : Nat} {η : Env S} {ps : List (Param S)}
    {r : Expr S} {v : Value S} (hs : ReqShape ps r)
    (hb : ∀ g ts es, r = .call g ts es → DefsBefore Pf g i) (h : EvalO Pf m η r v) :
    EvalO Pf i η r v := by
  unfold ReqShape at hs
  split at hs
  · cases h with
    | E_Un h1 hw => cases h1 with | E_Var hl => exact .E_Un (.E_Var hl) hw
  · cases h with
    | E_Op h1 h2 hw =>
      cases h1 with
      | E_Var hl1 => cases h2 with | E_Var hl2 => exact .E_Op (.E_Var hl1) (.E_Var hl2) hw
  · obtain ⟨rfl, rfl⟩ := hs
    have hd := hb _ _ _ rfl
    cases h with
    | E_Call hi _ hts ha hbd => exact .E_Call hi (hd _ _ hi rfl) hts (argsO_vars ha) hbd
    | E_Use hi _ hin hts ha hbd => exact .E_Use hi (hd _ _ hi rfl) hin hts (argsO_vars ha) hbd
  · obtain ⟨p, rest, rfl, rfl, _, rfl⟩ := hs
    cases h with
    | E_ObjCall h0 hi ha hbd =>
      cases h0 with | E_Var hl => exact .E_ObjCall (.E_Var hl) hi (argsO_vars ha) hbd
    | E_ObjUse h0 hi hin ha hbd =>
      cases h0 with | E_Var hl => exact .E_ObjUse (.E_Var hl) hi hin (argsO_vars ha) hbd
  · exact hs.elim

/-- A constraint that holds by its meaning in order among the first `m`, and
whose calls by name reach only the first `i`, holds so among the first `i`. -/
theorem SemO.restrict {Pf : List (Decl S)} {m i : Nat} {Q : Constr S} (h : SemO Pf m Q)
    (hb : Below Pf i Q) : SemO Pf i Q := by
  induction h with
  | concept hc hlen _ ih =>
    cases hb with
    | concept hb => exact .concept hc hlen fun Q hQ => ih Q hQ (hb _ _ hc hlen Q hQ)
  | requires hreq =>
    cases hb with
    | requires hb =>
      refine .requires fun r hr vs hvs => ?_
      obtain ⟨v, hv⟩ := hreq r hr vs hvs
      exact ⟨v, restrictO (hb r hr).1 (hb r hr).2 hv⟩

/-- A required expression at the values of its parameters: in order, the same
value at expressions that have those values (the direction of `req_eval0`
that progress uses). -/
theorem req_evalO0 {Pf : List (Decl S)} {m : Nat} {η : Env S} {ps : List (Param S)} {r : Expr S}
    {es : List (Expr S)} {vs : List (Value S)} (hrs : ReqShape ps r)
    (hnd : (ps.map Param.name).Nodup) (hE : EArgsO Pf m η es vs) (hlen : es.length = ps.length)
    {v : Value S} (h : EvalO Pf m (bindParams ps vs) r v) :
    EvalO Pf m η (r.substVars ((ps.map Param.name).zip es)) v := by
  have hl : (ps.map Param.name).length = es.length := by simp [hlen]
  have hvl : (ps.map Param.name).length = vs.length := hl.trans hE.length
  unfold bindParams at h
  unfold ReqShape at hrs
  split at hrs
  · rw [hrs] at hl hvl h ⊢
    obtain ⟨e, rfl⟩ := length_one hl.symm
    obtain ⟨w, rfl⟩ := length_one hvl.symm
    cases hE with
    | cons he _ =>
    simp only [List.zip_cons_cons, List.zip_nil_right, Expr.substVars]
    rw [lookup_hd]
    simp only [Option.getD_some]
    cases h with
    | E_Un h1 hw =>
      cases h1 with
      | E_Var hx =>
        simp only [List.zip_cons_cons, List.zip_nil_right] at hx
        rw [lookup_hd] at hx; cases hx
        exact .E_Un he hw
  · rename_i a b
    rw [hrs] at hl hvl hnd h ⊢
    have hab : b ≠ a := fun e => by simp [e] at hnd
    obtain ⟨e₁, e₂, rfl⟩ := length_two hl.symm
    obtain ⟨w₁, w₂, rfl⟩ := length_two hvl.symm
    cases hE with
    | cons he₁ hE =>
    cases hE with
    | cons he₂ _ =>
    simp only [List.zip_cons_cons, List.zip_nil_right, Expr.substVars]
    rw [lookup_hd, lookup_tl _ _ hab, lookup_hd]
    simp only [Option.getD_some]
    cases h with
    | E_Op h1 h2 hv =>
      cases h1 with
      | E_Var hx =>
      cases h2 with
      | E_Var hy =>
        simp only [List.zip_cons_cons, List.zip_nil_right] at hx hy
        rw [lookup_hd] at hx; cases hx
        rw [lookup_tl _ _ hab, lookup_hd] at hy; cases hy
        exact .E_Op he₁ he₂ hv
  · obtain ⟨rfl, rfl⟩ := hrs
    simp only [Expr.substVars]
    rw [vars_eq, substVarsL_vars hnd hl]
    rw [vars_eq] at h
    cases h with
    | E_Call hm hlt hts ha hb =>
      obtain rfl := env_vars_uniq hnd ha.forget hvl
      exact .E_Call hm hlt hts hE hb
    | E_Use hm hlt hi hts ha hb =>
      obtain rfl := env_vars_uniq hnd ha.forget hvl
      exact .E_Use hm hlt hi hts hE hb
  · obtain ⟨p, rest, rfl, rfl, _, rfl⟩ := hrs
    cases hE with
    | nil => simp at hlen
    | cons he hE =>
    rw [List.map_cons, List.nodup_cons] at hnd
    simp only [List.map_cons, List.length_cons, Nat.add_right_cancel_iff] at hl hvl
    simp only [List.map_cons, List.zip_cons_cons, Expr.substVars]
    rw [lookup_hd, vars_eq, substVarsL_cons_notin hnd.1, substVarsL_vars hnd.2 hl]
    simp only [Option.getD_some]
    simp only [List.map_cons, List.zip_cons_cons] at h
    rw [vars_eq] at h
    cases h with
    | E_ObjCall h0 hm ha hb =>
      cases h0 with
      | E_Var hx =>
        rw [lookup_hd] at hx; cases hx
        obtain rfl := env_vars_uniq hnd.2 ((env_vars_cons hnd.1).1 ha.forget) hvl
        exact .E_ObjCall he hm hE hb
    | E_ObjUse h0 hm hi ha hb =>
      cases h0 with
      | E_Var hx =>
        rw [lookup_hd] at hx; cases hx
        obtain rfl := env_vars_uniq hnd.2 ((env_vars_cons hnd.1).1 ha.forget) hvl
        exact .E_ObjUse he hm hi hE hb
  · exact hrs.elim

/-- The same, with types put for the type parameters. -/
theorem req_evalO {Pf : List (Decl S)} {m : Nat} {η : Env S} {θ : TSubst S} {ps : List (Param S)}
    {r : Expr S} {es : List (Expr S)} {vs : List (Value S)} (hrs : ReqShape ps r)
    (hnd : (ps.map Param.name).Nodup) (hlen : es.length = ps.length)
    (hE : EArgsO Pf m η (es.map (Expr.subst θ)) vs) {v : Value S}
    (h : EvalO Pf m (bindParams (ps.map (Param.subst θ)) vs) (r.subst θ) v) :
    EvalO Pf m η ((r.substVars ((ps.map Param.name).zip es)).subst θ) v := by
  rw [Expr.subst_substVars, ← zip_map_right']
  have h' := req_evalO0 (hrs.subst θ) (by rw [names_subst]; exact hnd) hE (by simp [hlen]) h
  rw [names_subst] at h'
  exact h'

/-- What `Δ` names holds by its meaning in order where `Δ` does. -/
theorem names_semO {Pf P : List (Decl S)} {m : Nat} (hsub : ∀ d, d ∈ P → d ∈ Pf) (hU : Unique3 Pf)
    (hW : WF Pf) {Δ : List (Constr S)} {θ : TSubst S} (hΔ : ∀ Q ∈ Δ, SemO Pf m (Q.subst θ)) :
    ∀ {Q : Constr S}, Names P Δ Q → SemO Pf m (Q.subst θ)
  | _, .here hm => hΔ _ hm
  | _, .unfold hN hc hq rfl => by
    have ih := names_semO hsub hU hW hΔ hN
    simp only [Constr.subst] at ih
    cases ih with
    | concept hc' hlen hall =>
      obtain ⟨rfl, rfl⟩ := hU.concept hc' (hsub _ hc)
      obtain ⟨_, hQ⟩ := wf_concept hW (hsub _ hc)
      have hl := hlen
      simp only [Ty.substL_eq, List.length_map] at hl
      rw [Constr.subst_comp θ hl (hQ _ hq)]
      have := hall _ hq
      rwa [Ty.substL_eq] at this

/-! ## Ordered progress

By mutual induction over the static derivation, as `prog3_e`, of which it
uses the values, types and uniqueness: the evaluation that `prog3_e` finds is
rebuilt with each call taking the definition the typing found, which is among
the declarations before the point (`HypO.pre`), and whose body is total in
order at its position (`HypO.total`).  The constraints of a template, entailed
at the point of use among the first `m`, hold in order at the template's
position by `SemO.restrict` (`HypO.below`). -/

theorem HypO.pos {Pf P : List (Decl S)} {m : Nat} (HO : HypO Pf P m) {d : Decl S} (h : d ∈ P) :
    ∃ j, j < m ∧ Pf[j]? = some d := mem_take_idx (HO.pre ▸ h)

mutual
theorem progO_e {Pf P : List (Decl S)} {m : Nat} (H : Hyp Pf P) (HO : HypO Pf P m)
    {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    (hΔO : ∀ Q ∈ Δ, SemO Pf m (Q.subst θ))
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (h : Typed P Δ Γ e τ) :
    ∀ {η : Env S} {G : List (Expr S)}, Agree Pf η (Γ.substC θ) → e.Guarded G → GOK3 Pf θ η G →
      ∃ v, EvalO Pf m η (e.subst θ) v :=
  match h with
  | .T_Var hl => fun hA _ _ => by
    obtain ⟨v, hv, _⟩ := hA _ _ (lookup_substC hl)
    exact ⟨v, .E_Var hv⟩
  | .T_Const _ => fun _ _ _ => ⟨_, .E_Const⟩
  | .T_Un hu he => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨w, hw⟩ := progO_e H HO hΔ hΔs hΔO he hA hg hG
    obtain ⟨v, _, hvt, hvu⟩ := prog3_e H hΔ hΔs he hA hg hG
    obtain rfl := hvu _ hw.forget
    simp only [Ty.subst] at hvt
    obtain ⟨c, rfl, _⟩ := vty_atom hvt
    exact ⟨_, .E_Un hw rfl⟩
  | .T_Op hb h₁ h₂ => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨w₁, hw₁⟩ := progO_e H HO hΔ hΔs hΔO h₁ hA hg.1 hG
    obtain ⟨w₂, hw₂⟩ := progO_e H HO hΔ hΔs hΔO h₂ hA hg.2 hG
    obtain ⟨v₁, _, hvt₁, hu₁⟩ := prog3_e H hΔ hΔs h₁ hA hg.1 hG
    obtain ⟨v₂, _, hvt₂, hu₂⟩ := prog3_e H hΔ hΔs h₂ hA hg.2 hG
    obtain rfl := hu₁ _ hw₁.forget
    obtain rfl := hu₂ _ hw₂.forget
    simp only [Ty.subst] at hvt₁ hvt₂
    obtain ⟨c₁, rfl, _⟩ := vty_atom hvt₁
    obtain ⟨c₂, rfl, _⟩ := vty_atom hvt₂
    exact ⟨_, .E_Op hw₁ hw₂ rfl⟩
  | .T_POp hb h₁ h₂ => fun hA hg hG => by
    have hg' := hg
    simp only [Expr.Guarded] at hg
    obtain ⟨hg₁, hg₂, _⟩ := hg
    obtain ⟨w₁, hw₁⟩ := progO_e H HO hΔ hΔs hΔO h₁ hA hg₁ hG
    obtain ⟨w₂, hw₂⟩ := progO_e H HO hΔ hΔs hΔO h₂ hA hg₂ hG
    obtain ⟨_, _, _, hu₁⟩ := prog3_e H hΔ hΔs h₁ hA hg₁ hG
    obtain ⟨_, _, _, hu₂⟩ := prog3_e H hΔ hΔs h₂ hA hg₂ hG
    obtain ⟨v, hv, _, _⟩ := prog3_e H hΔ hΔs (.T_POp hb h₁ h₂) hA hg' hG
    simp only [Expr.subst] at hv ⊢
    cases hv with
    | E_POp h1 h2 hr =>
      have e₁ := (hu₁ _ h1).trans (hu₁ _ hw₁.forget).symm
      have e₂ := (hu₂ _ h2).trans (hu₂ _ hw₂.forget).symm
      subst e₁ e₂
      exact ⟨_, .E_POp hw₁ hw₂ hr⟩
  | .T_Choice h₀ h₁ h₂ => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨hg₀, hg₁, hg₂⟩ := hg
    obtain ⟨w₀, hw₀⟩ := progO_e H HO hΔ hΔs hΔO h₀ hA hg₀ hG
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs h₀ hA hg₀ hG
    obtain rfl := hu₀ _ hw₀.forget
    simp only [Ty.subst] at hvt₀
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    simp only [Expr.subst]
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO h₁ hA hg₁ (gok3_then hv₀ hG)
      exact ⟨v, .E_True hw₀ hv⟩
    · obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO h₂ hA hg₂ (gok3_else hv₀ hG)
      exact ⟨v, .E_False hw₀ hv⟩
  | .T_Cast he _ => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨w, hw⟩ := progO_e H HO hΔ hΔs hΔO he hA hg hG
    exact ⟨_, .E_Cast hw rfl⟩
  | .T_Cid _ _ => fun _ _ _ => ⟨_, .E_Cid⟩
  | @Typed.T_Call _ _ _ _ f ts es τ ps B hm hts ha => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg hG
    obtain ⟨vs', hE'⟩ := progO_args H HO hΔ hΔs hΔO ha hA hg hG
    rw [hE.uniq hE'.forget] at hE'
    subst hts
    obtain ⟨_, hpc, _⟩ := wf_func H.wf (H.sub _ hm)
    have hts' : Ty.substL θ (ps.map Param.ty) = ps.map Param.ty := by
      rw [Ty.substL_eq]; exact closed_map θ hpc
    rw [hts'] at hvs
    obtain ⟨j, hj, hPj⟩ := HO.pos hm
    obtain ⟨v, hb⟩ := HO.total j _ hj hPj vs hvs
    simp only [Expr.subst]
    rw [hts']
    exact ⟨v, .E_Call hPj hj rfl hE' hb⟩
  | @Typed.T_Use _ _ _ _ f ts es τ' τ αs Qs ps B σs hm hlen hQ hts ha hτ => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg hG
    obtain ⟨vs', hE'⟩ := progO_args H HO hΔ hΔs hΔO ha hA hg hG
    rw [hE.uniq hE'.forget] at hE'
    subst hts hτ
    obtain ⟨_, hQw, hpw, _⟩ := wf_template H.wf (H.sub _ hm)
    have hlen' : (σs.map (Ty.subst θ)).length = αs.length := by simpa using hlen
    rw [targs_comp θ hlen hpw] at hvs
    have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := sem_entall H hΔ hΔs hQ (shaped_map _ hQw) _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_comp θ hlen (hQw Q hQm)] at this
    obtain ⟨j, hj, hPj⟩ := HO.pos hm
    have hsemO : ∀ Q ∈ Qs, SemO Pf j (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := semO_entall H HO hΔ hΔs hΔO hQ (shaped_map _ hQw) _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rw [Constr.subst_comp θ hlen (hQw Q hQm)] at this
      exact this.restrict (HO.below j _ hPj Q hQm _)
    obtain ⟨v, hb⟩ := HO.total j _ hj hPj (σs.map (Ty.subst θ)) hlen' hsem hsemO vs hvs
    have hi : (Decl.func (some ⟨αs, Qs⟩) τ f ps B).inst (σs.map (Ty.subst θ)) =
        some (.func none (τ.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) f
          (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ)))))
          (B.subst (TSubst.mk αs (σs.map (Ty.subst θ))))) := by
      simp only [Decl.inst, Decl.subst]; simp only [hlen', ↓reduceIte]
    simp only [Expr.subst]
    rw [targs_comp θ hlen hpw]
    exact ⟨v, .E_Use hPj hj hi rfl hE' hb⟩
  | @Typed.T_Req _ _ _ _ _ ps rs r τ es hN hr ha he => fun hA hg hG => by
    subst he
    obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hΔs hN
    have hrs : ReqShape ps r := hsh _ hr
    have hlen : es.length = ps.length := by simpa using ha.length
    have hgl := req_guard hrs hnd hlen hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hgl hG
    obtain ⟨vs', hE'⟩ := progO_args H HO hΔ hΔs hΔO ha hA hgl hG
    rw [hE.uniq hE'.forget] at hE'
    have hsem := names_semO H.sub H.uniq H.wf hΔO hN
    simp only [Constr.subst] at hsem
    cases hsem with
    | requires hreq =>
      rw [Expr.substL_eq] at hE'
      rw [Ty.substL_eq, ← tys_subst] at hvs
      obtain ⟨v, hv⟩ := hreq _ (List.mem_map.2 ⟨_, hr, rfl⟩) vs hvs
      exact ⟨v, req_evalO hrs hnd hlen hE' hv⟩
  | @Typed.T_Conv _ _ _ _ _ ps rs r τ es hN hr ha he => fun hA hg hG => by
    subst he
    simp only [Expr.Guarded] at hg
    obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hΔs hN
    have hrs : ReqShape ps r := hsh _ hr
    have hlen : es.length = ps.length := by simpa using ha.length
    have hgl := req_guard hrs hnd hlen hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hgl hG
    obtain ⟨vs', hE'⟩ := progO_args H HO hΔ hΔs hΔO ha hA hgl hG
    rw [hE.uniq hE'.forget] at hE'
    have hsem := names_semO H.sub H.uniq H.wf hΔO hN
    simp only [Constr.subst] at hsem
    cases hsem with
    | requires hreq =>
      rw [Expr.substL_eq] at hE'
      rw [Ty.substL_eq, ← tys_subst] at hvs
      obtain ⟨v, hv⟩ := hreq _ (List.mem_map.2 ⟨_, hr, rfl⟩) vs hvs
      simp only [Expr.subst]
      exact ⟨_, .E_Cast (req_evalO hrs hnd hlen hE' hv) rfl⟩
  | @Typed.T_ObjCall _ _ _ _ O e es fs τ ps B he hm ha => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨w₀, hw₀⟩ := progO_e H HO hΔ hΔs hΔO he hA hg.1 hG
    obtain ⟨v₀, _, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs he hA hg.1 hG
    obtain rfl := hu₀ _ hw₀.forget
    simp only [Ty.subst] at hvt₀
    obtain ⟨ws, fs', c', rfl, hm', hws⟩ := vty_str hvt₀
    obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg.2 hG
    obtain ⟨vs', hE'⟩ := progO_args H HO hΔ hΔs hΔO ha hA hg.2 hG
    rw [hE.uniq hE'.forget] at hE'
    obtain ⟨_, _, hcw⟩ := wf_struct H.wf (H.sub _ hm)
    obtain ⟨hpw, _⟩ := hcw _ _ _ rfl
    rw [Ty.substL_eq, closed_map θ hpw] at hvs
    obtain ⟨j, hj, hPj⟩ := HO.pos hm
    obtain ⟨v, hb⟩ := HO.total j _ hj hPj ws vs hws hvs
    simp only [Expr.subst, Ty.subst]
    exact ⟨v, .E_ObjCall hw₀ hPj hE' hb⟩
  | @Typed.T_ObjUse _ _ _ _ O σs e es αs Qs fs τ τ' ps B he hm hlen hQ ha hτ =>
    fun hA hg hG => by
    subst hτ
    simp only [Expr.Guarded] at hg
    obtain ⟨w₀, hw₀⟩ := progO_e H HO hΔ hΔs hΔO he hA hg.1 hG
    obtain ⟨v₀, _, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs he hA hg.1 hG
    obtain rfl := hu₀ _ hw₀.forget
    simp only [Ty.subst, Ty.substL_eq] at hvt₀
    obtain ⟨ws, hd', fs', c', rfl, hm', _, hws⟩ := vty_app hvt₀
    obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct (H.sub _ hm) hm'
    cases hh
    obtain ⟨_, hQw, _, hcw⟩ := wf_struct_t H.wf (H.sub _ hm)
    obtain ⟨hpw, _⟩ := hcw _ _ _ rfl
    have hlen' : (σs.map (Ty.subst θ)).length = αs.length := by simpa using hlen
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs ha hA hg.2 hG
    obtain ⟨vs', hE'⟩ := progO_args H HO hΔ hΔs hΔO ha hA hg.2 hG
    rw [hE.uniq hE'.forget] at hE'
    rw [targs_comp θ hlen hpw] at hvs
    have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := sem_entall H hΔ hΔs hQ (shaped_map _ hQw) _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_comp θ hlen (hQw Q hQm)] at this
    obtain ⟨j, hj, hPj⟩ := HO.pos hm
    have hsemO : ∀ Q ∈ Qs, SemO Pf j (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := semO_entall H HO hΔ hΔs hΔO hQ (shaped_map _ hQw) _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rw [Constr.subst_comp θ hlen (hQw Q hQm)] at this
      exact this.restrict (HO.below j _ hPj Q hQm _)
    obtain ⟨v, hb⟩ := HO.total j _ hj hPj (σs.map (Ty.subst θ)) hlen' hsem hsemO ws vs hws hvs
    have hi : (Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)).inst (σs.map (Ty.subst θ)) =
        some (.struct none O (fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst θ))), f.2))
          (some ⟨τ.subst (TSubst.mk αs (σs.map (Ty.subst θ))),
            ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ)))),
            B.subst (TSubst.mk αs (σs.map (Ty.subst θ)))⟩)) := by
      simp only [Decl.inst, Decl.subst, Option.map, CallOp.subst]; simp only [hlen', ↓reduceIte]
    simp only [Expr.subst, Ty.subst, Ty.substL_eq]
    exact ⟨v, .E_ObjUse hw₀ hPj hi hE' hb⟩
  | .T_Agg _ ha => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hE'⟩ := progO_args H HO hΔ hΔs hΔO ha hA hg hG
    simp only [Expr.subst]
    exact ⟨_, .E_Agg hE'⟩
  | .T_AggUse _ _ _ ha => fun hA hg hG => by
    simp only [Expr.Guarded] at hg
    obtain ⟨vs, hE'⟩ := progO_args H HO hΔ hΔs hΔO ha hA hg hG
    simp only [Expr.subst]
    exact ⟨_, .E_Agg hE'⟩
  | .T_Mem he hm hf => fun hA hg hG => by
    have hg' := hg
    simp only [Expr.Guarded] at hg
    obtain ⟨w₀, hw₀⟩ := progO_e H HO hΔ hΔs hΔO he hA hg hG
    obtain ⟨_, _, _, hu₀⟩ := prog3_e H hΔ hΔs he hA hg hG
    obtain ⟨v, hv, _, _⟩ := prog3_e H hΔ hΔs (.T_Mem he hm hf) hA hg' hG
    simp only [Expr.subst] at hv ⊢
    cases hv with
    | E_Mem h1 hO hm' hk hw =>
      have e₀ := (hu₀ _ h1).trans (hu₀ _ hw₀.forget).symm
      subst e₀
      exact ⟨_, .E_Mem hw₀ hO hm' hk hw⟩
  | .T_MemUse he hm hl hf hτ => fun hA hg hG => by
    have hg' := hg
    simp only [Expr.Guarded] at hg
    obtain ⟨w₀, hw₀⟩ := progO_e H HO hΔ hΔs hΔO he hA hg hG
    obtain ⟨_, _, _, hu₀⟩ := prog3_e H hΔ hΔs he hA hg hG
    obtain ⟨v, hv, _, _⟩ := prog3_e H hΔ hΔs (.T_MemUse he hm hl hf hτ) hA hg' hG
    simp only [Expr.subst] at hv ⊢
    cases hv with
    | E_Mem h1 hO hm' hk hw =>
      have e₀ := (hu₀ _ h1).trans (hu₀ _ hw₀.forget).symm
      subst e₀
      exact ⟨_, .E_Mem hw₀ hO hm' hk hw⟩
termination_by structural h

theorem progO_args {Pf P : List (Decl S)} {m : Nat} (H : Hyp Pf P) (HO : HypO Pf P m)
    {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    (hΔO : ∀ Q ∈ Δ, SemO Pf m (Q.subst θ))
    {Γ : Ctx S} {es : List (Expr S)} {ts : List (Ty S)} (h : TArgs P Δ Γ es ts) :
    ∀ {η : Env S} {G : List (Expr S)}, Agree Pf η (Γ.substC θ) → Expr.GuardedL G es →
      GOK3 Pf θ η G → ∃ vs, EArgsO Pf m η (Expr.substL θ es) vs :=
  match h with
  | .nil => fun _ _ _ => ⟨[], .nil⟩
  | .cons he hs => fun hA hg hG => by
    simp only [Expr.GuardedL] at hg
    obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO he hA hg.1 hG
    obtain ⟨vs, hE⟩ := progO_args H HO hΔ hΔs hΔO hs hA hg.2 hG
    exact ⟨v :: vs, .cons hv hE⟩
termination_by structural h

/-- Entailment among the first `m`, under constraints that hold by their
meaning in order there, gives a constraint that holds so. -/
theorem semO_ent {Pf P : List (Decl S)} {m : Nat} (H : Hyp Pf P) (HO : HypO Pf P m)
    {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    (hΔO : ∀ Q ∈ Δ, SemO Pf m (Q.subst θ))
    {Q : Constr S} (h : Ent P Δ Q) : Q.Shaped → SemO Pf m (Q.subst θ) :=
  match h with
  | .Ent_Named hN => fun _ => names_semO H.sub H.uniq H.wf hΔO hN
  | @Ent.Ent_Concept _ _ _ C σs αs Qs hc hlen hall => fun _ => by
    obtain ⟨_, hQw⟩ := wf_concept H.wf (H.sub _ hc)
    simp only [Constr.subst, Ty.substL_eq]
    refine .concept (H.sub _ hc) (by simpa using hlen) (fun Q hQ => ?_)
    have := semO_entall H HO hΔ hΔs hΔO hall (shaped_map _ hQw) _ (List.mem_map.2 ⟨Q, hQ, rfl⟩)
    rwa [Constr.subst_comp θ hlen (hQw Q hQ)] at this
  | @Ent.Ent_Req _ _ _ ps rs hrs => fun hsh => by
    obtain ⟨_, hshape⟩ := hsh
    simp only [Constr.subst]
    refine .requires (fun r' hr' vs hvs => ?_)
    obtain ⟨r, hr, rfl⟩ := List.mem_map.1 hr'
    have hA : Agree Pf (bindParams (ps.map (Param.subst θ)) vs) ((ctx ps).substC θ) := by
      rw [← ctx_subst]; exact agree_params hvs
    exact semO_reqs H HO hΔ hΔs hΔO hrs (fun r hr => (hshape r hr).guarded) r hr _ hA
termination_by structural h

theorem semO_entall {Pf P : List (Decl S)} {m : Nat} (H : Hyp Pf P) (HO : HypO Pf P m)
    {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    (hΔO : ∀ Q ∈ Δ, SemO Pf m (Q.subst θ))
    {Qs : List (Constr S)} (h : EntAll P Δ Qs) :
    (∀ Q ∈ Qs, Q.Shaped) → ∀ Q ∈ Qs, SemO Pf m (Q.subst θ) :=
  match h with
  | .nil => fun _ _ hQ => nomatch hQ
  | .cons he hs => fun hsh Q hQ => by
    rcases List.mem_cons.1 hQ with e | hQ
    · rw [e]; exact semO_ent H HO hΔ hΔs hΔO he (hsh _ (List.mem_cons_self ..))
    · exact semO_entall H HO hΔ hΔs hΔO hs (fun Q h => hsh Q (List.mem_cons_of_mem _ h)) Q hQ
termination_by structural h

theorem semO_reqs {Pf P : List (Decl S)} {m : Nat} (H : Hyp Pf P) (HO : HypO Pf P m)
    {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    (hΔO : ∀ Q ∈ Δ, SemO Pf m (Q.subst θ))
    {Γ : Ctx S} {rs : List (Req S)} (h : ReqsOK P Δ Γ rs) :
    (∀ r ∈ rs, r.expr.Guarded []) → ∀ r ∈ rs, ∀ η : Env S, Agree Pf η (Γ.substC θ) →
      ∃ v, EvalO Pf m η (r.expr.subst θ) v :=
  match h with
  | .nil => fun _ _ hr _ => nomatch hr
  | .cons ht hs => fun hg r hr η hA => by
    rcases List.mem_cons.1 hr with e | hr
    · rw [e]; exact progO_e H HO hΔ hΔs hΔO ht hA (hg _ (List.mem_cons_self ..)) (gok3_nil _ _ _)
    · exact semO_reqs H HO hΔ hΔs hΔO hs (fun r h => hg r (List.mem_cons_of_mem _ h)) r hr η hA
  | .conv ht _ hs => fun hg r hr η hA => by
    rcases List.mem_cons.1 hr with e | hr
    · rw [e]; exact progO_e H HO hΔ hΔs hΔO ht hA (hg _ (List.mem_cons_self ..)) (gok3_nil _ _ _)
    · exact semO_reqs H HO hΔ hΔs hΔO hs (fun r h => hg r (List.mem_cons_of_mem _ h)) r hr η hA
termination_by structural h
end

theorem progO_step {Pf P : List (Decl S)} {m : Nat} (H : Hyp Pf P) (HO : HypO Pf P m)
    {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    (hΔO : ∀ Q ∈ Δ, SemO Pf m (Q.subst θ))
    {Γ : Ctx S} {x : Name} {s : Step S} {τ : Ty S} (h : TStep P Δ Γ x s τ) {η : Env S}
    (hA : Agree Pf η (Γ.substC θ)) (hg : s.Guarded) :
    ∃ v, EStepO Pf m η (s.subst θ) v := by
  cases h with
  | T_Assign he =>
    obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO he hA hg (gok3_nil _ _ _)
    exact ⟨v, .E_Assign hv⟩
  | T_StepIf h₀ h₁ h₂ =>
    simp only [Step.Guarded] at hg
    obtain ⟨hg₀, hg₁, hg₂⟩ := hg
    obtain ⟨w₀, hw₀⟩ := progO_e H HO hΔ hΔs hΔO h₀ hA hg₀ (gok3_nil _ _ _)
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs h₀ hA hg₀ (gok3_nil _ _ _)
    obtain rfl := hu₀ _ hw₀.forget
    simp only [Ty.subst] at hvt₀
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    simp only [Step.subst]
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · have hG := gok3_then hv₀ (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO h₁ hA hg₁ hG
      exact ⟨v, .E_StepTrue hw₀ hv⟩
    · have hG := gok3_else hv₀ (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO h₂ hA hg₂ hG
      exact ⟨v, .E_StepFalse hw₀ hv⟩

theorem progO_body {Pf P : List (Decl S)} {m : Nat} (H : Hyp Pf P) (HO : HypO Pf P m)
    {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    (hΔO : ∀ Q ∈ Δ, SemO Pf m (Q.subst θ))
    {Γ : Ctx S} {B : Body S} {τ : Ty S} (h : TBody P Δ Γ B τ) :
    ∀ {η : Env S} {ro : List Name}, Agree Pf η (Γ.substC θ) → B.Cond ro →
      ∃ v, EBodyO Pf m η (B.subst θ) v := by
  induction h with
  | T_Decl he _ ih =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO he hA hc.1 (gok3_nil _ _ _)
    obtain ⟨v₀, _, hvt, hu⟩ := prog3_e H hΔ hΔs he hA hc.1 (gok3_nil _ _ _)
    obtain rfl := hu _ hv.forget
    obtain ⟨w, hw⟩ := ih (agree_cons hA hvt) hc.2
    simp only [Body.subst]
    exact ⟨w, .E_Decl hv hw⟩
  | T_Return he =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO he hA hc (gok3_nil _ _ _)
    exact ⟨v, .E_Return hv⟩
  | T_Branch h₀ h₁ h₂ =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨hg₀, hg₁, hg₂⟩ := hc
    obtain ⟨w₀, hw₀⟩ := progO_e H HO hΔ hΔs hΔO h₀ hA hg₀ (gok3_nil _ _ _)
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs h₀ hA hg₀ (gok3_nil _ _ _)
    obtain rfl := hu₀ _ hw₀.forget
    simp only [Ty.subst] at hvt₀
    obtain ⟨c₀, rfl, hc₀⟩ := vty_atom hvt₀
    simp only [Body.subst]
    rcases S.bool_cases c₀ hc₀ with rfl | rfl
    · have hG := gok3_then hv₀ (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO h₁ hA hg₁ hG
      exact ⟨v, .E_BranchTrue hw₀ hv⟩
    · have hG := gok3_else hv₀ (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      obtain ⟨v, hv⟩ := progO_e H HO hΔ hΔs hΔO h₂ hA hg₂ hG
      exact ⟨v, .E_BranchFalse hw₀ hv⟩
  | @T_Loop Γ i n x s τ hn hx hs =>
    intro η ro hA hc
    simp only [Body.Cond] at hc
    obtain ⟨_, _, _, _, hgs⟩ := hc
    obtain ⟨vn, hvn, hvnt⟩ := hA _ _ (lookup_substC hn)
    simp only [Ty.subst] at hvnt
    obtain ⟨c, rfl, _⟩ := vty_atom hvnt
    have hx' := lookup_substC (θ := θ) hx
    obtain ⟨v₀, hv₀, hvt₀⟩ := hA _ _ hx'
    have step : ∀ k (v : Value S), VTy Pf v (τ.subst θ) →
        ∃ v', EStepO Pf m ((i, .atom (S.index k)) :: (x, v) :: η) (s.subst θ) v' ∧
          VTy Pf v' (τ.subst θ) := by
      intro k v hv
      have hA' := agree_cons (x := i) (agree_set hA hx' hv) (.atom (index_size k))
      obtain ⟨v', h1⟩ := progO_step H HO hΔ hΔs hΔO hs hA' hgs
      obtain ⟨v'', _, h2, h3⟩ := prog3_step H hΔ hΔs hs hA' hgs
      obtain rfl := h3 _ h1.forget
      exact ⟨v', h1, h2⟩
    obtain ⟨w, hw0, hw⟩ := seq_exists (Q := fun v => VTy Pf v (τ.subst θ)) v₀ hvt₀ step
    simp only [Body.subst]
    exact ⟨w (S.count c), .E_Loop hvn (hw0 ▸ hv₀) (fun k _ => (hw k).2) rfl⟩

/-- A declaration at position `k`, ok among the `k` before it and meeting the
conditions, among declarations total in order at their positions, is total
in order at its own. -/
theorem declO_total {Pf : List (Decl S)} {k : Nat} (H : Hyp Pf (Pf.take k))
    (HO : HypO Pf (Pf.take k) k) {d : Decl S} (hd : DeclOK (Pf.take k) d) (hc : d.Cond) :
    TotalO Pf k d := by
  cases hd with
  | D_Concept _ _ => trivial
  | @D_Fun τ f ps B _ _ hB =>
    intro vs hvs
    have hA : Agree Pf (bindParams ps vs) ((ctx ps).substC []) := by
      rw [substC_nil]; exact agree_params hvs
    have := progO_body H HO (Δ := []) (θ := []) (fun _ h => nomatch h) (fun _ h => nomatch h)
      (fun _ h => nomatch h) hB hA hc
    simpa only [Body.subst_nil] using this
  | @D_Template αs Qs τ f ps B _ hQ _ _ hB =>
    intro σs _ hsem hsemO vs hvs
    have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
        ((ctx ps).substC (TSubst.mk αs σs)) := by
      rw [← ctx_subst]; exact agree_params hvs
    exact progO_body H HO hsem (fun Q h => (hQ Q h).shaped) hsemO hB hA hc
  | @D_Struct O fs c _ hcall =>
    cases hcall with
    | none => trivial
    | @some τ ps B _ _ hB =>
      intro ws vs hws hvs
      have hA : Agree Pf (bindParams ps vs ++ bindFields fs ws) ((ctx ps ++ fieldCtx fs).substC []) := by
        rw [substC_nil]; exact agree_call hvs hws
      have := progO_body H HO (Δ := []) (θ := []) (fun _ h => nomatch h) (fun _ h => nomatch h)
        (fun _ h => nomatch h) hB hA hc
      simpa only [Body.subst_nil] using this
  | @D_StructTemplate αs Qs O fs c _ hQ _ hcall =>
    cases hcall with
    | none => trivial
    | @some τ ps B _ _ hB =>
      intro σs _ hsem hsemO ws vs hws hvs
      have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
          ((ctx ps ++ fieldCtx fs).substC (TSubst.mk αs σs)) := by
        rw [substC_append, ← ctx_subst, ← fieldCtx_subst]; exact agree_call hvs hws
      exact progO_body H HO hsem (fun Q h => (hQ Q h).shaped) hsemO hB hA hc

/-! ## The program: every declaration total in order -/

/-- The second conjunct of `ItemsReq`, by position: a definition named `g`
at position `j` follows no declaration that calls `g` in a required
expression. -/
theorem itemsReq_pos : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsReq pre is →
    ∀ j d, (Item.decls is)[j]? = some d → ∀ g, d.fname = some g →
      ∀ e ∈ pre ++ (Item.decls is).take j, g ∉ e.reqCalls
  | [], _, _, j, d, hj, _, _, _, _ => by simp [Item.decls] at hj
  | .decl d' :: is, pre, h, 0, d, hj, g, hg, e, he => by
    simp only [Item.decls, List.getElem?_cons_zero, Option.some.injEq] at hj
    subst hj
    simp only [List.take_zero, List.append_nil] at he
    exact h.2.1 g hg e he
  | .decl d' :: is, pre, h, j + 1, d, hj, g, hg, e, he => by
    simp only [Item.decls, List.getElem?_cons_succ] at hj
    refine itemsReq_pos is (pre ++ [d']) h.2.2 j d hj g hg e ?_
    simpa [Item.decls] using he
  | .test _ :: is, pre, h, j, d, hj, g, hg, e, he => by
    simp only [Item.decls] at hj he
    exact itemsReq_pos is pre h j d hj g hg e he

/-- Each function called in a required expression of the declaration at
position `k` has all its definitions before `k`. -/
theorem reqs_before (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    ∀ k e g, p.decls[k]? = some e → g ∈ e.reqCalls → DefsBefore p.decls g k := by
  intro k e g hk hg j d hj hd
  rcases Nat.lt_trichotomy j k with h | rfl | h
  · exact h
  · rw [hk] at hj; cases hj; exact absurd hg (had.noSelf e (List.mem_of_getElem? hk) g hd)
  · have he : e ∈ p.decls.take j := by
      apply List.mem_of_getElem? (i := k)
      rw [List.getElem?_take_of_lt h]; exact hk
    exact absurd hg (itemsReq_pos p.items [] had.req j d hj g hd e (by simpa [Program.decls] using he))

theorem hdr_qok {P : List (Decl S)} {d : Decl S} (h : DeclOK P d) :
    ∀ Q ∈ d.hdr, ∃ αs, QOK P αs Q := by
  cases h with
  | D_Concept _ hQ => exact fun Q h => ⟨_, hQ Q h⟩
  | D_Fun _ _ _ => exact fun _ h => nomatch h
  | D_Template _ hQ _ _ _ => exact fun Q h => ⟨_, hQ Q h⟩
  | D_Struct _ _ => exact fun _ h => nomatch h
  | D_StructTemplate _ hQ _ _ => exact fun Q h => ⟨_, hQ Q h⟩

theorem hdr_calls {d : Decl S} {Q : Constr S} (hQ : Q ∈ d.hdr) {g : Name} (hg : g ∈ Q.reqCalls) :
    g ∈ d.reqCalls := by
  match d with
  | .concept _ _ Qs => exact List.mem_flatMap.2 ⟨Q, hQ, hg⟩
  | .func (some h) _ _ _ _ => exact List.mem_flatMap.2 ⟨Q, hQ, hg⟩
  | .struct (some h) _ _ _ => exact List.mem_flatMap.2 ⟨Q, hQ, hg⟩
  | .func none _ _ _ _ => exact nomatch hQ
  | .struct none _ _ _ => exact nomatch hQ

theorem call_mem {ps : List (Param S)} {rs : List (Req S)} {r : Req S} (hr : r ∈ rs) {θ : TSubst S}
    {g : Name} {ts : List (Ty S)} {es : List (Expr S)} (h : r.expr.subst θ = .call g ts es) :
    g ∈ (Constr.requires ps rs).reqCalls := by
  simp only [Constr.reqCalls]
  refine List.mem_filterMap.2 ⟨r, hr, ?_⟩
  cases hre : r.expr <;> rw [hre] at h <;> simp [Expr.subst] at h
  obtain ⟨rfl, _, _⟩ := h
  rfl

/-- The constraints of each declaration are `Below` its position. -/
theorem below_all {Pf : List (Decl S)} (hok : DeclsOK [] Pf) (hU : Unique3 Pf)
    (hR : ∀ k e g, Pf[k]? = some e → g ∈ e.reqCalls → DefsBefore Pf g k) :
    ∀ n k, k < n → ∀ d, Pf[k]? = some d → ∀ Q ∈ d.hdr, ∀ θ : TSubst S, Below Pf k (Q.subst θ)
  | 0, _, hk, _, _, _, _, _ => absurd hk (Nat.not_lt_zero _)
  | n + 1, k, hk, d, hd, Q, hQ, θ => by
    have hdk := declsOK_at hok hd
    simp only [List.nil_append] at hdk
    obtain ⟨αs, hq⟩ := hdr_qok hdk Q hQ
    cases hq with
    | concept hc _ _ =>
      simp only [Constr.subst]
      refine .concept fun αs' Qs' hc' _ Q' hQ' => ?_
      obtain ⟨j, hj, hPj⟩ := mem_take_idx hc
      obtain ⟨rfl, rfl⟩ := hU.concept hc' (List.mem_of_getElem? hPj)
      exact (below_all hok hU hR n j (by omega) _ hPj Q' hQ' _).mono (Nat.le_of_lt hj)
    | requires _ _ hrs =>
      simp only [Constr.subst]
      refine .requires fun r' hr' => ?_
      obtain ⟨r, hr, rfl⟩ := List.mem_map.1 hr'
      exact ⟨ReqShape.subst θ (hrs r hr).2,
        fun g ts es heq => hR k d g hd (hdr_calls hQ (call_mem hr heq))⟩

theorem hyp_take (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    (k : Nat) : Hyp p.decls (p.decls.take k) :=
  let H := program_hyp p had
  ⟨fun _ h => List.mem_of_mem_take h, H.uniq, H.coh, H.wf, fun d h => H.total d (List.mem_of_mem_take h)⟩

/-- **Ordered totality of the declarations**: each declaration of an admitted
program is total in order at its position. -/
theorem program_totalO (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    :
    ∀ k d, p.decls[k]? = some d → TotalO p.decls k d := by
  have hok : DeclsOK [] p.decls := items_decls p.items [] had.ok
  have hB := below_all hok had.unique (reqs_before p had)
  have key : ∀ n k, k < n → ∀ d, p.decls[k]? = some d → TotalO p.decls k d := by
    intro n
    induction n with
    | zero => intro k hk; exact absurd hk (Nat.not_lt_zero _)
    | succ n ih =>
      intro k hk d hd
      have hdk := declsOK_at hok hd
      simp only [List.nil_append] at hdk
      exact declO_total (hyp_take p had k)
        ⟨rfl, fun j d' hj hd' => ih j (by omega) d' hd',
          fun j d' hd' => hB (j + 1) j (Nat.lt_succ_self j) d' hd'⟩
        hdk (had.cond d (List.mem_of_getElem? hd))
  exact fun k => key (k + 1) k (Nat.lt_succ_self k)

theorem program_hypO (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    (k : Nat) :
    HypO p.decls (p.decls.take k) k :=
  ⟨rfl, fun j d _ hd => program_totalO p had j d hd,
    fun j d hd => below_all (items_decls p.items [] had.ok) had.unique (reqs_before p had)
      (j + 1) j (Nat.lt_succ_self j) d hd⟩

/-- A closed constraint entailed among all the declarations holds by its
meaning in order at the position of a declaration that states it. -/
theorem semO_of_ent (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {i : Nat} {d : Decl S}
    (hd : p.decls[i]? = some d) {θ : TSubst S}
    (hQ : EntAll p.decls [] (d.hdr.map (Constr.subst θ)))
    (hs : ∀ Q ∈ d.hdr.map (Constr.subst θ), Q.Shaped) : ∀ Q ∈ d.hdr, SemO p.decls i (Q.subst θ) := by
  intro Q hQm
  have H := hyp_take p had p.decls.length
  have HO := program_hypO p had p.decls.length
  rw [List.take_length] at H HO
  have := semO_entall H HO (Δ := []) (θ := []) (fun _ h => nomatch h) (fun _ h => nomatch h)
    (fun _ h => nomatch h) hQ hs _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)
  rw [Constr.subst_nil] at this
  exact this.restrict (HO.below i d hd Q hQm θ)

/-! ## (B2) The theorems in order -/

/-- **Functions, in order.**  The body of the function at position `i`, at any
values of the types of its parameters, has an ordered evaluation among the
`i` declarations before it; its value is the one value of `functions_total`. -/
theorem functionsO_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {i : Nat} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S} (hd : p.decls[i]? = some (Decl.func none τ f ps B))
    (vs : List (Value S)) (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBodyO p.decls i (bindParams ps vs) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs) B v' → v' = v := by
  obtain ⟨v, hv⟩ := program_totalO p had i _ hd vs hvs
  obtain ⟨v₀, _, hvt, hu⟩ := functions_total p had (List.mem_of_getElem? hd) vs hvs
  obtain rfl := hu _ hv.forget
  exact ⟨v, hv, hvt, hu⟩

/-- **Templates, in order.**  The instance of the template at position `i`, at
types whose constraints are entailed among the declarations, likewise. -/
theorem templatesO_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {i : Nat} {h : Header S} {τ : Ty S}
    {f : Name} {ps : List (Param S)} {B : Body S}
    (hd : p.decls[i]? = some (Decl.func (some h) τ f ps B)) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (vs : List (Value S))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, EBodyO p.decls i (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v ∧ VTy p.decls v (τ.subst (TSubst.mk h.params σs)) ∧
      ∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v' → v' = v := by
  obtain ⟨_, hQw, _, _⟩ := wf_template (program_hyp p had).wf (List.mem_of_getElem? hd)
  have hsem := sem_of_ent p had hQ (shaped_map _ hQw)
  have hsemO := semO_of_ent p had hd hQ (shaped_map _ hQw)
  obtain ⟨v, hv⟩ := program_totalO p had i _ hd σs hlen
    (fun Q hQm => hsem _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)) hsemO vs hvs
  obtain ⟨v₀, _, hvt, hu⟩ := templates_total p had (List.mem_of_getElem? hd) hlen hQ vs hvs
  obtain rfl := hu _ hv.forget
  exact ⟨v, hv, hvt, hu⟩

/-- **Call operators, in order.**  The call operator of the struct at
position `i`, at any values of its fields and parameters, has an ordered
evaluation among the `i` declarations before the struct. -/
theorem call_operatorsO_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {i : Nat} {O : Name}
    {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
    (hd : p.decls[i]? = some (Decl.struct none O fs (some ⟨τ, ps, B⟩)))
    (ws vs : List (Value S)) (hws : VTys p.decls ws (fs.map Prod.fst))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBodyO p.decls i (bindParams ps vs ++ bindFields fs ws) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs ++ bindFields fs ws) B v' → v' = v := by
  obtain ⟨v, hv⟩ := program_totalO p had i _ hd ws vs hws hvs
  obtain ⟨v₀, _, hvt, hu⟩ := call_operators_total p had (List.mem_of_getElem? hd) ws vs hws hvs
  obtain rfl := hu _ hv.forget
  exact ⟨v, hv, hvt, hu⟩

/-- **Struct templates, in order.** -/
theorem struct_templatesO_total (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {i : Nat} {h : Header S} {O : Name}
    {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
    (hd : p.decls[i]? = some (Decl.struct (some h) O fs (some ⟨τ, ps, B⟩))) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (ws vs : List (Value S))
    (hws : VTys p.decls ws ((fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)).map Prod.fst))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, EBodyO p.decls i (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)) ws)
        (B.subst (TSubst.mk h.params σs)) v ∧ VTy p.decls v (τ.subst (TSubst.mk h.params σs)) ∧
      ∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)) ws)
        (B.subst (TSubst.mk h.params σs)) v' → v' = v := by
  obtain ⟨_, hQw, _, _⟩ := wf_struct_t (program_hyp p had).wf (List.mem_of_getElem? hd)
  have hsem := sem_of_ent p had hQ (shaped_map _ hQw)
  have hsemO := semO_of_ent p had hd hQ (shaped_map _ hQw)
  obtain ⟨v, hv⟩ := program_totalO p had i _ hd σs hlen
    (fun Q hQm => hsem _ (List.mem_map.2 ⟨Q, hQm, rfl⟩)) hsemO ws vs hws hvs
  obtain ⟨v₀, _, hvt, hu⟩ :=
    struct_templates_total p had (List.mem_of_getElem? hd) hlen hQ ws vs hws hvs
  obtain rfl := hu _ hv.forget
  exact ⟨v, hv, hvt, hu⟩

/-- Where a body has an ordered value that is its only value, its values are
exactly its ordered values. -/
theorem EBodyO.iff_of {Pf : List (Decl S)} {i : Nat} {η : Env S} {B : Body S}
    (h : ∃ v, EBodyO Pf i η B v ∧ ∀ v', EBody Pf η B v' → v' = v) :
    ∀ v, EBody Pf η B v ↔ EBodyO Pf i η B v := by
  obtain ⟨v, hv, hu⟩ := h
  intro w
  exact ⟨fun hw => (hu _ hw) ▸ hv, fun hw => hw.forget⟩

/-- **(B3) for functions.**  The values of the body of the function at
position `i` are exactly its ordered values among the `i` declarations before
it. -/
theorem functionsO_iff (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {i : Nat} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S} (hd : p.decls[i]? = some (Decl.func none τ f ps B))
    (vs : List (Value S)) (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∀ v, EBody p.decls (bindParams ps vs) B v ↔ EBodyO p.decls i (bindParams ps vs) B v :=
  EBodyO.iff_of (by
    obtain ⟨v, hv, _, hu⟩ := functionsO_total p had hd vs hvs
    exact ⟨v, hv, hu⟩)

/-- **(B3) for templates.** -/
theorem templatesO_iff (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {i : Nat} {h : Header S} {τ : Ty S}
    {f : Name} {ps : List (Param S)} {B : Body S}
    (hd : p.decls[i]? = some (Decl.func (some h) τ f ps B)) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (vs : List (Value S))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∀ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v ↔
      EBodyO p.decls i (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v :=
  EBodyO.iff_of (by
    obtain ⟨v, hv, _, hu⟩ := templatesO_total p had hd hlen hQ vs hvs
    exact ⟨v, hv, hu⟩)

/-- **(B3) for call operators.** -/
theorem call_operatorsO_iff (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    {i : Nat} {O : Name}
    {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
    (hd : p.decls[i]? = some (Decl.struct none O fs (some ⟨τ, ps, B⟩)))
    (ws vs : List (Value S)) (hws : VTys p.decls ws (fs.map Prod.fst))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∀ v, EBody p.decls (bindParams ps vs ++ bindFields fs ws) B v ↔
      EBodyO p.decls i (bindParams ps vs ++ bindFields fs ws) B v :=
  EBodyO.iff_of (by
    obtain ⟨v, hv, _, hu⟩ := call_operatorsO_total p had hd ws vs hws hvs
    exact ⟨v, hv, hu⟩)

/-! ## (B3) Tests: the ordered value is the value -/

/-- Each test, at a point with the declarations `pre` before it, has an ordered
evaluation among those `pre.length` declarations, and its ordered values are
exactly its values by `Eval` among `pre`. -/
def TestsO (Pf : List (Decl S)) : List (Decl S) → List (Item S) → Prop
  | _, [] => True
  | pre, .decl d :: is => TestsO Pf (pre ++ [d]) is
  | pre, .test t :: is =>
    (∃ v, EvalO Pf pre.length [] t v) ∧ (∀ v, Eval pre [] t v ↔ EvalO Pf pre.length [] t v) ∧
      TestsO Pf pre is

theorem items_testsO (p : Program S) {R : Ranking p.decls} (had : p.admitted R)
    :
    ∀ (is : List (Item S)) (pre : List (Decl S)), pre ++ Item.decls is = p.decls →
      ItemsOK pre is → ItemsBool pre is → (∀ t ∈ Item.tests is, t.Guarded []) →
      TestsO p.decls pre is
  | [], _, _, _, _, _ => trivial
  | .decl d :: is, pre, he, hok, hb, hg =>
    items_testsO p had is (pre ++ [d]) (by simpa [Item.decls] using he) hok.2 hb
      (by simpa [Item.tests] using hg)
  | .test t :: is, pre, he, hok, hb, hg => by
    simp only [Item.decls, Item.tests] at he hg
    have hpre : p.decls.take pre.length = pre := by rw [← he]; exact List.take_left
    have H := hyp_take p had pre.length
    have HO := program_hypO p had pre.length
    rw [hpre] at H HO
    have ht : t.Guarded [] := hg t (List.mem_cons_self ..)
    obtain ⟨w, hw⟩ := progO_e H HO (Δ := []) (θ := []) (fun _ h => nomatch h)
      (fun _ h => nomatch h) (fun _ h => nomatch h) hok.1 (agree_nil _ _) ht (gok3_nil _ _ _)
    obtain ⟨v₀, _, _, hu⟩ := prog3_e H (Δ := []) (θ := []) (fun _ h => nomatch h)
      (fun _ h => nomatch h) hok.1 (agree_nil _ _) ht (gok3_nil _ _ _)
    rw [Expr.subst_nil] at hw hu
    obtain ⟨⟨c, hc, _, _⟩, hb'⟩ := hb
    have hsub : ∀ d, d ∈ pre → d ∈ p.decls := fun d h => he ▸ List.mem_append_left _ h
    have ec := hu _ (Eval.mono hsub hc)
    refine ⟨⟨w, hw⟩, fun v => ⟨fun h => ?_, fun h => ?_⟩,
      items_testsO p had is pre (by simpa using he) hok.2 hb'
        (fun t' h => hg t' (List.mem_cons_of_mem _ h))⟩
    · rw [hu _ (Eval.mono hsub h), ← hu _ hw.forget]; exact hw
    · rw [hu _ h.forget, ← ec]; exact hc

/-- **(B2), (B3) for the tests.**  Every test of an admitted program has an ordered
evaluation among the declarations before it, and a value is its ordered value exactly where it is
its value by `Eval`. -/
theorem tests_ordered (p : Program S) {R : Ranking p.decls} (had : p.admitted R) :
    TestsO p.decls [] p.items :=
  items_testsO p had p.items [] (by simp [Program.decls]) had.ok
    (tests_boolean p had) had.guarded

/-! ## Stage A: the circle -/

namespace Listings
open Four

abbrev tX : Ty S4 := .str "X"
/-- `struct X { unsigned v; };` -/
def cXD : Decl S4 := .struct none "X" [(tUint, "v")] none
/-- `requires std::copy_constructible<T>` -/
abbrev ccT : Constr S4 := .concept "copy_constructible" [tv "T"]
/-- `template <typename T> requires std::copy_constructible<T> constexpr T f(T x) { return x; }` -/
def cFTD : Decl S4 := .func (some ⟨["T"], [ccT]⟩) (tv "T") "f" [val (tv "T") "x"] (.ret (var "x"))
/-- `template <typename T> requires std::copy_constructible<T> constexpr T g(T x) { return f(x); }` -/
def cGTD : Decl S4 :=
  .func (some ⟨["T"], [ccT]⟩) (tv "T") "g" [val (tv "T") "x"] (.ret (.call "f" [tv "T"] [var "x"]))
/-- `constexpr X f(X x) { return g(x); }` -/
def cFFD : Decl S4 := .func none tX "f" [val tX "x"] (.ret (.call "g" [tX] [var "x"]))
/-- `static_assert(g(X{1u}).v == 1u);` -/
def circleTest : Test S4 := eq (.mem tX (.call "g" [tX] [.agg tX [u32 1]]) "v") (u32 1)
abbrev circleDecls : List (Decl S4) := [copyConstructibleD, cXD, cFTD, cGTD, cFFD]
abbrev circleProg : Program S4 :=
  ⟨[.decl copyConstructibleD, .decl cXD, .decl cFTD, .decl cGTD, .decl cFFD, .test circleTest]⟩

theorem circleG_body :
    Typed [copyConstructibleD, cXD, cFTD] [ccT] (ctx [val (tv "T") "x"])
      (.call "f" [tv "T"] [var "x"]) (tv "T") :=
  Typed.T_Use (σs := [tv "T"]) (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))) rfl
    (.cons (.Ent_Named (.here (List.Mem.head _))) .nil) rfl (.cons (.T_Var rfl) .nil) rfl

theorem circleF_body :
    Typed [copyConstructibleD, cXD, cFTD, cGTD] [] (ctx [val tX "x"])
      (.call "g" [tX] [var "x"]) tX :=
  Typed.T_Use (σs := [tX]) (List.Mem.tail _ (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _)))) rfl
    (.cons (.Ent_Concept (List.Mem.head _) rfl .nil) .nil) rfl (.cons (.T_Var rfl) .nil) rfl

theorem circle_call_g (Γ : Ctx S4) :
    Typed circleDecls [] Γ (.call "g" [tX] [.agg tX [u32 1]]) tX :=
  Typed.T_Use (σs := [tX]) (List.Mem.tail _ (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _)))) rfl
    (.cons (.Ent_Concept (List.Mem.head _) rfl .nil) .nil) rfl
    (.cons (.T_Agg (List.Mem.tail _ (List.Mem.head _)) (.cons (.T_Const rfl) .nil)) .nil) rfl

theorem circle_ok : circleProg.ok := by
  items
  · ft
  · ft
  · ft
  · have := circleG_body; ft
  · have := circleF_body; ft
  · unfold TestOK; have := circle_call_g []; ft

theorem circle_unique : Unique3 circleDecls :=
  ⟨fun h1 h2 => by
    simp [copyConstructibleD, cXD, cFTD, cGTD, cFFD] at h1 h2; simp_all,
   fun h1 h2 => by
    simp [copyConstructibleD, cXD, cFTD, cGTD, cFFD] at h1 h2; simp_all⟩

/-- The instance of a template of one type parameter and one parameter. -/
theorem inst_one {Qs : List (Constr S4)} {τ₀ τ : Ty S4} {f f' : Name} {τp : Ty S4} {B₀ B' : Body S4}
    {σs : List (Ty S4)} {ps : List (Param S4)}
    (hi : (Decl.func (some ⟨["T"], Qs⟩) τ₀ f [val τp "x"] B₀).inst σs = some (.func none τ f' ps B')) :
    ∃ σ, σs = [σ] ∧ ps = [val (τp.subst (TSubst.mk ["T"] [σ])) "x"] ∧
      B' = B₀.subst (TSubst.mk ["T"] [σ]) := by
  match σs, hi with
  | [σ], hi =>
    simp only [Decl.inst, Decl.subst, List.length_singleton, ite_true, Option.some.injEq,
      Decl.func.injEq] at hi
    obtain ⟨_, _, _, h4, rfl⟩ := hi
    exact ⟨σ, rfl, h4.symm, rfl⟩
  | [], hi => simp [Decl.inst] at hi
  | _ :: _ :: _, hi => simp [Decl.inst] at hi

/-- The bodies a call of `f` or `g` can reach: `return x;`, or a call of a
name at `x`. -/
theorem circle_picks {f : Name} {ts : List (Ty S4)} {ps : List (Param S4)} {B : Body S4}
    (hp : Picks circleDecls f ts ps B) :
    ∃ σ, ps = [val σ "x"] ∧ (B = .ret (var "x") ∨ ∃ fn ts', B = .ret (.call fn ts' [var "x"])) := by
  rcases hp with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, hi, _⟩
  · simp only [circleDecls, List.mem_cons, List.not_mem_nil, or_false, copyConstructibleD, cXD,
      cFTD, cGTD, cFFD, Decl.func.injEq, reduceCtorEq, false_and, false_or, true_and] at hm
    obtain ⟨_, _, rfl, rfl⟩ := hm
    exact ⟨_, rfl, .inr ⟨_, _, rfl⟩⟩
  · simp only [circleDecls, List.mem_cons, List.not_mem_nil, or_false, copyConstructibleD, cXD,
      cFTD, cGTD, cFFD, Decl.func.injEq, reduceCtorEq, false_and, false_or] at hm
    rcases hm with ⟨h1, rfl, rfl, rfl, rfl⟩ | ⟨h1, rfl, rfl, rfl, rfl⟩ <;>
    · simp only [Option.some.injEq] at h1
      subst h1
      obtain ⟨σ, rfl, rfl, rfl⟩ := inst_one hi
      first
        | exact ⟨_, rfl, .inl rfl⟩
        | exact ⟨_, rfl, .inr ⟨_, _, rfl⟩⟩

/-- `x` is the one argument of a call at `x`. -/
theorem circle_args {η : Env S4} {vs : List (Value S4)} {d s : Nat}
    (ha : EArgsN circleDecls η [var "x"] vs d s) : ∃ w, vs = [w] ∧ η.lookup "x" = some w := by
  cases ha with
  | cons h0 hn =>
    cases hn
    cases h0 with
    | E_Var hl => exact ⟨_, rfl, hl⟩

/-- **Every derivation of a call at `x` gives the value of `x`**, by induction
over its call depth: the function `f` calls `g`, the instance of `g` calls
`f`, the instance of `f` returns `x`. -/
theorem circle_call : ∀ (n : Nat) {d s : Nat} {η : Env S4} {fn : Name} {ts : List (Ty S4)}
    {v : Value S4}, d ≤ n → EvalN circleDecls η (.call fn ts [var "x"]) v d s → η.lookup "x" = some v
  | n, d, s, η, fn, ts, v, hd, h => by
    cases h with
    | E_Call hm _ ha hb =>
      obtain ⟨w, rfl, hw⟩ := circle_args ha
      simp only [circleDecls, List.mem_cons, List.not_mem_nil, or_false, copyConstructibleD, cXD,
        cFTD, cGTD, cFFD, Decl.func.injEq, reduceCtorEq, false_and, false_or, true_and] at hm
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
      cases hb with
      | E_Return he =>
        match n, hd with
        | 0, hd => exact absurd hd (by omega)
        | n + 1, hd =>
          have := circle_call n (by omega) he
          simp [bindParams] at this
          rw [hw, this]
    | E_Use hm hi _ ha hb =>
      obtain ⟨w, rfl, hw⟩ := circle_args ha
      simp only [circleDecls, List.mem_cons, List.not_mem_nil, or_false, copyConstructibleD, cXD,
        cFTD, cGTD, cFFD, Decl.func.injEq, reduceCtorEq, false_and, false_or] at hm
      rcases hm with ⟨h1, rfl, rfl, rfl, rfl⟩ | ⟨h1, rfl, rfl, rfl, rfl⟩
      · simp only [Option.some.injEq] at h1
        subst h1
        obtain ⟨σ, rfl, rfl, rfl⟩ := inst_one hi
        cases hb with
        | E_Return he =>
          cases he with
          | E_Var hl => simp [bindParams] at hl; rw [hw, hl]
      · simp only [Option.some.injEq] at h1
        subst h1
        obtain ⟨σ, rfl, rfl, rfl⟩ := inst_one hi
        cases hb with
        | E_Return he =>
          match n, hd with
          | 0, hd => exact absurd hd (by omega)
          | n + 1, hd =>
            have := circle_call n (by omega) he
            simp [bindParams] at this
            rw [hw, this]

theorem circle_coherent : Coherent circleDecls := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ hp₁ hp₂ _ _ hb₁ hb₂
  have key : ∀ {ps : List (Param S4)} {B : Body S4} {w : Value S4}, Picks circleDecls f ts ps B →
      EBody circleDecls (bindParams ps vs) B w → vs = w :: vs.tail := by
    intro ps B w hp hb
    obtain ⟨σ, rfl, hB⟩ := circle_picks hp
    rcases hB with rfl | ⟨fn, ts', rfl⟩
    · cases hb with
      | E_Return he =>
        cases he with
        | E_Var hl => exact ovl_lookup hl
    · cases hb with
      | E_Return he =>
        obtain ⟨d, s, hN⟩ := Eval.costed he
        exact ovl_lookup (circle_call d (Nat.le_refl _) hN)
  have e₁ := key hp₁ hb₁
  have e₂ := key hp₂ hb₂
  rw [e₁] at e₂
  exact (List.cons.inj e₂).1

/-- The value of `X{1u}`. -/
abbrev x1 : Value S4 := .tuple [.atom (.uint (BitVec.ofNat 32 1))]

/-- **Derivations through the later function `f`, as many times as one
likes.**  For each `k` a derivation of `f(x)`, `x ↦ w`, at the types `X`,
that passes `k` times through the function `f` (declared after `g`) and then
once through the template `f`; its call depth is at least `k`. -/
theorem circle_deep (w : Value S4) : ∀ k : Nat, ∃ d s,
    EvalN circleDecls [("x", w)] (.call "f" [tX] [var "x"]) w d s ∧ k ≤ d
  | 0 => ⟨_, _, EvalN.E_Use (σs := [tX]) (τ := tX) (ps := [val tX "x"]) (B' := .ret (var "x"))
      (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))) rfl rfl (.cons (.E_Var rfl) .nil)
      (.E_Return (.E_Var rfl)), Nat.zero_le _⟩
  | k + 1 => by
    obtain ⟨d, s, h, hk⟩ := circle_deep w k
    refine ⟨_, _, EvalN.E_Call (τ := tX) (ps := [val tX "x"]) (B := .ret (.call "g" [tX] [var "x"]))
      (List.Mem.tail _ (List.Mem.tail _ (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _))))) rfl
      (.cons (.E_Var rfl) .nil)
      (.E_Return (EvalN.E_Use (σs := [tX]) (τ := tX) (ps := [val tX "x"])
        (B' := .ret (.call "f" [tX] [var "x"]))
        (List.Mem.tail _ (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _)))) rfl rfl
        (.cons (.E_Var rfl) .nil) (.E_Return h))), ?_⟩
    omega

/-- The test through a derivation of `f(x)` in the body of `g`. -/
theorem circle_test_of {d s : Nat}
    (h : EvalN circleDecls [("x", x1)] (.call "f" [tX] [var "x"]) x1 d s) :
    ∃ d' s', EvalN circleDecls [] circleTest (.atom S4.tt) d' s' ∧ d + 1 ≤ d' :=
  ⟨_, _, EvalN.E_Op (EvalN.E_Mem (O := "X") (h := none) (fs := [(tUint, "v")]) (c := none) (k := 0)
      (EvalN.E_Use (σs := [tX]) (τ := tX) (ps := [val tX "x"]) (B' := .ret (.call "f" [tX] [var "x"]))
        (List.Mem.tail _ (List.Mem.tail _ (List.Mem.tail _ (List.Mem.head _)))) rfl rfl
        (.cons (.E_Agg (.cons .E_Const .nil)) .nil) (.E_Return h))
      rfl (List.Mem.tail _ (List.Mem.head _)) rfl rfl) .E_Const (by decide),
    by omega⟩

theorem structRow_circle : circleProg.StructRow := by
  simp [Program.StructRow, Program.decls, Item.decls, copyConstructibleD, cXD, cFTD, cGTD, cFFD]

/-- Each definition of the program returns the type of its one parameter. -/
theorem returns_circle {f : Name} {ts : List (Ty S4)} {τ : Ty S4}
    (h : Returns circleDecls f ts τ) : ts = [τ] := by
  rcases h with ⟨ps, B, hm, rfl⟩ | ⟨αs, Qs, τ₀, ps, B, σs, hm, hl, rfl, rfl⟩
  · simp [copyConstructibleD, cXD, cFTD, cGTD, cFFD] at hm
    obtain ⟨rfl, -, rfl, -⟩ := hm
    rfl
  · simp [copyConstructibleD, cXD, cFTD, cGTD, cFFD] at hm
    rcases hm with ⟨⟨rfl, rfl⟩, rfl, -, rfl, -⟩ | ⟨⟨rfl, rfl⟩, rfl, -, rfl, -⟩ <;>
    match σs, hl with
    | [σ], _ => simp [Ty.subst, TSubst.mk, List.lookup]

theorem oneType_circle : OneType circleDecls := fun h1 h2 => by
  have := (returns_circle h1).symm.trans (returns_circle h2)
  simpa using this

/-- The headers name `copy_constructible<T>` only, a concept of no
constraints: no requirement is named. -/
theorem oneReq_circle :
    ∀ d ∈ circleDecls, ∀ h, d.header = some h → OneReq circleDecls h.reqs := by
  intro d hd h hh
  simp only [circleDecls, List.mem_cons, List.not_mem_nil, or_false] at hd
  rcases hd with rfl | rfl | rfl | rfl | rfl <;>
    simp [Decl.header, copyConstructibleD, cXD, cFTD, cGTD, cFFD] at hh <;>
    subst hh <;>
  · have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
        ¬ Names circleDecls [ccT] (.requires ps rs) := fun hn => by
      have := names_closed (L := [ccT]) (fun Q hQ => hQ) (fun hL hc hq => by
        simp at hL; obtain ⟨rfl, rfl⟩ := hL
        simp [copyConstructibleD, cXD, cFTD, cGTD, cFFD] at hc
        obtain ⟨rfl, rfl⟩ := hc; simp at hq) hn
      simp at this
    exact ⟨fun hn => (key hn).elim, fun hn => (key hn).elim, fun hn => (key hn).elim,
      fun hn => (key hn).elim, fun hn => (key hn).elim⟩

theorem viable_circle {f : Name} {ts : List (Ty S4)} {c : Cand S4}
    (h : Viable circleDecls f ts c) :
    (c = (cFFD, []) ∧ f = "f") ∨ (∃ σ, c = (cFTD, [σ]) ∧ f = "f" ∧ ts = [σ]) ∨
    (∃ σ, c = (cGTD, [σ]) ∧ f = "g" ∧ ts = [σ]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, hl, -, hts⟩⟩ := h
  · simp [copyConstructibleD, cXD, cFTD, cGTD, cFFD] at hm
    obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
    exact .inl ⟨rfl, rfl⟩
  · simp [copyConstructibleD, cXD, cFTD, cGTD, cFFD] at hm
    rcases hm with ⟨rfl, rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl, rfl⟩ <;>
    match σs, hl with
    | [σ], _ =>
      first
        | (refine .inr (.inl ⟨σ, rfl, rfl, ?_⟩)
           subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst])
        | (refine .inr (.inr ⟨σ, rfl, rfl, ?_⟩)
           subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst])

/-- At a call `f(x)` at `X` the function `f` and the instance of the template
`f` are viable; `funFirst` puts the function first. -/
theorem oneBest_circle : OneBest (funFirst circleProg.decls) := by
  refine oneBest_funFirst (fun h1 h2 hn1 hn2 => ?_) (fun h1 h2 hn1 hn2 => ?_)
  · rcases viable_circle h1 with ⟨rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ <;>
      rcases viable_circle h2 with ⟨rfl, he⟩ | ⟨σ', rfl, he, hts⟩ | ⟨σ', rfl, he, hts⟩ <;>
      first | rfl | exact absurd he (by decide) | simp [Decl.header, cFTD, cGTD] at hn1 hn2
  · rcases viable_circle h1 with ⟨rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ <;>
      rcases viable_circle h2 with ⟨rfl, he⟩ | ⟨σ', rfl, he, hts⟩ | ⟨σ', rfl, he, hts⟩ <;>
      first
        | exact absurd he (by decide)
        | (simp at hts; subst hts; rfl)
        | simp [Decl.header, cFFD] at hn1 hn2

/-- The program of the circle is admitted, at the ranking `funFirst`, which
picks the function `f` at `X`. -/
theorem circle_admitted : circleProg.admitted (funFirst circleProg.decls) := by
  refine ⟨circle_ok, ?_, ?_, ?_, ?_, ?_, ?_, ?_, circle_unique, structRow_circle, oneBest_circle,
    oneType_circle, oneReq_circle, circle_coherent⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL,
      copyConstructibleD, cXD, cFTD, cGTD, cFFD]
  · simp [Item.tests, circleTest, Expr.Guarded, Expr.GuardedL]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, copyConstructibleD, cXD, cFTD,
      cGTD, cFFD]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, copyConstructibleD, cXD, cFTD,
      cGTD, cFFD, circleTest]
  · simp [Program.decls, Item.decls, Decl.Deducible, copyConstructibleD, cXD, cFTD, cGTD, cFFD,
      Ty.Occurs]
  · simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, copyConstructibleD, cXD, cFTD,
      cGTD, cFFD]
  · intro d hd g _
    simp only [Program.decls, Item.decls, List.mem_cons, List.not_mem_nil, or_false] at hd
    rcases hd with rfl | rfl | rfl | rfl | rfl <;>
      simp [Decl.reqCalls, Constr.reqCalls, copyConstructibleD, cXD, cFTD, cGTD, cFFD]

/-- **Stage A.**  The program of the circle is admitted and its test holds.  And `Eval` does not see
the order: for every `k` the test has a derivation of call depth at least `k`,
which passes `k` times through the function `f` declared after `g`. -/
theorem circle_stageA :
    circleProg.admitted (funFirst circleProg.decls) ∧
      Eval circleProg.decls [] circleTest (.atom S4.tt) ∧
      ∀ k, ∃ d s, EvalN circleProg.decls [] circleTest (.atom S4.tt) d s ∧ k ≤ d := by
  refine ⟨circle_admitted, ?_, fun k => ?_⟩
  · obtain ⟨d, s, h, _⟩ := circle_deep x1 0
    obtain ⟨_, _, h', _⟩ := circle_test_of h
    exact h'.sound
  · obtain ⟨d, s, h, hk⟩ := circle_deep x1 k
    obtain ⟨d', s', h', hd⟩ := circle_test_of h
    exact ⟨d', s', h', by omega⟩

/-! ### (B4) The circle in order -/

/-- The `3` declarations before `g`. -/
theorem circle_before_g {i : Nat} {d : Decl S4} (hi : i < 3) (h : circleDecls[i]? = some d) :
    d = copyConstructibleD ∨ d = cXD ∨ (d = cFTD ∧ i = 2) := by
  match i, hi with
  | 0, _ => simp at h; exact .inl h.symm
  | 1, _ => simp at h; exact .inr (.inl h.symm)
  | 2, _ => simp at h; exact .inr (.inr ⟨h.symm, rfl⟩)

/-- **In order, the call of `f` in the body of `g` takes the template `f`.**
Among the `3` declarations before `g` (the concept, `X`, the template `f`) a
call `f(ē)` at `X` has exactly the evaluations by the instance of the template
`f` at position `2`, whose body `return x;` is evaluated among the `2`
declarations before it; the function `f`, at position `4`, is not among them. -/
theorem circle_f_in_g (η : Env S4) (es : List (Expr S4)) (v : Value S4) :
    EvalO circleDecls 3 η (.call "f" [tX] es) v ↔
      ∃ vs, EArgsO circleDecls 3 η es vs ∧
        EBodyO circleDecls 2 (bindParams [val tX "x"] vs) (.ret (var "x")) v := by
  constructor
  · intro h
    cases h with
    | E_Call hi hlt _ _ _ =>
      rcases circle_before_g hlt hi with h | h | ⟨h, _⟩ <;>
        simp [copyConstructibleD, cXD, cFTD] at h
    | E_Use hi hlt hin hts ha hb =>
      rcases circle_before_g hlt hi with h | h | ⟨h, rfl⟩
      · simp [copyConstructibleD] at h
      · simp [cXD] at h
      · rw [h] at hin
        obtain ⟨σ, rfl, rfl, rfl⟩ := inst_one hin
        simp only [List.map, List.cons.injEq, and_true] at hts
        rw [← hts] at hb
        exact ⟨_, ha, hb⟩
  · rintro ⟨vs, ha, hb⟩
    exact .E_Use (i := 2) (σs := [tX]) (τ := tX) rfl (by decide) rfl rfl ha hb

/-- **(B4).**  The test of the circle has, in order, the value `true` and no
other; it is its value by `Eval`. -/
theorem circle_ordered :
    EvalO circleDecls 5 [] circleTest (.atom S4.tt) ∧
      ∀ v, EvalO circleDecls 5 [] circleTest v ↔ v = .atom S4.tt := by
  have hT := tests_ordered circleProg circle_admitted
  have hB := tests_boolean circleProg circle_admitted
  simp only [TestsO, ItemsBool, circleProg, List.nil_append, List.cons_append, and_true] at hT hB
  obtain ⟨_, hiff⟩ := hT
  obtain ⟨c, _, _, hcu⟩ := hB
  have htt := circle_stageA.2.1
  have hc := hcu _ htt
  refine ⟨(hiff _).1 htt, fun v => ⟨fun h => ?_, fun h => h ▸ (hiff _).1 htt⟩⟩
  rw [hcu _ ((hiff v).2 h), ← hc]

end Listings

end Jlt.Featherweight
