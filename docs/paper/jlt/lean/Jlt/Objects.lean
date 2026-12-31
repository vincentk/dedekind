import Jlt.Euclid

/-!
# A machine of objects for calls, and its agreement with `Eval`

`Eval` reads a call at the level of values: the arguments are evaluated, the
parameters are bound to their values, the body is evaluated.  The standard
describes a call through objects, and `Run` follows its sentences.

* A store of objects, each a cell with the value it holds; `none` is storage
  that was released.  A location is an object and a path of components into
  it (a member subobject, [intro.object]/2).  A frame names the location of
  each variable in scope.
* "When a function is called, each parameter is initialized with its
  corresponding argument" ([expr.call]/6).  A parameter `τ x` or
  `const τ x` is an object of its own, initialised with the value of the
  argument.  A parameter `const τ& x` binds to the object of an lvalue argument
  ([dcl.init.ref]/5.1), and to a temporary materialised from the value of
  any other argument: one of the parameter's type by [dcl.init.ref]/5.3 and
  [conv.rval], one that needs a conversion by [dcl.init.ref]/5.4.2.
  The implied object of a call operator is a reference to const in the same
  way ([over.match.funcs.general]/4).
* Reading a variable reads the object it names: "the object indicated by the
  glvalue is read (...), and the value contained in the object is the
  prvalue result" ([conv.lval]/3.4); a field of the implied object is a component of that object,
  read through its path.
* The postfix expression of a call is sequenced before its arguments; the
  initialisations of the parameters are indeterminately sequenced with
  respect to each other ([expr.call]/7): the order is a choice
  (`Choice.order`).
* "It is implementation-defined whether the lifetime of a parameter ends when
  the function in which it is defined returns or at the end of the enclosing
  full-expression" ([expr.call]/6): a choice (`Choice.parLate`).
  A temporary bound to a reference parameter persists until the completion of
  the full-expression containing the call ([class.temporary]/6.9); the
  machine leaves this open as well (`Choice.tmpLate`), so the
  theorems hold for the standard's choice and for the other.
* A local `τ x = e;` and the counter of a loop are objects with automatic
  storage duration, released when the block is left ([basic.stc.auto]/1);
  the temporaries of a full-expression are released at its end
  ([class.temporary]/4).  An assignment `x = e` writes the object
  of `x`; a counted loop reads `i` and `n` at every test `i < n`, with the
  standard's `<` at `size_t` (`lt`, a parameter), and writes `i` at `++i`.

What is written only as a condition, not as a rule: a write goes to an object
that the call itself obtained (`cb ≤ a`), never through a reference; a loop's
step assigns the loop's variable (`Step.Into`, the caption's condition); the
implied object of a call is alive and of class type.

The theorems, at every choice (`Choice`) and for every `lt` that counts as
`Counter` says:

* `run_prefix`: an expression leaves the objects it found as they were.
* `Machine.run_store`: at the earliest choices it leaves the store exactly as
  it found it.
* `run_sound`, `eval_complete`, `machine_eval`: the machine and `Eval` give the
  same values, in programs whose bodies meet the conditions of the table
  (`Decl.Cond`) and the caption (`Decl.Named`); `machine_admitted` for an
  admitted program.
* `Machine.args_any_order`, `Temp.full_iff`: the values do not depend on the
  order of the arguments or on the lifetimes; at the end of a full-expression
  the store is the one it started from.
* `Record.field_read`: reading a field of a variable reads the object of the
  variable and takes its component, which is the subobject's value.
* `Count.counter`: in `S4`, `BitVec.ult` at `size_t` is a counter.
-/

set_option autoImplicit false

namespace Jlt.Featherweight.Objects

open Jlt.Featherweight

variable {S : Atoms}

/-! ## Objects, locations, frames -/

/-- The store: a cell for each object whose storage was obtained, in order;
`none` once its storage is released. -/
abbrev Store (S : Atoms) := List (Option (Value S))

/-- A location: an object, and a path of components into it. -/
abbrev Loc := Nat × List Nat

/-- A frame: the location of each variable in scope, the first one counting. -/
abbrev Frame := List (Name × Loc)

/-- Component `k` of a value. -/
def comp : Value S → Nat → Option (Value S)
  | .tuple ws, k => ws[k]?
  | .atom _, _ => none

/-- The component of a value at a path. -/
def vpath : Value S → List Nat → Option (Value S)
  | v, [] => some v
  | v, k :: p => (comp v k).bind (vpath · p)

/-- The value an object holds, if its storage is obtained and not released. -/
def cell (σ : Store S) (a : Nat) : Option (Value S) := (σ[a]?).join

/-- The value at a location. -/
def read (σ : Store S) (l : Loc) : Option (Value S) := (cell σ l.1).bind (vpath · l.2)

/-! ## The open choices -/

/-- What the standard leaves open about a call. -/
structure Choice (S : Atoms) where
  /-- The order in which the arguments initialise their parameters. -/
  order : List (Expr S) → List Nat
  perm : ∀ es, (order es).Perm (List.range es.length)
  /-- The lifetime of a parameter ends at the end of the full-expression
  (`true`) or at the return (`false`). -/
  parLate : Bool
  /-- The same for a temporary bound to a reference parameter. -/
  tmpLate : Bool

/-- The mode of parameter `j`; an argument with no parameter is read as by
value (no such call is typed). -/
def modeAt (ps : List (Param S)) (j : Nat) : Mode := (ps[j]?.map Param.mode).getD .val

/-- The locations of the arguments, in the order of the parameters. -/
def locsOf (out : List (Nat × Loc)) (n : Nat) : List Loc :=
  (List.range n).map fun j => (out.lookup j).getD (0, [])

/-- The frame of a call's parameters. -/
def frameOf (ps : List (Param S)) (n : Nat) (out : List (Nat × Loc)) : Frame :=
  (ps.map Param.name).zip (locsOf out n)

/-- The fields of the implied object at `l`, as components of it. -/
def fieldLocs (l : Loc) (m : Nat) : List Loc := (List.range m).map fun k => (l.1, l.2 ++ [k])

def fieldFrame (fs : List (Ty S × Name)) (l : Loc) : Frame :=
  (fs.map Prod.snd).zip (fieldLocs l fs.length)

/-- An object the call obtained, `(address, temporary?)`, is released at the
return. -/
def Choice.released (C : Choice S) (n : Nat × Bool) : Bool := if n.2 then !C.tmpLate else !C.parLate

def release (σ : Store S) (as : List Nat) : Store S :=
  σ.mapIdx fun a c => if a ∈ as then none else c

/-- Storage above `L` that is all released is given back. -/
def trim (L : Nat) (σ : Store S) : Store S :=
  if (σ.drop L).all Option.isNone then σ.take L else σ

/-- The store after a return: the body's own objects released (block exit),
then the call's objects that the choice releases at the return. -/
def Choice.ret (C : Choice S) (L L₁ : Nat) (ns : List (Nat × Bool)) (σ : Store S) : Store S :=
  trim L (release (σ.take L₁) ((ns.filter C.released).map Prod.fst))

/-- The step assigns `x`. -/
def Step.Into (x : Name) : Step S → Prop
  | .assign y _ => y = x
  | .ite _ y _ z _ => y = x ∧ z = x

/-! ## The machine -/

mutual
/-- `ρ, σ ⊢ e ⇓ v, σ'`, in a call whose own objects start at `cb`. -/
inductive Run (C : Choice S) (lt : S.V → S.V → Bool) (P : List (Decl S)) :
    Frame → Nat → Store S → Expr S → Value S → Store S → Prop
  | R_Var {ρ : Frame} {cb : Nat} {σ : Store S} {x : Name} {l : Loc} {v : Value S} :
      ρ.lookup x = some l → read σ l = some v → Run C lt P ρ cb σ (.var x) v σ
  | R_Const {ρ : Frame} {cb : Nat} {σ : Store S} {c : S.V} :
      Run C lt P ρ cb σ (.const c) (.atom c) σ
  /-- A concept-id reads no object: the value of its annotation. -/
  | R_Cid {ρ : Frame} {cb : Nat} {σ : Store S} {C' : Name} {σs : List (Ty S)} {b : Bool} :
      Run C lt P ρ cb σ (.cid C' σs b) (.atom (S.ofBool b)) σ
  | R_Un {ρ : Frame} {cb : Nat} {σ σ₁ : Store S} {u : S.USym} {e : Expr S} {v w : S.V} :
      Run C lt P ρ cb σ e (.atom v) σ₁ → w = S.unFn u v → Run C lt P ρ cb σ (.un u e) (.atom w) σ₁
  | R_Op {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {o : S.BSym} {e₁ e₂ : Expr S} {v₁ v₂ v : S.V} :
      Run C lt P ρ cb σ e₁ (.atom v₁) σ₁ → Run C lt P ρ cb σ₁ e₂ (.atom v₂) σ₂ →
      v = S.binFn o v₁ v₂ → Run C lt P ρ cb σ (.bin o e₁ e₂) (.atom v) σ₂
  | R_POp {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {o : S.PSym} {e₁ e₂ : Expr S} {v₁ v₂ v : S.V} :
      Run C lt P ρ cb σ e₁ (.atom v₁) σ₁ → Run C lt P ρ cb σ₁ e₂ (.atom v₂) σ₂ →
      S.pbinFn o v₁ v₂ = some v → Run C lt P ρ cb σ (.pbin o e₁ e₂) (.atom v) σ₂
  | R_True {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      Run C lt P ρ cb σ e₀ (.atom S.tt) σ₁ → Run C lt P ρ cb σ₁ e₁ v σ₂ →
      Run C lt P ρ cb σ (.cond e₀ e₁ e₂) v σ₂
  | R_False {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      Run C lt P ρ cb σ e₀ (.atom S.ff) σ₁ → Run C lt P ρ cb σ₁ e₂ v σ₂ →
      Run C lt P ρ cb σ (.cond e₀ e₁ e₂) v σ₂
  | R_Call {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {f : Name} {ts : List (Ty S)}
      {es : List (Expr S)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
      {out : List (Nat × Loc)} {ns : List (Nat × Bool)} {v : Value S} :
      Decl.func none τ f ps B ∈ P → ts = ps.map Param.ty →
      RArgs C lt P ρ cb σ ps es (C.order es) out ns σ₁ →
      RBody C lt P (frameOf ps es.length out) σ.length σ₁ B v σ₂ →
      Run C lt P ρ cb σ (.call f ts es) v (C.ret σ.length σ₁.length ns σ₂)
  | R_Use {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {f : Name} {ts : List (Ty S)}
      {es : List (Expr S)} {h : Header S} {τ₀ : Ty S} {ps₀ : List (Param S)} {B₀ : Body S}
      {σs : List (Ty S)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
      {out : List (Nat × Loc)} {ns : List (Nat × Bool)} {v : Value S} :
      Decl.func (some h) τ₀ f ps₀ B₀ ∈ P →
      (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f ps B) →
      ts = ps.map Param.ty →
      RArgs C lt P ρ cb σ ps es (C.order es) out ns σ₁ →
      RBody C lt P (frameOf ps es.length out) σ.length σ₁ B v σ₂ →
      Run C lt P ρ cb σ (.call f ts es) v (C.ret σ.length σ₁.length ns σ₂)
  | R_ObjCall {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ σ₃ : Store S} {O : Name} {e : Expr S}
      {es : List (Expr S)} {l : Loc} {nt : List (Nat × Bool)} {ws : List (Value S)}
      {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
      {out : List (Nat × Loc)} {ns : List (Nat × Bool)} {v : Value S} :
      RArg C lt P ρ cb σ .cref e l nt σ₁ → read σ₁ l = some (.tuple ws) →
      Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ P →
      RArgs C lt P ρ cb σ₁ ps es (C.order es) out ns σ₂ →
      RBody C lt P (frameOf ps es.length out ++ fieldFrame fs l) σ.length σ₂ B v σ₃ →
      Run C lt P ρ cb σ (.ocall (.str O) e es) v (C.ret σ.length σ₂.length (nt ++ ns) σ₃)
  | R_ObjUse {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ σ₃ : Store S} {O : Name} {σs : List (Ty S)}
      {e : Expr S} {es : List (Expr S)} {l : Loc} {nt : List (Nat × Bool)} {ws : List (Value S)}
      {h : Header S} {fs₀ : List (Ty S × Name)} {c₀ : Option (CallOp S)}
      {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
      {out : List (Nat × Loc)} {ns : List (Nat × Bool)} {v : Value S} :
      RArg C lt P ρ cb σ .cref e l nt σ₁ → read σ₁ l = some (.tuple ws) →
      Decl.struct (some h) O fs₀ c₀ ∈ P →
      (Decl.struct (some h) O fs₀ c₀).inst σs = some (.struct none O fs (some ⟨τ, ps, B⟩)) →
      RArgs C lt P ρ cb σ₁ ps es (C.order es) out ns σ₂ →
      RBody C lt P (frameOf ps es.length out ++ fieldFrame fs l) σ.length σ₂ B v σ₃ →
      Run C lt P ρ cb σ (.ocall (.app O σs) e es) v (C.ret σ.length σ₂.length (nt ++ ns) σ₃)
  | R_Agg {ρ : Frame} {cb : Nat} {σ σ₁ : Store S} {τ : Ty S} {es : List (Expr S)}
      {vs : List (Value S)} :
      RList C lt P ρ cb σ es vs σ₁ → Run C lt P ρ cb σ (.agg τ es) (.tuple vs) σ₁
  | R_Mem {ρ : Frame} {cb : Nat} {σ σ₁ : Store S} {τ : Ty S} {e : Expr S} {y : Name}
      {vs : List (Value S)} {O : Name} {h : Option (Header S)} {fs : List (Ty S × Name)}
      {c : Option (CallOp S)} {k : Nat} {v : Value S} :
      Run C lt P ρ cb σ e (.tuple vs) σ₁ → τ.head = some O → Decl.struct h O fs c ∈ P →
      fieldIdx fs y = some k → vs[k]? = some v → Run C lt P ρ cb σ (.mem τ e y) v σ₁
  | R_Cast {ρ : Frame} {cb : Nat} {σ σ₁ : Store S} {τ : Ty S} {e : Expr S} {v w : Value S} :
      Run C lt P ρ cb σ e v σ₁ → w = v.conv τ →
      Run C lt P ρ cb σ (.cast τ e) w σ₁

/-- The elements of an aggregate, in order. -/
inductive RList (C : Choice S) (lt : S.V → S.V → Bool) (P : List (Decl S)) :
    Frame → Nat → Store S → List (Expr S) → List (Value S) → Store S → Prop
  | nil {ρ : Frame} {cb : Nat} {σ : Store S} : RList C lt P ρ cb σ [] [] σ
  | cons {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {e : Expr S} {es : List (Expr S)}
      {v : Value S} {vs : List (Value S)} :
      Run C lt P ρ cb σ e v σ₁ → RList C lt P ρ cb σ₁ es vs σ₂ →
      RList C lt P ρ cb σ (e :: es) (v :: vs) σ₂

/-- An argument initialises a parameter of mode `m`: its location, and the
objects obtained for it. -/
inductive RArg (C : Choice S) (lt : S.V → S.V → Bool) (P : List (Decl S)) :
    Frame → Nat → Store S → Mode → Expr S → Loc → List (Nat × Bool) → Store S → Prop
  | bind {ρ : Frame} {cb : Nat} {σ : Store S} {y : Name} {l : Loc} {v : Value S} :
      ρ.lookup y = some l → read σ l = some v → RArg C lt P ρ cb σ .cref (.var y) l [] σ
  | copy {ρ : Frame} {cb : Nat} {σ σ₁ : Store S} {m : Mode} {e : Expr S} {v : Value S} :
      (m = .cref → ∀ y, e ≠ .var y) → Run C lt P ρ cb σ e v σ₁ →
      RArg C lt P ρ cb σ m e (σ₁.length, []) [(σ₁.length, decide (m = .cref))] (σ₁ ++ [some v])

/-- The arguments `js`, in that order. -/
inductive RArgs (C : Choice S) (lt : S.V → S.V → Bool) (P : List (Decl S)) :
    Frame → Nat → Store S → List (Param S) → List (Expr S) → List Nat → List (Nat × Loc) →
      List (Nat × Bool) → Store S → Prop
  | nil {ρ : Frame} {cb : Nat} {σ : Store S} {ps : List (Param S)} {es : List (Expr S)} :
      RArgs C lt P ρ cb σ ps es [] [] [] σ
  | cons {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {ps : List (Param S)} {es : List (Expr S)}
      {j : Nat} {js : List Nat} {e : Expr S} {l : Loc} {n₁ : List (Nat × Bool)}
      {out : List (Nat × Loc)} {ns : List (Nat × Bool)} :
      es[j]? = some e → RArg C lt P ρ cb σ (modeAt ps j) e l n₁ σ₁ →
      RArgs C lt P ρ cb σ₁ ps es js out ns σ₂ →
      RArgs C lt P ρ cb σ ps es (j :: js) ((j, l) :: out) (n₁ ++ ns) σ₂

/-- A step: the full-expressions, then the write. -/
inductive RStep (C : Choice S) (lt : S.V → S.V → Bool) (P : List (Decl S)) :
    Frame → Nat → Store S → Step S → Store S → Prop
  | assign {ρ : Frame} {cb : Nat} {σ σ₁ : Store S} {x : Name} {e : Expr S} {v : Value S} {a : Nat} :
      Run C lt P ρ cb σ e v σ₁ → ρ.lookup x = some (a, []) → cb ≤ a →
      RStep C lt P ρ cb σ (.assign x e) ((σ₁.take σ.length).set a (some v))
  | iteT {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {e₀ e₁ e₂ : Expr S} {x y : Name}
      {v : Value S} {a : Nat} :
      Run C lt P ρ cb σ e₀ (.atom S.tt) σ₁ → Run C lt P ρ cb (σ₁.take σ.length) e₁ v σ₂ →
      ρ.lookup x = some (a, []) → cb ≤ a →
      RStep C lt P ρ cb σ (.ite e₀ x e₁ y e₂) ((σ₂.take σ.length).set a (some v))
  | iteF {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {e₀ e₁ e₂ : Expr S} {x y : Name}
      {v : Value S} {a : Nat} :
      Run C lt P ρ cb σ e₀ (.atom S.ff) σ₁ → Run C lt P ρ cb (σ₁.take σ.length) e₂ v σ₂ →
      ρ.lookup y = some (a, []) → cb ≤ a →
      RStep C lt P ρ cb σ (.ite e₀ x e₁ y e₂) ((σ₂.take σ.length).set a (some v))

/-- The loop from its test on, with the counter's object at `ai`. -/
inductive RLoop (C : Choice S) (lt : S.V → S.V → Bool) (P : List (Decl S)) :
    Frame → Nat → Nat → Name → Step S → Store S → Store S → Prop
  | stop {ρ : Frame} {cb ai : Nat} {n : Name} {s : Step S} {σ : Store S} {ln : Loc} {c k : S.V} :
      ρ.lookup n = some ln → read σ ln = some (.atom c) → read σ (ai, []) = some (.atom k) →
      lt k c = false → RLoop C lt P ρ cb ai n s σ σ
  | next {ρ : Frame} {cb ai : Nat} {n : Name} {s : Step S} {σ σ₁ σ₂ : Store S} {ln : Loc}
      {c k : S.V} :
      ρ.lookup n = some ln → read σ ln = some (.atom c) → read σ (ai, []) = some (.atom k) →
      lt k c = true → RStep C lt P ρ cb σ s σ₁ →
      RLoop C lt P ρ cb ai n s (σ₁.set ai (some (.atom (S.inc k)))) σ₂ →
      RLoop C lt P ρ cb ai n s σ σ₂

/-- `ρ, σ ⊢ B ⇓ v, σ'`. -/
inductive RBody (C : Choice S) (lt : S.V → S.V → Bool) (P : List (Decl S)) :
    Frame → Nat → Store S → Body S → Value S → Store S → Prop
  | R_Decl {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {τ : Ty S} {x : Name} {e : Expr S}
      {B : Body S} {v w : Value S} :
      Run C lt P ρ cb σ e v σ₁ →
      RBody C lt P ((x, (σ.length, [])) :: ρ) cb (σ₁.take σ.length ++ [some v]) B w σ₂ →
      RBody C lt P ρ cb σ (.decl τ x e B) w σ₂
  | R_Return {ρ : Frame} {cb : Nat} {σ σ₁ : Store S} {e : Expr S} {v : Value S} :
      Run C lt P ρ cb σ e v σ₁ → RBody C lt P ρ cb σ (.ret e) v (σ₁.take σ.length)
  | R_BranchTrue {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      Run C lt P ρ cb σ e₀ (.atom S.tt) σ₁ → Run C lt P ρ cb (σ₁.take σ.length) e₁ v σ₂ →
      RBody C lt P ρ cb σ (.ite e₀ e₁ e₂) v (σ₂.take σ.length)
  | R_BranchFalse {ρ : Frame} {cb : Nat} {σ σ₁ σ₂ : Store S} {e₀ e₁ e₂ : Expr S} {v : Value S} :
      Run C lt P ρ cb σ e₀ (.atom S.ff) σ₁ → Run C lt P ρ cb (σ₁.take σ.length) e₂ v σ₂ →
      RBody C lt P ρ cb σ (.ite e₀ e₁ e₂) v (σ₂.take σ.length)
  | R_Loop {ρ : Frame} {cb : Nat} {σ σ₁ : Store S} {i n x : Name} {s : Step S} {lx : Loc}
      {v : Value S} :
      Step.Into x s →
      RLoop C lt P ((i, (σ.length, [])) :: ρ) cb σ.length n s (σ ++ [some (.atom S.zero)]) σ₁ →
      ρ.lookup x = some lx → read σ₁ lx = some v →
      RBody C lt P ρ cb σ (.loop i n s x) v (σ₁.take σ.length)
end

/-! ## The store -/

section Store

theorem cell_append {σ τ : Store S} {a : Nat} (h : a < σ.length) : cell (σ ++ τ) a = cell σ a := by
  simp [cell, List.getElem?_append_left h]

theorem read_append {σ τ : Store S} {l : Loc} (h : l.1 < σ.length) : read (σ ++ τ) l = read σ l := by
  simp [read, cell_append h]

theorem read_prefix {σ σ' : Store S} (hp : σ <+: σ') {l : Loc} (h : l.1 < σ.length) :
    read σ' l = read σ l := by
  obtain ⟨t, rfl⟩ := hp; exact read_append h

theorem cell_take {σ : Store S} {a L : Nat} (h : a < L) : cell (σ.take L) a = cell σ a := by
  simp [cell, h]

theorem read_take {σ : Store S} {l : Loc} {L : Nat} (h : l.1 < L) : read (σ.take L) l = read σ l := by
  simp [read, cell_take h]

theorem cell_set_ne {σ : Store S} {a b : Nat} {c : Option (Value S)} (h : a ≠ b) :
    cell (σ.set b c) a = cell σ a := by
  simp [cell, Ne.symm h]

theorem read_set_ne {σ : Store S} {l : Loc} {b : Nat} {c : Option (Value S)} (h : l.1 ≠ b) :
    read (σ.set b c) l = read σ l := by
  simp [read, cell_set_ne h]

theorem read_set_eq {σ : Store S} {a : Nat} {v : Value S} (h : a < σ.length) :
    read (σ.set a (some v)) (a, []) = some v := by
  simp [read, cell, h, vpath]

theorem read_new {σ : Store S} {v : Value S} : read (σ ++ [some v]) (σ.length, []) = some v := by
  simp [read, cell, vpath]

theorem vpath_snoc (v : Value S) (k : Nat) :
    ∀ p : List Nat, vpath v (p ++ [k]) = (vpath v p).bind (comp · k) := by
  intro p
  induction p generalizing v with
  | nil => simp [vpath]
  | cons j p ih =>
    simp only [List.cons_append, vpath]
    cases comp v j with
    | none => rfl
    | some w => simp [ih w]

theorem read_snoc (σ : Store S) (a : Nat) (p : List Nat) (k : Nat) :
    read σ (a, p ++ [k]) = (read σ (a, p)).bind (comp · k) := by
  simp only [read]
  cases cell σ a with
  | none => rfl
  | some w => simp [vpath_snoc]

theorem prefix_of {σ r : Store S}
    (h : ∀ a, a < σ.length → r[a]? = σ[a]?) : σ <+: r := by
  rw [List.prefix_iff_eq_take]
  apply List.ext_getElem?
  intro a
  rw [List.getElem?_take]
  by_cases ha : a < σ.length
  · simp [ha, h a ha]
  · simp [ha]

theorem take_of_prefix {σ σ' : Store S} (h : σ <+: σ') : σ'.take σ.length = σ :=
  (List.prefix_iff_eq_take.1 h).symm

theorem release_get (σ : Store S) (as : List Nat) (a : Nat) :
    (release σ as)[a]? = if a ∈ as then σ[a]?.map (fun _ => none) else σ[a]? := by
  simp only [release, List.getElem?_mapIdx]
  by_cases h : a ∈ as <;> simp [h]

theorem length_release (σ : Store S) (as : List Nat) : (release σ as).length = σ.length := by
  simp [release]

theorem prefix_trim {σ r : Store S} (h : σ <+: r) : σ <+: trim σ.length r := by
  unfold trim
  split
  · rw [take_of_prefix h]; exact List.prefix_refl _
  · exact h

theorem ret_prefix (C : Choice S) {σ σ₁ σ₂ : Store S} {ns : List (Nat × Bool)} (h1 : σ <+: σ₁)
    (h3 : ∀ a, a < σ.length → σ₂[a]? = σ₁[a]?)
    (h4 : ∀ n ∈ ns, σ.length ≤ n.1) : σ <+: C.ret σ.length σ₁.length ns σ₂ := by
  apply prefix_trim
  have := h1.length_le
  apply prefix_of
  intro a ha
  · rw [release_get]
    have hn : a ∉ (ns.filter C.released).map Prod.fst := by
      intro hm
      obtain ⟨n, hn, rfl⟩ := List.mem_map.1 hm
      have := h4 n (List.mem_filter.1 hn).1
      omega
    simp only [hn, ↓reduceIte, List.getElem?_take, show a < σ₁.length by omega, h3 a ha]
    rw [← take_of_prefix h1, List.getElem?_take]; simp [ha]

end Store

/-! ## An expression leaves the objects it found as they were -/

section Prefix
variable {C : Choice S} {lt : S.V → S.V → Bool} {P : List (Decl S)}

mutual
theorem run_prefix {ρ : Frame} {cb : Nat} {σ σ' : Store S} {e : Expr S} {v : Value S}
    (h : Run C lt P ρ cb σ e v σ') : σ <+: σ' :=
  match h with
  | .R_Var _ _ => List.prefix_refl _
  | .R_Const => List.prefix_refl _
  | .R_Cid => List.prefix_refl _
  | .R_Un h _ => run_prefix h
  | .R_Op h₁ h₂ _ => (run_prefix h₁).trans (run_prefix h₂)
  | .R_POp h₁ h₂ _ => (run_prefix h₁).trans (run_prefix h₂)
  | .R_True h₁ h₂ => (run_prefix h₁).trans (run_prefix h₂)
  | .R_False h₁ h₂ => (run_prefix h₁).trans (run_prefix h₂)
  | .R_Call _ _ ha hb => by
    obtain ⟨p1, n1⟩ := rargs_prefix ha
    obtain ⟨_, b2⟩ := rbody_keep hb
    exact ret_prefix C p1 (fun a h => b2 a h (by have := p1.length_le; omega))
      (fun n hn => (n1 n hn).1)
  | .R_Use _ _ _ ha hb => by
    obtain ⟨p1, n1⟩ := rargs_prefix ha
    obtain ⟨_, b2⟩ := rbody_keep hb
    exact ret_prefix C p1 (fun a h => b2 a h (by have := p1.length_le; omega))
      (fun n hn => (n1 n hn).1)
  | .R_ObjCall ht _ _ ha hb => by
    obtain ⟨p0, n0⟩ := rarg_prefix ht
    obtain ⟨p1, n1⟩ := rargs_prefix ha
    obtain ⟨_, b2⟩ := rbody_keep hb
    have p01 := p0.trans p1
    refine ret_prefix C p01 (fun a h => b2 a h (by have := p01.length_le; omega)) ?_
    intro n hn
    rcases List.mem_append.1 hn with hn | hn
    · exact (n0 n hn).1
    · have := (n1 n hn).1; have := p0.length_le; omega
  | .R_ObjUse ht _ _ _ ha hb => by
    obtain ⟨p0, n0⟩ := rarg_prefix ht
    obtain ⟨p1, n1⟩ := rargs_prefix ha
    obtain ⟨_, b2⟩ := rbody_keep hb
    have p01 := p0.trans p1
    refine ret_prefix C p01 (fun a h => b2 a h (by have := p01.length_le; omega)) ?_
    intro n hn
    rcases List.mem_append.1 hn with hn | hn
    · exact (n0 n hn).1
    · have := (n1 n hn).1; have := p0.length_le; omega
  | .R_Agg h => rlist_prefix h
  | .R_Mem h _ _ _ _ => run_prefix h
  | .R_Cast h _ => run_prefix h

theorem rlist_prefix {ρ : Frame} {cb : Nat} {σ σ' : Store S} {es : List (Expr S)}
    {vs : List (Value S)} (h : RList C lt P ρ cb σ es vs σ') : σ <+: σ' :=
  match h with
  | .nil => List.prefix_refl _
  | .cons h₁ h₂ => (run_prefix h₁).trans (rlist_prefix h₂)

theorem rarg_prefix {ρ : Frame} {cb : Nat} {σ σ' : Store S} {m : Mode} {e : Expr S} {l : Loc}
    {ns : List (Nat × Bool)} (h : RArg C lt P ρ cb σ m e l ns σ') :
    σ <+: σ' ∧ ∀ n ∈ ns, σ.length ≤ n.1 ∧ n.1 < σ'.length :=
  match h with
  | .bind _ _ => ⟨List.prefix_refl _, fun _ h => nomatch h⟩
  | .copy _ hr => by
    have p := run_prefix hr
    refine ⟨p.trans (List.prefix_append _ _), ?_⟩
    intro n hn
    simp only [List.mem_singleton] at hn
    subst hn
    have := p.length_le
    simp; omega

theorem rargs_prefix {ρ : Frame} {cb : Nat} {σ σ' : Store S} {ps : List (Param S)}
    {es : List (Expr S)} {js : List Nat} {out : List (Nat × Loc)} {ns : List (Nat × Bool)}
    (h : RArgs C lt P ρ cb σ ps es js out ns σ') :
    σ <+: σ' ∧ ∀ n ∈ ns, σ.length ≤ n.1 ∧ n.1 < σ'.length :=
  match h with
  | .nil => ⟨List.prefix_refl _, fun _ h => nomatch h⟩
  | .cons _ ha hs => by
    obtain ⟨p1, n1⟩ := rarg_prefix ha
    obtain ⟨p2, n2⟩ := rargs_prefix hs
    refine ⟨p1.trans p2, ?_⟩
    intro n hn
    have l1 := p1.length_le
    have l2 := p2.length_le
    rcases List.mem_append.1 hn with hn | hn
    · have := n1 n hn; omega
    · have := n2 n hn; omega

theorem rstep_keep {ρ : Frame} {cb : Nat} {σ σ' : Store S} {s : Step S}
    (h : RStep C lt P ρ cb σ s σ') : σ'.length = σ.length ∧ ∀ a, a < cb → σ'[a]? = σ[a]? :=
  match h with
  | .assign hr _ hcb => by
    rw [take_of_prefix (run_prefix hr)]
    exact ⟨List.length_set .., fun a ha => List.getElem?_set_ne (by omega)⟩
  | .iteT h₀ h₁ _ hcb => by
    have p1 := run_prefix h₁
    rw [take_of_prefix (run_prefix h₀)] at p1
    rw [take_of_prefix p1]
    exact ⟨List.length_set .., fun a ha => List.getElem?_set_ne (by omega)⟩
  | .iteF h₀ h₁ _ hcb => by
    have p1 := run_prefix h₁
    rw [take_of_prefix (run_prefix h₀)] at p1
    rw [take_of_prefix p1]
    exact ⟨List.length_set .., fun a ha => List.getElem?_set_ne (by omega)⟩

theorem rloop_keep {ρ : Frame} {cb ai : Nat} {n : Name} {s : Step S} {σ σ' : Store S}
    (h : RLoop C lt P ρ cb ai n s σ σ') :
    σ'.length = σ.length ∧ ∀ a, a < cb → a ≠ ai → σ'[a]? = σ[a]? :=
  match h with
  | .stop _ _ _ _ => ⟨rfl, fun _ _ _ => rfl⟩
  | .next _ _ _ _ hs hl => by
    obtain ⟨s1, s2⟩ := rstep_keep hs
    obtain ⟨l1, l2⟩ := rloop_keep hl
    refine ⟨by rw [l1, List.length_set, s1], fun a ha hai => ?_⟩
    rw [l2 a ha hai, List.getElem?_set_ne (Ne.symm hai), s2 a ha]

theorem rbody_keep {ρ : Frame} {cb : Nat} {σ σ' : Store S} {B : Body S} {v : Value S}
    (h : RBody C lt P ρ cb σ B v σ') :
    σ.length ≤ σ'.length ∧ ∀ a, a < cb → a < σ.length → σ'[a]? = σ[a]? :=
  match h with
  | @RBody.R_Decl _ _ _ _ _ _ σ σ₁ _ _ _ _ _ v _ hr hb => by
    have p := run_prefix hr
    obtain ⟨b1, b2⟩ := rbody_keep hb
    have hl := p.length_le
    have e1 : (List.take σ.length σ₁ ++ [some v]).length = σ.length + 1 := by simp; omega
    rw [e1] at b1
    refine ⟨by omega, fun a ha ha' => ?_⟩
    rw [b2 a ha (by omega), List.getElem?_append_left (by simp; have := p.length_le; omega),
      take_of_prefix p]
  | .R_Return hr => by
    rw [take_of_prefix (run_prefix hr)]; exact ⟨Nat.le_refl _, fun _ _ _ => rfl⟩
  | .R_BranchTrue h₀ h₁ => by
    have p1 := run_prefix h₁
    rw [take_of_prefix (run_prefix h₀)] at p1
    rw [take_of_prefix p1]; exact ⟨Nat.le_refl _, fun _ _ _ => rfl⟩
  | .R_BranchFalse h₀ h₁ => by
    have p1 := run_prefix h₁
    rw [take_of_prefix (run_prefix h₀)] at p1
    rw [take_of_prefix p1]; exact ⟨Nat.le_refl _, fun _ _ _ => rfl⟩
  | .R_Loop _ hl _ _ => by
    obtain ⟨l1, l2⟩ := rloop_keep hl
    refine ⟨by simp [l1], fun a ha ha' => ?_⟩
    simp only [List.getElem?_take, ha', ↓reduceIte]; rw [l2 a ha (by omega), List.getElem?_append_left ha']
end

end Prefix

/-! ## At the earliest choices, the store is left as it was found -/

section Early
variable {C : Choice S} {lt : S.V → S.V → Bool} {P : List (Decl S)}

theorem ret_early (C : Choice S) {σ σ₁ σ₂ t : Store S} {ns : List (Nat × Bool)}
    (hall : ∀ n ∈ ns, C.released n = true) (h1 : σ₁ = σ ++ t)
    (hns : ns.map Prod.fst = List.range' σ.length t.length) (h2 : σ₁.length ≤ σ₂.length)
    (h3 : ∀ a, a < σ.length → σ₂[a]? = σ₁[a]?) : C.ret σ.length σ₁.length ns σ₂ = σ := by
  have hf : ns.filter C.released = ns := List.filter_eq_self.2 hall
  have hl₁ : σ₁.length = σ.length + t.length := by simp [h1]
  have key : ∀ a, (release (σ₂.take σ₁.length) ((ns.filter C.released).map Prod.fst))[a]? =
      if a < σ.length then σ[a]? else if a < σ₁.length then some none else none := by
    intro a
    rw [release_get, hf, hns, List.getElem?_take]
    by_cases ha : a < σ.length
    · have : a ∉ List.range' σ.length t.length := by simp [List.mem_range'_1]; omega
      simp only [this, ↓reduceIte, show a < σ₁.length by omega, ha, h3 a ha]
      rw [h1]; exact List.getElem?_append_left ha
    · by_cases hb : a < σ₁.length
      · have : a ∈ List.range' σ.length t.length := by simp [List.mem_range'_1]; omega
        simp only [this, ↓reduceIte, hb, ha, List.getElem?_eq_getElem (show a < σ₂.length by omega),
          Option.map_some]
      · simp [ha, hb]
  unfold Choice.ret trim
  have hall' : ((release (σ₂.take σ₁.length) ((ns.filter C.released).map Prod.fst)).drop
      σ.length).all Option.isNone = true := by
    rw [List.all_eq_true]
    intro c hc
    obtain ⟨i, hi, rfl⟩ := List.getElem_of_mem hc
    have := key (σ.length + i)
    rw [List.getElem_drop]
    have hlt : σ.length + i < (release (σ₂.take σ₁.length) ((ns.filter C.released).map Prod.fst)).length := by
      rw [List.length_drop] at hi; omega
    rw [List.getElem?_eq_getElem hlt] at this
    simp only [show ¬ σ.length + i < σ.length by omega, ↓reduceIte] at this
    split at this
    · simp at this; simp [this]
    · simp at this
  simp only [hall', ↓reduceIte]
  apply List.ext_getElem?
  intro a
  rw [List.getElem?_take]
  by_cases ha : a < σ.length
  · simp only [ha, ↓reduceIte, key]
  · simp [ha]

mutual
theorem run_early (hp : C.parLate = false) (ht : C.tmpLate = false) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {e : Expr S} {v : Value S} (h : Run C lt P ρ cb σ e v σ') : σ' = σ :=
  match h with
  | .R_Var _ _ => rfl
  | .R_Const => rfl
  | .R_Cid => rfl
  | .R_Un h _ => run_early hp ht h
  | .R_Op h₁ h₂ _ => (run_early hp ht h₂).trans (run_early hp ht h₁)
  | .R_POp h₁ h₂ _ => (run_early hp ht h₂).trans (run_early hp ht h₁)
  | .R_True h₁ h₂ => (run_early hp ht h₂).trans (run_early hp ht h₁)
  | .R_False h₁ h₂ => (run_early hp ht h₂).trans (run_early hp ht h₁)
  | .R_Call _ _ ha hb => by
    obtain ⟨t, e1, e2⟩ := rargs_early hp ht ha
    obtain ⟨b1, b2⟩ := rbody_keep hb
    exact ret_early C (fun n _ => by unfold Choice.released; split <;> simp [hp, ht]) e1 e2 b1
      (fun a h => b2 a h (by rw [e1]; simp; omega))
  | .R_Use _ _ _ ha hb => by
    obtain ⟨t, e1, e2⟩ := rargs_early hp ht ha
    obtain ⟨b1, b2⟩ := rbody_keep hb
    exact ret_early C (fun n _ => by unfold Choice.released; split <;> simp [hp, ht]) e1 e2 b1
      (fun a h => b2 a h (by rw [e1]; simp; omega))
  | .R_ObjCall h0 _ _ ha hb => by
    obtain ⟨t0, e0, f0⟩ := rarg_early hp ht h0
    obtain ⟨t, e1, e2⟩ := rargs_early hp ht ha
    obtain ⟨b1, b2⟩ := rbody_keep hb
    subst e0
    refine ret_early C (t := t0 ++ t) (fun n _ => by unfold Choice.released; split <;> simp [hp, ht])
      (by rw [e1, List.append_assoc]) ?_ b1 (fun a h => b2 a h (by rw [e1]; simp; omega))
    rw [List.map_append, f0, e2, List.length_append, List.length_append, List.range'_append_1]
  | .R_ObjUse h0 _ _ _ ha hb => by
    obtain ⟨t0, e0, f0⟩ := rarg_early hp ht h0
    obtain ⟨t, e1, e2⟩ := rargs_early hp ht ha
    obtain ⟨b1, b2⟩ := rbody_keep hb
    subst e0
    refine ret_early C (t := t0 ++ t) (fun n _ => by unfold Choice.released; split <;> simp [hp, ht])
      (by rw [e1, List.append_assoc]) ?_ b1 (fun a h => b2 a h (by rw [e1]; simp; omega))
    rw [List.map_append, f0, e2, List.length_append, List.length_append, List.range'_append_1]
  | .R_Agg h => rlist_early hp ht h
  | .R_Mem h _ _ _ _ => run_early hp ht h
  | .R_Cast h _ => run_early hp ht h

theorem rlist_early (hp : C.parLate = false) (ht : C.tmpLate = false) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {es : List (Expr S)} {vs : List (Value S)}
    (h : RList C lt P ρ cb σ es vs σ') : σ' = σ :=
  match h with
  | .nil => rfl
  | .cons h₁ h₂ => (rlist_early hp ht h₂).trans (run_early hp ht h₁)

theorem rarg_early (hp : C.parLate = false) (ht : C.tmpLate = false) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {m : Mode} {e : Expr S} {l : Loc} {ns : List (Nat × Bool)}
    (h : RArg C lt P ρ cb σ m e l ns σ') :
    ∃ t, σ' = σ ++ t ∧ ns.map Prod.fst = List.range' σ.length t.length :=
  match h with
  | .bind _ _ => ⟨[], by simp, rfl⟩
  | .copy _ hr => by
    have e := run_early hp ht hr
    subst e
    exact ⟨[some _], rfl, by simp⟩

theorem rargs_early (hp : C.parLate = false) (ht : C.tmpLate = false) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {ps : List (Param S)} {es : List (Expr S)} {js : List Nat}
    {out : List (Nat × Loc)} {ns : List (Nat × Bool)}
    (h : RArgs C lt P ρ cb σ ps es js out ns σ') :
    ∃ t, σ' = σ ++ t ∧ ns.map Prod.fst = List.range' σ.length t.length :=
  match h with
  | .nil => ⟨[], by simp, rfl⟩
  | .cons _ ha hs => by
    obtain ⟨t1, e1, f1⟩ := rarg_early hp ht ha
    obtain ⟨t2, e2, f2⟩ := rargs_early hp ht hs
    subst e1
    refine ⟨t1 ++ t2, by rw [e2, List.append_assoc], ?_⟩
    rw [List.map_append, f1, f2, List.length_append, List.length_append, List.range'_append_1]
end

end Early

namespace Machine

/-- **A run leaves the store as it found it**, at the earliest choices of
lifetime: the precise form of "no effect but its result". -/
theorem run_store {C : Choice S} {lt : S.V → S.V → Bool} {P : List (Decl S)}
    (hp : C.parLate = false) (ht : C.tmpLate = false) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {e : Expr S} {v : Value S} (h : Run C lt P ρ cb σ e v σ') : σ' = σ :=
  run_early hp ht h

end Machine

/-! ## Frames that hold an environment -/

section Frames

/-- The frame `ρ` holds the values `η` in the store `σ`: a variable has a
value exactly when the object it names holds it. -/
def Holds (ρ : Frame) (σ : Store S) (η : Env S) : Prop :=
  ∀ z, η.lookup z = (ρ.lookup z).bind (read σ)

/-- The objects the frame names are below `L`. -/
def Live (ρ : Frame) (L : Nat) : Prop := ∀ z l, ρ.lookup z = some l → l.1 < L

/-- An object of the call (at or above `cb`) named as a whole is named by
one variable only: no reference is written through. -/
def Sep (ρ : Frame) (cb : Nat) : Prop :=
  ∀ z z' a l', ρ.lookup z = some (a, []) → cb ≤ a → ρ.lookup z' = some l' → l'.1 = a → z = z'

/-- An object of the call named as a whole holds a value. -/
def Alive (ρ : Frame) (cb : Nat) (σ : Store S) : Prop :=
  ∀ z a, ρ.lookup z = some (a, []) → cb ≤ a → ∃ v, read σ (a, []) = some v

theorem lookup_eq {β : Type} (x : Name) (w : β) (ρ : List (Name × β)) :
    ((x, w) :: ρ).lookup x = some w := by simp [List.lookup]

theorem lookup_ne {β : Type} {z x : Name} (w : β) (ρ : List (Name × β)) (h : z ≠ x) :
    ((x, w) :: ρ).lookup z = ρ.lookup z := by
  have e : (z == x) = false := by simpa using h
  simp [List.lookup, e]

theorem lookup_mem' {β : Type} : ∀ {l : List (Nat × β)} {a : Nat} {b : β}, l.lookup a = some b → (a, b) ∈ l
  | [], _, _, h => nomatch h
  | (k, v) :: l, a, b, h => by
    by_cases e : a = k
    · subst e; simp [List.lookup] at h; subst h; exact List.mem_cons_self ..
    · have e' : (a == k) = false := by simpa using e
      simp only [List.lookup, e'] at h
      exact List.mem_cons_of_mem _ (lookup_mem' h)

theorem lookup_some_of_mem {β : Type} : ∀ {l : List (Nat × β)} {a : Nat} {b : β}, (a, b) ∈ l →
    ∃ b', l.lookup a = some b'
  | [], _, _, h => nomatch h
  | (k, v) :: l, a, b, h => by
    by_cases e : a = k
    · subst e; exact ⟨v, by simp [List.lookup]⟩
    · have e' : (a == k) = false := by simpa using e
      simp only [List.lookup, e']
      rcases List.mem_cons.1 h with h | h
      · exact absurd (Prod.mk.inj h).1 e
      · exact lookup_some_of_mem h

theorem holds_prefix {ρ : Frame} {σ σ' : Store S} {η : Env S} (h : Holds ρ σ η)
    (hl : Live ρ σ.length) (hp : σ <+: σ') : Holds ρ σ' η := by
  intro z
  rw [h z]
  cases e : ρ.lookup z with
  | none => rfl
  | some l => exact (read_prefix hp (hl z l e)).symm

theorem holds_take {ρ : Frame} {σ : Store S} {η : Env S} {L : Nat} (h : Holds ρ σ η)
    (hl : Live ρ L) : Holds ρ (σ.take L) η := by
  intro z
  rw [h z]
  cases e : ρ.lookup z with
  | none => rfl
  | some l => exact (read_take (hl z l e)).symm

theorem alive_prefix {ρ : Frame} {cb : Nat} {σ σ' : Store S} (h : Alive ρ cb σ)
    (hl : Live ρ σ.length) (hp : σ <+: σ') : Alive ρ cb σ' := by
  intro z a hz ha
  obtain ⟨v, hv⟩ := h z a hz ha
  exact ⟨v, by rw [read_prefix hp (hl z _ hz)]; exact hv⟩

theorem alive_take {ρ : Frame} {cb : Nat} {σ : Store S} {L : Nat} (h : Alive ρ cb σ)
    (hl : Live ρ L) : Alive ρ cb (σ.take L) := by
  intro z a hz ha
  obtain ⟨v, hv⟩ := h z a hz ha
  exact ⟨v, by rw [read_take (hl z _ hz)]; exact hv⟩

theorem live_mono {ρ : Frame} {L L' : Nat} (h : Live ρ L) (hl : L ≤ L') : Live ρ L' :=
  fun z l hz => Nat.lt_of_lt_of_le (h z l hz) hl

theorem holds_push {ρ : Frame} {σ : Store S} {η : Env S} (x : Name) (v : Value S)
    (h : Holds ρ σ η) (hl : Live ρ σ.length) :
    Holds ((x, (σ.length, [])) :: ρ) (σ ++ [some v]) ((x, v) :: η) := by
  intro z
  by_cases e : z = x
  · subst e; rw [lookup_eq, lookup_eq]; exact read_new.symm
  · rw [lookup_ne _ _ e, lookup_ne _ _ e, h z]
    cases e' : ρ.lookup z with
    | none => rfl
    | some l => exact (read_append (hl z l e')).symm

theorem live_push {ρ : Frame} {L : Nat} (x : Name) (h : Live ρ L) :
    Live ((x, (L, [])) :: ρ) (L + 1) := by
  intro z l hz
  by_cases e : z = x
  · subst e; rw [lookup_eq] at hz; cases hz; exact Nat.lt_succ_self _
  · rw [lookup_ne _ _ e] at hz; exact Nat.lt_succ_of_lt (h z l hz)

theorem sep_push {ρ : Frame} {cb L : Nat} (x : Name) (h : Sep ρ cb) (hl : Live ρ L) :
    Sep ((x, (L, [])) :: ρ) cb := by
  intro z z' a l' hz ha hz' hla
  by_cases e : z = x
  · subst e; rw [lookup_eq] at hz; cases hz
    by_cases e' : z' = z
    · exact e'.symm
    · rw [lookup_ne _ _ e'] at hz'; have := hl z' l' hz'; omega
  · rw [lookup_ne _ _ e] at hz
    have := hl z _ hz
    by_cases e' : z' = x
    · subst e'; rw [lookup_eq] at hz'; cases hz'; simp at hla; omega
    · rw [lookup_ne _ _ e'] at hz'; exact h z z' a l' hz ha hz' hla

theorem alive_push {ρ : Frame} {cb : Nat} {σ : Store S} (x : Name) (v : Value S)
    (h : Alive ρ cb σ) (hl : Live ρ σ.length) :
    Alive ((x, (σ.length, [])) :: ρ) cb (σ ++ [some v]) := by
  intro z a hz ha
  by_cases e : z = x
  · subst e; rw [lookup_eq] at hz; cases hz; exact ⟨v, read_new⟩
  · rw [lookup_ne _ _ e] at hz
    obtain ⟨w, hw⟩ := h z a hz ha
    exact ⟨w, by rw [read_append (hl z _ hz)]; exact hw⟩

/-- Zips with the same names hold, the values read at the locations. -/
theorem zip_holds {σ : Store S} : ∀ (ks : List Name) (vs : List (Value S)) (ls : List Loc),
    vs.length = ls.length → (∀ j (hj : j < ls.length), ∃ hv : j < vs.length, read σ ls[j] = some vs[j]) →
    ∀ (R : Env S) (R' : Frame), Holds R' σ R → Holds (ks.zip ls ++ R') σ (ks.zip vs ++ R)
  | [], _, _, _, _, R, R', hR => by simpa using hR
  | _ :: _, [], [], _, _, R, R', hR => by simpa using hR
  | _ :: _, [], _ :: _, hl, _, _, _, _ => by simp at hl
  | _ :: _, _ :: _, [], hl, _, _, _, _ => by simp at hl
  | k :: ks, v :: vs, l :: ls, hl, hr, R, R', hR => by
    intro z
    simp only [List.zip_cons_cons, List.cons_append]
    by_cases e : z = k
    · subst e; rw [lookup_eq, lookup_eq]
      obtain ⟨_, h0⟩ := hr 0 (by simp)
      simpa using h0.symm
    · rw [lookup_ne _ _ e, lookup_ne _ _ e]
      exact zip_holds ks vs ls (by simpa using hl)
        (fun j hj => by
          obtain ⟨hv, h⟩ := hr (j + 1) (by simp; omega)
          exact ⟨by simp at hv; omega, by simpa using h⟩) R R' hR z

/-- The same with nothing after, and values possibly fewer than names. -/
theorem zip_holds' {σ : Store S} : ∀ (ks : List Name) (vs : List (Value S)) (ls : List Loc),
    ks.length ≤ ls.length → (∀ j (hj : j < ls.length), read σ ls[j] = vs[j]?) →
    Holds (ks.zip ls) σ (ks.zip vs)
  | [], _, _, _, _ => fun _ => rfl
  | _ :: _, _, [], hl, _ => by simp at hl
  | k :: ks, [], l :: ls, hl, hr => by
    intro z
    simp only [List.zip_cons_cons, List.zip_nil_right]
    by_cases e : z = k
    · subst e; rw [lookup_eq]; have := hr 0 (by simp); simp at this; simp [this]
    · rw [lookup_ne _ _ e]
      have := zip_holds' ks [] ls (by simp at hl; omega)
        (fun j hj => by have := hr (j + 1) (by simp; omega); simpa using this) z
      simpa using this
  | k :: ks, v :: vs, l :: ls, hl, hr => by
    intro z
    simp only [List.zip_cons_cons]
    by_cases e : z = k
    · subst e; rw [lookup_eq, lookup_eq]; have := hr 0 (by simp); simp at this; simp [this]
    · rw [lookup_ne _ _ e, lookup_ne _ _ e]
      exact zip_holds' ks vs ls (by simp at hl; omega)
        (fun j hj => by have := hr (j + 1) (by simp; omega); simpa using this) z

theorem lookup_zip_some {β : Type} : ∀ (ks : List Name) (ls : List β) (z : Name) (l : β),
    (ks.zip ls).lookup z = some l → ∃ j, ∃ (hk : j < ks.length) (hl : j < ls.length),
      ks[j] = z ∧ ls[j] = l ∧ ∀ i (hi : i < j), ks[i]'(by omega) ≠ z
  | [], _, _, _, h => nomatch h
  | _ :: _, [], _, _, h => by simp at h
  | k :: ks, l' :: ls, z, l, h => by
    simp only [List.zip_cons_cons] at h
    by_cases e : z = k
    · subst e; rw [lookup_eq] at h; cases h
      exact ⟨0, by simp, by simp, rfl, rfl, fun i hi => absurd hi (Nat.not_lt_zero _)⟩
    · rw [lookup_ne _ _ e] at h
      obtain ⟨j, hk, hl, h1, h2, h3⟩ := lookup_zip_some ks ls z l h
      refine ⟨j + 1, by simp; omega, by simp; omega, by simpa using h1, by simpa using h2, ?_⟩
      intro i hi
      cases i with
      | zero => simpa using Ne.symm e
      | succ i => simpa using h3 i (by omega)

theorem lookup_append_some {β : Type} {A B : List (Name × β)} {z : Name} {l : β}
    (h : (A ++ B).lookup z = some l) : A.lookup z = some l ∨ (A.lookup z = none ∧ B.lookup z = some l) := by
  induction A with
  | nil => exact Or.inr ⟨rfl, h⟩
  | cons p A ih =>
    obtain ⟨k, w⟩ := p
    by_cases e : z = k
    · subst e; rw [List.cons_append, lookup_eq] at h; rw [lookup_eq]; exact Or.inl h
    · rw [List.cons_append, lookup_ne _ _ e] at h; rw [lookup_ne _ _ e]; exact ih h

end Frames

/-! ## Instances keep the conditions -/

section Inst

theorem readOnly_subst (θ : TSubst S) (ps : List (Param S)) :
    readOnly (ps.map (Param.subst θ)) = readOnly ps := by
  induction ps with
  | nil => rfl
  | cons p ps ih =>
    simp only [readOnly, List.map_cons, List.filter_cons, Param.subst] at ih ⊢
    split <;> simp_all

theorem inst_func {h : Header S} {τ₀ τ : Ty S} {f f' : Name} {ps₀ ps : List (Param S)}
    {B₀ B : Body S} {σs : List (Ty S)}
    (hi : (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f' ps B)) :
    ∃ θ : TSubst S, ps = ps₀.map (Param.subst θ) ∧ B = B₀.subst θ := by
  unfold Decl.inst at hi
  split at hi
  · simp only [Decl.subst, Option.some.injEq, Decl.func.injEq] at hi
    exact ⟨_, hi.2.2.2.1.symm, hi.2.2.2.2.symm⟩
  · cases hi

theorem inst_struct {h : Header S} {O O' : Name} {fs₀ fs : List (Ty S × Name)}
    {c₀ : Option (CallOp S)} {τ : Ty S} {ps : List (Param S)} {B : Body S} {σs : List (Ty S)}
    (hi : (Decl.struct (some h) O fs₀ c₀).inst σs = some (.struct none O' fs (some ⟨τ, ps, B⟩))) :
    ∃ (θ : TSubst S) (c : CallOp S), c₀ = some c ∧ ps = c.params.map (Param.subst θ) ∧
      B = c.body.subst θ ∧ fs.map Prod.snd = fs₀.map Prod.snd := by
  unfold Decl.inst at hi
  split at hi
  · simp only [Decl.subst, Option.some.injEq, Decl.struct.injEq] at hi
    obtain ⟨_, _, hfs, hc⟩ := hi
    cases c₀ with
    | none => cases hc
    | some c =>
      simp only [Option.map_some, Option.some.injEq, CallOp.subst, CallOp.mk.injEq] at hc
      refine ⟨_, c, rfl, hc.2.1.symm, hc.2.2.symm, ?_⟩
      rw [← hfs]; simp
  · cases hi

/-- The conditions on the body of an instance of a function template. -/
theorem inst_func_cond {h : Header S} {τ₀ τ : Ty S} {f f' : Name} {ps₀ ps : List (Param S)}
    {B₀ B : Body S} {σs : List (Ty S)}
    (hi : (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f' ps B))
    (hc : (Decl.func (some h) τ₀ f ps₀ B₀).Cond) : B.Cond (readOnly ps) := by
  obtain ⟨θ, rfl, rfl⟩ := inst_func hi
  rw [readOnly_subst]; exact Body.cond_subst θ B₀ hc

theorem inst_struct_cond {h : Header S} {O O' : Name} {fs₀ fs : List (Ty S × Name)}
    {c₀ : Option (CallOp S)} {τ : Ty S} {ps : List (Param S)} {B : Body S} {σs : List (Ty S)}
    (hi : (Decl.struct (some h) O fs₀ c₀).inst σs = some (.struct none O' fs (some ⟨τ, ps, B⟩)))
    (hc : (Decl.struct (some h) O fs₀ c₀).Cond) : B.Cond (readOnly ps ++ fs.map Prod.snd) := by
  obtain ⟨θ, c, rfl, rfl, rfl, hfs⟩ := inst_struct hi
  rw [readOnly_subst, hfs]; exact Body.cond_subst θ c.body hc

end Inst

/-! ## The frame of a call -/

section Call
variable {P : List (Decl S)}

/-- What the arguments give: each its location, holding the value of the
argument; an object below `L` (the caller's), or one obtained for it alone. -/
structure ArgsOut (P : List (Decl S)) (η : Env S) (es : List (Expr S)) (L : Nat)
    (σ σ' : Store S) (js : List Nat) (out : List (Nat × Loc)) : Prop where
  keys : out.map Prod.fst = js
  val : ∀ p ∈ out, ∃ e v, es[p.1]? = some e ∧ Eval P η e v ∧ read σ' p.2 = some v
  lt : ∀ p ∈ out, p.2.1 < σ'.length
  loc : ∀ p ∈ out, p.2.1 < L ∨
    (σ.length ≤ p.2.1 ∧ p.2.2 = [] ∧ ∀ q ∈ out, q.2.1 = p.2.1 → q.1 = p.1)

theorem locs_get {η : Env S} {es : List (Expr S)} {L : Nat} {σ σ' : Store S} {js : List Nat}
    {out : List (Nat × Loc)} (hA : ArgsOut P η es L σ σ' js out) (n : Nat)
    (hjs : ∀ j, j < n → j ∈ js) :
    ∀ j (hj : j < (locsOf out n).length), (j, (locsOf out n)[j]) ∈ out := by
  intro j hj
  simp only [locsOf, List.length_map, List.length_range] at hj
  have hm : j ∈ out.map Prod.fst := by rw [hA.keys]; exact hjs j hj
  obtain ⟨p, hp, hpj⟩ := List.mem_map.1 hm
  obtain ⟨l, hl⟩ := lookup_some_of_mem (show (j, p.2) ∈ out by rw [← hpj]; exact hp)
  simp only [locsOf, List.getElem_map, List.getElem_range, hl, Option.getD_some]
  exact lookup_mem' hl

/-- The values of the arguments, in the order of the parameters. -/
theorem eargs_of {η : Env S} {σ : Store S} :
    ∀ (es : List (Expr S)) (L : Nat → Loc),
      (∀ j (hj : j < es.length), ∃ v, Eval P η es[j] v ∧ read σ (L j) = some v) →
      ∃ vs, EArgs P η es vs ∧ vs.length = es.length ∧
        ∀ j (hj : j < vs.length), read σ (L j) = some vs[j]
  | [], _, _ => ⟨[], .nil, rfl, fun _ h => absurd h (Nat.not_lt_zero _)⟩
  | e :: es, L, h => by
    obtain ⟨v, hv, hr⟩ := h 0 (by simp)
    obtain ⟨vs, hvs, hl, hr'⟩ := eargs_of es (fun j => L (j + 1))
      (fun j hj => h (j + 1) (by simp; omega))
    refine ⟨v :: vs, .cons hv hvs, by simp [hl], fun j hj => ?_⟩
    cases j with
    | zero => simpa using hr
    | succ j => simpa using hr' j (by simp at hj; omega)

/-- The parameters' frame, with `R'` after it, holds the parameters'
values, with `R` after them. -/
theorem callee_holds {η : Env S} {es : List (Expr S)} {L : Nat} {σ σ' : Store S}
    {js : List Nat} {out : List (Nat × Loc)} (hA : ArgsOut P η es L σ σ' js out)
    (hjs : ∀ j, j < es.length → j ∈ js) (ps : List (Param S)) (R : Env S) (R' : Frame)
    (hR : Holds R' σ' R) :
    ∃ vs, EArgs P η es vs ∧ Holds (frameOf ps es.length out ++ R') σ' (bindParams ps vs ++ R) := by
  have hg := locs_get hA es.length hjs
  have hlen : (locsOf out es.length).length = es.length := by simp [locsOf]
  obtain ⟨vs, hvs, hl, hr⟩ := eargs_of (η := η) (σ := σ') es (fun j => (out.lookup j).getD (0, []))
    (by
      intro j hj
      have hm := hg j (by rw [hlen]; exact hj)
      obtain ⟨e, v, he, hv, hrd⟩ := hA.val _ hm
      simp only at he hrd
      rw [List.getElem?_eq_getElem hj] at he; cases he
      refine ⟨v, hv, ?_⟩
      simpa [locsOf] using hrd)
  refine ⟨vs, hvs, zip_holds _ vs _ (by rw [hl, hlen]) ?_ R R' hR⟩
  intro j hj
  refine ⟨by rw [hl]; rw [hlen] at hj; exact hj, ?_⟩
  have := hr j (by rw [hl]; rw [hlen] at hj; exact hj)
  simpa [locsOf] using this

theorem frameOf_lookup {ps : List (Param S)} {n : Nat} {out : List (Nat × Loc)} {z : Name} {l : Loc}
    (h : (frameOf ps n out).lookup z = some l) :
    ∃ j, ∃ (hk : j < ps.length) (hj : j < (locsOf out n).length),
      ps[j].name = z ∧ (locsOf out n)[j] = l ∧ ∀ i (hi : i < j), ps[i].name ≠ z := by
  obtain ⟨j, hk, hj, h1, h2, h3⟩ := lookup_zip_some _ _ z l h
  simp only [List.length_map] at hk
  exact ⟨j, hk, hj, by simpa using h1, h2, fun i hi => by simpa using h3 i hi⟩

/-- The frame of a call: its objects are below the store's end. -/
theorem callee_live {η : Env S} {es : List (Expr S)} {L : Nat} {σ σ' : Store S}
    {js : List Nat} {out : List (Nat × Loc)} (hA : ArgsOut P η es L σ σ' js out)
    (hjs : ∀ j, j < es.length → j ∈ js) (ps : List (Param S)) (R' : Frame)
    (hR : Live R' σ'.length) : Live (frameOf ps es.length out ++ R') σ'.length := by
  intro z l hz
  rcases lookup_append_some hz with h | ⟨_, h⟩
  · obtain ⟨j, _, hj, _, rfl, _⟩ := frameOf_lookup h
    exact hA.lt _ (locs_get hA es.length hjs j hj)
  · exact hR z l h

/-- The objects of a call named as a whole are its parameters', each named by one. -/
theorem callee_sep {η : Env S} {es : List (Expr S)} {L : Nat} {σ σ' : Store S}
    {js : List Nat} {out : List (Nat × Loc)} (hA : ArgsOut P η es L σ σ' js out)
    (hjs : ∀ j, j < es.length → j ∈ js) (ps : List (Param S)) (R' : Frame)
    (hR : Live R' σ.length) (hRp : ∀ z l, R'.lookup z = some l → l.2 ≠ []) :
    Sep (frameOf ps es.length out ++ R') L := by
  intro z z' a l' hz ha hz' hla
  rcases lookup_append_some hz with h | ⟨_, h⟩
  · obtain ⟨j, hk, hj, hn, hl, hmin⟩ := frameOf_lookup h
    have hm := locs_get hA es.length hjs j hj
    rw [hl] at hm
    rcases hA.loc _ hm with h1 | ⟨h1, _, huniq⟩
    · simp at h1; omega
    rcases lookup_append_some hz' with h' | ⟨_, h'⟩
    · obtain ⟨j', hk', hj', hn', hl', _⟩ := frameOf_lookup h'
      have hm' := locs_get hA es.length hjs j' hj'
      rw [hl'] at hm'
      have := huniq _ hm' (by simpa using hla)
      simp only at this
      subst this
      rw [← hn, ← hn']
    · have := hR z' l' h'
      simp at h1; omega
  · exact absurd rfl (hRp z _ h)

theorem callee_alive {η : Env S} {es : List (Expr S)} {L : Nat} {σ σ' : Store S}
    {js : List Nat} {out : List (Nat × Loc)} (hA : ArgsOut P η es L σ σ' js out)
    (hjs : ∀ j, j < es.length → j ∈ js) (ps : List (Param S)) (R' : Frame)
    (hRp : ∀ z l, R'.lookup z = some l → l.2 ≠ []) (cb : Nat) :
    Alive (frameOf ps es.length out ++ R') cb σ' := by
  intro z a hz _
  rcases lookup_append_some hz with h | ⟨_, h⟩
  · obtain ⟨j, _, hj, _, hl, _⟩ := frameOf_lookup h
    have hm := locs_get hA es.length hjs j hj
    obtain ⟨_, v, _, _, hv⟩ := hA.val _ hm
    exact ⟨v, by rw [← hl]; exact hv⟩
  · exact absurd rfl (hRp z _ h)

theorem fieldFrame_lookup {fs : List (Ty S × Name)} {l : Loc} {z : Name} {l' : Loc}
    (h : (fieldFrame fs l).lookup z = some l') : ∃ k, l' = (l.1, l.2 ++ [k]) := by
  obtain ⟨j, _, hj, _, h2, _⟩ := lookup_zip_some _ _ z l' h
  exact ⟨j, by rw [← h2]; simp [fieldLocs]⟩

theorem fields_holds {σ : Store S} {l : Loc} {ws : List (Value S)} (hl : read σ l = some (.tuple ws))
    (fs : List (Ty S × Name)) : Holds (fieldFrame fs l) σ (bindFields fs ws) := by
  apply zip_holds' _ ws _ (by simp [fieldLocs])
  intro j hj
  simp only [fieldLocs, List.getElem_map, List.getElem_range]
  rw [show (l.1, l.2 ++ [j]) = ((l.1, l.2 ++ [j]) : Loc) from rfl, read_snoc]
  obtain ⟨a, p⟩ := l
  simp only at hl ⊢
  rw [hl]; rfl

theorem fields_live {fs : List (Ty S × Name)} {l : Loc} {L : Nat} (hl : l.1 < L) :
    Live (fieldFrame fs l) L := by
  intro z l' h
  obtain ⟨k, rfl⟩ := fieldFrame_lookup h
  exact hl

theorem fields_path {fs : List (Ty S × Name)} {l : Loc} :
    ∀ z l', (fieldFrame fs l).lookup z = some l' → l'.2 ≠ [] := by
  intro z l' h
  obtain ⟨k, rfl⟩ := fieldFrame_lookup h
  simp

theorem nil_holds (σ : Store S) : Holds ([] : Frame) σ ([] : Env S) := fun _ => rfl

theorem perm_mem (C : Choice S) (es : List (Expr S)) : ∀ j, j < es.length → j ∈ C.order es :=
  fun _ hj => (C.perm es).mem_iff.2 (List.mem_range.2 hj)

end Call

/-! ## Every run gives the value of `Eval` -/

/-- `lt` counts, as the loop needs it: from `0`, the test `i < n` holds
exactly for the first `count n` values of the counter. -/
def Counter (S : Atoms) (lt : S.V → S.V → Bool) : Prop :=
  ∀ c k, k ≤ S.count c → (lt (S.index k) c = true ↔ k < S.count c)

section Sound
variable {C : Choice S} {lt : S.V → S.V → Bool} {P : List (Decl S)}

theorem rstep_target {ρ : Frame} {cb : Nat} {σ σ' : Store S} {s : Step S}
    (h : RStep C lt P ρ cb σ s σ') {x : Name} (hx : Step.Into x s) :
    ∃ a, ρ.lookup x = some (a, []) ∧ cb ≤ a := by
  cases h with
  | assign _ hl hcb => simp only [Step.Into] at hx; subst hx; exact ⟨_, hl, hcb⟩
  | iteT _ _ hl hcb => exact ⟨_, hx.1 ▸ hl, hcb⟩
  | iteF _ _ hl hcb => exact ⟨_, hx.2 ▸ hl, hcb⟩

theorem rloop_first {ρ : Frame} {cb ai : Nat} {n : Name} {s : Step S} {σ σ' : Store S}
    (h : RLoop C lt P ρ cb ai n s σ σ') :
    ∃ ln c, ρ.lookup n = some ln ∧ read σ ln = some (.atom c) := by
  cases h with
  | stop hn hr _ _ => exact ⟨_, _, hn, hr⟩
  | next hn hr _ _ _ _ => exact ⟨_, _, hn, hr⟩

theorem rloop_start {ρ : Frame} {cb ai : Nat} {n : Name} {s : Step S} {σ σ' : Store S}
    (h : RLoop C lt P ρ cb ai n s σ σ') {x : Name} (hx : Step.Into x s) :
    σ' = σ ∨ ∃ a, ρ.lookup x = some (a, []) ∧ cb ≤ a := by
  cases h with
  | stop _ _ _ _ => exact Or.inl rfl
  | next _ _ _ _ hs _ => exact Or.inr (rstep_target hs hx)

theorem holds_write {ρ : Frame} {cb ai a : Nat} {σ : Store S} {η : Env S} {x : Name}
    {w v : Value S} {u : Option (Value S)} (h : Holds ρ σ ((x, w) :: η))
    (hx : ρ.lookup x = some (a, [])) (hcb : cb ≤ a) (hs : Sep ρ cb) (hl : Live ρ ai)
    (ha : a < σ.length) : Holds ρ ((σ.set a (some v)).set ai u) ((x, v) :: η) := by
  have hai : a < ai := hl x _ hx
  intro z
  by_cases e : z = x
  · subst e; rw [lookup_eq, hx]; simp only [Option.bind_some]
    rw [read_set_ne (by simp; omega), read_set_eq ha]
  · rw [lookup_ne _ _ e]
    have := h z; rw [lookup_ne _ _ e] at this; rw [this]
    cases hz : ρ.lookup z with
    | none => rfl
    | some l' =>
      simp only [Option.bind_some]
      have h1 : l'.1 ≠ ai := by have := hl z l' hz; omega
      have h2 : l'.1 ≠ a := fun hh => e (hs x z a l' hx hcb hz hh).symm
      rw [read_set_ne h1, read_set_ne h2]

mutual
theorem run_sound (hP : ∀ d ∈ P, d.Cond) (hlt : Counter S lt) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {e : Expr S} {v : Value S} (h : Run C lt P ρ cb σ e v σ') :
    ∀ {η : Env S}, Holds ρ σ η → Live ρ σ.length → Eval P η e v :=
  match h with
  | .R_Var hx hr => fun hh _ => .E_Var (by rw [hh, hx]; exact hr)
  | .R_Const => fun _ _ => .E_Const
  | .R_Cid => fun _ _ => .E_Cid
  | .R_Un h e => fun hh hl => .E_Un (run_sound hP hlt h hh hl) e
  | .R_Op h₁ h₂ e => fun hh hl =>
    .E_Op (run_sound hP hlt h₁ hh hl)
      (run_sound hP hlt h₂ (holds_prefix hh hl (run_prefix h₁))
        (live_mono hl (run_prefix h₁).length_le)) e
  | .R_POp h₁ h₂ e => fun hh hl =>
    .E_POp (run_sound hP hlt h₁ hh hl)
      (run_sound hP hlt h₂ (holds_prefix hh hl (run_prefix h₁))
        (live_mono hl (run_prefix h₁).length_le)) e
  | .R_True h₁ h₂ => fun hh hl =>
    .E_True (run_sound hP hlt h₁ hh hl)
      (run_sound hP hlt h₂ (holds_prefix hh hl (run_prefix h₁))
        (live_mono hl (run_prefix h₁).length_le))
  | .R_False h₁ h₂ => fun hh hl =>
    .E_False (run_sound hP hlt h₁ hh hl)
      (run_sound hP hlt h₂ (holds_prefix hh hl (run_prefix h₁))
        (live_mono hl (run_prefix h₁).length_le))
  | @Run.R_Call _ _ _ _ _ _ _ _ _ _ _ _ _ ps _ _ _ _ hm hts ha hb => fun hh hl => by
    have hA := rargs_sound hP hlt ha hh hl (Nat.le_refl _)
    have p1 := (rargs_prefix ha).1
    obtain ⟨vs, hvs, hH⟩ := callee_holds hA (perm_mem C _) ps [] [] (nil_holds _)
    have hL := callee_live hA (perm_mem C _) ps [] (fun _ _ h => nomatch h)
    have hS := callee_sep hA (perm_mem C _) ps [] (fun _ _ h => nomatch h) (fun _ _ h => nomatch h)
    have hAl := callee_alive hA (perm_mem C _) ps [] (fun _ _ h => nomatch h) σ.length
    simp only [List.append_nil] at hH hL hS hAl
    exact .E_Call hm hts hvs (rbody_sound hP hlt hb hH hL hS hAl (hP _ hm))
  | @Run.R_Use _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ ps _ _ _ _ hm hi hts ha hb => fun hh hl => by
    have hA := rargs_sound hP hlt ha hh hl (Nat.le_refl _)
    obtain ⟨vs, hvs, hH⟩ := callee_holds hA (perm_mem C _) ps [] [] (nil_holds _)
    have hL := callee_live hA (perm_mem C _) ps [] (fun _ _ h => nomatch h)
    have hS := callee_sep hA (perm_mem C _) ps [] (fun _ _ h => nomatch h) (fun _ _ h => nomatch h)
    have hAl := callee_alive hA (perm_mem C _) ps [] (fun _ _ h => nomatch h) σ.length
    simp only [List.append_nil] at hH hL hS hAl
    exact .E_Use hm hi hts hvs (rbody_sound hP hlt hb hH hL hS hAl (inst_func_cond hi (hP _ hm)))
  | @Run.R_ObjCall _ _ _ _ _ _ _ _ _ _ _ _ _ l _ _ fs _ ps _ _ _ _ h0 hw hm ha hb => fun hh hl => by
    obtain ⟨v0, hv0, hr0, hlt0, _⟩ := rarg_sound hP hlt h0 hh hl (Nat.le_refl _)
    obtain rfl : v0 = .tuple _ := by rw [hw] at hr0; exact (Option.some.inj hr0).symm
    have p0 := (rarg_prefix h0).1
    have hA := rargs_sound hP hlt ha (holds_prefix hh hl p0) hl p0.length_le
    have p1 := (rargs_prefix ha).1
    have hrw := hw; rw [← read_prefix p1 hlt0] at hrw
    obtain ⟨vs, hvs, hH⟩ := callee_holds hA (perm_mem C _) ps _ _ (fields_holds hrw fs)
    have hL := callee_live hA (perm_mem C _) ps (fieldFrame fs l) (fields_live (Nat.lt_of_lt_of_le hlt0 p1.length_le))
    have hS := callee_sep hA (perm_mem C _) ps (fieldFrame fs l) (fields_live hlt0) fields_path
    have hAl := callee_alive hA (perm_mem C _) ps (fieldFrame fs l) fields_path σ.length
    exact .E_ObjCall hv0 hm hvs (rbody_sound hP hlt hb hH hL hS hAl (hP _ hm))
  | @Run.R_ObjUse _ _ _ _ _ _ _ _ _ _ _ _ _ _ l _ _ _ _ _ fs _ ps _ _ _ _ h0 hw hm hi ha hb => fun hh hl => by
    obtain ⟨v0, hv0, hr0, hlt0, _⟩ := rarg_sound hP hlt h0 hh hl (Nat.le_refl _)
    obtain rfl : v0 = .tuple _ := by rw [hw] at hr0; exact (Option.some.inj hr0).symm
    have p0 := (rarg_prefix h0).1
    have hA := rargs_sound hP hlt ha (holds_prefix hh hl p0) hl p0.length_le
    have p1 := (rargs_prefix ha).1
    have hrw := hw; rw [← read_prefix p1 hlt0] at hrw
    obtain ⟨vs, hvs, hH⟩ := callee_holds hA (perm_mem C _) ps _ _ (fields_holds hrw fs)
    have hL := callee_live hA (perm_mem C _) ps (fieldFrame fs l) (fields_live (Nat.lt_of_lt_of_le hlt0 p1.length_le))
    have hS := callee_sep hA (perm_mem C _) ps (fieldFrame fs l) (fields_live hlt0) fields_path
    have hAl := callee_alive hA (perm_mem C _) ps (fieldFrame fs l) fields_path σ.length
    exact .E_ObjUse hv0 hm hi hvs (rbody_sound hP hlt hb hH hL hS hAl (inst_struct_cond hi (hP _ hm)))
  | .R_Agg h => fun hh hl => .E_Agg (rlist_sound hP hlt h hh hl)
  | .R_Mem h hh' hm hk hv => fun hh hl => .E_Mem (run_sound hP hlt h hh hl) hh' hm hk hv
  | .R_Cast h e => fun hh hl => .E_Cast (run_sound hP hlt h hh hl) e
termination_by structural h

theorem rlist_sound (hP : ∀ d ∈ P, d.Cond) (hlt : Counter S lt) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {es : List (Expr S)} {vs : List (Value S)}
    (h : RList C lt P ρ cb σ es vs σ') :
    ∀ {η : Env S}, Holds ρ σ η → Live ρ σ.length → EArgs P η es vs :=
  match h with
  | .nil => fun _ _ => .nil
  | .cons h₁ h₂ => fun hh hl =>
    .cons (run_sound hP hlt h₁ hh hl)
      (rlist_sound hP hlt h₂ (holds_prefix hh hl (run_prefix h₁))
        (live_mono hl (run_prefix h₁).length_le))
termination_by structural h

theorem rarg_sound (hP : ∀ d ∈ P, d.Cond) (hlt : Counter S lt) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {m : Mode} {e : Expr S} {l : Loc} {ns : List (Nat × Bool)}
    (h : RArg C lt P ρ cb σ m e l ns σ') :
    ∀ {η : Env S} {L : Nat}, Holds ρ σ η → Live ρ L → L ≤ σ.length →
      ∃ v, Eval P η e v ∧ read σ' l = some v ∧ l.1 < σ'.length ∧
        (l.1 < L ∨ (σ.length ≤ l.1 ∧ l.2 = [] ∧ l.1 + 1 = σ'.length)) :=
  match h with
  | .bind hy hr => fun hh hl hL =>
    ⟨_, .E_Var (by rw [hh, hy]; exact hr), hr, Nat.lt_of_lt_of_le (hl _ _ hy) hL,
      Or.inl (hl _ _ hy)⟩
  | .copy _ hr => fun hh hl hL => by
    have p := run_prefix hr
    exact ⟨_, run_sound hP hlt hr hh (live_mono hl hL), read_new, by simp,
      Or.inr ⟨p.length_le, rfl, by simp⟩⟩
termination_by structural h

theorem rargs_sound (hP : ∀ d ∈ P, d.Cond) (hlt : Counter S lt) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {ps : List (Param S)} {es : List (Expr S)} {js : List Nat}
    {out : List (Nat × Loc)} {ns : List (Nat × Bool)}
    (h : RArgs C lt P ρ cb σ ps es js out ns σ') :
    ∀ {η : Env S} {L : Nat}, Holds ρ σ η → Live ρ L → L ≤ σ.length → ArgsOut P η es L σ σ' js out :=
  match h with
  | .nil => fun _ _ _ => ⟨rfl, (fun _ h => nomatch h), (fun _ h => nomatch h), (fun _ h => nomatch h)⟩
  | .cons he ha hs => fun hh hl hL => by
    obtain ⟨v, hv, hr, hlt1, hloc⟩ := rarg_sound hP hlt ha hh hl hL
    have p1 := (rarg_prefix ha).1
    have hA := rargs_sound hP hlt hs (holds_prefix hh (live_mono hl hL) p1) hl
      (Nat.le_trans hL p1.length_le)
    have p2 := (rargs_prefix hs).1
    have l1 := p1.length_le
    refine ⟨by simp [hA.keys], ?_, ?_, ?_⟩
    · intro p hp
      rcases List.mem_cons.1 hp with rfl | hp
      · exact ⟨_, v, he, hv, by rw [read_prefix p2 hlt1]; exact hr⟩
      · exact hA.val p hp
    · intro p hp
      rcases List.mem_cons.1 hp with rfl | hp
      · exact Nat.lt_of_lt_of_le hlt1 p2.length_le
      · exact hA.lt p hp
    · intro p hp
      rcases List.mem_cons.1 hp with rfl | hp
      · rcases hloc with hloc | ⟨h1, h2, h3⟩
        · exact Or.inl hloc
        · refine Or.inr ⟨h1, h2, fun q hq hqe => ?_⟩
          rcases List.mem_cons.1 hq with rfl | hq
          · rfl
          · exfalso
            dsimp only at hqe h1 h3
            rcases hA.loc q hq with hq' | ⟨hq', _, _⟩ <;> omega
      · rcases hA.loc p hp with h' | ⟨h1, h2, h3⟩
        · exact Or.inl h'
        · refine Or.inr ⟨Nat.le_trans l1 h1, h2, fun q hq hqe => ?_⟩
          rcases List.mem_cons.1 hq with rfl | hq
          · exfalso; dsimp only at hqe; omega
          · exact h3 q hq hqe
termination_by structural h

theorem rstep_sound (hP : ∀ d ∈ P, d.Cond) (hlt : Counter S lt) {ρ : Frame} {cb : Nat}
    {σ σ₁ : Store S} {s : Step S} (h : RStep C lt P ρ cb σ s σ₁) :
    ∀ {η : Env S} {x : Name}, Holds ρ σ η → Live ρ σ.length → Step.Into x s →
      ∃ v a, EStep P η s v ∧ ρ.lookup x = some (a, []) ∧ cb ≤ a ∧ σ₁ = σ.set a (some v) :=
  match h with
  | .assign hr hx hcb => fun hh hl hi => by
    simp only [Step.Into] at hi; subst hi
    exact ⟨_, _, .E_Assign (run_sound hP hlt hr hh hl), hx, hcb,
      by rw [take_of_prefix (run_prefix hr)]⟩
  | .iteT h₀ h₁ hx hcb => fun hh hl hi => by
    have p1 := run_prefix h₁
    rw [take_of_prefix (run_prefix h₀)] at p1
    refine ⟨_, _, .E_StepTrue (run_sound hP hlt h₀ hh hl)
      (run_sound hP hlt h₁ (by rw [take_of_prefix (run_prefix h₀)]; exact hh)
        (by rw [take_of_prefix (run_prefix h₀)]; exact hl)), hi.1 ▸ hx, hcb, ?_⟩
    rw [take_of_prefix p1]
  | .iteF h₀ h₂ hx hcb => fun hh hl hi => by
    have p1 := run_prefix h₂
    rw [take_of_prefix (run_prefix h₀)] at p1
    refine ⟨_, _, .E_StepFalse (run_sound hP hlt h₀ hh hl)
      (run_sound hP hlt h₂ (by rw [take_of_prefix (run_prefix h₀)]; exact hh)
        (by rw [take_of_prefix (run_prefix h₀)]; exact hl)), hi.2 ▸ hx, hcb, ?_⟩
    rw [take_of_prefix p1]
termination_by structural h

theorem rloop_sound (hP : ∀ d ∈ P, d.Cond) (hlt : Counter S lt) {ρ' : Frame} {cb ai : Nat}
    {n : Name} {s : Step S} {σ σ' : Store S} {i x : Name} {ρ : Frame} {η : Env S} {c : S.V}
    {k : Nat} {w : Value S} (h : RLoop C lt P ρ' cb ai n s σ σ') :
      ρ' = (i, (ai, [])) :: ρ → n ≠ x → n ≠ i → i ≠ x → Step.Into x s →
      Holds ρ σ ((x, w) :: η) → Live ρ ai → ai < σ.length → Sep ρ cb →
      η.lookup n = some (.atom c) → read σ (ai, []) = some (.atom (S.index k)) →
      k ≤ S.count c →
      ∃ W : Nat → Value S, W k = w ∧
        (∀ j, k ≤ j → j < S.count c →
          EStep P ((i, .atom (S.index j)) :: (x, W j) :: η) s (W (j + 1))) ∧
        Holds ρ σ' ((x, W (S.count c)) :: η) :=
  match h with
  | .stop hn hr hk hf => fun hρ hnx hni _ _ hH _ _ _ hηn hidx hkc => by
    rw [hρ, lookup_ne _ _ hni] at hn
    have hc := hH n
    rw [lookup_ne _ _ hnx, hηn, hn] at hc
    simp only [Option.bind_some] at hc
    rw [hr] at hc
    obtain rfl := (Value.atom.inj (Option.some.inj hc))
    rw [hidx] at hk
    obtain rfl := (Value.atom.inj (Option.some.inj hk))
    have : ¬ k < S.count c := fun h' => by rw [(hlt c k hkc).2 h'] at hf; cases hf
    have hkk : k = S.count c := by omega
    subst hkk
    exact ⟨fun _ => w, rfl, fun j hj hj' => absurd hj' (by omega), hH⟩
  | @RLoop.next _ _ _ _ _ _ _ _ _ _ σ₁ _ _ c' k' hn hr hk ht hs hl' => fun hρ hnx hni hix hinto hH hL hai hS hηn hidx hkc => by
    rw [hρ, lookup_ne _ _ hni] at hn
    have hc := hH n
    rw [lookup_ne _ _ hnx, hηn, hn] at hc
    simp only [Option.bind_some] at hc
    rw [hr] at hc
    have hcc : c = c' := Value.atom.inj (Option.some.inj hc)
    have hk2 := hk
    rw [hidx] at hk2
    have hkk : S.index k = k' := Value.atom.inj (Option.some.inj hk2)
    have hkc' : k < S.count c := (hlt c k hkc).1 (by rw [hkk, hcc]; exact ht)
    have hH' : Holds ρ' σ ((i, .atom (S.index k)) :: (x, w) :: η) := by
      rw [hρ]; intro z
      by_cases e : z = i
      · subst e; rw [lookup_eq, lookup_eq]; exact hidx.symm
      · rw [lookup_ne _ _ e, lookup_ne _ _ e]; exact hH z
    have hL' : Live ρ' σ.length := by
      rw [hρ]; intro z l hz
      by_cases e : z = i
      · subst e; rw [lookup_eq] at hz; cases hz; exact hai
      · rw [lookup_ne _ _ e] at hz; exact Nat.lt_trans (hL z l hz) hai
    obtain ⟨v, a, hes, hxa, hcb, hσ₁⟩ := rstep_sound hP hlt hs hH' hL' hinto
    rw [hρ, lookup_ne _ _ (Ne.symm hix)] at hxa
    have ha : a < σ.length := Nat.lt_trans (hL x _ hxa) hai
    have hHn : Holds ρ ((σ.set a (some v)).set ai (some (.atom (S.inc k')))) ((x, v) :: η) :=
      holds_write hH hxa hcb hS hL ha
    rw [← hσ₁] at hHn
    have hlen : ai < (σ₁.set ai (some (.atom (S.inc k')))).length := by
      rw [List.length_set, hσ₁, List.length_set]; exact hai
    have hidx' : read (σ₁.set ai (some (.atom (S.inc k')))) (ai, []) =
        some (.atom (S.index (k + 1))) := by
      rw [read_set_eq (by rw [hσ₁, List.length_set]; exact hai), ← hkk]; rfl
    obtain ⟨W', hW'0, hW's, hW'f⟩ := rloop_sound hP hlt hl' hρ hnx hni hix hinto hHn hL hlen hS hηn
      hidx' hkc'
    refine ⟨fun j => if j = k then w else W' j, by simp, ?_, ?_⟩
    · intro j hj hj'
      by_cases e : j = k
      · subst e; simp only [↓reduceIte, show j + 1 ≠ j by omega]; rw [hW'0]; exact hes
      · simp only [e, ↓reduceIte, show j + 1 ≠ k by omega]
        exact hW's j (by omega) hj'
    · simp only [show S.count c ≠ k by omega, ↓reduceIte]; exact hW'f
termination_by structural h

theorem rbody_sound (hP : ∀ d ∈ P, d.Cond) (hlt : Counter S lt) {ρ : Frame} {cb : Nat}
    {σ σ' : Store S} {B : Body S} {v : Value S} {η : Env S} {ro : List Name}
    (h : RBody C lt P ρ cb σ B v σ') : Holds ρ σ η → Live ρ σ.length → Sep ρ cb → Alive ρ cb σ →
      B.Cond ro → EBody P η B v :=
  match h with
  | .R_Decl hr hb => fun hh hl hs ha hc => by
    have e1 := take_of_prefix (run_prefix hr)
    have hv := run_sound hP hlt hr hh hl
    refine .E_Decl hv (rbody_sound hP hlt hb ?_ ?_ (sep_push _ hs hl) ?_ hc.2)
    · rw [e1]; exact holds_push _ _ hh hl
    · rw [e1]; simpa using live_push _ hl
    · rw [e1]; exact alive_push _ _ ha hl
  | .R_Return hr => fun hh hl _ _ _ => .E_Return (run_sound hP hlt hr hh hl)
  | .R_BranchTrue h₀ h₁ => fun hh hl _ _ _ =>
    .E_BranchTrue (run_sound hP hlt h₀ hh hl)
      (run_sound hP hlt h₁ (by rw [take_of_prefix (run_prefix h₀)]; exact hh)
        (by rw [take_of_prefix (run_prefix h₀)]; exact hl))
  | .R_BranchFalse h₀ h₂ => fun hh hl _ _ _ =>
    .E_BranchFalse (run_sound hP hlt h₀ hh hl)
      (run_sound hP hlt h₂ (by rw [take_of_prefix (run_prefix h₀)]; exact hh)
        (by rw [take_of_prefix (run_prefix h₀)]; exact hl))
  | @RBody.R_Loop _ _ _ _ _ _ σ _ i n x _ lx v hinto hlp hx hv => fun hh hl hs ha hc => by
    obtain ⟨_, hnx, hni, hix, _⟩ := hc
    have p0 : σ <+: σ ++ [some (.atom S.zero)] := List.prefix_append _ _
    obtain ⟨ln, c, hln, hrc⟩ := rloop_first hlp
    rw [lookup_ne _ _ hni] at hln
    have hηn : η.lookup n = some (.atom c) := by
      rw [hh n, hln]; simp only [Option.bind_some]; rw [← read_prefix p0 (hl n ln hln)]; exact hrc
    have hw0 : ∃ w0, η.lookup x = some w0 := by
      rcases rloop_start hlp hinto with e | ⟨a, hxa, hcb⟩
      · refine ⟨v, ?_⟩
        rw [hh x, hx]; simp only [Option.bind_some]
        rw [← read_prefix p0 (hl x _ hx), ← e]; exact hv
      · rw [lookup_ne _ _ (Ne.symm hix)] at hxa
        obtain ⟨w0, hw0⟩ := ha x a hxa hcb
        exact ⟨w0, by rw [hh x, hxa]; exact hw0⟩
    obtain ⟨w0, hw0⟩ := hw0
    have hH0 : Holds ρ (σ ++ [some (.atom S.zero)]) ((x, w0) :: η) := by
      intro z
      by_cases e : z = x
      · subst e; rw [lookup_eq, ← hw0]; exact holds_prefix hh hl p0 z
      · rw [lookup_ne _ _ e]; exact holds_prefix hh hl p0 z
    obtain ⟨W, hW0, hWs, hHf⟩ := rloop_sound hP hlt hlp rfl hnx hni hix hinto hH0 hl
      (by simp) hs hηn read_new (Nat.zero_le _)
    have hWv : W (S.count c) = v := by
      have := hHf x
      rw [lookup_eq, hx] at this
      simp only [Option.bind_some] at this
      rw [hv] at this
      exact (Option.some.inj this)
    exact .E_Loop hηn (by rw [hW0]; exact hw0) (fun k hk => hWs k (Nat.zero_le _) hk) hWv.symm
termination_by structural h
end

end Sound

/-! ## Every value of `Eval` has a run, at every choice -/

/-- The caption's condition: a loop's step assigns the loop's variable. -/
def bodyNamed : Body S → Prop
  | .decl _ _ _ B => bodyNamed B
  | .loop _ _ s x => Step.Into x s
  | _ => True

def declNamed : Decl S → Prop
  | .func _ _ _ _ B => bodyNamed B
  | .struct _ _ _ (some c) => bodyNamed c.body
  | _ => True

/-- The variables not in `ro` name objects of the call, as a whole. -/
def Writable (ro : List Name) (ρ : Frame) (cb : Nat) : Prop :=
  ∀ z, z ∉ ro → ∀ l, ρ.lookup z = some l → l.2 = [] ∧ cb ≤ l.1

section Named

theorem into_subst (θ : TSubst S) (x : Name) (s : Step S) : Step.Into x (s.subst θ) ↔ Step.Into x s := by
  cases s <;> simp [Step.subst, Step.Into]

theorem named_subst (θ : TSubst S) : ∀ B : Body S, bodyNamed (B.subst θ) ↔ bodyNamed B
  | .decl _ _ _ B => by simp only [Body.subst, bodyNamed]; exact named_subst θ B
  | .ret _ => by simp [Body.subst, bodyNamed]
  | .ite _ _ _ => by simp [Body.subst, bodyNamed]
  | .loop _ _ s x => by simp only [Body.subst, bodyNamed]; exact into_subst θ x s

theorem inst_func_named {h : Header S} {τ₀ τ : Ty S} {f f' : Name} {ps₀ ps : List (Param S)}
    {B₀ B : Body S} {σs : List (Ty S)}
    (hi : (Decl.func (some h) τ₀ f ps₀ B₀).inst σs = some (.func none τ f' ps B))
    (hn : declNamed (Decl.func (some h) τ₀ f ps₀ B₀)) : bodyNamed B := by
  obtain ⟨θ, _, rfl⟩ := inst_func hi
  exact (named_subst θ B₀).2 hn

theorem inst_struct_named {h : Header S} {O O' : Name} {fs₀ fs : List (Ty S × Name)}
    {c₀ : Option (CallOp S)} {τ : Ty S} {ps : List (Param S)} {B : Body S} {σs : List (Ty S)}
    (hi : (Decl.struct (some h) O fs₀ c₀).inst σs = some (.struct none O' fs (some ⟨τ, ps, B⟩)))
    (hn : declNamed (Decl.struct (some h) O fs₀ c₀)) : bodyNamed B := by
  obtain ⟨θ, c, rfl, _, rfl, _⟩ := inst_struct hi
  exact (named_subst θ c.body).2 hn

theorem tstep_into {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} {x : Name} {s : Step S}
    {τ : Ty S} (h : TStep P Δ Γ x s τ) : Step.Into x s := by
  cases h <;> simp [Step.Into]

theorem tbody_named {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} {B : Body S} {τ : Ty S}
    (h : TBody P Δ Γ B τ) : bodyNamed B := by
  induction h with
  | T_Decl _ _ ih => exact ih
  | T_Return _ => trivial
  | T_Branch _ _ _ => trivial
  | T_Loop _ _ hs => exact tstep_into hs

theorem declOK_named {P : List (Decl S)} {d : Decl S} (h : DeclOK P d) : declNamed d := by
  cases h with
  | D_Concept _ _ => trivial
  | D_Fun _ _ hb => exact tbody_named hb
  | D_Template _ _ _ _ hb => exact tbody_named hb
  | D_Struct _ hc => cases hc with
    | none => trivial
    | some _ _ hb => exact tbody_named hb
  | D_StructTemplate _ _ _ hc => cases hc with
    | none => trivial
    | some _ _ hb => exact tbody_named hb

theorem items_named : ∀ (is : List (Item S)) (pre : List (Decl S)), ItemsOK pre is →
    ∀ d ∈ Item.decls is, declNamed d
  | [], _, _ => fun _ h => nomatch h
  | .decl d :: is, pre, h => by
    intro d' hd
    simp only [Item.decls, List.mem_cons] at hd
    rcases hd with rfl | hd
    · exact declOK_named h.1
    · exact items_named is _ h.2 d' hd
  | .test _ :: is, pre, h => fun d' hd => items_named is pre h.2 d' (by simpa [Item.decls] using hd)

/-- An admitted program meets both conditions. -/
theorem admitted_conds {p : Program S} {R : Ranking p.decls} (had : p.admitted R) :
    ∀ d ∈ p.decls, d.Cond ∧ declNamed d :=
  fun d hd => ⟨had.cond d hd, items_named p.items [] had.ok d hd⟩

end Named

section Complete
variable {C : Choice S} {lt : S.V → S.V → Bool} {P : List (Decl S)}

theorem eargs_length {η : Env S} {es : List (Expr S)} {vs : List (Value S)} (h : EArgs P η es vs) :
    vs.length = es.length :=
  match h with
  | .nil => rfl
  | .cons _ hs => by simp [eargs_length hs]

/-- The machine can run each argument, from any store that holds `η`. -/
def CanRun (C : Choice S) (lt : S.V → S.V → Bool) (P : List (Decl S)) (η : Env S) (e : Expr S)
    (v : Value S) : Prop :=
  ∀ {ρ : Frame} {cb : Nat} {σ : Store S}, Holds ρ σ η → Live ρ σ.length →
    ∃ σ', Run C lt P ρ cb σ e v σ'

theorem rarg_copy {ρ : Frame} {cb : Nat} {σ σ' : Store S} {m : Mode} {e : Expr S} {l : Loc}
    {ns : List (Nat × Bool)} (h : RArg C lt P ρ cb σ m e l ns σ') (hm : m ≠ .cref) :
    σ.length ≤ l.1 ∧ l.2 = [] := by
  cases h with
  | bind _ _ => exact absurd rfl hm
  | copy _ hr => exact ⟨(run_prefix hr).length_le, rfl⟩

theorem rargs_copy {ρ : Frame} {cb : Nat} {σ σ' : Store S} {ps : List (Param S)}
    {es : List (Expr S)} {js : List Nat} {out : List (Nat × Loc)} {ns : List (Nat × Bool)}
    (h : RArgs C lt P ρ cb σ ps es js out ns σ') :
    ∀ p ∈ out, modeAt ps p.1 ≠ .cref → σ.length ≤ p.2.1 ∧ p.2.2 = [] :=
  match h with
  | .nil => fun _ h => nomatch h
  | .cons _ ha hs => by
    intro p hp hm
    rcases List.mem_cons.1 hp with rfl | hp
    · exact rarg_copy ha hm
    · have := rargs_copy hs p hp hm
      exact ⟨Nat.le_trans (rarg_prefix ha).1.length_le this.1, this.2⟩

theorem rarg_lt {ρ : Frame} {cb : Nat} {σ σ' : Store S} {m : Mode} {e : Expr S} {l : Loc}
    {ns : List (Nat × Bool)} (hl : Live ρ σ.length) (h : RArg C lt P ρ cb σ m e l ns σ') :
    l.1 < σ'.length := by
  cases h with
  | bind hy _ => exact hl _ _ hy
  | copy _ _ => simp

/-- One argument initialises a parameter of any mode. -/
theorem arg_build {η : Env S} {e : Expr S} {v : Value S} (hr : CanRun C lt P η e v) (m : Mode)
    {ρ : Frame} {cb : Nat} {σ : Store S} (hh : Holds ρ σ η) (hl : Live ρ σ.length) :
    ∃ l ns σ', RArg C lt P ρ cb σ m e l ns σ' ∧ read σ' l = some v := by
  by_cases hb : m = .cref ∧ ∃ y, e = .var y
  · obtain ⟨rfl, y, rfl⟩ := hb
    obtain ⟨σ', hrun⟩ := hr (cb := cb) hh hl
    cases hrun with
    | R_Var hy hrd => exact ⟨_, _, _, .bind hy hrd, hrd⟩
  · obtain ⟨σ', hrun⟩ := hr (cb := cb) hh hl
    refine ⟨_, _, _, .copy (fun hm y hy => hb ⟨hm, y, hy⟩) hrun, read_new⟩

/-- The arguments, in any order of their places. -/
theorem args_build {η : Env S} {es : List (Expr S)} {vs : List (Value S)} (ps : List (Param S))
    (hr : ∀ (j : Nat) (e : Expr S) (v : Value S), es[j]? = some e → vs[j]? = some v → CanRun C lt P η e v)
    (hlen : vs.length = es.length) {ρ : Frame} {cb : Nat} :
    ∀ (js : List Nat), (∀ j ∈ js, j < es.length) → ∀ (σ : Store S), Holds ρ σ η → Live ρ σ.length →
      ∃ out ns σ', RArgs C lt P ρ cb σ ps es js out ns σ' ∧
        ∀ p ∈ out, ∃ hj : p.1 < vs.length, read σ' p.2 = some vs[p.1]
  | [], _, σ, _, _ => ⟨[], [], σ, .nil, fun _ h => nomatch h⟩
  | j :: js, hjs, σ, hh, hl => by
    have hj := hjs j (List.mem_cons_self ..)
    have hj' : j < vs.length := by omega
    obtain ⟨l, ns₁, σ₁, ha, hrd⟩ := arg_build (hr j es[j] vs[j] (List.getElem?_eq_getElem hj)
      (List.getElem?_eq_getElem hj')) (modeAt ps j) (cb := cb) hh hl
    have p1 := (rarg_prefix ha).1
    obtain ⟨out, ns, σ', hs, hv⟩ := args_build ps hr hlen js (fun j h => hjs j (List.mem_cons_of_mem _ h))
      σ₁ (holds_prefix hh hl p1) (live_mono hl p1.length_le)
    refine ⟨(j, l) :: out, ns₁ ++ ns, σ', .cons (List.getElem?_eq_getElem hj) ha hs, ?_⟩
    intro p hp
    rcases List.mem_cons.1 hp with rfl | hp
    · refine ⟨hj', ?_⟩
      have hl1 := rarg_lt hl ha
      rw [read_prefix (rargs_prefix hs).1 hl1]; exact hrd
    · exact hv p hp

theorem holds_get {ρ : Frame} {σ : Store S} {η : Env S} {x : Name} {v : Value S}
    (hh : Holds ρ σ η) (hx : η.lookup x = some v) : ∃ l, ρ.lookup x = some l ∧ read σ l = some v := by
  have := hh x
  rw [hx] at this
  cases e : ρ.lookup x with
  | none => rw [e] at this; cases this
  | some l => rw [e] at this; exact ⟨l, rfl, this.symm⟩

theorem holds_loop {ρ : Frame} {σ : Store S} {η : Env S} {i x : Name} {ai k : Nat} {w : Value S}
    (hH : Holds ρ σ ((x, w) :: η)) (hidx : read σ (ai, []) = some (.atom (S.index k))) :
    Holds ((i, (ai, [])) :: ρ) σ ((i, .atom (S.index k)) :: (x, w) :: η) := by
  intro z
  by_cases e : z = i
  · subst e; rw [lookup_eq, lookup_eq]; exact hidx.symm
  · rw [lookup_ne _ _ e, lookup_ne _ _ e]; exact hH z

theorem live_loop {ρ : Frame} {i : Name} {ai L : Nat} (hL : Live ρ ai) (hai : ai < L) :
    Live ((i, (ai, [])) :: ρ) L := by
  intro z l hz
  by_cases e : z = i
  · subst e; rw [lookup_eq] at hz; cases hz; exact hai
  · rw [lookup_ne _ _ e] at hz; exact Nat.lt_trans (hL z l hz) hai

theorem writable_push {ro : List Name} {ρ : Frame} {cb L : Nat} (x : Name) (h : Writable ro ρ cb)
    (hcb : cb ≤ L) : Writable (ro.filter (· ≠ x)) ((x, (L, [])) :: ρ) cb := by
  intro z hz l hl
  by_cases e : z = x
  · subst e; rw [lookup_eq] at hl; cases hl; exact ⟨rfl, hcb⟩
  · rw [lookup_ne _ _ e] at hl
    exact h z (fun hm => hz (List.mem_filter.2 ⟨hm, by simpa using e⟩)) l hl

theorem callee_holds' {η : Env S} {es : List (Expr S)} {L : Nat} {σ σ' : Store S}
    {js : List Nat} {out : List (Nat × Loc)} {vs : List (Value S)}
    (hA : ArgsOut P η es L σ σ' js out) (hjs : ∀ j, j < es.length → j ∈ js)
    (hval : ∀ p ∈ out, ∃ hj : p.1 < vs.length, read σ' p.2 = some vs[p.1])
    (hlen : vs.length = es.length) (ps : List (Param S)) (R : Env S) (R' : Frame)
    (hR : Holds R' σ' R) : Holds (frameOf ps es.length out ++ R') σ' (bindParams ps vs ++ R) := by
  have hg := locs_get hA es.length hjs
  have hl : (locsOf out es.length).length = es.length := by simp [locsOf]
  refine zip_holds _ vs _ (by rw [hl, hlen]) ?_ R R' hR
  intro j hj
  obtain ⟨hv, h⟩ := hval _ (hg j hj)
  exact ⟨hv, h⟩

theorem callee_writable {η : Env S} {es : List (Expr S)} {L : Nat} {σ σ' : Store S}
    {js : List Nat} {out : List (Nat × Loc)} (hA : ArgsOut P η es L σ σ' js out)
    (hjs : ∀ j, j < es.length → j ∈ js) (ps : List (Param S))
    (hcopy : ∀ p ∈ out, modeAt ps p.1 ≠ .cref → σ.length ≤ p.2.1 ∧ p.2.2 = [])
    {cb : Nat} (hcb : cb ≤ σ.length) (R' : Frame) (ro' : List Name)
    (hR' : ∀ z l, R'.lookup z = some l → z ∈ ro') :
    Writable (readOnly ps ++ ro') (frameOf ps es.length out ++ R') cb := by
  intro z hz l hl
  rcases lookup_append_some hl with h | ⟨_, h⟩
  · obtain ⟨j, hk, hj, hn, hl', _⟩ := frameOf_lookup h
    have hm := locs_get hA es.length hjs j hj
    rw [hl'] at hm
    have hmode : ps[j].mode = .val := by
      by_cases hne : ps[j].mode = .val
      · exact hne
      exfalso
      apply hz
      apply List.mem_append_left
      simp only [readOnly, List.mem_map, List.mem_filter]
      exact ⟨ps[j], ⟨List.getElem_mem hk, by simpa using hne⟩, hn⟩
    have hma : modeAt ps j ≠ .cref := by
      simp [modeAt, List.getElem?_eq_getElem hk, hmode]
    have := hcopy _ hm hma
    exact ⟨this.2, Nat.le_trans hcb this.1⟩
  · exact absurd (List.mem_append_right _ (hR' z l h)) hz

theorem fields_names {fs : List (Ty S × Name)} {l : Loc} :
    ∀ z l', (fieldFrame fs l).lookup z = some l' → z ∈ fs.map Prod.snd := by
  intro z l' h
  obtain ⟨j, hk, _, h1, _, _⟩ := lookup_zip_some _ _ z l' h
  rw [← h1]; exact List.getElem_mem hk

theorem rlist_build {η : Env S} {ρ : Frame} {cb : Nat} :
    ∀ (es : List (Expr S)) (vs : List (Value S)),
      (∀ (j : Nat) (e : Expr S) (v : Value S), es[j]? = some e → vs[j]? = some v → CanRun C lt P η e v) →
      vs.length = es.length → ∀ (σ : Store S), Holds ρ σ η → Live ρ σ.length →
      ∃ σ', RList C lt P ρ cb σ es vs σ'
  | [], [], _, _, σ, _, _ => ⟨σ, .nil⟩
  | [], _ :: _, _, h, _, _, _ => by simp at h
  | _ :: _, [], _, h, _, _, _ => by simp at h
  | e :: es, v :: vs, hr, hlen, σ, hh, hl => by
    obtain ⟨σ₁, r⟩ := hr 0 e v rfl rfl (cb := cb) hh hl
    have p := run_prefix r
    obtain ⟨σ₂, rs⟩ := rlist_build es vs (fun j e' v' h1 h2 => hr (j + 1) e' v' (by simpa using h1)
      (by simpa using h2)) (by simpa using hlen) σ₁ (holds_prefix hh hl p) (live_mono hl p.length_le)
    exact ⟨σ₂, .cons r rs⟩

/-- The loop, from its `k`th test on. -/
theorem loop_build {i n x : Name} {s : Step S} {ρ : Frame} {cb ai a : Nat} {η : Env S} {c : S.V}
    {w : Nat → Value S} (hlt : Counter S lt) (hnx : n ≠ x) (hni : n ≠ i)
    (hηn : η.lookup n = some (.atom c)) (hxa : ρ.lookup x = some (a, [])) (hcb : cb ≤ a)
    (hS : Sep ρ cb) (hL : Live ρ ai)
    (hst : ∀ k, k < S.count c → ∀ (σ : Store S),
      Holds ((i, (ai, [])) :: ρ) σ ((i, .atom (S.index k)) :: (x, w k) :: η) →
      Live ((i, (ai, [])) :: ρ) σ.length →
      RStep C lt P ((i, (ai, [])) :: ρ) cb σ s (σ.set a (some (w (k + 1))))) :
    ∀ (m k : Nat) (σ : Store S), k + m = S.count c → Holds ρ σ ((x, w k) :: η) → ai < σ.length →
      read σ (ai, []) = some (.atom (S.index k)) →
      ∃ σ', RLoop C lt P ((i, (ai, [])) :: ρ) cb ai n s σ σ' ∧ Holds ρ σ' ((x, w (S.count c)) :: η) := by
  intro m
  induction m with
  | zero =>
    intro k σ hk hH hai hidx
    have hn := hH n
    rw [lookup_ne _ _ hnx] at hn
    obtain ⟨ln, hln, hrd⟩ := holds_get (η := (x, w k) :: η) hH (by rw [lookup_ne _ _ hnx]; exact hηn)
    have hf : lt (S.index k) c = false := by
      cases e : lt (S.index k) c with
      | false => rfl
      | true => have := (hlt c k (by omega)).1 e; omega
    refine ⟨σ, .stop (by rw [lookup_ne _ _ hni]; exact hln) hrd hidx hf, ?_⟩
    have : k = S.count c := by omega
    rw [← this]; exact hH
  | succ m ih =>
    intro k σ hk hH hai hidx
    obtain ⟨ln, hln, hrd⟩ := holds_get (η := (x, w k) :: η) hH (by rw [lookup_ne _ _ hnx]; exact hηn)
    have hkc : k < S.count c := by omega
    have ht : lt (S.index k) c = true := (hlt c k (by omega)).2 hkc
    have hstep := hst k hkc σ (holds_loop hH hidx) (live_loop hL hai)
    have ha : a < σ.length := Nat.lt_trans (hL x _ hxa) hai
    have hHn : Holds ρ ((σ.set a (some (w (k + 1)))).set ai (some (.atom (S.inc (S.index k)))))
        ((x, w (k + 1)) :: η) := holds_write hH hxa hcb hS hL ha
    obtain ⟨σ', hr, hf⟩ := ih (k + 1) _ (by omega) hHn (by simpa using hai)
      (by rw [read_set_eq (by simpa using hai)]; rfl)
    exact ⟨σ', .next (by rw [lookup_ne _ _ hni]; exact hln) hrd hidx ht hstep hr, hf⟩

mutual
theorem eval_complete (hP : ∀ d ∈ P, d.Cond ∧ declNamed d) (hlt : Counter S lt) {η : Env S}
    {e : Expr S} {v : Value S} (h : Eval P η e v) :
    ∀ {ρ : Frame} {cb : Nat} {σ : Store S}, Holds ρ σ η → Live ρ σ.length →
      ∃ σ', Run C lt P ρ cb σ e v σ' :=
  match h with
  | .E_Var hx => fun hh _ => by
    obtain ⟨l, hl, hr⟩ := holds_get hh hx
    exact ⟨_, .R_Var hl hr⟩
  | .E_Const => fun _ _ => ⟨_, .R_Const⟩
  | .E_Cid => fun _ _ => ⟨_, .R_Cid⟩
  | .E_Un he e => fun hh hl => by
    obtain ⟨_, r⟩ := eval_complete hP hlt he hh hl
    exact ⟨_, .R_Un r e⟩
  | .E_Op h₁ h₂ e => fun hh hl => by
    obtain ⟨_, r₁⟩ := eval_complete hP hlt h₁ hh hl
    have p := run_prefix r₁
    obtain ⟨_, r₂⟩ := eval_complete hP hlt h₂ (holds_prefix hh hl p) (live_mono hl p.length_le)
    exact ⟨_, .R_Op r₁ r₂ e⟩
  | .E_POp h₁ h₂ e => fun hh hl => by
    obtain ⟨_, r₁⟩ := eval_complete hP hlt h₁ hh hl
    have p := run_prefix r₁
    obtain ⟨_, r₂⟩ := eval_complete hP hlt h₂ (holds_prefix hh hl p) (live_mono hl p.length_le)
    exact ⟨_, .R_POp r₁ r₂ e⟩
  | .E_True h₁ h₂ => fun hh hl => by
    obtain ⟨_, r₁⟩ := eval_complete hP hlt h₁ hh hl
    have p := run_prefix r₁
    obtain ⟨_, r₂⟩ := eval_complete hP hlt h₂ (holds_prefix hh hl p) (live_mono hl p.length_le)
    exact ⟨_, .R_True r₁ r₂⟩
  | .E_False h₁ h₂ => fun hh hl => by
    obtain ⟨_, r₁⟩ := eval_complete hP hlt h₁ hh hl
    have p := run_prefix r₁
    obtain ⟨_, r₂⟩ := eval_complete hP hlt h₂ (holds_prefix hh hl p) (live_mono hl p.length_le)
    exact ⟨_, .R_False r₁ r₂⟩
  | @Eval.E_Call _ _ _ _ _ es _ ps _ _ _ hm hts hargs hb => fun hh hl => by
    have hlen := eargs_length hargs
    obtain ⟨out, ns, σ₁, hra, hval⟩ := args_build ps (eargs_complete hP hlt hargs) hlen (C.order es)
      (fun j hj => List.mem_range.1 ((C.perm es).mem_iff.1 hj)) _ hh hl
    have hA := rargs_sound (fun d hd => (hP d hd).1) hlt hra hh hl (Nat.le_refl _)
    have p1 := (rargs_prefix hra).1
    have hH := callee_holds' hA (perm_mem C es) hval hlen ps [] [] (nil_holds _)
    have hL := callee_live hA (perm_mem C es) ps [] (fun _ _ h => nomatch h)
    have hS := callee_sep hA (perm_mem C es) ps [] (fun _ _ h => nomatch h) (fun _ _ h => nomatch h)
    have hW := callee_writable hA (perm_mem C es) ps (rargs_copy hra) (Nat.le_refl _) [] []
      (fun _ _ h => nomatch h)
    simp only [List.append_nil] at hH hL hS hW
    obtain ⟨_, hb'⟩ := ebody_complete hP hlt hb hH hL hS hW p1.length_le (hP _ hm).1 (hP _ hm).2
    exact ⟨_, .R_Call hm hts hra hb'⟩
  | @Eval.E_Use _ _ _ _ _ es _ _ _ _ _ _ ps _ _ _ hm hi hts hargs hb => fun hh hl => by
    have hlen := eargs_length hargs
    obtain ⟨out, ns, σ₁, hra, hval⟩ := args_build ps (eargs_complete hP hlt hargs) hlen (C.order es)
      (fun j hj => List.mem_range.1 ((C.perm es).mem_iff.1 hj)) _ hh hl
    have hA := rargs_sound (fun d hd => (hP d hd).1) hlt hra hh hl (Nat.le_refl _)
    have p1 := (rargs_prefix hra).1
    have hH := callee_holds' hA (perm_mem C es) hval hlen ps [] [] (nil_holds _)
    have hL := callee_live hA (perm_mem C es) ps [] (fun _ _ h => nomatch h)
    have hS := callee_sep hA (perm_mem C es) ps [] (fun _ _ h => nomatch h) (fun _ _ h => nomatch h)
    have hW := callee_writable hA (perm_mem C es) ps (rargs_copy hra) (Nat.le_refl _) [] []
      (fun _ _ h => nomatch h)
    simp only [List.append_nil] at hH hL hS hW
    obtain ⟨_, hb'⟩ := ebody_complete hP hlt hb hH hL hS hW p1.length_le
      (inst_func_cond hi (hP _ hm).1) (inst_func_named hi (hP _ hm).2)
    exact ⟨_, .R_Use hm hi hts hra hb'⟩
  | @Eval.E_ObjCall _ _ _ _ e es ws fs _ ps _ _ _ he hm hargs hb => fun hh hl => by
    obtain ⟨l, nt, σ₁, hra0, hr0⟩ := arg_build (eval_complete hP hlt he) .cref hh hl
    have p0 := (rarg_prefix hra0).1
    have lt0 := rarg_lt hl hra0
    have hlen := eargs_length hargs
    obtain ⟨out, ns, σ₂, hra, hval⟩ := args_build ps (eargs_complete hP hlt hargs) hlen (C.order es)
      (fun j hj => List.mem_range.1 ((C.perm es).mem_iff.1 hj)) _ (holds_prefix hh hl p0)
      (live_mono hl p0.length_le)
    have hA := rargs_sound (fun d hd => (hP d hd).1) hlt hra (holds_prefix hh hl p0) hl p0.length_le
    have p1 := (rargs_prefix hra).1
    have hrw := hr0; rw [← read_prefix p1 lt0] at hrw
    have hH := callee_holds' hA (perm_mem C es) hval hlen ps _ _ (fields_holds hrw fs)
    have hL := callee_live hA (perm_mem C es) ps (fieldFrame fs l)
      (fields_live (Nat.lt_of_lt_of_le lt0 p1.length_le))
    have hS := callee_sep hA (perm_mem C es) ps (fieldFrame fs l) (fields_live lt0) fields_path
    have hW := callee_writable hA (perm_mem C es) ps (rargs_copy hra) p0.length_le
      (fieldFrame fs l) (fs.map Prod.snd) fields_names
    obtain ⟨_, hb'⟩ := ebody_complete hP hlt hb hH hL hS hW
      (Nat.le_trans p0.length_le p1.length_le) (hP _ hm).1 (hP _ hm).2
    exact ⟨_, .R_ObjCall hra0 hr0 hm hra hb'⟩
  | @Eval.E_ObjUse _ _ _ _ _ e es ws _ _ _ fs _ ps _ _ _ he hm hi hargs hb => fun hh hl => by
    obtain ⟨l, nt, σ₁, hra0, hr0⟩ := arg_build (eval_complete hP hlt he) .cref hh hl
    have p0 := (rarg_prefix hra0).1
    have lt0 := rarg_lt hl hra0
    have hlen := eargs_length hargs
    obtain ⟨out, ns, σ₂, hra, hval⟩ := args_build ps (eargs_complete hP hlt hargs) hlen (C.order es)
      (fun j hj => List.mem_range.1 ((C.perm es).mem_iff.1 hj)) _ (holds_prefix hh hl p0)
      (live_mono hl p0.length_le)
    have hA := rargs_sound (fun d hd => (hP d hd).1) hlt hra (holds_prefix hh hl p0) hl p0.length_le
    have p1 := (rargs_prefix hra).1
    have hrw := hr0; rw [← read_prefix p1 lt0] at hrw
    have hH := callee_holds' hA (perm_mem C es) hval hlen ps _ _ (fields_holds hrw fs)
    have hL := callee_live hA (perm_mem C es) ps (fieldFrame fs l)
      (fields_live (Nat.lt_of_lt_of_le lt0 p1.length_le))
    have hS := callee_sep hA (perm_mem C es) ps (fieldFrame fs l) (fields_live lt0) fields_path
    have hW := callee_writable hA (perm_mem C es) ps (rargs_copy hra) p0.length_le
      (fieldFrame fs l) (fs.map Prod.snd) fields_names
    obtain ⟨_, hb'⟩ := ebody_complete hP hlt hb hH hL hS hW
      (Nat.le_trans p0.length_le p1.length_le) (inst_struct_cond hi (hP _ hm).1)
      (inst_struct_named hi (hP _ hm).2)
    exact ⟨_, .R_ObjUse hra0 hr0 hm hi hra hb'⟩
  | .E_Agg hargs => fun hh hl => by
    obtain ⟨_, r⟩ := rlist_build _ _ (eargs_complete hP hlt hargs) (eargs_length hargs) _ hh hl
    exact ⟨_, .R_Agg r⟩
  | .E_Mem he hh' hm hk hv => fun hh hl => by
    obtain ⟨_, r⟩ := eval_complete hP hlt he hh hl
    exact ⟨_, .R_Mem r hh' hm hk hv⟩
  | .E_Cast he e => fun hh hl => by
    obtain ⟨_, r⟩ := eval_complete hP hlt he hh hl
    exact ⟨_, .R_Cast r e⟩
termination_by structural h

theorem eargs_complete (hP : ∀ d ∈ P, d.Cond ∧ declNamed d) (hlt : Counter S lt) {η : Env S}
    {es : List (Expr S)} {vs : List (Value S)} (h : EArgs P η es vs) :
    ∀ (j : Nat) (e : Expr S) (v : Value S), es[j]? = some e → vs[j]? = some v →
      CanRun C lt P η e v :=
  match h with
  | .nil => fun _ _ _ h₁ _ => by simp at h₁
  | .cons he hs => fun j e v h₁ h₂ => by
    cases j with
    | zero =>
      simp only [List.getElem?_cons_zero, Option.some.injEq] at h₁ h₂
      rw [← h₁, ← h₂]
      exact eval_complete hP hlt he
    | succ j =>
      simp only [List.getElem?_cons_succ] at h₁ h₂
      exact eargs_complete hP hlt hs j e v h₁ h₂
termination_by structural h

theorem estep_complete (hP : ∀ d ∈ P, d.Cond ∧ declNamed d) (hlt : Counter S lt) {η : Env S}
    {s : Step S} {v : Value S} {ρ : Frame} {cb : Nat} {σ : Store S} {x : Name} {a : Nat}
    (h : EStep P η s v) : Holds ρ σ η → Live ρ σ.length →
      Step.Into x s → ρ.lookup x = some (a, []) → cb ≤ a →
      RStep C lt P ρ cb σ s (σ.set a (some v)) :=
  match h with
  | .E_Assign he => fun hh hl hi hx hcb => by
    obtain ⟨_, r⟩ := eval_complete hP hlt he hh hl
    have := RStep.assign r (hi ▸ hx) hcb
    rwa [take_of_prefix (run_prefix r)] at this
  | @EStep.E_StepTrue _ _ _ _ _ e₂ _ y' _ h₀ h₁ => fun hh hl hi hx hcb => by
    obtain ⟨_, r₀⟩ := eval_complete hP hlt h₀ hh hl
    have e0 := take_of_prefix (run_prefix r₀)
    obtain ⟨_, r₁⟩ := eval_complete hP hlt h₁ (ρ := ρ) (cb := cb) (σ := σ) hh hl
    rw [← e0] at r₁
    have p1 := run_prefix r₁
    rw [e0] at p1
    have := RStep.iteT (y := y') (e₂ := e₂) r₀ r₁ (hi.1 ▸ hx) hcb
    rwa [take_of_prefix p1] at this
  | @EStep.E_StepFalse _ _ _ _ e₁ _ x' _ _ h₀ h₂ => fun hh hl hi hx hcb => by
    obtain ⟨_, r₀⟩ := eval_complete hP hlt h₀ hh hl
    have e0 := take_of_prefix (run_prefix r₀)
    obtain ⟨_, r₂⟩ := eval_complete hP hlt h₂ (ρ := ρ) (cb := cb) (σ := σ) hh hl
    rw [← e0] at r₂
    have p1 := run_prefix r₂
    rw [e0] at p1
    have := RStep.iteF (x := x') (e₁ := e₁) r₀ r₂ (hi.2 ▸ hx) hcb
    rwa [take_of_prefix p1] at this
termination_by structural h

theorem ebody_complete (hP : ∀ d ∈ P, d.Cond ∧ declNamed d) (hlt : Counter S lt) {η : Env S}
    {B : Body S} {v : Value S} {ρ : Frame} {cb : Nat} {σ : Store S} {ro : List Name}
    (h : EBody P η B v) :
    Holds ρ σ η → Live ρ σ.length → Sep ρ cb → Writable ro ρ cb → cb ≤ σ.length → B.Cond ro →
      bodyNamed B → ∃ σ', RBody C lt P ρ cb σ B v σ' :=
  match h with
  | @EBody.E_Decl _ _ _ _ x _ _ v _ he hb => fun hh hl hS hW hcb hc hn => by
    obtain ⟨_, r⟩ := eval_complete hP hlt he hh hl
    obtain ⟨_, b⟩ := ebody_complete hP hlt hb (holds_push x v hh hl) (by simpa using live_push x hl)
      (sep_push x hS hl) (writable_push x hW hcb) (by simp; omega) hc.2 hn
    exact ⟨_, .R_Decl r (by rw [take_of_prefix (run_prefix r)]; exact b)⟩
  | .E_Return he => fun hh hl _ _ _ _ _ => by
    obtain ⟨_, r⟩ := eval_complete hP hlt he hh hl
    exact ⟨_, .R_Return r⟩
  | .E_BranchTrue h₀ h₁ => fun hh hl _ _ _ _ _ => by
    obtain ⟨_, r₀⟩ := eval_complete hP hlt h₀ hh hl
    have e0 := take_of_prefix (run_prefix r₀)
    obtain ⟨_, r₁⟩ := eval_complete hP hlt h₁ (ρ := ρ) (cb := cb) (σ := σ) hh hl
    rw [← e0] at r₁
    exact ⟨_, .R_BranchTrue r₀ r₁⟩
  | .E_BranchFalse h₀ h₂ => fun hh hl _ _ _ _ _ => by
    obtain ⟨_, r₀⟩ := eval_complete hP hlt h₀ hh hl
    have e0 := take_of_prefix (run_prefix r₀)
    obtain ⟨_, r₂⟩ := eval_complete hP hlt h₂ (ρ := ρ) (cb := cb) (σ := σ) hh hl
    rw [← e0] at r₂
    exact ⟨_, .R_BranchFalse r₀ r₂⟩
  | @EBody.E_Loop _ _ _ i n x s c w _ hηn hx0 hs hv => fun hh hl hS hW _ hc hn => by
    obtain ⟨hxro, hnx, hni, hix, _⟩ := hc
    have hinto : Step.Into x s := hn
    obtain ⟨lx, hlx, hrx⟩ := holds_get hh hx0
    obtain ⟨hpath, hcb⟩ := hW x hxro lx hlx
    obtain ⟨a, p⟩ := lx
    simp only at hpath hcb
    subst hpath
    have p0 : σ <+: σ ++ [some (.atom S.zero)] := List.prefix_append _ _
    have hH0 : Holds ρ (σ ++ [some (.atom S.zero)]) ((x, w 0) :: η) := by
      intro z
      by_cases e : z = x
      · subst e; rw [lookup_eq, ← hx0]; exact holds_prefix hh hl p0 z
      · rw [lookup_ne _ _ e]; exact holds_prefix hh hl p0 z
    have hst : ∀ k, k < S.count c → ∀ (σ' : Store S),
        Holds ((i, (σ.length, [])) :: ρ) σ' ((i, .atom (S.index k)) :: (x, w k) :: η) →
        Live ((i, (σ.length, [])) :: ρ) σ'.length →
        RStep C lt P ((i, (σ.length, [])) :: ρ) cb σ' s (σ'.set a (some (w (k + 1)))) :=
      fun k hk σ' hH' hL' => estep_complete hP hlt (hs k hk) hH' hL' hinto
        (by rw [lookup_ne _ _ (Ne.symm hix)]; exact hlx) hcb
    obtain ⟨σ₁, hRL, hHf⟩ := loop_build hlt hnx hni hηn hlx hcb hS hl hst (S.count c) 0
      (σ ++ [some (.atom S.zero)]) (by omega) hH0 (by simp) read_new
    obtain ⟨l', hl', hr'⟩ := holds_get hHf (lookup_eq x _ η)
    exact ⟨_, .R_Loop hinto hRL hl' (by rw [hv]; exact hr')⟩
termination_by structural h
end

end Complete

/-! ## The theorems -/

section Main
variable {lt : S.V → S.V → Bool} {P : List (Decl S)}

theorem live_nil (L : Nat) : Live ([] : Frame) L := fun _ _ h => nomatch h

/-- **The machine and `Eval` agree**, at every choice, from any frame and
store that hold the environment. -/
theorem run_iff (C : Choice S) (hP : ∀ d ∈ P, d.Cond ∧ declNamed d) (hlt : Counter S lt)
    {ρ : Frame} {cb : Nat} {σ : Store S} {η : Env S} (hh : Holds ρ σ η) (hl : Live ρ σ.length)
    (e : Expr S) (v : Value S) : Eval P η e v ↔ ∃ σ', Run C lt P ρ cb σ e v σ' :=
  ⟨fun h => eval_complete hP hlt h hh hl,
   fun ⟨_, r⟩ => run_sound (fun d hd => (hP d hd).1) hlt r hh hl⟩

/-- **The machine and `Eval` agree on a test** (an expression in the empty
frame and the empty store), at every choice. -/
theorem machine_eval (C : Choice S) (hP : ∀ d ∈ P, d.Cond ∧ declNamed d) (hlt : Counter S lt)
    (e : Expr S) (v : Value S) : Eval P [] e v ↔ ∃ σ', Run C lt P [] 0 [] e v σ' :=
  run_iff C hP hlt (nil_holds []) (live_nil 0) e v

/-- **In an admitted program**, among any of its declarations (the ones
before a test, say). -/
theorem machine_admitted (C : Choice S) {p : Program S} {R : Ranking p.decls}
    (had : p.admitted R)
    (hsub : ∀ d ∈ P, d ∈ p.decls) (hlt : Counter S lt) (e : Expr S) (v : Value S) :
    Eval P [] e v ↔ ∃ σ', Run C lt P [] 0 [] e v σ' :=
  machine_eval C (fun d hd => admitted_conds had d (hsub d hd)) hlt e v

end Main

namespace Machine
variable {lt : S.V → S.V → Bool} {P : List (Decl S)}

/-- **The arguments may be run in any order**, and with either lifetime:
two choices give the same values. -/
theorem args_any_order (C C' : Choice S) (hP : ∀ d ∈ P, d.Cond ∧ declNamed d)
    (hlt : Counter S lt) {ρ : Frame} {cb : Nat} {σ : Store S} {η : Env S} (hh : Holds ρ σ η)
    (hl : Live ρ σ.length) (e : Expr S) (v : Value S) :
    (∃ σ', Run C lt P ρ cb σ e v σ') ↔ (∃ σ', Run C' lt P ρ cb σ e v σ') :=
  (run_iff C hP hlt hh hl e v).symm.trans (run_iff C' hP hlt hh hl e v)

end Machine

namespace Temp
variable {lt : S.V → S.V → Bool} {P : List (Decl S)}

/-- **Releasing at the return or at the end of the full-expression cannot be
observed**: at the end of a full-expression (the store cut back to where it
started) the value and the store are the same at every choice. -/
theorem full_iff (C C' : Choice S) (hP : ∀ d ∈ P, d.Cond ∧ declNamed d)
    (hlt : Counter S lt) {ρ : Frame} {cb : Nat} {σ : Store S} {η : Env S} (hh : Holds ρ σ η)
    (hl : Live ρ σ.length) (e : Expr S) (v : Value S) :
    (∃ σ', Run C lt P ρ cb σ e v σ' ∧ σ'.take σ.length = σ) ↔
      (∃ σ', Run C' lt P ρ cb σ e v σ' ∧ σ'.take σ.length = σ) := by
  have key : ∀ C₀ : Choice S, (∃ σ', Run C₀ lt P ρ cb σ e v σ' ∧ σ'.take σ.length = σ) ↔
      ∃ σ', Run C₀ lt P ρ cb σ e v σ' :=
    fun _ => ⟨fun ⟨σ', r, _⟩ => ⟨σ', r⟩, fun ⟨σ', r⟩ => ⟨σ', r, take_of_prefix (run_prefix r)⟩⟩
  rw [key, key]
  exact Machine.args_any_order C C' hP hlt hh hl e v

end Temp

namespace Record
variable {C : Choice S} {lt : S.V → S.V → Bool} {P : List (Decl S)}

/-- **Reading a field of a variable** reads the object of the variable and
takes its component; that component is the value at the subobject's
location, and the store is unchanged. -/
theorem field_read {ρ : Frame} {cb : Nat} {σ σ' : Store S} {τ : Ty S} {y f : Name} {v : Value S} :
    Run C lt P ρ cb σ (.mem τ (.var y) f) v σ' ↔
      σ' = σ ∧ ∃ l ws O h fs c k, ρ.lookup y = some l ∧ read σ l = some (.tuple ws) ∧
        τ.head = some O ∧ Decl.struct h O fs c ∈ P ∧ fieldIdx fs f = some k ∧ ws[k]? = some v ∧
        read σ (l.1, l.2 ++ [k]) = some v := by
  constructor
  · intro r
    cases r with
    | R_Mem hr hO hm hk hv =>
      cases hr with
      | R_Var hy hrd =>
        refine ⟨rfl, _, _, _, _, _, _, _, hy, hrd, hO, hm, hk, hv, ?_⟩
        rw [read_snoc, show (((_ : Loc).1, (_ : Loc).2) : Loc) = _ from rfl, hrd]; exact hv
  · rintro ⟨rfl, l, ws, O, h, fs, c, k, hy, hrd, hO, hm, hk, hv, _⟩
    exact .R_Mem (.R_Var hy hrd) hO hm hk hv

end Record

namespace Count

/-- The standard's `<` at `size_t` in `S4`: `BitVec.ult`. -/
def ltSize (a b : S4.V) : Bool := decide (Four.binFn .lt a b = .bool true)

theorem index_size (k : Nat) : S4.index k = .size (BitVec.ofNat 64 k) := by
  induction k with
  | zero => rfl
  | succ k ih =>
    show Four.inc (S4.index k) = _
    rw [ih]
    simp only [Four.inc, Four.V.size.injEq]
    apply BitVec.eq_of_toNat_eq
    simp [BitVec.toNat_add, BitVec.toNat_ofNat, Nat.add_mod]

/-- **The counted loop over `size_t` runs `count n` times**: `ltSize` is a
counter, from the standard's own `<`, `++` and `0`. -/
theorem counter : Counter S4 ltSize := by
  intro c k hk
  cases c with
  | size x =>
    have hx : x.toNat < 2 ^ 64 := x.isLt
    have hc : S4.count (.size x) = x.toNat := rfl
    rw [hc] at hk ⊢
    rw [index_size]
    simp only [ltSize, Four.binFn, Four.V.bool.injEq, decide_eq_true_eq, BitVec.ult,
      BitVec.toNat_ofNat]
    rw [Nat.mod_eq_of_lt (by omega)]
  | byte x =>
    have : k = 0 := by simpa [S4, Four.count] using hk
    subst this
    rw [index_size]
    simp [ltSize, Four.binFn, Four.count]
  | uint x =>
    have : k = 0 := by simpa [S4, Four.count] using hk
    subst this
    rw [index_size]
    simp [ltSize, Four.binFn, Four.count]
  | bool b =>
    have : k = 0 := by simpa [S4, Four.count] using hk
    subst this
    rw [index_size]
    simp [ltSize, Four.binFn, Four.count]
  | ull x =>
    have : k = 0 := by simpa [S4, Four.count] using hk
    subst this
    rw [index_size]
    simp [ltSize, Four.binFn, Four.count]
  | int x =>
    have : k = 0 := by simpa [S4, Four.count] using hk
    subst this
    rw [index_size]
    simp [ltSize, Four.binFn, Four.count]

end Count

namespace Listings
open Jlt.Featherweight.Listings

/-- A choice: the arguments left to right, the lifetimes as given. -/
def leftToRight (par tmp : Bool) : Choice S where
  order es := List.range es.length
  perm _ := List.Perm.refl _
  parLate := par
  tmpLate := tmp

/-- **Listing 3 on the machine**: at every choice, `gcd(a, b)` runs to the
greatest common divisor. -/
theorem gcd_machine (C : Choice S4) (a b : BitVec 32) :
    ∃ g σ', g.toNat = Nat.gcd a.toNat b.toNat ∧
      Run C Count.ltSize decls3 [] 0 []
        (.call "gcd" [tUint, tUint] [.const (.uint a), .const (.uint b)]) (.atom (.uint g)) σ' := by
  obtain ⟨g, hg, he⟩ := gcd_eq [] a b
  obtain ⟨σ', r⟩ := (machine_admitted C listing3_admitted
    (fun d hd => by rw [show listing3.decls = decls3 from rfl]; exact hd) Count.counter _ _).1 he
  exact ⟨g, σ', hg, r⟩

end Listings

end Jlt.Featherweight.Objects
