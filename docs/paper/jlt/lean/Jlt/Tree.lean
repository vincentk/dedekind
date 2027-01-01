import Jlt.Bound
import Jlt.Criteria

/-!
# Structural recursion over a tree spelled by a type

```cpp
struct X { constexpr unsigned operator()(unsigned x) const { return x; } };
template <typename T>
  requires requires (T f, unsigned x) { { f(x) } -> std::same_as<unsigned>; }
struct Not { T t; constexpr unsigned operator()(unsigned x) const { return ~t(x); } };
template <typename A, typename B>
  requires requires (A a, unsigned x) { { a(x) } -> std::same_as<unsigned>; }
        && requires (B b, unsigned x) { { b(x) } -> std::same_as<unsigned>; }
struct Meet { A l; B r;
  constexpr unsigned operator()(unsigned x) const { return l(x) & r(x); } };
template <typename A, typename B>
  requires requires (A a, unsigned x) { { a(x) } -> std::same_as<unsigned>; }
        && requires (B b, unsigned x) { { b(x) } -> std::same_as<unsigned>; }
struct Join { A l; B r;
  constexpr unsigned operator()(unsigned x) const { return ~(~l(x) & ~r(x)); } };
static_assert(Join<Meet<X, Not<X>>, X>{Meet<X, Not<X>>{X{}, Not<X>{X{}}}, X{}}(5u) == 5u);
```
A lattice term `t` over one variable (`Lat`) is spelled by a type `ty t`
and an object `val t`; the call operator of `ty t` folds `t` (`Lat.eval`).
The signature of the listings has no `|`: the call operator of `Join` computes `a | b` as
`~(~a & ~b)`.  For every `t` and `x`, the program of the four declarations
and the test at `t`, `x` is admitted (`tree_admitted`), the call evaluates to
`Lat.eval t x` and to nothing else (`tree_eval`), every derivation of it has
call depth `t.height + 1` (`tree_depth`), and its image in the target evaluates
to the same value and to nothing else (`tree_agreement`). -/

set_option autoImplicit false

namespace Jlt.Featherweight

namespace Listings
open Four

/-- Lattice terms over one variable. -/
inductive Lat where
  | x
  | not (a : Lat)
  | meet (a b : Lat)
  | join (a b : Lat)

/-- The fold: the value of a term at `v`. -/
def Lat.eval : Lat → BitVec 32 → BitVec 32
  | .x, v => v
  | .not a, v => ~~~(a.eval v)
  | .meet a b, v => a.eval v &&& b.eval v
  | .join a b, v => a.eval v ||| b.eval v

def Lat.height : Lat → Nat
  | .x => 0
  | .not a => a.height + 1
  | .meet a b => max a.height b.height + 1
  | .join a b => max a.height b.height + 1

/-- `requires (α f, unsigned x) { { f(x) } -> same_as<unsigned>; }` -/
def reqOf (α f : Name) : Constr S4 :=
  .requires [val (tv α) f, val tUint "x"] [⟨.ocall (tv α) (var f) [var "x"], .sameAs, tUint⟩]

/-- `y(x)` at a field `y` of type `α`. -/
abbrev oc (α y : Name) : Expr S4 := .ocall (tv α) (var y) [var "x"]

def xD : Decl S4 := .struct none "X" [] (some ⟨tUint, [val tUint "x"], .ret (var "x")⟩)

def notD : Decl S4 :=
  .struct (some ⟨["T"], [reqOf "T" "f"]⟩) "Not" [(tv "T", "t")]
    (some ⟨tUint, [val tUint "x"], .ret (.un .compl (oc "T" "t"))⟩)

def meetD : Decl S4 :=
  .struct (some ⟨["A", "B"], [reqOf "A" "a", reqOf "B" "b"]⟩) "Meet" [(tv "A", "l"), (tv "B", "r")]
    (some ⟨tUint, [val tUint "x"], .ret (.bin .band (oc "A" "l") (oc "B" "r"))⟩)

def joinD : Decl S4 :=
  .struct (some ⟨["A", "B"], [reqOf "A" "a", reqOf "B" "b"]⟩) "Join" [(tv "A", "l"), (tv "B", "r")]
    (some ⟨tUint, [val tUint "x"],
      .ret (.un .compl (.bin .band (.un .compl (oc "A" "l")) (.un .compl (oc "B" "r"))))⟩)

/-- The type that spells a term. -/
def Lat.ty : Lat → Ty S4
  | .x => .str "X"
  | .not a => .app "Not" [a.ty]
  | .meet a b => .app "Meet" [a.ty, b.ty]
  | .join a b => .app "Join" [a.ty, b.ty]

/-- The object of that type. -/
def Lat.val : Lat → Expr S4
  | .x => .agg (.str "X") []
  | .not a => .agg (.app "Not" [a.ty]) [a.val]
  | .meet a b => .agg (.app "Meet" [a.ty, b.ty]) [a.val, b.val]
  | .join a b => .agg (.app "Join" [a.ty, b.ty]) [a.val, b.val]

/-- The value of that object. -/
def Lat.obj : Lat → Value S4
  | .x => .tuple []
  | .not a => .tuple [a.obj]
  | .meet a b => .tuple [a.obj, b.obj]
  | .join a b => .tuple [a.obj, b.obj]

/-- `ty t{val t}(x)` -/
def treeCall (t : Lat) (v : BitVec 32) : Expr S4 := .ocall t.ty t.val [.const (.uint v)]

/-- `static_assert(ty t{val t}(x) == c);`, `c` the fold. -/
def treeTest (t : Lat) (v : BitVec 32) : Test S4 := eq (treeCall t v) (.const (.uint (t.eval v)))

abbrev treeDecls : List (Decl S4) := [xD, notD, meetD, joinD]

abbrev treeProg (t : Lat) (v : BitVec 32) : Program S4 :=
  ⟨[.decl xD, .decl notD, .decl meetD, .decl joinD, .test (treeTest t v)]⟩

/-! ### Typing -/

theorem tree_call_typed : ∀ (t : Lat) (Γ : Ctx S4) (e a : Expr S4),
    Typed treeDecls [] Γ e t.ty → Typed treeDecls [] Γ a tUint →
    Typed treeDecls [] Γ (.ocall t.ty e [a]) tUint
  | .x, _, _, _, he, ha =>
    Typed.T_Obj (fs := []) (ps := [val tUint "x"]) (B := .ret (var "x")) he (List.Mem.head _)
      (.cons ha .nil)
  | .not t, _, _, _, he, ha =>
    Typed.T_ObjUse (σs := [t.ty]) he (.tail _ (.head _)) rfl
      (.cons (.Q_Req (.cons (tree_call_typed t _ (var "f") (var "x") (.T_Var rfl) (.T_Var rfl))
        .nil)) .nil)
      (.cons ha .nil) rfl
  | .meet a b, _, _, _, he, ha =>
    Typed.T_ObjUse (σs := [a.ty, b.ty]) he (.tail _ (.tail _ (.head _))) rfl
      (.cons (.Q_Req (.cons (tree_call_typed a _ (var "a") (var "x") (.T_Var rfl) (.T_Var rfl))
        .nil))
        (.cons (.Q_Req (.cons (tree_call_typed b _ (var "b") (var "x") (.T_Var rfl) (.T_Var rfl))
          .nil)) .nil))
      (.cons ha .nil) rfl
  | .join a b, _, _, _, he, ha =>
    Typed.T_ObjUse (σs := [a.ty, b.ty]) he (.tail _ (.tail _ (.tail _ (.head _)))) rfl
      (.cons (.Q_Req (.cons (tree_call_typed a _ (var "a") (var "x") (.T_Var rfl) (.T_Var rfl))
        .nil))
        (.cons (.Q_Req (.cons (tree_call_typed b _ (var "b") (var "x") (.T_Var rfl) (.T_Var rfl))
          .nil)) .nil))
      (.cons ha .nil) rfl

theorem tree_ty_ok : ∀ t : Lat, TyOK treeDecls [] t.ty
  | .x => TyOK.str (List.Mem.head _)
  | .not a => TyOK.app (by mem) rfl (fa_cons (tree_ty_ok a) fa_nil)
  | .meet a b => TyOK.app (by mem) rfl (fa_cons (tree_ty_ok a) (fa_cons (tree_ty_ok b) fa_nil))
  | .join a b => TyOK.app (by mem) rfl (fa_cons (tree_ty_ok a) (fa_cons (tree_ty_ok b) fa_nil))

theorem tree_val_typed : ∀ (t : Lat) (Γ : Ctx S4), Typed treeDecls [] Γ t.val t.ty
  | .x, _ => Typed.T_Agg (by mem) .nil
  | .not a, Γ => Typed.T_AggUse (.tail _ (.head _)) rfl (fa_cons ⟨[], tree_ty_ok a⟩ fa_nil)
      (.cons (.Q_Req (.cons (tree_call_typed a _ (var "f") (var "x") (.T_Var rfl) (.T_Var rfl))
        .nil)) .nil)
      (.cons (tree_val_typed a Γ) .nil)
  | .meet a b, Γ => Typed.T_AggUse (.tail _ (.tail _ (.head _))) rfl
      (fa_cons ⟨[], tree_ty_ok a⟩ (fa_cons ⟨[], tree_ty_ok b⟩ fa_nil))
      (.cons (.Q_Req (.cons (tree_call_typed a _ (var "a") (var "x") (.T_Var rfl) (.T_Var rfl))
        .nil))
        (.cons (.Q_Req (.cons (tree_call_typed b _ (var "b") (var "x") (.T_Var rfl) (.T_Var rfl))
          .nil)) .nil))
      (.cons (tree_val_typed a Γ) (.cons (tree_val_typed b Γ) .nil))
  | .join a b, Γ => Typed.T_AggUse (.tail _ (.tail _ (.tail _ (.head _)))) rfl
      (fa_cons ⟨[], tree_ty_ok a⟩ (fa_cons ⟨[], tree_ty_ok b⟩ fa_nil))
      (.cons (.Q_Req (.cons (tree_call_typed a _ (var "a") (var "x") (.T_Var rfl) (.T_Var rfl))
        .nil))
        (.cons (.Q_Req (.cons (tree_call_typed b _ (var "b") (var "x") (.T_Var rfl) (.T_Var rfl))
          .nil)) .nil))
      (.cons (tree_val_typed a Γ) (.cons (tree_val_typed b Γ) .nil))

/-- A field `y : α` called at `x`, by T-Req under `reqOf α f`, the `k`th of `Δ`. -/
theorem oc_req {P : List (Decl S4)} {Δ : List (Constr S4)} {Γ : Ctx S4} (α f y : Name)
    (hf : "x" ≠ f) (hΔ : reqOf α f ∈ Δ) (hy : Γ.lookup y = some (tv α)) (hx : Γ.lookup "x" = some tUint) :
    Typed P Δ Γ (oc α y) tUint :=
  Typed.T_Req (ps := [val (tv α) f, val tUint "x"])
    (rs := [⟨.ocall (tv α) (var f) [var "x"], .sameAs, tUint⟩]) (es := [var y, var "x"])
    (Names.here hΔ) (List.Mem.head _) (.cons (.T_Var hy) (.cons (.T_Var hx) .nil))
    (by
      have hb : ("x" == f) = false := by simpa using hf
      simp [Expr.substVars, Expr.substVarsL, List.lookup, hb])

theorem tree_ok (t : Lat) (v : BitVec 32) : (treeProg t v).ok := by
  items
  · ft
  · have := oc_req (P := [xD]) (Δ := [reqOf "T" "f"])
      (Γ := ctx [val tUint "x"] ++ fieldCtx [(tv "T", "t")]) "T" "f" "t" (by decide) (by mem) rfl rfl
    ft
  · have h1 := oc_req (P := [xD, notD]) (Δ := [reqOf "A" "a", reqOf "B" "b"])
      (Γ := ctx [val tUint "x"] ++ fieldCtx [(tv "A", "l"), (tv "B", "r")]) "A" "a" "l" (by decide) (by mem) rfl rfl
    have h2 := oc_req (P := [xD, notD]) (Δ := [reqOf "A" "a", reqOf "B" "b"])
      (Γ := ctx [val tUint "x"] ++ fieldCtx [(tv "A", "l"), (tv "B", "r")]) "B" "b" "r" (by decide) (by mem) rfl rfl
    ft
  · have h1 := oc_req (P := [xD, notD, meetD]) (Δ := [reqOf "A" "a", reqOf "B" "b"])
      (Γ := ctx [val tUint "x"] ++ fieldCtx [(tv "A", "l"), (tv "B", "r")]) "A" "a" "l" (by decide) (by mem) rfl rfl
    have h2 := oc_req (P := [xD, notD, meetD]) (Δ := [reqOf "A" "a", reqOf "B" "b"])
      (Γ := ctx [val tUint "x"] ++ fieldCtx [(tv "A", "l"), (tv "B", "r")]) "B" "b" "r" (by decide) (by mem) rfl rfl
    ft
  · unfold TestOK
    exact Typed.T_Op rfl (tree_call_typed t [] _ _ (tree_val_typed t []) (by ft)) (by ft)

/-! ### Admitted -/

theorem tree_val_guarded : ∀ t : Lat, t.val.Guarded []
  | .x => by simp [Lat.val, Expr.Guarded, Expr.GuardedL]
  | .not a => by simpa [Lat.val, Expr.Guarded, Expr.GuardedL] using tree_val_guarded a
  | .meet a b => by
    simpa [Lat.val, Expr.Guarded, Expr.GuardedL] using ⟨tree_val_guarded a, tree_val_guarded b⟩
  | .join a b => by
    simpa [Lat.val, Expr.Guarded, Expr.GuardedL] using ⟨tree_val_guarded a, tree_val_guarded b⟩

theorem tree_val_sat : ∀ t : Lat, t.val.Sat treeDecls
  | .x => by simp [Lat.val, Expr.Sat, Expr.SatL]
  | .not a => by simpa [Lat.val, Expr.Sat, Expr.SatL] using tree_val_sat a
  | .meet a b => by simpa [Lat.val, Expr.Sat, Expr.SatL] using ⟨tree_val_sat a, tree_val_sat b⟩
  | .join a b => by simpa [Lat.val, Expr.Sat, Expr.SatL] using ⟨tree_val_sat a, tree_val_sat b⟩

theorem tree_unique : Unique3 treeDecls := by
  constructor
  · intro h h' O fs fs' c c' h1 h2
    simp only [treeDecls, List.mem_cons, List.not_mem_nil, or_false, xD, notD, meetD, joinD,
      Decl.struct.injEq] at h1 h2
    rcases h1 with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ |
        ⟨rfl, rfl, rfl, rfl⟩ <;>
      rcases h2 with ⟨h2, h2', rfl, rfl⟩ | ⟨h2, h2', rfl, rfl⟩ | ⟨h2, h2', rfl, rfl⟩ |
        ⟨h2, h2', rfl, rfl⟩ <;> simp_all
  · intro αs αs' C Qs Qs' h1
    simp [xD, notD, meetD, joinD] at h1

/-- No function is declared, so clause 2b holds vacuously. -/
theorem tree_coherent : Coherent treeDecls := by
  intro f ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ hp
  rcases hp with ⟨τ, hm, _⟩ | ⟨h, τ₀, ps₀, B₀, σs, τ, hm, _, _⟩ <;>
    simp [xD, notD, meetD, joinD] at hm

theorem oneBest_tree (t : Lat) (v : BitVec 32) : OneBest (funFirst (treeProg t v).decls) := by
  rintro _ _ ⟨⟨d, σs⟩, hm, ⟨_, _, _, rfl, _⟩ | ⟨_, _, _, _, rfl, _⟩⟩ <;>
    simp [Program.decls, Item.decls, xD, notD, meetD, joinD] at hm

theorem oneType_tree : OneType treeDecls := by
  intro f ts τ₁ τ₂ h1 _
  rcases h1 with ⟨_, _, hm, _⟩ | ⟨_, _, _, _, _, _, hm, _⟩ <;> simp [xD, notD, meetD, joinD] at hm

/-- Constraints that are all of the form `reqOf`: each requirement is the call
of an object of a type parameter at `unsigned`, at `unsigned`. -/
theorem oneReq_reqOf {Δ : List (Constr S4)} (hΔ : ∀ Q ∈ Δ, ∃ α f, Q = reqOf α f) :
    OneReq treeDecls Δ := by
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names treeDecls Δ (.requires ps rs) →
      ∃ α f, ps = [val (tv α) f, val tUint "x"] ∧
        rs = [⟨.ocall (tv α) (var f) [var "x"], .sameAs, tUint⟩] := fun hn => by
    have hm := names_closed (L := Δ) (fun Q hQ => hQ) (fun hL _ _ => by
      obtain ⟨_, _, h⟩ := hΔ _ hL; simp [reqOf] at h) hn
    obtain ⟨α, f, h⟩ := hΔ _ hm
    simp only [reqOf, Constr.requires.injEq] at h
    exact ⟨α, f, h⟩
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro ps ps' rs rs' r r' τ τ' hn hr hn' hr' _ _ _ _
    obtain ⟨_, _, rfl, rfl⟩ := key hn
    obtain ⟨_, _, rfl, rfl⟩ := key hn'
    simp at hr hr'
    rw [hr.2, hr'.2]
  · intro ps rs u a τ b₁ b hn hr _ _
    obtain ⟨_, _, rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs o a a' τ b₁ b₂ b hn hr _ _
    obtain ⟨_, _, rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs f ts es τ τ' hn hr _
    obtain ⟨_, _, rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs σ a es τ τ' ts hn hr _ hR
    obtain ⟨_, _, rfl, rfl⟩ := key hn
    simp at hr
    obtain ⟨⟨rfl, -⟩, -⟩ := hr
    rcases hR with ⟨_, _, _, _, h, _⟩ | ⟨_, _, _, _, _, _, _, _, h, _⟩ <;> cases h

theorem oneReq_tree : ∀ d ∈ treeDecls, ∀ h, d.header = some h → OneReq treeDecls h.reqs := by
  intro d hd h hh
  simp only [treeDecls, List.mem_cons, List.not_mem_nil, or_false] at hd
  rcases hd with rfl | rfl | rfl | rfl <;> simp [Decl.header, xD, notD, meetD, joinD] at hh <;>
    subst hh <;> exact oneReq_reqOf (by simp; first | exact ⟨_, _, rfl⟩ | exact ⟨⟨_, _, rfl⟩, ⟨_, _, rfl⟩⟩)

/-- **The program of a term is admitted**, at the ranking `funFirst`, for
every term and every argument. -/
theorem tree_admitted (t : Lat) (v : BitVec 32) :
    (treeProg t v).admitted (funFirst (treeProg t v).decls) := by
  refine ⟨tree_ok t v, ?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl, tree_unique,
    oneBest_tree t v, oneType_tree, oneReq_tree, tree_coherent,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Expr.Guarded, Expr.GuardedL, xD, notD,
      meetD, joinD]
  · simp only [Item.tests]
    refine fa_cons ?_ fa_nil
    simpa [treeTest, treeCall, Expr.Guarded, Expr.GuardedL] using tree_val_guarded t
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, xD, notD, meetD, joinD]
  · simp only [ItemsSat, List.nil_append, List.cons_append]
    refine ⟨by simp [Decl.Sat, Body.Sat, Expr.Sat, xD],
      by simp [Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, notD],
      by simp [Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, meetD],
      by simp [Decl.Sat, Body.Sat, Expr.Sat, Expr.SatL, joinD], ?_, trivial⟩
    simpa [treeTest, treeCall, Expr.Sat, Expr.SatL] using tree_val_sat t
  · simp [Program.decls, Item.decls, Decl.Deducible, xD, notD, meetD, joinD]
  · simp [ItemsReq, Decl.reqCalls, Constr.reqCalls, Decl.fname, xD, notD, meetD, joinD, reqOf]

/-! ### The value is the fold -/

theorem tree_val_eval : ∀ (t : Lat) (η : Env S4), Eval treeDecls η t.val t.obj
  | .x, _ => .E_Agg .nil
  | .not a, η => .E_Agg (.cons (tree_val_eval a η) .nil)
  | .meet a b, η => .E_Agg (.cons (tree_val_eval a η) (.cons (tree_val_eval b η) .nil))
  | .join a b, η => .E_Agg (.cons (tree_val_eval a η) (.cons (tree_val_eval b η) .nil))

theorem not_and_not (a b : BitVec 32) : ~~~(~~~a &&& ~~~b) = a ||| b := by
  ext i; simp

/-- The call of an object of type `ty t` at `x` evaluates to the fold. -/
theorem tree_call_eval : ∀ (t : Lat) {η : Env S4} {e a : Expr S4} {x : BitVec 32},
    Eval treeDecls η e t.obj → Eval treeDecls η a (.atom (.uint x)) →
    Eval treeDecls η (.ocall t.ty e [a]) (.atom (.uint (t.eval x)))
  | .x, _, _, _, _, he, ha =>
    .E_Obj he (List.Mem.head _) (.cons ha .nil) (.E_Return (.E_Var rfl))
  | .not t, _, _, _, x, he, ha =>
    .E_ObjUse he (.tail _ (.head _)) rfl (.cons ha .nil)
      (.E_Return (.E_Un (tree_call_eval t (x := x) (.E_Var rfl) (.E_Var rfl)) rfl))
  | .meet a b, _, _, _, x, he, ha =>
    .E_ObjUse he (.tail _ (.tail _ (.head _))) rfl (.cons ha .nil)
      (.E_Return (.E_Op (tree_call_eval a (x := x) (.E_Var rfl) (.E_Var rfl))
        (tree_call_eval b (x := x) (.E_Var rfl) (.E_Var rfl)) rfl))
  | .join a b, _, _, _, x, he, ha =>
    .E_ObjUse he (.tail _ (.tail _ (.tail _ (.head _)))) rfl (.cons ha .nil)
      (.E_Return (.E_Un (.E_Op (.E_Un (tree_call_eval a (x := x) (.E_Var rfl) (.E_Var rfl)) rfl)
        (.E_Un (tree_call_eval b (x := x) (.E_Var rfl) (.E_Var rfl)) rfl) rfl)
        (by simp only [Lat.eval, ← not_and_not]; rfl)))

theorem tree_call_typed0 (t : Lat) (x : BitVec 32) :
    Typed (treeProg t x).decls [] [] (treeCall t x) tUint :=
  tree_call_typed t [] _ _ (tree_val_typed t []) (by ft)

theorem tree_call_guarded (t : Lat) (x : BitVec 32) : (treeCall t x).Guarded [] := by
  simpa [treeCall, Expr.Guarded, Expr.GuardedL] using tree_val_guarded t

/-- **The call evaluates to the fold, and to nothing else.** -/
theorem tree_eval (t : Lat) (x : BitVec 32) :
    Eval treeDecls [] (treeCall t x) (.atom (.uint (t.eval x))) ∧
      ∀ v, Eval treeDecls [] (treeCall t x) v → v = .atom (.uint (t.eval x)) := by
  have he : Eval treeDecls [] (treeCall t x) (.atom (.uint (t.eval x))) :=
    tree_call_eval t (tree_val_eval t []) .E_Const
  refine ⟨he, fun v hv => ?_⟩
  obtain ⟨w, -, -, hu⟩ := prog3_e (program_hyp (treeProg t x) (tree_admitted t x)) (Δ := [])
    (θ := []) (fun _ h => by cases h) (fun _ h => by cases h) (tree_call_typed0 t x)
    (η := []) (fun _ _ hl => nomatch hl) (tree_call_guarded t x) (gok3_nil _ _ _)
  rw [Expr.subst_nil] at hu
  exact (hu v hv).trans (hu _ he).symm

/-- **The test holds** for every term and every argument. -/
theorem tree_holds (t : Lat) (x : BitVec 32) : (treeProg t x).holds := by
  items
  exact .E_Op (tree_eval t x).1 .E_Const (by simp [binFn])

/-! ### The image in System F -/

/-- **The image of the call evaluates to the fold, and to nothing else**, in
every target, after any images of the four declarations. -/
theorem tree_agreement (T : Target S4) (t : Lat) (x : BitVec 32) {tds : List (Tm S4)}
    (hD : DTrs treeDecls tds) :
    (∃ tm, Tr treeDecls [] [] (treeCall t x) tUint tm) ∧
      ∀ tm, Tr treeDecls [] [] (treeCall t x) tUint tm →
        ∀ w, T.ev (genv tds) tm w ↔ w = vimg (S := S4) (.atom (.uint (t.eval x))) := by
  obtain ⟨hex, v, hv, _, hu⟩ := agreement_eq T (treeProg t x) (tree_admitted t x) hD
    (tree_call_typed0 t x) (η := []) (fun _ _ hl => nomatch hl) (tree_call_guarded t x)
  have hv' := (tree_eval t x).2 v hv
  subst hv'
  exact ⟨hex, fun tm htm w => by simpa [envImg] using hu tm htm w⟩

/-- The four declarations have images. -/
theorem tree_dtrs : ∃ tds, DTrs treeDecls tds :=
  DTrs.ex (items_decls (treeProg .x 0).items [] (tree_ok .x 0))

/-! ### The depth is the height -/

theorem var_depth {P : List (Decl S4)} {η : Env S4} {y : Name} {v : Value S4} {d s : Nat}
    (h : EvalN P η (.var y) v d s) : d = 0 := by
  cases h; rfl

theorem arg1_depth {P : List (Decl S4)} {η : Env S4} {a : Expr S4} {vs : List (Value S4)}
    {d s : Nat} (ha : ∀ w d' s', EvalN P η a w d' s' → d' = 0) (h : EArgsN P η [a] vs d s) :
    d = 0 := by
  cases h with
  | cons h1 h2 =>
    cases h2
    have := ha _ _ _ h1
    omega

theorem tree_val_depth : ∀ (t : Lat) {η : Env S4} {v : Value S4} {d s : Nat},
    EvalN treeDecls η t.val v d s → d = 0
  | .x, _, _, _, _, h => by
    cases h with
    | E_Agg h => cases h; rfl
  | .not a, _, _, _, _, h => by
    cases h with
    | E_Agg h => exact arg1_depth (fun _ _ _ h => tree_val_depth a h) h
  | .meet a b, _, _, _, _, h => by
    cases h with
    | E_Agg h =>
      cases h with
      | cons h1 h2 =>
        have := tree_val_depth a h1
        have := arg1_depth (fun _ _ _ h => tree_val_depth b h) h2
        omega
  | .join a b, _, _, _, _, h => by
    cases h with
    | E_Agg h =>
      cases h with
      | cons h1 h2 =>
        have := tree_val_depth a h1
        have := arg1_depth (fun _ _ _ h => tree_val_depth b h) h2
        omega

/-- **Every** derivation of a call of an object of type `ty t`, at an object
and an argument without calls, has call depth `t.height + 1`. -/
theorem tree_call_depth : ∀ (t : Lat) {η : Env S4} {e a : Expr S4} {v : Value S4} {d s : Nat},
    (∀ w d' s', EvalN treeDecls η e w d' s' → d' = 0) →
    (∀ w d' s', EvalN treeDecls η a w d' s' → d' = 0) →
    EvalN treeDecls η (.ocall t.ty e [a]) v d s → d = t.height + 1
  | .x, _, _, _, _, _, _, he, ha, h => by
    cases h with
    | E_Obj h1 hm h2 hb =>
      simp only [treeDecls, List.mem_cons, List.not_mem_nil, or_false, xD, notD, meetD, joinD,
        Decl.struct.injEq, reduceCtorEq, false_and, or_false] at hm
      obtain ⟨-, -, ⟨rfl, rfl, rfl⟩⟩ := hm
      cases hb with
      | E_Return hb =>
        have := he _ _ _ h1
        have := arg1_depth ha h2
        have := var_depth hb
        simp only [Lat.height]
        omega
  | .not t, _, _, _, _, _, _, he, ha, h => by
    cases h with
    | E_ObjUse h1 hm hi h2 hb =>
      simp [treeDecls, xD, notD, meetD, joinD] at hm
      obtain ⟨rfl, rfl, rfl⟩ := hm
      simp [Decl.inst] at hi
      obtain ⟨-, -, -, rfl, rfl⟩ := hi
      cases hb with
      | E_Return hb =>
        cases hb with
        | E_Un hb _ =>
          have := tree_call_depth t (fun _ _ _ h => var_depth h) (fun _ _ _ h => var_depth h) hb
          have := he _ _ _ h1
          have := arg1_depth ha h2
          simp only [Lat.height]
          omega
  | .meet a b, _, _, _, _, _, _, he, ha, h => by
    cases h with
    | E_ObjUse h1 hm hi h2 hb =>
      simp [treeDecls, xD, notD, meetD, joinD] at hm
      obtain ⟨rfl, rfl, rfl⟩ := hm
      simp [Decl.inst] at hi
      obtain ⟨-, -, -, rfl, rfl⟩ := hi
      cases hb with
      | E_Return hb =>
        cases hb with
        | E_Op hl hr _ =>
          have := tree_call_depth a (fun _ _ _ h => var_depth h) (fun _ _ _ h => var_depth h) hl
          have := tree_call_depth b (fun _ _ _ h => var_depth h) (fun _ _ _ h => var_depth h) hr
          have := he _ _ _ h1
          have := arg1_depth ha h2
          simp only [Lat.height]
          omega
  | .join a b, _, _, _, _, _, _, he, ha, h => by
    cases h with
    | E_ObjUse h1 hm hi h2 hb =>
      simp [treeDecls, xD, notD, meetD, joinD] at hm
      obtain ⟨rfl, rfl, rfl⟩ := hm
      simp [Decl.inst] at hi
      obtain ⟨-, -, -, rfl, rfl⟩ := hi
      cases hb with
      | E_Return hb =>
        cases hb with
        | E_Un hb _ =>
          cases hb with
          | E_Op hl hr _ =>
            cases hl with
            | E_Un hl _ =>
              cases hr with
              | E_Un hr _ =>
                have := tree_call_depth a (fun _ _ _ h => var_depth h)
                  (fun _ _ _ h => var_depth h) hl
                have := tree_call_depth b (fun _ _ _ h => var_depth h)
                  (fun _ _ _ h => var_depth h) hr
                have := he _ _ _ h1
                have := arg1_depth ha h2
                simp only [Lat.height]
                omega

/-- **The type gives the call depth.**  For every term `t` and argument `x`,
the program of four declarations and the test at `t`, `x` is admitted; the
call has a derivation of its value, and every derivation of any value of it
has call depth exactly `t.height + 1`. -/
theorem tree_depth (t : Lat) (x : BitVec 32) :
    (treeProg t x).admitted (funFirst (treeProg t x).decls) ∧ (treeProg t x).decls.length = 4 ∧
      (∃ d s, EvalN treeDecls [] (treeCall t x) (.atom (.uint (t.eval x))) d s) ∧
      ∀ v d s, EvalN treeDecls [] (treeCall t x) v d s → d = t.height + 1 :=
  ⟨tree_admitted t x, rfl, Eval.costed (tree_eval t x).1,
    fun _ _ _ h => tree_call_depth t (fun _ _ _ h => tree_val_depth t h)
      (fun _ _ _ h => by cases h; rfl) h⟩

end Listings

end Jlt.Featherweight
