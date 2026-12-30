import Jlt.Featherweight

/-!
# The fold as sugar: `ranges::fold_left` over `views::iota` read as the counted loop

The surface form, a body of a function or call operator,

```
return ranges::fold_left(views::iota(0uz, n), x, s);
```

with `n` a variable of type `size_t`, `x` an expression of type `T` and `s` a
variable whose call operator takes `(T, size_t)` and returns `T`, is read as
the body with a bound of the grammar,

```
T acc = x;
for (size_t i = 0; i < n; ++i) acc = s(acc, i);
return acc;
```

with `acc` and `i` names the reading chooses, fresh where the form stands
(`SFold.read`).

What the standard says, and the condition of the reading.  `fold_left`
returns the value of `fold_left_with_iter` ([alg.fold]/1), whose effects
([alg.fold]/7) are: on an empty range, `U(std::move(init))`; otherwise
`U accum = invoke(f, std::move(init), *first);`, then for each further
element `accum = invoke(f, std::move(accum), *first);`, and `accum`, where
`U` is the decayed result type of `f` at `(T, iter_reference_t)`
([alg.fold]/6), not the type of `x`.  The reading's loop starts the
accumulator from `x` and has the value the standard gives only where `U` is
`T`: the condition of the reading is that the call `s(acc, i)` has exactly
the type `T` (the hypothesis `hs` of `fold_typed`; in `fold_typed_struct`,
that the call operator returns `T`).  Then the empty range gives `x`, and a
non-empty one the standard's loop unrolled by its first step
(`fold_unroll`).  `views::iota(0uz, n)` is `iota_view(0uz, n)`
([range.iota.overview]/2), and `0uz` has type `size_t` ([lex.icon]/3,
Table 8); that its elements are `0, …, n-1` in order follows from `begin()`
and `end()` ([range.iota.view]/12, /14) and no single sentence says it.

FJlt's loop is a body form, not an expression, so the reading is of the whole
body `return fold_left(…);`, not of the call alone.  `s` is a variable, so that
the step names it in the loop's scope as the source does; a call of `s` in the
step is typed and evaluated as any call of an object.

* `fold_typed`: the reading is typed at `T` when `x` is and the call
  `s(acc, i)` is, in the loop's scope; `fold_typed_struct` for `s` of a
  struct type, from the signature of its call operator.
* `fold_eval`: its value is the last of the values the steps give, from the
  value of `x`; `fold_eval_struct`: for `s` of a struct type whose call
  operator computes `g`, the value is `g(…g(g(x, 0), 1)…, n-1)` (`iterK`).
* `fold_unroll`: `iterK` is the standard's loop, the accumulator initialised
  by the first step, on a non-empty range.
* `Listings.sumFold_ok`, `Listings.sumFold_eval`: `sum_fold(s, 5uz)`, with
  `s` an object adding its two arguments, is typed and its value is `10`.

Not proved here: that the reading is the only value of the body (that
follows from the totality theorems for an admitted program); a range other
than `iota(0uz, n)`; `s` an expression other than a variable.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-- `return ranges::fold_left(views::iota(0uz, n), x, s);` as written: `n` the
bound, `x` the initial value of type `T`, `s` the object, with `objTy` its
type as the resolved program carries it. -/
structure SFold (S : Atoms) where
  bound : Name
  init : Expr S
  ty : Ty S
  obj : Name
  objTy : Ty S

/-- The call of `s` in the step: `s(acc, i)`. -/
def SFold.step (r : SFold S) (acc i : Name) : Expr S :=
  .ocall r.objTy (.var r.obj) [.var acc, .var i]

/-- **The reading of the fold**: `T acc = x; for (size_t i = 0; i < n; ++i)
acc = s(acc, i); return acc;`. -/
def SFold.read (r : SFold S) (acc i : Name) : Body S :=
  .decl r.ty acc r.init (.loop i r.bound (.assign acc (r.step acc i)) acc)

theorem fold_lookup_ne {β : Type} {x y : Name} (b : β) (l : List (Name × β)) (h : x ≠ y) :
    ((y, b) :: l).lookup x = l.lookup x := by
  have e : (x == y) = false := by simp [h]
  simp only [List.lookup, e]

theorem fold_lookup_eq {β : Type} (x : Name) (b : β) (l : List (Name × β)) :
    ((x, b) :: l).lookup x = some b := by
  simp [List.lookup]

/-- The reading is typed at `T` where `x` is, `n` is a `size_t` other than
`acc`, and the call `s(acc, i)` is typed at `T` in the loop's scope.  That
the call has exactly the type `T` is the condition that the standard's `U`
is `T` ([alg.fold]/6). -/
theorem fold_typed {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (r : SFold S)
    {acc i : Name} (hn : Γ.lookup r.bound = some (.atom S.size)) (hna : r.bound ≠ acc)
    (hx : Typed P Δ Γ r.init r.ty)
    (hs : Typed P Δ ((i, .atom S.size) :: (acc, r.ty) :: Γ) (r.step acc i) r.ty) :
    TBody P Δ Γ (r.read acc i) r.ty :=
  .T_Decl hx (.T_Loop (by rw [fold_lookup_ne _ _ hna]; exact hn) (fold_lookup_eq _ _ _)
    (.T_Assign hs))

/-- The call `s(acc, i)` is typed where `s` is a variable of a struct `O`
whose call operator takes `(T, size_t)` and returns `T`, other than `acc` and
`i`, and `acc` is not `i`. -/
theorem fold_step_typed {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (r : SFold S)
    {acc i O : Name} {fs : List (Ty S × Name)} {ps : List (Param S)} {B : Body S}
    (hty : r.objTy = .str O) (hs : Γ.lookup r.obj = some (.str O))
    (hd : Decl.struct none O fs (some ⟨r.ty, ps, B⟩) ∈ P)
    (hps : ps.map Param.ty = [r.ty, .atom S.size])
    (hsi : r.obj ≠ i) (hsa : r.obj ≠ acc) (hai : acc ≠ i) :
    Typed P Δ ((i, .atom S.size) :: (acc, r.ty) :: Γ) (r.step acc i) r.ty := by
  unfold SFold.step
  rw [hty]
  refine .T_ObjCall (.T_Var ?_) hd ?_
  · rw [fold_lookup_ne _ _ hsi, fold_lookup_ne _ _ hsa]; exact hs
  · rw [hps]
    exact .cons (.T_Var (by rw [fold_lookup_ne _ _ hai, fold_lookup_eq]))
      (.cons (.T_Var (fold_lookup_eq _ _ _)) .nil)

/-- `fold_typed` for `s` of a struct type. -/
theorem fold_typed_struct {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (r : SFold S)
    {acc i O : Name} {fs : List (Ty S × Name)} {ps : List (Param S)} {B : Body S}
    (hn : Γ.lookup r.bound = some (.atom S.size)) (hna : r.bound ≠ acc)
    (hx : Typed P Δ Γ r.init r.ty)
    (hty : r.objTy = .str O) (hs : Γ.lookup r.obj = some (.str O))
    (hd : Decl.struct none O fs (some ⟨r.ty, ps, B⟩) ∈ P)
    (hps : ps.map Param.ty = [r.ty, .atom S.size])
    (hsi : r.obj ≠ i) (hsa : r.obj ≠ acc) (hai : acc ≠ i) :
    TBody P Δ Γ (r.read acc i) r.ty :=
  fold_typed r hn hna hx (fold_step_typed r hty hs hd hps hsi hsa hai)

/-- The value of the reading: with `c` the value of `n` and `v₀` that of `x`,
the value after `count c` steps, each the value of `s(acc, i)` at the value
before it and at `i = k`. -/
theorem fold_eval {P : List (Decl S)} {η : Env S} (r : SFold S) {acc i : Name} {c : S.V}
    {v₀ : Value S} {w : Nat → Value S} (hn : η.lookup r.bound = some (.atom c))
    (hna : r.bound ≠ acc) (hx : Eval P η r.init v₀) (hw : w 0 = v₀)
    (hs : ∀ k, k < S.count c →
      Eval P ((i, .atom (S.index k)) :: (acc, w k) :: (acc, v₀) :: η) (r.step acc i) (w (k + 1))) :
    EBody P η (r.read acc i) (w (S.count c)) :=
  .E_Decl hx (.E_Loop (by rw [fold_lookup_ne _ _ hna]; exact hn)
    (by rw [fold_lookup_eq, hw]) (fun k hk => .E_Assign (hs k hk)) rfl)

/-- `g(…g(g(x, 0), 1)…, m-1)`: `g` applied `m` times from `x`, the `k`-th
time at `k`; the value `fold_left` gives over `iota(0uz, m)`. -/
def iterK (g : Value S → Nat → Value S) (x : Value S) : Nat → Value S
  | 0 => x
  | k + 1 => g (iterK g x k) k

/-- The standard's loop from its first step on: the accumulator `a` at the
`j`-th element, then `m` further steps. -/
def iterFrom (g : Value S → Nat → Value S) (a : Value S) (j : Nat) : Nat → Value S
  | 0 => a
  | t + 1 => g (iterFrom g a j t) (j + t)

/-- **The reading's loop is the standard's**, on a non-empty range of
`m + 1` elements: starting the accumulator from `x` and applying `g` at
`0, …, m` gives what `U accum = g(x, 0)` followed by the steps at `1, …, m`
gives ([alg.fold]/7).  On the empty range both give `x`, `iterK g x 0 = x`,
which is the standard's `U(std::move(init))` where `U` is `T`. -/
theorem fold_unroll (g : Value S → Nat → Value S) (x : Value S) :
    ∀ m, iterK g x (m + 1) = iterFrom g (g x 0) 1 m
  | 0 => rfl
  | m + 1 => by
    rw [iterK, fold_unroll g x m, iterFrom, Nat.add_comm 1 m]

/-- **The value of the fold**, for `s` a variable of a struct `O` whose call
operator, at an accumulated value `u` and at `i = k`, has the value `g u k`:
the reading has the value `g(…g(g(x, 0), 1)…, n-1)`. -/
theorem fold_eval_struct {P : List (Decl S)} {η : Env S} (r : SFold S) {acc i O : Name}
    {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S} {ws : List (Value S)}
    {c : S.V} {v₀ : Value S} (g : Value S → Nat → Value S)
    (hn : η.lookup r.bound = some (.atom c)) (hna : r.bound ≠ acc) (hx : Eval P η r.init v₀)
    (hty : r.objTy = .str O) (hs : η.lookup r.obj = some (.tuple ws))
    (hd : Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ P)
    (hsi : r.obj ≠ i) (hsa : r.obj ≠ acc) (hai : acc ≠ i)
    (hg : ∀ k, k < S.count c →
      EBody P (bindParams ps [iterK g v₀ k, .atom (S.index k)] ++ bindFields fs ws) B
        (g (iterK g v₀ k) k)) :
    EBody P η (r.read acc i) (iterK g v₀ (S.count c)) := by
  refine fold_eval r hn hna hx rfl (fun k hk => ?_)
  unfold SFold.step
  rw [hty]
  refine .E_ObjCall (.E_Var ?_) hd
    (.cons (.E_Var ?_) (.cons (.E_Var (fold_lookup_eq _ _ _)) .nil)) (hg k hk)
  · rw [fold_lookup_ne _ _ hsi, fold_lookup_ne _ _ hsa, fold_lookup_ne _ _ hsa]; exact hs
  · rw [fold_lookup_ne _ _ hai, fold_lookup_eq]

/-! ## An example at `S4`

```
struct AddIdx {
  constexpr size_t operator()(size_t a, size_t k) const { return a + k; } };
constexpr size_t sum_fold(const AddIdx s, size_t n) {
  return ranges::fold_left(views::iota(0uz, n), 0uz, s); }
static_assert(sum_fold(AddIdx{}, 5uz) == 10uz);
```
-/

namespace Listings
open Four

def addIdxD : Decl S4 := .struct none "AddIdx" []
  (some ⟨tSize, [val tSize "a", val tSize "k"], .ret (.bin .add (var "a") (var "k"))⟩)

abbrev tAddIdx : Ty S4 := .str "AddIdx"

/-- `fold_left(iota(0uz, n), 0uz, s)` as written. -/
def sumFoldS : SFold S4 := ⟨"n", uz 0, tSize, "s", tAddIdx⟩

abbrev sumFoldPs : List (Param S4) := [cst tAddIdx "s", val tSize "n"]

def sumFoldD : Decl S4 := .func none tSize "sum_fold" sumFoldPs (sumFoldS.read "acc" "i")

/-- `sum_fold` is ok, its body typed by `fold_typed_struct`. -/
theorem sumFold_ok : DeclOK [addIdxD] sumFoldD := by
  refine .D_Fun (by ft) (by ft) ?_
  exact fold_typed_struct sumFoldS (fs := []) (by rfl) (by decide) (by ft) rfl rfl
    (List.Mem.head _) rfl (by decide) (by decide) (by decide)

/-- The step of `AddIdx` on values. -/
def addG (u : Value S4) (k : Nat) : Value S4 :=
  match u with
  | .atom a => .atom (S4.binFn .add a (S4.index k))
  | u => u

theorem iterK_add (k : Nat) : iterK addG (.atom S4.zero) k = .atom (sumW k) := by
  induction k with
  | zero => rfl
  | succ k ih => simp only [iterK, ih, addG, sumW]

/-- **`sum_fold(AddIdx{}, 5uz)` is `10`**, by `fold_eval_struct`. -/
theorem sumFold_eval :
    EBody [addIdxD, sumFoldD] (bindParams sumFoldPs [.tuple [], .atom (.size 5)])
      (sumFoldS.read "acc" "i") (.atom (.size 10)) := by
  have h := fold_eval_struct (P := [addIdxD, sumFoldD])
    (η := bindParams sumFoldPs [.tuple [], .atom (.size 5)]) sumFoldS (acc := "acc") (i := "i")
    (c := .size 5) (v₀ := .atom S4.zero) (ws := []) addG rfl (by decide) .E_Const rfl rfl
    (List.Mem.head _) (by decide) (by decide) (by decide) (fun k _ => by
      rw [iterK_add]
      exact .E_Return (.E_Op (.E_Var rfl) (.E_Var rfl) rfl))
  rw [iterK_add] at h
  have e : sumW (S4.count (.size 5)) = .size 10 := by decide
  rw [e] at h
  exact h

end Listings

end Jlt.Featherweight
