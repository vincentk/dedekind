import Jlt.Euclid

/-!
# The counted loop with an early exit as sugar

The surface form, a body of a function or call operator,

```
for (size_t i = 0uz; i < N && c; ++i) x = s;
return x;
```

with `N` an expression of type `size_t` in the resolved program (where the
source writes an expression of a narrower unsigned type, the resolved program
writes its conversion as the cast, `Typed.T_Widen`), `c` an expression of
type `bool` and `s` one of the type of `x`, is read as the body with a bound
of the grammar,

```
size_t n = N;
for (size_t i = 0; i < n; ++i) x = c ? s : x;
return x;
```

with `n` a name the reading chooses, fresh where the form stands
(`SExit.read`).

What the standard says.  The `for` statement is the `while` statement with
the init-statement before it and the increment after the body
([stmt.for]/1); the condition of a `while` is tested before each execution
of the body, and the loop ends when it is `false` ([stmt.while]/1).  The
condition `i < N && c` evaluates `c` only if `i < N` is `true`
([expr.log.and]/1).  So the value of `x` at the end is given by `SExit.Run`:
at the `k`-th test, with `x` of value `w`, either `i < N` is `false`, or it
is `true` and `c` is `false`, and the loop ends with `w`; or both are `true`,
and the body assigns the value of `s`.  That `i < N` is `true` at the `k`-th
test exactly when `k` is below the number `N` denotes is the reading of the
counter that `E_Loop` makes (`S.index k`, `S.count`).

The condition of the reading.  Once `c` is `false`, the reading's step
assigns `x` to itself, so `x` keeps its value; if `c` does not name `i`, it
stays `false` at every later count, and the value at the end is the one the
standard's loop ends with.  `N` is read once, before the loop, where the
standard reads it at every test: it must not name `i` or `x`, the only
variables the loop changes.

* `eval_congr`: an expression has the same values in two environments that
  agree on the variables it names (`Expr.fv`).
* `exit_typed`: the reading is typed where `N`, `c` and `s` are.
* `exit_cond`: the reading meets the conditions on a body (`Body.Cond`) where
  `N` and `c` do and `s` is guarded by `c`: an operator with no value at a
  zero divisor in `s`, whose divisor the loop condition tests, is guarded in
  the reading by the choice.
* `exit_eval`: every value the standard gives the form is a value of the
  reading, where `N` has at most one value.
* `exit_eval_inv`: the converse, where `c` has at most one value at each test.
* `exit_iff`: the two together.

A second reading, of a body that goes on after the loop, `B; return e;`
with `B` the declarations and the loop: a function of its own is declared
before, with the same parameters and the body `B` ending in `return x;`, and
the body is read as `T x = f(ps); return e;` (`STail`).  It adds a
declaration, as the reading of a lambda does (`Jlt.Lambda`).

* `tail_eval`: every value the standard gives the body is a value of its
  reading, where `e` names only `x` and parameters no local of `B` shadows.

`Listings`: `gcd` with the early exit, its bound `b` (below), read through
both readings; the read program is admitted, and the body as written has
exactly one value at each pair of arguments of 32 bits, their greatest
common divisor.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## The variables an expression names -/

mutual
/-- The variables `e` names, with repetitions; the names of functions,
structs, fields and types are not variables. -/
def Expr.fv : Expr S → List Name
  | .var x => [x]
  | .const _ => []
  | .un _ e => e.fv
  | .bin _ a b => a.fv ++ b.fv
  | .pbin _ a b => a.fv ++ b.fv
  | .cond c a b => c.fv ++ a.fv ++ b.fv
  | .call _ _ es => Expr.fvL es
  | .ocall _ e es => e.fv ++ Expr.fvL es
  | .agg _ es => Expr.fvL es
  | .mem _ e _ => e.fv
  | .cast _ e => e.fv
  | .cid _ _ _ => []
def Expr.fvL : List (Expr S) → List Name
  | [] => []
  | e :: es => e.fv ++ Expr.fvL es
end

/-- Two environments agree on the names `xs`. -/
def EnvAgree (xs : List Name) (η η' : Env S) : Prop := ∀ z ∈ xs, η.lookup z = η'.lookup z

theorem EnvAgree.left {xs ys : List Name} {η η' : Env S} (h : EnvAgree (xs ++ ys) η η') :
    EnvAgree xs η η' := fun z hz => h z (List.mem_append_left _ hz)

theorem EnvAgree.right {xs ys : List Name} {η η' : Env S} (h : EnvAgree (xs ++ ys) η η') :
    EnvAgree ys η η' := fun z hz => h z (List.mem_append_right _ hz)

mutual
/-- **An expression has the same values in two environments that agree on
the variables it names**: only `E_Var` reads the environment, and a call
evaluates its body in the environment of its parameters. -/
theorem eval_congr {P : List (Decl S)} {η η' : Env S} :
    ∀ {e : Expr S} {v : Value S}, Eval P η e v → EnvAgree e.fv η η' → Eval P η' e v
  | _, _, .E_Var h, hag => .E_Var ((hag _ (List.mem_singleton_self _)).symm.trans h)
  | _, _, .E_Const, _ => .E_Const
  | _, _, .E_Un h e, hag => .E_Un (eval_congr h hag) e
  | _, _, .E_Op h₁ h₂ e, hag => .E_Op (eval_congr h₁ hag.left) (eval_congr h₂ hag.right) e
  | _, _, .E_Div h₁ h₂ e, hag => .E_Div (eval_congr h₁ hag.left) (eval_congr h₂ hag.right) e
  | _, _, .E_True h₀ h₁, hag => .E_True (eval_congr h₀ hag.left.left) (eval_congr h₁ hag.left.right)
  | _, _, .E_False h₀ h₂, hag => .E_False (eval_congr h₀ hag.left.left) (eval_congr h₂ hag.right)
  | _, _, .E_Call hm hts ha hb, hag => .E_Call hm hts (eargs_congr ha hag) hb
  | _, _, .E_Use hm hi hts ha hb, hag => .E_Use hm hi hts (eargs_congr ha hag) hb
  | _, _, .E_Obj he hm ha hb, hag => .E_Obj (eval_congr he hag.left) hm (eargs_congr ha hag.right) hb
  | _, _, .E_ObjUse he hm hi ha hb, hag =>
    .E_ObjUse (eval_congr he hag.left) hm hi (eargs_congr ha hag.right) hb
  | _, _, .E_Agg ha, hag => .E_Agg (eargs_congr ha hag)
  | _, _, .E_Mem he hh hm hk hv, hag => .E_Mem (eval_congr he hag) hh hm hk hv
  | _, _, .E_Cast he e, hag => .E_Cast (eval_congr he hag) e
  | _, _, .E_Cid, _ => .E_Cid
theorem eargs_congr {P : List (Decl S)} {η η' : Env S} :
    ∀ {es : List (Expr S)} {vs : List (Value S)}, EArgs P η es vs → EnvAgree (Expr.fvL es) η η' →
      EArgs P η' es vs
  | _, _, .nil, _ => .nil
  | _, _, .cons he hs, hag => .cons (eval_congr he hag.left) (eargs_congr hs hag.right)
end

/-- Binding a name that `e` does not name does not change its values. -/
theorem eval_cons_iff {P : List (Decl S)} {η : Env S} {e : Expr S} {y : Name} {u : Value S}
    (hy : y ∉ e.fv) {v : Value S} : Eval P ((y, u) :: η) e v ↔ Eval P η e v := by
  have ag : EnvAgree e.fv ((y, u) :: η) η := fun z hz =>
    lookup_tl _ _ (fun h => hy (by rw [← h]; exact hz))
  exact ⟨fun h => eval_congr h ag, fun h => eval_congr h (fun z hz => (ag z hz).symm)⟩

/-- The same under one binding that both environments have. -/
theorem eval_cons2_iff {P : List (Decl S)} {η : Env S} {e : Expr S} {x y : Name} {w u : Value S}
    (hy : y ∉ e.fv) {v : Value S} :
    Eval P ((x, w) :: (y, u) :: η) e v ↔ Eval P ((x, w) :: η) e v := by
  have ag : EnvAgree e.fv ((x, w) :: (y, u) :: η) ((x, w) :: η) := fun z hz => by
    by_cases e : z = x
    · subst e; rw [lookup_hd, lookup_hd]
    · rw [lookup_tl _ _ e, lookup_tl _ _ e, lookup_tl _ _ (fun h => hy (by rw [← h]; exact hz))]
  exact ⟨fun h => eval_congr h ag, fun h => eval_congr h (fun z hz => (ag z hz).symm)⟩

/-! ## The early exit -/

/-- `for (size_t i = 0uz; i < N && c; ++i) x = s; return x;` as written: the
counter `i`, the bound `N`, the condition `c`, the variable `x` and the
value `s` it is assigned. -/
structure SExit (S : Atoms) where
  ctr : Name
  bound : Expr S
  cond : Expr S
  var : Name
  step : Expr S

/-- The variables in scope at the `k`-th test of the condition and in the
body after it, with `x` of value `w`. -/
def SExit.env (r : SExit S) (η : Env S) (k : Nat) (w : Value S) : Env S :=
  (r.ctr, .atom (S.index k)) :: (r.var, w) :: η

/-- **The standard's loop** ([stmt.for]/1, [stmt.while]/1, [expr.log.and]/1):
`Run k w v`, from the `k`-th test with `x` of value `w`, the loop ends with
`x` of value `v`. -/
inductive SExit.Run (P : List (Decl S)) (r : SExit S) (η : Env S) : Nat → Value S → Value S → Prop
  /-- `i < N` is `false`; `c` is not evaluated. -/
  | bound {k : Nat} {w : Value S} {c : S.V} :
      Eval P (r.env η k w) r.bound (.atom c) → ¬ k < S.count c → Run P r η k w w
  /-- `i < N` is `true` and `c` is `false`. -/
  | cond {k : Nat} {w : Value S} {c : S.V} :
      Eval P (r.env η k w) r.bound (.atom c) → k < S.count c →
      Eval P (r.env η k w) r.cond (.atom S.ff) → Run P r η k w w
  /-- Both are `true`: `x = s;`, then `++i` and the next test. -/
  | step {k : Nat} {w w' v : Value S} {c : S.V} :
      Eval P (r.env η k w) r.bound (.atom c) → k < S.count c →
      Eval P (r.env η k w) r.cond (.atom S.tt) → Eval P (r.env η k w) r.step w' →
      Run P r η (k + 1) w' v → Run P r η k w v

/-- The value of the form as written: that of `x` when the loop ends, from
its value in scope. -/
def SExit.Val (P : List (Decl S)) (r : SExit S) (η : Env S) (v : Value S) : Prop :=
  ∃ w, η.lookup r.var = some w ∧ r.Run P η 0 w v

/-- The reading's step: `x = c ? s : x;`. -/
def SExit.stepRead (r : SExit S) : Step S := .assign r.var (.cond r.cond r.step (.var r.var))

/-- **The reading of the early exit**: `size_t n = N; for (size_t i = 0;
i < n; ++i) x = c ? s : x; return x;`. -/
def SExit.read (r : SExit S) (n : Name) : Body S :=
  .decl (.atom S.size) n r.bound (.loop r.ctr n r.stepRead r.var)

/-- The conditions on names under which the reading keeps the value: `i`,
`x` and `n` distinct; `N` names neither `i` nor `x`, the variables the loop
changes; `c` does not name `i`; neither `c` nor `s` names `n`. -/
structure SExit.Names (r : SExit S) (n : Name) : Prop where
  ix : r.ctr ≠ r.var
  nx : n ≠ r.var
  ni : n ≠ r.ctr
  bi : r.ctr ∉ r.bound.fv
  bx : r.var ∉ r.bound.fv
  ci : r.ctr ∉ r.cond.fv
  cn : n ∉ r.cond.fv
  sn : n ∉ r.step.fv

/-- An expression that does not name `n` has the same values in the
reading's loop as in the form's. -/
theorem SExit.eval_read_iff {P : List (Decl S)} (r : SExit S) {η : Env S} {n : Name} {e : Expr S}
    (hn : n ∉ e.fv) (c : Value S) (k : Nat) (w : Value S) {v : Value S} :
    Eval P ((r.ctr, .atom (S.index k)) :: (r.var, w) :: (n, c) :: η) e v ↔
      Eval P (r.env η k w) e v := by
  have ag : EnvAgree e.fv ((r.ctr, .atom (S.index k)) :: (r.var, w) :: (n, c) :: η)
      (r.env η k w) := fun z hz => by
    unfold SExit.env
    by_cases e1 : z = r.ctr
    · subst e1; rw [lookup_hd, lookup_hd]
    · rw [lookup_tl _ _ e1, lookup_tl _ _ e1]
      by_cases e2 : z = r.var
      · subst e2; rw [lookup_hd, lookup_hd]
      · rw [lookup_tl _ _ e2, lookup_tl _ _ e2, lookup_tl _ _ (fun h => hn (by rw [← h]; exact hz))]
  exact ⟨fun h => eval_congr h ag, fun h => eval_congr h (fun z hz => (ag z hz).symm)⟩

/-- An expression that names neither `i` nor `x` has the values it has in
`η` at each test. -/
theorem SExit.eval_env_iff {P : List (Decl S)} (r : SExit S) {η : Env S} {e : Expr S}
    (hi : r.ctr ∉ e.fv) (hx : r.var ∉ e.fv) (k : Nat) (w : Value S) {v : Value S} :
    Eval P (r.env η k w) e v ↔ Eval P η e v := by
  unfold SExit.env
  rw [eval_cons_iff hi, eval_cons_iff hx]

/-- An expression that does not name `i` has the same values at every test. -/
theorem SExit.eval_count_iff {P : List (Decl S)} (r : SExit S) {η : Env S} {e : Expr S}
    (hi : r.ctr ∉ e.fv) (k k' : Nat) (w : Value S) {v : Value S} :
    Eval P (r.env η k w) e v ↔ Eval P (r.env η k' w) e v := by
  unfold SExit.env
  rw [eval_cons_iff hi, eval_cons_iff hi]

/-- The reading is typed where `N` is a `size_t`, `x` is of type `τ`, and
`c` and `s` are typed at `bool` and `τ` in the loop's scope. -/
theorem exit_typed {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} (r : SExit S) {n : Name}
    {τ : Ty S} (hN : Typed P Δ Γ r.bound (.atom S.size)) (hx : Γ.lookup r.var = some τ)
    (hnx : n ≠ r.var) (hix : r.ctr ≠ r.var)
    (hc : Typed P Δ ((r.ctr, .atom S.size) :: (n, .atom S.size) :: Γ) r.cond (.atom S.bool))
    (hs : Typed P Δ ((r.ctr, .atom S.size) :: (n, .atom S.size) :: Γ) r.step τ) :
    TBody P Δ Γ (r.read n) τ :=
  .T_Decl hN (.T_Loop (lookup_hd _ _ _) (by rw [lookup_tl _ _ (Ne.symm hnx)]; exact hx)
    (.T_Assign (.T_Choice hc hs
      (.T_Var (by rw [lookup_tl _ _ (Ne.symm hix), lookup_tl _ _ (Ne.symm hnx)]; exact hx)))))

/-- **The guard of the form is kept**: where `N` and `c` are guarded and `s`
is guarded by the divisors that `c` tests (as the loop condition `i < N &&
c` guards the body), the reading meets the conditions on a body; in
particular an operator in `s` whose divisor `c` tests against zero stands in
the branch of the choice that the test selects. -/
theorem exit_cond (r : SExit S) {n : Name} {ro : List Name} (hN : r.bound.Guarded [])
    (hc : r.cond.Guarded []) (hs : r.step.Guarded (guards r.cond).1) (hro : r.var ∉ ro)
    (hnx : n ≠ r.var) (hni : n ≠ r.ctr) (hix : r.ctr ≠ r.var) :
    (r.read n).Cond ro := by
  refine ⟨hN, fun h => hro (List.mem_filter.1 h).1, hnx, hni, hix, hc, ?_, trivial⟩
  simpa using hs

/-- The runs of the reading's loop, from the `k`-th step on, as the
sequence `E_Loop` asks for. -/
theorem exit_run_seq {P : List (Decl S)} (r : SExit S) {η : Env S} {n : Name} (hr : r.Names n)
    {c₀ : S.V} (hN : ∀ c, Eval P η r.bound (.atom c) → c = c₀) :
    ∀ {k : Nat} {w v : Value S}, r.Run P η k w v → ∃ f : Nat → Value S, f 0 = w ∧
      (∀ j, k + j < S.count c₀ → EStep P ((r.ctr, .atom (S.index (k + j))) :: (r.var, f j) ::
        (n, .atom c₀) :: η) r.stepRead (f (j + 1))) ∧ f (S.count c₀ - k) = v
  | _, _, _, .bound hb hk => by
    have := hN _ ((r.eval_env_iff hr.bi hr.bx _ _).1 hb); subst this
    exact ⟨fun _ => _, rfl, fun j hj => absurd (by omega) hk, rfl⟩
  | k, w, _, .cond hb _ hc => by
    have := hN _ ((r.eval_env_iff hr.bi hr.bx _ _).1 hb); subst this
    refine ⟨fun _ => w, rfl, fun j _ => ?_, rfl⟩
    refine .E_Assign (.E_False ((r.eval_read_iff hr.cn _ _ _).2
      ((r.eval_count_iff hr.ci k (k + j) w).1 hc)) (.E_Var ?_))
    rw [lookup_tl _ _ (Ne.symm hr.ix), lookup_hd]
  | k, w, v, .step (w' := w') (c := c₁) hb hk hc hs hrun => by
    have := hN c₁ ((r.eval_env_iff hr.bi hr.bx _ _).1 hb); subst c₁
    obtain ⟨f, hf0, hfs, hfe⟩ := exit_run_seq r hr hN hrun
    refine ⟨fun j => match j with | 0 => w | j + 1 => f j, rfl, fun j hj => ?_, ?_⟩
    · cases j with
      | zero =>
        show EStep P _ r.stepRead (f 0)
        rw [hf0]
        exact .E_Assign (.E_True ((r.eval_read_iff hr.cn _ _ _).2 hc)
          ((r.eval_read_iff hr.sn _ _ _).2 hs))
      | succ j =>
        have := hfs j (by omega)
        rw [show k + 1 + j = k + (j + 1) by omega] at this
        exact this
    · show (match S.count c₀ - k with | 0 => w | j + 1 => f j) = v
      rw [show S.count c₀ - k = (S.count c₀ - (k + 1)) + 1 by omega]
      exact hfe

/-- **Every value the standard gives the form is a value of the reading**,
where `N` has at most one value in scope. -/
theorem exit_eval {P : List (Decl S)} (r : SExit S) {η : Env S} {n : Name} (hr : r.Names n)
    (hN : ∀ u u', Eval P η r.bound u → Eval P η r.bound u' → u = u') {v : Value S}
    (h : r.Val P η v) : EBody P η (r.read n) v := by
  obtain ⟨w₀, hx, hrun⟩ := h
  have hb0 : ∃ c₀, Eval P η r.bound (.atom c₀) := by
    cases hrun with
    | bound hb _ => exact ⟨_, (r.eval_env_iff hr.bi hr.bx _ _).1 hb⟩
    | cond hb _ _ => exact ⟨_, (r.eval_env_iff hr.bi hr.bx _ _).1 hb⟩
    | step hb _ _ _ _ => exact ⟨_, (r.eval_env_iff hr.bi hr.bx _ _).1 hb⟩
  obtain ⟨c₀, hc₀⟩ := hb0
  have hu : ∀ c, Eval P η r.bound (.atom c) → c = c₀ := fun c hc => by
    have := hN _ _ hc hc₀; injection this
  obtain ⟨f, hf0, hfs, hfe⟩ := exit_run_seq r hr hu hrun
  refine .E_Decl hc₀ (.E_Loop (c := c₀) (w := f) (lookup_hd _ _ _) ?_ (fun j hj => ?_) ?_)
  · rw [lookup_tl _ _ (Ne.symm hr.nx), hf0]; exact hx
  · have := hfs j (by omega); rwa [Nat.zero_add] at this
  · rw [← hfe]; rfl

/-- Where the reading's step assigns `x` to itself at one count, because `c`
is `false` there, it does at every later count: `c` does not name `i`, and
has at most one value at each test. -/
theorem exit_stays {P : List (Decl S)} (r : SExit S) {η : Env S} {n : Name} (hr : r.Names n)
    (hcu : ∀ k w u u', Eval P (r.env η k w) r.cond u → Eval P (r.env η k w) r.cond u' → u = u')
    {c₀ : S.V} {w : Nat → Value S}
    (hs : ∀ k, k < S.count c₀ → EStep P ((r.ctr, .atom (S.index k)) :: (r.var, w k) ::
      (n, .atom c₀) :: η) r.stepRead (w (k + 1)))
    {k : Nat} (hc : Eval P (r.env η k (w k)) r.cond (.atom S.ff)) :
    ∀ j, k + j ≤ S.count c₀ → w (k + j) = w k
  | 0, _ => rfl
  | j + 1, hj => by
    have ih := exit_stays r hr hcu hs hc j (by omega)
    have hst := hs (k + j) (by omega)
    rw [ih] at hst
    have hc' := (r.eval_count_iff hr.ci k (k + j) (w k)).1 hc
    show w (k + j + 1) = w k
    cases hst with
    | E_Assign he =>
      cases he with
      | E_True h₀ _ =>
        have := hcu _ _ _ _ ((r.eval_read_iff hr.cn _ _ _).1 h₀) hc'
        injection this with e
        exact absurd e S.tt_ne_ff
      | E_False _ h₂ =>
        cases h₂ with
        | E_Var hl =>
          rw [lookup_tl _ _ (Ne.symm hr.ix), lookup_hd] at hl
          injection hl with e
          exact e.symm

/-- **Every value of the reading is a value the standard gives the form**,
where `c` has at most one value at each test. -/
theorem exit_eval_inv {P : List (Decl S)} (r : SExit S) {η : Env S} {n : Name} (hr : r.Names n)
    (hcu : ∀ k w u u', Eval P (r.env η k w) r.cond u → Eval P (r.env η k w) r.cond u' → u = u')
    {v : Value S} (h : EBody P η (r.read n) v) : r.Val P η v := by
  cases h with
  | E_Decl hN hb =>
    cases hb with
    | E_Loop hn hx hs hv =>
      rw [lookup_hd] at hn
      cases hn
      rename_i c₀ w
      rw [lookup_tl _ _ (Ne.symm hr.nx)] at hx
      refine ⟨w 0, hx, ?_⟩
      have hNk : ∀ k w', Eval P (r.env η k w') r.bound (.atom c₀) := fun k w' =>
        (r.eval_env_iff hr.bi hr.bx _ _).2 hN
      have key : ∀ j, j ≤ S.count c₀ →
          r.Run P η (S.count c₀ - j) (w (S.count c₀ - j)) (w (S.count c₀)) := by
        intro j
        induction j with
        | zero => intro _; exact .bound (hNk _ _) (by omega)
        | succ j ih =>
          intro hj
          have hk : S.count c₀ - (j + 1) < S.count c₀ := by omega
          have e1 : S.count c₀ - (j + 1) + 1 = S.count c₀ - j := by omega
          have hst := hs _ hk
          cases hst with
          | E_Assign he =>
            cases he with
            | E_True h₀ h₁ =>
              refine .step (hNk _ _) hk ((r.eval_read_iff hr.cn _ _ _).1 h₀)
                ((r.eval_read_iff hr.sn _ _ _).1 h₁) ?_
              rw [e1]; exact ih (by omega)
            | E_False h₀ _ =>
              have hc := (r.eval_read_iff hr.cn _ _ _).1 h₀
              have := exit_stays r hr hcu hs hc (j + 1) (by omega)
              rw [show S.count c₀ - (j + 1) + (j + 1) = S.count c₀ by omega] at this
              rw [this]
              exact .cond (hNk _ _) hk hc
      have := key (S.count c₀) (Nat.le_refl _)
      rw [Nat.sub_self] at this
      rw [hv]; exact this

/-- **The reading has exactly the values the standard gives the form**,
where `N` has at most one value in scope and `c` at most one at each test. -/
theorem exit_iff {P : List (Decl S)} (r : SExit S) {η : Env S} {n : Name} (hr : r.Names n)
    (hN : ∀ u u', Eval P η r.bound u → Eval P η r.bound u' → u = u')
    (hcu : ∀ k w u u', Eval P (r.env η k w) r.cond u → Eval P (r.env η k w) r.cond u' → u = u')
    (v : Value S) : EBody P η (r.read n) v ↔ r.Val P η v :=
  ⟨exit_eval_inv r hr hcu, exit_eval r hr hN⟩

/-! ## A body that goes on after its loop -/

/-- `σ₁ y₁ = e₁; …; σₖ yₖ = eₖ; B`, the declarations in front of a body. -/
def declChain : List (Ty S × Name × Expr S) → Body S → Body S
  | [], B => B
  | (σ, y, e) :: ds, B => .decl σ y e (declChain ds B)

/-- `σ₁ y₁ = e₁; …; L return e;` as written: the locals, the loop `L` with
its variable `x` of type `τ` (in the grammar, `L` is a loop with its
`return x;`, whose value is that of `x` when the loop ends), and `e`. -/
structure STail (S : Atoms) where
  locals : List (Ty S × Name × Expr S)
  loop : Body S
  var : Name
  ty : Ty S
  res : Expr S

/-- **The standard's body**: the locals initialised in order, the loop
giving `x` a value (the relation `L`, at the variables in scope), then `e`
evaluated with `x` of that value. -/
inductive STail.Run (P : List (Decl S)) (L : Env S → Value S → Prop) (x : Name) (e : Expr S) :
    Env S → List (Ty S × Name × Expr S) → Value S → Prop
  | ret {η : Env S} {w v : Value S} : L η w → Eval P ((x, w) :: η) e v → Run P L x e η [] v
  | decl {η : Env S} {σ : Ty S} {y : Name} {e₀ : Expr S} {ds : List (Ty S × Name × Expr S)}
      {u v : Value S} :
      Eval P η e₀ u → Run P L x e ((y, u) :: η) ds v → Run P L x e η ((σ, y, e₀) :: ds) v

/-- The value of the body as written, the loop evaluated by `L`. -/
def STail.Val (P : List (Decl S)) (L : Env S → Value S → Prop) (t : STail S) (η : Env S)
    (v : Value S) : Prop :=
  STail.Run P L t.var t.res η t.locals v

theorem STail.Run.mono {P : List (Decl S)} {L L' : Env S → Value S → Prop}
    (hL : ∀ η w, L η w → L' η w) {x : Name} {e : Expr S} :
    ∀ {η : Env S} {ds : List (Ty S × Name × Expr S)} {v : Value S},
      STail.Run P L x e η ds v → STail.Run P L' x e η ds v
  | _, _, _, .ret hw he => .ret (hL _ _ hw) he
  | _, _, _, .decl hu hr => .decl hu (STail.Run.mono hL hr)

/-- The declaration the reading adds: `τ f(p̄) { σ₁ y₁ = e₁; …; L }`, with
the parameters of the function where the body stands. -/
def STail.helper (t : STail S) (f : Name) (ps : List (Param S)) : Decl S :=
  .func none t.ty f ps (declChain t.locals t.loop)

/-- **The reading of the body**: `τ x = f(p̄); return e;`. -/
def STail.read (t : STail S) (f : Name) (ps : List (Param S)) : Body S :=
  .decl t.ty t.var (.call f (ps.map Param.ty) ((ps.map Param.name).map .var)) (.ret t.res)

theorem tail_run {P : List (Decl S)} {B : Body S} {x : Name} {e : Expr S} :
    ∀ {η : Env S} {ds : List (Ty S × Name × Expr S)} {v : Value S},
      STail.Run P (fun η w => EBody P η B w) x e η ds v →
      ∃ w η₀, EBody P η (declChain ds B) w ∧
        (∀ z, z ∉ ds.map (fun d => d.2.1) → (η₀ ++ η).lookup z = η.lookup z) ∧
        Eval P ((x, w) :: (η₀ ++ η)) e v
  | _, _, _, .ret hw he => ⟨_, [], hw, fun _ _ => rfl, he⟩
  | η, (σ, y, e₀) :: ds, v, .decl (u := u) hu hr => by
    obtain ⟨w, η₀, hb, hl, he⟩ := tail_run hr
    refine ⟨w, η₀ ++ [(y, u)], .E_Decl hu hb, fun z hz => ?_, by simpa using he⟩
    simp only [List.map_cons, List.mem_cons, not_or] at hz
    rw [List.append_assoc, List.singleton_append, hl z hz.2, lookup_tl _ _ hz.1]

/-- **Every value the standard gives the body is a value of its reading**,
at the values of the parameters (`bindParams ps vs`, where a call evaluates
the body), where the parameters have distinct names and `e` names only `x`
and variables that no local shadows. -/
theorem tail_eval {P : List (Decl S)} (t : STail S) {f : Name} {ps : List (Param S)}
    {vs : List (Value S)} (hd : t.helper f ps ∈ P) (hnd : (ps.map Param.name).Nodup)
    (hl : (ps.map Param.name).length = vs.length)
    (hfv : ∀ z ∈ t.res.fv, z = t.var ∨ z ∉ t.locals.map (fun d => d.2.1)) {v : Value S}
    (h : t.Val P (fun η w => EBody P η t.loop w) (bindParams ps vs) v) :
    EBody P (bindParams ps vs) (t.read f ps) v := by
  obtain ⟨w, η₀, hb, hlk, he⟩ := tail_run h
  refine .E_Decl (.E_Call hd rfl (env_vars hnd hl) hb) (.E_Return (eval_congr he fun z hz => ?_))
  rcases hfv z hz with rfl | hz'
  · rw [lookup_hd, lookup_hd]
  · by_cases e : z = t.var
    · subst e; rw [lookup_hd, lookup_hd]
    · rw [lookup_tl _ _ e, lookup_tl _ _ e, hlk z hz']

theorem ctx_lookup_mem : ∀ {ps : List (Param S)}, (ps.map Param.name).Nodup →
    ∀ p ∈ ps, (ctx ps).lookup p.name = some p.ty
  | [], _, _, h => nomatch h
  | q :: ps, hnd, p, hp => by
    rw [List.map_cons, List.nodup_cons] at hnd
    show ((q.name, q.ty) :: ctx ps).lookup p.name = some p.ty
    rcases List.mem_cons.1 hp with rfl | hp
    · exact lookup_hd _ _ _
    · have hne : p.name ≠ q.name := fun e => hnd.1 (e ▸ List.mem_map_of_mem hp)
      rw [lookup_tl _ _ hne]
      exact ctx_lookup_mem hnd.2 p hp

theorem targs_vars {P : List (Decl S)} {Δ : List (Constr S)} {Γ : Ctx S} :
    ∀ {qs : List (Param S)}, (∀ q ∈ qs, Γ.lookup q.name = some q.ty) →
      TArgs P Δ Γ ((qs.map Param.name).map .var) (qs.map Param.ty)
  | [], _ => .nil
  | q :: _, h => .cons (.T_Var (h q (List.mem_cons_self ..)))
      (targs_vars fun q' hq => h q' (List.mem_cons_of_mem _ hq))

/-- The reading is typed where `e` is, with `x` of type `τ`, over the
parameters. -/
theorem tail_typed {P : List (Decl S)} (t : STail S) {f : Name} {ps : List (Param S)} {τ : Ty S}
    (hd : t.helper f ps ∈ P) (hnd : (ps.map Param.name).Nodup)
    (he : Typed P [] ((t.var, t.ty) :: ctx ps) t.res τ) :
    TBody P [] (ctx ps) (t.read f ps) τ :=
  .T_Decl (.T_Call hd rfl (targs_vars (ctx_lookup_mem hnd))) (.T_Return he)

/-! ## Listing: `gcd` with an early exit and the bound `b`

```
struct Pair { unsigned a; unsigned b; };
constexpr unsigned gcd(unsigned a, unsigned b) {
  Pair p = Pair{a, b};
  for (size_t i = 0uz; i < b && p.b != 0u; ++i)
    p = Pair{p.b, p.a % p.b};
  return p.a; }
static_assert(gcd(12u, 18u) == 6u);
```

In the resolved program `i < b` compares with `static_cast<size_t>(b)`: the
usual arithmetic conversions convert `b` to the type of greater rank
([expr.rel]/3, [expr.arith.conv]/1.3.2), which does not narrow
(`Typed.T_Widen`).  `Pair p = Pair{a, b};` is written for `Pair p{a, b};`,
which the grammar does not have: both aggregate-initialise `p` from `a` and
`b` ([dcl.init.list]/3.4; [expr.type.conv]/2 with [dcl.init.general]/16.6.1),
so the resolved programs are one.  The body is read by both readings, into

```
struct Pair { unsigned a; unsigned b; };
constexpr Pair gcd_steps(unsigned a, unsigned b) {
  Pair p = Pair{a, b};
  size_t n = static_cast<size_t>(b);
  for (size_t i = 0; i < n; ++i) p = p.b != 0u ? Pair{p.b, p.a % p.b} : p;
  return p; }
constexpr unsigned gcd(unsigned a, unsigned b) {
  Pair p = gcd_steps(a, b);
  return p.a; }
static_assert(gcd(12u, 18u) == 6u);
```

The bound `b` suffices: while the second component is not zero, a step
makes it smaller (`euclid_b_drop`), so after `b` steps it is zero
(`euclid_b_steps`). -/

namespace Listings
open Four

abbrev gcdPs : List (Param S4) := [val tUint "a", val tUint "b"]

/-- The loop as written: `i < b && p.b != 0u`, `p = Pair{p.b, p.a % p.b}`. -/
def gcdExit : SExit S4 :=
  ⟨"i", .cast tSize (var "b"), .bin .ne pB (u32 0), "p", .agg tPair [pB, .pbin .mod pA pB]⟩

/-- The body as written: `Pair p = Pair{a, b};`, the loop, `return p.a;`. -/
def gcdTail : STail S4 := ⟨[(tPair, "p", .agg tPair [var "a", var "b"])], gcdExit.read "n", "p", tPair, pA⟩

def gcdStepsD : Decl S4 := gcdTail.helper "gcd_steps" gcdPs
def gcdExD : Decl S4 := .func none tUint "gcd" gcdPs (gcdTail.read "gcd_steps" gcdPs)

abbrev declsEx : List (Decl S4) := [pairD, gcdStepsD, gcdExD]
abbrev listingEx : Program S4 := ⟨[.decl pairD, .decl gcdStepsD, .decl gcdExD, .test gcdTest]⟩

theorem gcdExit_names : gcdExit.Names "n" := by
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩ <;> decide

theorem listingEx_ok : listingEx.ok := by
  items
  · ft
  · refine .D_Fun (by ft) (by ft) (.T_Decl (by ft) ?_)
    exact exit_typed gcdExit (.T_Widen (.T_Var rfl) widen_convs.1) rfl (by decide) (by decide)
      (by ft) (by ft)
  · refine .D_Fun (by ft) (by ft) ?_
    exact tail_typed gcdTail (List.Mem.tail _ (List.Mem.head _)) (by decide) (by ft)
  · unfold TestOK; ft

theorem ex_mem {d : Decl S4} (h : d ∈ declsEx) : d = pairD ∨ d = gcdStepsD ∨ d = gcdExD := by
  simpa using h

theorem ex_unique : Unique3 declsEx :=
  ⟨fun h1 h2 => by
    simp [pairD, gcdStepsD, gcdExD, STail.helper] at h1 h2
    obtain ⟨rfl, rfl, rfl, rfl⟩ := h1
    obtain ⟨rfl, -, rfl, rfl⟩ := h2
    exact ⟨rfl, rfl, rfl⟩,
   fun h1 _ => by simp [pairD, gcdStepsD, gcdExD, STail.helper] at h1⟩

theorem ex_coherent : Coherent declsEx := by
  intro f' ts ps₁ B₁ ps₂ B₂ vs v₁ v₂ h1 h2 hne _ _ _
  rcases h1 with ⟨_, hm1, h1⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, hm2, h2⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [pairD, gcdStepsD, gcdExD, STail.helper] at hm1 hm2
  rcases hm1 with ⟨_, rfl, rfl, rfl⟩ | ⟨_, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨_, h, rfl, rfl⟩ | ⟨_, h, rfl, rfl⟩ <;>
    first | exact absurd rfl hne | simp at h

theorem ex_oneType : OneType declsEx := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, _, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [pairD, gcdStepsD, gcdExD, STail.helper] at hm1 hm2
  rcases hm1 with ⟨rfl, rfl, -⟩ | ⟨rfl, rfl, -⟩ <;>
    rcases hm2 with ⟨rfl, h, -⟩ | ⟨rfl, h, -⟩ <;> first | rfl | simp at h

theorem ex_oneBest : OneBest (funFirst declsEx) :=
  oneBest_of_subsingleton _ fun {f ts c c'} h1 h2 => by
    obtain ⟨d, σs⟩ := c
    obtain ⟨d', σs'⟩ := c'
    obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, _⟩⟩ := h1 <;>
      obtain ⟨hm', ⟨τ', ps', B', rfl, rfl, hts'⟩ | ⟨hd', τ', ps', B', rfl, _⟩⟩ := h2 <;>
      simp [pairD, gcdStepsD, gcdExD, STail.helper] at hm hm'
    rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ <;>
      rcases hm' with ⟨rfl, h, rfl, rfl⟩ | ⟨rfl, h, rfl, rfl⟩ <;>
      first | rfl | simp at h

theorem ex_oneReq :
    ∀ d ∈ listingEx.decls, ∀ h, d.header = some h → OneReq listingEx.decls h.reqs := by
  intro d hd h hh
  simp [Program.decls, Item.decls] at hd
  rcases hd with rfl | rfl | rfl <;> simp [Decl.header, pairD, gcdStepsD, gcdExD, STail.helper] at hh

/-- **The read program is admitted**, at the ranking `funFirst`: the
conditions of Table `tab:kernel-conditions` hold, the guard of `%` by the
choice included. -/
theorem listingEx_admitted : listingEx.admitted (funFirst listingEx.decls) := by
  refine ⟨listingEx_ok, ?_, ?_, ?_, ?_, ?_, ?_, noSelf_of_check rfl, ex_unique,
    ex_oneBest, ex_oneType, ex_oneReq, ex_coherent,
    coherentSq_of_shape (oneShape_of_check rfl)⟩
  · simp [Program.decls, Item.decls, Decl.Cond, Body.Cond, Step.Guarded, Expr.Guarded,
      Expr.GuardedL, guards, readOnly, pairD, gcdStepsD, gcdExD, STail.helper, STail.read,
      declChain, gcdTail, gcdExit, SExit.read, SExit.stepRead, S4, Four.zeroTest]
  · simp [Item.tests, Expr.Guarded, Expr.GuardedL, gcdTest]
  · simp [Program.decls, Item.decls, Decl.Fresh, Body.Fresh, pairD, gcdStepsD, gcdExD,
      STail.helper, STail.read, declChain, gcdTail, gcdExit, SExit.read]
  · simp [ItemsSat, Decl.Sat, Body.Sat, Step.Sat, Expr.Sat, Expr.SatL, pairD, gcdStepsD, gcdExD,
      STail.helper, STail.read, declChain, gcdTail, gcdExit, SExit.read, SExit.stepRead, gcdTest]
  · simp [Program.decls, Item.decls, Decl.Deducible, pairD, gcdStepsD, gcdExD, STail.helper]
  · simp [ItemsReq, Decl.reqCalls, Decl.fname, pairD, gcdStepsD, gcdExD, STail.helper]

/-! ### The bound `b` suffices -/

/-- While the second component is not zero, a step makes it smaller: after
`k` steps it is zero or at least `k` below where it started. -/
theorem euclid_b_drop (p : BitVec 32 × BitVec 32) :
    ∀ k, (Nat.repeat euclid k p).2.toNat = 0 ∨ (Nat.repeat euclid k p).2.toNat + k ≤ p.2.toNat
  | 0 => .inr (Nat.le_refl _)
  | k + 1 => by
    show (euclid (Nat.repeat euclid k p)).2.toNat = 0 ∨
      (euclid (Nat.repeat euclid k p)).2.toNat + (k + 1) ≤ p.2.toNat
    rw [euclid_b]
    by_cases h0 : (Nat.repeat euclid k p).2.toNat = 0
    · simp [h0]
    · simp only [h0, ite_false]
      have hlt := Nat.mod_lt (Nat.repeat euclid k p).1.toNat (Nat.pos_of_ne_zero h0)
      rcases euclid_b_drop p k with h | h
      · exact absurd h h0
      · right; omega

/-- **After `b` steps from `(a, b)` the first component is the greatest
common divisor.** -/
theorem euclid_b_steps (a b : BitVec 32) :
    (Nat.repeat euclid b.toNat (a, b)).1.toNat = Nat.gcd a.toNat b.toNat := by
  have h := gcd_n (a, b) b.toNat
  have h0 : (Nat.repeat euclid b.toNat (a, b)).2.toNat = 0 := by
    rcases euclid_b_drop (a, b) b.toNat with h | h
    · exact h
    · simp only at h; omega
  rw [h0, Nat.gcd_zero_right] at h
  exact h

/-! ### Evaluation -/

/-- `static_cast<size_t>(b)` counts `b` steps. -/
theorem count_b (b : BitVec 32) : S4.count (Four.castFn .size (.uint b)) = b.toNat := by
  have := b.isLt
  simp [Four.count, Four.castFn, Four.V.toInt, Four.V.toNat]
  omega

/-- One step of the reading's loop, `p = p.b != 0u ? Pair{p.b, p.a % p.b} : p;`,
is a step of `euclid`, at both branches. -/
theorem gcdEx_step (P : List (Decl S4)) (hP : pairD ∈ P) (η : Env S4) (i c : Value S4)
    (q : BitVec 32 × BitVec 32) :
    EStep P (("i", i) :: ("p", pairV q) :: ("n", c) :: η) gcdExit.stepRead (pairV (euclid q)) := by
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

/-- The reading's loop, from `p = (a, b)`: `b` steps of `euclid`. -/
theorem gcdEx_loop (P : List (Decl S4)) (hP : pairD ∈ P) (a b : BitVec 32) :
    EBody P (("p", pairV (a, b)) :: gcdEnv a b) (gcdExit.read "n")
      (pairV (Nat.repeat euclid b.toNat (a, b))) := by
  refine .E_Decl (.E_Cast (.E_Var rfl) rfl) ?_
  refine .E_Loop (c := Four.castFn .size (.uint b))
    (w := fun k => pairV (Nat.repeat euclid k (a, b))) rfl rfl
    (fun k _ => gcdEx_step P hP _ _ _ _) ?_
  show _ = pairV (Nat.repeat euclid (S4.count (Four.castFn .size (.uint b))) (a, b))
  rw [count_b]

/-- The body of `gcd_steps`. -/
theorem gcdSteps_body (P : List (Decl S4)) (hP : pairD ∈ P) (a b : BitVec 32) :
    EBody P (gcdEnv a b) (declChain gcdTail.locals gcdTail.loop)
      (pairV (Nat.repeat euclid b.toNat (a, b))) :=
  .E_Decl (.E_Agg (.cons (.E_Var rfl) (.cons (.E_Var rfl) .nil))) (gcdEx_loop P hP a b)

/-- The read body of `gcd`. -/
theorem gcdEx_body (P : List (Decl S4)) (hP : pairD ∈ P) (hS : gcdStepsD ∈ P) (a b : BitVec 32) :
    EBody P (gcdEnv a b) (gcdTail.read "gcd_steps" gcdPs)
      (.atom (.uint (Nat.repeat euclid b.toNat (a, b)).1)) :=
  .E_Decl (.E_Call hS rfl (.cons (.E_Var rfl) (.cons (.E_Var rfl) .nil)) (gcdSteps_body P hP a b))
    (.E_Return (.E_Mem (k := 0) (.E_Var rfl) rfl hP rfl rfl))

theorem gcdEx_eval (P : List (Decl S4)) (hP : pairD ∈ P) (hS : gcdStepsD ∈ P) (hG : gcdExD ∈ P)
    (η : Env S4) (a b : BitVec 32) :
    Eval P η (.call "gcd" [tUint, tUint] [.const (.uint a), .const (.uint b)])
      (.atom (.uint (Nat.repeat euclid b.toNat (a, b)).1)) :=
  .E_Call hG rfl (.cons .E_Const (.cons .E_Const .nil)) (gcdEx_body P hP hS a b)

/-- **`gcd(a, b)` is the greatest common divisor**, at every pair of
arguments of 32 bits, among the read declarations. -/
theorem gcdEx_eq (η : Env S4) (a b : BitVec 32) :
    ∃ g : BitVec 32, g.toNat = Nat.gcd a.toNat b.toNat ∧
      Eval declsEx η (.call "gcd" [tUint, tUint] [.const (.uint a), .const (.uint b)]) (.atom (.uint g)) :=
  ⟨_, euclid_b_steps a b, gcdEx_eval declsEx (by mem) (by mem) (by mem) η a b⟩

theorem listingEx_holds : listingEx.holds := by
  items
  unfold TestHolds
  have := gcdEx_eval declsEx (by mem) (by mem) (by mem) [] (BitVec.ofNat 32 12) (BitVec.ofNat 32 18)
  have h6 : S4.tt = S4.binFn .eq (.uint (Nat.repeat euclid (BitVec.ofNat 32 18).toNat
      (BitVec.ofNat 32 12, BitVec.ofNat 32 18)).1) (.uint (BitVec.ofNat 32 6)) := by decide +kernel
  fe

/-- **The image of `gcd(a, b)` is the constant of the greatest common
divisor**, under any target. -/
theorem gcdEx_image (T : Target S4) {tds : List (Tm S4)} (hD : DTrs listingEx.decls tds) (a b : BitVec 32) :
    ∃ g : BitVec 32, g.toNat = Nat.gcd a.toNat b.toNat ∧
      ∀ w, T.ev (genv tds) (.app (.var (.glob 2)) [.const (.uint a), .const (.uint b)]) w ↔
        w = .const (.uint g) := by
  have hvs : VTys listingEx.decls [.atom (.uint a), .atom (.uint b)] (gcdPs.map Param.ty) :=
    .cons (.atom rfl) (.cons (.atom rfl) .nil)
  obtain ⟨v, _, hu, hev, _⟩ := call_agreement T listingEx listingEx_admitted hD (i := 2) rfl hvs
  have e := hu _ (gcdEx_body declsEx (by mem) (by mem) a b)
  subst e
  exact ⟨_, euclid_b_steps a b, hev⟩

/-! ### The body as written -/

/-- `static_cast<size_t>(b)` has at most one value. -/
theorem gcdExit_bound_det {P : List (Decl S4)} {η : Env S4} {u u' : Value S4}
    (h : Eval P η gcdExit.bound u) (h' : Eval P η gcdExit.bound u') : u = u' := by
  cases h with
  | E_Cast he hw =>
    cases h' with
    | E_Cast he' hw' =>
      cases he with
      | E_Var hl =>
        cases he' with
        | E_Var hl' =>
          rw [hl] at hl'; cases hl'; subst hw hw'; rfl

/-- `p.b` has at most one value, `Pair` being the only struct of its name. -/
theorem pB_det {η : Env S4} {u u' : Value S4} (h : Eval declsEx η pB u) (h' : Eval declsEx η pB u') :
    u = u' := by
  cases h with
  | E_Mem he hh hm hk hv =>
    cases h' with
    | E_Mem he' hh' hm' hk' hv' =>
      cases he with
      | E_Var hl =>
        cases he' with
        | E_Var hl' =>
          rw [hl] at hl'; cases hl'
          simp only [Ty.head, Option.some.injEq] at hh hh'
          subst hh hh'
          obtain ⟨-, rfl, -⟩ := ex_unique.struct hm hm'
          rw [hk] at hk'; cases hk'
          rw [hv] at hv'; cases hv'; rfl

/-- `p.b != 0u` has at most one value. -/
theorem gcdExit_cond_det {η : Env S4} {u u' : Value S4} (h : Eval declsEx η gcdExit.cond u)
    (h' : Eval declsEx η gcdExit.cond u') : u = u' := by
  cases h with
  | E_Op h₁ h₂ e =>
    cases h' with
    | E_Op h₁' h₂' e' =>
      have := pB_det h₁ h₁'; cases this
      cases h₂; cases h₂'; subst e e'; rfl

theorem gcdTail_fv : ∀ z ∈ gcdTail.res.fv, z = gcdTail.var ∨ z ∉ gcdTail.locals.map (fun d => d.2.1) := by
  intro z hz
  simp [gcdTail, pA, Expr.fv] at hz
  exact .inl hz

/-- **The body of `gcd` as written has exactly one value at each pair of
arguments of 32 bits, their greatest common divisor**: the standard's
evaluation of the early exit (`SExit.Run`) and of the body after it
(`STail.Run`), at the values of the parameters, among the read
declarations (where `gcd_steps` is the reading's).  By `exit_eval` and
`tail_eval` a value as written is one of the read body, which has one
(`functions_total`); by `exit_eval_inv`, that one is a value as written. -/
theorem gcdEx_written (a b : BitVec 32) :
    ∃ g : BitVec 32, g.toNat = Nat.gcd a.toNat b.toNat ∧
      ∀ v, gcdTail.Val declsEx (gcdExit.Val declsEx) (gcdEnv a b) v ↔ v = .atom (.uint g) := by
  refine ⟨_, euclid_b_steps a b, fun v => ⟨fun h => ?_, fun h => ?_⟩⟩
  · have h' := STail.Run.mono (fun η w hw => exit_eval gcdExit gcdExit_names
      (fun _ _ h1 h2 => gcdExit_bound_det h1 h2) hw) h
    have hr := tail_eval gcdTail (P := declsEx) (hd := by mem) (by decide) rfl gcdTail_fv h'
    have hvs : VTys listingEx.decls [.atom (.uint a), .atom (.uint b)] (gcdPs.map Param.ty) :=
      .cons (.atom rfl) (.cons (.atom rfl) .nil)
    obtain ⟨v₀, _, _, hu⟩ := functions_total listingEx listingEx_admitted
      (τ := tUint) (f := "gcd") (ps := gcdPs) (B := gcdTail.read "gcd_steps" gcdPs) (by mem) _ hvs
    rw [hu _ hr, hu _ (gcdEx_body declsEx (by mem) (by mem) a b)]
  · subst h
    refine .decl (.E_Agg (.cons (.E_Var rfl) (.cons (.E_Var rfl) .nil))) (.ret (w := pairV (Nat.repeat euclid b.toNat (a, b))) ?_ ?_)
    · exact exit_eval_inv gcdExit gcdExit_names (fun _ _ _ _ h1 h2 => gcdExit_cond_det h1 h2)
        (gcdEx_loop declsEx (by mem) a b)
    · exact .E_Mem (k := 0) (.E_Var rfl) rfl (by mem) rfl rfl

end Listings

end Jlt.Featherweight
