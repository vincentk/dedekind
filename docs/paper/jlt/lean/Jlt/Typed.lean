import Jlt.Record

/-!
# Typing for statements, and the check at the definition of `times`

`Types.HasTy` types expression trees.  `StTy` types a body that is a statement
(`Local.Stmt`), with `HasTy`, or any other judgement `J` of trees, for the
expressions inside.  Each variable in scope, parameter or local, has a type and
is modifiable or not; an assignment needs the variable's type exactly; a
condition has the truth type; a `return` gives the result type; a declaration
introduces a modifiable local of the type of its initialiser.  The only loop
is the counted loop `for (size_t i = 0; i < n; ++i) s` (`cfor`), with a counter
and a bound of the count type, neither of them assigned in `s`.

* `st_total`: a typed body, in a frame whose objects hold values of the
  variables' types, runs to exactly one outcome (`Local.det`), falls through or
  returns a value of the result type, keeps the types of the store, and returns
  wherever `rets` says it must.  `use_total`: a use of a template whose instance
  is so typed has exactly one value, of the result type, and leaves the store.
* `st_map`, `WTF_of_arch`: the typing transports along a `Generic.Ren`, so
  typed at the archetype is typed at every choice, for statements.
  `st_inst`: putting typed required expressions in keeps the typing.
* `times_arch`, `times_typed`, `times_defined`: Listing 3's `times`, with
  archetypes for `F` and for `T`, passes the check at the definition, and every
  use whose record supplies `f(a)` at the chosen types has one value of type `T`.

Not here: the join of the machine's value at a use of `times` to the normal
form of the paper's image `π₁ (iter (nat n) (λp. (q.call f (π₁ p), inc (π₂ p)))
(x, 0))`.  Two things block it in `Jlt.Templates`, and no definition there is
changed to force it.  First, `Tree.loop f k n z cs` iterates a plain definition
`f` (`Tree.WF` asks that its body call no field), `Tgt.loop` takes no record,
and `beta_loop` unfolds it by `stepN`, whose steps are `T.call f`, which
`beta_call` reads in the record `.own`: the image of a step never sees the
record of a use, while the paper's step has `q` free.  Second, `Eval` and
`image` read trees, not statements, so a body of `times` has no image until a
translation takes the shape `cfor K zs b (x = e); return x;` to a `Tree.loop`.
What would unblock it: a loop whose step is a use, `loop f k gs n z cs` with
the record `gs`, `Eval.loop` reading `Tree.inst gs d.body`, `Tgt.loop` taking a
`Rec S` and `stepN` stepping by `T.use f (k + 2) R`; and that translation,
with `Local.loop_iff` stated for a step tree with captured values in place of
`stepCall f`.  Without a change, the join holds of the instance only, `q.call`
already replaced by the call of `g`: with the step `s(x, i, f) = g(f, x)` a
plain definition, `Record.times_use`, an `Eval.loop` derivation and
`Templates.values` compose.  That is the instance's image, not the template's,
and it is not written here.
-/

set_option autoImplicit false

namespace Jlt.Typed

open Jlt.Templates Jlt.Local
open Jlt.Machine (Modes Mode Store Holds alloc alloc_get bindings binding)

section General

variable {S : Sig} {St : Std S}

/-! ## The judgement -/

/-- A context with one more variable, at the top. -/
def ext {α : Type} {n : Nat} (Γ : Fin n → α) (a : α) : Fin (n + 1) → α :=
  fun i => if h : i.val < n then Γ ⟨i.val, h⟩ else a

theorem ext_cs {α : Type} {n : Nat} (Γ : Fin n → α) (a : α) (i : Fin n) : ext Γ a i.castSucc = Γ i := by
  simp [ext]

theorem ext_last {α : Type} {n : Nat} (Γ : Fin n → α) (a : α) : ext Γ a (Fin.last n) = a := by
  simp [ext]

theorem ext_map {α β : Type} {n : Nat} (f : α → β) (Γ : Fin n → α) (a : α) :
    (fun i => f (ext Γ a i)) = ext (fun i => f (Γ i)) (f a) := by
  funext i; simp only [ext]; split <;> rfl

theorem push_loc {n : Nat} (F : Frame n) (l : Nat) : (F.push l).loc = ext F.loc l := rfl

/-- The forms of the counted loop: the literal `0`, `<` and `++` at the count type. -/
structure Cnt (S : Sig) where
  zF : S.Form
  ltF : S.Form
  incF : S.Form

/-- What the counted loop asks of them: `Local.Counter`, and a literal `0`
that is the index `0`. -/
structure CntOK (St : Std S) (K : Cnt S) : Prop where
  counter : Counter St K.ltF K.incF
  zA : S.arity K.zF = 0
  zero : ∀ vs, St.op K.zF vs = some (St.index 0)

/-- `for (size_t i = 0; i < b; ++i) s`, by [stmt.for]/1 (`Local.forD`): the
counter is the new variable at the top, `b` a variable in scope. -/
def cfor (K : Cnt S) {n : Nat} (zs : Fin (S.arity K.zF) → Tree S n) (b : Fin n)
    (s : Stmt S (n + 1)) : Stmt S n :=
  forD (.form K.zF zs) (.form K.ltF (two (.param (Fin.last n)) (.param b.castSucc)))
    (.assign (Fin.last n) (.form K.incF (fun _ => .param (Fin.last n)))) s

/-- The statement assigns no value to the variable `i`. -/
def noAsg : {n : Nat} → Fin n → Stmt S n → Prop
  | _, _, .ret _ => True
  | _, _, .skip => True
  | _, i, .decl _ s => noAsg i.castSucc s
  | _, i, .assign j _ => j ≠ i
  | _, i, .seq a b => noAsg i a ∧ noAsg i b
  | _, i, .ite _ a b => noAsg i a ∧ noAsg i b
  | _, i, .loop _ s => noAsg i s

/-- The statement returns on every path that ends: a `return`, a sequence one
of whose parts returns, a choice both of whose branches return.  A loop may run
no time, so it does not count. -/
def rets : {n : Nat} → Stmt S n → Prop
  | _, .ret _ => True
  | _, .decl _ s => rets s
  | _, .seq a b => rets a ∨ rets b
  | _, .ite _ a b => rets a ∧ rets b
  | _, _ => False

/-- Every tree in the statement has the property `P`. -/
def allT (P : (n : Nat) → Tree S n → Prop) : {n : Nat} → Stmt S n → Prop
  | n, .ret t => P n t
  | _, .skip => True
  | n, .decl t s => P n t ∧ allT P s
  | n, .assign _ t => P n t
  | _, .seq a b => allT P a ∧ allT P b
  | n, .ite c a b => P n c ∧ allT P a ∧ allT P b
  | n, .loop c s => P n c ∧ allT P s

/-- A judgement of trees: at `n` variables of the types `Γ`, the tree has the type `τ`. -/
abbrev Ex (Ty : Type) (S : Sig) := (n : Nat) → (Fin n → Ty) → Tree S n → Ty → Prop

/-- `Types.HasTy` as such a judgement. -/
abbrev hasTy (Y : Types.TypeSystem St) (E : Nat → Types.Scheme Y.Ty) (N : Types.Names Y.Ty) : Ex Y.Ty S :=
  fun _ Γ t τ => Types.HasTy Y E N Γ t τ

/-- **Typing of statements.**  `StTy Y K J ρ Γ μ s`: the statement `s` is well
typed where the variables have the types `Γ` and are modifiable where `μ` says
so, the trees in it are typed by `J`, and a `return` gives the type `ρ`.

The judgement is strict.  C++ converts the right operand of `=` to the type of
the left implicitly ([expr.ass]/3, [conv]); here an assignment needs the
variable's type exactly, the identity being the only conversion.  A conversion
is an operator in the tree, as it is a node of the compiler's resolved tree
(`static_cast<T>(e)`, [expr.static.cast]), and so it is typed as a form.  An
object declared `const` is not modifiable ([basic.type.qualifier]/1,
[expr.ass]/1), and neither is a parameter by reference to const; a local is
modifiable.  A condition has the truth type, with no contextual conversion to
`bool` ([conv.general]/4).  The only loop is `cfor`: its counter is a new local
of the count type, initialised by the literal `0`, its bound a variable of the
count type, and the body assigns neither.  `while` and other `for` loops are
not typed, as their ending is not a matter of types (Rule 3). -/
inductive StTy (Y : Types.TypeSystem St) (K : Cnt S) (J : Ex Y.Ty S) (ρ : Y.Ty) :
    {n : Nat} → (Fin n → Y.Ty) → (Fin n → Bool) → Stmt S n → Prop where
  | ret {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {t : Tree S n} :
      J n Γ t ρ → StTy Y K J ρ Γ μ (.ret t)
  | skip {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} : StTy Y K J ρ Γ μ .skip
  | decl {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {t : Tree S n} {s : Stmt S (n + 1)} {τ : Y.Ty} :
      J n Γ t τ → StTy Y K J ρ (ext Γ τ) (ext μ true) s → StTy Y K J ρ Γ μ (.decl t s)
  | assign {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {t : Tree S n} (i : Fin n) :
      μ i = true → J n Γ t (Γ i) → StTy Y K J ρ Γ μ (.assign i t)
  | seq {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {a b : Stmt S n} :
      StTy Y K J ρ Γ μ a → StTy Y K J ρ Γ μ b → StTy Y K J ρ Γ μ (.seq a b)
  | ite {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {c : Tree S n} {a b : Stmt S n} :
      J n Γ c Y.truth → StTy Y K J ρ Γ μ a → StTy Y K J ρ Γ μ b → StTy Y K J ρ Γ μ (.ite c a b)
  | loop {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {s : Stmt S (n + 1)}
      (zs : Fin (S.arity K.zF) → Tree S n) (b : Fin n) :
      Γ b = Y.count → StTy Y K J ρ (ext Γ Y.count) (ext μ true) s →
      noAsg (Fin.last n) s → noAsg b.castSucc s → StTy Y K J ρ Γ μ (cfor K zs b s)

/-! ## Transport: renaming, other judgements of trees, instantiation -/

/-- A typing transports along a map of types that keeps the truth and the count
types, where the judgement of trees does. -/
theorem st_map {Y : Types.TypeSystem St} {K : Cnt S} {J J' : Ex Y.Ty S} (f : Y.Ty → Y.Ty)
    (hf : ∀ n Γ t τ, J n Γ t τ → J' n (fun i => f (Γ i)) t (f τ))
    (ht : f Y.truth = Y.truth) (hc : f Y.count = Y.count) {ρ : Y.Ty} {n : Nat} {Γ : Fin n → Y.Ty}
    {μ : Fin n → Bool} {s : Stmt S n} (h : StTy Y K J ρ Γ μ s) :
    StTy Y K J' (f ρ) (fun i => f (Γ i)) μ s := by
  induction h with
  | ret hj => exact .ret (hf _ _ _ _ hj)
  | skip => exact .skip
  | decl hj _ ih => rw [ext_map] at ih; exact .decl (hf _ _ _ _ hj) ih
  | assign i hm hj => exact .assign i hm (hf _ _ _ _ hj)
  | seq _ _ iha ihb => exact .seq iha ihb
  | ite hj _ _ iha ihb => exact .ite (ht ▸ hf _ _ _ _ hj) iha ihb
  | loop zs b hb _ h1 h2 ih =>
    rw [ext_map, hc] at ih; exact .loop zs b (by rw [hb, hc]) ih h1 h2

/-- A typing by `J` is one by `J'` where every tree of the statement has a
property `P` under which `J` gives `J'`. -/
theorem st_mono {Y : Types.TypeSystem St} {K : Cnt S} {J J' : Ex Y.Ty S} (P : (n : Nat) → Tree S n → Prop)
    (hP : ∀ n Γ t τ, J n Γ t τ → P n t → J' n Γ t τ) {ρ : Y.Ty} {n : Nat} {Γ : Fin n → Y.Ty}
    {μ : Fin n → Bool} {s : Stmt S n} (h : StTy Y K J ρ Γ μ s) : allT P s → StTy Y K J' ρ Γ μ s := by
  induction h with
  | ret hj => exact fun ha => .ret (hP _ _ _ _ hj ha)
  | skip => exact fun _ => .skip
  | decl hj _ ih => exact fun ha => .decl (hP _ _ _ _ hj ha.1) (ih ha.2)
  | assign i hm hj => exact fun ha => .assign i hm (hP _ _ _ _ hj ha)
  | seq _ _ iha ihb => exact fun ha => .seq (iha ha.1) (ihb ha.2)
  | ite hj _ _ iha ihb => exact fun ha => .ite (hP _ _ _ _ hj ha.1) (iha ha.2.1) (ihb ha.2.2)
  | loop zs b hb _ h1 h2 ih => exact fun ha => .loop zs b hb (ih ha.2.2.1) h1 h2

theorem noAsg_inst (fs : Nat → (m : Nat) → Tree S m) {n : Nat} (s : Stmt S n) :
    ∀ i, noAsg i (s.inst fs) ↔ noAsg i s := by
  induction s with
  | decl _ _ ih => intro i; exact ih i.castSucc
  | seq _ _ iha ihb => intro i; exact and_congr (iha i) (ihb i)
  | ite _ _ _ iha ihb => intro i; exact and_congr (iha i) (ihb i)
  | loop _ _ ih => intro i; exact ih i
  | _ => intro i; exact Iff.rfl

theorem rets_inst (fs : Nat → (m : Nat) → Tree S m) {n : Nat} (s : Stmt S n) :
    rets (s.inst fs) ↔ rets s := by
  induction s with
  | decl _ _ ih => exact ih
  | seq _ _ iha ihb => exact or_congr iha ihb
  | ite _ _ _ iha ihb => exact and_congr iha ihb
  | _ => exact Iff.rfl

theorem inst_cfor (fs : Nat → (m : Nat) → Tree S m) (K : Cnt S) {n : Nat}
    (zs : Fin (S.arity K.zF) → Tree S n) (b : Fin n) (s : Stmt S (n + 1)) :
    (cfor K zs b s).inst fs = cfor K (fun j => Tree.inst fs (zs j)) b (s.inst fs) := by
  simp only [cfor, forD, Stmt.inst, Tree.inst]
  congr; funext j; unfold two; split <;> rfl

/-- **Instantiation keeps the typing**: `Types.inst_typed` at each tree. -/
theorem st_inst {Y : Types.TypeSystem St} {E : Nat → Types.Scheme Y.Ty} {K : Cnt S} {N N' : Types.Names Y.Ty}
    (fs : Nat → (m : Nat) → Tree S m)
    (hfs : ∀ r m, Types.HasTy Y E N' (fun i : Fin m => N.dom r m i.val) (fs r m) (N.cod r m))
    {ρ : Y.Ty} {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {s : Stmt S n}
    (h : StTy Y K (hasTy Y E N) ρ Γ μ s) : StTy Y K (hasTy Y E N') ρ Γ μ (s.inst fs) := by
  induction h with
  | ret hj => exact .ret (Types.inst_typed fs hfs hj)
  | skip => exact .skip
  | decl hj _ ih => exact .decl (Types.inst_typed fs hfs hj) ih
  | assign i hm hj => exact .assign i hm (Types.inst_typed fs hfs hj)
  | seq _ _ iha ihb => exact .seq iha ihb
  | ite hj _ _ iha ihb => exact .ite (Types.inst_typed fs hfs hj) iha ihb
  | loop zs b hb _ h1 h2 ih =>
    rw [inst_cfor]
    exact .loop _ b hb ih ((noAsg_inst fs _ _).mpr h1) ((noAsg_inst fs _ _).mpr h2)

/-! ## The archetype, for statements -/

/-- **Substitution for statements**: `Generic.ren_typed` at each tree. -/
theorem ren_st {Y : Types.TypeSystem St} {E : Nat → Types.Scheme Y.Ty} {K : Cnt S} (r : Generic.Ren Y E)
    {N : Types.Names Y.Ty} {ρ : Y.Ty} {n : Nat} {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {s : Stmt S n}
    (h : StTy Y K (hasTy Y E N) ρ Γ μ s) :
    StTy Y K (hasTy Y E (Generic.rename r.ty N)) (r.ty ρ) (fun i => r.ty (Γ i)) μ s :=
  st_map r.ty (fun _ _ _ _ hj => Generic.ren_typed r hj) r.truth r.count h

/-- `Types.WT` for programs whose definitions are statements: each body is
typed at every choice of its scheme, its parameters modifiable where `μ` says. -/
def WTF (Y : Types.TypeSystem St) (K : Cnt S) (E : Nat → Types.Scheme Y.Ty) (μ : Nat → Nat → Bool)
    (ds : List (Fn S)) : Prop :=
  ∀ (g : Nat) (D : Fn S), ds[g]? = some D → ∀ c : (E g).Choice,
    StTy Y K (hasTy Y E ((E g).names c)) ((E g).cod c) (fun i : Fin D.params => (E g).dom c i.val)
      (fun i => μ g i.val) D.body

/-- One body typed at one choice `a` is typed at every choice `c` that is `a` renamed. -/
theorem st_of_arch {Y : Types.TypeSystem St} {E : Nat → Types.Scheme Y.Ty} {K : Cnt S} {g : Nat}
    {a c : (E g).Choice} (r : Generic.Ren Y E) (hr : r.ch g a = c) {n : Nat} {μ : Fin n → Bool}
    {s : Stmt S n} (HA : StTy Y K (hasTy Y E ((E g).names a)) ((E g).cod a)
      (fun i : Fin n => (E g).dom a i.val) μ s) :
    StTy Y K (hasTy Y E ((E g).names c)) ((E g).cod c) (fun i : Fin n => (E g).dom c i.val) μ s := by
  have h := ren_st r HA
  have e : (fun i : Fin n => r.ty ((E g).dom a i.val)) = fun i => (E g).dom c i.val :=
    funext fun i => by rw [← r.dom, hr]
  rw [e, ← r.names, ← r.cod, hr] at h
  exact h

/-- **Typed at the archetype, typed at every choice**, for statement bodies:
`Generic.WT_of_arch` for `WTF`. -/
theorem WTF_of_arch {Y : Types.TypeSystem St} {E : Nat → Types.Scheme Y.Ty} {K : Cnt S} {μ : Nat → Nat → Bool}
    (ds : List (Fn S)) (a : ∀ g, (E g).Choice) (r : ∀ g, (E g).Choice → Generic.Ren Y E)
    (hr : ∀ g c, (r g c).ch g (a g) = c)
    (HA : ∀ (g : Nat) (D : Fn S), ds[g]? = some D → StTy Y K (hasTy Y E ((E g).names (a g)))
      ((E g).cod (a g)) (fun i : Fin D.params => (E g).dom (a g) i.val) (fun i => μ g i.val) D.body) :
    WTF Y K E μ ds :=
  fun g D hD c => st_of_arch (r g c) (hr g c) (HA g D hD)

/-! ## Totality on the machine -/

variable {M : Modes} {ds : List (Fn S)}

/-- The objects of the variables hold values of their types. -/
def Good (Y : Types.TypeSystem St) {n : Nat} (Γ : Fin n → Y.Ty) (F : Frame n) (σ : Store St) : Prop :=
  ∀ i, ∃ v, σ[F.loc i]? = some v ∧ Y.mem (Γ i) v

/-- The frame suits the statement: the base is in the store; a modifiable
variable is writable and at or above the base; a writable object is named by
one variable only. -/
def Fr {n : Nat} (μ : Fin n → Bool) (F : Frame n) (σ : Store St) : Prop :=
  F.base ≤ σ.length ∧ (∀ i, μ i = true → F.wr i = true ∧ F.base ≤ F.loc i) ∧
    ∀ i j, F.wr i = true → F.loc i = F.loc j → i = j

/-- The judgement of trees that the machine gives: from every store whose
objects hold values of the types `Γ`, the tree runs to a value of the type `τ`
and leaves the store. -/
def Sem (Y : Types.TypeSystem St) (M : Modes) (ds : List (Fn S)) : Ex Y.Ty S :=
  fun n Γ t τ => ∀ (F : Frame n) (σ : Store St), Good Y Γ F σ →
    ∃ v, X St M ds F σ (.ex t) (.val v) σ ∧ Y.mem τ v

/-- A statement's outcome: it falls through, or returns a value of the type `ρ`. -/
def Out (Y : Types.TypeSystem St) (ρ : Y.Ty) (o : Res St.Val) : Prop :=
  o = .fell ∨ ∃ v, o = .ret v ∧ Y.mem ρ v

theorem good_lt {Y : Types.TypeSystem St} {n : Nat} {Γ : Fin n → Y.Ty} {F : Frame n} {σ : Store St}
    (h : Good Y Γ F σ) (i : Fin n) : F.loc i < σ.length := by
  obtain ⟨_, hv, _⟩ := h i; exact (List.getElem?_eq_some_iff.mp hv).1

theorem good_push {Y : Types.TypeSystem St} {n : Nat} {Γ : Fin n → Y.Ty} {F : Frame n} {σ : Store St}
    (h : Good Y Γ F σ) {τ : Y.Ty} {v : St.Val} (hv : Y.mem τ v) :
    Good Y (ext Γ τ) (F.push σ.length) (σ ++ [v]) := by
  intro i
  rw [push_loc]; simp only [ext]; split
  · rename_i hi; obtain ⟨w, hw, hm⟩ := h ⟨i.val, hi⟩
    exact ⟨w, by rw [List.getElem?_append_left (good_lt h _)]; exact hw, hm⟩
  · exact ⟨v, by simp, hv⟩

theorem good_pop {Y : Types.TypeSystem St} {n : Nat} {Γ : Fin n → Y.Ty} {F : Frame n} {σ τ' : Store St}
    (h0 : Good Y Γ F σ) (h : ∀ i : Fin n, ∃ v, τ'[F.loc i]? = some v ∧ Y.mem (Γ i) v) :
    Good Y Γ F (τ'.take σ.length) := by
  intro i; obtain ⟨v, hv, hm⟩ := h i
  exact ⟨v, by rw [List.getElem?_take]; simp only [good_lt h0 i, ite_true]; exact hv, hm⟩

theorem good_old {Y : Types.TypeSystem St} {n : Nat} {Γ : Fin n → Y.Ty} {F : Frame n} {l : Nat}
    {τ : Y.Ty} {σ : Store St} (h : Good Y (ext Γ τ) (F.push l) σ) (i : Fin n) :
    ∃ v, σ[F.loc i]? = some v ∧ Y.mem (Γ i) v := by
  have := h i.castSucc; rwa [push_loc, ext_cs, ext_cs] at this

theorem fr_push {n : Nat} {μ : Fin n → Bool} {F : Frame n} {σ τ : Store St} (hF : Fr μ F σ)
    (hl : ∀ i, F.loc i < σ.length) (hτ : σ.length ≤ τ.length) :
    Fr (ext μ true) (F.push σ.length) τ := by
  obtain ⟨hb, hm, hu⟩ := hF
  refine ⟨Nat.le_trans hb hτ, fun i hi => ?_, fun i j hi hij => ?_⟩
  · simp only [Frame.push, ext] at hi ⊢; split
    · rename_i h; simp only [h, dite_true] at hi; exact hm _ hi
    · simp [hb]
  · simp only [Frame.push] at hi hij
    apply Fin.ext
    by_cases h1 : i.val < n <;> by_cases h2 : j.val < n <;> simp only [h1, h2, dite_true, dite_false] at hi hij
    · have := hu _ _ hi hij; simp only [Fin.mk.injEq] at this; exact this
    · exact absurd hij (Nat.ne_of_lt (hl _))
    · exact absurd hij.symm (Nat.ne_of_lt (hl _))
    · omega

/-- What a run keeps of the variable `i`, where the statement assigns it no
value and no other writable variable names its object. -/
def KeepsVar {n : Nat} (F : Frame n) (σ : Store St) (i : Fin n) : Code S n → Store St → Prop
  | .ex _, _ => True
  | .st s, σ' => noAsg i s → F.loc i < σ.length → (∀ j, F.wr j = true → F.loc j = F.loc i → j = i) →
      σ'[F.loc i]? = σ[F.loc i]?

/-- A variable that the statement does not assign holds its value through it. -/
theorem keep_var {n : Nat} {F : Frame n} {σ σ' : Store St} {c : Code S n} {o : Res St.Val}
    (r : X St M ds F σ c o σ') : ∀ i, KeepsVar F σ i c σ' := by
  induction r with
  | ret r => intro i _ _ _; rw [show _ = _ from keeps r]
  | skip => intro i _ _ _; rfl
  | @decl n F σ σ₁ σ₂ t s v o rt _ _ ih =>
    intro i hn hl hu
    cases (show σ₁ = σ from keeps rt)
    have h := ih i.castSucc hn (by rw [push_loc, ext_cs]; simp; omega) (fun j hj hjl => by
      rw [push_loc, ext_cs] at hjl
      simp only [Frame.push, ext] at hj hjl
      by_cases h : j.val < n
      · simp only [h, dite_true] at hj hjl
        have := hu _ hj hjl; subst this; rfl
      · simp only [h, dite_false] at hjl; omega)
    rw [push_loc, ext_cs, List.getElem?_append_left hl] at h
    rw [List.getElem?_take]; simp only [hl, ite_true]; exact h
  | @assign n F σ σ₁ j t v rt hw _ =>
    intro i hn _ hu
    cases (show σ₁ = σ from keeps rt)
    exact List.getElem?_set_ne (fun e => hn (hu j hw e))
  | seq_fell r1 _ ih1 ih2 =>
    intro i hn hl hu
    rw [ih2 i hn.2 (by rw [(keeps r1).1]; exact hl) hu, ih1 i hn.1 hl hu]
  | seq_ret _ ih => intro i hn hl hu; exact ih i hn.1 hl hu
  | ite_t rc _ _ _ iha => intro i hn hl hu; cases (show _ = _ from keeps rc); exact iha i hn.1 hl hu
  | ite_f rc _ _ _ ihb => intro i hn hl hu; cases (show _ = _ from keeps rc); exact ihb i hn.2 hl hu
  | loop_f rc _ _ => intro i _ _ _; rw [show _ = _ from keeps rc]
  | loop_t rc _ rb _ _ ihb ihl =>
    intro i hn hl hu
    cases (show _ = _ from keeps rc)
    rw [ihl i hn (by rw [(keeps rb).1]; exact hl) hu, ihb i hn hl hu]
  | loop_ret rc _ _ _ ihb => intro i hn hl hu; cases (show _ = _ from keeps rc); exact ihb i hn hl hu
  | _ => intro _; trivial

/-- The run of `cfor`'s loop from index `i`, by induction on what remains of
the count `m`, with the step `s` total by hypothesis. -/
theorem cfor_runs {Y : Types.TypeSystem St} {K : Cnt S} (HK : CntOK St K) {ρ : Y.Ty} {n : Nat}
    {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {s : Stmt S (n + 1)} (b : Fin n)
    (n1 : noAsg (Fin.last n) s) (n2 : noAsg b.castSucc s)
    (ihs : ∀ (G : Frame (n + 1)) (τ : Store St), Good Y (ext Γ Y.count) G τ → Fr (ext μ true) G τ →
      ∃ o τ', X St M ds G τ (.st s) o τ' ∧ Good Y (ext Γ Y.count) G τ' ∧ Out Y ρ o)
    (F : Frame n) (σ : Store St) (hG : Good Y Γ F σ) (hF : Fr μ F σ) {c : St.Val} {m : Nat}
    (hcm : Y.mem Y.count c) (hm : St.count c = some m) :
    ∀ r i (τ : Store St), i + r = m → τ.length = σ.length + 1 →
      (∀ j : Fin n, ∃ v, τ[F.loc j]? = some v ∧ Y.mem (Γ j) v) →
      τ[σ.length]? = some (St.index i) → τ[F.loc b]? = some c →
      ∃ o τ', X St M ds (F.push σ.length) τ (.st (.loop (.form K.ltF (two (.param (Fin.last n))
        (.param b.castSucc))) (.seq s (.assign (Fin.last n) (.form K.incF (fun _ => .param (Fin.last n)))))))
        o τ' ∧ τ'.length = σ.length + 1 ∧ (∀ j : Fin n, ∃ v, τ'[F.loc j]? = some v ∧ Y.mem (Γ j) v) ∧
        Out Y ρ o := by
  have hl := good_lt hG
  let G := F.push σ.length
  have gl : G.loc (Fin.last n) = σ.length := by simp [G, push_loc, ext_last]
  have gb : G.loc b.castSucc = F.loc b := by simp [G, push_loc, ext_cs]
  have cond : ∀ i (τ : Store St), i ≤ m → τ[σ.length]? = some (St.index i) → τ[F.loc b]? = some c →
      ∃ w, X St M ds G τ (.ex (.form K.ltF (two (.param (Fin.last n)) (.param b.castSucc)))) (.val w) τ ∧
        St.truth w = some (decide (i < m)) := by
    intro i τ hi h1 h2
    obtain ⟨w, hw, ht⟩ := HK.counter.lt i m c hm hi
    refine ⟨w, .form (vs := two (St.index i) c) (fun _ => τ) rfl (fun j => ?_) hw, ht⟩
    simp only [two]; split
    · exact .read _ (by rw [gl]; exact h1)
    · exact .read _ (by rw [gb]; exact h2)
  intro r
  induction r with
  | zero =>
    intro i τ hi hlen hold h1 h2
    obtain ⟨w, rc, ht⟩ := cond i τ (by omega) h1 h2
    exact ⟨.fell, τ, .loop_f rc (by rw [ht]; simp; omega), hlen, hold, Or.inl rfl⟩
  | succ r ih =>
    intro i τ hi hlen hold h1 h2
    obtain ⟨w, rc, ht⟩ := cond i τ (by omega) h1 h2
    have ht' : St.truth w = some true := by rw [ht]; simp; omega
    have gE : Good Y (ext Γ Y.count) G τ := by
      intro j; simp only [G, push_loc, ext]; split
      · exact hold _
      · exact ⟨_, h1, Y.index_mem c m i hcm hm (by omega)⟩
    have fE : Fr (ext μ true) G τ := fr_push hF hl (by omega)
    obtain ⟨o₁, τ₁, r₁, g₁, out₁⟩ := ihs G τ gE fE
    have hlen₁ : τ₁.length = σ.length + 1 := by rw [(keeps r₁).1, hlen]
    rcases out₁ with rfl | ⟨v, rfl, hv⟩
    · have hu : ∀ (k : Fin (n + 1)), ∀ j, G.wr j = true → G.loc j = G.loc k → j = k :=
        fun k j hj hjk => fE.2.2 j k hj hjk
      have k1 := keep_var r₁ (Fin.last n) n1 (by rw [gl, hlen]; omega) (hu _)
      have k2 := keep_var r₁ b.castSucc n2 (by rw [gb, hlen]; exact Nat.lt_succ_of_lt (hl b)) (hu _)
      rw [gl, h1] at k1; rw [gb, h2] at k2
      have ri : X St M ds G τ₁ (.ex (.form K.incF (fun _ => .param (Fin.last n)))) (.val (St.index (i + 1))) τ₁ :=
        .form (vs := fun _ => St.index i) (fun _ => τ₁) rfl (fun _ => .read _ (by rw [gl]; exact k1))
          (HK.counter.inc i)
      have ra := X.assign (i := Fin.last n) ri (by simp [G, Frame.push]) (by rw [gl]; exact hF.1)
      have hl₁ : σ.length < τ₁.length := by omega
      obtain ⟨o, τ', rl, hlen', hold', out⟩ := ih (i + 1) (τ₁.set (G.loc (Fin.last n)) (St.index (i + 1)))
        (by omega) (by rw [List.length_set, hlen₁])
        (fun j => by
          obtain ⟨v, hv, hm⟩ := good_old g₁ j
          exact ⟨v, by rw [gl, List.getElem?_set_ne (Nat.ne_of_gt (hl j))]; exact hv, hm⟩)
        (by rw [gl, List.getElem?_set_self hl₁])
        (by rw [gl, List.getElem?_set_ne (Nat.ne_of_gt (hl b))]; exact k2)
      exact ⟨o, τ', .loop_t rc ht' (.seq_fell r₁ ra) rl, hlen', hold', out⟩
    · exact ⟨.ret v, τ₁, .loop_ret rc ht' (.seq_ret r₁), hlen₁, good_old g₁, Or.inr ⟨v, rfl, hv⟩⟩

/-- **Totality for typed bodies.**  A statement typed with trees that run
(`Sem`), from a store whose objects hold values of the variables' types and a
frame that suits it, runs on the machine to an outcome that falls through or
returns a value of the result type; the objects keep values of their types; and
where `rets` holds, the statement returns.  The outcome is unique by `Local.det`,
and the store below the base is kept by `Local.keeps`.  The counted loop ends:
its count is a value of the count type, so it counts (`TypeSystem.count_some`). -/
theorem st_total {Y : Types.TypeSystem St} {K : Cnt S} (HK : CntOK St K) {ρ : Y.Ty} {n : Nat}
    {Γ : Fin n → Y.Ty} {μ : Fin n → Bool} {s : Stmt S n} (h : StTy Y K (Sem Y M ds) ρ Γ μ s) :
    ∀ (F : Frame n) (σ : Store St), Good Y Γ F σ → Fr μ F σ →
      ∃ o σ', X St M ds F σ (.st s) o σ' ∧ Good Y Γ F σ' ∧ Out Y ρ o ∧ (rets s → o ≠ .fell) := by
  induction h with
  | ret hj =>
    intro F σ hG _
    obtain ⟨v, r, hv⟩ := hj F σ hG
    exact ⟨_, _, .ret r, hG, Or.inr ⟨v, rfl, hv⟩, fun _ e => by cases e⟩
  | skip => intro F σ hG _; exact ⟨_, _, .skip, hG, Or.inl rfl, fun h => absurd h (by simp [rets])⟩
  | decl hj _ ih =>
    intro F σ hG hF
    obtain ⟨v, rt, hv⟩ := hj F σ hG
    obtain ⟨o, σ₂, r₂, g₂, out, hr⟩ := ih _ _ (good_push hG hv) (fr_push hF (good_lt hG) (by simp))
    exact ⟨o, _, .decl rt r₂, good_pop hG (good_old g₂), out, hr⟩
  | assign i hm hj =>
    intro F σ hG hF
    obtain ⟨v, rt, hv⟩ := hj F σ hG
    obtain ⟨hw, hb⟩ := hF.2.1 i hm
    refine ⟨_, _, .assign rt hw hb, fun j => ?_, Or.inl rfl, fun h => absurd h (by simp [rets])⟩
    by_cases hij : j = i
    · subst hij; exact ⟨v, List.getElem?_set_self (good_lt hG j), hv⟩
    · obtain ⟨w, hw', hm'⟩ := hG j
      exact ⟨w, by rw [List.getElem?_set_ne (fun e => hij (hF.2.2 i j hw e).symm)]; exact hw', hm'⟩
  | seq _ _ iha ihb =>
    intro F σ hG hF
    obtain ⟨o₁, σ₁, r₁, g₁, out₁, hr₁⟩ := iha F σ hG hF
    have hF₁ : Fr _ F σ₁ := ⟨by rw [(keeps r₁).1]; exact hF.1, hF.2⟩
    rcases out₁ with rfl | ⟨v, rfl, hv⟩
    · obtain ⟨o₂, σ₂, r₂, g₂, out₂, hr₂⟩ := ihb F σ₁ g₁ hF₁
      refine ⟨o₂, σ₂, .seq_fell r₁ r₂, g₂, out₂, fun h => ?_⟩
      rcases h with h | h
      · exact absurd rfl (hr₁ h)
      · exact hr₂ h
    · exact ⟨_, _, .seq_ret r₁, g₁, Or.inr ⟨v, rfl, hv⟩, fun _ e => by cases e⟩
  | ite hj _ _ iha ihb =>
    intro F σ hG hF
    obtain ⟨v, rc, hv⟩ := hj F σ hG
    obtain ⟨bv, ht⟩ := Y.truth_some v hv
    cases bv with
    | true =>
      obtain ⟨o, σ', r, g, out, hr⟩ := iha F σ hG hF
      exact ⟨o, σ', .ite_t rc ht r, g, out, fun h => hr h.1⟩
    | false =>
      obtain ⟨o, σ', r, g, out, hr⟩ := ihb F σ hG hF
      exact ⟨o, σ', .ite_f rc ht r, g, out, fun h => hr h.2⟩
  | @loop n Γ μ s zs b hb _ n1 n2 ih =>
    intro F σ hG hF
    obtain ⟨c, hc, hcm⟩ := hG b
    rw [hb] at hcm
    obtain ⟨m, hm⟩ := Y.count_some c hcm
    have rz : X St M ds F σ (.ex (.form K.zF zs)) (.val (St.index 0)) σ :=
      .form (vs := fun j => absurd j.isLt (by have := HK.zA; omega)) (fun _ => σ) rfl
        (fun j => absurd j.isLt (by have := HK.zA; omega)) (HK.zero _)
    obtain ⟨o, τ', rl, _, hold, out⟩ := cfor_runs HK b n1 n2
      (fun G τ g f => let ⟨o, τ', r, g', out, _⟩ := ih G τ g f; ⟨o, τ', r, g', out⟩)
      F σ hG hF hcm hm m 0 (σ ++ [St.index 0]) (by omega) (by simp)
      (fun j => let ⟨v, hv, hm⟩ := hG j; ⟨v, by rw [List.getElem?_append_left (good_lt hG j)]; exact hv, hm⟩)
      (by simp) (by rw [List.getElem?_append_left (good_lt hG b)]; exact hc)
    exact ⟨o, _, .decl rz rl, good_pop hG hold, out, fun h => absurd h (by simp [cfor, forD, rets])⟩

/-- **A use of a template whose instance is typed, at arguments of the
parameters' types, has exactly one value on the machine, of the result type,
and leaves the store as it found it.**  Its parameters are by value, as they are
in `times`; the instance's body returns on every path (`rets`): C++ does not ask
this, and flowing off the end of a function that returns a value is undefined
([stmt.return]/5), so no constant expression ([expr.const]/5.8). -/
theorem use_total {Y : Types.TypeSystem St} {K : Cnt S} (HK : CntOK St K) {f k : Nat}
    {fs : Nat → (m : Nat) → Tree S m} {D : Fn S} (hD : ds[f]? = some D) (hk : D.params = k)
    (hM : ∀ j, M f j = .val) {ρ : Y.Ty} {Γ : Fin D.params → Y.Ty} {μ : Fin D.params → Bool}
    (hT : StTy Y K (Sem Y M ds) ρ Γ μ (D.body.inst fs)) (hR : rets (D.body.inst fs))
    {n : Nat} (F : Frame n) (σ : Store St) (args : Fin k → Tree S n) (vs : Fin k → St.Val)
    (ra : ∀ j, X St M ds F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ i : Fin D.params, Y.mem (Γ i) (vs (Fin.cast hk i))) :
    ∃ v, X St M ds F σ (.ex (.use f k fs args)) (.val v) σ ∧ Y.mem ρ v ∧
      ∀ v' σ', X St M ds F σ (.ex (.use f k fs args)) (.val v') σ' → v' = v ∧ σ' = σ := by
  have hbs : bindings M f F.loc args = fun _ => none := by funext j; simp [bindings, binding, hM]
  have hH := Generic.callee_holds f ra hk
  have hloc : ∀ j, (alloc (bindings M f F.loc args) vs σ).2 j = σ.length + j.val := by
    rw [hbs]; exact alloc_none _ _
  have hG : Good Y Γ (callee M f F args vs σ hk) (alloc (bindings M f F.loc args) vs σ).1 :=
    fun i => ⟨_, hH i, hm i⟩
  have hF : Fr μ (callee M f F args vs σ hk) (alloc (bindings M f F.loc args) vs σ).1 := by
    refine ⟨(Machine.alloc_prefix _ _ _).length_le, fun i _ => ⟨by simp [byVal, hM], ?_⟩, fun i j _ e => ?_⟩
    · simp [hloc]
    · simp only [hloc, Fin.val_cast] at e; exact Fin.ext (by omega)
  obtain ⟨o, σ', rb, _, out, hr⟩ := st_total HK hT _ _ hG hF
  rcases out with rfl | ⟨v, rfl, hv⟩
  · exact absurd rfl (hr hR)
  have r := X.use (fs := fs) (fun _ => σ) rfl ra hD hk rb
  rw [call_store r] at r
  exact ⟨v, r, hv, fun v' σ'' r' => by obtain ⟨h1, h2⟩ := det r' r; cases h1; exact ⟨rfl, h2⟩⟩

/-! ## Trees that run: forms total at their types, calls that keep their types -/

/-- A form has a value of its result type at all parts of its types. -/
def FormTot (Y : Types.TypeSystem St) (φ : S.Form) : Prop :=
  ∀ as b, Y.form φ as b → ∀ vs, (∀ j, Y.mem (as j) (vs j)) → ∃ v, St.op φ vs = some v ∧ Y.mem b v

/-- A call of `f` at `k` arguments, at every choice of its scheme, runs from
arguments of its parameters' types to a value of its result's type. -/
def CallSem (Y : Types.TypeSystem St) (E : Nat → Types.Scheme Y.Ty) (M : Modes) (ds : List (Fn S))
    (f k : Nat) : Prop :=
  ∀ (c : (E f).Choice) {n : Nat} (F : Frame n) (σ : Store St) (args : Fin k → Tree S n) (vs : Fin k → St.Val),
    (∀ j, X St M ds F σ (.ex (args j)) (.val (vs j)) σ) → (∀ j : Fin k, Y.mem ((E f).dom c j.val) (vs j)) →
    ∃ v, X St M ds F σ (.ex (.call f k args)) (.val v) σ ∧ Y.mem ((E f).cod c) v

/-- Trees of parameters, forms `Fm` and calls `Cl`. -/
def Plain (Fm : S.Form → Prop) (Cl : Nat → Nat → Prop) : {n : Nat} → Tree S n → Prop
  | _, .param _ => True
  | _, .form φ args => Fm φ ∧ ∀ j, Plain Fm Cl (args j)
  | _, .call f k args => Cl f k ∧ ∀ j, Plain Fm Cl (args j)
  | _, _ => False

/-- A well-typed plain tree runs: `Types.HasTy` gives `Sem`. -/
theorem sem_plain (Y : Types.TypeSystem St) (E : Nat → Types.Scheme Y.Ty) {Fm : S.Form → Prop}
    {Cl : Nat → Nat → Prop} (hFm : ∀ φ, Fm φ → FormTot Y φ) (hCl : ∀ f k, Cl f k → CallSem Y E M ds f k)
    (N : Types.Names Y.Ty) {n : Nat} (t : Tree S n) :
    Plain Fm Cl t → ∀ Γ τ, Types.HasTy Y E N Γ t τ → Sem Y M ds n Γ t τ := by
  induction t with
  | param i =>
    intro _ Γ τ ht F σ hG; cases ht
    obtain ⟨v, hv, hm⟩ := hG i; exact ⟨v, .read i hv, hm⟩
  | form φ args ih =>
    intro hp Γ τ ht F σ hG
    cases ht with
    | form hf hargs =>
      have hv := fun j => ih j (hp.2 j) Γ _ (hargs j) F σ hG
      obtain ⟨v, hop, hm⟩ := hFm φ hp.1 _ _ hf (fun j => Classical.choose (hv j))
        (fun j => (Classical.choose_spec (hv j)).2)
      exact ⟨v, .form (fun _ => σ) rfl (fun j => (Classical.choose_spec (hv j)).1) hop, hm⟩
  | call f k args ih =>
    intro hp Γ τ ht F σ hG
    cases ht with
    | call c hargs =>
      have hv := fun j => ih j (hp.2 j) Γ _ (hargs j) F σ hG
      exact hCl f k hp.1 c F σ args (fun j => Classical.choose (hv j))
        (fun j => (Classical.choose_spec (hv j)).1) (fun j => (Classical.choose_spec (hv j)).2)
  | _ => intro hp; exact hp.elim

end General

/-! ## Listing 3's `times` passes the check at the definition

Types as sets for `St` of `Jlt.Record`.  The archetypes `archF` and `archT` are
the types of `F` and `T` where only `IsEndomorphism<F, T>` is known: no value,
no form.  `euclid` and `bitnot` are the class types `Euclid` and
`bit_not<byte>`, whose objects are both the empty tuple, told apart by type
only.  `rest` is the type of the entries of a record beyond the one field the
constraint names.  Only the forms the body of `times` needs are typed: the
literals, and `<` and `++` at `size_t`.  The scheme of `times` (place 2) has
three choices of `(F, T)`: the archetypes, `(Euclid, Pair)` and
`(bit_not<byte>, byte)`; the call operators (places 0 and 1) have one each. -/

section Times

open Jlt.Record (encP)

inductive Ty where
  | archF | archT | euclid | bitnot | pair | byte | size | truth | rest

def mem : Ty → Record.Val → Prop
  | .euclid, v => v = .tuple []
  | .bitnot, v => v = .tuple []
  | .pair, v => ∃ p, v = encP p
  | .byte, v => ∃ x, v = .byte x
  | .size, v => ∃ a, v = .size a
  | .truth, v => ∃ b, v = .truth b
  | .rest, _ => True
  | .archF, _ => False
  | .archT, _ => False

def formTy : (φ : Record.Form) → (Fin (Record.sig.arity φ) → Ty) → Ty → Prop
  | .blit _, _, b => b = .byte ∨ b = .rest
  | .slit _, _, b => b = .size
  | .lt, as, b => as ⟨0, by decide⟩ = .size ∧ as ⟨1, by decide⟩ = .size ∧ b = .truth
  | .inc, as, b => as ⟨0, by decide⟩ = .size ∧ b = .size
  | _, _, _ => False

def tys : Types.TypeSystem Record.St where
  Ty := Ty
  mem := mem
  form := formTy
  truth := .truth
  count := .size
  truth_some v h := by obtain ⟨b, rfl⟩ := h; exact ⟨b, rfl⟩
  count_some v h := by obtain ⟨a, rfl⟩ := h; exact ⟨_, rfl⟩
  index_mem _ _ _ _ _ _ := ⟨_, rfl⟩

inductive Ch where
  | arch | euclid | bitnot

def Ch.F : Ch → Ty
  | .arch => .archF
  | .euclid => .euclid
  | .bitnot => .bitnot

def Ch.T : Ch → Ty
  | .arch => .archT
  | .euclid => .pair
  | .bitnot => .byte

/-- `IsEndomorphism<F, T>`'s record at a choice: field 0 at two arguments is
`f(a)`, of `F` and `T` to `T`; every other entry is of type `rest`. -/
def names (c : Ch) : Types.Names Ty :=
  ⟨fun r k i => if r = 0 ∧ k = 2 then (if i = 0 then c.F else c.T) else .rest,
   fun r k => if r = 0 ∧ k = 2 then c.T else .rest⟩

/-- `times(const F f, T x, size_t n)`, of result `T`. -/
def timesS : Types.Scheme Ty :=
  ⟨Ch, fun c i => if i = 0 then c.F else if i = 1 then c.T else .size, Ch.T, names⟩

/-- A call operator of the class `a`, at an argument of type `b`, of result `b`. -/
def opS (a b : Ty) : Types.Scheme Ty :=
  ⟨Unit, fun _ i => if i = 0 then a else b, fun _ => b, fun _ => ⟨fun _ _ _ => .rest, fun _ _ => .rest⟩⟩

def E : Nat → Types.Scheme tys.Ty
  | 0 => opS .euclid .pair
  | 1 => opS .bitnot .byte
  | _ + 2 => timesS

/-- The archetypes replaced by the types of the choice `c`. -/
def Ty.sub (c : Ch) : Ty → Ty
  | .archF => c.F
  | .archT => c.T
  | τ => τ

def Ch.sub (c : Ch) : Ch → Ch
  | .arch => c
  | c' => c'

def chR (c : Ch) : ∀ f, (E f).Choice → (E f).Choice
  | 0 => id
  | 1 => id
  | _ + 2 => Ch.sub c

/-- Putting the types of `c` for the archetypes is a renaming that the
judgement respects: no form mentions an archetype, and the record of
`IsEndomorphism` at the archetypes becomes its record at `c`. -/
def subR (c : Ch) : Generic.Ren tys E where
  ty := Ty.sub c
  ch := chR c
  form φ as b h := by
    change formTy φ as b at h; change formTy φ _ _
    cases φ <;> dsimp only [formTy] at h ⊢ <;> (try rcases h with rfl | rfl) <;> simp_all [Ty.sub]
  truth := rfl
  count := rfl
  dom f c' i := by
    rcases f with _ | _ | f
    · show (if i = 0 then _ else _) = Ty.sub c (if i = 0 then _ else _); split <;> rfl
    · show (if i = 0 then _ else _) = Ty.sub c (if i = 0 then _ else _); split <;> rfl
    · show timesS.dom (Ch.sub c c') i = Ty.sub c (timesS.dom c' i)
      cases c' <;> by_cases h0 : i = 0 <;> by_cases h1 : i = 1 <;>
        simp [timesS, Ch.sub, Ty.sub, Ch.F, Ch.T, h0, h1]
  cod f c' := by
    rcases f with _ | _ | f
    · rfl
    · rfl
    · show Ch.T (Ch.sub c c') = Ty.sub c (Ch.T c'); cases c' <;> rfl
  names f c' := by
    rcases f with _ | _ | f
    · rfl
    · rfl
    · show names (Ch.sub c c') = Generic.rename (Ty.sub c) (names c')
      simp only [names, Generic.rename, Types.Names.mk.injEq]
      constructor
      · funext r k i; cases c' <;> by_cases hr : r = 0 ∧ k = 2 <;> by_cases hi : i = 0 <;>
          simp [hr, hi, Ch.sub, Ty.sub, Ch.F, Ch.T]
      · funext r k; cases c' <;> by_cases hr : r = 0 ∧ k = 2 <;> simp [hr, Ch.sub, Ty.sub, Ch.T]

/-- The counted loop over `size_t`: the literal `0`, `<`, `++`. -/
def K : Cnt Record.sig := ⟨.slit 0, .lt, .inc⟩

theorem KOK : CntOK Record.St K where
  counter :=
    { lt := fun i m c hc hi => by
        cases c with
        | size a =>
          simp only [Option.some.injEq] at hc; subst hc
          exact ⟨_, rfl, by show some (decide ((BitVec.ofNat 64 i).toNat < a.toNat)) = _
                            rw [Record.toNat_index hi]⟩
        | _ => simp at hc
      inc := fun i => by
        show some (Record.Val.size (BitVec.ofNat 64 i + 1)) = _; rw [Record.inc_index] }
  zA := rfl
  zero _ := rfl

/-- `x = f(x);`, `f(x)` the record's field 0 at the object and the argument. -/
def stepS : Stmt Record.sig 4 := .assign 1 (.field 0 2 (two (.param 0) (.param 1)))

/-- The body of `times` as printed is a counted loop and a `return`. -/
theorem times_cfor :
    Record.timesBody = .seq (cfor K (fun j => Fin.elim0 j) 2 stepS) (.ret (.param 1)) := rfl

/-- `f` is `const`; `x` and `n` are modifiable. -/
def μt : Nat → Nat → Bool := fun _ i => i != 0

/-- **The check at the definition**: the body of `times` is well typed at the
archetypes, where of `F` and `T` only the constraint is known. -/
theorem times_arch : StTy tys K (hasTy tys E (names .arch)) Ty.archT
    (fun i : Fin 3 => (E 2).dom Ch.arch i.val) (fun i => μt 2 i.val) Record.timesBody := by
  rw [times_cfor]
  refine .seq (.loop _ 2 rfl (.assign 1 rfl (.field (fun j => ?_)))
    (show (1 : Fin 4) ≠ Fin.last 3 by decide) (show (1 : Fin 4) ≠ (2 : Fin 3).castSucc by decide))
    (.ret (.param 1))
  match j with
  | ⟨0, _⟩ => exact .param 0
  | ⟨1, _⟩ => exact .param 1

/-- **Typed at every choice**: at `F := Euclid, T := Pair`, at
`F := bit_not<byte>, T := byte`, and at the archetypes, from `times_arch` by
renaming (`st_of_arch`), not by a check at each. -/
theorem times_typed (c : Ch) : StTy tys K (hasTy tys E ((E 2).names c)) ((E 2).cod c)
    (fun i : Fin 3 => (E 2).dom c i.val) (fun i => μt 2 i.val) Record.timesBody :=
  st_of_arch (g := 2) (a := Ch.arch) (subR c) rfl times_arch

/-! ### The trees of the instance run -/

theorem ft_slit (k : Nat) : FormTot tys (Record.Form.slit k) := by
  intro _ b hb _ _; change b = Ty.size at hb; subst hb; exact ⟨_, rfl, _, rfl⟩

theorem ft_lt : FormTot tys Record.Form.lt := by
  intro as b hf vs hvs
  change formTy .lt as b at hf
  obtain ⟨h0, h1, rfl⟩ := hf
  have m0 := hvs ⟨0, by decide⟩; have m1 := hvs ⟨1, by decide⟩
  rw [h0] at m0; rw [h1] at m1
  obtain ⟨x, hx⟩ := m0; obtain ⟨y, hy⟩ := m1
  exact ⟨.truth (decide (x.toNat < y.toNat)), by simp only [hx, hy], _, rfl⟩

theorem ft_inc : FormTot tys Record.Form.inc := by
  intro as b hf vs hvs
  change formTy .inc as b at hf
  obtain ⟨h0, rfl⟩ := hf
  have m0 := hvs ⟨0, by decide⟩; rw [h0] at m0
  obtain ⟨x, hx⟩ := m0
  exact ⟨.size (x + 1), by simp only [hx], _, rfl⟩

/-- `Euclid{}`'s call operator keeps its types: a `Pair` to a `Pair`. -/
theorem euclid_sem : CallSem tys E Record.modes Record.ds 0 2 := by
  intro _ n F σ args vs ra hm
  obtain ⟨p, hp⟩ := hm 1
  have hH := Generic.callee_holds (M := Record.modes) (ds := Record.ds) 0 ra
    (rfl : (lift Record.euclidD).params = 2)
  have rb := Record.x_of_ev (Record.closed_euclid _) (Record.euclid_ev _ p hp) _ _ hH
  have r := X.call (f := 0) (D := lift Record.euclidD) (fun _ => σ) rfl ra rfl rfl (.ret rb)
  rw [call_store r] at r
  exact ⟨_, r, _, rfl⟩

/-- `bit_not<byte>{}`'s call operator keeps its types: a byte to a byte. -/
theorem bitNot_sem : CallSem tys E Record.modes Record.ds 1 2 := by
  intro _ n F σ args vs ra hm
  obtain ⟨x, hx⟩ := hm 1
  have hH := Generic.callee_holds (M := Record.modes) (ds := Record.ds) 1 ra
    (rfl : (lift Record.bitNotD).params = 2)
  have rb := Record.x_of_ev (t := Record.bitNotD.body) (fun _ => trivial) (Record.bitNot_ev _ x hx) _ _ hH
  have r := X.call (f := 1) (D := lift Record.bitNotD) (fun _ => σ) rfl ra rfl rfl (.ret rb)
  rw [call_store r] at r
  exact ⟨_, r, _, rfl⟩

theorem plain_body (g : Nat) :
    allT (fun _ t => Plain (FormTot tys) (fun f k => f = g ∧ k = 2) t) (Record.bodyI g) := by
  have two_plain : ∀ {q : Nat} (a b : Fin 4), ∀ j : Fin q,
      Plain (FormTot tys) (fun f k => f = g ∧ k = 2) (two (Tree.param (S := Record.sig) a) (.param b) j) :=
    fun _ _ j => by unfold two; split <;> trivial
  simp only [Record.bodyI, forD, allT]
  exact ⟨⟨And.intro (ft_slit 0) (fun j => j.elim0), And.intro ft_lt (two_plain 3 2),
    And.intro (And.intro rfl rfl) (two_plain 0 1), And.intro ft_inc (fun _ => trivial)⟩, trivial⟩

/-- **R2 for `times`**, the corollary in the shape of `Generic.use_defined_arch`:
at a choice `c` of `(F, T)`, where the record's `f(a)` is a call of the call
operator `g` at the types `c` names and that call keeps its types, (i) the
instance is well typed, and (ii) a use of `times` at arguments of the types `F`,
`T` and `size_t` has exactly one value on the machine, of type `T`, and leaves
the store as it found it. -/
theorem times_defined (c : Ch) (g : Nat) (c' : (E g).Choice)
    (hdom : ∀ j : Fin 2, (E g).dom c' j.val = (names c).dom 0 2 j.val) (hcod : (E g).cod c' = c.T)
    (Hg : CallSem tys E Record.modes Record.ds g 2) (N' : Types.Names Ty)
    {n : Nat} (F : Frame n) (σ : Store Record.St) (args : Fin 3 → Tree Record.sig n)
    (vs : Fin 3 → Record.Val) (ra : ∀ j, X Record.St Record.modes Record.ds F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 2).dom c j.val) (vs j)) :
    StTy tys K (hasTy tys E N') c.T (fun i : Fin 3 => (E 2).dom c i.val) (fun i => μt 2 i.val)
      (Record.timesBody.inst (Record.rec g)) ∧
    ∃ v, X Record.St Record.modes Record.ds F σ (.ex (.use 2 3 (Record.rec g) args)) (.val v) σ ∧
      tys.mem c.T v ∧
      ∀ v' σ', X Record.St Record.modes Record.ds F σ (.ex (.use 2 3 (Record.rec g) args)) (.val v') σ' →
        v' = v ∧ σ' = σ := by
  have hfs : ∀ r m, Types.HasTy tys E N' (fun i : Fin m => (names c).dom r m i.val) (Record.rec g r m)
      ((names c).cod r m) := by
    intro r m
    by_cases h : r = 0 ∧ m = 2
    · obtain ⟨rfl, rfl⟩ := h
      rw [show (names c).cod 0 2 = (E g).cod c' from hcod.symm]
      refine .call c' (fun j => ?_)
      rw [hdom j]; exact .param _
    · simp only [Record.rec, names, h, dite_false, ite_false]
      exact .form (as := fun j => j.elim0) (Or.inr rfl) (fun j => j.elim0)
  have hT := st_inst (Record.rec g) hfs (times_typed c)
  refine ⟨hT, ?_⟩
  have hS := st_mono (J' := Sem tys Record.modes Record.ds)
    (fun _ t => Plain (FormTot tys) (fun f k => f = g ∧ k = 2) t)
    (fun _ _ t _ hj hp => sem_plain tys E (fun _ h => h)
      (fun f k (h : f = g ∧ k = 2) => h.1 ▸ h.2 ▸ Hg) N' t hp _ _ hj)
    hT (by rw [Record.inst_body]; exact plain_body g)
  exact use_total KOK (f := 2) (D := Record.timesT) rfl rfl Record.modes_times hS
    (show rets (Record.timesBody.inst (Record.rec g)) by rw [Record.inst_body]; simp [Record.bodyI, rets]) F σ args vs ra hm

/-- `times` at `F := Euclid`, `T := Pair`, as `gcd` uses it: one value, a `Pair`. -/
theorem times_euclid {n : Nat} (F : Frame n) (σ : Store Record.St) (args : Fin 3 → Tree Record.sig n)
    (vs : Fin 3 → Record.Val) (ra : ∀ j, X Record.St Record.modes Record.ds F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 2).dom Ch.euclid j.val) (vs j)) :
    ∃ v, X Record.St Record.modes Record.ds F σ (.ex (.use 2 3 (Record.rec 0) args)) (.val v) σ ∧
      mem .pair v ∧
      ∀ v' σ', X Record.St Record.modes Record.ds F σ (.ex (.use 2 3 (Record.rec 0) args)) (.val v') σ' →
        v' = v ∧ σ' = σ :=
  (times_defined .euclid 0 () (fun ⟨j, hj⟩ => by rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl <;> rfl)
    rfl euclid_sem (names .arch) F σ args vs ra hm).2

/-- `times` at `F := bit_not<byte>`, `T := byte`: one value, a byte. -/
theorem times_bitnot {n : Nat} (F : Frame n) (σ : Store Record.St) (args : Fin 3 → Tree Record.sig n)
    (vs : Fin 3 → Record.Val) (ra : ∀ j, X Record.St Record.modes Record.ds F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 2).dom Ch.bitnot j.val) (vs j)) :
    ∃ v, X Record.St Record.modes Record.ds F σ (.ex (.use 2 3 (Record.rec 1) args)) (.val v) σ ∧
      mem .byte v ∧
      ∀ v' σ', X Record.St Record.modes Record.ds F σ (.ex (.use 2 3 (Record.rec 1) args)) (.val v') σ' →
        v' = v ∧ σ' = σ :=
  (times_defined .bitnot 1 () (fun ⟨j, hj⟩ => by rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl <;> rfl)
    rfl bitNot_sem (names .arch) F σ args vs ra hm).2

end Times

end Jlt.Typed
