import Jlt.Machine

/-!
# State enclosed by a call: locals, assignment, `while`, and the counted loop

`Jlt.Machine.Run` reads pure trees.  `X` adds what the standard says of a
function body that is a statement: locals, assignment to the call's own objects,
`if`, `return`, `while`, and `for` as the form [stmt.for]/1 makes it equivalent
to.  Rule 1 is the boundary of the machine: no rule writes to an object the
call did not create, so a reference parameter is never written through.
Rule 3 is not built in: `while` runs as the standard states it, a loop that
does not end has no derivation, and that a given loop ends is a theorem about
it (`times_runs`).  Values are atoms; no classes, templates, lambdas, `break`,
`continue` or `goto`.

* L1 `keeps`: an expression leaves the store as it found it; a statement keeps
  the length of the store and every object below the call's base.
* L2 `det`: the machine is deterministic.
* L3 `of_run`, `to_run`: on pure trees, and so on bodies `return e;`, `X` agrees
  with `Run`, and so with `Eval`.  `Run` embeds as the bodies `lift d`.
* L4a `times_runs`, `times_call`, `times_of_loop`, `loop_of_times`, `loop_iff`:
  the counted loop runs for every count to the values of `Eval.loop`, and its
  runs are exactly those `Eval.loop` describes.  `Jlt.Count` discharges
  `Counter` for an unsigned counter.
* L5 `released`: after a call, nothing it obtained can be read.
-/

set_option autoImplicit false

namespace Jlt.Local

open Jlt.Templates Jlt.Machine

variable {S : Sig} {St : Std S}

/-- Statements over `n` variables in scope.  `decl t s`: a local initialised
with `t`, in scope in the rest `s` of its block. -/
inductive Stmt (S : Sig) : Nat → Type where
  | ret {n : Nat} : Tree S n → Stmt S n
  | skip {n : Nat} : Stmt S n
  | decl {n : Nat} : Tree S n → Stmt S (n + 1) → Stmt S n
  | assign {n : Nat} : Fin n → Tree S n → Stmt S n
  | seq {n : Nat} : Stmt S n → Stmt S n → Stmt S n
  | ite {n : Nat} : Tree S n → Stmt S n → Stmt S n → Stmt S n
  | loop {n : Nat} : Tree S n → Stmt S n → Stmt S n

/-- `for (T v = init; cond; expr) s` "is equivalent to"
`{ init while (cond) { s expr; } }` ([stmt.for]/1); no rules of its own. -/
def forD {n : Nat} (init : Tree S n) (cond : Tree S (n + 1)) (expr s : Stmt S (n + 1)) : Stmt S n :=
  .decl init (.loop cond (.seq s expr))

/-- A definition whose body is a statement. -/
structure Fn (S : Sig) where
  params : Nat
  body : Stmt S params

/-- A definition of `Templates`, `return e;`. -/
def lift (d : Defn S) : Fn S := ⟨d.params, .ret d.body⟩

/-- Instantiation of a statement: `Tree.inst` at each of its expressions. -/
def Stmt.inst (fs : Nat → (m : Nat) → Tree S m) : {n : Nat} → Stmt S n → Stmt S n
  | _, .ret t => .ret (Tree.inst fs t)
  | _, .skip => .skip
  | _, .decl t s => .decl (Tree.inst fs t) (Stmt.inst fs s)
  | _, .assign i t => .assign i (Tree.inst fs t)
  | _, .seq a b => .seq (Stmt.inst fs a) (Stmt.inst fs b)
  | _, .ite c a b => .ite (Tree.inst fs c) (Stmt.inst fs a) (Stmt.inst fs b)
  | _, .loop c s => .loop (Tree.inst fs c) (Stmt.inst fs s)

/-- The instance of a template at the required expressions `fs`. -/
abbrev Fn.inst (fs : Nat → (m : Nat) → Tree S m) (D : Fn S) : Fn S := ⟨D.params, D.body.inst fs⟩

inductive Code (S : Sig) (n : Nat) where
  | ex : Tree S n → Code S n
  | st : Stmt S n → Code S n

/-- An expression's value; a statement that returned a value, or fell through. -/
inductive Res (V : Type) where
  | val : V → Res V
  | ret : V → Res V
  | fell : Res V

/-- The objects of the variables in scope, which of them the call may write
(its by-value parameters and its locals), and the call's base: the store's
length when the call began. -/
structure Frame (n : Nat) where
  base : Nat
  loc : Fin n → Nat
  wr : Fin n → Bool

def Frame.push {n : Nat} (F : Frame n) (l : Nat) : Frame (n + 1) :=
  ⟨F.base, fun i => if h : i.val < n then F.loc ⟨i.val, h⟩ else l,
    fun i => if h : i.val < n then F.wr ⟨i.val, h⟩ else true⟩

def byVal : Mode → Bool
  | .val => true
  | .cref => false

/-- The frame of a call: its parameters' objects (`Machine.alloc`), the
by-value ones writable. -/
abbrev callee (M : Modes) (f : Nat) {n k q : Nat} (F : Frame n) (args : Fin k → Tree S n)
    (vs : Fin k → St.Val) (σ : Store St) (h : q = k) : Frame q :=
  ⟨σ.length, fun i => (alloc (bindings M f F.loc args) vs σ).2 (Fin.cast h i),
    fun i => byVal (M f i.val)⟩

/-- Runs of code.  Expressions as in `Machine.Run`.  Statements "are executed in
sequence" ([stmt.pre]/1).
* `decl`: storage obtained and the object initialised when the declaration is
  executed ([stmt.dcl]/2); "the storage for these entities lasts until the block
  in which they are created exits" ([basic.stc.auto]/1): released after the rest
  of the block, however it ends.
* `assign`: "the object referred to by the left operand is modified ... by
  replacing its value with the result of the right operand", after the value
  computation of the operands ([expr.ass]/1, /2); only an object of the call's
  own, writable and at or above its base.  `++x` is `x += 1`
  ([expr.pre.incr]/1), `E1 op= E2` is `E1 = E1 op E2` ([expr.ass]/6).
* `ite_t`, `ite_f`: "If the condition ... yields true the first substatement is
  executed" ([stmt.if]/1); `if (c) s` is `ite c s skip`.
* `ret`: [stmt.return]/2, as in `Machine`; it ends the statements around it.
* `loop_*`: "the substatement is executed repeatedly until the value of the
  condition ... becomes false.  The test takes place before each execution of
  the substatement" ([stmt.while]/1), unrolled as /2 states it.
* `call`: the body must return; falling off its end has no rule.
* `use`: as `call`, with the template's body instantiated at the required
  expressions `fs` (`Stmt.inst`); `Jlt.Generic` states what this rule plugs.
  A call that the constraint names, `field`, has no rule of its own. -/
inductive X (St : Std S) (M : Modes) (ds : List (Fn S)) :
    {n : Nat} → Frame n → Store St → Code S n → Res St.Val → Store St → Prop where
  | read {n : Nat} {F : Frame n} {σ : Store St} {v : St.Val} (i : Fin n) :
      σ[F.loc i]? = some v → X St M ds F σ (.ex (.param i)) (.val v) σ
  | form {n : Nat} {F : Frame n} {σ : Store St} {φ : S.Form} {args : Fin (S.arity φ) → Tree S n}
      {vs : Fin (S.arity φ) → St.Val} {v : St.Val} (σs : Fin (S.arity φ + 1) → Store St) :
      σs 0 = σ → (∀ j, X St M ds F (σs j.castSucc) (.ex (args j)) (.val (vs j)) (σs j.succ)) →
      St.op φ vs = some v → X St M ds F σ (.ex (.form φ args)) (.val v) (σs (Fin.last _))
  | call {n : Nat} {F : Frame n} {σ : Store St} {f k : Nat} {args : Fin k → Tree S n}
      {vs : Fin k → St.Val} {D : Fn S} {v : St.Val} {σ' : Store St} (σs : Fin (k + 1) → Store St) :
      σs 0 = σ → (∀ j, X St M ds F (σs j.castSucc) (.ex (args j)) (.val (vs j)) (σs j.succ)) →
      ds[f]? = some D → (h : D.params = k) →
      X St M ds (callee M f F args vs (σs (Fin.last k)) h)
        (alloc (bindings M f F.loc args) vs (σs (Fin.last k))).1 (.st D.body) (.ret v) σ' →
      X St M ds F σ (.ex (.call f k args)) (.val v) (σ'.take (σs (Fin.last k)).length)
  | use {n : Nat} {F : Frame n} {σ : Store St} {f k : Nat} {fs : Nat → (m : Nat) → Tree S m}
      {args : Fin k → Tree S n} {vs : Fin k → St.Val} {D : Fn S} {v : St.Val} {σ' : Store St}
      (σs : Fin (k + 1) → Store St) :
      σs 0 = σ → (∀ j, X St M ds F (σs j.castSucc) (.ex (args j)) (.val (vs j)) (σs j.succ)) →
      ds[f]? = some D → (h : D.params = k) →
      X St M ds (callee M f F args vs (σs (Fin.last k)) h)
        (alloc (bindings M f F.loc args) vs (σs (Fin.last k))).1 (.st (D.body.inst fs)) (.ret v) σ' →
      X St M ds F σ (.ex (.use f k fs args)) (.val v) (σ'.take (σs (Fin.last k)).length)
  | cond_t {n : Nat} {F : Frame n} {σ σ₁ σ₂ : Store St} {c a b : Tree S n} {v w : St.Val} :
      X St M ds F σ (.ex c) (.val v) σ₁ → St.truth v = some true →
      X St M ds F σ₁ (.ex a) (.val w) σ₂ → X St M ds F σ (.ex (.cond c a b)) (.val w) σ₂
  | cond_f {n : Nat} {F : Frame n} {σ σ₁ σ₂ : Store St} {c a b : Tree S n} {v w : St.Val} :
      X St M ds F σ (.ex c) (.val v) σ₁ → St.truth v = some false →
      X St M ds F σ₁ (.ex b) (.val w) σ₂ → X St M ds F σ (.ex (.cond c a b)) (.val w) σ₂
  | ret {n : Nat} {F : Frame n} {σ σ' : Store St} {t : Tree S n} {v : St.Val} :
      X St M ds F σ (.ex t) (.val v) σ' → X St M ds F σ (.st (.ret t)) (.ret v) σ'
  | skip {n : Nat} {F : Frame n} {σ : Store St} : X St M ds F σ (.st .skip) .fell σ
  | decl {n : Nat} {F : Frame n} {σ σ₁ σ₂ : Store St} {t : Tree S n} {s : Stmt S (n + 1)}
      {v : St.Val} {o : Res St.Val} :
      X St M ds F σ (.ex t) (.val v) σ₁ → X St M ds (F.push σ₁.length) (σ₁ ++ [v]) (.st s) o σ₂ →
      X St M ds F σ (.st (.decl t s)) o (σ₂.take σ₁.length)
  | assign {n : Nat} {F : Frame n} {σ σ₁ : Store St} {i : Fin n} {t : Tree S n} {v : St.Val} :
      X St M ds F σ (.ex t) (.val v) σ₁ → F.wr i = true → F.base ≤ F.loc i →
      X St M ds F σ (.st (.assign i t)) .fell (σ₁.set (F.loc i) v)
  | seq_fell {n : Nat} {F : Frame n} {σ σ₁ σ₂ : Store St} {s₁ s₂ : Stmt S n} {o : Res St.Val} :
      X St M ds F σ (.st s₁) .fell σ₁ → X St M ds F σ₁ (.st s₂) o σ₂ →
      X St M ds F σ (.st (.seq s₁ s₂)) o σ₂
  | seq_ret {n : Nat} {F : Frame n} {σ σ₁ : Store St} {s₁ s₂ : Stmt S n} {v : St.Val} :
      X St M ds F σ (.st s₁) (.ret v) σ₁ → X St M ds F σ (.st (.seq s₁ s₂)) (.ret v) σ₁
  | ite_t {n : Nat} {F : Frame n} {σ σ₁ σ₂ : Store St} {c : Tree S n} {a b : Stmt S n} {v : St.Val}
      {o : Res St.Val} :
      X St M ds F σ (.ex c) (.val v) σ₁ → St.truth v = some true → X St M ds F σ₁ (.st a) o σ₂ →
      X St M ds F σ (.st (.ite c a b)) o σ₂
  | ite_f {n : Nat} {F : Frame n} {σ σ₁ σ₂ : Store St} {c : Tree S n} {a b : Stmt S n} {v : St.Val}
      {o : Res St.Val} :
      X St M ds F σ (.ex c) (.val v) σ₁ → St.truth v = some false → X St M ds F σ₁ (.st b) o σ₂ →
      X St M ds F σ (.st (.ite c a b)) o σ₂
  | loop_f {n : Nat} {F : Frame n} {σ σ₁ : Store St} {c : Tree S n} {s : Stmt S n} {v : St.Val} :
      X St M ds F σ (.ex c) (.val v) σ₁ → St.truth v = some false →
      X St M ds F σ (.st (.loop c s)) .fell σ₁
  | loop_t {n : Nat} {F : Frame n} {σ σ₁ σ₂ σ₃ : Store St} {c : Tree S n} {s : Stmt S n}
      {v : St.Val} {o : Res St.Val} :
      X St M ds F σ (.ex c) (.val v) σ₁ → St.truth v = some true → X St M ds F σ₁ (.st s) .fell σ₂ →
      X St M ds F σ₂ (.st (.loop c s)) o σ₃ → X St M ds F σ (.st (.loop c s)) o σ₃
  | loop_ret {n : Nat} {F : Frame n} {σ σ₁ σ₂ : Store St} {c : Tree S n} {s : Stmt S n}
      {v w : St.Val} :
      X St M ds F σ (.ex c) (.val v) σ₁ → St.truth v = some true → X St M ds F σ₁ (.st s) (.ret w) σ₂ →
      X St M ds F σ (.st (.loop c s)) (.ret w) σ₂

variable {M : Modes} {ds : List (Fn S)}

/-! ## L1: the frame -/

/-- What a run leaves: an expression, the store itself; a statement, its length
and every object below the call's base. -/
def Keeps {n : Nat} (F : Frame n) (σ : Store St) : Code S n → Store St → Prop
  | .ex _, σ' => σ' = σ
  | .st _, σ' => σ'.length = σ.length ∧ ∀ l, l < F.base → l < σ.length → σ'[l]? = σ[l]?

theorem release_eq {α : Type} {σ σa σb : List α} (hp : σ <+: σa) (hlen : σb.length = σa.length)
    (hb : ∀ l, l < σ.length → l < σa.length → σb[l]? = σa[l]?) : σb.take σ.length = σ := by
  apply List.ext_getElem?
  intro l
  rw [List.getElem?_take]
  split
  · rename_i h
    rw [hb l h (Nat.lt_of_lt_of_le h hp.length_le)]
    obtain ⟨e, rfl⟩ := hp
    exact List.getElem?_append_left h
  · rename_i h
    exact (List.getElem?_eq_none (Nat.le_of_not_lt h)).symm

/-- **L1.**  Locals and parameters are obtained above the store, written only
by their call, and released when it returns: an expression, a call among them,
leaves the store as it found it; a statement writes nothing below its call's
base. -/
theorem keeps {n : Nat} {F : Frame n} {σ σ' : Store St} {c : Code S n} {o : Res St.Val}
    (r : X St M ds F σ c o σ') : Keeps F σ c σ' := by
  induction r with
  | read => rfl
  | form σs h0 _ _ ih => show σs _ = _; rw [chain_const σs ih, h0]
  | call σs h0 _ _ _ _ iha ihb =>
    obtain ⟨hlen, hb⟩ := ihb
    show _ = _
    rw [← h0, ← chain_const σs iha (Fin.last _)]
    exact release_eq (alloc_prefix _ _ _) hlen hb
  | use σs h0 _ _ _ _ iha ihb =>
    obtain ⟨hlen, hb⟩ := ihb
    show _ = _
    rw [← h0, ← chain_const σs iha (Fin.last _)]
    exact release_eq (alloc_prefix _ _ _) hlen hb
  | cond_t _ _ _ ihc iha => show _ = _; rw [show _ = _ from iha, show _ = _ from ihc]
  | cond_f _ _ _ ihc ihb => show _ = _; rw [show _ = _ from ihb, show _ = _ from ihc]
  | ret _ ih => cases (show _ = _ from ih); exact ⟨rfl, fun _ _ _ => rfl⟩
  | skip => exact ⟨rfl, fun _ _ _ => rfl⟩
  | @decl n F σ σ₁ σ₂ t s v o _ _ ih1 ih2 =>
    cases (show σ₁ = σ from ih1)
    obtain ⟨hlen, hb⟩ := ih2
    simp only [List.length_append, List.length_cons, List.length_nil] at hlen
    refine ⟨by simp [hlen], fun l hl hl' => ?_⟩
    simp only [List.getElem?_take, hl', ite_true]
    rw [hb l hl (by simp; omega), List.getElem?_append_left hl']
  | assign _ _ hb ih =>
    cases (show _ = _ from ih)
    exact ⟨List.length_set, fun l hl _ => List.getElem?_set_ne (by omega)⟩
  | seq_fell _ _ ih1 ih2 =>
    exact ⟨ih2.1.trans ih1.1, fun l hl h => (ih2.2 l hl (by rw [ih1.1]; exact h)).trans (ih1.2 l hl h)⟩
  | seq_ret _ ih => exact ih
  | ite_t _ _ _ ihc iha => cases (show _ = _ from ihc); exact iha
  | ite_f _ _ _ ihc ihb => cases (show _ = _ from ihc); exact ihb
  | loop_f _ _ ihc => cases (show _ = _ from ihc); exact ⟨rfl, fun _ _ _ => rfl⟩
  | loop_t _ _ _ _ ihc ihb ihl =>
    cases (show _ = _ from ihc)
    exact ⟨ihl.1.trans ihb.1, fun l hl h => (ihl.2 l hl (by rw [ihb.1]; exact h)).trans (ihb.2 l hl h)⟩
  | loop_ret _ _ _ ihc ihb => cases (show _ = _ from ihc); exact ihb

/-- **L1**, for a call: the store after it is the store before it. -/
theorem call_store {n : Nat} {F : Frame n} {σ σ' : Store St} {t : Tree S n} {v : St.Val}
    (r : X St M ds F σ (.ex t) (.val v) σ') : σ' = σ := keeps r

/-- **L1**, the aliasing case: an object below the callee's base, such as the
caller's object that a reference-to-const parameter is bound to, holds the same
value after any run of the callee's statements, and so throughout. -/
theorem below_base {n : Nat} {F : Frame n} {σ σ' : Store St} {s : Stmt S n} {o : Res St.Val}
    (r : X St M ds F σ (.st s) o σ') {l : Nat} (hl : l < F.base) (hl' : l < σ.length) :
    σ'[l]? = σ[l]? := (keeps r).2 l hl hl'

/-- **L5.**  After an expression, a call among them, no location at or above
the store's length holds an object: what a call obtained cannot be read. -/
theorem released {n : Nat} {F : Frame n} {σ σ' : Store St} {t : Tree S n} {v : St.Val}
    (r : X St M ds F σ (.ex t) (.val v) σ') {l : Nat} (hl : σ.length ≤ l) : σ'[l]? = none := by
  rw [call_store r]; exact List.getElem?_eq_none hl

/-! ## L2: determinism -/

/-- **L2.**  A run's outcome and store are determined by the frame, the store and
the code. -/
theorem det {n : Nat} {F : Frame n} {σ σ' : Store St} {c : Code S n} {o : Res St.Val}
    (r : X St M ds F σ c o σ') : ∀ {o' σ''}, X St M ds F σ c o' σ'' → o = o' ∧ σ' = σ'' := by
  induction r with
  | read i hv => intro _ _ e; cases e with
    | read _ hv' => rw [hv] at hv'; cases hv'; exact ⟨rfl, rfl⟩
  | @form _ _ _ _ _ vs _ σs h0 hargs hop ih => intro _ _ e; cases e with
    | @form _ _ _ _ _ vs' _ σs' h0' hargs' hop' =>
      have hc := chain_const σs (fun j => keeps (hargs j))
      have hc' := chain_const σs' (fun j => keeps (hargs' j))
      have hv : vs = vs' := funext fun j => by
        have := hargs' j
        rw [hc' j.castSucc, h0', ← h0, ← hc j.castSucc] at this
        exact Res.val.inj (ih j this).1
      subst hv; rw [hop] at hop'; cases hop'
      exact ⟨rfl, by rw [hc, hc', h0, h0']⟩
  | @call _ _ _ _ _ _ vs _ _ _ σs h0 hargs hD h _ iha ihb => intro _ _ e; cases e with
    | @call _ _ _ _ _ _ vs' _ _ _ σs' h0' hargs' hD' h' hb' =>
      have hc := chain_const σs (fun j => keeps (hargs j))
      have hc' := chain_const σs' (fun j => keeps (hargs' j))
      have hv : vs = vs' := funext fun j => by
        have := hargs' j
        rw [hc' j.castSucc, h0', ← h0, ← hc j.castSucc] at this
        exact Res.val.inj (iha j this).1
      subst hv; rw [hD] at hD'; cases hD'
      have hl : σs' (Fin.last _) = σs (Fin.last _) := by rw [hc, hc', h0, h0']
      rw [hl] at hb'
      obtain ⟨h1, h2⟩ := ihb hb'
      cases h1; exact ⟨rfl, by rw [h2, hl]⟩
  | @use _ _ _ _ _ _ _ vs _ _ _ σs h0 hargs hD h _ iha ihb => intro _ _ e; cases e with
    | @use _ _ _ _ _ _ _ vs' _ _ _ σs' h0' hargs' hD' h' hb' =>
      have hc := chain_const σs (fun j => keeps (hargs j))
      have hc' := chain_const σs' (fun j => keeps (hargs' j))
      have hv : vs = vs' := funext fun j => by
        have := hargs' j
        rw [hc' j.castSucc, h0', ← h0, ← hc j.castSucc] at this
        exact Res.val.inj (iha j this).1
      subst hv; rw [hD] at hD'; cases hD'
      have hl : σs' (Fin.last _) = σs (Fin.last _) := by rw [hc, hc', h0, h0']
      rw [hl] at hb'
      obtain ⟨h1, h2⟩ := ihb hb'
      cases h1; exact ⟨rfl, by rw [h2, hl]⟩
  | cond_t _ ht _ ihc iha => intro _ _ e; cases e with
    | cond_t hc' _ ha' => obtain ⟨h1, h2⟩ := ihc hc'; cases h1; subst h2; exact iha ha'
    | cond_f hc' hf' _ => obtain ⟨h1, _⟩ := ihc hc'; cases h1; rw [ht] at hf'; cases hf'
  | cond_f _ hf _ ihc ihb => intro _ _ e; cases e with
    | cond_t hc' ht' _ => obtain ⟨h1, _⟩ := ihc hc'; cases h1; rw [hf] at ht'; cases ht'
    | cond_f hc' _ hb' => obtain ⟨h1, h2⟩ := ihc hc'; cases h1; subst h2; exact ihb hb'
  | ret _ ih => intro _ _ e; cases e with
    | ret h' => obtain ⟨h1, h2⟩ := ih h'; cases h1; exact ⟨rfl, h2⟩
  | skip => intro _ _ e; cases e; exact ⟨rfl, rfl⟩
  | decl _ _ ih1 ih2 => intro _ _ e; cases e with
    | decl h1' h2' =>
      obtain ⟨e1, e2⟩ := ih1 h1'; cases e1; subst e2
      obtain ⟨e3, e4⟩ := ih2 h2'; exact ⟨e3, by rw [e4]⟩
  | assign _ _ _ ih => intro _ _ e; cases e with
    | assign h' _ _ => obtain ⟨e1, e2⟩ := ih h'; cases e1; subst e2; exact ⟨rfl, rfl⟩
  | seq_fell _ _ ih1 ih2 => intro _ _ e; cases e with
    | seq_fell h1' h2' => obtain ⟨_, e2⟩ := ih1 h1'; subst e2; exact ih2 h2'
    | seq_ret h1' => obtain ⟨e1, _⟩ := ih1 h1'; cases e1
  | seq_ret _ ih => intro _ _ e; cases e with
    | seq_fell h1' _ => obtain ⟨e1, _⟩ := ih h1'; cases e1
    | seq_ret h1' => exact ih h1'
  | ite_t _ ht _ ihc iha => intro _ _ e; cases e with
    | ite_t hc' _ ha' => obtain ⟨e1, e2⟩ := ihc hc'; cases e1; subst e2; exact iha ha'
    | ite_f hc' hf' _ => obtain ⟨e1, _⟩ := ihc hc'; cases e1; rw [ht] at hf'; cases hf'
  | ite_f _ hf _ ihc ihb => intro _ _ e; cases e with
    | ite_t hc' ht' _ => obtain ⟨e1, _⟩ := ihc hc'; cases e1; rw [hf] at ht'; cases ht'
    | ite_f hc' _ hb' => obtain ⟨e1, e2⟩ := ihc hc'; cases e1; subst e2; exact ihb hb'
  | loop_f _ hf ihc => intro _ _ e; cases e with
    | loop_f hc' _ => obtain ⟨e1, e2⟩ := ihc hc'; exact ⟨rfl, e2⟩
    | loop_t hc' ht' _ _ => obtain ⟨e1, _⟩ := ihc hc'; cases e1; rw [hf] at ht'; cases ht'
    | loop_ret hc' ht' _ => obtain ⟨e1, _⟩ := ihc hc'; cases e1; rw [hf] at ht'; cases ht'
  | loop_t _ ht _ _ ihc ihb ihl => intro _ _ e; cases e with
    | loop_f hc' hf' => obtain ⟨e1, _⟩ := ihc hc'; cases e1; rw [ht] at hf'; cases hf'
    | loop_t hc' _ hb' hl' =>
      obtain ⟨e1, e2⟩ := ihc hc'; cases e1; subst e2
      obtain ⟨_, e4⟩ := ihb hb'; subst e4; exact ihl hl'
    | loop_ret hc' _ hb' => obtain ⟨e1, e2⟩ := ihc hc'; cases e1; subst e2; cases (ihb hb').1
  | loop_ret _ ht _ ihc ihb => intro _ _ e; cases e with
    | loop_f hc' hf' => obtain ⟨e1, _⟩ := ihc hc'; cases e1; rw [ht] at hf'; cases hf'
    | loop_t hc' _ hb' _ => obtain ⟨e1, e2⟩ := ihc hc'; cases e1; subst e2; cases (ihb hb').1
    | loop_ret hc' _ hb' => obtain ⟨e1, e2⟩ := ihc hc'; cases e1; subst e2; exact ihb hb'

/-! ## L3: conservativity over `Machine.Run` -/

/-- Pure trees whose calls satisfy `P`. -/
def Closed (P : Nat → Prop) : {n : Nat} → Tree S n → Prop
  | _, .param _ => True
  | _, .call f _ args => P f ∧ ∀ j, Closed P (args j)
  | _, .form _ args => ∀ j, Closed P (args j)
  | _, .cond c a b => Closed P c ∧ Closed P a ∧ Closed P b
  | _, .field .. => False
  | _, .use .. => False
  | _, .loop .. => False

theorem closed_pure {P : Nat → Prop} {n : Nat} (t : Tree S n) : Closed P t → Pure t := by
  induction t with
  | param => exact fun _ => trivial
  | call _ _ _ ih => exact fun h j => ih j (h.2 j)
  | form _ _ ih => exact fun h j => ih j (h j)
  | cond _ _ _ ihc iha ihb => exact fun h => ⟨ihc h.1, iha h.2.1, ihb h.2.2⟩
  | field => exact False.elim
  | use => exact False.elim
  | loop => exact False.elim

/-- A closed tree calls no field: a record put into it changes nothing. -/
theorem closed_noUse {P : Nat → Prop} {n : Nat} (t : Tree S n) : Closed P t → ∀ r m, ¬ t.Uses r m := by
  induction t with
  | param => intro _ _ _ h; exact h
  | call _ _ _ ih => intro h r m ⟨j, hu⟩; exact ih j (h.2 j) r m hu
  | form _ _ ih => intro h r m ⟨j, hu⟩; exact ih j (h j) r m hu
  | cond _ _ _ ihc iha ihb =>
    intro h r m hu
    rcases hu with hu | hu | hu
    · exact ihc h.1 r m hu
    · exact iha h.2.1 r m hu
    · exact ihb h.2.2 r m hu
  | field => intro h; exact h.elim
  | use => intro h; exact h.elim
  | loop => intro h; exact h.elim

variable {dsT : List (Defn S)}

/-- **L3**, `Run` ⇒ `X`: where `ds` holds the definitions of `dsT` as
`return e;`, a run of `Machine` is a run of `X`, in any frame with its objects. -/
theorem of_run (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d)) {p : Nat}
    {ρ : Fin p → Nat} {σ σ' : Store St} {t : Tree S p} {v : St.Val} (r : Run St M dsT ρ σ t v σ') :
    ∀ F : Frame p, F.loc = ρ → X St M ds F σ (.ex t) (.val v) σ' := by
  induction r with
  | read i hv => intro F hF; subst hF; exact .read i hv
  | form σs _ hop ih => intro F hF; exact .form σs rfl (fun j => ih j F hF) hop
  | call σs _ hd h _ iha ihb =>
    intro F hF; subst hF
    exact .call σs rfl (fun j => iha j F rfl) (hpre _ _ hd) h (.ret (ihb _ rfl))
  | cond_t _ ht _ ihc iha => intro F hF; exact .cond_t (ihc F hF) ht (iha F hF)
  | cond_f _ hf _ ihc ihb => intro F hF; exact .cond_f (ihc F hF) hf (ihb F hF)

/-- What `X` gives back to `Run`: on a closed tree, and on `return e;`. -/
def Back (St : Std S) (M : Modes) (dsT : List (Defn S)) {n : Nat} (F : Frame n) (σ : Store St) :
    Code S n → Res St.Val → Store St → Prop
  | .ex t, .val v, σ' => Closed (· < dsT.length) t → Run St M dsT F.loc σ t v σ'
  | .st (.ret t), .ret v, σ' => Closed (· < dsT.length) t → Run St M dsT F.loc σ t v σ'
  | _, _, _ => True

/-- **L3**, `X` ⇒ `Run`, on trees whose calls stay among the definitions of
`dsT`, each `return e;` in `ds`. -/
theorem to_run (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body)
    {n : Nat} {F : Frame n} {σ σ' : Store St} {c : Code S n} {o : Res St.Val}
    (r : X St M ds F σ c o σ') : Back St M dsT F σ c o σ' := by
  induction r with
  | read i hv => exact fun _ => .read i hv
  | form σs h0 _ hop ih => intro ht; subst h0; exact .form σs (fun j => ih j (ht j)) hop
  | @call n F σ f k args vs D v σ' σs h0 _ hD h _ iha ihb =>
    intro ⟨hf, ha⟩; subst h0
    have hd := List.getElem?_eq_getElem hf
    rw [hpre _ _ hd] at hD; cases hD
    exact .call σs (fun j => iha j (ha j)) hd h (ihb (hcl _ _ hd))
  | cond_t _ ht _ ihc iha => exact fun h => .cond_t (ihc h.1) ht (iha h.2.1)
  | cond_f _ hf _ ihc ihb => exact fun h => .cond_f (ihc h.1) hf (ihb h.2.2)
  | ret _ ih => exact ih
  | use => exact fun h => h.elim
  | _ => trivial

/-- Values ⇒ `X`, through `Machine.of_eval`. -/
theorem x_of_eval {pk : Pick S} (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body) {n : Nat} {η : Fin n → St.Val}
    {t : Tree S n} {v : St.Val} (ht : Closed (· < dsT.length) t) (e : Eval St pk dsT η t v)
    (F : Frame n) (σ : Store St) (hσ : Holds F.loc σ η) : X St M ds F σ (.ex t) (.val v) σ :=
  of_run hpre (of_eval (fun i d hd => closed_pure _ (hcl i d hd)) e (closed_pure _ ht) _ _ hσ) F rfl

/-- `X` ⇒ values, through `Machine.to_eval`. -/
theorem eval_of_x {pk : Pick S} (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body) {n : Nat} {η : Fin n → St.Val}
    {F : Frame n} {σ σ' : Store St} {t : Tree S n} {v : St.Val} (ht : Closed (· < dsT.length) t)
    (r : X St M ds F σ (.ex t) (.val v) σ') (hσ : Holds F.loc σ η) : Eval St pk dsT η t v :=
  to_eval (to_run hpre hcl r ht) hσ

/-! ## L4a: the counted loop

```cpp
T times(T x, size_t n) {                  // x, n by value
  for (size_t i = 0; i < n; ++i) x = e;   // e over x, n, i
  return x;
}
```
-/

def two {V : Type} {q : Nat} (a b : V) : Fin q → V := fun j => if j.val = 0 then a else b

def three {V : Type} (a b c : V) : Fin 3 → V :=
  fun j => if j.val = 0 then a else if j.val = 1 then b else c

/-- What the counted loop asks of the signature: `<` on counters and `++`, tied
to `St.count` and `St.index`.  `<` is asked only below the count. -/
structure Counter (St : Std S) (ltF incF : S.Form) : Prop where
  lt : ∀ i m c, St.count c = some m → i ≤ m →
    ∃ w, St.op ltF (two (St.index i) c) = some w ∧ St.truth w = some (decide (i < m))
  inc : ∀ i, St.op incF (fun _ => St.index i) = some (St.index (i + 1))

/-- The body: variables `x` (0), `n` (1), and in the loop `i` (2); `z` is the
literal `0`. -/
def timesBody (z : Tree S 2) (ltF incF : S.Form) (e : Tree S 3) : Stmt S 2 :=
  .seq (forD z (.form ltF (two (.param 2) (.param 1)))                 -- for (size_t i = 0; i < n;
      (.assign 2 (.form incF (fun _ => .param 2)))                      --   ++i)
      (.assign 0 e))                                                    --   x = e;
    (.ret (.param 0))                                                   -- return x;

section Times

variable {pk : Pick S} {ltF incF : S.Form} {z : Tree S 2} {e : Tree S 3} {c : St.Val} {m : Nat}

/-- The state of the loop at index `i`, with accumulator `a`. -/
def Inv (F : Frame 3) (τ : Store St) (c a : St.Val) (i : Nat) : Prop :=
  τ[F.loc 0]? = some a ∧ τ[F.loc 1]? = some c ∧ τ[F.loc 2]? = some (St.index i)

theorem inv_holds {F : Frame 3} {τ : Store St} {a : St.Val} {i : Nat} (h : Inv F τ c a i) :
    Holds F.loc τ (three a c (St.index i)) := by
  intro ⟨j, hj⟩
  rcases (by omega : j = 0 ∨ j = 1 ∨ j = 2) with rfl | rfl | rfl
  · exact h.1
  · exact h.2.1
  · exact h.2.2

theorem cond_run (H : Counter St ltF incF) (hc : St.count c = some m) (F : Frame 3) (τ : Store St) {a : St.Val} {i : Nat} (h : Inv F τ c a i) (hi : i ≤ m) :
    ∃ w, X St M ds F τ (.ex (.form ltF (two (.param 2) (.param 1)))) (.val w) τ ∧
      St.truth w = some (decide (i < m)) := by
  obtain ⟨w, hw, ht⟩ := H.lt i m c hc hi
  refine ⟨w, .form (vs := two (St.index i) c) (fun _ => τ) rfl (fun j => ?_) hw, ht⟩
  simp only [two]; split
  · exact .read _ h.2.2
  · exact .read _ h.2.1

/-- The loop runs to the end of the count from index `i`, by induction on what
remains: the loop ends, which is proved, not assumed. -/
theorem loop_runs (H : Counter St ltF incF) (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body)
    (hec : Closed (· < dsT.length) e) (hc : St.count c = some m) (F : Frame 3) (hw0 : F.wr 0 = true) (hw2 : F.wr 2 = true)
    (hb0 : F.base ≤ F.loc 0) (hb2 : F.base ≤ F.loc 2) (h01 : F.loc 0 ≠ F.loc 1)
    (h02 : F.loc 0 ≠ F.loc 2) (h12 : F.loc 1 ≠ F.loc 2)
    {vs : Nat → St.Val} (hs : ∀ i, i < m → Eval St pk dsT (three (vs i) c (St.index i)) e (vs (i + 1))) :
    ∀ r i (τ : Store St), i + r = m → Inv F τ c (vs i) i →
      ∃ τ', X St M ds F τ (.st (.loop (.form ltF (two (.param 2) (.param 1)))
        (.seq (.assign 0 e) (.assign 2 (.form incF (fun _ => .param 2)))))) .fell τ' ∧
        τ'[F.loc 0]? = some (vs m) := by
  intro r
  induction r with
  | zero =>
    intro i τ hi h
    obtain ⟨w, rc, ht⟩ := cond_run (M := M) (ds := ds) H hc F τ h (by omega)
    refine ⟨τ, .loop_f rc (by rw [ht]; simp; omega), ?_⟩
    rw [← (show i = m by omega)]; exact h.1
  | succ r ih =>
    intro i τ hi h
    obtain ⟨w, rc, ht⟩ := cond_run (M := M) (ds := ds) H hc F τ h (by omega)
    have re := x_of_eval (M := M) hpre hcl hec (hs i (by omega)) F τ (inv_holds h)
    have hl0 : F.loc 0 < τ.length := (List.getElem?_eq_some_iff.mp h.1).1
    have hl2 : F.loc 2 < τ.length := (List.getElem?_eq_some_iff.mp h.2.2).1
    let τ₁ := τ.set (F.loc 0) (vs (i + 1))
    have h₁ : τ₁[F.loc 2]? = some (St.index i) := by rw [List.getElem?_set_ne h02]; exact h.2.2
    have ri : X St M ds F τ₁ (.ex (.form incF (fun _ => .param 2))) (.val (St.index (i + 1))) τ₁ :=
      .form (vs := fun _ => St.index i) (fun _ => τ₁) rfl (fun _ => .read _ h₁) (H.inc i)
    have h' : Inv F (τ₁.set (F.loc 2) (St.index (i + 1))) c (vs (i + 1)) (i + 1) := by
      refine ⟨?_, ?_, ?_⟩
      · rw [List.getElem?_set_ne (Ne.symm h02), List.getElem?_set_self hl0]
      · rw [List.getElem?_set_ne h12.symm, List.getElem?_set_ne h01]; exact h.2.1
      · rw [List.getElem?_set_self (by rw [List.length_set]; exact hl2)]
    obtain ⟨τ', rl, hv⟩ := ih (i + 1) _ (by omega) h'
    exact ⟨τ', .loop_t rc (by rw [ht]; simp; omega)
      (.seq_fell (.assign re hw0 hb0) (.assign ri hw2 hb2)) rl, hv⟩

/-- **L4a.**  From a frame where `x` holds `vs 0` and `n` a value that counts
`m`, the body returns `vs m`, for every `m`. -/
theorem times_runs (H : Counter St ltF incF) (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body)
    (hec : Closed (· < dsT.length) e) (hc : St.count c = some m) (hz : Closed (· < dsT.length) z) (hz0 : ∀ η, Eval St pk dsT η z (St.index 0))
    {vs : Nat → St.Val} (hs : ∀ i, i < m → Eval St pk dsT (three (vs i) c (St.index i)) e (vs (i + 1)))
    (F : Frame 2) (σ : Store St) (h0 : σ[F.loc 0]? = some (vs 0)) (h1 : σ[F.loc 1]? = some c)
    (h01 : F.loc 0 ≠ F.loc 1) (hw : F.wr 0 = true) (hb : F.base ≤ F.loc 0) :
    ∃ σ', X St M ds F σ (.st (timesBody z ltF incF e)) (.ret (vs m)) σ' := by
  have hl0 : F.loc 0 < σ.length := (List.getElem?_eq_some_iff.mp h0).1
  have hl1 : F.loc 1 < σ.length := (List.getElem?_eq_some_iff.mp h1).1
  have rz := x_of_eval (M := M) hpre hcl hz (hz0 (two (vs 0) c)) F σ (fun ⟨j, hj⟩ => by
    rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl
    · exact h0
    · exact h1)
  let G := F.push σ.length
  have g0 : G.loc 0 = F.loc 0 := rfl
  have g1 : G.loc 1 = F.loc 1 := rfl
  have g2 : G.loc 2 = σ.length := rfl
  have hI : Inv G (σ ++ [St.index 0]) c (vs 0) 0 := by
    refine ⟨?_, ?_, ?_⟩
    · rw [g0, List.getElem?_append_left hl0]; exact h0
    · rw [g1, List.getElem?_append_left hl1]; exact h1
    · rw [g2]; simp
  obtain ⟨τ', rl, hv⟩ := loop_runs H hpre hcl hec hc G hw rfl hb (show F.base ≤ σ.length by omega) h01
    (show F.loc 0 ≠ σ.length by omega) (show F.loc 1 ≠ σ.length by omega) hs m 0 _ (by omega) hI
  have hk := (keeps rl).1
  simp only [List.length_append, List.length_cons, List.length_nil] at hk
  have hx : (τ'.take σ.length)[F.loc 0]? = some (vs m) := by
    simp only [List.getElem?_take, hl0, ite_true]; exact hv
  exact ⟨_, .seq_fell (.decl rz rl) (.ret (.read 0 hx))⟩

/-- `alloc` with no binding: each object new, on top of the store. -/
theorem alloc_none : ∀ {k : Nat} (vs : Fin k → St.Val) (σ : Store St) (j : Fin k),
    (alloc (fun _ => none) vs σ).2 j = σ.length + j.val
  | 0, _, _, j => j.elim0
  | _ + 1, vs, σ, j => by
    refine Fin.cases ?_ (fun j => ?_) j
    · simp [alloc, obtain1]
    · simp only [alloc, Fin.cases_succ, obtain1]
      rw [alloc_none]; simp; omega

/-- **L4a**, the call: `times(x, n)`, with `x` and `n` by value, has the value
`vs m` and leaves the store as it found it. -/
theorem times_call (H : Counter St ltF incF) (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body)
    (hec : Closed (· < dsT.length) e) (hc : St.count c = some m) (hz : Closed (· < dsT.length) z) (hz0 : ∀ η, Eval St pk dsT η z (St.index 0))
    {g : Nat} (hg : ds[g]? = some ⟨2, timesBody z ltF incF e⟩) (hM : ∀ i, M g i = .val)
    {vs : Nat → St.Val} (hs : ∀ i, i < m → Eval St pk dsT (three (vs i) c (St.index i)) e (vs (i + 1)))
    {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 2 → Tree S n)
    (ha : ∀ j, X St M ds F σ (.ex (args j)) (.val (two (vs 0) c j)) σ) :
    X St M ds F σ (.ex (.call g 2 args)) (.val (vs m)) σ := by
  have hbs : bindings M g F.loc args = fun _ => none := by
    funext j; simp [bindings, binding, hM]
  have hget := alloc_get (bindings M g F.loc args) (two (vs 0) c) σ
    (fun j l hl => by rw [hbs] at hl; cases hl)
  have hloc : ∀ j, (alloc (bindings M g F.loc args) (two (vs 0) c) σ).2 j = σ.length + j.val := by
    rw [hbs]; exact alloc_none _ _
  obtain ⟨σ', rb⟩ := times_runs H hpre hcl hec hc hz hz0 hs
    (callee M g F args (two (vs 0) c) σ (rfl : (⟨2, timesBody z ltF incF e⟩ : Fn S).params = 2)) _
    (hget 0) (hget 1) (by simp [hloc]) (by simp [hM, byVal]) (by simp [hloc])
  have r := X.call (fun _ => σ) rfl ha hg rfl rb
  rwa [call_store r] at r

/-- The step as a call: `x = f(x, i)`, `f` a definition of two parameters. -/
def stepCall (f : Nat) : Tree S 3 := .call f 2 (two (.param 0) (.param 2))

/-- A step of `Eval.loop` is a value of `x = f(x, i)` and back. -/
theorem step_iff {f : Nat} {d : Defn S} (hd : dsT[f]? = some d) (h : d.params = 0 + 2)
    (ws : Fin 0 → St.Val) (a w : St.Val) (i : Nat) :
    Eval St pk dsT (fun j => stepArgs a (St.index i) ws (Fin.cast h j)) d.body w ↔
      Eval St pk dsT (three a c (St.index i)) (stepCall f) w := by
  constructor
  · intro hb
    refine .call (vs := stepArgs a (St.index i) ws) (fun ⟨j, hj⟩ => ?_) hd h hb
    rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl
    · exact .param 0
    · exact .param 2
  · intro e'
    cases e' with
    | call hargs hd' h' hb =>
      rw [hd] at hd'; cases hd'
      have hv : ∀ j : Fin 2, _ = stepArgs a (St.index i) ws j := fun ⟨j, hj⟩ => by
        rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl
        · exact deterministic (hargs 0) (.param 0)
        · exact deterministic (hargs 1) (.param 2)
      rwa [funext hv] at hb

/-- **L4a ⇒ `Eval.loop`**: where `Eval` gives a loop of `f` without captured
values a value, `times(x, n)` with step `f` has it.  The loop's record is any:
a closed step reads none of it. -/
theorem times_of_loop (H : Counter St ltF incF) (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body)
    (hz : Closed (· < dsT.length) z) (hz0 : ∀ η, Eval St pk dsT η z (St.index 0))
    {f : Nat} (hf : f < dsT.length) {g : Nat}
    (hg : ds[g]? = some ⟨2, timesBody z ltF incF (stepCall f)⟩) (hM : ∀ i, M g i = .val)
    {n : Nat} {η : Fin n → St.Val} {gs : Nat → (m : Nat) → Tree S m} {t₁ t₀ : Tree S n}
    {ws : Fin 0 → Tree S n} {v : St.Val}
    (h₁ : Closed (· < dsT.length) t₁) (h₀ : Closed (· < dsT.length) t₀)
    (e : Eval St pk dsT η (.loop f 0 gs t₁ t₀ ws) v) (F : Frame n) (σ : Store St) (hσ : Holds F.loc σ η) :
    X St M ds F σ (.ex (.call g 2 (two t₀ t₁))) (.val v) σ := by
  cases e with
  | @loop _ _ _ _ _ _ _ _ c v₀ m ws' d vs hn hm hz' _ hd h h0 hs =>
    rw [inst_of_noUse gs d.body (closed_noUse _ (hcl f d hd))] at hs
    have hec : Closed (· < dsT.length) (stepCall (S := S) f) :=
      ⟨hf, fun ⟨j, hj⟩ => by simp only [two]; split <;> trivial⟩
    refine times_call H hpre hcl hec hm hz hz0 hg hM
      (fun i hi => (step_iff hd h ws' (vs i) _ i).mp (hs i hi)) F σ _ (fun ⟨j, hj⟩ => ?_)
    rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl
    · rw [show two (vs 0) c ⟨0, hj⟩ = v₀ from h0]; exact x_of_eval (M := M) hpre hcl h₀ hz' F σ hσ
    · exact x_of_eval (M := M) hpre hcl h₁ hn F σ hσ

/-- The loop of `timesBody`. -/
abbrev loopS (ltF incF : S.Form) (e : Tree S 3) : Stmt S 3 :=
  .loop (.form ltF (two (.param 2) (.param 1))) (.seq (.assign 0 e) (.assign 2 (.form incF (fun _ => .param 2))))

/-- The condition, read back: its truth is that of `i < m`, and it leaves the store. -/
theorem cond_back (H : Counter St ltF incF) (hc : St.count c = some m) {F : Frame 3} {τ τ₁ : Store St}
    {a v : St.Val} {i : Nat} (h : Inv F τ c a i) (hi : i ≤ m)
    (rc : X St M ds F τ (.ex (.form ltF (two (.param 2) (.param 1)))) (.val v) τ₁) :
    St.truth v = some (decide (i < m)) ∧ τ₁ = τ := by
  obtain ⟨w, rc', ht⟩ := cond_run (M := M) (ds := ds) H hc F _ h hi
  obtain ⟨e1, e2⟩ := det rc rc'; cases e1; exact ⟨ht, e2⟩

/-- The loop's body never returns. -/
theorem body_falls {F : Frame 3} {τ τ' : Store St} {w : St.Val}
    (rb : X St M ds F τ (.st (.seq (.assign 0 e) (.assign 2 (.form incF (fun _ => .param 2))))) (.ret w) τ') :
    False := by
  cases rb with
  | seq_fell _ ri => cases ri
  | seq_ret ra => cases ra

/-- The loop invariant read backwards, by induction on what remains of the
count: every run of the loop from index `i` falls through, after the steps that
`Eval` gives, with `x` holding `vs m`. -/
theorem loop_back (H : Counter St ltF incF) (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body)
    (hec : Closed (· < dsT.length) e) (hc : St.count c = some m) (F : Frame 3)
    (h01 : F.loc 0 ≠ F.loc 1) (h02 : F.loc 0 ≠ F.loc 2) (h12 : F.loc 1 ≠ F.loc 2) :
    ∀ k i a (τ τ' : Store St) (o : Res St.Val), i + k = m → Inv F τ c a i →
      X St M ds F τ (.st (loopS ltF incF e)) o τ' → ∃ vs : Nat → St.Val, vs i = a ∧
      (∀ j, i ≤ j → j < m → Eval St pk dsT (three (vs j) c (St.index j)) e (vs (j + 1))) ∧
      τ'[F.loc 0]? = some (vs m) ∧ o = .fell := by
  intro k
  induction k with
  | zero =>
    intro i a τ τ' o hk h r
    cases r with
    | loop_f rc hf =>
      obtain ⟨ht, e2⟩ := cond_back H hc h (by omega) rc; subst e2
      have him : i = m := by omega
      subst him
      exact ⟨fun _ => a, rfl, fun _ _ _ => by omega, h.1, rfl⟩
    | loop_t rc ht _ _ =>
      have := (cond_back H hc h (by omega) rc).1; rw [ht] at this; simp at this; omega
    | loop_ret _ _ rb => exact (body_falls rb).elim
  | succ k ih =>
    intro i a τ τ' o hk h r
    cases r with
    | loop_f rc hf =>
      have := (cond_back H hc h (by omega) rc).1; rw [hf] at this; simp at this; omega
    | loop_ret _ _ rb => exact (body_falls rb).elim
    | loop_t rc ht rb rl =>
      rw [(cond_back H hc h (by omega) rc).2] at rb
      have hl0 := (List.getElem?_eq_some_iff.mp h.1).1
      have hl2 := (List.getElem?_eq_some_iff.mp h.2.2).1
      cases rb with
      | seq_fell ra ri =>
        cases ra with
        | @assign _ _ _ _ _ _ w' re _ _ =>
          cases (show _ = _ from keeps re)
          have hstep := eval_of_x (pk := pk) hpre hcl hec re (inv_holds h)
          have h₁ : (τ.set (F.loc 0) w')[F.loc 2]? = some (St.index i) := by
            rw [List.getElem?_set_ne h02]; exact h.2.2
          have ri' : X St M ds F (τ.set (F.loc 0) w') (.ex (.form incF (fun _ => .param 2)))
              (.val (St.index (i + 1))) (τ.set (F.loc 0) w') :=
            .form (vs := fun _ => St.index i) (fun _ => _) rfl (fun _ => .read _ h₁) (H.inc i)
          cases ri with
          | assign rinc _ _ =>
            obtain ⟨e3, e4⟩ := det rinc ri'; cases e3; subst e4
            have h' : Inv F ((τ.set (F.loc 0) w').set (F.loc 2) (St.index (i + 1))) c w' (i + 1) := by
              refine ⟨?_, ?_, ?_⟩
              · rw [List.getElem?_set_ne (Ne.symm h02), List.getElem?_set_self hl0]
              · rw [List.getElem?_set_ne h12.symm, List.getElem?_set_ne h01]; exact h.2.1
              · rw [List.getElem?_set_self (by rw [List.length_set]; exact hl2)]
            obtain ⟨vs, hv0, hs, hv, ho⟩ := ih (i + 1) w' _ _ _ (by omega) h' rl
            refine ⟨fun j => if j = i then a else vs j, by simp, fun j h1 h2 => ?_, ?_, ho⟩
            · by_cases hj : j = i
              · subst hj; simp only [ite_true, show j + 1 ≠ j by omega, ite_false, hv0]; exact hstep
              · simp only [hj, ite_false, show j + 1 ≠ i by omega]; exact hs j (by omega) h2
            · simp only [show m ≠ i by omega, ite_false]; exact hv

/-- **L4a, converse**: every run of `times(x, n)` with step `f` is one that
`Eval.loop` describes, where the bound `n` counts. -/
theorem loop_of_times (H : Counter St ltF incF) (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body)
    (hz : Closed (· < dsT.length) z) (hz0 : ∀ η, Eval St pk dsT η z (St.index 0))
    {f : Nat} {d : Defn S} (hd : dsT[f]? = some d) (h2 : d.params = 0 + 2) {g : Nat}
    (hg : ds[g]? = some ⟨2, timesBody z ltF incF (stepCall f)⟩) (hM : ∀ i, M g i = .val)
    {n : Nat} {η : Fin n → St.Val} {gs : Nat → (m : Nat) → Tree S m} {t₁ t₀ : Tree S n} {v : St.Val}
    (h₁ : Closed (· < dsT.length) t₁) (h₀ : Closed (· < dsT.length) t₀)
    (hn : ∀ c, Eval St pk dsT η t₁ c → ∃ m, St.count c = some m)
    {F : Frame n} {σ σ' : Store St} (hσ : Holds F.loc σ η)
    (r : X St M ds F σ (.ex (.call g 2 (two t₀ t₁))) (.val v) σ') :
    Eval St pk dsT η (.loop f 0 gs t₁ t₀ (fun j => j.elim0)) v := by
  have hec : Closed (· < dsT.length) (stepCall (S := S) f) :=
    ⟨(List.getElem?_eq_some_iff.mp hd).1, fun ⟨j, hj⟩ => by simp only [two]; split <;> trivial⟩
  cases r with
  | @call _ _ _ _ _ _ vs2 D _ _ σs h0 hargs hD h rb =>
    rw [hg] at hD; cases hD
    have hc := chain_const σs (fun j => keeps (hargs j))
    have ha : ∀ j, X St M ds F σ (.ex (two t₀ t₁ j)) (.val (vs2 j)) σ := fun j => by
      have := hargs j; rwa [hc j.castSucc, hc j.succ, h0] at this
    have e0 := eval_of_x (pk := pk) hpre hcl h₀ (ha 0 : X St M ds F σ (.ex t₀) _ σ) hσ
    have e1 := eval_of_x (pk := pk) hpre hcl h₁ (ha 1 : X St M ds F σ (.ex t₁) _ σ) hσ
    obtain ⟨m, hm⟩ := hn _ e1
    rw [hc, h0] at rb
    have hbs : bindings (k := 2) M g F.loc (two t₀ t₁) = fun _ => none := by
      funext j; simp [bindings, binding, hM]
    have hget := alloc_get (bindings (k := 2) M g F.loc (two t₀ t₁)) vs2 σ
      (fun j l hl => by rw [hbs] at hl; cases hl)
    have hloc : ∀ j, (alloc (bindings (k := 2) M g F.loc (two t₀ t₁)) vs2 σ).2 j = σ.length + j.val := by
      rw [hbs]; exact alloc_none _ _
    have hl0 := (List.getElem?_eq_some_iff.mp (hget 0)).1
    have hl1 := (List.getElem?_eq_some_iff.mp (hget 1)).1
    cases rb with
    | seq_ret rfor =>
      cases rfor with
      | decl rz rl =>
        cases (show _ = _ from keeps rz)
        cases deterministic (eval_of_x (pk := pk) hpre hcl hz rz (fun i => hget (Fin.cast h i))) (hz0 _)
        obtain ⟨_, _, _, _, hf⟩ := loop_back (pk := pk) H hpre hcl hec hm _ (by simp [Frame.push, hloc]) (by simp [Frame.push]; omega)
          (by simp [Frame.push]; omega) m 0 (vs2 0) _ _ _ (by omega)
          ⟨by simp [Frame.push, List.getElem?_append_left hl0]; exact hget 0,
           by simp [Frame.push, List.getElem?_append_left hl1]; exact hget 1, by simp [Frame.push]⟩ rl
        cases hf
    | seq_fell rfor rret =>
      cases rfor with
      | decl rz rl =>
        cases (show _ = _ from keeps rz)
        cases deterministic (eval_of_x (pk := pk) hpre hcl hz rz (fun i => hget (Fin.cast h i))) (hz0 _)
        obtain ⟨vs, hv0, hs, hv, -⟩ := loop_back H hpre hcl hec hm _ (by simp [Frame.push, hloc])
          (by simp [Frame.push]; omega) (by simp [Frame.push]; omega) m 0 (vs2 0) _ _ _ (by omega)
          ⟨by simp [Frame.push, List.getElem?_append_left hl0]; exact hget 0,
           by simp [Frame.push, List.getElem?_append_left hl1]; exact hget 1, by simp [Frame.push]⟩ rl
        cases rret with
        | ret rr =>
          cases rr with
          | read _ hx =>
            have hl0' := (List.getElem?_eq_some_iff.mp (hget (Fin.cast h 0))).1
            simp only [List.getElem?_take, hl0', ite_true] at hx
            cases Option.some.inj (hx.symm.trans hv)
            exact .loop (ws := fun j => j.elim0) e1 hm e0 (fun j => j.elim0) hd h2 hv0
              (fun i hi => by
                rw [inst_of_noUse gs d.body (closed_noUse _ (hcl f d hd))]
                exact (step_iff hd h2 _ (vs i) _ i).mpr (hs i (Nat.zero_le _) hi))

/-- **L4a** as an equivalence: with the same hypotheses, `Eval` gives the loop
the value `v` exactly when the machine gives `times(x, n)` that value. -/
theorem loop_iff (H : Counter St ltF incF) (hpre : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → ds[i]? = some (lift d))
    (hcl : ∀ (i : Nat) (d : Defn S), dsT[i]? = some d → Closed (· < dsT.length) d.body)
    (hz : Closed (· < dsT.length) z) (hz0 : ∀ η, Eval St pk dsT η z (St.index 0))
    {f : Nat} {d : Defn S} (hd : dsT[f]? = some d) (h2 : d.params = 0 + 2) {g : Nat}
    (hg : ds[g]? = some ⟨2, timesBody z ltF incF (stepCall f)⟩) (hM : ∀ i, M g i = .val)
    {n : Nat} {η : Fin n → St.Val} {gs : Nat → (m : Nat) → Tree S m} {t₁ t₀ : Tree S n} {v : St.Val}
    (h₁ : Closed (· < dsT.length) t₁) (h₀ : Closed (· < dsT.length) t₀)
    (hn : ∀ c, Eval St pk dsT η t₁ c → ∃ m, St.count c = some m)
    (F : Frame n) (σ : Store St) (hσ : Holds F.loc σ η) :
    Eval St pk dsT η (.loop f 0 gs t₁ t₀ (fun j => j.elim0)) v ↔
      X St M ds F σ (.ex (.call g 2 (two t₀ t₁))) (.val v) σ :=
  ⟨fun e => times_of_loop H hpre hcl hz hz0 (List.getElem?_eq_some_iff.mp hd).1 hg hM h₁ h₀ e F σ hσ,
   fun r => loop_of_times H hpre hcl hz hz0 hd h2 hg hM h₁ h₀ hn hσ r⟩

end Times

end Jlt.Local
