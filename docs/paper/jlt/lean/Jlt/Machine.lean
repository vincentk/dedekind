import Jlt.Templates

/-!
# A machine of objects for pure calls, and its agreement with `Eval`

`Jlt.Templates.Eval` reads a call at the level of values: the arguments are
evaluated, the parameters are bound to their values, the body is evaluated.
The standard describes a call through objects, and `Run` follows its sentences,
for pure calls only.

* Each parameter is initialised with its argument ([expr.call]/6).  A parameter
  by value is an object of its own.  A parameter by reference to const binds to
  the object of an lvalue argument ([dcl.init.ref]/5.1), and to a temporary,
  materialised from a prvalue argument, otherwise ([dcl.init.ref]/5.3).
* Reading a parameter reads the object it names: "the object indicated by the
  glvalue is read, and the value contained in the object is the prvalue result"
  ([conv.lval]/3.4).
* The value of a call is the value of the returned operand ([expr.call]/8,
  [stmt.return]/2), a prvalue: "the value that the expression stores into its
  context" ([basic.lval]/5); a scalar result has no object.
* Parameters have automatic storage duration ([basic.stc.auto]/1), so the
  storage of a call's objects is obtained at the call and released at its
  return; the properties of an object hold only during its lifetime
  ([basic.life]/1, /4).  The store is therefore a stack, by the standard's own
  rules of storage duration; its layout is not the standard's concern, as
  implementations "need not copy or emulate the structure of the abstract
  machine" ([intro.abstract]/1).

Purity (Rule 1) is the boundary of the machine, not a hypothesis of its
theorems: an object is written once, when it is initialised; no rule writes to
an object after that, no reference can be written through, there are no threads.
Only parameters, forms, calls and conditionals have rules; a field of a record,
a use of a template and a loop have none, so a tree with one of them has no run.
Values are atoms.

`run_store`: a run leaves the store as it found it, the precise form of "no
effect but its result".  `args_any_order`: the arguments may be run in any
order.  `to_eval` and `of_eval`: the machine and `Eval` agree, in both modes of
parameters.  `flip_test` and `twice_test` run Listing 1 and a caller that passes
its own parameter on.
-/

set_option autoImplicit false

namespace Jlt.Machine

open Jlt.Templates

variable {S : Sig} {St : Std S}

/-- The store: the objects whose storage is obtained, in the order it was
obtained, each with the value it was initialised with.  An object is its place
in the list.  Storage is released from the end. -/
abbrev Store (St : Std S) := List St.Val

/-- How a parameter is declared: by value, or by reference to const. -/
inductive Mode where
  | val : Mode
  | cref : Mode

/-- The modes of the parameters of the program's definitions, beside
`Defn`: the mode of parameter `j` of the definition at place `f`. -/
abbrev Modes := Nat → Nat → Mode

/-- The frame `ρ`, the object of each parameter, holds the values `η` in the
store `σ`. -/
def Holds {p : Nat} (ρ : Fin p → Nat) (σ : Store St) (η : Fin p → St.Val) : Prop :=
  ∀ i, σ[ρ i]? = some (η i)

/-- The object a parameter binds to without a new one: for a reference to const
whose argument is a parameter of the caller, an lvalue, that parameter's object
([dcl.init.ref]/5.1); otherwise none, and a new object is created. -/
def binding {p : Nat} (m : Mode) (t : Tree S p) (ρ : Fin p → Nat) : Option Nat :=
  match m, t with
  | .cref, .param i => some (ρ i)
  | _, _ => none

/-- One parameter's object: the object it binds to, or new storage at the top
of the store, initialised with the argument's value: a parameter by value
([expr.call]/6), or a temporary for a reference ([dcl.init.ref]/5.3). -/
def obtain1 (b : Option Nat) (v : St.Val) (σ : Store St) : Store St × Nat :=
  match b with
  | some l => (σ, l)
  | none => (σ ++ [v], σ.length)

/-- The objects of a call's parameters, left to right: the store with the new
ones, and the frame. -/
def alloc : {k : Nat} → (Fin k → Option Nat) → (Fin k → St.Val) → Store St →
    Store St × (Fin k → Nat)
  | 0, _, _, σ => (σ, fun j => j.elim0)
  | _ + 1, bs, vs, σ =>
    ((alloc (fun j => bs j.succ) (fun j => vs j.succ) (obtain1 (bs 0) (vs 0) σ).1).1,
     Fin.cases (obtain1 (bs 0) (vs 0) σ).2
       (alloc (fun j => bs j.succ) (fun j => vs j.succ) (obtain1 (bs 0) (vs 0) σ).1).2)

/-- The bindings of a call of the definition `f` with the arguments `args`. -/
def bindings (M : Modes) (f : Nat) {p k : Nat} (ρ : Fin p → Nat) (args : Fin k → Tree S p) :
    Fin k → Option Nat :=
  fun j => binding (M f j.val) (args j) ρ

/-- A run of the tree `t` in the frame `ρ` from the store `σ`: its value `v` and
the store `σ'` after it.  The parts of a form and the arguments of a call run
left to right, the stores `σs` between them; the standard leaves the order
unspecified ([expr.call]/7: the initialisation of a parameter "is
indeterminately sequenced with respect to that of any other parameter"), and
`args_any_order` proves that it does not matter here.
* `read`: the value of the object the parameter names ([conv.lval]/3.4), which
  must be in the store, alive ([basic.life]/4).
* `form`: the value the standard gives the form at the values of its parts.
* `call`: the objects of the parameters (`alloc`); the body in their frame; its
  value is the call's ([expr.call]/8, [basic.lval]/5).  At return the storage the
  call obtained is released.  [expr.call]/6 leaves it to the implementation
  whether a parameter's lifetime ends at return or at the end of the
  full-expression; the machine takes the first.  A temporary bound to a
  reference parameter persists to the end of the full-expression
  ([class.temporary]/6.9); the machine releases it at return, which no read can
  tell apart, as nothing names it after the call.
* `cond_t`, `cond_f`: the condition, then only the branch it selects
  ([expr.cond], [stmt.if]). -/
inductive Run (St : Std S) (M : Modes) (ds : List (Defn S)) :
    {p : Nat} → (Fin p → Nat) → Store St → Tree S p → St.Val → Store St → Prop where
  | read {p : Nat} {ρ : Fin p → Nat} {σ : Store St} {v : St.Val} (i : Fin p) :
      σ[ρ i]? = some v → Run St M ds ρ σ (.param i) v σ
  | form {p : Nat} {ρ : Fin p → Nat} {φ : S.Form} {args : Fin (S.arity φ) → Tree S p}
      {vs : Fin (S.arity φ) → St.Val} {v : St.Val} (σs : Fin (S.arity φ + 1) → Store St) :
      (∀ j, Run St M ds ρ (σs j.castSucc) (args j) (vs j) (σs j.succ)) → St.op φ vs = some v →
      Run St M ds ρ (σs 0) (.form φ args) v (σs (Fin.last _))
  | call {p : Nat} {ρ : Fin p → Nat} {f k : Nat} {args : Fin k → Tree S p}
      {vs : Fin k → St.Val} {d : Defn S} {v : St.Val} {σ' : Store St}
      (σs : Fin (k + 1) → Store St) :
      (∀ j, Run St M ds ρ (σs j.castSucc) (args j) (vs j) (σs j.succ)) → ds[f]? = some d →
      (h : d.params = k) →
      Run St M ds (fun i => (alloc (bindings M f ρ args) vs (σs (Fin.last k))).2 (Fin.cast h i))
        (alloc (bindings M f ρ args) vs (σs (Fin.last k))).1 d.body v σ' →
      Run St M ds ρ (σs 0) (.call f k args) v (σ'.take (σs (Fin.last k)).length)
  | cond_t {p : Nat} {ρ : Fin p → Nat} {σ σ₁ σ₂ : Store St} {c a b : Tree S p} {v w : St.Val} :
      Run St M ds ρ σ c v σ₁ → St.truth v = some true → Run St M ds ρ σ₁ a w σ₂ →
      Run St M ds ρ σ (.cond c a b) w σ₂
  | cond_f {p : Nat} {ρ : Fin p → Nat} {σ σ₁ σ₂ : Store St} {c a b : Tree S p} {v w : St.Val} :
      Run St M ds ρ σ c v σ₁ → St.truth v = some false → Run St M ds ρ σ₁ b w σ₂ →
      Run St M ds ρ σ (.cond c a b) w σ₂

/-- The trees the machine covers: no field, no use, no loop. -/
def Pure : {p : Nat} → Tree S p → Prop
  | _, .param _ => True
  | _, .call _ _ args => ∀ j, Pure (args j)
  | _, .form _ args => ∀ j, Pure (args j)
  | _, .cond c a b => Pure c ∧ Pure a ∧ Pure b
  | _, .field .. => False
  | _, .use .. => False
  | _, .loop .. => False

/-- Every definition of the program has a body the machine covers. -/
def PureDefs (ds : List (Defn S)) : Prop :=
  ∀ (i : Nat) (d : Defn S), ds[i]? = some d → Pure d.body

/-! ## Proofs -/

variable {M : Modes} {ds : List (Defn S)}

theorem get_of_prefix {α : Type} {σ σ' : List α} (h : σ <+: σ') {l : Nat} {v : α}
    (hl : σ[l]? = some v) : σ'[l]? = some v := by
  obtain ⟨e, rfl⟩ := h
  have : l < σ.length := by
    rcases Nat.lt_or_ge l σ.length with h' | h'
    · exact h'
    · rw [List.getElem?_eq_none h'] at hl; cases hl
  rw [List.getElem?_append_left this, hl]

theorem obtain1_prefix (b : Option Nat) (v : St.Val) (σ : Store St) : σ <+: (obtain1 b v σ).1 := by
  cases b
  · exact List.prefix_append _ _
  · exact List.prefix_refl _

theorem obtain1_get {b : Option Nat} {v : St.Val} {σ : Store St}
    (hb : ∀ l, b = some l → σ[l]? = some v) : (obtain1 b v σ).1[(obtain1 b v σ).2]? = some v := by
  cases b with
  | none => exact List.getElem?_concat_length
  | some l => exact hb l rfl

/-- The objects of a call are obtained on top of the store. -/
theorem alloc_prefix : ∀ {k : Nat} (bs : Fin k → Option Nat) (vs : Fin k → St.Val) (σ : Store St),
    σ <+: (alloc bs vs σ).1
  | 0, _, _, _ => List.prefix_refl _
  | _ + 1, bs, vs, σ => by
    simp only [alloc]
    exact (obtain1_prefix (bs 0) (vs 0) σ).trans (alloc_prefix _ _ _)

/-- The frame of a call holds the values of the arguments: a new object was
initialised with its argument's value; an object bound to holds it already. -/
theorem alloc_get : ∀ {k : Nat} (bs : Fin k → Option Nat) (vs : Fin k → St.Val) (σ : Store St),
    (∀ j l, bs j = some l → σ[l]? = some (vs j)) →
    ∀ j, (alloc bs vs σ).1[(alloc bs vs σ).2 j]? = some (vs j)
  | 0, _, _, _, _, j => j.elim0
  | _ + 1, bs, vs, σ, hb, j => by
    refine Fin.cases ?_ (fun j => ?_) j
    · simp only [alloc, Fin.cases_zero]
      exact get_of_prefix (alloc_prefix _ _ _) (obtain1_get (hb 0))
    · simp only [alloc, Fin.cases_succ]
      exact alloc_get _ _ _
        (fun j l hl => get_of_prefix (obtain1_prefix _ _ _) (hb j.succ l hl)) j

/-- Releasing the storage a call obtained gives back the store before it. -/
theorem alloc_release {k : Nat} (bs : Fin k → Option Nat) (vs : Fin k → St.Val) (σ : Store St) :
    (alloc bs vs σ).1.take σ.length = σ :=
  (List.prefix_iff_eq_take.mp (alloc_prefix bs vs σ)).symm

/-- Along a chain of equal steps every store is the first. -/
theorem chain_const {α : Type} {k : Nat} (σs : Fin (k + 1) → α)
    (h : ∀ j : Fin k, σs j.succ = σs j.castSucc) : ∀ j, σs j = σs 0 := by
  intro ⟨j, hj⟩
  induction j with
  | zero => rfl
  | succ j ih => exact (h ⟨j, by omega⟩).trans (ih (by omega))

/-- **T3, no effect.**  A run leaves the store as it found it. -/
theorem run_store {p : Nat} {ρ : Fin p → Nat} {σ σ' : Store St} {t : Tree S p} {v : St.Val}
    (r : Run St M ds ρ σ t v σ') : σ' = σ := by
  induction r with
  | read => rfl
  | form σs _ _ ih => exact chain_const σs ih _
  | call σs _ _ _ _ _ ihb => rw [ihb, alloc_release, chain_const σs (by assumption) _]
  | cond_t _ _ _ ihc iha => rw [iha, ihc]
  | cond_f _ _ _ ihc ihb => rw [ihb, ihc]

/-- **Order.**  Running the arguments left to right is running each from the
store the call started in, a condition in which no order appears. -/
theorem args_any_order {p k : Nat} {ρ : Fin p → Nat} {args : Fin k → Tree S p}
    {vs : Fin k → St.Val} {σ : Store St} :
    (∃ σs : Fin (k + 1) → Store St, σs 0 = σ ∧
      ∀ j, Run St M ds ρ (σs j.castSucc) (args j) (vs j) (σs j.succ)) ↔
    ∀ j, Run St M ds ρ σ (args j) (vs j) σ := by
  constructor
  · intro ⟨σs, h0, hs⟩ j
    have hc := chain_const σs (fun j => run_store (hs j))
    have := hs j
    rw [hc j.castSucc, hc j.succ, h0] at this
    exact this
  · intro h
    exact ⟨fun _ => σ, rfl, h⟩

/-- A parameter bound to an existing object reads the argument's value there. -/
theorem binding_get {p : Nat} {m : Mode} {t : Tree S p} {ρ : Fin p → Nat} {σ σ' : Store St}
    {v : St.Val} {l : Nat} (hl : binding m t ρ = some l) (r : Run St M ds ρ σ t v σ') :
    σ[l]? = some v := by
  cases m <;> cases t <;> simp [binding] at hl
  subst hl
  cases r
  assumption

/-- A call, with each argument run from the store it started in. -/
theorem run_call {p : Nat} {ρ : Fin p → Nat} {σ : Store St} {f k : Nat} {args : Fin k → Tree S p}
    {vs : Fin k → St.Val} {d : Defn S} {v : St.Val}
    (ra : ∀ j, Run St M ds ρ σ (args j) (vs j) σ) (hd : ds[f]? = some d) (h : d.params = k)
    (rb : Run St M ds (fun i => (alloc (bindings M f ρ args) vs σ).2 (Fin.cast h i))
      (alloc (bindings M f ρ args) vs σ).1 d.body v (alloc (bindings M f ρ args) vs σ).1) :
    Run St M ds ρ σ (.call f k args) v σ := by
  have := Run.call (σs := fun _ => σ) ra hd h rb
  rwa [alloc_release] at this

/-- **T1, machine ⇒ values.**  A run from a store whose parameter objects hold
`η` gives the value that `Eval` gives at `η`, in either mode of parameters. -/
theorem to_eval {pk : Pick S} {p : Nat} {ρ : Fin p → Nat} {σ σ' : Store St} {t : Tree S p}
    {v : St.Val} (r : Run St M ds ρ σ t v σ') :
    ∀ {η : Fin p → St.Val}, Holds ρ σ η → Eval St pk ds η t v := by
  induction r with
  | read i hv =>
    intro η hη
    rw [hη i] at hv; cases hv; exact .param i
  | form σs hargs hop ih =>
    intro η hη
    have hc := chain_const σs (fun j => run_store (hargs j))
    exact .form (fun j => ih j (by rw [hc]; exact hη)) hop
  | @call _ ρ f k args vs _ _ _ σs hargs hd h _ iha ihb =>
    intro η hη
    have hc := chain_const σs (fun j => run_store (hargs j))
    have hb : ∀ j l, bindings M f ρ args j = some l → (σs (Fin.last k))[l]? = some (vs j) :=
      fun j l hl => by rw [hc]; have := binding_get hl (hargs j); rwa [hc] at this
    exact .call (fun j => iha j (by rw [hc]; exact hη)) hd h
      (ihb (fun i => alloc_get _ _ _ hb (Fin.cast h i)))
  | cond_t rc ht _ ihc iha =>
    intro η hη
    exact .cond_t (ihc hη) ht (iha (by rw [run_store rc]; exact hη))
  | cond_f rc hf _ ihc ihb =>
    intro η hη
    exact .cond_f (ihc hη) hf (ihb (by rw [run_store rc]; exact hη))

/-- **T2, values ⇒ machine.**  Where `Eval` gives a tree the machine covers a
value, in a program whose bodies it covers, the machine runs the tree to that
value from every store and frame that hold `η`, in either mode of parameters,
and leaves the store as it was. -/
theorem of_eval {pk : Pick S} (hds : PureDefs ds) {p : Nat} {η : Fin p → St.Val} {t : Tree S p}
    {v : St.Val} (e : Eval St pk ds η t v) :
    Pure t → ∀ (ρ : Fin p → Nat) (σ : Store St), Holds ρ σ η → Run St M ds ρ σ t v σ := by
  induction e with
  | param i => intro _ ρ σ hσ; exact .read i (hσ i)
  | form _ hop ih =>
    intro ht ρ σ hσ
    exact .form (fun _ => σ) (fun j => ih j (ht j) ρ σ hσ) hop
  | @call _ η f k args vs d v _ hd h _ iha ihb =>
    intro ht ρ σ hσ
    have ra : ∀ j, Run St M ds ρ σ (args j) (vs j) σ := fun j => iha j (ht j) ρ σ hσ
    exact run_call ra hd h (ihb (hds _ _ hd) _ _
      (fun i => alloc_get _ _ σ (fun j _ hl => binding_get hl (ra j)) (Fin.cast h i)))
  | use => intro ht; exact ht.elim
  | cond_t _ ht _ ihc iha =>
    intro hp ρ σ hσ
    exact .cond_t (ihc hp.1 ρ σ hσ) ht (iha hp.2.1 ρ σ hσ)
  | cond_f _ hf _ ihc ihb =>
    intro hp ρ σ hσ
    exact .cond_f (ihc hp.1 ρ σ hσ) hf (ihb hp.2.2 ρ σ hσ)
  | loop => intro ht; exact ht.elim

/-! ## Listing 1

```cpp
constexpr byte flip(const byte& x) { return ~x; }
static_assert(flip(flip(0_b)) == 0_b);
constexpr byte twice(const byte& x) { return flip(flip(x)); }
static_assert(twice(0_b) == 0_b);
```

A byte is `BitVec 8`.  `twice` is not in the paper; it passes its own
parameter, an lvalue, to `flip`. -/

/-- The forms of Listing 1: a byte literal, `~` at a byte, `==` at two bytes. -/
inductive Form where
  | lit : BitVec 8 → Form
  | compl : Form
  | eq : Form

def sig : Sig where
  Form := Form
  arity
    | .lit _ => 0
    | .compl => 1
    | .eq => 2

/-- The values of Listing 1: bytes and truth values. -/
inductive Val where
  | byte : BitVec 8 → Val
  | truth : Bool → Val
  deriving DecidableEq

/-- The complement of a byte ([expr.unary.op]/10; for `std::byte`,
`static_cast<byte>(~static_cast<unsigned int>(b))`, the complement of the low 8
bits). -/
def compl (x : BitVec 8) : BitVec 8 := ~~~x

/-- The coefficient rule of [expr.unary.op]/10: the coefficient `r_i` of the
result is 1 if `x_i` is 0, and 0 otherwise. -/
theorem compl_coeff (x : BitVec 8) (i : Nat) (hi : i < 8) :
    (compl x).getLsbD i = !x.getLsbD i := by
  simp [compl, hi]

/-- The complement is an involution, from the coefficient rule. -/
theorem compl_compl (x : BitVec 8) : compl (compl x) = x := by
  apply BitVec.eq_of_getLsbD_eq
  intro i hi
  rw [compl_coeff _ _ hi, compl_coeff _ _ hi, Bool.not_not]

/-- The standard's side for Listing 1.  There are no loops here, so a count and
an index are never asked for. -/
abbrev std : Std sig where
  Val := Val
  op
    | .lit b, _ => some (.byte b)
    | .compl, vs => match vs ⟨0, by decide⟩ with
      | .byte x => some (.byte (compl x))
      | .truth _ => none
    | .eq, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .byte x, .byte y => some (.truth (decide (x = y)))
      | _, _ => none
  truth
    | .truth b => some b
    | .byte _ => none
  count _ := none
  index _ := .truth false

/-- Every parameter of Listing 1 is a reference to const. -/
def modes : Modes := fun _ _ => .cref

def flipCall {p : Nat} (t : Tree sig p) : Tree sig p := .call 0 1 (fun _ => t)

/-- `flip`: `return ~x;`. -/
def flip : Defn sig := ⟨1, .form (S := sig) .compl (fun _ => .param 0)⟩

/-- `twice`: `return flip(flip(x));`. -/
def twice : Defn sig := ⟨1, flipCall (flipCall (.param 0))⟩

def prog : List (Defn sig) := [flip, twice]

def zero {p : Nat} : Tree sig p := @Tree.form sig p (Form.lit 0) (fun j => Fin.elim0 j)

def eqT {p : Nat} (a b : Tree sig p) : Tree sig p :=
  .form (S := sig) .eq (fun j => if j.val = 0 then a else b)

/-- `flip(flip(0_b)) == 0_b`: both arguments of `flip` are prvalues. -/
def test : Tree sig 0 := eqT (flipCall (flipCall zero)) zero

/-- `twice(0_b) == 0_b`: inside `twice`, the argument of the inner `flip` is an
lvalue. -/
def test2 : Tree sig 0 := eqT (.call 1 1 (fun _ => zero)) zero

theorem run_zero {p : Nat} (ρ : Fin p → Nat) (σ : Store std) :
    Run std modes prog ρ σ zero (Val.byte 0) σ :=
  Run.form (St := std) (M := modes) (ds := prog) (ρ := ρ) (φ := Form.lit 0)
    (args := fun j => Fin.elim0 j) (vs := fun j => Fin.elim0 j) (fun _ => σ)
    (fun (j : Fin 0) => Fin.elim0 j) rfl

theorem run_eq {p : Nat} {ρ : Fin p → Nat} {σ : Store std} {a b : Tree sig p} {x : BitVec 8}
    (ra : Run std modes prog ρ σ a (Val.byte x) σ) (rb : Run std modes prog ρ σ b (Val.byte x) σ) :
    Run std modes prog ρ σ (eqT a b) (Val.truth true) σ := by
  refine .form (φ := Form.eq) (vs := fun _ => Val.byte x) (v := Val.truth true) (fun _ => σ) (fun j => ?_) (by simp)
  match j with
  | ⟨0, _⟩ => exact ra
  | ⟨1, _⟩ => exact rb

/-- A call of `flip`: its parameter bound to the argument's object, or to a
temporary; the complement read from it. -/
theorem run_flip {p : Nat} {ρ : Fin p → Nat} {σ : Store std} {t : Tree sig p} {x : BitVec 8}
    (r : Run std modes prog ρ σ t (Val.byte x) σ) :
    Run std modes prog ρ σ (flipCall t) (Val.byte (compl x)) σ :=
  run_call (vs := fun _ => Val.byte x) (d := flip) (fun _ => r) rfl rfl
    (.form (vs := fun _ => Val.byte x) (fun _ => _)
      (fun _ => .read ⟨0, by decide⟩ (alloc_get _ _ σ (fun _ _ hl => binding_get hl r) _)) rfl)

/-- A call of `twice`. -/
theorem run_twice {p : Nat} {ρ : Fin p → Nat} {σ : Store std} {t : Tree sig p} {x : BitVec 8}
    (r : Run std modes prog ρ σ t (Val.byte x) σ) :
    Run std modes prog ρ σ (.call 1 1 (fun _ => t)) (Val.byte x) σ := by
  let A := alloc (bindings modes 1 ρ (fun _ => t)) (fun _ : Fin 1 => (Val.byte x : std.Val)) σ
  have hg : A.1[A.2 ⟨0, by decide⟩]? = some (Val.byte x) :=
    alloc_get _ _ σ (fun _ _ hl => binding_get hl r) _
  have rb : Run std modes prog (fun i => A.2 (Fin.cast (rfl : twice.params = 1) i)) A.1
      twice.body (Val.byte x) A.1 := by
    have := run_flip (run_flip (.read (ds := prog) (M := modes)
      (ρ := fun i => A.2 (Fin.cast (rfl : twice.params = 1) i)) ⟨0, by decide⟩ hg))
    rwa [compl_compl] at this
  exact run_call (vs := fun _ => Val.byte x) (d := twice) (fun _ => r) rfl rfl rb

/-- **T4.**  The machine runs the test of Listing 1 to true. -/
theorem flip_test : Run std modes prog Fin.elim0 [] test (Val.truth true) [] := by
  have r := run_flip (run_flip (run_zero Fin.elim0 []))
  rw [compl_compl] at r
  exact run_eq r (run_zero _ _)

/-- **T4**, with a parameter passed on as an lvalue. -/
theorem twice_test : Run std modes prog Fin.elim0 [] test2 (Val.truth true) [] :=
  run_eq (run_twice (run_zero _ _)) (run_zero _ _)

/-- **T4**, at the level of values, from T1. -/
theorem flip_test_eval : Eval std own prog Fin.elim0 test (.truth true) :=
  to_eval flip_test (fun i => i.elim0)

theorem twice_test_eval : Eval std own prog Fin.elim0 test2 (.truth true) :=
  to_eval twice_test (fun i => i.elim0)

end Jlt.Machine
