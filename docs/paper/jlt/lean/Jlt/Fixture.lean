import Jlt.Shape

/-!
# Listing 4, and the cheap rows of the listing fixture

The fixture `tools/jlt-lint/fixtures/involution.cpp`, from which the paper's
listings are printed, on the machine of `Jlt.Local`, in one program.

```cpp
constexpr byte times(std::bit_not<byte>, byte x, size_t n) {
  if ((n & 1) == 1) return ~x;
  else return x;
}
static_assert(times(std::bit_not<byte>{}, 0_b, 2uz) == 0_b);
static_assert(times(std::bit_not<byte>{}, 0_b, 1'000'000uz) == 0_b);
```

The signature extends that of `Jlt.Record` by the operators the fixture uses at
`size_t`, `byte` and `bool`, each total by the modulo rule ([basic.fundamental]/2)
or by its own clause; the values are those of `Jlt.Record` (`Record.Val`).
`Record.sig` cannot be extended in place, so the template `times` as printed is
set again here, as the same statement over the larger signature
(`Record.timesBody` with the same forms), and its run (`times_use`) is
`Record.times_use` read again.  A literal is modelled at the type it converts
to, as in `Record` (`1` in `n & 1` and in `x + 1` is a `size_t` 1).

* `evT`, `evS`, `callF`, `callF_ok`: a small interpreter for trees whose calls
  are of definitions `return e;` or `if (c) return a; else return b;`, sound
  for the machine.  A test is proved by computing it.
* B, `over_run`, `use_run`, `coherent`: the overload of Listing 4 and the
  template at `bit_not<byte>` give the same value at every byte and count, the
  value of the parity test, and leave the store (Rule 2, coherence).
  `record_use`: the template of `Jlt.Record`, on its own machine, gives that
  value too.  `listing4_test`, `listing4_big`: both `static_assert`s, through
  the overload, which runs no loop.
* C, the rows of the fixture at `Succ`, `Pred`, `odd`, `include`, `nonzero`,
  `~`, unary `-` and `sum_below`, as tests and, where cheap, at every value
  (`pred_succ`, `succ_pred`, `odd_succ`, `succ_compl`, `sum_run`).  The counted
  loop of `sum_below` reads its counter in its step (`loop_sum`).
-/

set_option autoImplicit false

namespace Jlt.Fixture

open Jlt.Templates Jlt.Local
open Jlt.Machine (Modes Store Holds alloc alloc_get bindings binding)
open Jlt.Record (Val optFn optFn_some)

/-! ## A small interpreter, sound for the machine -/

section Interp

variable {S : Sig} {St : Std S} {M : Modes} {ds : List (Fn S)}

/-- The value of a tree, with the value of each call given by `cl`. -/
def evT (St : Std S) (cl : Nat → (k : Nat) → (Fin k → St.Val) → Option St.Val) :
    {p : Nat} → (Fin p → St.Val) → Tree S p → Option St.Val
  | _, η, .param i => some (η i)
  | _, η, .form φ args => (optFn fun j => evT St cl η (args j)).bind (St.op φ)
  | _, η, .call f k args => (optFn fun j => evT St cl η (args j)).bind (cl f k)
  | _, η, .cond c a b => (evT St cl η c).bind fun v =>
      match St.truth v with
      | some true => evT St cl η a
      | some false => evT St cl η b
      | none => none
  | _, _, _ => none

/-- The value of a body `return e;`, or `if (c) return a; else return b;`, read
as `return c ? a : b;` (`Shape.ite_ret`). -/
def evS (St : Std S) (cl : Nat → (k : Nat) → (Fin k → St.Val) → Option St.Val) :
    {n : Nat} → (Fin n → St.Val) → Stmt S n → Option St.Val
  | _, η, .ret t => evT St cl η t
  | _, η, .ite c (.ret a) (.ret b) => evT St cl η (.cond c a b)
  | _, _, _ => none

/-- `cl` gives a call only a value the machine gives it. -/
def CallOK (St : Std S) (M : Modes) (ds : List (Fn S))
    (cl : Nat → (k : Nat) → (Fin k → St.Val) → Option St.Val) : Prop :=
  ∀ (f k : Nat) (vs : Fin k → St.Val) (v : St.Val), cl f k vs = some v →
    ∀ {n : Nat} (F : Frame n) (σ : Store St) (args : Fin k → Tree S n),
      (∀ j, X St M ds F σ (.ex (args j)) (.val (vs j)) σ) → X St M ds F σ (.ex (.call f k args)) (.val v) σ

theorem evT_sound {cl : Nat → (k : Nat) → (Fin k → St.Val) → Option St.Val} (hcl : CallOK St M ds cl) :
    ∀ {p : Nat} (t : Tree S p) (η : Fin p → St.Val) {v : St.Val}, evT St cl η t = some v →
      ∀ (F : Frame p) (σ : Store St), Holds F.loc σ η → X St M ds F σ (.ex t) (.val v) σ := by
  intro p t
  induction t with
  | param i => intro η v h F σ hσ; simp only [evT, Option.some.injEq] at h; subst h; exact .read i (hσ i)
  | form φ args ih =>
    intro η v h F σ hσ
    simp only [evT, Option.bind_eq_some_iff] at h
    obtain ⟨vs, hvs, hop⟩ := h
    exact .form (fun _ => σ) rfl (fun j => ih j η (optFn_some _ vs hvs j) F σ hσ) hop
  | call f k args ih =>
    intro η v h F σ hσ
    simp only [evT, Option.bind_eq_some_iff] at h
    obtain ⟨vs, hvs, hc⟩ := h
    exact hcl f k vs v hc F σ args (fun j => ih j η (optFn_some _ vs hvs j) F σ hσ)
  | cond c a b ihc iha ihb =>
    intro η v h F σ hσ
    simp only [evT, Option.bind_eq_some_iff] at h
    obtain ⟨w, hw, hb⟩ := h
    split at hb
    · exact .cond_t (ihc η hw F σ hσ) ‹_› (iha η hb F σ hσ)
    · exact .cond_f (ihc η hw F σ hσ) ‹_› (ihb η hb F σ hσ)
    · cases hb
  | field => intro _ _ h; cases h
  | use => intro _ _ h; cases h
  | loop => intro _ _ h; cases h

theorem evS_sound {cl : Nat → (k : Nat) → (Fin k → St.Val) → Option St.Val} (hcl : CallOK St M ds cl)
    {n : Nat} (s : Stmt S n) (η : Fin n → St.Val) {v : St.Val} (h : evS St cl η s = some v)
    (G : Frame n) (τ : Store St) (hτ : Holds G.loc τ η) : X St M ds G τ (.st s) (.ret v) τ := by
  unfold evS at h
  split at h
  · exact .ret (evT_sound hcl _ η h G τ hτ)
  · exact Shape.ite_ret.mpr (.ret (evT_sound hcl _ η h G τ hτ))
  · cases h

/-- A call of a definition whose body `evS` reads: the parameters' objects are
obtained ([expr.call]/6), the body returns `v`, and the store is left. -/
theorem call_evS {cl : Nat → (k : Nat) → (Fin k → St.Val) → Option St.Val} (hcl : CallOK St M ds cl)
    {f k : Nat} {D : Fn S} (hD : ds[f]? = some D) (h : D.params = k) {vs : Fin k → St.Val} {v : St.Val}
    (hv : evS St cl (fun i => vs (Fin.cast h i)) D.body = some v) {n : Nat} (F : Frame n) (σ : Store St)
    (args : Fin k → Tree S n) (ra : ∀ j, X St M ds F σ (.ex (args j)) (.val (vs j)) σ) :
    X St M ds F σ (.ex (.call f k args)) (.val v) σ := by
  have rb := evS_sound hcl D.body _ hv _ _ (Generic.callee_holds f ra h)
  have r := X.call (fun _ => σ) rfl ra hD h rb
  rwa [call_store r] at r

/-- The interpreter's calls, with `fuel` calls deep at most. -/
def callF (St : Std S) (ds : List (Fn S)) : Nat → Nat → (k : Nat) → (Fin k → St.Val) → Option St.Val
  | 0, _, _, _ => none
  | fuel + 1, f, k, vs => match ds[f]? with
    | some D => if h : D.params = k then evS St (callF St ds fuel) (fun i => vs (Fin.cast h i)) D.body else none
    | none => none

theorem callF_ok : ∀ fuel, CallOK St M ds (callF St ds fuel) := by
  intro fuel
  induction fuel with
  | zero => intro _ _ _ _ h; cases h
  | succ fuel ih =>
    intro f k vs v h n F σ args ra
    simp only [callF] at h
    split at h
    · split at h
      · exact call_evS ih ‹_› ‹_› h F σ args ra
      · cases h
    · cases h

/-- The frame of a test at namespace scope: no parameters. -/
def F0 : Frame 0 := ⟨0, fun j => j.elim0, fun j => j.elim0⟩

/-- **A test, by computation**: where the interpreter gives a tree of no
parameters the value `v`, the machine runs it to `v` from the empty store to
the empty store. -/
theorem top {t : Tree S 0} {v : St.Val} (fuel : Nat) (h : evT St (callF St ds fuel) Fin.elim0 t = some v) :
    X St M ds F0 [] (.ex t) (.val v) [] :=
  evT_sound (callF_ok fuel) t _ h F0 [] (fun i => i.elim0)

theorem form2 {n : Nat} {F : Frame n} {σ : Store St} {φ : S.Form} {a b : Tree S n} {va vb w : St.Val}
    (ra : X St M ds F σ (.ex a) (.val va) σ) (rb : X St M ds F σ (.ex b) (.val vb) σ)
    (hop : St.op φ (two va vb) = some w) : X St M ds F σ (.ex (.form φ (two a b))) (.val w) σ :=
  .form (vs := two va vb) (fun _ => σ) rfl (fun j => by unfold two; split; exact ra; exact rb) hop

end Interp

/-! ## The signature and the standard's side -/

/-- Forms: at `byte`, a literal, `~`, `==`, `!=`, `&`; at `size_t`, a literal,
`<`, `++`, `+`, `-`, `&`, `==`, `!=`, `~` and unary `-`; at `bool`, a literal,
`!`, `==`, `!=`; and `F{}`, an object of an empty class.  `Record.sig`'s forms at
`unsigned` and the read of a field are not needed here. -/
inductive Form where
  | blit : BitVec 8 → Form
  | compl | beq | bne | band
  | slit : Nat → Form
  | lt | inc | add | sub | sand | seq | sne | scompl | sneg
  | tlit : Bool → Form
  | tnot | teq | tne
  | agg : Nat → Form

def sig : Sig where
  Form := Form
  arity
    | .blit _ | .slit _ | .tlit _ => 0
    | .compl | .inc | .scompl | .sneg | .tnot => 1
    | .agg k => k
    | _ => 2

/-- The standard's side.  `size_t` is `BitVec 64` and `byte` is `BitVec 8`:
"arithmetic for the unsigned type is performed modulo 2^N"
([basic.fundamental]/2), so `+`, `-` and `++` wrap; "the negative of an unsigned
quantity is computed by subtracting its value from 2^n" ([expr.unary.op]/8);
`~` and `&` act on each bit ([expr.unary.op]/10, [expr.bit.and]/1); `==`, `!=`
and `<` yield whether the relation holds ([expr.eq]/6, [expr.rel]/6); `!` is
the negation ([expr.unary.op]/9).  `std::byte`'s operators are those of
[support.types.byteops].  Every form here is total at the types of its
operands. -/
abbrev St : Std sig where
  Val := Val
  op
    | .blit b, _ => some (.byte b)
    | .compl, vs => match vs ⟨0, by decide⟩ with
      | .byte x => some (.byte (Machine.compl x))
      | _ => none
    | .beq, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .byte x, .byte y => some (.truth (decide (x = y)))
      | _, _ => none
    | .bne, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .byte x, .byte y => some (.truth (!decide (x = y)))
      | _, _ => none
    | .band, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .byte x, .byte y => some (.byte (x &&& y))
      | _, _ => none
    | .slit k, _ => some (.size (BitVec.ofNat 64 k))
    | .lt, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.truth (decide (a.toNat < b.toNat)))
      | _, _ => none
    | .inc, vs => match vs ⟨0, by decide⟩ with
      | .size a => some (.size (a + 1))
      | _ => none
    | .add, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.size (a + b))
      | _, _ => none
    | .sub, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.size (a - b))
      | _, _ => none
    | .sand, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.size (a &&& b))
      | _, _ => none
    | .seq, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.truth (decide (a = b)))
      | _, _ => none
    | .sne, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.truth (!decide (a = b)))
      | _, _ => none
    | .scompl, vs => match vs ⟨0, by decide⟩ with
      | .size a => some (.size (~~~a))
      | _ => none
    | .sneg, vs => match vs ⟨0, by decide⟩ with
      | .size a => some (.size (-a))
      | _ => none
    | .tlit b, _ => some (.truth b)
    | .tnot, vs => match vs ⟨0, by decide⟩ with
      | .truth a => some (.truth (!a))
      | _ => none
    | .teq, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .truth a, .truth b => some (.truth (a == b))
      | _, _ => none
    | .tne, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .truth a, .truth b => some (.truth (a != b))
      | _, _ => none
    | .agg _, vs => some (.tuple (List.ofFn vs))
  truth
    | .truth b => some b
    | _ => none
  count
    | .size a => some a.toNat
    | _ => none
  index i := .size (BitVec.ofNat 64 i)

/-! ## Trees and the program -/

def lit {n : Nat} (k : Nat) : Tree sig n := .form (S := sig) (.slit k) (fun j => Fin.elim0 j)
def blit {n : Nat} (b : BitVec 8) : Tree sig n := .form (S := sig) (.blit b) (fun j => Fin.elim0 j)
def tlit {n : Nat} (b : Bool) : Tree sig n := .form (S := sig) (.tlit b) (fun j => Fin.elim0 j)
/-- `F{}`, an object of an empty class: the empty tuple. -/
def unit {n : Nat} : Tree sig n := .form (S := sig) (.agg 0) (fun j => Fin.elim0 j)
def op1 {n : Nat} (φ : Form) (a : Tree sig n) : Tree sig n := .form (S := sig) φ (fun _ => a)
def op2 {n : Nat} (φ : Form) (a b : Tree sig n) : Tree sig n := .form (S := sig) φ (two a b)
/-- `a && b` is `a ? b : false` ([expr.log.and]/1: the second operand is not
evaluated if the first is false). -/
def andT {n : Nat} (a b : Tree sig n) : Tree sig n := .cond a b (tlit false)
/-- `obj(x)` is `obj.operator()(x)` ([over.call]/1). -/
def objCall {n : Nat} (g : Nat) (obj x : Tree sig n) : Tree sig n := .call g 2 (two obj x)
def call1 {n : Nat} (f : Nat) (a : Tree sig n) : Tree sig n := .call f 1 (fun _ => a)

/-- `bit_not<byte>::operator()(const byte& x) const`: `return ~x;`. -/
def bitNotF : Fn sig := ⟨2, .ret (op1 .compl (.param 1))⟩
/-- `Succ::operator()(size_t x) const`: `return x + 1;`. -/
def succF : Fn sig := ⟨2, .ret (op2 .add (.param 1) (lit 1))⟩
/-- `Pred::operator()(size_t x) const`: `return x - 1;`. -/
def predF : Fn sig := ⟨2, .ret (op2 .sub (.param 1) (lit 1))⟩

/-- The template `times` as printed, as `Record.timesBody`: `f` (0), `x` (1),
`n` (2), in the loop `i` (3); `f(x)` is field 0 of the record. -/
def timesBody : Stmt sig 3 :=
  .seq (forD (lit 0) (op2 .lt (.param 3) (.param 2)) (.assign 3 (op1 .inc (.param 3)))
      (.assign 1 (.field 0 2 (two (.param 0) (.param 1)))))
    (.ret (.param 1))

/-- **Listing 4**, as printed: `if ((n & 1) == 1) return ~x; else return x;`.
Parameter 0 is the unnamed `bit_not<byte>`. -/
def overF : Fn sig :=
  ⟨3, .ite (op2 .seq (op2 .sand (.param 2) (lit 1)) (lit 1)) (.ret (op1 .compl (.param 1))) (.ret (.param 1))⟩

/-- `odd`: `return (n & 1) == 1;`. -/
def oddF : Fn sig := ⟨1, .ret (op2 .seq (op2 .sand (.param 0) (lit 1)) (lit 1))⟩
/-- `include`: `return b ? 1uz : 0uz;`. -/
def includeF : Fn sig := ⟨1, .ret (.cond (.param 0) (lit 1) (lit 0))⟩
/-- `nonzero`: `return x != 0;`. -/
def nonzeroF : Fn sig := ⟨1, .ret (op2 .sne (.param 0) (lit 0))⟩
/-- `sum_below`: `n` (0), the local `x` (1), the counter `i` (2).
`size_t x = 0; for (size_t i = 0; i < n; ++i) x = x + i; return x;` -/
def sumF : Fn sig :=
  ⟨1, .decl (lit 0) (.seq (forD (lit 0) (op2 .lt (.param 2) (.param 0)) (.assign 2 (op1 .inc (.param 2)))
    (.assign 1 (op2 .add (.param 1) (.param 2)))) (.ret (.param 1)))⟩

/-- The program, in the fixture's order where it matters: the three call
operators, the template, the overload, then the functions. -/
def dsF : List (Fn sig) := [bitNotF, succF, predF, ⟨3, timesBody⟩, overF, oddF, includeF, nonzeroF, sumF]

/-- The implied object of a call operator is a reference to const
([over.match.funcs.general]/4), and `bit_not<byte>` takes `const byte&`
([bitwise.operations.not]); every other parameter is by value. -/
def modes : Modes := fun f j => if f = 0 then .cref else if (f = 1 ∨ f = 2) ∧ j = 0 then .cref else .val

abbrev cl (fuel : Nat) := callF St dsF fuel

/-! ## The template `times`, as in `Jlt.Record`

`Record.times_use`, read again over this signature: the proofs are those of
`Jlt.Record`, with the same trees. -/

def rec (g : Nat) : Nat → (m : Nat) → Tree sig m :=
  fun r m => if h : r = 0 ∧ m = 2 then .call g 2 (fun j => .param ⟨j.val, by omega⟩) else blit 0

def stepT (g : Nat) : Tree sig 4 := objCall g (.param 0) (.param 1)
def condT : Tree sig 4 := op2 .lt (.param 3) (.param 2)
def incT : Tree sig 4 := op1 .inc (.param 3)
def loopI (g : Nat) : Stmt sig 4 := .loop condT (.seq (.assign 1 (stepT g)) (.assign 3 incT))
def bodyI (g : Nat) : Stmt sig 3 :=
  .seq (forD (lit 0) condT (.assign 3 incT) (.assign 1 (stepT g))) (.ret (.param 1))

theorem inst_body (g : Nat) : timesBody.inst (rec g) = bodyI g := by
  simp only [timesBody, bodyI, forD, Stmt.inst, Tree.inst, rec, stepT, objCall, condT, incT, lit, op1, op2,
    and_self, dite_true, Tree.subst]
  congr <;> funext j
  · exact j.elim0
  all_goals (unfold two; split <;> rfl)

section Times

variable {α : Type} (enc : α → Val) (f : α → α) (fv : Val) (g : Nat)

/-- What `times` asks of the function object `fv` and its call operator `g`. -/
def StepRuns : Prop :=
  ∀ (G : Frame 4) (τ : Store St) (η : Fin 4 → Val) (a : α), Holds G.loc τ η → η 0 = fv → η 1 = enc a →
    X St modes dsF G τ (.ex (stepT g)) (.val (enc (f a))) τ

def Inv (b : Nat) (τ : Store St) (c a : Val) (i : Nat) : Prop :=
  τ[b]? = some fv ∧ τ[b + 1]? = some a ∧ τ[b + 2]? = some c ∧ τ[b + 3]? = some (St.index i)

variable {enc f fv g}

theorem cond_run {G : Frame 4} {b : Nat} (hG : ∀ j : Fin 4, G.loc j = b + j.val) {τ : Store St}
    {a : Val} {N : BitVec 64} {i : Nat} (h : Inv fv b τ (Val.size N) a i) (hi : i ≤ N.toNat) :
    X St modes dsF G τ (.ex condT) (.val (.truth (decide (i < N.toNat)))) τ := by
  have r : X St modes dsF G τ (.ex condT) (.val (.truth (decide ((BitVec.ofNat 64 i).toNat < N.toNat)))) τ :=
    form2 (.read 3 (by rw [hG]; exact h.2.2.2)) (.read 2 (by rw [hG]; exact h.2.2.1)) rfl
  rwa [Record.toNat_index hi] at r

theorem loop_runs (Hs : StepRuns enc f fv g) (G : Frame 4) (b : Nat)
    (hG : ∀ j : Fin 4, G.loc j = b + j.val) (hw1 : G.wr 1 = true) (hw3 : G.wr 3 = true) (hb : G.base ≤ b)
    (N : BitVec 64) (a0 : α) :
    ∀ r i (τ : Store St), i + r = N.toNat → Inv fv b τ (Val.size N) (enc (Gcd.times f a0 i)) i →
      ∃ τ', X St modes dsF G τ (.st (loopI g)) .fell τ' ∧ τ'[b + 1]? = some (enc (Gcd.times f a0 N.toNat)) := by
  have g1 : G.loc 1 = b + 1 := hG 1
  have g3 : G.loc 3 = b + 3 := hG 3
  intro r
  induction r with
  | zero =>
    intro i τ hi h
    refine ⟨τ, .loop_f (cond_run hG h (by omega)) (by simp; omega), ?_⟩
    rw [← (show i = N.toNat by omega)]; exact h.2.1
  | succ r ih =>
    intro i τ hi h
    have hl1 : b + 1 < τ.length := (List.getElem?_eq_some_iff.mp h.2.1).1
    have hl3 : b + 3 < τ.length := (List.getElem?_eq_some_iff.mp h.2.2.2).1
    have re := Hs G τ (Jlt.Record.quad fv (enc (Gcd.times f a0 i)) (Val.size N) (St.index i)) (Gcd.times f a0 i)
      (fun ⟨j, hj⟩ => by
        rw [hG]
        rcases (by omega : j = 0 ∨ j = 1 ∨ j = 2 ∨ j = 3) with rfl | rfl | rfl | rfl
        · exact h.1
        · exact h.2.1
        · exact h.2.2.1
        · exact h.2.2.2) rfl rfl
    let τ₁ := τ.set (G.loc 1) (enc (f (Gcd.times f a0 i)))
    have h₁ : τ₁[G.loc 3]? = some (St.index i) := by
      simp only [τ₁, g1, g3]; rw [List.getElem?_set_ne (by omega)]; exact h.2.2.2
    have ri : X St modes dsF G τ₁ (.ex incT) (.val (St.index (i + 1))) τ₁ :=
      .form (vs := fun _ => St.index i) (fun _ => τ₁) rfl (fun _ => .read 3 h₁)
        (by show some (Val.size (BitVec.ofNat 64 i + 1)) = some (Val.size (BitVec.ofNat 64 (i + 1)))
            rw [Record.inc_index])
    have h' : Inv fv b (τ₁.set (G.loc 3) (St.index (i + 1))) (Val.size N) (enc (Gcd.times f a0 (i + 1))) (i + 1) := by
      simp only [τ₁, g1, g3, Inv]
      refine ⟨?_, ?_, ?_, ?_⟩
      · rw [List.getElem?_set_ne (by omega), List.getElem?_set_ne (by omega)]; exact h.1
      · rw [List.getElem?_set_ne (by omega), List.getElem?_set_self hl1, Gcd.times_succ']
      · rw [List.getElem?_set_ne (by omega), List.getElem?_set_ne (by omega)]; exact h.2.2.1
      · rw [List.getElem?_set_self (by rw [List.length_set]; exact hl3)]
    obtain ⟨τ', rl, hv⟩ := ih (i + 1) _ (by omega) h'
    exact ⟨τ', .loop_t (cond_run hG h (by omega)) (by simp; omega)
      (.seq_fell (.assign re hw1 (by rw [g1]; omega)) (.assign ri hw3 (by rw [g3]; omega))) rl, hv⟩

theorem body_runs (Hs : StepRuns enc f fv g) (F : Frame 3) (b : Nat) (σ : Store St)
    (hF : ∀ j : Fin 3, F.loc j = b + j.val) (hlen : σ.length = b + 3) (hw : ∀ j, F.wr j = true)
    (hb : F.base ≤ b) (N : BitVec 64) (a0 : α) (h0 : σ[b]? = some fv) (h1 : σ[b + 1]? = some (enc a0))
    (h2 : σ[b + 2]? = some (Val.size N)) :
    ∃ σ', X St modes dsF F σ (.st (bodyI g)) (.ret (enc (Gcd.times f a0 N.toNat))) σ' := by
  have rz : X St modes dsF F σ (.ex (lit 0)) (.val (St.index 0)) σ :=
    .form (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl (fun j => Fin.elim0 j) rfl
  have hG : ∀ j : Fin 4, (F.push σ.length).loc j = b + j.val := by
    intro ⟨j, hj⟩; simp only [Frame.push]; split
    · rename_i h; exact hF ⟨j, h⟩
    · show σ.length = b + j; omega
  have hI : Inv fv b (σ ++ [St.index 0]) (Val.size N) (enc (Gcd.times f a0 0)) 0 := by
    refine ⟨?_, ?_, ?_, ?_⟩
    · rw [List.getElem?_append_left (by omega)]; exact h0
    · rw [List.getElem?_append_left (by omega)]; exact h1
    · rw [List.getElem?_append_left (by omega)]; exact h2
    · rw [show b + 3 = σ.length from hlen.symm]; exact List.getElem?_concat_length
  obtain ⟨τ', rl, hv⟩ := loop_runs Hs (F.push σ.length) b hG
    (by simp only [Frame.push]; split
        · exact hw _
        · rename_i h; exact absurd (by decide) h)
    (by simp only [Frame.push]; split
        · rename_i h; exact absurd h (by decide)
        · rfl) hb N a0 N.toNat 0 _ (by omega) hI
  have hk := (keeps rl).1
  simp only [List.length_append, List.length_cons, List.length_nil] at hk
  have hx : (τ'.take σ.length)[F.loc 1]? = some (enc (Gcd.times f a0 N.toNat)) := by
    have f1 : F.loc 1 = b + 1 := hF 1
    rw [f1, List.getElem?_take]; simp only [show b + 1 < σ.length by omega, ite_true]; exact hv
  exact ⟨_, .seq_fell (.decl rz rl) (.ret (.read 1 hx))⟩

theorem alloc_none_length : ∀ {k : Nat} (vs : Fin k → Val) (σ : Store St),
    (alloc (fun _ => none) vs σ).1.length = σ.length + k
  | 0, _, _ => rfl
  | _ + 1, vs, σ => by
    simp only [alloc, Machine.obtain1]; rw [alloc_none_length]; simp; omega

/-- **`times` as printed, on the machine**, as `Record.times_use`: a use at the
record whose `f(a)` calls `g` has the value `f` applied `N` times to `a0`, and
leaves the store as it found it. -/
theorem times_use (Hs : StepRuns enc f fv g) {n : Nat} (F : Frame n) (σ : Store St)
    (args : Fin 3 → Tree sig n) (a0 : α) (N : BitVec 64)
    (ha : ∀ j, X St modes dsF F σ (.ex (args j)) (.val (three fv (enc a0) (Val.size N) j)) σ) :
    X St modes dsF F σ (.ex (.use 3 3 (rec g) args)) (.val (enc (Gcd.times f a0 N.toNat))) σ := by
  have hM : ∀ j, modes 3 j = .val := fun j => by simp [modes]
  have hbs : bindings modes 3 F.loc args = fun _ => none := by
    funext j; simp [bindings, binding, hM]
  have hget := alloc_get (bindings modes 3 F.loc args) (three fv (enc a0) (Val.size N)) σ
    (fun j l hl => by rw [hbs] at hl; cases hl)
  have hloc : ∀ j, (alloc (bindings modes 3 F.loc args) (three fv (enc a0) (Val.size N)) σ).2 j = σ.length + j.val := by
    rw [hbs]; exact alloc_none _ _
  have hlen : (alloc (bindings modes 3 F.loc args) (three fv (enc a0) (Val.size N)) σ).1.length = σ.length + 3 := by
    rw [hbs]; exact alloc_none_length _ _
  obtain ⟨σ', rb⟩ := body_runs Hs (callee modes 3 F args (three fv (enc a0) (Val.size N)) σ
      (rfl : (⟨3, timesBody⟩ : Fn sig).params = 3))
    σ.length _ (fun j => hloc _) hlen (fun j => by simp [hM, byVal]) (Nat.le_refl _) N a0
    (by simpa [hloc, three] using hget 0) (by simpa [hloc, three] using hget 1)
    (by simpa [hloc, three] using hget 2)
  rw [← inst_body] at rb
  have r := X.use (f := 3) (fs := rec g) (D := ⟨3, timesBody⟩) (fun _ => σ) rfl ha rfl rfl rb
  rwa [call_store r] at r

end Times

/-- A call operator `g` that the interpreter reads gives a step of `times`. -/
theorem step_of {α : Type} {enc : α → Val} {f : α → α} {fv : Val} {g : Nat}
    (hg : ∀ a, cl 1 g 2 (two fv (enc a)) = some (enc (f a))) : StepRuns enc f fv g := by
  intro G τ η a hη h0 h1
  refine callF_ok 1 g 2 _ _ (hg a) G τ _ (fun j => ?_)
  unfold two; split
  · rw [← h0]; exact .read 0 (hη 0)
  · rw [← h1]; exact .read 1 (hη 1)

/-! ## B. Listing 4: the overload and the template agree -/

/-- The parity test of Listing 4: `(n & 1) == 1` holds exactly at odd `n`. -/
theorem and_one (N : BitVec 64) : (N &&& BitVec.ofNat 64 1 = BitVec.ofNat 64 1) ↔ N.toNat % 2 = 1 := by
  have e : (BitVec.ofNat 64 1).toNat = 1 := rfl
  constructor
  · intro h
    have := congrArg BitVec.toNat h
    rwa [BitVec.toNat_and, e, Nat.and_one_is_mod] at this
  · intro h
    apply BitVec.eq_of_toNat_eq
    rw [BitVec.toNat_and, e, Nat.and_one_is_mod, h]

/-- `f` applied `n` times to `x`, at `~`, is `Count.flips`. -/
theorem times_compl (x : BitVec 8) : ∀ n, Gcd.times Machine.compl x n = Count.flips x n
  | 0 => rfl
  | n + 1 => by rw [Gcd.times_succ', times_compl x n]; rfl

/-- The value both give: `x` at an even count, `~x` at an odd one. -/
def parity (x : BitVec 8) (N : BitVec 64) : BitVec 8 := if N.toNat % 2 = 0 then x else Machine.compl x

/-- **The overload on the machine**: `times(bit_not<byte>{}, x, n)` with the
overload of Listing 4 has the value of the parity test, and leaves the store.
The `if … else` runs as the conditional (`Shape.ite_ret`). -/
theorem over_run (x : BitVec 8) (N : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St)
    (args : Fin 3 → Tree sig n)
    (ra : ∀ j, X St modes dsF F σ (.ex (args j)) (.val (three (.tuple []) (.byte x) (.size N) j)) σ) :
    X St modes dsF F σ (.ex (.call 4 3 args)) (.val (.byte (parity x N))) σ := by
  refine call_evS (callF_ok 0) (D := overF) rfl rfl ?_ F σ args ra
  show evS St (cl 0) (three (Val.tuple []) (Val.byte x) (Val.size N)) overF.body = _
  by_cases h : N.toNat % 2 = 0
  · have hb : decide (N &&& BitVec.ofNat 64 1 = BitVec.ofNat 64 1) = false := by
      simp only [decide_eq_false_iff_not, and_one]; omega
    simp [evS, evT, overF, op1, op2, lit, optFn, two, three, parity, h, hb, sig]
  · have hb : decide (N &&& BitVec.ofNat 64 1 = BitVec.ofNat 64 1) = true := by
      simp only [decide_eq_true_eq, and_one]; omega
    simp [evS, evT, overF, op1, op2, lit, optFn, two, three, parity, h, hb, sig]

/-- **The template on the machine**: the use of `times` at `bit_not<byte>`, the
counted loop, has the same value. -/
theorem use_run (x : BitVec 8) (N : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St)
    (args : Fin 3 → Tree sig n)
    (ra : ∀ j, X St modes dsF F σ (.ex (args j)) (.val (three (.tuple []) (.byte x) (.size N) j)) σ) :
    X St modes dsF F σ (.ex (.use 3 3 (rec 0) args)) (.val (.byte (parity x N))) σ := by
  have r := times_use (step_of (enc := Val.byte) (f := Machine.compl) (fv := .tuple []) (g := 0)
    (fun _ => rfl)) F σ args x N ra
  rwa [times_compl, Count.flips_parity] at r

/-- The template of `Jlt.Record`, on that file's machine and signature, gives
the same value: the link between the two copies of `times` is this value,
`Gcd.times` of `~`, read through `Count.flips_parity`. -/
theorem record_use (x : BitVec 8) (N : BitVec 64) {n : Nat} (F : Frame n) (σ : Store Record.St)
    (args : Fin 3 → Tree Record.sig n)
    (ra : ∀ j, X Record.St Record.modes Record.ds F σ (.ex (args j))
      (.val (three (.tuple []) (.byte x) (.size N) j)) σ) :
    X Record.St Record.modes Record.ds F σ (.ex (.use 2 3 (Record.rec 1) args)) (.val (.byte (parity x N))) σ := by
  have r := Record.times_use Record.bitNot_step (t := 2) rfl Record.modes_times F σ args x N ra
  rwa [times_compl, Count.flips_parity] at r

/-- **Rule 2, coherence, for Listing 4.**  At every byte `x` and every count
`n`, the overload `times(bit_not<byte>, byte, size_t)` and the template `times`
at `bit_not<byte>` have the same runs: the same value and the same store after,
which is the store before. -/
theorem coherent (x : BitVec 8) (N : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St)
    (args : Fin 3 → Tree sig n)
    (ra : ∀ j, X St modes dsF F σ (.ex (args j)) (.val (three (.tuple []) (.byte x) (.size N) j)) σ)
    (v : Val) (σ' : Store St) :
    X St modes dsF F σ (.ex (.call 4 3 args)) (.val v) σ' ↔
      X St modes dsF F σ (.ex (.use 3 3 (rec 0) args)) (.val v) σ' := by
  constructor
  · intro r
    obtain ⟨h1, h2⟩ := det r (over_run x N F σ args ra)
    cases h1; rw [h2]; exact use_run x N F σ args ra
  · intro r
    obtain ⟨h1, h2⟩ := det r (use_run x N F σ args ra)
    cases h1; rw [h2]; exact over_run x N F σ args ra

/-- `times(bit_not<byte>{}, 0_b, 2uz) == 0_b`, with the overload. -/
def listing4 (k : Nat) : Tree sig 0 := op2 .beq (.call 4 3 (three unit (blit 0) (lit k))) (blit 0)

/-- **Listing 3's assertion**, which with the overload reaches the branch: true
on the machine, by computation. -/
theorem listing4_test : X St modes dsF F0 [] (.ex (listing4 2)) (.val (.truth true)) [] := top 1 rfl

/-- **Listing 4's assertion**: true on the machine, through the overload,
which tests the parity of `1'000'000` and runs no loop. -/
theorem listing4_big : X St modes dsF F0 [] (.ex (listing4 1000000)) (.val (.truth true)) [] := top 1 rfl

/-- Not printed: `times<bit_not<byte>, byte>({}, 6_b, 3uz) == times(bit_not<byte>{}, 6_b, 3uz)`,
the loop beside the branch. -/
theorem listing4_side :
    X St modes dsF F0 [] (.ex (op2 .beq (.use 3 3 (rec 0) (three unit (blit 6) (lit 3)))
      (.call 4 3 (three unit (blit 6) (lit 3))))) (.val (.truth true)) [] := by
  have ra : ∀ j, X St modes dsF F0 [] (.ex (three unit (blit 6) (lit 3) j))
      (.val (three (.tuple []) (.byte 6) (.size (BitVec.ofNat 64 3)) j)) [] := fun j =>
    match j with
    | ⟨0, _⟩ => top 0 rfl
    | ⟨1, _⟩ => top 0 rfl
    | ⟨2, _⟩ => top 0 rfl
  exact form2 (use_run 6 _ F0 [] _ ra) (over_run 6 _ F0 [] _ ra) (by simp [St, two])

/-! ## C. The cheap rows of the fixture

Each `static_assert` below is a tree of no parameters that the machine runs to
`true` from the empty store to the empty store.  Where the fixture writes
`Not{}(e)`, `std::logical_not<bool>`, the row is proved with `!e`, the operator
that `logical_not<bool>::operator()` returns ([logical.operations.not]); the
rows with `logical_not` as a function object, `static_cast`, `fold_left`,
`IsInvolution` or a class template are not here. -/

/-- `F{}` in any frame. -/
theorem unit_run {n : Nat} (F : Frame n) (σ : Store St) :
    X St modes dsF F σ (.ex (unit : Tree sig n)) (.val (.tuple [])) σ :=
  .form (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl (fun j => Fin.elim0 j) rfl

/-- `obj(a)` with `obj` of an empty class, where the interpreter reads the call
operator `g`. -/
theorem obj_run {g n : Nat} {F : Frame n} {σ : Store St} {a : Tree sig n} {u w : Val}
    (ra : X St modes dsF F σ (.ex a) (.val u) σ) (h : cl 1 g 2 (two (.tuple []) u) = some w) :
    X St modes dsF F σ (.ex (objCall g unit a)) (.val w) σ :=
  callF_ok 1 g 2 _ _ h F σ _ (fun j => by unfold two; split; exact unit_run F σ; exact ra)

theorem call1_run {f n : Nat} {F : Frame n} {σ : Store St} {a : Tree sig n} {u w : Val}
    (ra : X St modes dsF F σ (.ex a) (.val u) σ) (h : cl 1 f 1 (fun _ => u) = some w) :
    X St modes dsF F σ (.ex (call1 f a)) (.val w) σ :=
  callF_ok 1 f 1 _ _ h F σ _ (fun _ => ra)

/-- `times(Succ{}, 5uz, 3uz) == 8uz`: the template `times` at `Succ`. -/
theorem times_succ_test :
    X St modes dsF F0 [] (.ex (op2 .seq (.use 3 3 (rec 1) (three unit (lit 5) (lit 3))) (lit 8)))
      (.val (.truth true)) [] := by
  have ra : ∀ j, X St modes dsF F0 [] (.ex (three unit (lit 5) (lit 3) j))
      (.val (three (.tuple []) (.size (BitVec.ofNat 64 5)) (.size (BitVec.ofNat 64 3)) j)) [] := fun j =>
    match j with
    | ⟨0, _⟩ => top 0 rfl
    | ⟨1, _⟩ => top 0 rfl
    | ⟨2, _⟩ => top 0 rfl
  exact form2 (times_use (step_of (enc := Val.size) (f := fun a : BitVec 64 => a + 1) (g := 1)
    (fun _ => rfl)) F0 [] _ _ _ ra) (top 0 rfl) rfl

/-- The largest `size_t`, `std::numeric_limits<size_t>::max()`. -/
def topN : Nat := 2 ^ 64 - 1

/-- `Pred{}(Succ{}(top)) == top && Succ{}(Pred{}(0uz)) == 0uz`: wrap-around both ways. -/
theorem wrap_test : X St modes dsF F0 [] (.ex (andT
    (op2 .seq (objCall 2 unit (objCall 1 unit (lit topN))) (lit topN))
    (op2 .seq (objCall 1 unit (objCall 2 unit (lit 0))) (lit 0)))) (.val (.truth true)) [] := top 2 rfl

/-- `--` undoes `++` at every count, the wrap included. -/
theorem pred_succ (x : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St) (a : Tree sig n)
    (ra : X St modes dsF F σ (.ex a) (.val (.size x)) σ) :
    X St modes dsF F σ (.ex (objCall 2 unit (objCall 1 unit a))) (.val (.size x)) σ := by
  have r := obj_run (g := 2) (obj_run (g := 1) ra rfl) rfl
  rwa [BitVec.add_sub_cancel] at r

/-- `++` undoes `--` at every count, the wrap included. -/
theorem succ_pred (x : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St) (a : Tree sig n)
    (ra : X St modes dsF F σ (.ex a) (.val (.size x)) σ) :
    X St modes dsF F σ (.ex (objCall 1 unit (objCall 2 unit a))) (.val (.size x)) σ := by
  have r := obj_run (g := 1) (obj_run (g := 2) ra rfl) rfl
  rwa [BitVec.sub_add_cancel] at r

/-- `odd(include(true)) == true && odd(include(false)) == false && include(odd(6uz)) != 6uz`. -/
theorem include_test : X St modes dsF F0 [] (.ex (andT
    (op2 .teq (call1 5 (call1 6 (tlit true))) (tlit true)) (andT
    (op2 .teq (call1 5 (call1 6 (tlit false))) (tlit false))
    (op2 .sne (call1 6 (call1 5 (lit 6))) (lit 6))))) (.val (.truth true)) [] := top 2 rfl

/-- `odd(Succ{}(6uz)) == !odd(6uz)`. -/
theorem odd_succ_test : X St modes dsF F0 [] (.ex
    (op2 .teq (call1 5 (objCall 1 unit (lit 6))) (op1 .tnot (call1 5 (lit 6))))) (.val (.truth true)) [] :=
  top 2 rfl

/-- "Is odd" carries `++` to `!` at every count. -/
theorem odd_succ_bv (x : BitVec 64) :
    decide ((x + BitVec.ofNat 64 1) &&& BitVec.ofNat 64 1 = BitVec.ofNat 64 1) =
      !decide (x &&& BitVec.ofNat 64 1 = BitVec.ofNat 64 1) := by
  have h : (x + BitVec.ofNat 64 1).toNat % 2 = (x.toNat + 1) % 2 := by
    rw [BitVec.toNat_add]; exact Nat.mod_mod_of_dvd _ ⟨2 ^ 63, rfl⟩
  by_cases hx : x.toNat % 2 = 1
  · simp [and_one, hx]; omega
  · simp [and_one, hx]; omega

theorem odd_succ (x : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St) (a : Tree sig n)
    (ra : X St modes dsF F σ (.ex a) (.val (.size x)) σ) :
    X St modes dsF F σ (.ex (op2 .teq (call1 5 (objCall 1 unit a)) (op1 .tnot (call1 5 a))))
      (.val (.truth true)) σ :=
  form2 (call1_run (obj_run (g := 1) ra rfl) rfl)
    (.form (vs := fun _ => _) (fun _ => σ) rfl (fun _ => call1_run ra rfl) rfl)
    (by show some (Val.truth (decide ((x + BitVec.ofNat 64 1) &&& BitVec.ofNat 64 1 = BitVec.ofNat 64 1) ==
            !decide (x &&& BitVec.ofNat 64 1 = BitVec.ofNat 64 1))) = some (Val.truth true)
        rw [odd_succ_bv]; simp)

/-- `nonzero(~5uz) != !nonzero(5uz) && nonzero(Succ{}(5uz)) != !nonzero(5uz)`. -/
theorem nonzero_test : X St modes dsF F0 [] (.ex (andT
    (op2 .tne (call1 7 (op1 .scompl (lit 5))) (op1 .tnot (call1 7 (lit 5))))
    (op2 .tne (call1 7 (objCall 1 unit (lit 5))) (op1 .tnot (call1 7 (lit 5))))))
    (.val (.truth true)) [] := top 2 rfl

/-- `Succ{}(~5uz) == -5uz && Succ{}(~top) == -top`, and `~Succ{}(~5uz) == Pred{}(5uz)`. -/
theorem neg_test : X St modes dsF F0 [] (.ex (andT (andT
    (op2 .seq (objCall 1 unit (op1 .scompl (lit 5))) (op1 .sneg (lit 5)))
    (op2 .seq (objCall 1 unit (op1 .scompl (lit topN))) (op1 .sneg (lit topN))))
    (op2 .seq (op1 .scompl (objCall 1 unit (op1 .scompl (lit 5)))) (objCall 2 unit (lit 5)))))
    (.val (.truth true)) [] := top 2 rfl

/-- `++` after `~` is unary minus, at every count. -/
theorem succ_compl (x : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St) (a : Tree sig n)
    (ra : X St modes dsF F σ (.ex a) (.val (.size x)) σ) :
    X St modes dsF F σ (.ex (objCall 1 unit (op1 .scompl a))) (.val (.size (-x))) σ := by
  have rc : X St modes dsF F σ (.ex (op1 .scompl a)) (.val (.size (~~~x))) σ :=
    .form (vs := fun _ => Val.size x) (fun _ => σ) rfl (fun _ => ra) rfl
  have r := obj_run (g := 1) (w := Val.size (~~~x + BitVec.ofNat 64 1)) rc rfl
  rwa [← BitVec.neg_eq_not_add] at r

/-! ### `sum_below`: a counted loop whose step reads the counter -/

/-- The sum of the counts below `i`, modulo `2^64`. -/
def sumB : Nat → BitVec 64
  | 0 => 0
  | i + 1 => sumB i + BitVec.ofNat 64 i

def tri : Nat → Nat
  | 0 => 0
  | i + 1 => tri i + i

theorem tri_two : ∀ n, tri n * 2 = n * (n - 1)
  | 0 => rfl
  | n + 1 => by
    rw [tri, Nat.add_mul, tri_two n]
    rcases n with _ | m
    · rfl
    · simp only [Nat.add_sub_cancel, Nat.mul_add, Nat.add_mul, Nat.mul_one, Nat.one_mul]; omega

/-- **`sum_below(n)` is `n(n-1)/2` modulo `2^64`.** -/
theorem sumB_closed (n : Nat) : sumB n = BitVec.ofNat 64 (n * (n - 1) / 2) := by
  have e : ∀ n, sumB n = BitVec.ofNat 64 (tri n) := by
    intro n
    induction n with
    | zero => rfl
    | succ n ih => rw [sumB, ih, tri, BitVec.ofNat_add_ofNat]
  rw [e, Nat.div_eq_of_eq_mul_left (by decide) (tri_two n).symm]

def condS : Tree sig 3 := op2 .lt (.param 2) (.param 0)
def addS : Tree sig 3 := op2 .add (.param 1) (.param 2)
def incS : Tree sig 3 := op1 .inc (.param 2)
def loopS : Stmt sig 3 := .loop condS (.seq (.assign 1 addS) (.assign 2 incS))

/-- The loop's state at index `i`: `n`, `x` and `i` at `b`, `b + 1`, `b + 2`. -/
def InvS (b : Nat) (τ : Store St) (N a : BitVec 64) (i : Nat) : Prop :=
  τ[b]? = some (.size N) ∧ τ[b + 1]? = some (.size a) ∧ τ[b + 2]? = some (St.index i)

theorem loop_sum (G : Frame 3) (b : Nat) (hG : ∀ j : Fin 3, G.loc j = b + j.val) (hw1 : G.wr 1 = true)
    (hw2 : G.wr 2 = true) (hb : G.base ≤ b) (N : BitVec 64) :
    ∀ r i (τ : Store St), i + r = N.toNat → InvS b τ N (sumB i) i →
      ∃ τ', X St modes dsF G τ (.st loopS) .fell τ' ∧ τ'[b + 1]? = some (.size (sumB N.toNat)) := by
  have g0 : G.loc 0 = b := hG 0
  have g1 : G.loc 1 = b + 1 := hG 1
  have g2 : G.loc 2 = b + 2 := hG 2
  have cond : ∀ i (τ : Store St), InvS b τ N (sumB i) i → i ≤ N.toNat →
      X St modes dsF G τ (.ex condS) (.val (.truth (decide (i < N.toNat)))) τ := by
    intro i τ h hi
    have r : X St modes dsF G τ (.ex condS) (.val (.truth (decide ((BitVec.ofNat 64 i).toNat < N.toNat)))) τ :=
      form2 (.read 2 (by rw [g2]; exact h.2.2)) (.read 0 (by rw [g0]; exact h.1)) rfl
    rwa [Record.toNat_index hi] at r
  intro r
  induction r with
  | zero =>
    intro i τ hi h
    refine ⟨τ, .loop_f (cond i τ h (by omega)) (by simp; omega), ?_⟩
    rw [← (show i = N.toNat by omega)]; exact h.2.1
  | succ r ih =>
    intro i τ hi h
    have hl1 : b + 1 < τ.length := (List.getElem?_eq_some_iff.mp h.2.1).1
    have hl2 : b + 2 < τ.length := (List.getElem?_eq_some_iff.mp h.2.2).1
    have re : X St modes dsF G τ (.ex addS) (.val (.size (sumB (i + 1)))) τ :=
      form2 (.read 1 (by rw [g1]; exact h.2.1)) (.read 2 (by rw [g2]; exact h.2.2)) rfl
    let τ₁ := τ.set (G.loc 1) (Val.size (sumB (i + 1)))
    have h₁ : τ₁[G.loc 2]? = some (St.index i) := by
      simp only [τ₁, g1, g2]; rw [List.getElem?_set_ne (by omega)]; exact h.2.2
    have ri : X St modes dsF G τ₁ (.ex incS) (.val (St.index (i + 1))) τ₁ :=
      .form (vs := fun _ => St.index i) (fun _ => τ₁) rfl (fun _ => .read 2 h₁)
        (by show some (Val.size (BitVec.ofNat 64 i + 1)) = some (Val.size (BitVec.ofNat 64 (i + 1)))
            rw [Record.inc_index])
    have h' : InvS b (τ₁.set (G.loc 2) (St.index (i + 1))) N (sumB (i + 1)) (i + 1) := by
      simp only [τ₁, g1, g2, InvS]
      refine ⟨?_, ?_, ?_⟩
      · rw [List.getElem?_set_ne (by omega), List.getElem?_set_ne (by omega)]; exact h.1
      · rw [List.getElem?_set_ne (by omega), List.getElem?_set_self hl1]
      · rw [List.getElem?_set_self (by rw [List.length_set]; exact hl2)]
    obtain ⟨τ', rl, hv⟩ := ih (i + 1) _ (by omega) h'
    exact ⟨τ', .loop_t (cond i τ h (by omega)) (by simp; omega)
      (.seq_fell (.assign re hw1 (by rw [g1]; omega)) (.assign ri hw2 (by rw [g2]; omega))) rl, hv⟩

/-- The body of `sum_below`, from a frame whose `n` holds `N`: it returns the
sum of the counts below `N`. -/
theorem sum_body (F : Frame 1) (σ : Store St) (b : Nat) (hF : F.loc 0 = b) (hlen : σ.length = b + 1)
    (hb : F.base ≤ b) (N : BitVec 64) (h0 : σ[b]? = some (.size N)) :
    ∃ σ', X St modes dsF F σ (.st sumF.body) (.ret (.size (sumB N.toNat))) σ' := by
  have rz : ∀ {m : Nat} (G : Frame m) (τ : Store St), X St modes dsF G τ (.ex (lit 0)) (.val (St.index 0)) τ :=
    fun G τ => .form (vs := fun j => Fin.elim0 j) (fun _ => τ) rfl (fun j => Fin.elim0 j) rfl
  let σ₂ := σ ++ [St.index 0]
  let F₃ := (F.push σ.length).push σ₂.length
  have hG : ∀ j : Fin 3, F₃.loc j = b + j.val := by
    intro ⟨j, hj⟩
    rcases (by omega : j = 0 ∨ j = 1 ∨ j = 2) with rfl | rfl | rfl
    · simp [F₃, Frame.push, hF]
    · simp [F₃, Frame.push, hlen]
    · simp [F₃, σ₂, Frame.push, hlen]
  have hI : InvS b (σ₂ ++ [St.index 0]) N (sumB 0) 0 := by
    refine ⟨?_, ?_, ?_⟩
    · rw [List.getElem?_append_left (by simp [σ₂]; omega), List.getElem?_append_left (by omega)]; exact h0
    · rw [List.getElem?_append_left (by simp [σ₂]; omega), show b + 1 = σ.length by omega]
      exact List.getElem?_concat_length
    · rw [show b + 2 = σ₂.length by simp [σ₂]; omega]; exact List.getElem?_concat_length
  obtain ⟨τ', rl, hv⟩ := loop_sum F₃ b hG (by simp [F₃, Frame.push]) (by simp [F₃, Frame.push])
    (by simp [F₃, Frame.push]; omega) N N.toNat 0 _ (by omega) hI
  have hk := (keeps rl).1
  simp only [σ₂, List.length_append, List.length_cons, List.length_nil] at hk
  have hx : (τ'.take σ₂.length)[(F.push σ.length).loc 1]? = some (.size (sumB N.toNat)) := by
    have e : (F.push σ.length).loc 1 = b + 1 := by simp [Frame.push, hlen]
    rw [e, List.getElem?_take]; simp only [σ₂, List.length_append, List.length_cons, List.length_nil,
      show b + 1 < σ.length + (0 + 1) by omega, ite_true]; exact hv
  exact ⟨_, .decl (rz F σ) (.seq_fell (.decl (rz _ σ₂) rl) (.ret (.read 1 hx)))⟩

/-- **`sum_below` on the machine**: a call whose argument runs to `N` has the
value `N(N-1)/2` modulo `2^64`, and leaves the store as it found it. -/
theorem sum_run (N : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St) (a : Tree sig n)
    (ra : X St modes dsF F σ (.ex a) (.val (.size N)) σ) :
    X St modes dsF F σ (.ex (call1 8 a)) (.val (.size (BitVec.ofNat 64 (N.toNat * (N.toNat - 1) / 2)))) σ := by
  have hbs : bindings modes 8 F.loc (fun _ : Fin 1 => a) = fun _ => none := by
    funext j; simp [bindings, binding, modes]
  have hget := alloc_get (bindings modes 8 F.loc (fun _ : Fin 1 => a)) (fun _ => Val.size N) σ
    (fun j l hl => by rw [hbs] at hl; cases hl)
  have hloc : ∀ j, (alloc (bindings modes 8 F.loc (fun _ : Fin 1 => a)) (fun _ => Val.size N) σ).2 j =
      σ.length + j.val := by rw [hbs]; exact alloc_none _ _
  have hlen : (alloc (bindings modes 8 F.loc (fun _ : Fin 1 => a)) (fun _ => Val.size N) σ).1.length =
      σ.length + 1 := by rw [hbs]; exact alloc_none_length _ _
  obtain ⟨σ', rb⟩ := sum_body (callee modes 8 F (fun _ => a) (fun _ => Val.size N) σ (rfl : sumF.params = 1)) _
    σ.length (hloc 0) hlen (Nat.le_refl _) N (by simpa [hloc] using hget 0)
  have r := X.call (f := 8) (D := sumF) (fun _ => σ) rfl (fun _ => ra) rfl rfl rb
  rw [call_store r, sumB_closed] at r
  exact r

/-- `sum_below(5uz) == 10uz`. -/
theorem sum_test : X St modes dsF F0 [] (.ex (op2 .seq (call1 8 (lit 5)) (lit 10))) (.val (.truth true)) [] :=
  form2 (sum_run _ F0 [] _ (top 0 rfl)) (top 0 rfl) rfl

end Jlt.Fixture
