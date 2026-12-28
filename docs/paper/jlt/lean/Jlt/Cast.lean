import Jlt.Fixture
import Jlt.Typed

/-!
# `static_cast` between unsigned atoms, and from an integer literal

The kernel admits `static_cast<b>(e)` where `b` is `byte`, `unsigned` or
`size_t`, and `e` is an integer literal or has one of these types.  The value is
the source's value modulo `2^N`, `N` the width of `b`: "the result is the unique
value of the destination type that is congruent to the source integer modulo
2^N" ([conv.integral]/3).  For `byte`, an enumeration whose underlying type is
`unsigned char` ([cstddef.syn]), the cast from an integer is to the underlying
type and then to the enumeration ([expr.static.cast]/10, [dcl.enum]/8); the
cast of a `byte` to an integer type is its value as an `unsigned char`,
converted ([expr.static.cast]/9).  An implicit conversion is sugar for the cast ([expr.static.cast]/4,
[conv.general]/3).  Typing stays strict: the cast is an operator in the tree.

**Integer literals.**  An integer literal has no sign ([lex.icon]: `-1` is unary
minus applied to `1`), so its value is a natural number, and the form carries it
as `Nat`.  A literal of a signed type, such as the `int` `0`, has no value of
its own in the kernel: it occurs only as the operand of a cast, and the cast of
it is one nullary form, `lit b k`.  A literal of a 64-bit unsigned type, such as
`0ULL` or `0uz`, is `Fixture`'s `slit`: `unsigned long long` and `size_t` are both
64 bits here and a value carries no type name (`Record.Val`).

**Relation to `Fixture.sig`.**  `Fixture.Form` is an inductive and cannot be
extended in place, so the signature here is its sum with the casts.  On the left
the standard is `Fixture.St` itself, unchanged.

**Not here.**  The signature has no cast to or from a signed type other than
from a literal, none to or from a floating type, and none to or from `bool`.

* `cast_total`, `cast_num`, `cast_self`, `up_down`, `cast_low`: the facts.
* `ub_zero`, `ub_five`, `ub_ff`, `flip_test`: the literal operator `_b`.
* `cntOK`, `cfor_iff`: `size_t i = static_cast<size_t>(0)` in the counted loop.
* `fixture_cast`: `Flip{}(Flip{}(static_cast<byte>(i))) == static_cast<byte>(i)`.
-/

set_option autoImplicit false

namespace Jlt.Cast

open Jlt.Templates Jlt.Local
open Jlt.Machine (Modes Store Holds)
open Jlt.Record (Val)

/-! ## The signature -/

/-- The atoms a cast may name: `byte`, `unsigned`, `size_t`. -/
inductive Ty where
  | byte | uint | size

/-- The width: 8, 32, 64 bits. -/
def Ty.w : Ty → Nat
  | .byte => 8
  | .uint => 32
  | .size => 64

/-- The value of type `b` that is congruent to `k` modulo `2^N`. -/
def mk : Ty → Nat → Val
  | .byte, k => .byte (BitVec.ofNat 8 k)
  | .uint, k => .uint (BitVec.ofNat 32 k)
  | .size, k => .size (BitVec.ofNat 64 k)

/-- The number a value of type `a` denotes; none for a value of another type. -/
def num : Ty → Val → Option Nat
  | .byte, .byte x => some x.toNat
  | .uint, .uint x => some x.toNat
  | .size, .size x => some x.toNat
  | _, _ => none

/-- `lit b k`: `static_cast<b>(k)`, `k` an integer literal.  `conv a b`:
`static_cast<b>(e)`, `e` of type `a`. -/
inductive CForm where
  | lit : Ty → Nat → CForm
  | conv : Ty → Ty → CForm

def sig : Sig where
  Form := Fixture.Form ⊕ CForm
  arity
    | .inl φ => Fixture.sig.arity φ
    | .inr (.lit _ _) => 0
    | .inr (.conv _ _) => 1

/-- `static_cast<b>` at a value of type `a` ([conv.integral]/3). -/
def cast (a b : Ty) (v : Val) : Option Val := (num a v).map (mk b)

/-- The standard's side: `Fixture.St` on the left, the casts on the right. -/
abbrev St : Std sig where
  Val := Val
  op
    | .inl φ, vs => Fixture.St.op φ vs
    | .inr (.lit b k), _ => some (mk b k)
    | .inr (.conv a b), vs => cast a b (vs ⟨0, Nat.zero_lt_one⟩)
  truth := Fixture.St.truth
  count := Fixture.St.count
  index := Fixture.St.index

/-! ## The facts -/

theorem num_mk (b : Ty) (k : Nat) : num b (mk b k) = some (k % 2 ^ b.w) := by
  cases b <;> simp [num, mk, Ty.w]

theorem mk_num {a : Ty} {v : Val} {m : Nat} (h : num a v = some m) : mk a m = v := by
  cases a <;> cases v <;> simp [num] at h <;> subst h <;> simp [mk]

/-- **Total**: the cast has a value at every value of its source type. -/
theorem cast_total (a b : Ty) {v : Val} {m : Nat} (h : num a v = some m) : cast a b v = some (mk b m) := by
  simp [cast, h]

/-- **Modulo `2^N`**: the result denotes the source's number modulo `2^N`. -/
theorem cast_num (a b : Ty) {v : Val} {m : Nat} (h : num a v = some m) :
    (cast a b v).bind (num b) = some (m % 2 ^ b.w) := by
  simp [cast_total a b h, num_mk]

/-- A cast to the source's own type is the identity. -/
theorem cast_self (a : Ty) {v : Val} {m : Nat} (h : num a v = some m) : cast a a v = some v := by
  rw [cast_total a a h, mk_num h]

/-- **Up, then down**: a cast to a type at least as wide, then back, is the
identity. -/
theorem up_down {a b : Ty} (hw : a.w ≤ b.w) {v : Val} {m : Nat} (h : num a v = some m) :
    (cast a b v).bind (cast b a) = some v := by
  have hm : m < 2 ^ b.w := by
    cases a <;> cases v <;> simp [num] at h <;> subst h <;>
      exact Nat.lt_of_lt_of_le (BitVec.isLt _) (Nat.pow_le_pow_right (by decide) (by simpa [Ty.w] using hw))
  simp [cast_total a b h, cast_total b a (by rw [num_mk, Nat.mod_eq_of_lt hm]), mk_num h]

/-- `static_cast<byte>(static_cast<size_t>(b)) == b`. -/
theorem byte_size_byte (x : BitVec 8) : (cast .byte .size (.byte x)).bind (cast .size .byte) = some (.byte x) :=
  up_down (by decide) rfl

/-- `static_cast<byte>(i)` at `i : size_t` is the low 8 bits of `i`. -/
theorem cast_low (x : BitVec 64) : cast .size .byte (.size x) = some (.byte (x.setWidth 8)) := by
  simp only [cast, num, mk, Option.map_some, Option.some.injEq, Val.byte.injEq]
  apply BitVec.eq_of_toNat_eq; simp

/-! ## Trees and the program -/

def litT {n : Nat} (b : Ty) (k : Nat) : Tree sig n := .form (S := sig) (.inr (.lit b k)) (fun j => Fin.elim0 j)
def castT {n : Nat} (a b : Ty) (t : Tree sig n) : Tree sig n := .form (S := sig) (.inr (.conv a b)) (fun _ => t)
/-- `kULL`, a literal of type `unsigned long long`. -/
def ull {n : Nat} (k : Nat) : Tree sig n := .form (S := sig) (.inl (.slit k)) (fun j => Fin.elim0 j)
def unit {n : Nat} : Tree sig n := .form (S := sig) (.inl (.agg 0)) (fun j => Fin.elim0 j)
def op1 {n : Nat} (φ : Fixture.Form) (a : Tree sig n) : Tree sig n := .form (S := sig) (.inl φ) (fun _ => a)
def op2 {n : Nat} (φ : Fixture.Form) (a b : Tree sig n) : Tree sig n := .form (S := sig) (.inl φ) (two a b)

/-- `flip(const byte& x)`: `return ~x;` (Listing 1). -/
def flipF : Fn sig := ⟨1, .ret (op1 .compl (.param 0))⟩
/-- `operator""_b(unsigned long long n)`: `return static_cast<byte>(n);`. -/
def udlF : Fn sig := ⟨1, .ret (castT .size .byte (.param 0))⟩
/-- `Flip`, `bit_not<byte>::operator()(const byte& x) const`: `return ~x;`. -/
def bitNotF : Fn sig := ⟨2, .ret (op1 .compl (.param 1))⟩

def ds : List (Fn sig) := [flipF, udlF, bitNotF]

/-- `_b` takes its parameter by value; the others are references to const. -/
def modes : Modes := fun f _ => if f = 1 then .val else .cref

/-- `k_b` is `operator""_b(kULL)` ([lex.ext]/3). -/
def ub {n : Nat} (k : Nat) : Tree sig n := .call 1 1 (fun _ => ull k)
def flipC {n : Nat} (t : Tree sig n) : Tree sig n := .call 0 1 (fun _ => t)
def objCall {n : Nat} (g : Nat) (obj x : Tree sig n) : Tree sig n := .call g 2 (two obj x)

/-! ## The literal operator -/

theorem ub_zero : X St modes ds Fixture.F0 [] (.ex (ub 0)) (.val (.byte 0)) [] := Fixture.top 1 rfl
theorem ub_five : X St modes ds Fixture.F0 [] (.ex (ub 5)) (.val (.byte 5)) [] := Fixture.top 1 rfl
theorem ub_ff : X St modes ds Fixture.F0 [] (.ex (ub 0xFF)) (.val (.byte 255)) [] := Fixture.top 1 rfl

/-- **Listing 1**, `flip(flip(0_b)) == 0_b`, with `0_b` the call of `_b`, where
`Machine.flip_test` writes the byte directly. -/
theorem flip_test :
    X St modes ds Fixture.F0 [] (.ex (op2 .beq (flipC (flipC (ub 0))) (ub 0))) (.val (.truth true)) [] :=
  Fixture.top 2 rfl

/-! ## The loop's initialiser -/

/-- Two trees that run to the same value, leaving the store, have the same runs
(`Local.det`). -/
theorem same_runs {M : Modes} {ds' : List (Fn sig)} {n : Nat} {F : Frame n} {σ : Store St} {t u : Tree sig n}
    {w : Val} (rt : X St M ds' F σ (.ex t) (.val w) σ) (ru : X St M ds' F σ (.ex u) (.val w) σ)
    (v : Val) (σ₁ : Store St) : X St M ds' F σ (.ex t) (.val v) σ₁ → X St M ds' F σ (.ex u) (.val v) σ₁ := by
  intro r; obtain ⟨h1, h2⟩ := det r rt; cases h1; subst h2; exact ru

theorem decl_of {M : Modes} {ds' : List (Fn sig)} {n : Nat} {F : Frame n} {σ σ' : Store St} {t u : Tree sig n}
    {s : Stmt sig (n + 1)} {o : Res Val} (h : ∀ v σ₁, X St M ds' F σ (.ex t) (.val v) σ₁ → X St M ds' F σ (.ex u) (.val v) σ₁)
    (r : X St M ds' F σ (.st (.decl t s)) o σ') : X St M ds' F σ (.st (.decl u s)) o σ' := by
  cases r with | decl rt rs => exact .decl (h _ _ rt) rs

/-- The counter's forms, with `static_cast<size_t>(0)` as the initialiser. -/
def K : Typed.Cnt sig := ⟨.inr (.lit .size 0), .inl .lt, .inl .inc⟩
/-- The same with the literal `0` at type `size_t`, as in `Fixture`. -/
def K0 : Typed.Cnt sig := ⟨.inl (.slit 0), .inl .lt, .inl .inc⟩

/-- **`CntOK`**: the cast of the integer literal `0` is the index `0`. -/
theorem cntOK : Typed.CntOK St K where
  counter := {
    lt := fun i m c hc hi => by
      cases c with
      | size a =>
        have e : a.toNat = m := Option.some.inj hc
        subst e
        refine ⟨.truth (decide ((BitVec.ofNat 64 i).toNat < a.toNat)), rfl, ?_⟩
        rw [Record.toNat_index hi]
      | _ => simp at hc
    inc := fun i => by
      show some (Val.size (BitVec.ofNat 64 i + 1)) = some (Val.size (BitVec.ofNat 64 (i + 1)))
      rw [Record.inc_index] }
  zA := rfl
  zero := fun _ => rfl

/-- **`size_t i = static_cast<size_t>(0)`** runs exactly as `size_t i = 0`
with the literal at type `size_t`, in every counted loop. -/
theorem cfor_iff {M : Modes} {ds' : List (Fn sig)} {n : Nat} (F : Frame n) (σ σ' : Store St) (b : Fin n)
    (s : Stmt sig (n + 1)) (o : Res Val) :
    X St M ds' F σ (.st (Typed.cfor K (fun j => Fin.elim0 j) b s)) o σ' ↔
      X St M ds' F σ (.st (Typed.cfor K0 (fun j => Fin.elim0 j) b s)) o σ' := by
  have rc : X St M ds' F σ (.ex (litT .size 0)) (.val (.size 0)) σ :=
    .form (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl (fun j => Fin.elim0 j) rfl
  have rl : X St M ds' F σ (.ex (ull 0)) (.val (.size 0)) σ :=
    .form (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl (fun j => Fin.elim0 j) rfl
  exact ⟨decl_of (same_runs rc rl), decl_of (same_runs rl rc)⟩

/-! ## The fixture's cast -/

/-- `static_cast<byte>(i)`, at `i : size_t`, runs to the low 8 bits. -/
theorem low_run {n : Nat} {F : Frame n} {σ : Store St} {a : Tree sig n} {x : BitVec 64}
    (ra : X St modes ds F σ (.ex a) (.val (.size x)) σ) :
    X St modes ds F σ (.ex (castT .size .byte a)) (.val (.byte (x.setWidth 8))) σ :=
  .form (vs := fun _ => Val.size x) (fun _ => σ) rfl (fun _ => ra) (cast_low x)

theorem flip_run {n : Nat} {F : Frame n} {σ : Store St} {a : Tree sig n} {y : BitVec 8}
    (ra : X St modes ds F σ (.ex a) (.val (.byte y)) σ) :
    X St modes ds F σ (.ex (objCall 2 unit a)) (.val (.byte (Machine.compl y))) σ :=
  Fixture.callF_ok 1 2 2 (two (Val.tuple []) (Val.byte y)) _ rfl F σ _ (fun j => by
    unfold two; split
    · exact .form (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl (fun j => Fin.elim0 j) rfl
    · exact ra)

/-- **The fixture's fact at every `i`**: `Flip{}(Flip{}(static_cast<byte>(i)))
== static_cast<byte>(i)`, from `Machine.compl_compl`. -/
theorem fixture_cast {n : Nat} (F : Frame n) (σ : Store St) (a : Tree sig n) (x : BitVec 64)
    (ra : X St modes ds F σ (.ex a) (.val (.size x)) σ) :
    X St modes ds F σ (.ex (op2 .beq (objCall 2 unit (objCall 2 unit (castT .size .byte a)))
      (castT .size .byte a))) (.val (.truth true)) σ := by
  have r := flip_run (flip_run (low_run ra))
  rw [Machine.compl_compl] at r
  exact Fixture.form2 r (low_run ra) (by simp [St, Fixture.St, two])

end Jlt.Cast
