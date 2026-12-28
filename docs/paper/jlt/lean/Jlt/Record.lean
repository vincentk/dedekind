import Jlt.Generic
import Jlt.Gcd

/-!
# Listing 3 as printed: classes as tuples with named fields

```cpp
template <typename F, typename T>
concept IsEndomorphism =
  copy_constructible<F> && copyable<T> &&
  requires(const F f, T a) { { f(a) } -> same_as<T>; };
template <typename F, typename T>
  requires IsEndomorphism<F, T>
constexpr T times(const F f, T x, size_t n) {
  for (size_t i = 0; i < n; ++i)
    x = f(x);
  return x; }
static_assert(times(bit_not<byte>{}, 0_b, 2uz) == 0_b);

struct Pair { unsigned a; unsigned b; };
struct Euclid {
  constexpr Pair operator()(Pair p) const {
    return Pair{
      p.b == 0u ? p.a : p.b,
      p.b == 0u ? 0u : p.a % p.b}; } };
constexpr unsigned gcd(unsigned a, unsigned b) {
  return times(Euclid{}, Pair{a, b}, 64uz).a; }
static_assert(gcd(12u, 18u) == 6u);
```

A class here is a tuple with named fields, and nothing more.  An object of a
class type is its member subobjects ([intro.object]/2); the store holds it as
one value with components (`Val.tuple`), one cell for the whole object.  Two
forms are added and no rule: aggregate initialisation `Pair{a, b}` builds the
tuple from its fields ([dcl.init.aggr]/3, /4), and `p.a` reads one field
([expr.ref]/6.2).  A function object `f` is a value like any other, and `f(x)`
"is interpreted as" `f.operator()(x)` ([over.call]/1): a call of the call
operator with `f` as the implied object, a parameter by reference to const
([over.match.funcs.general]/4).  `Euclid{}` and `bit_not<byte>{}` are the empty tuple.

What cannot be said: the machine has no rule that writes a field, so a field is
never assigned on its own; `x = e` at a class type replaces the whole value
(`Local.X.assign`, [expr.ass]/2), which is what the implicit copy assignment
does, member by member ([class.copy.assign]/12).  Reading `p.a` reads the whole
object of `p` and takes its component; the standard reads only the subobject
([expr.ref]/6.2, [conv.lval]/3.4), and as nothing writes a field and reading has
no effect, no run tells the two apart.
There is no inheritance, no virtual function, no constructor with a body and no
member function but the call operator, because no tree names one.

* `field_read`, `aggregate`, `agree`: the new forms on the machine, and its
  agreement with `Eval`; the store is left as it was.
* `times_use`: the template `times` as printed, used at any function object
  whose call runs as a step `f`, gives `f` applied `n` times.  The loop's step
  calls the required expression of the record, which `Count` could not do.
* `times_not_test`, `gcd_test`: the two `static_assert`s run to true.
* `gcd_spec`, `gcd_unique`: at every pair of `unsigned` arguments the machine's
  `gcd` gives their greatest common divisor, and nothing else.

Not here: the check at the definition for `times`.  `Types.HasTy` types trees,
and the body of `times` is a statement, so `Generic.use_defined_arch` does not
apply to it until statements have a typing judgement.
-/

set_option autoImplicit false

namespace Jlt.Record

open Jlt.Templates Jlt.Local
open Jlt.Machine (Modes Mode Store Holds alloc alloc_get bindings binding)

/-! ## Reading a pure tree by a function

`ev` computes the value of a tree with no call, use, field or loop, and
`ev_sound` shows it is the value `Eval` gives.  It is a tool for building runs,
not a new reading. -/

section Ev

variable {S : Sig}

/-- All of a family of optional values, or none. -/
def optFn {α : Type} : {k : Nat} → (Fin k → Option α) → Option (Fin k → α)
  | 0, _ => some (fun j => j.elim0)
  | _ + 1, g => (g 0).bind fun a => (optFn (fun j => g j.succ)).map (fun ws => Fin.cases a ws)

theorem optFn_some {α : Type} : ∀ {k : Nat} (g : Fin k → Option α) (vs : Fin k → α),
    optFn g = some vs → ∀ j, g j = some (vs j)
  | 0, _, _, _, j => j.elim0
  | _ + 1, g, vs, h, j => by
    simp only [optFn, Option.bind_eq_some_iff, Option.map_eq_some_iff] at h
    obtain ⟨a, ha, ws, hws, rfl⟩ := h
    refine Fin.cases ?_ (fun j => ?_) j
    · simpa using ha
    · simpa using optFn_some _ ws hws j

@[simp] theorem cases_one {α : Type} {k : Nat} (a : α) (ws : Fin (k + 1) → α) :
    Fin.cases (motive := fun _ => α) a ws (1 : Fin (k + 2)) = ws 0 := rfl

/-- The value of a tree of parameters, forms and conditionals. -/
def ev (St : Std S) : {p : Nat} → (Fin p → St.Val) → Tree S p → Option St.Val
  | _, η, .param i => some (η i)
  | _, η, .form φ args => (optFn fun j => ev St η (args j)).bind (St.op φ)
  | _, η, .cond c a b => (ev St η c).bind fun v =>
      match St.truth v with
      | some true => ev St η a
      | some false => ev St η b
      | none => none
  | _, _, _ => none

theorem ev_sound {St : Std S} {pk : Pick S} {ds : List (Defn S)} :
    ∀ {p : Nat} (t : Tree S p) (η : Fin p → St.Val) {v : St.Val}, ev St η t = some v →
      Eval St pk ds η t v := by
  intro p t
  induction t with
  | param i => intro η v h; simp only [ev, Option.some.injEq] at h; subst h; exact .param i
  | form φ args ih =>
    intro η v h
    simp only [ev, Option.bind_eq_some_iff] at h
    obtain ⟨vs, hvs, hop⟩ := h
    exact .form (fun j => ih j η (optFn_some _ vs hvs j)) hop
  | cond c a b ihc iha ihb =>
    intro η v h
    simp only [ev, Option.bind_eq_some_iff] at h
    obtain ⟨w, hw, hb⟩ := h
    split at hb
    · exact .cond_t (ihc η hw) ‹_› (iha η hb)
    · exact .cond_f (ihc η hw) ‹_› (ihb η hb)
    · cases hb
  | call => intro _ _ h; cases h
  | field => intro _ _ h; cases h
  | use => intro _ _ h; cases h
  | loop => intro _ _ h; cases h

end Ev

/-! ## The signature and the standard's side -/

/-- Forms: a byte literal, `~` and `==` at bytes; an `unsigned` literal, `==`
and `%` at `unsigned`; a `size_t` literal, `<` and `++` at `size_t`; aggregate
initialisation of a class of `k` fields, and the read of field `i`. -/
inductive Form where
  | blit : BitVec 8 → Form
  | compl : Form
  | beq : Form
  | ulit : BitVec 32 → Form
  | ueq : Form
  | umod : Form
  | slit : Nat → Form
  | lt : Form
  | inc : Form
  | agg : Nat → Form
  | get : Nat → Form

def sig : Sig where
  Form := Form
  arity
    | .blit _ => 0
    | .compl => 1
    | .beq => 2
    | .ulit _ => 0
    | .ueq => 2
    | .umod => 2
    | .slit _ => 0
    | .lt => 2
    | .inc => 1
    | .agg k => k
    | .get _ => 1

/-- Values: bytes, `unsigned` (32 bits), `size_t` (64 bits), truth values, and
objects of a class type, as the tuple of the values of their fields in
declaration order.  A class's own name is not part of its value: types tell
`Pair` from `Euclid`, as they tell `char` 97 from `unsigned char` 97. -/
inductive Val where
  | byte : BitVec 8 → Val
  | uint : BitVec 32 → Val
  | size : BitVec 64 → Val
  | truth : Bool → Val
  | tuple : List Val → Val

/-- The standard's side.  `unsigned` and `size_t` are base-2 with arithmetic
modulo `2^N` ([basic.fundamental]/2), `BitVec 32` and `BitVec 64`.  `==` and `<`
yield whether the relation holds ([expr.eq]/6, [expr.rel]/6).  `%` gives the
remainder, and nothing at divisor `0`: "If the second operand of / or % is zero
the behavior is undefined" ([expr.mul]/4), and an expression with undefined
behaviour is no core constant expression ([expr.const]/5.8).  Aggregate
initialisation copy-initialises each element from its initialiser, in order
([dcl.init.aggr]/4.2): the tuple of the values.  `E1.E2`, `E2` a data member,
"designates the corresponding member subobject" ([expr.ref]/6.2), and reading it
gives its value ([conv.lval]/3.4): the component; a tuple without that field has
none. -/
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
    | .ulit a, _ => some (.uint a)
    | .ueq, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .uint x, .uint y => some (.truth (decide (x = y)))
      | _, _ => none
    | .umod, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .uint x, .uint y => if y = 0 then none else some (.uint (x % y))
      | _, _ => none
    | .slit k, _ => some (.size (BitVec.ofNat 64 k))
    | .lt, vs => match vs ⟨0, by decide⟩, vs ⟨1, by decide⟩ with
      | .size a, .size b => some (.truth (decide (a.toNat < b.toNat)))
      | _, _ => none
    | .inc, vs => match vs ⟨0, by decide⟩ with
      | .size a => some (.size (a + 1))
      | _ => none
    | .agg _, vs => some (.tuple (List.ofFn vs))
    | .get i, vs => match vs ⟨0, Nat.one_pos⟩ with
      | .tuple l => l[i]?
      | _ => none
  truth
    | .truth b => some b
    | _ => none
  count
    | .size a => some a.toNat
    | _ => none
  index i := .size (BitVec.ofNat 64 i)

/-- `%` is not made total: at divisor `0` it has no value.  The listing writes
the guard `p.b == 0u ? 0u : p.a % p.b`, and the conditional evaluates only the
branch it selects ([expr.cond]/1), so `%` is reached only at a divisor that is
not `0` (`euclid_ev`). -/
theorem mod_zero (x : BitVec 32) :
    St.op Form.umod (two (Val.uint x) (Val.uint 0)) = none := rfl

/-! ## Trees -/

def blitT {n : Nat} (b : BitVec 8) : Tree sig n := .form (S := sig) (.blit b) (fun j => Fin.elim0 j)
def ulitT {n : Nat} (a : BitVec 32) : Tree sig n := .form (S := sig) (.ulit a) (fun j => Fin.elim0 j)
def slitT {n : Nat} (k : Nat) : Tree sig n := .form (S := sig) (.slit k) (fun j => Fin.elim0 j)

/-- `C{e₀, …}`: aggregate initialisation. -/
def aggT {n k : Nat} (args : Fin k → Tree sig n) : Tree sig n := .form (S := sig) (.agg k) args

/-- `e.f`, with `f` the field at place `i`. -/
def getT {n : Nat} (i : Nat) (t : Tree sig n) : Tree sig n := .form (S := sig) (.get i) (fun _ => t)

def ueqT {n : Nat} (a b : Tree sig n) : Tree sig n := .form (S := sig) .ueq (two a b)
def umodT {n : Nat} (a b : Tree sig n) : Tree sig n := .form (S := sig) .umod (two a b)

/-- `obj(x)`, "interpreted as" `obj.operator()(x)` ([over.call]/1): a call of
the call operator `g`, the object as its first argument. -/
def objCall {n : Nat} (g : Nat) (obj x : Tree sig n) : Tree sig n := .call g 2 (two obj x)

/-- `Euclid::operator()(Pair p) const`: parameter 0 is the implied object,
parameter 1 is `p`.  Fields: `a` at 0, `b` at 1. -/
def euclidBody : Tree sig 2 :=
  aggT (k := 2) (two (.cond (ueqT (getT 1 (.param 1)) (ulitT 0)) (getT 0 (.param 1)) (getT 1 (.param 1)))
            (.cond (ueqT (getT 1 (.param 1)) (ulitT 0)) (ulitT 0)
              (umodT (getT 0 (.param 1)) (getT 1 (.param 1)))))

def euclidD : Defn sig := ⟨2, euclidBody⟩

/-- `bit_not<byte>::operator()(const byte& x) const`, `return ~x;`
([bitwise.operations.not]). -/
def bitNotD : Defn sig := ⟨2, .form (S := sig) .compl (fun _ => .param 1)⟩

/-- The body of `times`, as printed: `f` (0), `x` (1), `n` (2), and in the loop
`i` (3); `f(x)` is field 0 of the record of `IsEndomorphism`, at two arguments,
the object and the argument.  The `0` that initialises `i` is the `size_t`
zero it converts to ([conv.integral]/3). -/
def timesBody : Stmt sig 3 :=
  .seq (forD (slitT 0) (.form (S := sig) .lt (two (.param 3) (.param 2)))
      (.assign 3 (.form (S := sig) .inc (fun _ => .param 3)))
      (.assign 1 (.field 0 2 (two (.param 0) (.param 1)))))
    (.ret (.param 1))

def timesT : Fn sig := ⟨3, timesBody⟩

/-- The record of `IsEndomorphism<F, T>` at a use: field 0 at two arguments is
`f(a)`, a call of the call operator `g` of `F`.  Other entries are constants
that the body never calls. -/
def rec (g : Nat) : Nat → (m : Nat) → Tree sig m :=
  fun r m => if h : r = 0 ∧ m = 2 then .call g 2 (fun j => .param ⟨j.val, by omega⟩) else blitT 0

/-- `gcd`: `return times(Euclid{}, Pair{a, b}, 64uz).a;`. -/
def gcdF : Fn sig :=
  ⟨2, .ret (getT 0 (.use 2 3 (rec 0)
    (three (aggT (fun j : Fin 0 => j.elim0)) (aggT (k := 2) (two (.param 0) (.param 1))) (slitT 64))))⟩

/-- The program: the two call operators, then `times`, then `gcd`. -/
def dsT : List (Defn sig) := [euclidD, bitNotD]

def ds : List (Fn sig) := [lift euclidD, lift bitNotD, timesT, gcdF]

/-- The implied object parameter of a call operator is a reference to const
([over.match.funcs.general]/4); `bit_not<byte>` takes `const byte&`; `Euclid` takes
`Pair p` by value; `times` and `gcd` take every parameter by value. -/
def modes : Modes := fun f j => if f = 0 ∧ j = 0 then .cref else if f = 1 then .cref else .val

theorem hpre : ∀ (i : Nat) (d : Defn sig), dsT[i]? = some d → ds[i]? = some (lift d) := by
  intro i d h
  rcases i with _ | _ | i
  · simp [dsT] at h; subst h; rfl
  · simp [dsT] at h; subst h; rfl
  · simp [dsT] at h

theorem closed_two {P : Nat → Prop} {n q : Nat} {a b : Tree sig n} (ha : Closed P a) (hb : Closed P b) :
    ∀ j : Fin q, Closed P (two a b j) := by
  intro j; unfold two; split
  · exact ha
  · exact hb

theorem closed_euclid (P : Nat → Prop) : Closed P euclidBody := by
  have hp : Closed P (Tree.param (S := sig) (1 : Fin 2)) := trivial
  have hg : ∀ i, Closed P (getT i (Tree.param (S := sig) (1 : Fin 2))) := fun _ _ => hp
  have hl : Closed P (ulitT (n := 2) 0) := fun j => j.elim0
  have hc : Closed P (ueqT (getT 1 (Tree.param (S := sig) (1 : Fin 2))) (ulitT 0)) := closed_two (hg 1) hl
  exact closed_two (P := P) ⟨hc, hg 0, hg 1⟩ ⟨hc, hl, closed_two (hg 0) (hg 1)⟩

theorem hcl : ∀ (i : Nat) (d : Defn sig), dsT[i]? = some d → Closed (· < dsT.length) d.body := by
  intro i d h
  rcases i with _ | _ | i
  · simp [dsT] at h; subst h; exact closed_euclid _
  · simp [dsT] at h; subst h; exact fun _ => trivial
  · simp [dsT] at h

/-! ## The call operators, read -/

/-- A `Pair` of `Jlt.Gcd`, as an object: the tuple of its two fields. -/
def encP (p : Gcd.Pair) : Val := .tuple [.uint p.a.toBitVec, .uint p.b.toBitVec]

/-- **Euclid's call operator** has a value at every `Pair`, the step of
`Jlt.Gcd.euclid`: the guard the listing writes is enough for `%`. -/
theorem euclid_ev (η : Fin 2 → Val) (p : Gcd.Pair) (h : η 1 = encP p) :
    ev St η euclidBody = some (encP (Gcd.euclid p)) := by
  by_cases hb : p.b = 0
  · simp [ev, euclidBody, aggT, getT, ueqT, umodT, ulitT, optFn, two, h, encP, Gcd.euclid, hb, sig,
      List.ofFn_succ]
  · have hb' : ¬ p.b.toBitVec = 0#32 := fun e => hb (UInt32.toBitVec_inj.mp (by rw [e]; rfl))
    simp [ev, euclidBody, aggT, getT, ueqT, umodT, ulitT, optFn, two, h, encP, Gcd.euclid, hb, hb', sig, List.ofFn_succ,
      UInt32.toBitVec_mod]

theorem bitNot_ev (η : Fin 2 → Val) (x : BitVec 8) (h : η 1 = .byte x) :
    ev St η bitNotD.body = some (.byte (Machine.compl x)) := by
  simp [ev, bitNotD, optFn, h, sig]

/-! ## The new forms on the machine, and agreement with `Eval`

Aggregate initialisation and the read of a field are forms, so `Local.X.form`
runs them and no rule is added.  A call of a function object is a call of its
call operator.  The theorems of `Local` and `Machine` therefore cover them; here
is what they say on these forms. -/

section Forms

variable {M : Modes} {P : List (Fn sig)} {n : Nat} {F : Frame n} {σ σ' : Store St} {v : Val}

/-- **Field read** ([expr.ref]/6.2, [conv.lval]/3.4): `t.f` has the value `v`
exactly when `t` has an object whose field `f` holds `v`; the store is left as
it was. -/
theorem field_read {i : Nat} {t : Tree sig n} :
    X St M P F σ (.ex (getT i t)) (.val v) σ' ↔
      σ' = σ ∧ ∃ l : List Val, X St M P F σ (.ex t) (.val (.tuple l)) σ ∧ l[i]? = some v := by
  constructor
  · intro r
    unfold getT at r
    cases r with
    | @form _ _ _ _ _ vs _ σs h0 hargs hop =>
      have hc := Machine.chain_const σs (fun j => keeps (hargs j))
      have hσ : ∀ j, σs j = σ := fun j => (hc j).trans h0
      have r0 := hargs ⟨0, Nat.one_pos⟩
      simp only [hσ] at r0
      refine ⟨hσ _, ?_⟩
      dsimp only [St] at hop
      split at hop
      · rename_i l hl; rw [hl] at r0; exact ⟨l, r0, hop⟩
      · cases hop
  · rintro ⟨h, l, r, hl⟩
    rw [h]
    unfold getT
    refine X.form (vs := fun _ => Val.tuple l) (fun _ => σ) rfl (fun _ => ?_) ?_
    · exact r
    · exact hl

/-- **Aggregate initialisation** ([dcl.init.aggr]/4.2): `C{e₀, …}` has as value
the tuple of the values of the `eᵢ`; the store is left as it was. -/
theorem aggregate {k : Nat} {args : Fin k → Tree sig n} :
    X St M P F σ (.ex (aggT args)) (.val v) σ' ↔
      σ' = σ ∧ ∃ vs : Fin k → Val, (∀ j, X St M P F σ (.ex (args j)) (.val (vs j)) σ) ∧
        v = .tuple (List.ofFn vs) := by
  constructor
  · intro r
    unfold aggT at r
    cases r with
    | @form _ _ _ _ _ vs _ σs h0 hargs hop =>
      have hc := Machine.chain_const σs (fun j => keeps (hargs j))
      have hσ : ∀ j, σs j = σ := fun j => (hc j).trans h0
      refine ⟨hσ _, vs, fun j => ?_, (Option.some.inj hop).symm⟩
      simpa only [hσ] using hargs j
  · rintro ⟨h, vs, r, rfl⟩
    rw [h]
    unfold aggT
    refine X.form (vs := vs) (fun _ => σ) rfl (fun j => ?_) rfl
    exact r j

end Forms

/-- **Agreement.**  On trees whose calls are calls of the call operators, with
aggregates and field reads among their forms, the machine gives exactly the
value that `Eval` gives, from every frame and store that hold the parameters'
values, and leaves the store as it was (`Local.call_store`). -/
theorem agree {n : Nat} {η : Fin n → Val} {t : Tree sig n} {v : Val} (ht : Closed (· < dsT.length) t)
    (F : Frame n) (σ : Store St) (hσ : Holds F.loc σ η) :
    Eval St own dsT η t v ↔ X St modes ds F σ (.ex t) (.val v) σ :=
  ⟨fun e => x_of_eval hpre hcl ht e F σ hσ, fun r => eval_of_x (pk := own) hpre hcl ht r hσ⟩

theorem x_of_ev {n : Nat} {η : Fin n → Val} {t : Tree sig n} {v : Val} (ht : Closed (· < dsT.length) t)
    (h : ev St η t = some v) (F : Frame n) (σ : Store St) (hσ : Holds F.loc σ η) :
    X St modes ds F σ (.ex t) (.val v) σ :=
  x_of_eval hpre hcl ht (ev_sound (pk := own) t η h) F σ hσ

/-! ## `times` on the machine -/

/-- `x = f(x)` once instantiated: a call of the call operator `g`, `f` as the
implied object. -/
def stepT (g : Nat) : Tree sig 4 := objCall g (.param 0) (.param 1)

def condT : Tree sig 4 := .form (S := sig) .lt (two (.param 3) (.param 2))

def incT : Tree sig 4 := .form (S := sig) .inc (fun _ => .param 3)

def loopI (g : Nat) : Stmt sig 4 := .loop condT (.seq (.assign 1 (stepT g)) (.assign 3 incT))

def bodyI (g : Nat) : Stmt sig 3 :=
  .seq (forD (slitT 0) condT (.assign 3 incT) (.assign 1 (stepT g))) (.ret (.param 1))

/-- The instance of `times` at the record whose `f(a)` is a call of `g`. -/
theorem inst_body (g : Nat) : timesBody.inst (rec g) = bodyI g := by
  simp only [timesBody, bodyI, forD, Stmt.inst, Tree.inst, rec, stepT, objCall, condT, incT, slitT,
    and_self, dite_true, Tree.subst]
  congr <;> funext j
  · exact j.elim0
  all_goals (unfold two; split <;> rfl)

theorem closed_step {g : Nat} (hg : g < dsT.length) : Closed (· < dsT.length) (stepT g) :=
  ⟨hg, closed_two trivial trivial⟩

def quad {V : Type} (a b c d : V) : Fin 4 → V :=
  fun j => if j.val = 0 then a else if j.val = 1 then b else if j.val = 2 then c else d

theorem toNat_index {i : Nat} {N : BitVec 64} (hi : i ≤ N.toNat) : (BitVec.ofNat 64 i).toNat = i := by
  rw [BitVec.toNat_ofNat]; exact Nat.mod_eq_of_lt (by have := N.isLt; omega)

theorem inc_index (i : Nat) : BitVec.ofNat 64 i + 1 = BitVec.ofNat 64 (i + 1) := by
  apply BitVec.eq_of_toNat_eq
  simp [BitVec.toNat_add, Nat.add_mod]

section Times

variable {M : Modes} {P : List (Fn sig)} {α : Type} (enc : α → Val) (f : α → α) (fv : Val) (g : Nat)

/-- What `times` asks of the function object `fv` and its call operator `g`:
where `f` is `fv` and `x` holds an `α`, `f(x)` runs to the next one and leaves
the store. -/
def StepRuns : Prop :=
  ∀ (G : Frame 4) (τ : Store St) (η : Fin 4 → Val) (a : α), Holds G.loc τ η → η 0 = fv → η 1 = enc a →
    X St M P G τ (.ex (stepT g)) (.val (enc (f a))) τ

/-- The loop's state at index `i`: `f`, `x`, `n` and `i` at `b`, `b + 1`, `b + 2`, `b + 3`. -/
def Inv (b : Nat) (τ : Store St) (c a : Val) (i : Nat) : Prop :=
  τ[b]? = some fv ∧ τ[b + 1]? = some a ∧ τ[b + 2]? = some c ∧ τ[b + 3]? = some (St.index i)

variable {enc f fv g}

theorem inv_holds {G : Frame 4} {b : Nat} (hG : ∀ j : Fin 4, G.loc j = b + j.val) {τ : Store St}
    {c a : Val} {i : Nat} (h : Inv fv b τ c a i) : Holds G.loc τ (quad fv a c (St.index i)) := by
  intro ⟨j, hj⟩
  rw [hG]
  rcases (by omega : j = 0 ∨ j = 1 ∨ j = 2 ∨ j = 3) with rfl | rfl | rfl | rfl
  · exact h.1
  · exact h.2.1
  · exact h.2.2.1
  · exact h.2.2.2

theorem cond_run {G : Frame 4} {b : Nat} (hG : ∀ j : Fin 4, G.loc j = b + j.val) {τ : Store St}
    {a : Val} {N : BitVec 64} {i : Nat} (h : Inv fv b τ (Val.size N) a i) (hi : i ≤ N.toNat) :
    X St M P G τ (.ex condT) (.val (.truth (decide (i < N.toNat)))) τ := by
  have r : X St M P G τ (.ex condT) (.val (.truth (decide ((BitVec.ofNat 64 i).toNat < N.toNat)))) τ :=
    .form (vs := two (St.index i) (Val.size N)) (fun _ => τ) rfl (fun j => by
      unfold two
      by_cases hj : j.val = 0
      · simp only [hj, ite_true]; exact .read 3 (by rw [hG]; exact h.2.2.2)
      · simp only [hj, ite_false]; exact .read 2 (by rw [hG]; exact h.2.2.1)) rfl
  rwa [toNat_index hi] at r

/-- The loop runs to the end of the count from index `i`, by induction on what
remains: it ends, which is proved, not assumed. -/
theorem loop_runs (Hs : StepRuns (M := M) (P := P) enc f fv g) (G : Frame 4) (b : Nat)
    (hG : ∀ j : Fin 4, G.loc j = b + j.val) (hw1 : G.wr 1 = true) (hw3 : G.wr 3 = true) (hb : G.base ≤ b)
    (N : BitVec 64) (a0 : α) :
    ∀ r i (τ : Store St), i + r = N.toNat → Inv fv b τ (Val.size N) (enc (Gcd.times f a0 i)) i →
      ∃ τ', X St M P G τ (.st (loopI g)) .fell τ' ∧ τ'[b + 1]? = some (enc (Gcd.times f a0 N.toNat)) := by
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
    have re := Hs G τ _ (Gcd.times f a0 i) (inv_holds hG h) rfl rfl
    let τ₁ := τ.set (G.loc 1) (enc (f (Gcd.times f a0 i)))
    have h₁ : τ₁[G.loc 3]? = some (St.index i) := by
      simp only [τ₁, g1, g3]; rw [List.getElem?_set_ne (by omega)]; exact h.2.2.2
    have ri : X St M P G τ₁ (.ex incT) (.val (St.index (i + 1))) τ₁ :=
      .form (vs := fun _ => St.index i) (fun _ => τ₁) rfl (fun _ => .read 3 h₁)
        (by show some (Val.size (BitVec.ofNat 64 i + 1)) = some (Val.size (BitVec.ofNat 64 (i + 1)))
            rw [inc_index])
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

/-- The instantiated body, from a frame whose `f`, `x`, `n` hold `fv`, `a0`, `N`:
it returns `f` applied `N` times to `a0`. -/
theorem body_runs (Hs : StepRuns (M := M) (P := P) enc f fv g) (F : Frame 3) (b : Nat) (σ : Store St)
    (hF : ∀ j : Fin 3, F.loc j = b + j.val) (hlen : σ.length = b + 3) (hw : ∀ j, F.wr j = true)
    (hb : F.base ≤ b) (N : BitVec 64) (a0 : α) (h0 : σ[b]? = some fv) (h1 : σ[b + 1]? = some (enc a0))
    (h2 : σ[b + 2]? = some (Val.size N)) :
    ∃ σ', X St M P F σ (.st (bodyI g)) (.ret (enc (Gcd.times f a0 N.toNat))) σ' := by
  have rz : X St M P F σ (.ex (slitT 0)) (.val (St.index 0)) σ :=
    .form (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl (fun j => Fin.elim0 j) rfl
  have hG : ∀ j : Fin 4, (F.push σ.length).loc j = b + j.val := by
    intro ⟨j, hj⟩; simp only [Frame.push]; split
    · rename_i h; exact hF ⟨j, h⟩
    · show σ.length = b + j; omega
  have hI : Inv fv b (σ ++ [St.index 0]) (Val.size N) (enc (Gcd.times f a0 0)) 0 := by
    have hl2 : b + 2 < σ.length := by omega
    refine ⟨?_, ?_, ?_, ?_⟩
    · rw [List.getElem?_append_left (by omega)]; exact h0
    · rw [List.getElem?_append_left (by omega)]; exact h1
    · rw [List.getElem?_append_left hl2]; exact h2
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

/-- **`times` as printed, on the machine.**  A use of the template at the record
whose `f(a)` calls `g`, with a function object `fv`, a start `a0` and a count
`N`, has the value `f` applied `N` times to `a0`, and leaves the store as it
found it.  The step of the loop is the required expression of the record. -/
theorem times_use (Hs : StepRuns (M := M) (P := P) enc f fv g) {t : Nat} (hT : P[t]? = some timesT)
    (hM : ∀ j, M t j = .val) {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 3 → Tree sig n)
    (a0 : α) (N : BitVec 64)
    (ha : ∀ j, X St M P F σ (.ex (args j)) (.val (three fv (enc a0) (Val.size N) j)) σ) :
    X St M P F σ (.ex (.use t 3 (rec g) args)) (.val (enc (Gcd.times f a0 N.toNat))) σ := by
  have hbs : bindings M t F.loc args = fun _ => none := by
    funext j; simp [bindings, binding, hM]
  have hget := alloc_get (bindings M t F.loc args) (three fv (enc a0) (Val.size N)) σ
    (fun j l hl => by rw [hbs] at hl; cases hl)
  have hloc : ∀ j, (alloc (bindings M t F.loc args) (three fv (enc a0) (Val.size N)) σ).2 j = σ.length + j.val := by
    rw [hbs]; exact alloc_none _ _
  have hlen : (alloc (bindings M t F.loc args) (three fv (enc a0) (Val.size N)) σ).1.length = σ.length + 3 := by
    rw [hbs]; exact alloc_none_length _ _
  obtain ⟨σ', rb⟩ := body_runs Hs (callee M t F args (three fv (enc a0) (Val.size N)) σ (rfl : timesT.params = 3))
    σ.length _ (fun j => hloc _) hlen (fun j => by simp [hM, byVal]) (Nat.le_refl _) N a0
    (by simpa [hloc, three] using hget 0) (by simpa [hloc, three] using hget 1)
    (by simpa [hloc, three] using hget 2)
  rw [← inst_body] at rb
  have r := X.use (fs := rec g) (fun _ => σ) rfl ha hT rfl rb
  rwa [call_store r] at r

end Times

/-! ## The two uses of `times` -/

/-- The call of a call operator `g` whose body `ev` reads, on the machine: `f`
binds to the object of `f` (a reference to const to an lvalue,
[dcl.init.ref]/5.1), and the argument is read from `x`'s object. -/
theorem step_of_ev {g : Nat} {d : Defn sig} (hg : dsT[g]? = some d) (hd : d.params = 2) {w : Val}
    (G : Frame 4) (τ : Store St) (η : Fin 4 → Val) (hη : Holds G.loc τ η)
    (hb : ev St (fun i => two (η 0) (η 1) (Fin.cast hd i)) d.body = some w) :
    X St modes ds G τ (.ex (stepT g)) (.val w) τ := by
  have e : Eval St own dsT η (stepT g) w := by
    refine .call (vs := two (η 0) (η 1)) (fun j => ?_) hg hd (ev_sound _ _ hb)
    unfold two
    by_cases hj : j.val = 0
    · simp only [hj, ite_true]; exact .param _
    · simp only [hj, ite_false]; exact .param _
  exact x_of_eval hpre hcl (closed_step (List.getElem?_eq_some_iff.mp hg).1) e G τ hη

/-- `Euclid{}`'s call takes a `Pair` to the next step of Euclid's algorithm. -/
theorem euclid_step : StepRuns (M := modes) (P := ds) encP Gcd.euclid (.tuple []) 0 :=
  fun G τ η a hη _ h1 => step_of_ev (d := euclidD) rfl rfl G τ η hη (euclid_ev _ a h1)

/-- `bit_not<byte>{}`'s call takes a byte to its complement. -/
theorem bitNot_step : StepRuns (M := modes) (P := ds) Val.byte Machine.compl (.tuple []) 1 :=
  fun G τ η a hη _ h1 => step_of_ev (d := bitNotD) rfl rfl G τ η hη (bitNot_ev _ a h1)

theorem modes_times (j : Nat) : modes 2 j = .val := by simp [modes]

theorem modes_gcd (j : Nat) : modes 3 j = .val := by simp [modes]

/-- The frame of a test at namespace scope: no parameters. -/
def F0 : Frame 0 := ⟨0, fun j => j.elim0, fun j => j.elim0⟩

def unit {n : Nat} : Tree sig n := aggT (fun j : Fin 0 => j.elim0)

theorem closed_unit {P : Nat → Prop} {n : Nat} : Closed P (unit : Tree sig n) := fun j => j.elim0
theorem closed_blit {P : Nat → Prop} {n : Nat} (c : BitVec 8) : Closed P (blitT c : Tree sig n) := fun j => j.elim0
theorem closed_ulit {P : Nat → Prop} {n : Nat} (c : BitVec 32) : Closed P (ulitT c : Tree sig n) := fun j => j.elim0
theorem closed_slit {P : Nat → Prop} {n : Nat} (k : Nat) : Closed P (slitT k : Tree sig n) := fun j => j.elim0

/-- `times(bit_not<byte>{}, 0_b, 2uz) == 0_b`. -/
def timesNotTest : Tree sig 0 :=
  .form (S := sig) .beq (two (.use 2 3 (rec 1) (three unit (blitT 0) (slitT 2))) (blitT 0))

/-- **The first `static_assert`.**  The machine runs it to true, from the empty
store to the empty store, with `times` the template as printed. -/
theorem times_not_test : X St modes ds F0 [] (.ex timesNotTest) (.val (.truth true)) [] := by
  have hσ : Holds F0.loc ([] : Store St) (Fin.elim0 : Fin 0 → Val) := fun i => i.elim0
  have ru := times_use bitNot_step (t := 2) rfl modes_times F0 [] (three unit (blitT 0) (slitT 2))
    (0 : BitVec 8) (BitVec.ofNat 64 2) (fun j => match j with
      | ⟨0, _⟩ => x_of_ev closed_unit rfl F0 [] hσ
      | ⟨1, _⟩ => x_of_ev (closed_blit 0) rfl F0 [] hσ
      | ⟨2, _⟩ => x_of_ev (closed_slit 2) rfl F0 [] hσ)
  have h2 : Gcd.times Machine.compl (0 : BitVec 8) (BitVec.ofNat 64 2).toNat = 0 := by
    show Machine.compl (Machine.compl 0) = 0; exact Machine.compl_compl 0
  rw [h2] at ru
  exact .form (vs := two (Val.byte 0) (Val.byte 0)) (fun _ => []) rfl
    (fun j => by
      unfold two
      by_cases hj : j.val = 0
      · simp only [hj, ite_true]; exact ru
      · simp only [hj, ite_false]; exact x_of_ev (closed_blit 0) rfl F0 [] hσ) (by simp [two])

/-- **`gcd` as printed, on the machine.**  A call `gcd(a, b)`, from any frame and
store in which its arguments have the values `a` and `b`, has the value that
`Jlt.Gcd.gcd` computes, and leaves the store as it found it. -/
theorem gcd_run (a b : UInt32) {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 2 → Tree sig n)
    (ha : ∀ j, X St modes ds F σ (.ex (args j)) (.val (two (Val.uint a.toBitVec) (Val.uint b.toBitVec) j)) σ) :
    X St modes ds F σ (.ex (.call 3 2 args)) (.val (.uint (Gcd.gcd a b).toBitVec)) σ := by
  let vs : Fin 2 → Val := two (Val.uint a.toBitVec) (Val.uint b.toBitVec)
  let G : Frame 2 := callee modes 3 F args vs σ (rfl : (2 : Nat) = 2)
  let A : Store St := (alloc (bindings modes 3 F.loc args) vs σ).1
  have hG : Holds G.loc A (fun i => vs (Fin.cast rfl i)) := Generic.callee_holds 3 ha rfl
  have hagg : ev St (fun i => vs (Fin.cast rfl i)) (aggT (k := 2) (two (Tree.param 0 : Tree sig 2) (.param 1))) =
      some (encP ⟨a, b⟩) := by
    simp [vs, ev, aggT, optFn, two, sig, List.ofFn_succ, encP]
  have ru := times_use euclid_step (t := 2) rfl modes_times G A
    (three unit (aggT (k := 2) (two (.param 0) (.param 1))) (slitT 64)) ⟨a, b⟩ (BitVec.ofNat 64 64)
    (fun j => match j with
      | ⟨0, _⟩ => x_of_ev closed_unit rfl _ _ hG
      | ⟨1, _⟩ => x_of_ev (t := aggT (k := 2) (two (.param 0) (.param 1)))
          (by intro j; exact closed_two (a := (Tree.param 0 : Tree sig 2)) (b := .param 1) trivial trivial j)
          hagg _ _ hG
      | ⟨2, _⟩ => x_of_ev (closed_slit 64) rfl _ _ hG)
  have rf : X St modes ds G A (.ex (getT 0 (.use 2 3 (rec 0)
      (three unit (aggT (k := 2) (two (.param 0) (.param 1))) (slitT 64)))))
      (.val (.uint (Gcd.gcd a b).toBitVec)) A := by
    unfold getT
    refine X.form (vs := fun _ => encP (Gcd.times Gcd.euclid ⟨a, b⟩ (BitVec.ofNat 64 64).toNat))
      (fun _ => A) rfl (fun _ => ru) ?_
    rfl
  have rb : X St modes ds G A (.st gcdF.body) (.ret (.uint (Gcd.gcd a b).toBitVec)) A := X.ret rf
  have r := X.call (f := 3) (D := gcdF) (fun _ => σ) rfl ha rfl rfl rb
  rwa [call_store r] at r

/-- **Listing 3's `gcd` is the greatest common divisor**, on the machine: at
every pair of `unsigned` values the call has a value whose number is the gcd of
theirs. -/
theorem gcd_spec (a b : BitVec 32) {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 2 → Tree sig n)
    (ha : ∀ j, X St modes ds F σ (.ex (args j)) (.val (two (Val.uint a) (Val.uint b) j)) σ) :
    ∃ r : BitVec 32, X St modes ds F σ (.ex (.call 3 2 args)) (.val (.uint r)) σ ∧
      r.toNat = Nat.gcd a.toNat b.toNat :=
  ⟨_, gcd_run (UInt32.ofBitVec a) (UInt32.ofBitVec b) F σ args ha, Gcd.gcd_eq _ _⟩

/-- And it has no other value, and no other store after it (`Local.det`). -/
theorem gcd_unique (a b : BitVec 32) {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 2 → Tree sig n)
    (ha : ∀ j, X St modes ds F σ (.ex (args j)) (.val (two (Val.uint a) (Val.uint b) j)) σ)
    {v : Val} {σ' : Store St} (r : X St modes ds F σ (.ex (.call 3 2 args)) (.val v) σ') :
    ∃ r' : BitVec 32, v = .uint r' ∧ r'.toNat = Nat.gcd a.toNat b.toNat ∧ σ' = σ := by
  obtain ⟨r', hr, hn⟩ := gcd_spec a b F σ args ha
  obtain ⟨h1, h2⟩ := det r hr
  cases h1
  exact ⟨r', rfl, hn, h2⟩

/-- `gcd(12u, 18u) == 6u`. -/
def gcdTest : Tree sig 0 := ueqT (.call 3 2 (two (ulitT 12) (ulitT 18))) (ulitT 6)

/-- **The second `static_assert`.**  The machine runs it to true, from the empty
store to the empty store. -/
theorem gcd_test : X St modes ds F0 [] (.ex gcdTest) (.val (.truth true)) [] := by
  have hσ : Holds F0.loc ([] : Store St) (Fin.elim0 : Fin 0 → Val) := fun i => i.elim0
  have lit : ∀ c : BitVec 32, X St modes ds F0 [] (.ex (ulitT c)) (.val (.uint c)) [] :=
    fun c => x_of_ev (closed_ulit c) rfl F0 [] hσ
  obtain ⟨r, hr, hn⟩ := gcd_spec 12 18 F0 [] (two (ulitT 12) (ulitT 18)) (fun j => by
    unfold two
    by_cases hj : j.val = 0
    · simp only [hj, ite_true]; exact lit 12
    · simp only [hj, ite_false]; exact lit 18)
  have h6 : r = 6 := BitVec.eq_of_toNat_eq (by rw [hn]; decide)
  subst h6
  exact .form (vs := two (Val.uint 6) (Val.uint 6)) (fun _ => []) rfl
    (fun j => by
      unfold two
      by_cases hj : j.val = 0
      · simp only [hj, ite_true]; exact hr
      · simp only [hj, ite_false]; exact lit 6) (by simp [two])

end Jlt.Record
