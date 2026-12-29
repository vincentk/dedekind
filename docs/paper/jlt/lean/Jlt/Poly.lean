import Jlt.Typed

/-!
# Struct templates in a restricted sense: a product of types

```cpp
template <typename T> struct Pair { T a; T b; };
template <typename F, typename T> requires IsEndomorphism<F, T>
constexpr Pair<T> both(const F f, Pair<T> p, size_t n) {
  for (size_t i = 0; i < n; ++i) p = Pair<T>{f(p.a), f(p.b)};
  return p; }
static_assert(both(bit_not<byte>{}, Pair<byte>{0_b, 5_b}, 3uz).a == 0xFF_b);
```

A struct is a tuple with named fields (`Jlt.Record`).  A struct template is
admitted where a parameter occurs only as the type of a field, the struct has no
specialisation, and it is always written applied.  Then `Pair<T>` is the product
`T × T`, and inside a template with parameter `T` it is a type with a free
variable.  The kernel's loop has one accumulator, so a loop over two values of
parameter type needs a struct over those types as that accumulator, as `both`
does.

The type system here has one type constructor, `pair`.  Aggregate
initialisation and member access are typed at every pair, the archetype's pair
`pair archT archT` included, which has no value.  So a body may build and take
apart a struct of parameter type though the constraint names nothing of it.
The renaming that puts types for the archetypes runs through the constructor
(`Ty.sub`), and instantiation is substitution, as for function templates.

No type operator is abstracted over.  The template is always applied, so
`Pair<T>` is an abbreviation, expanded at each use to `pair T T`; `Ty` has no
type of kind `* → *` and no choice ranges over one.  A specialisation of the
struct would be a case analysis on the type, which a substitution cannot
express, and it is not admitted.  A value still carries no class name: a
`Pair<byte>` is the tuple of its two bytes (`Record.Val.tuple`).

* `subR`, `both_WTF`, `both_typed`: `both` is typed at the archetypes, and so
  at every choice of `(F, T)`, by renaming.
* `only_struct`, `compl_get_arch`: at a type built on an archetype no form
  other than aggregate and member access is typed, so the struct template adds
  no way round Rule 2.
* `both_defined`: at a use whose record's `f(a)` is a call that keeps its
  types, one value of type `Pair<T>`, and the store is left.
* `both_run`, `both_test`: at `bit_not<byte>`, the pair of the `n`-fold
  complements, for all bytes and counts; the `static_assert` runs to true.

The signature is `Record.sig` and the values are `Record.Val`, unchanged.
-/

set_option autoImplicit false

namespace Jlt.Poly

open Jlt.Templates Jlt.Local
open Jlt.Machine (Modes Mode Store Holds alloc alloc_get bindings binding)
open Jlt.Record (sig St Val Form aggT getT blitT slitT objCall condT incT rec quad Inv)
open Jlt.Typed (StTy K KOK hasTy WTF FormTot CallSem Plain Sem allT rets st_inst st_mono
  sem_plain use_total st_of_arch WTF_of_arch)

/-! ## Types with a product -/

/-- Types: the archetypes of `F` and `T`, the class `bit_not<byte>`, the atoms,
`rest` for the record's unnamed entries, and the product of two types. -/
inductive Ty where
  | archF | archT | bitnot | byte | size | truth | rest
  | pair : Ty → Ty → Ty

/-- A pair's values are the tuples of values of its component types.  The
archetypes have none, and so neither has a pair built on one. -/
def mem : Ty → Val → Prop
  | .bitnot, v => v = .tuple []
  | .byte, v => ∃ x, v = .byte x
  | .size, v => ∃ a, v = .size a
  | .truth, v => ∃ b, v = .truth b
  | .rest, _ => True
  | .archF, _ => False
  | .archT, _ => False
  | .pair s t, v => ∃ a b, v = .tuple [a, b] ∧ mem s a ∧ mem t b

/-- The forms at their types.  `Pair<T>{a, b}` is of type `pair s t` at parts of
the types `s` and `t`, and `p.a`, `p.b` take a `pair s t` to `s`, `t`, whatever
`s` and `t` are.  `bit_not<byte>{}` is the one empty aggregate here.  No other
form mentions a pair or an archetype. -/
def formTy : (φ : Form) → (Fin (sig.arity φ) → Ty) → Ty → Prop
  | .blit _, _, b => b = .byte ∨ b = .rest
  | .compl, as, b => as ⟨0, by decide⟩ = .byte ∧ b = .byte
  | .beq, as, b => as ⟨0, by decide⟩ = .byte ∧ as ⟨1, by decide⟩ = .byte ∧ b = .truth
  | .slit _, _, b => b = .size
  | .lt, as, b => as ⟨0, by decide⟩ = .size ∧ as ⟨1, by decide⟩ = .size ∧ b = .truth
  | .inc, as, b => as ⟨0, by decide⟩ = .size ∧ b = .size
  | .agg 0, _, b => b = .bitnot
  | .agg 2, as, b => b = .pair (as ⟨0, by decide⟩) (as ⟨1, by decide⟩)
  | .get i, as, b => ∃ s t, as ⟨0, Nat.one_pos⟩ = .pair s t ∧ (i = 0 ∧ b = s ∨ i = 1 ∧ b = t)
  | _, _, _ => False

def tys : Types.TypeSystem St where
  Ty := Ty
  mem := mem
  form := formTy
  truth := .truth
  count := .size
  truth_some v h := by obtain ⟨b, rfl⟩ := h; exact ⟨b, rfl⟩
  count_some v h := by obtain ⟨a, rfl⟩ := h; exact ⟨_, rfl⟩
  index_mem _ _ _ _ _ _ := ⟨_, rfl⟩

/-- The archetypes replaced by `F` and `T`, through the constructor. -/
def Ty.sub (F T : Ty) : Ty → Ty
  | .archF => F
  | .archT => T
  | .pair a b => .pair (Ty.sub F T a) (Ty.sub F T b)
  | τ => τ

/-- `Pair<T>` at the archetype is a type, and it has no value. -/
theorem arch_pair_empty (v : Val) : ¬ mem (.pair .archT .archT) v := by
  rintro ⟨_, _, _, h, _⟩; exact h

/-- The type mentions an archetype. -/
def Mentions : Ty → Prop
  | .archF => True
  | .archT => True
  | .pair a b => Mentions a ∨ Mentions b
  | _ => False

/-! ## Schemes: a choice is a pair of types -/

/-- The choice of `(F, T)` where only the constraint is known. -/
def arch : Ty × Ty := (.archF, .archT)

/-- `IsEndomorphism<F, T>`'s record at a choice: field 0 at two arguments is
`f(a)`, of `F` and `T` to `T`; every other entry is of type `rest`. -/
def names (c : Ty × Ty) : Types.Names Ty :=
  ⟨fun r k i => if r = 0 ∧ k = 2 then (if i = 0 then c.1 else c.2) else .rest,
   fun r k => if r = 0 ∧ k = 2 then c.2 else .rest⟩

/-- `both(const F f, Pair<T> p, size_t n)`, of result `Pair<T>`, at every
choice of two types. -/
def bothS : Types.Scheme Ty :=
  ⟨Ty × Ty, fun c i => if i = 0 then c.1 else if i = 1 then .pair c.2 c.2 else .size,
   fun c => .pair c.2 c.2, names⟩

/-- `bit_not<byte>::operator()`: the object and a byte, to a byte. -/
def opS : Types.Scheme Ty :=
  ⟨Unit, fun _ i => if i = 0 then .bitnot else .byte, fun _ => .byte,
   fun _ => ⟨fun _ _ _ => .rest, fun _ _ => .rest⟩⟩

/-- Place 0 is the call operator, place 1 is `both`. -/
def E : Nat → Types.Scheme tys.Ty
  | 0 => opS
  | _ + 1 => bothS

def chR (F T : Ty) : ∀ f, (E f).Choice → (E f).Choice
  | 0 => id
  | _ + 1 => fun c => (Ty.sub F T c.1, Ty.sub F T c.2)

theorem form_sub (F T : Ty) :
    ∀ φ as b, formTy φ as b → formTy φ (fun j => Ty.sub F T (as j)) (Ty.sub F T b)
  | .blit _, _, _, h => by rcases h with rfl | rfl <;> simp [formTy, Ty.sub]
  | .compl, _, _, ⟨h0, h1⟩ => by simp only [formTy, h0, h1]; exact ⟨rfl, rfl⟩
  | .beq, _, _, ⟨h0, h1, h2⟩ => by simp only [formTy, h0, h1, h2]; exact ⟨rfl, rfl, rfl⟩
  | .slit _, _, b, h => by change b = Ty.size at h; subst h; rfl
  | .lt, _, _, ⟨h0, h1, h2⟩ => by simp only [formTy, h0, h1, h2]; exact ⟨rfl, rfl, rfl⟩
  | .inc, _, _, ⟨h0, h1⟩ => by simp only [formTy, h0, h1]; exact ⟨rfl, rfl⟩
  | .agg 0, _, _, h => by simp only [formTy] at h ⊢; rw [h]; rfl
  | .agg 2, _, _, h => by simp only [formTy] at h ⊢; rw [h]; rfl
  | .agg (_ + 3), _, _, h => h.elim
  | .agg 1, _, _, h => h.elim
  | .get _, _, _, ⟨s, t, h0, hi⟩ => by
    refine ⟨Ty.sub F T s, Ty.sub F T t, by simp only [h0]; rfl, ?_⟩
    rcases hi with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
    · exact Or.inl ⟨rfl, rfl⟩
    · exact Or.inr ⟨rfl, rfl⟩
  | .ulit _, _, _, h => h.elim
  | .ueq, _, _, h => h.elim
  | .umod, _, _, h => h.elim

/-- **Putting `F` and `T` for the archetypes is a renaming that the judgement
respects.**  Its map on types is defined on their structure, so it passes
through `pair`: the form clause holds of aggregate and member access at every
pair because the renamed pair is the pair of the renamed components. -/
def subR (F T : Ty) : Generic.Ren tys E where
  ty := Ty.sub F T
  ch := chR F T
  form := form_sub F T
  truth := rfl
  count := rfl
  dom f c i := by
    rcases f with _ | f
    · show (if i = 0 then _ else _) = Ty.sub F T (if i = 0 then _ else _); split <;> rfl
    · show bothS.dom _ i = Ty.sub F T (bothS.dom c i)
      by_cases h0 : i = 0 <;> by_cases h1 : i = 1 <;> simp [bothS, h0, h1, Ty.sub, chR]
  cod f c := by rcases f with _ | f <;> rfl
  names f c := by
    rcases f with _ | f
    · rfl
    · show names _ = Generic.rename (Ty.sub F T) (names c)
      simp only [names, Generic.rename, Types.Names.mk.injEq]
      constructor
      · funext r k i; by_cases hr : r = 0 ∧ k = 2 <;> by_cases hi : i = 0 <;> simp [hr, hi, chR, Ty.sub]
      · funext r k; by_cases hr : r = 0 ∧ k = 2 <;> simp [hr, chR, Ty.sub]

/-! ## `both`, checked at the archetype -/

/-- `p = Pair<T>{f(p.a), f(p.b)};`, with `f` (0), `p` (1), `n` (2), `i` (3);
`f(a)` is field 0 of the record, at the object and the argument. -/
def stepB : Stmt sig 4 :=
  .assign 1 (aggT (k := 2) (two (.field 0 2 (two (.param 0) (getT 0 (.param 1))))
    (.field 0 2 (two (.param 0) (getT 1 (.param 1))))))

/-- The body of `both`: the counted loop with `p` its one accumulator, then
`return p;`. -/
def bothBody : Stmt sig 3 := .seq (Typed.cfor K (fun j => Fin.elim0 j) 2 stepB) (.ret (.param 1))

def bothT : Fn sig := ⟨3, bothBody⟩

/-- The program: `bit_not<byte>`'s call operator, then `both`. -/
def dsP : List (Fn sig) := [lift Record.bitNotD, bothT]

/-- `f` is `const`; `p` and `n` are modifiable. -/
def μb : Nat → Nat → Bool := fun _ i => i != 0

/-- **The check at the definition**: the body of `both` is well typed at the
archetypes.  The accumulator has the type `pair archT archT`, which has no
value; the aggregate and the two member accesses are typed at it, and `f` is
applied only through the record. -/
theorem both_arch : StTy tys K (hasTy tys E (names arch)) (Ty.pair .archT .archT)
    (fun i : Fin 3 => (E 1).dom arch i.val) (fun i => μb 1 i.val) bothBody := by
  have hget : ∀ i : Nat, i = 0 ∨ i = 1 →
      Types.HasTy tys E (names arch) (Typed.ext (fun i : Fin 3 => (E 1).dom arch i.val) tys.count)
        (getT i (.param 1)) Ty.archT := fun i hi =>
    .form (as := fun _ => Ty.pair .archT .archT) ⟨_, _, rfl, by rcases hi with rfl | rfl <;> simp⟩
      (fun _ => .param 1)
  have hfield : ∀ i : Nat, i = 0 ∨ i = 1 →
      Types.HasTy tys E (names arch) (Typed.ext (fun i : Fin 3 => (E 1).dom arch i.val) tys.count)
        (.field 0 2 (two (.param 0) (getT i (.param 1)))) Ty.archT := fun i hi =>
    .field (fun j => by
      unfold two; split
      · rename_i h; simp only [names, h, and_self, ite_true]; exact .param 0
      · rename_i h; simp only [names, h, and_self, ite_true, ite_false]; exact hget i hi)
  have hagg : Types.HasTy tys E (names arch) (Typed.ext (fun i : Fin 3 => (E 1).dom arch i.val) tys.count)
      (aggT (k := 2) (two (.field 0 2 (two (.param 0) (getT 0 (.param 1))))
        (.field 0 2 (two (.param 0) (getT 1 (.param 1)))))) (Ty.pair .archT .archT) :=
by
    refine .form (as := fun _ => Ty.archT) ?_ (fun j => ?_)
    · show Ty.pair .archT .archT = Ty.pair .archT .archT; rfl
    · unfold two; split
      · exact hfield 0 (Or.inl rfl)
      · exact hfield 1 (Or.inr rfl)
  exact .seq (.loop _ 2 rfl (.assign 1 rfl hagg)
    (show (1 : Fin 4) ≠ Fin.last 3 by decide) (show (1 : Fin 4) ≠ (2 : Fin 3).castSucc by decide))
    (.ret (.param 1))

/-- The archetype's choice at each place. -/
def aCh : ∀ g, (E g).Choice
  | 0 => ()
  | _ + 1 => arch

/-- The renaming that takes the archetype's choice to `c`. -/
def ρ : ∀ g, (E g).Choice → Generic.Ren tys E
  | 0 => fun _ => subR .archF .archT
  | _ + 1 => fun c => subR c.1 c.2

theorem hρ : ∀ g c, (ρ g c).ch g (aCh g) = c
  | 0, () => rfl
  | _ + 1, _ => rfl

/-- **Typed at every choice**: the whole program passes the check, from the
archetypes alone (`Typed.WTF_of_arch`). -/
theorem both_WTF : WTF tys K E μb dsP := by
  refine WTF_of_arch dsP aCh ρ hρ (fun g D hD => ?_)
  rcases g with _ | _ | g
  · simp only [dsP, List.getElem?_cons_zero, Option.some.injEq] at hD; subst hD
    exact .ret (.form (as := fun _ => Ty.byte) ⟨rfl, rfl⟩ (fun _ => .param ⟨1, by decide⟩))
  · simp only [dsP, List.getElem?_cons_succ, List.getElem?_cons_zero, Option.some.injEq] at hD
    subst hD; exact both_arch
  · simp [dsP] at hD

/-- `both` at every choice `c` of `(F, T)`, by renaming. -/
theorem both_typed (c : Ty × Ty) : StTy tys K (hasTy tys E (names c)) (Ty.pair c.2 c.2)
    (fun i : Fin 3 => (E 1).dom c i.val) (fun i => μb 1 i.val) bothBody :=
  st_of_arch (g := 1) (a := arch) (subR c.1 c.2) rfl both_arch

/-! ## No way round Rule 2 -/

/-- **Only aggregate and member access see an archetype.**  A form typed at
parts or a result whose type mentions an archetype, directly or inside a pair,
is aggregate initialisation or member access. -/
theorem only_struct {φ : Form} {as : Fin (sig.arity φ) → Ty} {b : Ty} (h : formTy φ as b)
    (hm : (∃ j, Mentions (as j)) ∨ Mentions b) : (∃ k, φ = .agg k) ∨ ∃ i, φ = .get i := by
  have one : ∀ j : Fin 1, j = ⟨0, by decide⟩ := fun j => Fin.ext (by omega)
  have two' : ∀ j : Fin 2, j = ⟨0, by decide⟩ ∨ j = ⟨1, by decide⟩ := fun ⟨j, hj⟩ => by
    rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl
    · exact Or.inl rfl
    · exact Or.inr rfl
  cases φ with
  | agg k => exact Or.inl ⟨k, rfl⟩
  | get i => exact Or.inr ⟨i, rfl⟩
  | blit _ => rcases hm with ⟨j, _⟩ | hm; exact j.elim0; rcases h with rfl | rfl <;> exact hm.elim
  | slit _ => rcases hm with ⟨j, _⟩ | hm; exact j.elim0; simp only [formTy] at h; subst h; exact hm.elim
  | compl =>
    obtain ⟨h0, h1⟩ := h
    rcases hm with ⟨j, hm⟩ | hm
    · have e : as j = Ty.byte := by rw [one j]; exact h0
      rw [e] at hm; exact hm.elim
    · subst h1; exact hm.elim
  | inc =>
    obtain ⟨h0, h1⟩ := h
    rcases hm with ⟨j, hm⟩ | hm
    · have e : as j = Ty.size := by rw [one j]; exact h0
      rw [e] at hm; exact hm.elim
    · subst h1; exact hm.elim
  | beq =>
    obtain ⟨h0, h1, h2⟩ := h
    rcases hm with ⟨j, hm⟩ | hm
    · have e : as j = as ⟨0, by decide⟩ ∨ as j = as ⟨1, by decide⟩ := by
        rcases two' j with rfl | rfl
        · exact Or.inl rfl
        · exact Or.inr rfl
      rcases e with e | e
      · rw [e, show as ⟨0, by decide⟩ = _ from h0] at hm; exact hm.elim
      · rw [e, show as ⟨1, by decide⟩ = _ from h1] at hm; exact hm.elim
    · subst h2; exact hm.elim
  | lt =>
    obtain ⟨h0, h1, h2⟩ := h
    rcases hm with ⟨j, hm⟩ | hm
    · have e : as j = as ⟨0, by decide⟩ ∨ as j = as ⟨1, by decide⟩ := by
        rcases two' j with rfl | rfl
        · exact Or.inl rfl
        · exact Or.inr rfl
      rcases e with e | e
      · rw [e, show as ⟨0, by decide⟩ = _ from h0] at hm; exact hm.elim
      · rw [e, show as ⟨1, by decide⟩ = _ from h1] at hm; exact hm.elim
    · subst h2; exact hm.elim
  | ulit _ => exact h.elim
  | ueq => exact h.elim
  | umod => exact h.elim

theorem form_inv {N : Types.Names tys.Ty} {p : Nat} {Γ : Fin p → tys.Ty} {φ : Form}
    {args : Fin (sig.arity φ) → Tree sig p} {τ : tys.Ty} (h : Types.HasTy tys E N Γ (.form φ args) τ) :
    ∃ as : Fin (sig.arity φ) → Ty, formTy φ as τ ∧ ∀ j, Types.HasTy tys E N Γ (args j) (as j) := by
  generalize ht : Tree.form (S := sig) φ args = t at h
  cases h <;> cases ht; exact ⟨_, ‹_›, ‹_›⟩

theorem param_inv {N : Types.Names tys.Ty} {p : Nat} {Γ : Fin p → tys.Ty} {i : Fin p} {τ : tys.Ty}
    (h : Types.HasTy tys E N Γ (.param i) τ) : τ = Γ i := by
  generalize ht : Tree.param (S := sig) i = t at h
  cases h <;> cases ht; rfl

/-- **`~p.a` is not typed at the archetype**: with `p` of type `Pair<T>` and
no record naming `~`, the complement of a component is refused, though the
component itself is typed (`both_arch`). -/
theorem compl_get_arch (N : Types.Names Ty) (τ : Ty) :
    ¬ Types.HasTy tys E N (fun i : Fin 3 => (E 1).dom arch i.val)
      (.form (S := sig) .compl (fun _ => getT 0 (.param 1))) τ := by
  intro h
  obtain ⟨as, ⟨h0, _⟩, ha⟩ := form_inv h
  have hb := ha ⟨0, by decide⟩
  rw [h0] at hb
  obtain ⟨bs, ⟨s, t, hs, hi⟩, hp⟩ := form_inv hb
  have e := param_inv (hp ⟨0, Nat.one_pos⟩)
  rw [hs] at e
  change Ty.pair s t = Ty.pair .archT .archT at e
  cases e
  rcases hi with ⟨_, h⟩ | ⟨h, _⟩
  · cases h
  · cases h

/-! ## On the machine -/

def dsTP : List (Defn sig) := [Record.bitNotD]

/-- The call operator takes its object and its argument by reference to
const; `both` takes every parameter by value. -/
def modesP : Modes := fun f _ => if f = 0 then .cref else .val

theorem hpreP : ∀ (i : Nat) (d : Defn sig), dsTP[i]? = some d → dsP[i]? = some (lift d) := by
  intro i d h; rcases i with _ | i
  · simp [dsTP] at h; subst h; rfl
  · simp [dsTP] at h

theorem hclP : ∀ (i : Nat) (d : Defn sig), dsTP[i]? = some d → Closed (· < dsTP.length) d.body := by
  intro i d h; rcases i with _ | i
  · simp [dsTP] at h; subst h; exact fun _ => trivial
  · simp [dsTP] at h

/-- The instance's step, `f(a)` a call of the call operator `g`. -/
def stepI (g : Nat) : Tree sig 4 :=
  aggT (k := 2) (two (objCall g (.param 0) (getT 0 (.param 1))) (objCall g (.param 0) (getT 1 (.param 1))))

def bodyE (e : Tree sig 4) : Stmt sig 3 :=
  .seq (forD (slitT 0) condT (.assign 3 incT) (.assign 1 e)) (.ret (.param 1))

def loopE (e : Tree sig 4) : Stmt sig 4 := .loop condT (.seq (.assign 1 e) (.assign 3 incT))

/-- The instance of `both` at the record whose `f(a)` is a call of `g`. -/
theorem inst_both (g : Nat) : bothBody.inst (rec g) = bodyE (stepI g) := by
  simp only [bothBody, bodyE, stepB, stepI, Typed.cfor, K, forD, Stmt.inst, Tree.inst, objCall,
    getT, aggT, condT, incT, slitT]
  congr <;> funext j
  · exact j.elim0
  · unfold two; split <;> rfl
  · unfold two; split <;>
    (simp only [Tree.inst, rec, and_self, dite_true, Tree.subst]; congr; funext k; split <;> rfl)

section Run

variable {M : Modes} {P : List (Fn sig)} {α : Type} {enc : α → Val} {f : α → α} {fv : Val} {e : Tree sig 4}

/-- What the loop asks of its step `e`: where `f` is `fv` and `p` holds an
`α`, the step runs to the next one and leaves the store. -/
def StepRuns (M : Modes) (P : List (Fn sig)) (enc : α → Val) (f : α → α) (fv : Val) (e : Tree sig 4) :
    Prop :=
  ∀ (G : Frame 4) (τ : Store St) (η : Fin 4 → Val) (a : α), Holds G.loc τ η → η 0 = fv → η 1 = enc a →
    X St M P G τ (.ex e) (.val (enc (f a))) τ

/-- `Record.loop_runs` with any step: the loop runs to the end of the count. -/
theorem loop_runs (Hs : StepRuns M P enc f fv e) (G : Frame 4) (b : Nat)
    (hG : ∀ j : Fin 4, G.loc j = b + j.val) (hw1 : G.wr 1 = true) (hw3 : G.wr 3 = true) (hb : G.base ≤ b)
    (N : BitVec 64) (a0 : α) :
    ∀ r i (τ : Store St), i + r = N.toNat → Record.Inv fv b τ (Val.size N) (enc (Gcd.times f a0 i)) i →
      ∃ τ', X St M P G τ (.st (loopE e)) .fell τ' ∧ τ'[b + 1]? = some (enc (Gcd.times f a0 N.toNat)) := by
  have g1 : G.loc 1 = b + 1 := hG 1
  have g3 : G.loc 3 = b + 3 := hG 3
  intro r
  induction r with
  | zero =>
    intro i τ hi h
    refine ⟨τ, .loop_f (Record.cond_run hG h (by omega)) (by simp; omega), ?_⟩
    rw [← (show i = N.toNat by omega)]; exact h.2.1
  | succ r ih =>
    intro i τ hi h
    have hl1 : b + 1 < τ.length := (List.getElem?_eq_some_iff.mp h.2.1).1
    have hl3 : b + 3 < τ.length := (List.getElem?_eq_some_iff.mp h.2.2.2).1
    have re := Hs G τ _ (Gcd.times f a0 i) (Record.inv_holds hG h) rfl rfl
    let τ₁ := τ.set (G.loc 1) (enc (f (Gcd.times f a0 i)))
    have h₁ : τ₁[G.loc 3]? = some (St.index i) := by
      simp only [τ₁, g1, g3]; rw [List.getElem?_set_ne (by omega)]; exact h.2.2.2
    have ri : X St M P G τ₁ (.ex incT) (.val (St.index (i + 1))) τ₁ :=
      .form (vs := fun _ => St.index i) (fun _ => τ₁) rfl (fun _ => .read 3 h₁)
        (by show some (Val.size (BitVec.ofNat 64 i + 1)) = some (Val.size (BitVec.ofNat 64 (i + 1)))
            rw [Record.inc_index])
    have h' : Record.Inv fv b (τ₁.set (G.loc 3) (St.index (i + 1))) (Val.size N) (enc (Gcd.times f a0 (i + 1)))
        (i + 1) := by
      simp only [τ₁, g1, g3, Record.Inv]
      refine ⟨?_, ?_, ?_, ?_⟩
      · rw [List.getElem?_set_ne (by omega), List.getElem?_set_ne (by omega)]; exact h.1
      · rw [List.getElem?_set_ne (by omega), List.getElem?_set_self hl1, Gcd.times_succ']
      · rw [List.getElem?_set_ne (by omega), List.getElem?_set_ne (by omega)]; exact h.2.2.1
      · rw [List.getElem?_set_self (by rw [List.length_set]; exact hl3)]
    obtain ⟨τ', rl, hv⟩ := ih (i + 1) _ (by omega) h'
    exact ⟨τ', .loop_t (Record.cond_run hG h (by omega)) (by simp; omega)
      (.seq_fell (.assign re hw1 (by rw [g1]; omega)) (.assign ri hw3 (by rw [g3]; omega))) rl, hv⟩

/-- `Record.body_runs` with any step. -/
theorem body_runs (Hs : StepRuns M P enc f fv e) (F : Frame 3) (b : Nat) (σ : Store St)
    (hF : ∀ j : Fin 3, F.loc j = b + j.val) (hlen : σ.length = b + 3) (hw : ∀ j, F.wr j = true)
    (hb : F.base ≤ b) (N : BitVec 64) (a0 : α) (h0 : σ[b]? = some fv) (h1 : σ[b + 1]? = some (enc a0))
    (h2 : σ[b + 2]? = some (Val.size N)) :
    ∃ σ', X St M P F σ (.st (bodyE e)) (.ret (enc (Gcd.times f a0 N.toNat))) σ' := by
  have rz : X St M P F σ (.ex (slitT 0)) (.val (St.index 0)) σ :=
    .form (vs := fun j => Fin.elim0 j) (fun _ => σ) rfl (fun j => Fin.elim0 j) rfl
  have hG : ∀ j : Fin 4, (F.push σ.length).loc j = b + j.val := by
    intro ⟨j, hj⟩; simp only [Frame.push]; split
    · rename_i h; exact hF ⟨j, h⟩
    · show σ.length = b + j; omega
  have hI : Record.Inv fv b (σ ++ [St.index 0]) (Val.size N) (enc (Gcd.times f a0 0)) 0 := by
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

/-- **`both` on the machine**, at any function object whose call is the step
`f` on each component: the use has the value `f` applied `N` times, and leaves
the store. -/
theorem both_use {g : Nat} (Hs : StepRuns M P enc f fv (stepI g)) {t : Nat} (hT : P[t]? = some bothT)
    (hM : ∀ j, M t j = .val) {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 3 → Tree sig n)
    (a0 : α) (N : BitVec 64)
    (ha : ∀ j, X St M P F σ (.ex (args j)) (.val (three fv (enc a0) (Val.size N) j)) σ) :
    X St M P F σ (.ex (.use t 3 (rec g) args)) (.val (enc (Gcd.times f a0 N.toNat))) σ := by
  have hbs : bindings M t F.loc args = fun _ => none := by
    funext j; simp [bindings, binding, hM]
  have hget := alloc_get (bindings M t F.loc args) (three fv (enc a0) (Val.size N)) σ
    (fun j l hl => by rw [hbs] at hl; cases hl)
  have hloc : ∀ j, (alloc (bindings M t F.loc args) (three fv (enc a0) (Val.size N)) σ).2 j =
      σ.length + j.val := by
    rw [hbs]; exact alloc_none _ _
  have hlen : (alloc (bindings M t F.loc args) (three fv (enc a0) (Val.size N)) σ).1.length =
      σ.length + 3 := by
    rw [hbs]; exact Record.alloc_none_length _ _
  obtain ⟨σ', rb⟩ := body_runs Hs (callee M t F args (three fv (enc a0) (Val.size N)) σ
      (rfl : bothT.params = 3))
    σ.length _ (fun j => hloc _) hlen (fun j => by simp [hM, byVal]) (Nat.le_refl _) N a0
    (by simpa [hloc, three] using hget 0) (by simpa [hloc, three] using hget 1)
    (by simpa [hloc, three] using hget 2)
  rw [← inst_both] at rb
  have r := X.use (fs := rec g) (fun _ => σ) rfl ha hT rfl rb
  rwa [call_store r] at r

end Run

/-! ## At `bit_not<byte>` -/

/-- A `Pair<byte>`, as an object: the tuple of its two bytes. -/
def encB (p : BitVec 8 × BitVec 8) : Val := .tuple [.byte p.1, .byte p.2]

def fB (p : BitVec 8 × BitVec 8) : BitVec 8 × BitVec 8 := (Machine.compl p.1, Machine.compl p.2)

theorem times_fB (x y : BitVec 8) (n : Nat) :
    Gcd.times fB (x, y) n = (Gcd.times Machine.compl x n, Gcd.times Machine.compl y n) := by
  induction n generalizing x y with
  | zero => rfl
  | succ n ih => exact ih _ _

theorem call_bit {η : Fin 4 → Val} {t : Tree sig 4} {a : BitVec 8} (h0 : η 0 = Val.tuple [])
    (ht : Record.ev St η t = some (Val.byte a)) :
    Eval St own dsTP η (objCall 0 (.param 0) t) (Val.byte (Machine.compl a)) := by
  refine .call (vs := two (Val.tuple []) (Val.byte a)) (fun j => ?_) rfl rfl
    (Record.ev_sound _ _ (Record.bitNot_ev _ a rfl))
  unfold two; split
  · rw [← h0]; exact .param 0
  · exact Record.ev_sound _ _ ht

theorem closed_stepI : Closed (· < dsTP.length) (stepI 0) := by
  have hg : ∀ i, Closed (· < dsTP.length) (getT (n := 4) i (.param 1)) := fun _ _ => trivial
  have ho : ∀ i, Closed (· < dsTP.length) (objCall 0 (.param 0) (getT (n := 4) i (.param 1))) :=
    fun i => ⟨by decide, Record.closed_two trivial (hg i)⟩
  exact Record.closed_two (ho 0) (ho 1)

/-- `bit_not<byte>{}`'s call, on each component: a `Pair<byte>` to the pair of
the complements. -/
theorem step_bit : StepRuns modesP dsP encB fB (.tuple []) (stepI 0) := by
  intro G τ η a hη h0 h1
  have e : Eval St own dsTP η (stepI 0) (encB (fB a)) := by
    refine .form (vs := two (Val.byte (Machine.compl a.1)) (Val.byte (Machine.compl a.2))) (fun j => ?_) ?_
    · by_cases hj : j.val = 0
      · simp only [two, hj, ite_true]
        refine call_bit h0 ?_; simp [Record.ev, getT, Record.optFn, h1, encB, sig]
      · simp only [two, hj, ite_false]
        refine call_bit h0 ?_; simp [Record.ev, getT, Record.optFn, h1, encB, sig]
    · show some (Val.tuple (List.ofFn _)) = some (Val.tuple [_, _]); rfl
  exact x_of_eval hpreP hclP closed_stepI e G τ hη

/-- **`both` at `bit_not<byte>`, on the machine**: for all bytes `x`, `y` and
every count `N`, `both(bit_not<byte>{}, Pair<byte>{x, y}, N)` has the pair of
the `N`-fold complements, and leaves the store. -/
theorem both_run (x y : BitVec 8) (N : BitVec 64) {n : Nat} (F : Frame n) (σ : Store St)
    (args : Fin 3 → Tree sig n)
    (ha : ∀ j, X St modesP dsP F σ (.ex (args j)) (.val (three (.tuple []) (encB (x, y)) (.size N) j)) σ) :
    X St modesP dsP F σ (.ex (.use 1 3 (rec 0) args))
      (.val (.tuple [.byte (Gcd.times Machine.compl x N.toNat), .byte (Gcd.times Machine.compl y N.toNat)]))
      σ := by
  have r := both_use step_bit (t := 1) rfl (fun j => by simp [modesP]) F σ args (x, y) N ha
  rwa [times_fB] at r

/-- `both(bit_not<byte>{}, Pair<byte>{0_b, 5_b}, 3uz).a == 0xFF_b`. -/
def bothTest : Tree sig 0 :=
  .form (S := sig) .beq (two (getT 0 (.use 1 3 (rec 0)
    (three Record.unit (aggT (k := 2) (two (blitT 0) (blitT 5))) (slitT 3)))) (blitT 0xFF))

/-- **The `static_assert`.**  The machine runs it to true, from the empty store
to the empty store. -/
theorem both_test : X St modesP dsP Record.F0 [] (.ex bothTest) (.val (.truth true)) [] := by
  have hσ : Holds Record.F0.loc ([] : Store St) (Fin.elim0 : Fin 0 → Val) := fun i => i.elim0
  have lit : ∀ {t : Tree sig 0} {v : Val}, Closed (· < dsTP.length) t → Record.ev St Fin.elim0 t = some v →
      X St modesP dsP Record.F0 [] (.ex t) (.val v) [] :=
    fun hc he => x_of_eval hpreP hclP hc (Record.ev_sound (pk := own) _ _ he) _ _ hσ
  have ru := both_run 0 5 (BitVec.ofNat 64 3) Record.F0 []
    (three Record.unit (aggT (k := 2) (two (blitT 0) (blitT 5))) (slitT 3)) (fun j => match j with
    | ⟨0, _⟩ => lit Record.closed_unit rfl
    | ⟨1, _⟩ => lit (t := aggT (k := 2) (two (blitT 0) (blitT 5)))
        (Record.closed_two (Record.closed_blit 0) (Record.closed_blit 5)) rfl
    | ⟨2, _⟩ => lit (Record.closed_slit 3) rfl)
  have h3 : Gcd.times Machine.compl (0 : BitVec 8) (BitVec.ofNat 64 3).toNat = 0xFF := by decide
  rw [h3] at ru
  have rg : X St modesP dsP Record.F0 [] (.ex (getT 0 (.use 1 3 (rec 0)
      (three Record.unit (aggT (k := 2) (two (blitT 0) (blitT 5))) (slitT 3))))) (.val (.byte 0xFF)) [] :=
    X.form (vs := fun _ => _) (fun _ => []) rfl (fun _ => ru) rfl
  exact .form (vs := two (Val.byte 0xFF) (Val.byte 0xFF)) (fun _ => []) rfl
    (fun j => by
      by_cases hj : j.val = 0
      · simp only [two, hj, ite_true]; exact rg
      · simp only [two, hj, ite_false]; exact lit (Record.closed_blit 0xFF) rfl) (by simp [two])

/-! ## The corollary at every choice -/

theorem ft_slit (k : Nat) : FormTot tys (Form.slit k) := by
  intro _ b hb _ _; change b = Ty.size at hb; subst hb; exact ⟨_, rfl, _, rfl⟩

theorem ft_lt : FormTot tys Form.lt := by
  intro as b hf vs hvs
  change formTy .lt as b at hf
  obtain ⟨h0, h1, rfl⟩ := hf
  have m0 := hvs ⟨0, by decide⟩; have m1 := hvs ⟨1, by decide⟩
  rw [h0] at m0; rw [h1] at m1
  obtain ⟨x, hx⟩ := m0; obtain ⟨y, hy⟩ := m1
  exact ⟨.truth (decide (x.toNat < y.toNat)), by simp only [hx, hy], _, rfl⟩

theorem ft_inc : FormTot tys Form.inc := by
  intro as b hf vs hvs
  change formTy .inc as b at hf
  obtain ⟨h0, rfl⟩ := hf
  have m0 := hvs ⟨0, by decide⟩; rw [h0] at m0
  obtain ⟨x, hx⟩ := m0
  exact ⟨.size (x + 1), by simp only [hx], _, rfl⟩

/-- `Pair<T>{a, b}` has a value of its type at all parts of their types. -/
theorem ft_agg : FormTot tys (Form.agg 2) := by
  intro as b hf vs hvs
  change b = Ty.pair (as ⟨0, by decide⟩) (as ⟨1, by decide⟩) at hf
  subst hf
  exact ⟨.tuple [vs ⟨0, by decide⟩, vs ⟨1, by decide⟩], rfl, _, _, rfl, hvs _, hvs _⟩

/-- `p.a` and `p.b` have a value of their types at every value of a pair type. -/
theorem ft_get (i : Nat) : FormTot tys (Form.get i) := by
  intro as b hf vs hvs
  obtain ⟨s, t, h0, hi⟩ := (hf : formTy (.get i) as b)
  have m0 := hvs ⟨0, Nat.one_pos⟩
  rw [h0] at m0
  obtain ⟨a, c, hv, ha, hc⟩ := (m0 : mem (.pair s t) _)
  rcases hi with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
  · exact ⟨a, by show (match vs ⟨0, Nat.one_pos⟩ with | .tuple l => l[0]? | _ => none) = _; rw [hv]; rfl, ha⟩
  · exact ⟨c, by show (match vs ⟨0, Nat.one_pos⟩ with | .tuple l => l[1]? | _ => none) = _; rw [hv]; rfl, hc⟩

theorem plain_both (g : Nat) :
    allT (fun _ t => Plain (FormTot tys) (fun f k => f = g ∧ k = 2) t) (bodyE (stepI g)) := by
  have two_plain : ∀ {q : Nat} (a b : Fin 4), ∀ j : Fin q,
      Plain (FormTot tys) (fun f k => f = g ∧ k = 2) (two (Tree.param (S := sig) a) (.param b) j) :=
    fun _ _ j => by unfold two; split <;> trivial
  have obj : ∀ i, Plain (FormTot tys) (fun f k => f = g ∧ k = 2)
      (objCall g (.param 0) (getT (n := 4) i (.param 1))) := fun i =>
    ⟨⟨rfl, rfl⟩, fun j => by
      unfold two; split
      · trivial
      · exact ⟨ft_get i, fun _ => trivial⟩⟩
  simp only [bodyE, forD, allT]
  refine ⟨⟨⟨ft_slit 0, fun j => j.elim0⟩, ⟨ft_lt, two_plain 3 2⟩, ⟨ft_agg, fun j => ?_⟩,
    ⟨ft_inc, fun _ => trivial⟩⟩, trivial⟩
  unfold two; split
  · exact obj 0
  · exact obj 1

/-- **R2 for `both`**, in the shape of `Typed.times_defined`: at a choice `c`
of `(F, T)`, where the record's `f(a)` is a call of `g` at the types `c` names
and that call keeps its types, (i) the instance is well typed, and (ii) a use
of `both` at arguments of the types `F`, `Pair<T>` and `size_t` has exactly one
value on the machine, of type `Pair<T>`, and leaves the store. -/
theorem both_defined (c : Ty × Ty) (g : Nat) (c' : (E g).Choice)
    (hdom : ∀ j : Fin 2, (E g).dom c' j.val = (names c).dom 0 2 j.val) (hcod : (E g).cod c' = c.2)
    (Hg : CallSem tys E modesP dsP g 2) (N' : Types.Names Ty)
    {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 3 → Tree sig n) (vs : Fin 3 → Val)
    (ra : ∀ j, X St modesP dsP F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 1).dom c j.val) (vs j)) :
    StTy tys K (hasTy tys E N') (Ty.pair c.2 c.2) (fun i : Fin 3 => (E 1).dom c i.val)
      (fun i => μb 1 i.val) (bothBody.inst (rec g)) ∧
    ∃ v, X St modesP dsP F σ (.ex (.use 1 3 (rec g) args)) (.val v) σ ∧ tys.mem (Ty.pair c.2 c.2) v ∧
      ∀ v' σ', X St modesP dsP F σ (.ex (.use 1 3 (rec g) args)) (.val v') σ' → v' = v ∧ σ' = σ := by
  have hfs : ∀ r m, Types.HasTy tys E N' (fun i : Fin m => (names c).dom r m i.val) (rec g r m)
      ((names c).cod r m) := by
    intro r m
    by_cases h : r = 0 ∧ m = 2
    · obtain ⟨rfl, rfl⟩ := h
      rw [show (names c).cod 0 2 = (E g).cod c' from hcod.symm]
      refine .call c' (fun j => ?_)
      rw [hdom j]; exact .param _
    · simp only [rec, names, h, dite_false, ite_false]
      exact .form (as := fun j => j.elim0) (Or.inr rfl) (fun j => j.elim0)
  have hT := st_inst (rec g) hfs (both_typed c)
  refine ⟨hT, ?_⟩
  have hS := st_mono (J' := Sem tys modesP dsP)
    (fun _ t => Plain (FormTot tys) (fun f k => f = g ∧ k = 2) t)
    (fun _ _ t _ hj hp => sem_plain tys E (fun _ h => h)
      (fun f k (h : f = g ∧ k = 2) => h.1 ▸ h.2 ▸ Hg) N' t hp _ _ hj)
    hT (by rw [inst_both]; exact plain_both g)
  exact use_total KOK (f := 1) (D := bothT) rfl rfl (fun j => by simp [modesP]) hS
    (show rets (bothBody.inst (rec g)) by rw [inst_both]; simp [bodyE, rets]) F σ args vs ra hm

/-- `bit_not<byte>{}`'s call operator keeps its types: a byte to a byte. -/
theorem bitNot_sem : CallSem tys E modesP dsP 0 2 := by
  intro _ n F σ args vs ra hm
  obtain ⟨x, hx⟩ := (hm 1 : mem .byte (vs 1))
  have hH := Generic.callee_holds (M := modesP) (ds := dsP) 0 ra (rfl : (lift Record.bitNotD).params = 2)
  have rb := x_of_eval (M := modesP) hpreP hclP (t := Record.bitNotD.body) (fun _ => trivial)
    (Record.ev_sound (pk := own) _ _ (Record.bitNot_ev _ x hx)) _ _ hH
  have r := X.call (f := 0) (D := lift Record.bitNotD) (fun _ => σ) rfl ra rfl rfl (.ret rb)
  rw [call_store r] at r
  exact ⟨_, r, _, rfl⟩

/-- `both` at `F := bit_not<byte>`, `T := byte`: one value, a `Pair<byte>`. -/
theorem both_bitnot {n : Nat} (F : Frame n) (σ : Store St) (args : Fin 3 → Tree sig n)
    (vs : Fin 3 → Val) (ra : ∀ j, X St modesP dsP F σ (.ex (args j)) (.val (vs j)) σ)
    (hm : ∀ j : Fin 3, tys.mem ((E 1).dom (.bitnot, .byte) j.val) (vs j)) :
    ∃ v, X St modesP dsP F σ (.ex (.use 1 3 (rec 0) args)) (.val v) σ ∧ mem (.pair .byte .byte) v ∧
      ∀ v' σ', X St modesP dsP F σ (.ex (.use 1 3 (rec 0) args)) (.val v') σ' → v' = v ∧ σ' = σ :=
  (both_defined (.bitnot, .byte) 0 () (fun ⟨j, hj⟩ => by rcases (by omega : j = 0 ∨ j = 1) with rfl | rfl <;> rfl)
    rfl bitNot_sem (names arch) F σ args vs ra hm).2

end Jlt.Poly
