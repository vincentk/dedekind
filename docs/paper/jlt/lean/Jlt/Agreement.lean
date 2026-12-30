import Jlt.Instances

/-!
# Agreement: `execute_FJlt = eval ∘ ⟦·⟧`

Theorem `thm:fjlt:agreement` of the paper (`sections/2-fjlt.tex`), for the
calculus of `Jlt.Featherweight`.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## The target

The untyped image of System F with constants: λ over several variables at
once, Λ and its application without types (types are erased: the target's
evaluation does not read them), tuples and projections, `if`, the constants
and operators of the atoms, and iteration.  Variables are the variables of
FJlt (`loc`), the definitions of the program by their place (`glob`), and the
records of the constraints of a template by their place (`req`). -/

inductive TVar where
  | loc : Name → TVar
  | glob : Nat → TVar
  | req : Nat → TVar
deriving DecidableEq

inductive Tm (S : Atoms) where
  | var : TVar → Tm S
  | const : S.V → Tm S
  /-- `λ x̄. t` -/
  | lam : List TVar → Tm S → Tm S
  /-- `t ū` -/
  | app : Tm S → List (Tm S) → Tm S
  /-- `Λ ᾱ. t`, the types erased. -/
  | tlam : Tm S → Tm S
  /-- `t [σ̄]`, the types erased. -/
  | tapp : Tm S → Tm S
  | tuple : List (Tm S) → Tm S
  /-- `t.k`, counted from 0. -/
  | proj : Nat → Tm S → Tm S
  | ite : Tm S → Tm S → Tm S → Tm S
  | un : S.USym → Tm S → Tm S
  | bin : S.BSym → Tm S → Tm S → Tm S
  | pbin : S.PSym → Tm S → Tm S → Tm S
  | cast : S.A → Tm S → Tm S
  /-- `iter n a f`: `f` applied `n` times, to the counter and the value. -/
  | iter : Tm S → Tm S → Tm S → Tm S

/-- The values of the target: constants, tuples, and the closures of λ and Λ. -/
inductive TVal (S : Atoms) where
  | const : S.V → TVal S
  | tuple : List (TVal S) → TVal S
  | clo : List (TVar × TVal S) → List TVar → Tm S → TVal S
  | tclo : List (TVar × TVal S) → Tm S → TVal S

abbrev TEnv (S : Atoms) := List (TVar × TVal S)

/-- Each term of a list evaluates to the value at its place. -/
inductive EvL (ev : TEnv S → Tm S → TVal S → Prop) (ρ : TEnv S) : List (Tm S) → List (TVal S) → Prop
  | nil : EvL ev ρ [] []
  | cons {t : Tm S} {ts : List (Tm S)} {w : TVal S} {ws : List (TVal S)} :
      ev ρ t w → EvL ev ρ ts ws → EvL ev ρ (t :: ts) (w :: ws)

/-- Applying a value: a closure of `λ x̄. b` at `w̄` gives what `b` gives with
`x̄ ↦ w̄` put in front of its environment. -/
def Apply (ev : TEnv S → Tm S → TVal S → Prop) (f : TVal S) (ws : List (TVal S)) (w : TVal S) :
    Prop :=
  ∃ ρ' xs b, f = .clo ρ' xs b ∧ xs.length = ws.length ∧ ev (xs.zip ws ++ ρ') b w

/-- **The target and its laws.**  `ev ρ t w` is `eval t[ρ] = w`, written with
an environment (Kahn's natural semantics) rather than a substitution.  Each
field is a law the proof uses; none is used but these. -/
structure Target (S : Atoms) where
  ev : TEnv S → Tm S → TVal S → Prop
  /-- A variable has the value the environment gives it: substitution of the
  argument for the bound variable in β ([Girard 1989, Sections 3.4 and 11.1]) (to verify),
  done lazily by an environment ([Kahn 1987], natural semantics) (to verify). -/
  var : ∀ {ρ : TEnv S} {a : TVar} {w : TVal S}, ρ.lookup a = some w → ev ρ (.var a) w
  /-- A constant is its own value: the bits of `c`, a constructor term
  (Definition `def:datatype`), normal. -/
  const : ∀ {ρ : TEnv S} {c : S.V}, ev ρ (.const c) (.const c)
  /-- `λ` is a value: an abstraction is normal at the head ([Girard 1989,
  Section 3.4]) (to verify); no reduction under λ is needed for closed results of data
  type (Theorem `thm:canonical`). -/
  lam : ∀ {ρ : TEnv S} {xs : List TVar} {b : Tm S}, ev ρ (.lam xs b) (.clo ρ xs b)
  /-- β for λ, the arguments evaluated first: `(λ x̄. b) ū ⇝ b[ū/x̄]`
  ([Girard 1989, Sections 3.4 and 11.1]) (to verify).  The order is immaterial for a
  strongly normalising, confluent calculus ([Girard 1989, Chapter 4]) (to verify);
  `xs.zip ws ++ ρ'` binds the first
  of two equal names, as `bindParams` does. -/
  app : ∀ {ρ ρ' : TEnv S} {f b : Tm S} {as : List (Tm S)} {xs : List TVar} {ws : List (TVal S)}
      {w : TVal S}, ev ρ f (.clo ρ' xs b) → EvL ev ρ as ws → xs.length = ws.length →
      ev (xs.zip ws ++ ρ') b w → ev ρ (.app f as) w
  /-- `Λ` is a value: a type abstraction is normal at the head. -/
  tlam : ∀ {ρ : TEnv S} {b : Tm S}, ev ρ (.tlam b) (.tclo ρ b)
  /-- β for Λ: `(Λ X. b) σ ⇝ b[σ/X]` ([Girard 1989, Section 11.1]) (to verify).  Types
  are erased, and erasure commutes with reduction in System F, so the body
  runs as it is. -/
  tapp : ∀ {ρ ρ' : TEnv S} {t b : Tm S} {w : TVal S}, ev ρ t (.tclo ρ' b) → ev ρ' b w →
      ev ρ (.tapp t) w
  /-- A tuple of values is a value: the pairs of Figure `fig:fiter`, nested. -/
  tuple : ∀ {ρ : TEnv S} {ts : List (Tm S)} {ws : List (TVal S)}, EvL ev ρ ts ws →
      ev ρ (.tuple ts) (.tuple ws)
  /-- Projection: `π_k (t₀, …) ⇝ t_k`, by β from the encoding of pairs in
  Figure `fig:fiter` ([Girard 1989, Section 11.3]) (to verify). -/
  proj : ∀ {ρ : TEnv S} {t : Tm S} {ws : List (TVal S)} {k : Nat} {w : TVal S},
      ev ρ t (.tuple ws) → ws[k]? = some w → ev ρ (.proj k t) w
  /-- `if true t u ⇝ t`, by β from the encoding of `Bool` in Figure
  `fig:fiter` ([Girard 1989, Section 11.3]) (to verify). -/
  if_true : ∀ {ρ : TEnv S} {c a b : Tm S} {w : TVal S}, ev ρ c (.const S.tt) → ev ρ a w →
      ev ρ (.ite c a b) w
  /-- `if false t u ⇝ u`, likewise. -/
  if_false : ∀ {ρ : TEnv S} {c a b : Tm S} {w : TVal S}, ev ρ c (.const S.ff) → ev ρ b w →
      ev ρ (.ite c a b) w
  /-- δ for a unary operator: the named term `op_⊖` of the figure computes,
  on the bits of `c`, the bits of `S.unFn u c`, the value the standard gives
  ([expr.unary.op]).  This is what the image's named operator terms are
  asked to do; they are not written out. -/
  un : ∀ {ρ : TEnv S} {u : S.USym} {t : Tm S} {c : S.V}, ev ρ t (.const c) →
      ev ρ (.un u t) (.const (S.unFn u c))
  /-- δ for a binary operator: `op_⊕` computes `S.binFn` ([expr.add],
  [expr.bit.and], [expr.eq], [expr.rel], ...), as for `un`. -/
  bin : ∀ {ρ : TEnv S} {o : S.BSym} {a b : Tm S} {c₁ c₂ : S.V}, ev ρ a (.const c₁) →
      ev ρ b (.const c₂) → ev ρ (.bin o a b) (.const (S.binFn o c₁ c₂))
  /-- δ for an operator with no value at a zero divisor ([expr.mul]/4),
  where it has one. -/
  pbin : ∀ {ρ : TEnv S} {o : S.PSym} {a b : Tm S} {c₁ c₂ c : S.V}, ev ρ a (.const c₁) →
      ev ρ b (.const c₂) → S.pbinFn o c₁ c₂ = some c → ev ρ (.pbin o a b) (.const c)
  /-- δ for a cast: `S.castFn`, the conversion of [conv.integral]. -/
  cast : ∀ {ρ : TEnv S} {b : S.A} {t : Tm S} {c : S.V}, ev ρ t (.const c) →
      ev ρ (.cast b t) (.const (S.castFn b c))
  /-- Iteration: `iter n a f` is `a` after `count n` applications of `f` to
  the counter and the value before.  It is `π₁ (iter (nat n) (λp. (f (π₂ p)
  (π₁ p), inc (π₂ p))) (a, 0))` of Figure `fig:fjlt-image` unfolded by β on
  the Church numeral `nat n` ([Girard 1989, Section 11.5.1]) (to verify), with `nat` and
  `inc` asked to count as `size_t` does, an unsigned integer type
  ([support.types.layout]/3) whose arithmetic is modulo `2^N`
  ([basic.fundamental]/2). -/
  iter : ∀ {ρ ρ' : TEnv S} {tn ta tf b : Tm S} {c : S.V} {xs : List TVar}
      {ws : Nat → TVal S} {w : TVal S}, ev ρ tn (.const c) → ev ρ ta (ws 0) →
      ev ρ tf (.clo ρ' xs b) → xs.length = 2 →
      (∀ k, k < S.count c → ev (xs.zip [.const (S.index k), ws k] ++ ρ') b (ws (k + 1))) →
      w = ws (S.count c) → ev ρ (.iter tn ta tf) w
  /-- A term has at most one value: confluence (Church–Rosser) gives a normal
  form at most one ([Girard 1989, Section 4.4]; [Barendregt 1984, Theorem
  3.2.8]) (to verify). -/
  det : ∀ {ρ : TEnv S} {t : Tm S} {w w' : TVal S}, ev ρ t w → ev ρ t w' → w = w'

/-! ## A model

The least relation closed under the laws, and a proof that it is
deterministic: all laws hold in it, so the theorems below are not vacuous. -/

mutual
inductive MEv : TEnv S → Tm S → TVal S → Prop
  | var {ρ : TEnv S} {a : TVar} {w : TVal S} : ρ.lookup a = some w → MEv ρ (.var a) w
  | const {ρ : TEnv S} {c : S.V} : MEv ρ (.const c) (.const c)
  | lam {ρ : TEnv S} {xs : List TVar} {b : Tm S} : MEv ρ (.lam xs b) (.clo ρ xs b)
  | app {ρ ρ' : TEnv S} {f b : Tm S} {as : List (Tm S)} {xs : List TVar} {ws : List (TVal S)}
      {w : TVal S} : MEv ρ f (.clo ρ' xs b) → MEvL ρ as ws → xs.length = ws.length →
      MEv (xs.zip ws ++ ρ') b w → MEv ρ (.app f as) w
  | tlam {ρ : TEnv S} {b : Tm S} : MEv ρ (.tlam b) (.tclo ρ b)
  | tapp {ρ ρ' : TEnv S} {t b : Tm S} {w : TVal S} : MEv ρ t (.tclo ρ' b) → MEv ρ' b w →
      MEv ρ (.tapp t) w
  | tuple {ρ : TEnv S} {ts : List (Tm S)} {ws : List (TVal S)} : MEvL ρ ts ws →
      MEv ρ (.tuple ts) (.tuple ws)
  | proj {ρ : TEnv S} {t : Tm S} {ws : List (TVal S)} {k : Nat} {w : TVal S} :
      MEv ρ t (.tuple ws) → ws[k]? = some w → MEv ρ (.proj k t) w
  | if_true {ρ : TEnv S} {c a b : Tm S} {w : TVal S} : MEv ρ c (.const S.tt) → MEv ρ a w →
      MEv ρ (.ite c a b) w
  | if_false {ρ : TEnv S} {c a b : Tm S} {w : TVal S} : MEv ρ c (.const S.ff) → MEv ρ b w →
      MEv ρ (.ite c a b) w
  | un {ρ : TEnv S} {u : S.USym} {t : Tm S} {c : S.V} : MEv ρ t (.const c) →
      MEv ρ (.un u t) (.const (S.unFn u c))
  | bin {ρ : TEnv S} {o : S.BSym} {a b : Tm S} {c₁ c₂ : S.V} : MEv ρ a (.const c₁) →
      MEv ρ b (.const c₂) → MEv ρ (.bin o a b) (.const (S.binFn o c₁ c₂))
  | pbin {ρ : TEnv S} {o : S.PSym} {a b : Tm S} {c₁ c₂ c : S.V} : MEv ρ a (.const c₁) →
      MEv ρ b (.const c₂) → S.pbinFn o c₁ c₂ = some c → MEv ρ (.pbin o a b) (.const c)
  | cast {ρ : TEnv S} {b : S.A} {t : Tm S} {c : S.V} : MEv ρ t (.const c) →
      MEv ρ (.cast b t) (.const (S.castFn b c))
  | iter {ρ ρ' : TEnv S} {tn ta tf b : Tm S} {c : S.V} {xs : List TVar} {ws : Nat → TVal S}
      {w : TVal S} :
      MEv ρ tn (.const c) → MEv ρ ta (ws 0) → MEv ρ tf (.clo ρ' xs b) → xs.length = 2 →
      (∀ k, k < S.count c → MEv (xs.zip [.const (S.index k), ws k] ++ ρ') b (ws (k + 1))) →
      w = ws (S.count c) → MEv ρ (.iter tn ta tf) w
inductive MEvL : TEnv S → List (Tm S) → List (TVal S) → Prop
  | nil {ρ : TEnv S} : MEvL ρ [] []
  | cons {ρ : TEnv S} {t : Tm S} {ts : List (Tm S)} {w : TVal S} {ws : List (TVal S)} :
      MEv ρ t w → MEvL ρ ts ws → MEvL ρ (t :: ts) (w :: ws)
end

theorem mevl_iff {ρ : TEnv S} : ∀ {ts : List (Tm S)} {ws : List (TVal S)},
    EvL MEv ρ ts ws ↔ MEvL ρ ts ws
  | [], [] => ⟨fun _ => .nil, fun _ => .nil⟩
  | [], _ :: _ => ⟨fun h => (nomatch h), fun h => (nomatch h)⟩
  | _ :: _, [] => ⟨fun h => (nomatch h), fun h => (nomatch h)⟩
  | _ :: _, _ :: _ => ⟨fun h => by cases h with | cons h1 h2 => exact .cons h1 (mevl_iff.1 h2),
      fun h => by cases h with | cons h1 h2 => exact .cons h1 (mevl_iff.2 h2)⟩

mutual
theorem MEv.det {ρ : TEnv S} {t : Tm S} {w w' : TVal S} (h : MEv ρ t w) (h' : MEv ρ t w') :
    w = w' :=
  match h with
  | .var hl => by cases h' with | var hl' => rw [hl] at hl'; exact Option.some.inj hl'
  | .const => by cases h'; rfl
  | .lam => by cases h'; rfl
  | .app hf ha hl hb => by
    cases h' with
    | app hf' ha' hl' hb' =>
      have e := MEv.det hf hf'
      injection e with e1 e2 e3; subst e1 e2 e3
      have e := MEvL.det ha ha'; subst e
      exact MEv.det hb hb'
  | .tlam => by cases h'; rfl
  | .tapp ht hb => by
    cases h' with
    | tapp ht' hb' =>
      have e := MEv.det ht ht'
      injection e with e1 e2; subst e1 e2
      exact MEv.det hb hb'
  | .tuple hl => by
    cases h' with
    | tuple hl' => rw [MEvL.det hl hl']
  | .proj ht hk => by
    cases h' with
    | proj ht' hk' =>
      have e := MEv.det ht ht'
      injection e with e; subst e
      rw [hk] at hk'; exact Option.some.inj hk'
  | .if_true hc ha => by
    cases h' with
    | if_true _ ha' => exact MEv.det ha ha'
    | if_false hc' _ =>
      have e := MEv.det hc hc'; injection e with e; exact absurd e S.tt_ne_ff
  | .if_false hc hb => by
    cases h' with
    | if_true hc' _ =>
      have e := MEv.det hc hc'; injection e with e; exact absurd e.symm S.tt_ne_ff
    | if_false _ hb' => exact MEv.det hb hb'
  | .un ht => by
    cases h' with
    | un ht' => have e := MEv.det ht ht'; injection e with e; rw [e]
  | .bin ha hb => by
    cases h' with
    | bin ha' hb' =>
      have e1 := MEv.det ha ha'; have e2 := MEv.det hb hb'
      injection e1 with e1; injection e2 with e2; rw [e1, e2]
  | .pbin ha hb hp => by
    cases h' with
    | pbin ha' hb' hp' =>
      have e1 := MEv.det ha ha'; have e2 := MEv.det hb hb'
      injection e1 with e1; injection e2 with e2; subst e1 e2
      rw [hp] at hp'; injection hp' with e; rw [e]
  | .cast ht => by
    cases h' with
    | cast ht' => have e := MEv.det ht ht'; injection e with e; rw [e]
  | .iter (c := c) (ws := ws) hn ha hf hl hs hw => by
    cases h' with
    | iter hn' ha' hf' hl' hs' hw' =>
      rename_i ws'
      subst hw hw'
      have e := MEv.det hn hn'; injection e with e; subst e
      have e := MEv.det hf hf'; injection e with e1 e2 e3; subst e1 e2 e3
      have key : ∀ k, k ≤ S.count c → ws k = ws' k := by
        intro k
        induction k with
        | zero => intro _; exact MEv.det ha ha'
        | succ k ih =>
          intro hk
          have e := ih (Nat.le_of_succ_le hk)
          have h2 := hs' k hk
          rw [← e] at h2
          exact MEv.det (hs k hk) h2
      exact key _ (Nat.le_refl _)
termination_by structural h

theorem MEvL.det {ρ : TEnv S} {ts : List (Tm S)} {ws ws' : List (TVal S)} (h : MEvL ρ ts ws)
    (h' : MEvL ρ ts ws') : ws = ws' :=
  match h with
  | .nil => by cases h'; rfl
  | .cons h1 h2 => by
    cases h' with
    | cons h1' h2' => rw [MEv.det h1 h1', MEvL.det h2 h2']
termination_by structural h
end

/-- **The model**: every law of `Target` holds of `MEv`. -/
def model (S : Atoms) : Target S where
  ev := MEv
  var := MEv.var
  const := MEv.const
  lam := MEv.lam
  app hf ha hl hb := MEv.app hf (mevl_iff.1 ha) hl hb
  tlam := MEv.tlam
  tapp := MEv.tapp
  tuple ha := MEv.tuple (mevl_iff.1 ha)
  proj := MEv.proj
  if_true := MEv.if_true
  if_false := MEv.if_false
  un := MEv.un
  bin := MEv.bin
  pbin := MEv.pbin
  cast := MEv.cast
  iter := MEv.iter
  det := MEv.det

/-! ## The image

`⟦·⟧` is defined on derivations: `Tr P DR Γ e τ t` says that `t` is the image
of `e`, typed at `τ` by the rules of `Typed` (one constructor for each), with
the definition each rule picks named by its place `i` in the declarations
`P`.  `DR` gives, for each constraint in scope, the variable of its record.
A record is nested as the concept is: a concept's record is the tuple of the
records of its constraints, a `requires`'s the tuple of one function per
required expression. -/

mutual
def vimg : Value S → TVal S
  | .atom c => .const c
  | .tuple vs => .tuple (vimgL vs)
def vimgL : List (Value S) → List (TVal S)
  | [] => []
  | v :: vs => vimg v :: vimgL vs
end

theorem vimgL_eq : ∀ vs : List (Value S), vimgL vs = vs.map vimg
  | [] => rfl
  | v :: vs => by simp only [vimgL, List.map]; rw [vimgL_eq vs]

/-- The variables of the parameters. -/
def locs (ps : List (Param S)) : List TVar := (ps.map Param.name).map .loc
/-- The variables of the fields. -/
def flocs (fs : List (Ty S × Name)) : List TVar := (fs.map Prod.snd).map .loc
/-- The variables of the records of `n` constraints, from `k`. -/
def qvars : Nat → List (Constr S) → List TVar
  | _, [] => []
  | k, _ :: Qs => .req k :: qvars (k + 1) Qs
/-- `t.0, …, t.(n-1)` -/
def projs (n : Nat) (t : Tm S) : List (Tm S) := (List.range n).map fun k => .proj k t

/-- The record of a constraint named by the constraints in scope: the
variable of one of them, then a projection for each concept unfolded. -/
inductive NTr (P : List (Decl S)) (DR : List (Constr S × TVar)) : Constr S → Tm S → Prop
  | here {Q : Constr S} {a : TVar} : (Q, a) ∈ DR → NTr P DR Q (.var a)
  | unfold {C : Name} {σs : List (Ty S)} {αs : List Name} {Qs : List (Constr S)} {Q Q' : Constr S}
      {k : Nat} {t : Tm S} :
      NTr P DR (.concept C σs) t → Decl.concept αs C Qs ∈ P → Qs[k]? = some Q →
      Q' = Q.subst (TSubst.mk αs σs) → NTr P DR Q' (.proj k t)

/-- The image of a conversion to `τ`: at an atom the target's cast, at any
other type the term itself. -/
def convTm : Ty S → Tm S → Tm S
  | .atom b, t => .cast b t
  | _, t => t

mutual
inductive Tr (P : List (Decl S)) (DR : List (Constr S × TVar)) :
    Ctx S → Expr S → Ty S → Tm S → Prop
  | var {Γ : Ctx S} {x : Name} {τ : Ty S} :
      Γ.lookup x = some τ → Tr P DR Γ (.var x) τ (.var (.loc x))
  | const {Γ : Ctx S} {c : S.V} {b : S.A} :
      S.atomOf c = b → Tr P DR Γ (.const c) (.atom b) (.const c)
  | un {Γ : Ctx S} {u : S.USym} {e : Expr S} {b₁ b : S.A} {t : Tm S} :
      S.unTy u b₁ = some b → Tr P DR Γ e (.atom b₁) t → Tr P DR Γ (.un u e) (.atom b) (.un u t)
  | bin {Γ : Ctx S} {o : S.BSym} {e₁ e₂ : Expr S} {b₁ b₂ b : S.A} {t₁ t₂ : Tm S} :
      S.binTy o b₁ b₂ = some b → Tr P DR Γ e₁ (.atom b₁) t₁ → Tr P DR Γ e₂ (.atom b₂) t₂ →
      Tr P DR Γ (.bin o e₁ e₂) (.atom b) (.bin o t₁ t₂)
  | pbin {Γ : Ctx S} {o : S.PSym} {e₁ e₂ : Expr S} {b₁ b₂ b : S.A} {t₁ t₂ : Tm S} :
      S.pbinTy o b₁ b₂ = some b → Tr P DR Γ e₁ (.atom b₁) t₁ → Tr P DR Γ e₂ (.atom b₂) t₂ →
      Tr P DR Γ (.pbin o e₁ e₂) (.atom b) (.pbin o t₁ t₂)
  | cond {Γ : Ctx S} {e₀ e₁ e₂ : Expr S} {τ : Ty S} {t₀ t₁ t₂ : Tm S} :
      Tr P DR Γ e₀ (.atom S.bool) t₀ → Tr P DR Γ e₁ τ t₁ → Tr P DR Γ e₂ τ t₂ →
      Tr P DR Γ (.cond e₀ e₁ e₂) τ (.ite t₀ t₁ t₂)
  | cast {Γ : Ctx S} {e : Expr S} {τ τ' : Ty S} {t : Tm S} :
      Tr P DR Γ e τ' t → Casts τ' τ → Tr P DR Γ (.cast τ e) τ (convTm τ t)
  /-- `f(ē)` by T-Call: `f` applied. -/
  | call {Γ : Ctx S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {τ : Ty S}
      {ps : List (Param S)} {B : Body S} {i : Nat} {As : List (Tm S)} :
      P[i]? = some (.func none τ f ps B) → ts = ps.map Param.ty → TrArgs P DR Γ es ts As →
      Tr P DR Γ (.call f ts es) τ (.app (.var (.glob i)) As)
  /-- `f(ē)` by T-Use at `σ̄`: `f [σ̄] q̄ ē`, `q̄` the records of `Q̄[σ̄/ᾱ]`. -/
  | use {Γ : Ctx S} {f : Name} {ts : List (Ty S)} {es : List (Expr S)} {τ' τ : Ty S}
      {αs : List Name} {Qs : List (Constr S)} {ps : List (Param S)} {B : Body S}
      {σs : List (Ty S)} {i : Nat} {Rs As : List (Tm S)} :
      P[i]? = some (.func (some ⟨αs, Qs⟩) τ f ps B) → σs.length = αs.length →
      TrEntAll P DR (Qs.map (Constr.subst (TSubst.mk αs σs))) Rs →
      ts = ps.map (fun p => p.ty.subst (TSubst.mk αs σs)) → TrArgs P DR Γ es ts As →
      τ' = τ.subst (TSubst.mk αs σs) →
      Tr P DR Γ (.call f ts es) τ' (.app (.app (.tapp (.var (.glob i))) Rs) As)
  /-- A required expression by T-Req: the field of the record, applied. -/
  | req {Γ : Ctx S} {e : Expr S} {ps : List (Param S)} {rs : List (Req S)} {r : Expr S}
      {τ : Ty S} {es : List (Expr S)} {j : Nat} {tq : Tm S} {As : List (Tm S)} :
      NTr P DR (.requires ps rs) tq → rs[j]? = some ⟨r, .sameAs, τ⟩ →
      TrArgs P DR Γ es (ps.map Param.ty) As →
      e = r.substVars ((ps.map Param.name).zip es) → Tr P DR Γ e τ (.app (.proj j tq) As)
  /-- `static_cast<τ>(r[ē/ā])` by T-Conv: the field of the record, which
  converts, applied. -/
  | conv {Γ : Ctx S} {e : Expr S} {ps : List (Param S)} {rs : List (Req S)} {r : Expr S}
      {τ : Ty S} {es : List (Expr S)} {j : Nat} {tq : Tm S} {As : List (Tm S)} :
      NTr P DR (.requires ps rs) tq → rs[j]? = some ⟨r, .convertibleTo, τ⟩ →
      TrArgs P DR Γ es (ps.map Param.ty) As →
      e = .cast τ (r.substVars ((ps.map Param.name).zip es)) → Tr P DR Γ e τ (.app (.proj j tq) As)
  /-- `e(ē)` at a struct: its call operator applied to `ē` and the fields of `e`. -/
  | ocall {Γ : Ctx S} {O : Name} {e : Expr S} {es : List (Expr S)} {fs : List (Ty S × Name)}
      {τ : Ty S} {ps : List (Param S)} {B : Body S} {i : Nat} {t : Tm S} {As : List (Tm S)} :
      Tr P DR Γ e (.str O) t → P[i]? = some (.struct none O fs (some ⟨τ, ps, B⟩)) →
      TrArgs P DR Γ es (ps.map Param.ty) As →
      Tr P DR Γ (.ocall (.str O) e es) τ (.app (.var (.glob i)) (As ++ projs fs.length t))
  /-- `e(ē)` at `O<σ̄>`: as T-Use and the above. -/
  | ouse {Γ : Ctx S} {O : Name} {σs : List (Ty S)} {e : Expr S} {es : List (Expr S)}
      {αs : List Name} {Qs : List (Constr S)} {fs : List (Ty S × Name)} {τ τ' : Ty S}
      {ps : List (Param S)} {B : Body S} {i : Nat} {t : Tm S} {Rs As : List (Tm S)} :
      Tr P DR Γ e (.app O σs) t → P[i]? = some (.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)) →
      σs.length = αs.length → TrEntAll P DR (Qs.map (Constr.subst (TSubst.mk αs σs))) Rs →
      TrArgs P DR Γ es (ps.map (fun p => p.ty.subst (TSubst.mk αs σs))) As →
      τ' = τ.subst (TSubst.mk αs σs) →
      Tr P DR Γ (.ocall (.app O σs) e es) τ'
        (.app (.app (.tapp (.var (.glob i))) Rs) (As ++ projs fs.length t))
  | agg {Γ : Ctx S} {O : Name} {es : List (Expr S)} {fs : List (Ty S × Name)}
      {c : Option (CallOp S)} {As : List (Tm S)} :
      Decl.struct none O fs c ∈ P → TrArgs P DR Γ es (fs.map Prod.fst) As →
      Tr P DR Γ (.agg (.str O) es) (.str O) (.tuple As)
  | aggUse {Γ : Ctx S} {O : Name} {σs : List (Ty S)} {es : List (Expr S)}
      {αs : List Name} {Qs : List (Constr S)} {fs : List (Ty S × Name)} {c : Option (CallOp S)}
      {Rs As : List (Tm S)} :
      Decl.struct (some ⟨αs, Qs⟩) O fs c ∈ P → σs.length = αs.length →
      TrEntAll P DR (Qs.map (Constr.subst (TSubst.mk αs σs))) Rs →
      TrArgs P DR Γ es (fs.map (fun f => f.1.subst (TSubst.mk αs σs))) As →
      Tr P DR Γ (.agg (.app O σs) es) (.app O σs) (.tuple As)
  | mem {Γ : Ctx S} {O : Name} {e : Expr S} {y : Name} {fs : List (Ty S × Name)}
      {c : Option (CallOp S)} {τ : Ty S} {k : Nat} {t : Tm S} :
      Tr P DR Γ e (.str O) t → Decl.struct none O fs c ∈ P → fieldTy fs y = some τ →
      fieldIdx fs y = some k → Tr P DR Γ (.mem (.str O) e y) τ (.proj k t)
  | memUse {Γ : Ctx S} {O : Name} {σs : List (Ty S)} {e : Expr S} {y : Name}
      {h : Header S} {fs : List (Ty S × Name)} {c : Option (CallOp S)} {τ τ' : Ty S} {k : Nat}
      {t : Tm S} :
      Tr P DR Γ e (.app O σs) t → Decl.struct (some h) O fs c ∈ P →
      σs.length = h.params.length → fieldTy fs y = some τ → fieldIdx fs y = some k →
      τ' = τ.subst (TSubst.mk h.params σs) → Tr P DR Γ (.mem (.app O σs) e y) τ' (.proj k t)
  /-- `C<σ̄>`: the constant of its annotation. -/
  | cid {Γ : Ctx S} {C : Name} {σs : List (Ty S)} {b : Bool} {αs : List Name}
      {Qs : List (Constr S)} :
      Decl.concept αs C Qs ∈ P → σs.length = αs.length →
      Tr P DR Γ (.cid C σs b) (.atom S.bool) (.const (S.ofBool b))

inductive TrArgs (P : List (Decl S)) (DR : List (Constr S × TVar)) :
    Ctx S → List (Expr S) → List (Ty S) → List (Tm S) → Prop
  | nil {Γ : Ctx S} : TrArgs P DR Γ [] [] []
  | cons {Γ : Ctx S} {e : Expr S} {es : List (Expr S)} {τ : Ty S} {τs : List (Ty S)}
      {t : Tm S} {ts : List (Tm S)} :
      Tr P DR Γ e τ t → TrArgs P DR Γ es τs ts → TrArgs P DR Γ (e :: es) (τ :: τs) (t :: ts)

/-- The record of an entailed constraint. -/
inductive TrEnt (P : List (Decl S)) (DR : List (Constr S × TVar)) : Constr S → Tm S → Prop
  | named {Q : Constr S} {t : Tm S} : NTr P DR Q t → TrEnt P DR Q t
  | concept {C : Name} {σs : List (Ty S)} {αs : List Name} {Qs : List (Constr S)}
      {Rs : List (Tm S)} :
      Decl.concept αs C Qs ∈ P → σs.length = αs.length →
      TrEntAll P DR (Qs.map (Constr.subst (TSubst.mk αs σs))) Rs →
      TrEnt P DR (.concept C σs) (.tuple Rs)
  | req {ps : List (Param S)} {rs : List (Req S)} {Fs : List (Tm S)} :
      TrReqs P DR (ctx ps) rs Fs → TrEnt P DR (.requires ps rs) (.tuple (Fs.map (.lam (locs ps))))

inductive TrEntAll (P : List (Decl S)) (DR : List (Constr S × TVar)) :
    List (Constr S) → List (Tm S) → Prop
  | nil : TrEntAll P DR [] []
  | cons {Q : Constr S} {Qs : List (Constr S)} {t : Tm S} {ts : List (Tm S)} :
      TrEnt P DR Q t → TrEntAll P DR Qs ts → TrEntAll P DR (Q :: Qs) (t :: ts)

inductive TrReqs (P : List (Decl S)) (DR : List (Constr S × TVar)) :
    Ctx S → List (Req S) → List (Tm S) → Prop
  | nil {Γ : Ctx S} : TrReqs P DR Γ [] []
  | cons {Γ : Ctx S} {r : Expr S} {τ : Ty S} {rs : List (Req S)} {F : Tm S} {Fs : List (Tm S)} :
      Tr P DR Γ r τ F → TrReqs P DR Γ rs Fs → TrReqs P DR Γ (⟨r, .sameAs, τ⟩ :: rs) (F :: Fs)
  /-- For `convertible_to<τ>`, the field is the required function followed by
  the conversion to `τ`. -/
  | conv {Γ : Ctx S} {r : Expr S} {τ τ' : Ty S} {rs : List (Req S)} {F : Tm S} {Fs : List (Tm S)} :
      Tr P DR Γ r τ' F → Converts τ' τ → TrReqs P DR Γ rs Fs →
      TrReqs P DR Γ (⟨r, .convertibleTo, τ⟩ :: rs) (convTm τ F :: Fs)
end

/-- The image of a step: the value it assigns. -/
inductive TrStep (P : List (Decl S)) (DR : List (Constr S × TVar)) :
    Ctx S → Name → Step S → Ty S → Tm S → Prop
  | assign {Γ : Ctx S} {x : Name} {e : Expr S} {τ : Ty S} {t : Tm S} :
      Tr P DR Γ e τ t → TrStep P DR Γ x (.assign x e) τ t
  | ite {Γ : Ctx S} {x : Name} {e₀ e₁ e₂ : Expr S} {τ : Ty S} {t₀ t₁ t₂ : Tm S} :
      Tr P DR Γ e₀ (.atom S.bool) t₀ → Tr P DR Γ e₁ τ t₁ → Tr P DR Γ e₂ τ t₂ →
      TrStep P DR Γ x (.ite e₀ x e₁ x e₂) τ (.ite t₀ t₁ t₂)

/-- The image of a body: `τ x = e; B` is `(λ x. ⟦B⟧) ⟦e⟧`, the loop is
`iter n x (λ i x. ⟦s⟧)`. -/
inductive TrBody (P : List (Decl S)) (DR : List (Constr S × TVar)) :
    Ctx S → Body S → Ty S → Tm S → Prop
  | decl {Γ : Ctx S} {σ : Ty S} {x : Name} {e : Expr S} {B : Body S} {τ : Ty S} {te tB : Tm S} :
      Tr P DR Γ e σ te → TrBody P DR ((x, σ) :: Γ) B τ tB →
      TrBody P DR Γ (.decl σ x e B) τ (.app (.lam [.loc x] tB) [te])
  | ret {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} :
      Tr P DR Γ e τ t → TrBody P DR Γ (.ret e) τ t
  | branch {Γ : Ctx S} {e₀ e₁ e₂ : Expr S} {τ : Ty S} {t₀ t₁ t₂ : Tm S} :
      Tr P DR Γ e₀ (.atom S.bool) t₀ → Tr P DR Γ e₁ τ t₁ → Tr P DR Γ e₂ τ t₂ →
      TrBody P DR Γ (.ite e₀ e₁ e₂) τ (.ite t₀ t₁ t₂)
  | loop {Γ : Ctx S} {i n x : Name} {s : Step S} {τ : Ty S} {ts : Tm S} :
      Γ.lookup n = some (.atom S.size) → Γ.lookup x = some τ →
      TrStep P DR ((i, .atom S.size) :: Γ) x s τ ts →
      TrBody P DR Γ (.loop i n s x) τ
        (.iter (.var (.loc n)) (.var (.loc x)) (.lam [.loc i, .loc x] ts))

/-- The image of a declaration: a function `λ x̄. ⟦B⟧`; a template
`Λ ᾱ. λ q̄. λ x̄. ⟦B⟧`; a call operator `λ x̄ ȳ. ⟦B⟧` over its parameters and
the fields; a concept and a struct without call operator the empty tuple. -/
inductive DTr (P : List (Decl S)) : Decl S → Tm S → Prop
  | fn {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S} {t : Tm S} :
      TrBody P [] (ctx ps) B τ t → DTr P (.func none τ f ps B) (.lam (locs ps) t)
  | tmpl {αs : List Name} {Qs : List (Constr S)} {τ : Ty S} {f : Name} {ps : List (Param S)}
      {B : Body S} {t : Tm S} :
      TrBody P (Qs.zip (qvars 0 Qs)) (ctx ps) B τ t →
      DTr P (.func (some ⟨αs, Qs⟩) τ f ps B) (.tlam (.lam (qvars 0 Qs) (.lam (locs ps) t)))
  | strct {O : Name} {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
      {t : Tm S} :
      TrBody P [] (ctx ps ++ fieldCtx fs) B τ t →
      DTr P (.struct none O fs (some ⟨τ, ps, B⟩)) (.lam (locs ps ++ flocs fs) t)
  | strctT {αs : List Name} {Qs : List (Constr S)} {O : Name} {fs : List (Ty S × Name)}
      {τ : Ty S} {ps : List (Param S)} {B : Body S} {t : Tm S} :
      TrBody P (Qs.zip (qvars 0 Qs)) (ctx ps ++ fieldCtx fs) B τ t →
      DTr P (.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩))
        (.tlam (.lam (qvars 0 Qs) (.lam (locs ps ++ flocs fs) t)))
  | concept {αs : List Name} {C : Name} {Qs : List (Constr S)} :
      DTr P (.concept αs C Qs) (.tuple [])
  | struct0 {h : Option (Header S)} {O : Name} {fs : List (Ty S × Name)} :
      DTr P (.struct h O fs none) (.tuple [])

/-- The images of the declarations, each in those before it. -/
inductive DTrs : List (Decl S) → List (Tm S) → Prop
  | nil : DTrs [] []
  | snoc {P : List (Decl S)} {tds : List (Tm S)} {d : Decl S} {td : Tm S} :
      DTrs P tds → DTr P d td → DTrs (P ++ [d]) (tds ++ [td])

/-- The program up to a point, as one term: each declaration bound, in
order, to the variable of its place, `(λ g₀. (λ g₁. … t) ⟦D₁⟧) ⟦D₀⟧`. -/
def letChain : Nat → List (Tm S) → Tm S → Tm S
  | _, [], t => t
  | k, td :: tds, t => .app (.lam [.glob k] (letChain (k + 1) tds t)) [td]

/-! ### The image forgets to the typing, and exists for every typing -/

section Forget
variable {P : List (Decl S)} {DR : List (Constr S × TVar)} {Δ : List (Constr S)}

theorem NTr.names (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ) :
    ∀ {Q : Constr S} {t : Tm S}, NTr P DR Q t → Names P Δ Q
  | _, _, .here h => .here (hDR _ _ h)
  | _, _, .unfold hN hc hk hQ => .unfold (NTr.names hDR hN) hc (List.mem_of_getElem? hk) hQ

mutual
theorem Tr.typed (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ) {Γ : Ctx S} {e : Expr S} {τ : Ty S}
    {t : Tm S} (h : Tr P DR Γ e τ t) : Typed P Δ Γ e τ :=
  match h with
  | .var hl => .T_Var hl
  | .const hc => .T_Const hc
  | .un hu he => .T_Un hu (Tr.typed hDR he)
  | .bin hb h₁ h₂ => .T_Op hb (Tr.typed hDR h₁) (Tr.typed hDR h₂)
  | .pbin hb h₁ h₂ => .T_POp hb (Tr.typed hDR h₁) (Tr.typed hDR h₂)
  | .cond h₀ h₁ h₂ => .T_Choice (Tr.typed hDR h₀) (Tr.typed hDR h₁) (Tr.typed hDR h₂)
  | .cast he hc => .T_Cast (Tr.typed hDR he) hc
  | .call hi hts ha => .T_Call (List.mem_of_getElem? hi) hts (TrArgs.typed hDR ha)
  | .use hi hl hQ hts ha hτ =>
    .T_Use (List.mem_of_getElem? hi) hl (TrEntAll.ent hDR hQ) hts (TrArgs.typed hDR ha) hτ
  | .req hN hj ha he => .T_Req (hN.names hDR) (List.mem_of_getElem? hj) (TrArgs.typed hDR ha) he
  | .conv hN hj ha he => .T_Conv (hN.names hDR) (List.mem_of_getElem? hj) (TrArgs.typed hDR ha) he
  | .ocall he hi ha => .T_ObjCall (Tr.typed hDR he) (List.mem_of_getElem? hi) (TrArgs.typed hDR ha)
  | .ouse he hi hl hQ ha hτ =>
    .T_ObjUse (Tr.typed hDR he) (List.mem_of_getElem? hi) hl (TrEntAll.ent hDR hQ)
      (TrArgs.typed hDR ha) hτ
  | .agg hm ha => .T_Agg hm (TrArgs.typed hDR ha)
  | .aggUse hm hl hQ ha => .T_AggUse hm hl (TrEntAll.ent hDR hQ) (TrArgs.typed hDR ha)
  | .mem he hm hf _ => .T_Mem (Tr.typed hDR he) hm hf
  | .memUse he hm hl hf _ hτ => .T_MemUse (Tr.typed hDR he) hm hl hf hτ
  | .cid hm hl => .T_Cid hm hl
termination_by structural h

theorem TrArgs.typed (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ) {Γ : Ctx S} {es : List (Expr S)}
    {τs : List (Ty S)} {ts : List (Tm S)} (h : TrArgs P DR Γ es τs ts) : TArgs P Δ Γ es τs :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (Tr.typed hDR he) (TrArgs.typed hDR hs)
termination_by structural h

theorem TrEnt.ent (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ) {Q : Constr S} {t : Tm S}
    (h : TrEnt P DR Q t) : Ent P Δ Q :=
  match h with
  | .named hN => .Ent_Named (hN.names hDR)
  | .concept hc hl hQ => .Ent_Concept hc hl (TrEntAll.ent hDR hQ)
  | .req hr => .Ent_Req (TrReqs.ok hDR hr)
termination_by structural h

theorem TrEntAll.ent (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ) {Qs : List (Constr S)} {ts : List (Tm S)}
    (h : TrEntAll P DR Qs ts) : EntAll P Δ Qs :=
  match h with
  | .nil => .nil
  | .cons he hs => .cons (TrEnt.ent hDR he) (TrEntAll.ent hDR hs)
termination_by structural h

theorem TrReqs.ok (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ) {Γ : Ctx S} {rs : List (Req S)}
    {Fs : List (Tm S)} (h : TrReqs P DR Γ rs Fs) : ReqsOK P Δ Γ rs :=
  match h with
  | .nil => .nil
  | .cons hr hs => .cons (Tr.typed hDR hr) (TrReqs.ok hDR hs)
  | .conv hr hc hs => .conv (Tr.typed hDR hr) hc (TrReqs.ok hDR hs)
termination_by structural h
end

theorem TrStep.typed (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ) {Γ : Ctx S} {x : Name} {s : Step S}
    {τ : Ty S} {t : Tm S} : TrStep P DR Γ x s τ t → TStep P Δ Γ x s τ
  | .assign he => .T_Assign (he.typed hDR)
  | .ite h₀ h₁ h₂ => .T_StepIf (h₀.typed hDR) (h₁.typed hDR) (h₂.typed hDR)

theorem TrBody.typed (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ) {Γ : Ctx S} {B : Body S} {τ : Ty S}
    {t : Tm S} (h : TrBody P DR Γ B τ t) : TBody P Δ Γ B τ := by
  induction h with
  | decl he _ ih => exact .T_Decl (he.typed hDR) ih
  | ret he => exact .T_Return (he.typed hDR)
  | branch h₀ h₁ h₂ => exact .T_Branch (h₀.typed hDR) (h₁.typed hDR) (h₂.typed hDR)
  | loop hn hx hs => exact .T_Loop hn hx (hs.typed hDR)

theorem fieldIdx_of_ty {y : Name} {τ : Ty S} :
    ∀ {fs : List (Ty S × Name)}, fieldTy fs y = some τ → ∃ k, fieldIdx fs y = some k
  | [], h => nomatch h
  | f :: fs, h => by
    by_cases e : f.2 = y
    · exact ⟨0, by simp [fieldIdx, e]⟩
    · simp only [fieldTy, e, ↓reduceIte] at h
      obtain ⟨k, hk⟩ := fieldIdx_of_ty h
      exact ⟨k + 1, by simp [fieldIdx, e, hk]⟩

theorem NTr.ex (hcov : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) :
    ∀ {Q : Constr S}, Names P Δ Q → ∃ t, NTr P DR Q t
  | _, .here h => let ⟨a, ha⟩ := hcov _ h; ⟨_, .here ha⟩
  | _, .unfold hN hc hq hQ => by
    obtain ⟨t, ht⟩ := NTr.ex hcov hN
    obtain ⟨k, hk⟩ := List.mem_iff_getElem?.1 hq
    exact ⟨_, .unfold ht hc hk hQ⟩

mutual
theorem Typed.tr (hcov : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) {Γ : Ctx S} {e : Expr S} {τ : Ty S}
    (h : Typed P Δ Γ e τ) : ∃ t, Tr P DR Γ e τ t :=
  match h with
  | .T_Var hl => ⟨_, .var hl⟩
  | .T_Const hc => ⟨_, .const hc⟩
  | .T_Un hu he => let ⟨_, h1⟩ := Typed.tr hcov he; ⟨_, .un hu h1⟩
  | .T_Op hb h₁ h₂ =>
    let ⟨_, a⟩ := Typed.tr hcov h₁; let ⟨_, b⟩ := Typed.tr hcov h₂; ⟨_, .bin hb a b⟩
  | .T_POp hb h₁ h₂ =>
    let ⟨_, a⟩ := Typed.tr hcov h₁; let ⟨_, b⟩ := Typed.tr hcov h₂; ⟨_, .pbin hb a b⟩
  | .T_Choice h₀ h₁ h₂ =>
    let ⟨_, a⟩ := Typed.tr hcov h₀; let ⟨_, b⟩ := Typed.tr hcov h₁
    let ⟨_, c⟩ := Typed.tr hcov h₂; ⟨_, .cond a b c⟩
  | .T_Cast he hc => let ⟨_, a⟩ := Typed.tr hcov he; ⟨_, .cast a hc⟩
  | .T_Call hm hts ha =>
    let ⟨_, hi⟩ := List.mem_iff_getElem?.1 hm; let ⟨_, a⟩ := TArgs.tr hcov ha; ⟨_, .call hi hts a⟩
  | .T_Use hm hl hQ hts ha hτ =>
    let ⟨_, hi⟩ := List.mem_iff_getElem?.1 hm; let ⟨_, q⟩ := EntAll.tr hcov hQ
    let ⟨_, a⟩ := TArgs.tr hcov ha; ⟨_, .use hi hl q hts a hτ⟩
  | .T_Req hN hr ha he =>
    let ⟨_, n⟩ := NTr.ex hcov hN; let ⟨_, hj⟩ := List.mem_iff_getElem?.1 hr
    let ⟨_, a⟩ := TArgs.tr hcov ha; ⟨_, .req n hj a he⟩
  | .T_Conv hN hr ha he =>
    let ⟨_, n⟩ := NTr.ex hcov hN; let ⟨_, hj⟩ := List.mem_iff_getElem?.1 hr
    let ⟨_, a⟩ := TArgs.tr hcov ha; ⟨_, .conv n hj a he⟩
  | .T_ObjCall he hm ha =>
    let ⟨_, a⟩ := Typed.tr hcov he; let ⟨_, hi⟩ := List.mem_iff_getElem?.1 hm
    let ⟨_, b⟩ := TArgs.tr hcov ha; ⟨_, .ocall a hi b⟩
  | .T_ObjUse he hm hl hQ ha hτ =>
    let ⟨_, a⟩ := Typed.tr hcov he; let ⟨_, hi⟩ := List.mem_iff_getElem?.1 hm
    let ⟨_, q⟩ := EntAll.tr hcov hQ; let ⟨_, b⟩ := TArgs.tr hcov ha; ⟨_, .ouse a hi hl q b hτ⟩
  | .T_Agg hm ha => let ⟨_, a⟩ := TArgs.tr hcov ha; ⟨_, .agg hm a⟩
  | .T_AggUse hm hl hQ ha =>
    let ⟨_, q⟩ := EntAll.tr hcov hQ; let ⟨_, a⟩ := TArgs.tr hcov ha; ⟨_, .aggUse hm hl q a⟩
  | .T_Mem he hm hf =>
    let ⟨_, a⟩ := Typed.tr hcov he; let ⟨_, hk⟩ := fieldIdx_of_ty hf; ⟨_, .mem a hm hf hk⟩
  | .T_MemUse he hm hl hf hτ =>
    let ⟨_, a⟩ := Typed.tr hcov he; let ⟨_, hk⟩ := fieldIdx_of_ty hf
    ⟨_, .memUse a hm hl hf hk hτ⟩
  | .T_Cid hm hl => ⟨_, .cid hm hl⟩
termination_by structural h

theorem TArgs.tr (hcov : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) {Γ : Ctx S} {es : List (Expr S)}
    {τs : List (Ty S)} (h : TArgs P Δ Γ es τs) : ∃ ts, TrArgs P DR Γ es τs ts :=
  match h with
  | .nil => ⟨_, .nil⟩
  | .cons he hs => let ⟨_, a⟩ := Typed.tr hcov he; let ⟨_, b⟩ := TArgs.tr hcov hs; ⟨_, .cons a b⟩
termination_by structural h

theorem Ent.tr (hcov : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) {Q : Constr S} (h : Ent P Δ Q) :
    ∃ t, TrEnt P DR Q t :=
  match h with
  | .Ent_Named hN => let ⟨_, n⟩ := NTr.ex hcov hN; ⟨_, .named n⟩
  | .Ent_Concept hc hl hQ => let ⟨_, q⟩ := EntAll.tr hcov hQ; ⟨_, .concept hc hl q⟩
  | .Ent_Req hr => let ⟨_, r⟩ := ReqsOK.tr hcov hr; ⟨_, .req r⟩
termination_by structural h

theorem EntAll.tr (hcov : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) {Qs : List (Constr S)} (h : EntAll P Δ Qs) :
    ∃ ts, TrEntAll P DR Qs ts :=
  match h with
  | .nil => ⟨_, .nil⟩
  | .cons he hs => let ⟨_, a⟩ := Ent.tr hcov he; let ⟨_, b⟩ := EntAll.tr hcov hs; ⟨_, .cons a b⟩
termination_by structural h

theorem ReqsOK.tr (hcov : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) {Γ : Ctx S} {rs : List (Req S)}
    (h : ReqsOK P Δ Γ rs) : ∃ Fs, TrReqs P DR Γ rs Fs :=
  match h with
  | .nil => ⟨_, .nil⟩
  | .cons hr hs => let ⟨_, a⟩ := Typed.tr hcov hr; let ⟨_, b⟩ := ReqsOK.tr hcov hs; ⟨_, .cons a b⟩
  | .conv hr hc hs =>
    let ⟨_, a⟩ := Typed.tr hcov hr; let ⟨_, b⟩ := ReqsOK.tr hcov hs; ⟨_, .conv a hc b⟩
termination_by structural h
end

theorem TStep.tr (hcov : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) {Γ : Ctx S} {x : Name} {s : Step S}
    {τ : Ty S} : TStep P Δ Γ x s τ → ∃ t, TrStep P DR Γ x s τ t
  | .T_Assign he => let ⟨_, a⟩ := he.tr hcov; ⟨_, .assign a⟩
  | .T_StepIf h₀ h₁ h₂ =>
    let ⟨_, a⟩ := h₀.tr hcov; let ⟨_, b⟩ := h₁.tr hcov; let ⟨_, c⟩ := h₂.tr hcov; ⟨_, .ite a b c⟩

theorem TBody.tr (hcov : ∀ Q ∈ Δ, ∃ a, (Q, a) ∈ DR) {Γ : Ctx S} {B : Body S} {τ : Ty S}
    (h : TBody P Δ Γ B τ) : ∃ t, TrBody P DR Γ B τ t := by
  induction h with
  | T_Decl he _ ih => obtain ⟨_, a⟩ := he.tr hcov; obtain ⟨_, b⟩ := ih; exact ⟨_, .decl a b⟩
  | T_Return he => obtain ⟨_, a⟩ := he.tr hcov; exact ⟨_, .ret a⟩
  | T_Branch h₀ h₁ h₂ =>
    obtain ⟨_, a⟩ := h₀.tr hcov; obtain ⟨_, b⟩ := h₁.tr hcov; obtain ⟨_, c⟩ := h₂.tr hcov
    exact ⟨_, .branch a b c⟩
  | T_Loop hn hx hs => obtain ⟨_, a⟩ := hs.tr hcov; exact ⟨_, .loop hn hx a⟩

end Forget

/-! ## What the images mean -/

section Meaning
variable (T : Target S)

/-- Applying a closure of `Λ`. -/
def TApply (g w : TVal S) : Prop := ∃ ρ' b, g = .tclo ρ' b ∧ T.ev ρ' b w

mutual
/-- A record implements a closed constraint: a concept's record holds a record
for each of its constraints at its arguments; the field of a `requires` for
a required expression gives, applied to the images of values of the types of
its parameters, the image of the value of the expression there, as its result
is used (`Req.out`). -/
inductive RImpl (Pf : List (Decl S)) : Constr S → TVal S → Prop
  | concept {C : Name} {σs : List (Ty S)} {αs : List Name} {Qs : List (Constr S)}
      {ds : List (TVal S)} :
      Decl.concept αs C Qs ∈ Pf → σs.length = αs.length →
      RImplL Pf (Qs.map (Constr.subst (TSubst.mk αs σs))) ds → RImpl Pf (.concept C σs) (.tuple ds)
  | requires {ps : List (Param S)} {rs : List (Req S)} {fs : List (TVal S)} :
      fs.length = rs.length →
      (∀ (j : Nat) (r : Req S) (f : TVal S), rs[j]? = some r → fs[j]? = some f →
        ∀ vs, VTys Pf vs (ps.map Param.ty) →
        ∀ v, Eval Pf (bindParams ps vs) r.expr v → Apply T.ev f (vs.map vimg) (vimg (r.out v))) →
      RImpl Pf (.requires ps rs) (.tuple fs)
inductive RImplL (Pf : List (Decl S)) : List (Constr S) → List (TVal S) → Prop
  | nil : RImplL Pf [] []
  | cons {Q : Constr S} {Qs : List (Constr S)} {d : TVal S} {ds : List (TVal S)} :
      RImpl Pf Q d → RImplL Pf Qs ds → RImplL Pf (Q :: Qs) (d :: ds)
end

/-- The variables of `Γ` have in `ρ` the images of their values in `η`. -/
def VA (ρ : TEnv S) (η : Env S) (Γ : Ctx S) : Prop :=
  ∀ x τ v, Γ.lookup x = some τ → η.lookup x = some v → ρ.lookup (.loc x) = some (vimg v)

/-- The records of the constraints in scope implement them at `θ`. -/
def RA (Pf : List (Decl S)) (θ : TSubst S) (ρ : TEnv S) (DR : List (Constr S × TVar)) : Prop :=
  ∀ Q a, (Q, a) ∈ DR → ∃ d, ρ.lookup a = some d ∧ RImpl T Pf (Q.subst θ) d

/-- A value implements a declaration: applied (to types, to records of its
constraints at them, and) to the images of values of the types of its
parameters, it gives the image of the value of its body there. -/
def DImpl (Pf : List (Decl S)) : Decl S → TVal S → Prop
  | .func none _ _ ps B, g => ∀ vs, VTys Pf vs (ps.map Param.ty) →
      ∀ v, EBody Pf (bindParams ps vs) B v → Apply T.ev g (vs.map vimg) (vimg v)
  | .func (some h) _ _ ps B, g => ∀ σs, σs.length = h.params.length →
      (∀ Q ∈ h.reqs, Sem Pf (Q.subst (TSubst.mk h.params σs))) →
      ∀ ds, RImplL T Pf (h.reqs.map (Constr.subst (TSubst.mk h.params σs))) ds →
      ∀ vs, VTys Pf vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty) →
      ∀ v, EBody Pf (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v →
      ∃ g₁ g₂, TApply T g g₁ ∧ Apply T.ev g₁ ds g₂ ∧ Apply T.ev g₂ (vs.map vimg) (vimg v)
  | .struct none _ fs (some c), g => ∀ ws vs, VTys Pf ws (fs.map Prod.fst) →
      VTys Pf vs (c.params.map Param.ty) →
      ∀ v, EBody Pf (bindParams c.params vs ++ bindFields fs ws) c.body v →
      Apply T.ev g (vs.map vimg ++ ws.map vimg) (vimg v)
  | .struct (some h) _ fs (some c), g => ∀ σs, σs.length = h.params.length →
      (∀ Q ∈ h.reqs, Sem Pf (Q.subst (TSubst.mk h.params σs))) →
      ∀ ds, RImplL T Pf (h.reqs.map (Constr.subst (TSubst.mk h.params σs))) ds →
      ∀ ws vs, VTys Pf ws ((fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)).map Prod.fst) →
      VTys Pf vs ((c.params.map (Param.subst (TSubst.mk h.params σs))).map Param.ty) →
      ∀ v, EBody Pf (bindParams (c.params.map (Param.subst (TSubst.mk h.params σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)) ws)
        (c.body.subst (TSubst.mk h.params σs)) v →
      ∃ g₁ g₂, TApply T g g₁ ∧ Apply T.ev g₁ ds g₂ ∧
        Apply T.ev g₂ (vs.map vimg ++ ws.map vimg) (vimg v)
  | _, _ => True

/-- Each declaration of `P`, by its place, has in `ρ` a value implementing it. -/
def GA (Pf P : List (Decl S)) (ρ : TEnv S) : Prop :=
  ∀ i d, P[i]? = some d → ∃ g, ρ.lookup (.glob i) = some g ∧ DImpl T Pf d g

end Meaning

/-! ### Lookups and the invariants -/

section Lemmas
variable {T : Target S}

theorem tlookup_cons_ne {β : Type} {a b : TVar} (w : β) (ρ : List (TVar × β)) (h : a ≠ b) :
    ((b, w) :: ρ).lookup a = ρ.lookup a := by
  have e : (a == b) = false := by simpa using h
  simp [List.lookup, e]

theorem tlookup_cons_eq {β : Type} (a : TVar) (w : β) (ρ : List (TVar × β)) :
    ((a, w) :: ρ).lookup a = some w := by
  simp [List.lookup]

theorem tlookup_zip_notin {β : Type} {a : TVar} :
    ∀ (xs : List TVar) (ws : List β) (ρ : List (TVar × β)), (∀ x ∈ xs, x ≠ a) →
      (xs.zip ws ++ ρ).lookup a = ρ.lookup a
  | [], _, _, _ => rfl
  | _ :: _, [], _, _ => rfl
  | x :: xs, w :: ws, ρ, h => by
    simp only [List.zip_cons_cons, List.cons_append]
    rw [tlookup_cons_ne _ _ (fun e => h x (List.mem_cons_self ..) e.symm)]
    exact tlookup_zip_notin xs ws ρ (fun y hy => h y (List.mem_cons_of_mem _ hy))

theorem tlookup_zip_loc {x : Name} {v : Value S} :
    ∀ (ns : List Name) (vs : List (Value S)) (ρ : TEnv S), (ns.zip vs).lookup x = some v →
      ((ns.map TVar.loc).zip (vs.map vimg) ++ ρ).lookup (.loc x) = some (vimg v)
  | [], _, _, h => nomatch h
  | _ :: _, [], _, h => nomatch h
  | n :: ns, w :: ws, ρ, h => by
    have h' : ((n, w) :: ns.zip ws).lookup x = some v := h
    simp only [List.map, List.zip_cons_cons, List.cons_append]
    by_cases e : x = n
    · subst e
      have : w = v := by simpa [List.lookup] using h'
      subst this
      exact tlookup_cons_eq _ _ _
    · have e' : TVar.loc x ≠ TVar.loc n := fun h' => e (by injection h')
      rw [tlookup_cons_ne _ _ e']
      have hx : (x == n) = false := by simpa using e
      simp only [List.lookup, hx] at h'
      exact tlookup_zip_loc ns ws ρ h'

theorem va_zip (ns : List Name) (vs : List (Value S)) (ρ : TEnv S) (Γ : Ctx S) :
    VA ((ns.map TVar.loc).zip (vs.map vimg) ++ ρ) (ns.zip vs) Γ :=
  fun _ _ _ _ h => tlookup_zip_loc ns vs ρ h

theorem va_cons {ρ : TEnv S} {η : Env S} {Γ Γ' : Ctx S} {x : Name} {v : Value S}
    (hΓ : ∀ y τ, y ≠ x → Γ'.lookup y = some τ → Γ.lookup y = some τ) (h : VA ρ η Γ) :
    VA ((.loc x, vimg v) :: ρ) ((x, v) :: η) Γ' := by
  intro y τ w hy hw
  by_cases e : y = x
  · subst e
    have : v = w := by simpa [List.lookup] using hw
    subst this
    exact tlookup_cons_eq _ _ _
  · have e' : TVar.loc y ≠ TVar.loc x := fun h' => e (by injection h')
    rw [tlookup_cons_ne _ _ e']
    have hx : (y == x) = false := by simpa using e
    simp only [List.lookup, hx] at hw
    exact h y τ w (hΓ y τ e hy) hw

theorem ra_zip {Pf : List (Decl S)} {θ : TSubst S} {ρ : TEnv S} {DR : List (Constr S × TVar)}
    (hk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x) (h : RA T Pf θ ρ DR) (ns : List Name)
    (ws : List (TVal S)) : RA T Pf θ ((ns.map TVar.loc).zip ws ++ ρ) DR := by
  intro Q a hm
  obtain ⟨d, hd, hR⟩ := h Q a hm
  refine ⟨d, ?_, hR⟩
  rw [tlookup_zip_notin _ _ _ (fun y hy => ?_)]
  · exact hd
  · obtain ⟨n, _, rfl⟩ := List.mem_map.1 hy
    exact fun e => hk Q a hm n e.symm

theorem ga_zip {Pf P : List (Decl S)} {ρ : TEnv S} (h : GA T Pf P ρ) (xs : List TVar)
    (hx : ∀ x ∈ xs, ∀ i, x ≠ .glob i) (ws : List (TVal S)) : GA T Pf P (xs.zip ws ++ ρ) := by
  intro i d hi
  obtain ⟨g, hg, hD⟩ := h i d hi
  exact ⟨g, by rw [tlookup_zip_notin _ _ _ (fun y hy => hx y hy i)]; exact hg, hD⟩

theorem locs_glob (ns : List Name) : ∀ x ∈ ns.map TVar.loc, ∀ i, x ≠ .glob i := by
  intro x hx i e
  obtain ⟨n, _, rfl⟩ := List.mem_map.1 hx
  cases e

theorem qvars_mem {a : TVar} : ∀ {k : Nat} {Qs : List (Constr S)}, a ∈ qvars k Qs → ∃ j, k ≤ j ∧ a = .req j
  | _, [], h => nomatch h
  | k, _ :: Qs, h => by
    simp only [qvars, List.mem_cons] at h
    rcases h with rfl | h
    · exact ⟨k, Nat.le_refl _, rfl⟩
    · obtain ⟨j, hj, rfl⟩ := qvars_mem h
      exact ⟨j, by omega, rfl⟩

theorem qvars_length : ∀ (k : Nat) (Qs : List (Constr S)), (qvars k Qs).length = Qs.length
  | _, [] => rfl
  | k, _ :: Qs => by simp [qvars, qvars_length (k + 1) Qs]

theorem RImplL.length {Pf : List (Decl S)} :
    ∀ {Qs : List (Constr S)} {ds : List (TVal S)}, RImplL T Pf Qs ds → ds.length = Qs.length
  | _, _, .nil => rfl
  | _, _, .cons _ h => by simp [h.length]

theorem RImplL.get {Pf : List (Decl S)} :
    ∀ {Qs : List (Constr S)} {ds : List (TVal S)}, RImplL T Pf Qs ds →
      ∀ {k : Nat} {Q : Constr S}, Qs[k]? = some Q → ∃ d, ds[k]? = some d ∧ RImpl T Pf Q d
  | _, _, .nil, _, _, h => by simp at h
  | _, _, .cons hd hs, k, _, h => by
    cases k with
    | zero => simp at h; subst h; exact ⟨_, rfl, hd⟩
    | succ k => simp at h; exact hs.get h

/-- The records of a template's constraints, bound to `qvars`. -/
theorem ra_qvars {Pf : List (Decl S)} {θ : TSubst S} (ρ : TEnv S) :
    ∀ {Qs : List (Constr S)} {ds : List (TVal S)} (k : Nat), RImplL T Pf (Qs.map (Constr.subst θ)) ds →
      RA T Pf θ ((qvars k Qs).zip ds ++ ρ) (Qs.zip (qvars k Qs))
  | [], _, _, _ => fun _ _ h => nomatch h
  | Q :: Qs, ds, k, h => by
    cases h with
    | cons hd hs =>
      intro Q' a hm
      simp only [qvars, List.zip_cons_cons, List.mem_cons, Prod.mk.injEq] at hm
      simp only [qvars, List.zip_cons_cons, List.cons_append]
      rcases hm with ⟨rfl, rfl⟩ | hm
      · exact ⟨_, tlookup_cons_eq _ _ _, hd⟩
      · obtain ⟨d, hd', hR⟩ := ra_qvars ρ (k + 1) hs Q' a hm
        have ha := qvars_mem (List.of_mem_zip hm).2
        obtain ⟨j, hj, rfl⟩ := ha
        refine ⟨d, ?_, hR⟩
        rw [tlookup_cons_ne _ _ (fun e => by injection e; omega)]
        exact hd'

theorem qvars_notloc {k : Nat} {Qs : List (Constr S)} :
    ∀ Q a, (Q, a) ∈ Qs.zip (qvars k Qs) → ∀ x, a ≠ .loc x := by
  intro Q a hm x e
  obtain ⟨j, _, rfl⟩ := qvars_mem (List.of_mem_zip hm).2
  cases e

theorem qvars_glob {k : Nat} {Qs : List (Constr S)} : ∀ x ∈ qvars k Qs, ∀ i, x ≠ .glob i := by
  intro x hx i e
  obtain ⟨j, _, rfl⟩ := qvars_mem hx
  cases e

theorem evl_length {ev : TEnv S → Tm S → TVal S → Prop} {ρ : TEnv S} :
    ∀ {ts : List (Tm S)} {ws : List (TVal S)}, EvL ev ρ ts ws → ws.length = ts.length
  | _, _, .nil => rfl
  | _, _, .cons _ h => by simp [evl_length h]

theorem evl_append {ev : TEnv S → Tm S → TVal S → Prop} {ρ : TEnv S} :
    ∀ {ts ts' : List (Tm S)} {ws ws' : List (TVal S)}, EvL ev ρ ts ws → EvL ev ρ ts' ws' →
      EvL ev ρ (ts ++ ts') (ws ++ ws')
  | _, _, _, _, .nil, h => h
  | _, _, _, _, .cons h1 h2, h => .cons h1 (evl_append h2 h)

theorem evl_get {ev : TEnv S → Tm S → TVal S → Prop} {ρ : TEnv S} :
    ∀ {ts : List (Tm S)} {ws : List (TVal S)}, ts.length = ws.length →
      (∀ (k : Nat) (t : Tm S) (w : TVal S), ts[k]? = some t → ws[k]? = some w → ev ρ t w) →
      EvL ev ρ ts ws
  | [], [], _, _ => .nil
  | [], _ :: _, h, _ => by simp at h
  | _ :: _, [], h, _ => by simp at h
  | t :: ts, w :: ws, hl, h =>
    .cons (h 0 t w rfl rfl) (evl_get (by simpa using hl) (fun k t' w' h1 h2 => h (k + 1) t' w' h1 h2))

theorem evl_projs {ρ : TEnv S} {t : Tm S} {ws : List (TVal S)} (h : T.ev ρ t (.tuple ws)) :
    EvL T.ev ρ (projs ws.length t) ws := by
  refine evl_get (by simp [projs]) (fun k t' w h1 h2 => ?_)
  have hk : k < ws.length := by
    rcases Nat.lt_or_ge k ws.length with hk | hk
    · exact hk
    · rw [List.getElem?_eq_none hk] at h2; cases h2
  simp only [projs, List.getElem?_map, List.getElem?_range hk, Option.map_some,
    Option.some.injEq] at h1
  subst h1
  exact T.proj h h2

theorem evl_lams {ρ : TEnv S} (xs : List TVar) :
    ∀ Fs : List (Tm S), EvL T.ev ρ (Fs.map (.lam xs)) (Fs.map (.clo ρ xs))
  | [] => .nil
  | _ :: Fs => .cons T.lam (evl_lams xs Fs)

theorem TrReqs.length {P : List (Decl S)} {DR : List (Constr S × TVar)} {Γ : Ctx S} :
    ∀ {rs : List (Req S)} {Fs : List (Tm S)}, TrReqs P DR Γ rs Fs → Fs.length = rs.length
  | _, _, .nil => rfl
  | _, _, .cons _ h => by simp [h.length]
  | _, _, .conv _ _ h => by simp [h.length]

/-- A value converted to its own type is itself. -/
theorem Value.conv_vty {Pf : List (Decl S)} {v : Value S} {τ : Ty S} (h : VTy Pf v τ) :
    v.conv τ = v := by
  cases τ with
  | atom b =>
    obtain ⟨c, rfl, rfl⟩ := vty_atom h
    simp only [Value.conv, S.castFn_self]
  | var α => exact Value.conv_not_atom (τ := .var α) (fun _ h => nomatch h) v
  | str O => exact Value.conv_not_atom (τ := .str O) (fun _ h => nomatch h) v
  | app O σs => exact Value.conv_not_atom (τ := .app O σs) (fun _ h => nomatch h) v

/-- The image of a conversion evaluates to the image of the converted value:
the target's cast at atoms; at a type parameter the value is of the type it
is converted to. -/
theorem convTm_ev {Pf : List (Decl S)} {θ : TSubst S} {ρ : TEnv S} {t : Tm S} {v : Value S}
    {τ' τ : Ty S} (hc : Casts τ' τ) (hv : VTy Pf v (τ'.subst θ)) (ht : T.ev ρ t (vimg v)) :
    T.ev ρ (convTm τ t) (vimg (v.conv (τ.subst θ))) := by
  cases hc with
  | atom _ =>
    obtain ⟨c, rfl, _⟩ := vty_atom hv
    exact T.cast ht
  | var α => rw [Value.conv_vty hv]; exact ht
  | str O => rw [Value.conv_vty hv]; exact ht
  | app O σs => rw [Value.conv_vty hv]; exact ht

theorem vimg_tuple (vs : List (Value S)) : vimg (.tuple vs) = .tuple (vs.map vimg) := by
  simp only [vimg, vimgL_eq]

end Lemmas

/-! ## Agreement of an expression, by induction over its image

At a substitution `θ` (the types of an instance), in declarations `P` before
the point whose values in `ρ` implement them (`GA`), with records in `ρ`
implementing the constraints in scope (`RA`), variables in `ρ` holding the
images of their values (`VA`): what the dynamic rules give for `e[θ]`, the
target gives for `⟦e⟧`.  The facts the dynamic rules alone do not give (that
a value has its type, that the definition the typing picked has the value
that evaluation found) come from `Jlt.Instances` (`prog3_e`, `call_unique`). -/

section Agree
variable (T : Target S)

theorem agr_n {Pf P : List (Decl S)} (H : Hyp Pf P) {θ : TSubst S}
    {DR : List (Constr S × TVar)} {ρ : TEnv S} (hR : RA T Pf θ ρ DR)
    {Q : Constr S} {t : Tm S} (h : NTr P DR Q t) : ∃ d, T.ev ρ t d ∧ RImpl T Pf (Q.subst θ) d := by
  induction h with
  | here hm => obtain ⟨d, hd, hR'⟩ := hR _ _ hm; exact ⟨d, T.var hd, hR'⟩
  | @unfold C σs αs Qs Q Q' k t _ hc hk he ih =>
    subst he
    obtain ⟨d, hd, hRd⟩ := ih
    simp only [Constr.subst] at hRd
    cases hRd with
    | concept hc' hlen hall =>
      obtain ⟨rfl, rfl⟩ := H.uniq.concept (H.sub _ hc) hc'
      obtain ⟨_, hQ⟩ := wf_concept H.wf (H.sub _ hc)
      have hl := hlen
      simp only [Ty.substL_eq, List.length_map] at hl
      have hk' : (Qs.map (Constr.subst (TSubst.mk αs (Ty.substL θ σs))))[k]? =
          some (Q.subst (TSubst.mk αs (Ty.substL θ σs))) := by
        simp [List.getElem?_map, hk]
      obtain ⟨d', hd', hR'⟩ := hall.get hk'
      refine ⟨d', T.proj hd hd', ?_⟩
      rw [Constr.subst_comp θ hl (hQ _ (List.mem_of_getElem? hk))]
      rwa [Ty.substL_eq] at hR'

mutual
theorem agr_e {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    (hDk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr P DR Γ e τ t) :
    ∀ {ρ : TEnv S} {η : Env S} {G : List (Expr S)}, RA T Pf θ ρ DR → GA T Pf P ρ →
      Agree Pf η (Γ.substC θ) → VA ρ η Γ → e.Guarded G → GOK3 Pf θ η G →
      ∀ v, Eval Pf η (e.subst θ) v → T.ev ρ t (vimg v) :=
  match h with
  | .var hl => fun _ _ _ hV _ _ v hv => by
    simp only [Expr.subst] at hv
    cases hv with
    | E_Var hl' => exact T.var (hV _ _ _ hl hl')
  | .const _ => fun _ _ _ _ _ _ v hv => by
    simp only [Expr.subst] at hv
    cases hv
    exact T.const
  | .cid _ _ => fun _ _ _ _ _ _ v hv => by
    simp only [Expr.subst] at hv
    cases hv
    exact T.const
  | .un _ he => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_Un h1 hw =>
      subst hw
      exact T.un (agr_e H hΔ hΔs hDR hDk he hR hGA hA hV hg hG _ h1)
  | .bin _ h₁ h₂ => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_Op e1 e2 hw =>
      subst hw
      exact T.bin (agr_e H hΔ hΔs hDR hDk h₁ hR hGA hA hV hg.1 hG _ e1)
        (agr_e H hΔ hΔs hDR hDk h₂ hR hGA hA hV hg.2 hG _ e2)
  | .pbin _ h₁ h₂ => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_POp e1 e2 hp =>
      exact T.pbin (agr_e H hΔ hΔs hDR hDk h₁ hR hGA hA hV hg.1 hG _ e1)
        (agr_e H hΔ hΔs hDR hDk h₂ hR hGA hA hV hg.2.1 hG _ e2) hp
  | .cond h₀ h₁ h₂ => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_True e0 e1 =>
      exact T.if_true (agr_e H hΔ hΔs hDR hDk h₀ hR hGA hA hV hg.1 hG _ e0)
        (agr_e H hΔ hΔs hDR hDk h₁ hR hGA hA hV hg.2.1 (gok3_then e0 hG) _ e1)
    | E_False e0 e2 =>
      exact T.if_false (agr_e H hΔ hΔs hDR hDk h₀ hR hGA hA hV hg.1 hG _ e0)
        (agr_e H hΔ hΔs hDR hDk h₂ hR hGA hA hV hg.2.2 (gok3_else e0 hG) _ e2)
  | .cast he hc => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst] at hv
    cases hv with
    | E_Cast h1 hw =>
      subst hw
      obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs (he.typed hDR) hA hg hG
      obtain rfl := hu₀ _ h1
      exact convTm_ev (T := T) hc hvt₀ (agr_e H hΔ hΔs hDR hDk he hR hGA hA hV hg hG _ h1)
  | @Tr.call _ _ _ _ f ts es τ ps B i As hi hts ha => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    have hm := List.mem_of_getElem? hi
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hg hG
    have hargs := agr_args H hΔ hΔs hDR hDk ha hR hGA hA hV hg hG vs hE.args
    subst hts
    obtain ⟨_, hpc, _⟩ := wf_func H.wf (H.sub _ hm)
    have hts' : Ty.substL θ (ps.map Param.ty) = ps.map Param.ty := by
      rw [Ty.substL_eq]; exact closed_map θ hpc
    rw [hts'] at hvs
    obtain ⟨vd, hb, _, hu⟩ := H.total _ hm vs hvs
    simp only [Expr.subst] at hv
    rw [hts'] at hv
    have e := call_unique H.coh (.inl ⟨_, H.sub _ hm, rfl⟩) hE hvs hb hu v hv
    subst e
    obtain ⟨g, hgl, hD⟩ := hGA i _ hi
    obtain ⟨ρ', xs, b, rfl, hl, hb'⟩ := hD vs hvs _ hb
    exact T.app (T.var hgl) hargs hl hb'
  | @Tr.use _ _ _ _ f ts es τ' τ αs Qs ps B σs i Rs As hi hlen hQ hts ha hτ =>
    fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    have hm := List.mem_of_getElem? hi
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hg hG
    have hargs := agr_args H hΔ hΔs hDR hDk ha hR hGA hA hV hg hG vs hE.args
    obtain ⟨_, hQw, hpw, hτw⟩ := wf_template H.wf (H.sub _ hm)
    obtain ⟨ds, hds, hRI⟩ := agr_entall H hΔ hΔs hDR hDk hQ hR hGA (shaped_map _ hQw)
    subst hts hτ
    rw [constrs_comp θ hlen hQw] at hRI
    have hlen' : (σs.map (Ty.subst θ)).length = αs.length := by simpa using hlen
    rw [targs_comp θ hlen hpw] at hvs
    have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := sem_entall H hΔ hΔs ((TrEntAll.ent hDR hQ)) (shaped_map _ hQw) _
        (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_comp θ hlen (hQw Q hQm)] at this
    obtain ⟨vd, hb, _, hu⟩ := H.total _ hm (σs.map (Ty.subst θ)) hlen' hsem vs hvs
    have hi' : (Decl.func (some ⟨αs, Qs⟩) τ f ps B).inst (σs.map (Ty.subst θ)) =
        some (.func none (τ.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) f
          (ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ)))))
          (B.subst (TSubst.mk αs (σs.map (Ty.subst θ))))) := by
      simp only [Decl.inst, Decl.subst]; simp only [hlen', ↓reduceIte]
    simp only [Expr.subst] at hv
    rw [targs_comp θ hlen hpw] at hv
    have e := call_unique H.coh (.inr ⟨_, _, _, _, _, _, H.sub _ hm, hi', rfl⟩) hE hvs hb hu v hv
    subst e
    obtain ⟨g, hgl, hD⟩ := hGA i _ hi
    obtain ⟨g₁, g₂, ⟨ρ₁, b₁, rfl, hb₁⟩, ⟨ρ₂, xs₂, b₂, rfl, hl₂, hb₂⟩, ⟨ρ₃, xs₃, b₃, rfl, hl₃, hb₃⟩⟩ :=
      hD (σs.map (Ty.subst θ)) hlen' hsem ds hRI vs hvs _ hb
    exact T.app (T.app (T.tapp (T.var hgl) hb₁) hds hl₂ hb₂) hargs hl₃ hb₃
  | @Tr.req _ _ _ _ _ ps rs r τ es j tq As hN hj ha he => fun hR hGA hA hV hg hG v hv => by
    subst he
    obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hΔs (hN.names hDR)
    have hrs : ReqShape ps r := hsh _ (List.mem_of_getElem? hj)
    have hlen : es.length = ps.length := by simpa using (ha.typed hDR).length
    have hgl := req_guard hrs hnd hlen hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hgl hG
    have hargs := agr_args H hΔ hΔs hDR hDk ha hR hGA hA hV hgl hG vs hE.args
    obtain ⟨d, hd, hRd⟩ := agr_n T H hR hN
    simp only [Constr.subst] at hRd
    cases hRd with
    | requires hfl hf =>
      rename_i fs
      have hj' : (rs.map (Req.subst θ))[j]? = some ((⟨r, .sameAs, τ⟩ : Req S).subst θ) := by
        simp [List.getElem?_map, hj]
      have hjl : j < fs.length := by
        rw [hfl, List.length_map]
        rcases Nat.lt_or_ge j rs.length with h' | h'
        · exact h'
        · rw [List.getElem?_eq_none h'] at hj; cases hj
      obtain ⟨f, hfj⟩ : ∃ f, fs[j]? = some f := ⟨_, List.getElem?_eq_getElem hjl⟩
      rw [Expr.substL_eq] at hE
      rw [Ty.substL_eq, ← tys_subst] at hvs
      have hv' := (req_eval hrs hnd hlen hE).2 hv
      obtain ⟨ρ', xs, b, rfl, hl, hb⟩ := hf j _ f hj' hfj vs hvs v hv'
      exact T.app (T.proj hd hfj) hargs hl hb
  | @Tr.conv _ _ _ _ _ ps rs r τ es j tq As hN hj ha he => fun hR hGA hA hV hg hG v hv => by
    subst he
    simp only [Expr.Guarded] at hg
    obtain ⟨hnd, hsh⟩ := names_shaped H.sub H.wf hΔs (hN.names hDR)
    have hrs : ReqShape ps r := hsh _ (List.mem_of_getElem? hj)
    have hlen : es.length = ps.length := by simpa using (ha.typed hDR).length
    have hgl := req_guard hrs hnd hlen hg
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hgl hG
    have hargs := agr_args H hΔ hΔs hDR hDk ha hR hGA hA hV hgl hG vs hE.args
    obtain ⟨d, hd, hRd⟩ := agr_n T H hR hN
    simp only [Constr.subst] at hRd
    cases hRd with
    | requires hfl hf =>
      rename_i fs
      have hj' : (rs.map (Req.subst θ))[j]? = some ((⟨r, .convertibleTo, τ⟩ : Req S).subst θ) := by
        simp [List.getElem?_map, hj]
      have hjl : j < fs.length := by
        rw [hfl, List.length_map]
        rcases Nat.lt_or_ge j rs.length with h' | h'
        · exact h'
        · rw [List.getElem?_eq_none h'] at hj; cases hj
      obtain ⟨f, hfj⟩ : ∃ f, fs[j]? = some f := ⟨_, List.getElem?_eq_getElem hjl⟩
      rw [Expr.substL_eq] at hE
      rw [Ty.substL_eq, ← tys_subst] at hvs
      simp only [Expr.subst] at hv
      cases hv with
      | E_Cast h1 hw =>
        subst hw
        have hv' := (req_eval hrs hnd hlen hE).2 h1
        obtain ⟨ρ', xs, b, rfl, hl, hb⟩ := hf j _ f hj' hfj vs hvs _ hv'
        exact T.app (T.proj hd hfj) hargs hl hb
  | @Tr.ocall _ _ _ _ O e es fs τ ps B i t As he hi ha => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    have hm := List.mem_of_getElem? hi
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs (he.typed hDR) hA hg.1 hG
    have ht0 := agr_e H hΔ hΔs hDR hDk he hR hGA hA hV hg.1 hG v₀ hv₀
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hg.2 hG
    have hargs := agr_args H hΔ hΔs hDR hDk ha hR hGA hA hV hg.2 hG vs hE.args
    simp only [Ty.subst] at hvt₀
    obtain ⟨ws, fs', c', rfl, hm', hws⟩ := vty_str hvt₀
    obtain ⟨_, rfl, _⟩ := H.uniq.struct (H.sub _ hm) hm'
    obtain ⟨_, _, hcw⟩ := wf_struct H.wf (H.sub _ hm)
    obtain ⟨hpw, _⟩ := hcw _ _ _ rfl
    rw [Ty.substL_eq, closed_map θ hpw] at hvs
    simp only [Expr.subst, Ty.subst] at hv
    cases hv with
    | E_ObjCall he' hm'' ha' hb' =>
      have e1 := hu₀ _ he'
      injection e1 with e1
      obtain ⟨_, rfl, hc⟩ := H.uniq.struct (H.sub _ hm) hm''
      injection hc with hc
      injection hc with hτ' hps' hB'
      subst hτ' hps' hB'
      rw [hE.uniq ha', e1] at hb'
      obtain ⟨g, hgl, hD⟩ := hGA i _ hi
      obtain ⟨ρ', xs, b, rfl, hl, hb⟩ := hD _ vs hws hvs _ hb'
      rw [vimg_tuple] at ht0
      have hpr := evl_projs ht0
      have hfl : (ws.map vimg).length = fs.length := by simpa using hws.length
      rw [hfl] at hpr
      exact T.app (T.var hgl) (evl_append hargs hpr) hl hb
  | @Tr.ouse _ _ _ _ O σs e es αs Qs fs τ τ' ps B i t Rs As he hi hlen hQ ha hτ =>
    fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    have hm := List.mem_of_getElem? hi
    obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs (he.typed hDR) hA hg.1 hG
    have ht0 := agr_e H hΔ hΔs hDR hDk he hR hGA hA hV hg.1 hG v₀ hv₀
    obtain ⟨vs, hE, hvs⟩ := prog3_args H hΔ hΔs (ha.typed hDR) hA hg.2 hG
    have hargs := agr_args H hΔ hΔs hDR hDk ha hR hGA hA hV hg.2 hG vs hE.args
    obtain ⟨_, hQw, hfw, hcw⟩ := wf_struct_t H.wf (H.sub _ hm)
    obtain ⟨ds, hds, hRI⟩ := agr_entall H hΔ hΔs hDR hDk hQ hR hGA (shaped_map _ hQw)
    subst hτ
    rw [constrs_comp θ hlen hQw] at hRI
    simp only [Ty.subst, Ty.substL_eq] at hvt₀
    obtain ⟨ws, hd', fs', c', rfl, hm', _, hws⟩ := vty_app hvt₀
    obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct (H.sub _ hm) hm'
    cases hh
    obtain ⟨hpw, _⟩ := hcw _ _ _ rfl
    have hlen' : (σs.map (Ty.subst θ)).length = αs.length := by simpa using hlen
    rw [targs_comp θ hlen hpw] at hvs
    have hsem : ∀ Q ∈ Qs, Sem Pf (Q.subst (TSubst.mk αs (σs.map (Ty.subst θ)))) := by
      intro Q hQm
      have := sem_entall H hΔ hΔs ((TrEntAll.ent hDR hQ)) (shaped_map _ hQw) _
        (List.mem_map.2 ⟨Q, hQm, rfl⟩)
      rwa [Constr.subst_comp θ hlen (hQw Q hQm)] at this
    have hi' : (Decl.struct (some ⟨αs, Qs⟩) O fs (some ⟨τ, ps, B⟩)).inst (σs.map (Ty.subst θ)) =
        some (.struct none O (fs.map fun f => (f.1.subst (TSubst.mk αs (σs.map (Ty.subst θ))), f.2))
          (some ⟨τ.subst (TSubst.mk αs (σs.map (Ty.subst θ))),
            ps.map (Param.subst (TSubst.mk αs (σs.map (Ty.subst θ)))),
            B.subst (TSubst.mk αs (σs.map (Ty.subst θ)))⟩)) := by
      simp only [Decl.inst, Decl.subst, Option.map, CallOp.subst]; simp only [hlen', ↓reduceIte]
    simp only [Expr.subst, Ty.subst, Ty.substL_eq] at hv
    cases hv with
    | E_ObjUse he' hm'' hi'' ha' hb' =>
      have e1 := hu₀ _ he'
      injection e1 with e1
      obtain ⟨hh, rfl, rfl⟩ := H.uniq.struct (H.sub _ hm) hm''
      cases hh
      rw [hi'] at hi''
      simp only [Option.some.injEq, Decl.struct.injEq, CallOp.mk.injEq, true_and] at hi''
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hi''
      rw [hE.uniq ha', e1] at hb'
      obtain ⟨g, hgl, hD⟩ := hGA i _ hi
      obtain ⟨g₁, g₂, ⟨ρ₁, b₁, rfl, hb₁⟩, ⟨ρ₂, xs₂, b₂, rfl, hl₂, hb₂⟩, ⟨ρ₃, xs₃, b₃, rfl, hl₃, hb₃⟩⟩ :=
        hD (σs.map (Ty.subst θ)) hlen' hsem ds hRI _ vs hws hvs _ hb'
      rw [vimg_tuple] at ht0
      have hpr := evl_projs ht0
      have hfl : (ws.map vimg).length = fs.length := by simpa using hws.length
      rw [hfl] at hpr
      exact T.app (T.app (T.tapp (T.var hgl) hb₁) hds hl₂ hb₂) (evl_append hargs hpr) hl₃ hb₃
  | .agg _ ha => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst, Ty.subst] at hv
    cases hv with
    | E_Agg ha' =>
      rw [vimg_tuple]
      exact T.tuple (agr_args H hΔ hΔs hDR hDk ha hR hGA hA hV hg hG _ ha')
  | .aggUse _ _ _ ha => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    simp only [Expr.subst, Ty.subst] at hv
    cases hv with
    | E_Agg ha' =>
      rw [vimg_tuple]
      exact T.tuple (agr_args H hΔ hΔs hDR hDk ha hR hGA hA hV hg hG _ ha')
  | .mem he hm _ hk => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    have ht := fun w hw => agr_e H hΔ hΔs hDR hDk he hR hGA hA hV hg hG w hw
    simp only [Expr.subst, Ty.subst] at hv
    cases hv with
    | E_Mem he' hO hm' hk' hw' =>
      simp only [Ty.head, Option.some.injEq] at hO
      subst hO
      obtain ⟨_, rfl, _⟩ := H.uniq.struct hm' (H.sub _ hm)
      rw [hk] at hk'
      cases hk'
      have ht' := ht _ he'
      rw [vimg_tuple] at ht'
      exact T.proj ht' (by simp [List.getElem?_map, hw'])
  | .memUse he hm _ _ hk _ => fun hR hGA hA hV hg hG v hv => by
    simp only [Expr.Guarded] at hg
    have ht := fun w hw => agr_e H hΔ hΔs hDR hDk he hR hGA hA hV hg hG w hw
    simp only [Expr.subst, Ty.subst] at hv
    cases hv with
    | E_Mem he' hO hm' hk' hw' =>
      simp only [Ty.head, Option.some.injEq] at hO
      subst hO
      obtain ⟨_, rfl, _⟩ := H.uniq.struct hm' (H.sub _ hm)
      rw [hk] at hk'
      cases hk'
      have ht' := ht _ he'
      rw [vimg_tuple] at ht'
      exact T.proj ht' (by simp [List.getElem?_map, hw'])
termination_by structural h

theorem agr_args {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    (hDk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x)
    {Γ : Ctx S} {es : List (Expr S)} {τs : List (Ty S)} {As : List (Tm S)}
    (h : TrArgs P DR Γ es τs As) :
    ∀ {ρ : TEnv S} {η : Env S} {G : List (Expr S)}, RA T Pf θ ρ DR → GA T Pf P ρ →
      Agree Pf η (Γ.substC θ) → VA ρ η Γ → Expr.GuardedL G es → GOK3 Pf θ η G →
      ∀ vs, EArgs Pf η (Expr.substL θ es) vs → EvL T.ev ρ As (vs.map vimg) :=
  match h with
  | .nil => fun _ _ _ _ _ _ vs hv => by
    simp only [Expr.substL] at hv
    cases hv
    exact .nil
  | .cons he hs => fun hR hGA hA hV hg hG vs hv => by
    simp only [Expr.GuardedL] at hg
    simp only [Expr.substL] at hv
    cases hv with
    | cons h1 h2 =>
      exact .cons (agr_e H hΔ hΔs hDR hDk he hR hGA hA hV hg.1 hG _ h1)
        (agr_args H hΔ hΔs hDR hDk hs hR hGA hA hV hg.2 hG _ h2)
termination_by structural h

theorem agr_ent {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    (hDk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x)
    {Q : Constr S} {t : Tm S} (h : TrEnt P DR Q t) :
    ∀ {ρ : TEnv S}, RA T Pf θ ρ DR → GA T Pf P ρ → Q.Shaped →
      ∃ d, T.ev ρ t d ∧ RImpl T Pf (Q.subst θ) d :=
  match h with
  | .named hN => fun hR _ _ => agr_n T H hR hN
  | @TrEnt.concept _ _ _ C σs αs Qs Rs hc hl hQ => fun hR hGA _ => by
    obtain ⟨_, hQw⟩ := wf_concept H.wf (H.sub _ hc)
    obtain ⟨ds, hds, hRI⟩ := agr_entall H hΔ hΔs hDR hDk hQ hR hGA (shaped_map _ hQw)
    rw [constrs_comp θ hl hQw] at hRI
    refine ⟨_, T.tuple hds, ?_⟩
    simp only [Constr.subst, Ty.substL_eq]
    exact .concept (H.sub _ hc) (by simpa using hl) hRI
  | @TrEnt.req _ _ _ ps rs Fs hr => fun hR hGA hsh => by
    obtain ⟨_, hshape⟩ := hsh
    refine ⟨_, T.tuple (evl_lams (locs ps) Fs), ?_⟩
    simp only [Constr.subst]
    refine .requires (by simp [hr.length]) (fun j r f hj hf vs hvs v hv => ?_)
    rw [List.getElem?_map] at hj hf
    obtain ⟨r0, hr0, rfl⟩ := Option.map_eq_some_iff.1 hj
    obtain ⟨F, hF, rfl⟩ := Option.map_eq_some_iff.1 hf
    refine ⟨_, locs ps, F, rfl, ?_, ?_⟩
    · have := hvs.length
      simp only [List.length_map] at this
      simp [locs, this]
    · exact agr_reqs H hΔ hΔs hDR hDk hr ps _ rfl (fun r hr => (hshape r hr).guarded) hR hGA
        j r0 F hr0 hF vs hvs v hv
termination_by structural h

theorem agr_entall {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    (hDk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x)
    {Qs : List (Constr S)} {Rs : List (Tm S)} (h : TrEntAll P DR Qs Rs) :
    ∀ {ρ : TEnv S}, RA T Pf θ ρ DR → GA T Pf P ρ → (∀ Q ∈ Qs, Q.Shaped) →
      ∃ ds, EvL T.ev ρ Rs ds ∧ RImplL T Pf (Qs.map (Constr.subst θ)) ds :=
  match h with
  | .nil => fun _ _ _ => ⟨[], .nil, .nil⟩
  | .cons he hs => fun hR hGA hsh => by
    obtain ⟨d, hd, hRd⟩ := agr_ent H hΔ hΔs hDR hDk he hR hGA (hsh _ (List.mem_cons_self ..))
    obtain ⟨ds, hds, hRds⟩ := agr_entall H hΔ hΔs hDR hDk hs hR hGA
      (fun Q h => hsh Q (List.mem_cons_of_mem _ h))
    exact ⟨d :: ds, .cons hd hds, .cons hRd hRds⟩
termination_by structural h

theorem agr_reqs {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    (hDk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x)
    {Γ : Ctx S} {rs : List (Req S)} {Fs : List (Tm S)} (h : TrReqs P DR Γ rs Fs) :
    ∀ (ps : List (Param S)) (ρ : TEnv S), Γ = ctx ps → (∀ r ∈ rs, r.expr.Guarded []) →
      RA T Pf θ ρ DR → GA T Pf P ρ →
      ∀ (j : Nat) (r : Req S) (F : Tm S), rs[j]? = some r → Fs[j]? = some F →
      ∀ vs, VTys Pf vs ((ps.map (Param.subst θ)).map Param.ty) →
      ∀ v, Eval Pf (bindParams (ps.map (Param.subst θ)) vs) (r.expr.subst θ) v →
      T.ev ((locs ps).zip (vs.map vimg) ++ ρ) F (vimg ((r.subst θ).out v)) :=
  match h with
  | .nil => fun _ _ _ _ _ _ _ _ _ hj => by simp at hj
  | .cons hr hs => fun ps ρ hΓ hg hR hGA j r F hj hF vs hvs v hv => by
    cases j with
    | zero =>
      simp only [List.getElem?_cons_zero, Option.some.injEq] at hj hF
      subst hj hF
      have hA : Agree Pf (bindParams (ps.map (Param.subst θ)) vs) (Γ.substC θ) := by
        rw [hΓ, ← ctx_subst]; exact agree_params hvs
      have hV : VA ((locs ps).zip (vs.map vimg) ++ ρ) (bindParams (ps.map (Param.subst θ)) vs) Γ := by
        unfold bindParams
        rw [names_subst]
        exact va_zip (ps.map Param.name) vs ρ Γ
      exact agr_e H hΔ hΔs hDR hDk hr (ra_zip hDk hR _ _) (ga_zip hGA _ (locs_glob _) _) hA hV
        (hg _ (List.mem_cons_self ..)) (gok3_nil _ _ _) v hv
    | succ j =>
      exact agr_reqs H hΔ hΔs hDR hDk hs ps ρ hΓ (fun r h => hg r (List.mem_cons_of_mem _ h)) hR hGA j r F
        (by simpa using hj) (by simpa using hF) vs hvs v hv
  | .conv hr hc hs => fun ps ρ hΓ hg hR hGA j r F hj hF vs hvs v hv => by
    cases j with
    | zero =>
      simp only [List.getElem?_cons_zero, Option.some.injEq] at hj hF
      subst hj hF
      have hA : Agree Pf (bindParams (ps.map (Param.subst θ)) vs) (Γ.substC θ) := by
        rw [hΓ, ← ctx_subst]; exact agree_params hvs
      have hV : VA ((locs ps).zip (vs.map vimg) ++ ρ) (bindParams (ps.map (Param.subst θ)) vs) Γ := by
        unfold bindParams
        rw [names_subst]
        exact va_zip (ps.map Param.name) vs ρ Γ
      have hg0 := hg _ (List.mem_cons_self ..)
      obtain ⟨v₀, hv₀, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs (hr.typed hDR) hA hg0 (gok3_nil _ _ _)
      obtain rfl := hu₀ _ hv
      exact convTm_ev (T := T) hc.casts hvt₀ (agr_e H hΔ hΔs hDR hDk hr (ra_zip hDk hR _ _)
        (ga_zip hGA _ (locs_glob _) _) hA hV hg0 (gok3_nil _ _ _) _ hv)
    | succ j =>
      exact agr_reqs H hΔ hΔs hDR hDk hs ps ρ hΓ (fun r h => hg r (List.mem_cons_of_mem _ h)) hR hGA j r F
        (by simpa using hj) (by simpa using hF) vs hvs v hv
termination_by structural h
end

end Agree

section AgreeBody
variable (T : Target S)

theorem agr_step {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    (hDk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x)
    {Γ : Ctx S} {x : Name} {s : Step S} {τ : Ty S} {t : Tm S} (h : TrStep P DR Γ x s τ t)
    {ρ : TEnv S} {η : Env S} (hR : RA T Pf θ ρ DR) (hGA : GA T Pf P ρ)
    (hA : Agree Pf η (Γ.substC θ)) (hV : VA ρ η Γ) (hg : s.Guarded)
    (v : Value S) (hv : EStep Pf η (s.subst θ) v) : T.ev ρ t (vimg v) := by
  cases h with
  | assign he =>
    simp only [Step.subst] at hv
    cases hv with
    | E_Assign h1 => exact agr_e T H hΔ hΔs hDR hDk he hR hGA hA hV hg (gok3_nil _ _ _) _ h1
  | ite h₀ h₁ h₂ =>
    simp only [Step.Guarded] at hg
    simp only [Step.subst] at hv
    cases hv with
    | E_StepTrue e0 e1 =>
      have hG := gok3_then e0 (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      exact T.if_true (agr_e T H hΔ hΔs hDR hDk h₀ hR hGA hA hV hg.1 (gok3_nil _ _ _) _ e0)
        (agr_e T H hΔ hΔs hDR hDk h₁ hR hGA hA hV hg.2.1 hG _ e1)
    | E_StepFalse e0 e2 =>
      have hG := gok3_else e0 (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      exact T.if_false (agr_e T H hΔ hΔs hDR hDk h₀ hR hGA hA hV hg.1 (gok3_nil _ _ _) _ e0)
        (agr_e T H hΔ hΔs hDR hDk h₂ hR hGA hA hV hg.2.2 hG _ e2)

/-- **Agreement of a body.** -/
theorem agr_body {Pf P : List (Decl S)} (H : Hyp Pf P) {Δ : List (Constr S)} {θ : TSubst S}
    (hΔ : ∀ Q ∈ Δ, Sem Pf (Q.subst θ)) (hΔs : ∀ Q ∈ Δ, Q.Shaped)
    {DR : List (Constr S × TVar)} (hDR : ∀ Q a, (Q, a) ∈ DR → Q ∈ Δ)
    (hDk : ∀ Q a, (Q, a) ∈ DR → ∀ x, a ≠ .loc x)
    {Γ : Ctx S} {B : Body S} {τ : Ty S} {t : Tm S} (h : TrBody P DR Γ B τ t) :
    ∀ {ρ : TEnv S} {η : Env S} {ro : List Name}, RA T Pf θ ρ DR → GA T Pf P ρ →
      Agree Pf η (Γ.substC θ) → VA ρ η Γ → B.Cond ro →
      ∀ v, EBody Pf η (B.subst θ) v → T.ev ρ t (vimg v) := by
  induction h with
  | @decl Γ σ x e B τ te tB he _ ih =>
    intro ρ η ro hR hGA hA hV hc v hv
    simp only [Body.Cond] at hc
    simp only [Body.subst] at hv
    cases hv with
    | E_Decl h1 h2 =>
      rename_i v₁
      obtain ⟨v₀, _, hvt₀, hu₀⟩ := prog3_e H hΔ hΔs (he.typed hDR) hA hc.1 (gok3_nil _ _ _)
      obtain rfl := hu₀ _ h1
      have hte := agr_e T H hΔ hΔs hDR hDk he hR hGA hA hV hc.1 (gok3_nil _ _ _) _ h1
      have hV' : VA ((.loc x, vimg v₁) :: ρ) ((x, v₁) :: η) ((x, σ) :: Γ) := by
        refine va_cons (fun y τ' hy hl => ?_) hV
        have hyx : (y == x) = false := by simpa using hy
        simpa [List.lookup, hyx] using hl
      exact T.app T.lam (.cons hte .nil) rfl
        (ih (ra_zip hDk hR [x] [vimg v₁]) (ga_zip hGA [.loc x] (locs_glob [x]) [vimg v₁])
          (agree_cons hA hvt₀) hV' hc.2 _ h2)
  | ret he =>
    intro ρ η ro hR hGA hA hV hc v hv
    simp only [Body.Cond] at hc
    simp only [Body.subst] at hv
    cases hv with
    | E_Return h1 => exact agr_e T H hΔ hΔs hDR hDk he hR hGA hA hV hc (gok3_nil _ _ _) _ h1
  | branch h₀ h₁ h₂ =>
    intro ρ η ro hR hGA hA hV hc v hv
    simp only [Body.Cond] at hc
    simp only [Body.subst] at hv
    cases hv with
    | E_BranchTrue e0 e1 =>
      have hG := gok3_then e0 (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      exact T.if_true (agr_e T H hΔ hΔs hDR hDk h₀ hR hGA hA hV hc.1 (gok3_nil _ _ _) _ e0)
        (agr_e T H hΔ hΔs hDR hDk h₁ hR hGA hA hV hc.2.1 hG _ e1)
    | E_BranchFalse e0 e2 =>
      have hG := gok3_else e0 (gok3_nil _ _ _)
      rw [List.append_nil] at hG
      exact T.if_false (agr_e T H hΔ hΔs hDR hDk h₀ hR hGA hA hV hc.1 (gok3_nil _ _ _) _ e0)
        (agr_e T H hΔ hΔs hDR hDk h₂ hR hGA hA hV hc.2.2 hG _ e2)
  | @loop Γ i n x s τ ts hn hx hs =>
    intro ρ η ro hR hGA hA hV hc v hv
    simp only [Body.Cond] at hc
    obtain ⟨_, _, _, _, hgs⟩ := hc
    simp only [Body.subst] at hv
    cases hv with
    | E_Loop hn' hx' hs' hv' =>
      rename_i c w
      have hxs := lookup_substC (θ := θ) hx
      obtain ⟨v₀, hv₀, hvt₀⟩ := hA _ _ hxs
      have hw0 : w 0 = v₀ := by rw [hv₀] at hx'; exact (Option.some.inj hx').symm
      have hty : ∀ k, k ≤ S.count c → VTy Pf (w k) (τ.subst θ) := by
        intro k
        induction k with
        | zero => intro _; rw [hw0]; exact hvt₀
        | succ k ih =>
          intro hk
          obtain ⟨v', _, hvt', hu'⟩ := prog3_step H hΔ hΔs (hs.typed hDR)
            (agree_cons (agree_set hA hxs (ih (by omega))) (.atom (index_size k))) hgs
          rw [hu' _ (hs' k hk)]
          exact hvt'
      have hcn : ρ.lookup (.loc n) = some (.const c) := hV _ _ _ hn hn'
      have hcx : ρ.lookup (.loc x) = some (vimg (w 0)) := hV _ _ _ hx (by rw [hv₀, hw0])
      subst hv'
      refine T.iter (ws := fun k => vimg (w k)) (T.var hcn) (T.var hcx) T.lam rfl
        (fun k hk => ?_) rfl
      have hV1 : VA ((.loc x, vimg (w k)) :: ρ) ((x, w k) :: η) Γ :=
        va_cons (fun _ _ _ h => h) hV
      have hV2 : VA ((.loc i, vimg (.atom (S.index k))) :: (.loc x, vimg (w k)) :: ρ)
          ((i, .atom (S.index k)) :: (x, w k) :: η) ((i, .atom S.size) :: Γ) := by
        refine va_cons (fun y τ' hy hl => ?_) hV1
        have hyi : (y == i) = false := by simpa using hy
        simpa [List.lookup, hyi] using hl
      exact agr_step T H hΔ hΔs hDR hDk hs (ra_zip hDk hR [i, x] [vimg (.atom (S.index k)), vimg (w k)])
        (ga_zip hGA [.loc i, .loc x] (locs_glob [i, x]) [vimg (.atom (S.index k)), vimg (w k)])
        (agree_cons (agree_set hA hxs (hty k (by omega))) (.atom (index_size k))) hV2 hgs _ (hs' k hk)

end AgreeBody

/-! ## Declarations and programs -/

section Decls
variable (T : Target S)

/-- The value of the image of a declaration: each is a `λ`, a `Λ` or the
empty tuple. -/
def gval (G : TEnv S) : Tm S → TVal S
  | .lam xs b => .clo G xs b
  | .tlam b => .tclo G b
  | _ => .tuple []

theorem DTr.ev {P : List (Decl S)} {d : Decl S} {td : Tm S} (hd : DTr P d td) (G : TEnv S) :
    T.ev G td (gval G td) := by
  cases hd <;> first | exact T.lam | exact T.tlam | exact T.tuple .nil

theorem va_call (ps : List (Param S)) (fs : List (Ty S × Name)) (vs ws : List (Value S))
    (hl : vs.length = ps.length) (ρ : TEnv S) (Γ : Ctx S) :
    VA ((locs ps ++ flocs fs).zip (vs.map vimg ++ ws.map vimg) ++ ρ)
      (bindParams ps vs ++ bindFields fs ws) Γ := by
  have h1 : bindParams ps vs ++ bindFields fs ws = (ps.map Param.name ++ fs.map Prod.snd).zip (vs ++ ws) := by
    unfold bindParams bindFields
    rw [List.zip_append (by simp [hl])]
  have h2 : (locs ps ++ flocs fs).zip (vs.map vimg ++ ws.map vimg) =
      ((ps.map Param.name ++ fs.map Prod.snd).map TVar.loc).zip ((vs ++ ws).map vimg) := by
    rw [List.map_append, List.map_append]; rfl
  rw [h1, h2]
  exact va_zip _ _ ρ Γ

/-- **A declaration's image implements it**, given that those before it do. -/
theorem dimpl_of {Pf P : List (Decl S)} (H : Hyp Pf P) {G : TEnv S} (hGA : GA T Pf P G)
    {d : Decl S} {td : Tm S} (hd : DTr P d td) (hok : DeclOK P d) (hc : d.Cond) :
    DImpl T Pf d (gval G td) := by
  cases hd with
  | @fn τ f ps B t hB =>
    intro vs hvs v hb
    refine ⟨G, locs ps, t, rfl, by simp [locs, hvs.length], ?_⟩
    have hA : Agree Pf (bindParams ps vs) ((ctx ps).substC []) := by
      rw [substC_nil]; exact agree_params hvs
    have hV : VA ((locs ps).zip (vs.map vimg) ++ G) (bindParams ps vs) (ctx ps) :=
      va_zip _ _ G _
    exact agr_body T H (Δ := []) (θ := []) (DR := []) (fun _ h => nomatch h) (fun _ h => nomatch h)
      (fun _ _ h => nomatch h) (fun _ _ h => nomatch h) hB (fun _ _ h => nomatch h)
      (ga_zip hGA _ (locs_glob _) _) hA hV hc v (by rw [Body.subst_nil]; exact hb)
  | @tmpl αs Qs τ f ps B t hB =>
    cases hok with
    | D_Template _ hQ _ _ _ =>
      intro σs _ hsem ds hds vs hvs v hb
      have hdl : (qvars 0 Qs).length = ds.length := by
        rw [qvars_length, hds.length, List.length_map]
      refine ⟨_, _, ⟨G, _, rfl, T.lam⟩, ⟨G, qvars 0 Qs, _, rfl, hdl, T.lam⟩,
        ⟨_, locs ps, t, rfl, by simp [locs, hvs.length], ?_⟩⟩
      have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
          ((ctx ps).substC (TSubst.mk αs σs)) := by
        rw [← ctx_subst]; exact agree_params hvs
      have hV : VA ((locs ps).zip (vs.map vimg) ++ ((qvars 0 Qs).zip ds ++ G))
          (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs) (ctx ps) := by
        unfold bindParams; rw [names_subst]; exact va_zip _ _ _ _
      exact agr_body T H hsem (fun Q h => (hQ Q h).shaped) (fun Q _ hm => (List.of_mem_zip hm).1)
        qvars_notloc hB (ra_zip qvars_notloc (ra_qvars G 0 hds) _ _)
        (ga_zip (ga_zip hGA _ qvars_glob ds) _ (locs_glob _) _) hA hV hc v hb
  | @strct O fs τ ps B t hB =>
    intro ws vs hws hvs v hb
    refine ⟨G, _, t, rfl, by simp [locs, flocs, hvs.length, hws.length], ?_⟩
    have hA : Agree Pf (bindParams ps vs ++ bindFields fs ws) ((ctx ps ++ fieldCtx fs).substC []) := by
      rw [substC_nil]; exact agree_call hvs hws
    exact agr_body T H (Δ := []) (θ := []) (DR := []) (fun _ h => nomatch h) (fun _ h => nomatch h)
      (fun _ _ h => nomatch h) (fun _ _ h => nomatch h) hB (fun _ _ h => nomatch h)
      (ga_zip hGA _ (by
        intro x hx i e
        rw [locs, flocs, ← List.map_append] at hx
        obtain ⟨n, _, rfl⟩ := List.mem_map.1 hx
        cases e) _) hA (va_call ps fs vs ws (by simpa using hvs.length) G _) hc v
      (by rw [Body.subst_nil]; exact hb)
  | @strctT αs Qs O fs τ ps B t hB =>
    cases hok with
    | D_StructTemplate _ hQ _ _ =>
      intro σs _ hsem ds hds ws vs hws hvs v hb
      have hdl : (qvars 0 Qs).length = ds.length := by
        rw [qvars_length, hds.length, List.length_map]
      refine ⟨_, _, ⟨G, _, rfl, T.lam⟩, ⟨G, qvars 0 Qs, _, rfl, hdl, T.lam⟩,
        ⟨_, locs ps ++ flocs fs, t, rfl, by simp [locs, flocs, hvs.length, hws.length], ?_⟩⟩
      have hA : Agree Pf (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) ws)
          ((ctx ps ++ fieldCtx fs).substC (TSubst.mk αs σs)) := by
        rw [substC_append, ← ctx_subst, ← fieldCtx_subst]; exact agree_call hvs hws
      have hV := va_call (ps.map (Param.subst (TSubst.mk αs σs)))
        (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) vs ws (by simpa using hvs.length)
        ((qvars 0 Qs).zip ds ++ G) (ctx ps ++ fieldCtx fs)
      have e1 : locs (ps.map (Param.subst (TSubst.mk αs σs))) = locs ps := by
        simp only [locs, names_subst]
      have e2 : flocs (fs.map fun f => (f.1.subst (TSubst.mk αs σs), f.2)) = flocs fs := by
        simp only [flocs, List.map_map]; rfl
      rw [e1, e2] at hV
      have hlf : locs ps ++ flocs fs = (ps.map Param.name ++ fs.map Prod.snd).map TVar.loc := by
        simp only [locs, flocs, List.map_append]
      rw [hlf] at hV
      have := agr_body T H hsem (fun Q h => (hQ Q h).shaped) (fun Q _ hm => (List.of_mem_zip hm).1)
        qvars_notloc hB (ra_zip qvars_notloc (ra_qvars G 0 hds) _ _)
        (ga_zip (ga_zip hGA _ qvars_glob ds) _ (locs_glob _) _) hA hV hc v hb
      rw [hlf]; exact this
  | concept => trivial
  | @struct0 h O fs => cases h <;> trivial

/-- The environment of the program's definitions, in order. -/
def genvAux : Nat → TEnv S → List (Tm S) → TEnv S
  | _, G, [] => G
  | k, G, td :: tds => genvAux (k + 1) ((.glob k, gval G td) :: G) tds

def genv (tds : List (Tm S)) : TEnv S := genvAux 0 [] tds

theorem genvAux_snoc (td : Tm S) : ∀ (tds : List (Tm S)) (k : Nat) (G : TEnv S),
    genvAux k G (tds ++ [td]) = (.glob (k + tds.length), gval (genvAux k G tds) td) :: genvAux k G tds
  | [], k, G => by simp [genvAux]
  | td' :: tds, k, G => by
    simp only [List.cons_append, genvAux]
    rw [genvAux_snoc td tds (k + 1)]
    simp only [List.length_cons]
    rw [show k + 1 + tds.length = k + (tds.length + 1) by omega]

theorem letChain_snoc (td : Tm S) (t : Tm S) : ∀ (tds : List (Tm S)) (k : Nat),
    letChain k (tds ++ [td]) t = letChain k tds (.app (.lam [.glob (k + tds.length)] t) [td])
  | [], k => by simp [letChain]
  | td' :: tds, k => by
    simp only [List.cons_append, letChain]
    rw [letChain_snoc td t tds (k + 1)]
    simp only [List.length_cons]
    rw [show k + 1 + tds.length = k + (tds.length + 1) by omega]

/-- The chain of the program's definitions evaluates a term as the
environment of the definitions does. -/
theorem letChain_ev : ∀ (tds : List (Tm S)) (k : Nat) (G : TEnv S) (t : Tm S) (w : TVal S),
    (∀ td ∈ tds, ∀ G', T.ev G' td (gval G' td)) →
    T.ev (genvAux k G tds) t w → T.ev G (letChain k tds t) w
  | [], _, _, _, _, _, h => h
  | td :: tds, k, G, t, w, hv, h => by
    simp only [letChain]
    exact T.app T.lam (.cons (hv td (List.mem_cons_self ..) G) .nil) rfl
      (letChain_ev tds (k + 1) _ t w (fun td' h' => hv td' (List.mem_cons_of_mem _ h')) h)

theorem DTrs.length : ∀ {P : List (Decl S)} {tds : List (Tm S)}, DTrs P tds → tds.length = P.length
  | _, _, .nil => rfl
  | _, _, .snoc h _ => by simp [h.length]

theorem declsOK_snoc : ∀ (pre ds : List (Decl S)) (d : Decl S), DeclsOK pre (ds ++ [d]) →
    DeclsOK pre ds ∧ DeclOK (pre ++ ds) d
  | pre, [], d, h => ⟨trivial, by simpa using h.1⟩
  | pre, e :: ds, d, h => by
    obtain ⟨h1, h2⟩ := declsOK_snoc (pre ++ [e]) ds d h.2
    exact ⟨⟨h.1, h1⟩, by simpa using h2⟩

/-- **The definitions' images implement them**, in the environment `genv`. -/
theorem ga_genv {Pf : List (Decl S)} (hU : Unique3 Pf) (hC : Coherent Pf) (hW : WF Pf)
    (hT : ∀ d ∈ Pf, TotalT Pf d) : ∀ {P : List (Decl S)} {tds : List (Tm S)}, DTrs P tds →
    (∀ d, d ∈ P → d ∈ Pf) → DeclsOK [] P → (∀ d ∈ P, d.Cond) →
    GA T Pf P (genv tds) ∧ ∀ td ∈ tds, ∀ G, T.ev G td (gval G td)
  | _, _, .nil, _, _, _ => ⟨fun _ _ h => by simp at h, fun _ h => nomatch h⟩
  | _, _, @DTrs.snoc _ P tds d td hs hd, hsub, hok, hc => by
    have hsubP : ∀ e, e ∈ P → e ∈ Pf := fun e h => hsub e (List.mem_append_left _ h)
    obtain ⟨hok₁, hok₂⟩ := declsOK_snoc [] P d hok
    simp only [List.nil_append] at hok₂
    obtain ⟨hGA, hvals⟩ := ga_genv hU hC hW hT hs hsubP hok₁
      (fun e h => hc e (List.mem_append_left _ h))
    have H : Hyp Pf P := ⟨hsubP, hU, hC, hW, fun e h => hT e (hsubP e h)⟩
    have hD := dimpl_of T H hGA hd hok₂ (hc d (by simp))
    have hl := hs.length
    refine ⟨?_, ?_⟩
    · intro i e hi
      unfold genv
      rw [genvAux_snoc, Nat.zero_add]
      rcases Nat.lt_or_ge i P.length with h' | h'
      · rw [List.getElem?_append_left h'] at hi
        obtain ⟨g, hg, hDg⟩ := hGA i e hi
        refine ⟨g, ?_, hDg⟩
        rw [tlookup_cons_ne _ _ (fun e' => by injection e'; omega)]
        exact hg
      · rcases Nat.eq_or_lt_of_le h' with h'' | h''
        · subst h''
          rw [List.getElem?_append_right (Nat.le_refl _)] at hi
          simp at hi
          subst hi
          rw [hl]
          exact ⟨_, tlookup_cons_eq _ _ _, hD⟩
        · rw [List.getElem?_eq_none (by simp; omega)] at hi
          cases hi
    · intro td' h' G
      rcases List.mem_append.1 h' with h' | h'
      · exact hvals td' h' G
      · simp at h'; subst h'; exact hd.ev T G

end Decls

/-! ## The conditions are kept by a substitution of types -/

section CondSubst

theorem guards_subst (θ : TSubst S) (c : Expr S) :
    guards (c.subst θ) = ((guards c).1.map (Expr.subst θ), (guards c).2.map (Expr.subst θ)) := by
  cases c with
  | bin o d b =>
    cases b with
    | const z =>
      simp only [Expr.subst, guards]
      cases S.zeroTest o z with
      | none => rfl
      | some b => cases b <;> rfl
    | _ => simp [Expr.subst, guards]
  | _ => simp [Expr.subst, guards]

mutual
theorem Expr.guarded_subst (θ : TSubst S) : ∀ {G : List (Expr S)} (e : Expr S), e.Guarded G →
    (e.subst θ).Guarded (G.map (Expr.subst θ))
  | _, .var _, _ => trivial
  | _, .const _, _ => trivial
  | _, .un _ e, h => Expr.guarded_subst θ e h
  | _, .bin _ a b, h => ⟨Expr.guarded_subst θ a h.1, Expr.guarded_subst θ b h.2⟩
  | _, .pbin _ a d, h => ⟨Expr.guarded_subst θ a h.1, Expr.guarded_subst θ d h.2.1,
      List.mem_map_of_mem h.2.2⟩
  | G, .cond c a b, h => by
    refine ⟨Expr.guarded_subst θ c h.1, ?_, ?_⟩
    · have := Expr.guarded_subst θ a h.2.1
      rw [List.map_append] at this
      rw [guards_subst]; exact this
    · have := Expr.guarded_subst θ b h.2.2
      rw [List.map_append] at this
      rw [guards_subst]; exact this
  | _, .call _ _ es, h => Expr.guardedL_subst θ es h
  | _, .ocall _ e es, h => ⟨Expr.guarded_subst θ e h.1, Expr.guardedL_subst θ es h.2⟩
  | _, .agg _ es, h => Expr.guardedL_subst θ es h
  | _, .mem _ e _, h => Expr.guarded_subst θ e h
  | _, .cast _ e, h => Expr.guarded_subst θ e h
  | _, .cid _ _ _, _ => trivial
theorem Expr.guardedL_subst (θ : TSubst S) : ∀ {G : List (Expr S)} (es : List (Expr S)),
    Expr.GuardedL G es → Expr.GuardedL (G.map (Expr.subst θ)) (Expr.substL θ es)
  | _, [], _ => trivial
  | _, e :: es, h => ⟨Expr.guarded_subst θ e h.1, Expr.guardedL_subst θ es h.2⟩
end

theorem Step.guarded_subst (θ : TSubst S) (s : Step S) (h : s.Guarded) : (s.subst θ).Guarded := by
  cases s with
  | assign x e => exact Expr.guarded_subst θ (G := []) e h
  | ite c x a y b =>
    refine ⟨Expr.guarded_subst θ (G := []) c h.1, ?_, ?_⟩
    · have := Expr.guarded_subst θ a h.2.1
      simp only [guards_subst]; exact this
    · have := Expr.guarded_subst θ b h.2.2
      simp only [guards_subst]; exact this

/-- The conditions on a body hold of its instance. -/
theorem Body.cond_subst (θ : TSubst S) : ∀ (B : Body S) {ro : List Name}, B.Cond ro →
    (B.subst θ).Cond ro
  | .decl _ _ e B, _, h => ⟨Expr.guarded_subst θ (G := []) e h.1, Body.cond_subst θ B h.2⟩
  | .ret e, _, h => Expr.guarded_subst θ (G := []) e h
  | .ite c a b, _, h => by
    refine ⟨Expr.guarded_subst θ (G := []) c h.1, ?_, ?_⟩
    · have := Expr.guarded_subst θ a h.2.1
      simp only [guards_subst]; exact this
    · have := Expr.guarded_subst θ b h.2.2
      simp only [guards_subst]; exact this
  | .loop _ _ s _, _, h => ⟨h.1, h.2.1, h.2.2.1, h.2.2.2.1, Step.guarded_subst θ s h.2.2.2.2⟩

end CondSubst

/-! ## The program's image exists -/

section Exists

theorem qvars_cov : ∀ (k : Nat) (Qs : List (Constr S)), ∀ Q ∈ Qs, ∃ a, (Q, a) ∈ Qs.zip (qvars k Qs)
  | _, [], _, h => nomatch h
  | k, Q' :: Qs, Q, h => by
    rcases List.mem_cons.1 h with rfl | h
    · exact ⟨.req k, by simp [qvars]⟩
    · obtain ⟨a, ha⟩ := qvars_cov (k + 1) Qs Q h
      exact ⟨a, by simp only [qvars, List.zip_cons_cons]; exact List.mem_cons_of_mem _ ha⟩

/-- Every declaration that is ok has an image. -/
theorem DTr.ex {P : List (Decl S)} {d : Decl S} (h : DeclOK P d) : ∃ td, DTr P d td := by
  cases h with
  | D_Concept => exact ⟨_, .concept⟩
  | D_Fun _ _ hB =>
    obtain ⟨_, ht⟩ := TBody.tr (DR := []) (fun _ h => by cases h) hB; exact ⟨_, .fn ht⟩
  | D_Template _ _ _ _ hB =>
    obtain ⟨_, ht⟩ := TBody.tr (qvars_cov 0 _) hB; exact ⟨_, .tmpl ht⟩
  | D_Struct _ hc =>
    cases hc with
    | none => exact ⟨_, .struct0⟩
    | some _ _ hB =>
      obtain ⟨_, ht⟩ := TBody.tr (DR := []) (fun _ h => by cases h) hB; exact ⟨_, .strct ht⟩
  | D_StructTemplate _ _ _ hc =>
    cases hc with
    | none => exact ⟨_, .struct0⟩
    | some _ _ hB =>
      obtain ⟨_, ht⟩ := TBody.tr (qvars_cov 0 _) hB; exact ⟨_, .strctT ht⟩

theorem DTrs.ex_aux : ∀ (ds pre : List (Decl S)) (tds : List (Tm S)), DTrs pre tds →
    DeclsOK pre ds → ∃ tds', DTrs (pre ++ ds) (tds ++ tds')
  | [], pre, tds, h, _ => ⟨[], by simpa using h⟩
  | d :: ds, pre, tds, h, hok => by
    obtain ⟨td, htd⟩ := DTr.ex hok.1
    obtain ⟨tds', h'⟩ := DTrs.ex_aux ds (pre ++ [d]) (tds ++ [td]) (.snoc h htd) hok.2
    exact ⟨td :: tds', by simpa using h'⟩

/-- The declarations of a program whose rules hold have an image. -/
theorem DTrs.ex {ds : List (Decl S)} (h : DeclsOK [] ds) : ∃ tds, DTrs ds tds := by
  obtain ⟨tds, h'⟩ := DTrs.ex_aux ds [] [] .nil h
  exact ⟨tds, by simpa using h'⟩

theorem declsOK_append : ∀ (pre ds : List (Decl S)) (d : Decl S), DeclsOK pre ds →
    DeclOK (pre ++ ds) d → DeclsOK pre (ds ++ [d])
  | pre, [], d, _, h => ⟨by simpa using h, trivial⟩
  | pre, e :: ds, d, h, h' => ⟨h.1, declsOK_append (pre ++ [e]) ds d h.2 (by simpa using h')⟩

theorem declsOK_get : ∀ (pre ds : List (Decl S)) (i : Nat) (d : Decl S), DeclsOK pre ds →
    ds[i]? = some d → DeclOK (pre ++ ds.take i) d
  | _, [], _, _, _, h => by simp at h
  | pre, e :: ds, 0, d, h, hi => by simp at hi; subst hi; simpa using h.1
  | pre, e :: ds, i + 1, d, h, hi => by
    have := declsOK_get (pre ++ [e]) ds i d h.2 (by simpa using hi)
    simpa using this

end Exists

/-! ## Values as terms, and the environment of the values -/

section Values
variable (T : Target S)

mutual
/-- A value written as a term: a constant, or a tuple. -/
def vtm : Value S → Tm S
  | .atom c => .const c
  | .tuple vs => .tuple (vtmL vs)
def vtmL : List (Value S) → List (Tm S)
  | [] => []
  | v :: vs => vtm v :: vtmL vs
end

theorem vtmL_eq : ∀ vs : List (Value S), vtmL vs = vs.map vtm
  | [] => rfl
  | v :: vs => by simp only [vtmL, List.map]; rw [vtmL_eq vs]

mutual
theorem vtm_ev (ρ : TEnv S) : ∀ v : Value S, T.ev ρ (vtm v) (vimg v)
  | .atom _ => T.const
  | .tuple vs => by simp only [vtm, vimg]; exact T.tuple (vtmL_ev ρ vs)
theorem vtmL_ev (ρ : TEnv S) : ∀ vs : List (Value S), EvL T.ev ρ (vtmL vs) (vimgL vs)
  | [] => .nil
  | v :: vs => .cons (vtm_ev ρ v) (vtmL_ev ρ vs)
end

theorem vtms_ev (ρ : TEnv S) (vs : List (Value S)) : EvL T.ev ρ (vs.map vtm) (vs.map vimg) := by
  rw [← vtmL_eq, ← vimgL_eq]; exact vtmL_ev T ρ vs

mutual
/-- Distinct values have distinct images. -/
theorem vimg_inj : ∀ {v v' : Value S}, vimg v = vimg v' → v = v'
  | .atom _, .atom _, h => by simp only [vimg] at h; injection h with h; rw [h]
  | .atom _, .tuple _, h => by simp [vimg] at h
  | .tuple _, .atom _, h => by simp [vimg] at h
  | .tuple vs, .tuple vs', h => by
    simp only [vimg] at h; injection h with h; rw [vimgL_inj h]
theorem vimgL_inj : ∀ {vs vs' : List (Value S)}, vimgL vs = vimgL vs' → vs = vs'
  | [], [], _ => rfl
  | [], _ :: _, h => by simp [vimgL] at h
  | _ :: _, [], h => by simp [vimgL] at h
  | _ :: _, _ :: _, h => by
    simp only [vimgL] at h; injection h with h₁ h₂; rw [vimg_inj h₁, vimgL_inj h₂]
end

/-- The images of the values of the variables. -/
def envImg (η : Env S) : TEnv S := η.map fun xv => (TVar.loc xv.1, vimg xv.2)

theorem envImg_loc (ρ : TEnv S) : ∀ (η : Env S) (x : Name) (v : Value S), η.lookup x = some v →
    (envImg η ++ ρ).lookup (.loc x) = some (vimg v)
  | [], _, _, h => nomatch h
  | (y, u) :: η, x, v, h => by
    by_cases e : x = y
    · subst e
      have : u = v := by simpa [List.lookup] using h
      subst this
      exact tlookup_cons_eq _ _ _
    · have e' : (x == y) = false := by simpa using e
      have h' : η.lookup x = some v := by simpa [List.lookup, e'] using h
      simp only [envImg, List.map_cons, List.cons_append]
      rw [tlookup_cons_ne _ _ (fun h => e (by injection h))]
      exact envImg_loc ρ η x v h'

theorem envImg_glob (ρ : TEnv S) : ∀ (η : Env S) (i : Nat),
    (envImg η ++ ρ).lookup (.glob i) = ρ.lookup (.glob i)
  | [], _ => rfl
  | (y, u) :: η, i => by
    simp only [envImg, List.map_cons, List.cons_append]
    rw [tlookup_cons_ne _ _ (fun h => by cases h)]
    exact envImg_glob ρ η i

theorem va_envImg (ρ : TEnv S) (η : Env S) (Γ : Ctx S) : VA (envImg η ++ ρ) η Γ :=
  fun x _ v _ hv => envImg_loc ρ η x v hv

theorem ga_envImg {Pf P : List (Decl S)} {ρ : TEnv S} (h : GA T Pf P ρ) (η : Env S) :
    GA T Pf P (envImg η ++ ρ) := by
  intro i d hi
  obtain ⟨g, hg, hD⟩ := h i d hi
  exact ⟨g, by rw [envImg_glob]; exact hg, hD⟩

end Values

/-! ## Agreement: `execute_FJlt = eval ∘ ⟦·⟧`

Everything below is in an admitted program `p` with clause 2b as the two
hypotheses `Unique3 p.decls` (one definition for each name and types of
parameters) and `Coherent p.decls` (two definitions that both apply give the
same value), as in `program_total3`. -/

section Main
variable (T : Target S)

theorem constrs_nil (Qs : List (Constr S)) : Qs.map (Constr.subst []) = Qs := by
  induction Qs with
  | nil => rfl
  | cons Q Qs ih => simp only [List.map_cons, Constr.subst_nil, ih]

/-- The definitions' images implement them, in `genv`, for an admitted
program. -/
theorem program_ga (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {tds : List (Tm S)} (hD : DTrs p.decls tds) :
    GA T p.decls p.decls (genv tds) ∧ ∀ td ∈ tds, ∀ G, T.ev G td (gval G td) :=
  ga_genv T hU hC (program_hyp p had hU hC).wf (program_total3 p had hU hC) hD (fun _ h => h)
    (items_decls p.items [] had.1) had.2.1

/-- **Agreement, relational form.**  An expression typed with no constraint
in the declarations of an admitted program, at values `η` of its variables:
its image, in the environment of the images of `η` and of the definitions,
evaluates to the image of every value it has. -/
theorem agreement (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} {t : Tm S} (h : Tr p.decls [] Γ e τ t)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) {v : Value S}
    (hv : Eval p.decls η e v) : T.ev (envImg η ++ genv tds) t (vimg v) := by
  have H := program_hyp p had hU hC
  refine agr_e T H (Δ := []) (θ := []) (fun _ h => by cases h) (fun _ h => by cases h)
    (fun _ _ h => by cases h) (fun _ _ h => by cases h) h (fun _ _ h => by cases h)
    (ga_envImg T (program_ga T p had hU hC hD).1 η) (by rw [substC_nil]; exact hA)
    (va_envImg _ η Γ) hg (gok3_nil _ _ _) v (by rw [Expr.subst_nil]; exact hv)

/-- **Agreement, equation form, for an expression.**  An expression typed
with no constraint has exactly one value `v`; it has an image; and the
target's evaluation of any image is `vimg v` and nothing else. -/
theorem agreement_eq (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {Γ : Ctx S} {e : Expr S} {τ : Ty S} (h : Typed p.decls [] Γ e τ)
    {η : Env S} (hA : Agree p.decls η Γ) (hg : e.Guarded []) :
    (∃ t, Tr p.decls [] Γ e τ t) ∧
    ∃ v, Eval p.decls η e v ∧ (∀ v', Eval p.decls η e v' → v' = v) ∧
      ∀ t, Tr p.decls [] Γ e τ t → ∀ w, T.ev (envImg η ++ genv tds) t w ↔ w = vimg v := by
  have H := program_hyp p had hU hC
  obtain ⟨v, hv, _, hu⟩ := prog3_e H (Δ := []) (θ := []) (fun _ h => by cases h)
    (fun _ h => by cases h) h (by rw [substC_nil]; exact hA) hg (gok3_nil _ _ _)
  rw [Expr.subst_nil] at hv hu
  refine ⟨Typed.tr (DR := []) (fun _ h => by cases h) h, v, hv, hu, fun t ht w => ⟨fun hw => ?_, ?_⟩⟩
  · exact T.det hw (agreement T p had hU hC hD ht hA hg hv)
  · rintro rfl; exact agreement T p had hU hC hD ht hA hg hv

/-- **Agreement for a call of a function.**  At values `vs` of its parameter
types, the body has exactly one value `v`, and the image of the call, the
definition's place applied to the images of `vs`, evaluates to `vimg v` and
nothing else: in the environment of the definitions, and as the closed term
of the program's let chain. -/
theorem call_agreement (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {i : Nat} {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hi : p.decls[i]? = some (.func none τ f ps B))
    {vs : List (Value S)} (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs) B v ∧
      (∀ v', EBody p.decls (bindParams ps vs) B v' → v' = v) ∧
      (∀ w, T.ev (genv tds) (.app (.var (.glob i)) (vs.map vtm)) w ↔ w = vimg v) ∧
      T.ev [] (letChain 0 tds (.app (.var (.glob i)) (vs.map vtm))) (vimg v) := by
  obtain ⟨hGA, hvals⟩ := program_ga T p had hU hC hD
  obtain ⟨v, hb, _, hu⟩ := program_total3 p had hU hC _ (List.mem_of_getElem? hi) vs hvs
  obtain ⟨g, hgl, hDg⟩ := hGA i _ hi
  obtain ⟨ρ', xs, b, rfl, hl, hb'⟩ := hDg vs hvs v hb
  have hev : T.ev (genv tds) (.app (.var (.glob i)) (vs.map vtm)) (vimg v) :=
    T.app (T.var hgl) (vtms_ev T _ vs) (by simpa using hl) hb'
  refine ⟨v, hb, hu, fun w => ⟨fun hw => T.det hw hev, fun e => e ▸ hev⟩,
    letChain_ev T tds 0 [] _ _ hvals hev⟩

/-- The instance's value, and the template's image applied to records and
values. -/
theorem instance_ev (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {i : Nat} {αs : List Name} {Qs : List (Constr S)} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S}
    (hi : p.decls[i]? = some (.func (some ⟨αs, Qs⟩) τ f ps B))
    {σs : List (Ty S)} (hlen : σs.length = αs.length) {Rs : List (Tm S)}
    (hR : TrEntAll p.decls [] (Qs.map (Constr.subst (TSubst.mk αs σs))) Rs)
    {vs : List (Value S)}
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty)) :
    ∃ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
        (B.subst (TSubst.mk αs σs)) v ∧
      (∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
        (B.subst (TSubst.mk αs σs)) v' → v' = v) ∧
      T.ev (genv tds) (.app (.app (.tapp (.var (.glob i))) Rs) (vs.map vtm)) (vimg v) := by
  have H := program_hyp p had hU hC
  obtain ⟨hGA, _⟩ := program_ga T p had hU hC hD
  have hm := List.mem_of_getElem? hi
  obtain ⟨_, hQw, _, _⟩ := wf_template H.wf hm
  obtain ⟨ds, hds, hRI⟩ := agr_entall T H (Δ := []) (θ := []) (fun _ h => by cases h)
    (fun _ h => by cases h) (fun _ _ h => by cases h) (fun _ _ h => by cases h) hR
    (fun _ _ h => by cases h) hGA (shaped_map _ hQw)
  rw [constrs_nil] at hRI
  have hsem : ∀ Q ∈ Qs, Sem p.decls (Q.subst (TSubst.mk αs σs)) := by
    intro Q hQm
    have := sem_entall H (Δ := []) (θ := []) (fun _ h => by cases h) (fun _ h => by cases h)
      (TrEntAll.ent (fun _ _ h => by cases h) hR) (shaped_map _ hQw) _
      (List.mem_map.2 ⟨Q, hQm, rfl⟩)
    rwa [Constr.subst_nil] at this
  obtain ⟨v, hb, _, hu⟩ := H.total _ hm σs hlen hsem vs hvs
  obtain ⟨g, hgl, hDg⟩ := hGA i _ hi
  obtain ⟨g₁, g₂, ⟨ρ₁, b₁, rfl, hb₁⟩, ⟨ρ₂, xs₂, b₂, rfl, hl₂, hb₂⟩, ⟨ρ₃, xs₃, b₃, rfl, hl₃, hb₃⟩⟩ :=
    hDg σs hlen hsem ds hRI vs hvs v hb
  exact ⟨v, hb, hu,
    T.app (T.app (T.tapp (T.var hgl) hb₁) hds hl₂ hb₂) (vtms_ev T _ vs) (by simpa using hl₃) hb₃⟩

/-- **Agreement for a call of an instance.**  A template at types `σ̄` whose
constraints are entailed, with records `Rs` the image of that entailment, at
values `vs` of the instance's parameter types: the instance's body has
exactly one value `v`, and the template's image applied to the types (a
marker), to the records and to the images of `vs` evaluates to `vimg v` and
nothing else. -/
theorem instance_agreement (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {i : Nat} {αs : List Name} {Qs : List (Constr S)} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S}
    (hi : p.decls[i]? = some (.func (some ⟨αs, Qs⟩) τ f ps B))
    {σs : List (Ty S)} (hlen : σs.length = αs.length) {Rs : List (Tm S)}
    (hR : TrEntAll p.decls [] (Qs.map (Constr.subst (TSubst.mk αs σs))) Rs)
    {vs : List (Value S)}
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty)) :
    ∃ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
        (B.subst (TSubst.mk αs σs)) v ∧
      (∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
        (B.subst (TSubst.mk αs σs)) v' → v' = v) ∧
      (∀ w, T.ev (genv tds) (.app (.app (.tapp (.var (.glob i))) Rs) (vs.map vtm)) w ↔
        w = vimg v) ∧
      T.ev [] (letChain 0 tds (.app (.app (.tapp (.var (.glob i))) Rs) (vs.map vtm))) (vimg v) := by
  obtain ⟨v, hb, hu, hev⟩ := instance_ev T p had hU hC hD hi hlen hR hvs
  exact ⟨v, hb, hu, fun w => ⟨fun hw => T.det hw hev, fun e => e ▸ hev⟩,
    letChain_ev T tds 0 [] _ _ (program_ga T p had hU hC hD).2 hev⟩

/-- **The commuting lemma for E-Use.**  The instance of a template at `σ̄`,
typed as a function by `instance_typed`, has an image; and that image, as
a `λ` over the parameters applied to the images of values `vs`, evaluates
exactly as the template's image applied to the types, to the records of
the entailment and to the images of `vs`. -/
theorem instance_commutes (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) {tds : List (Tm S)} (hD : DTrs p.decls tds)
    {i : Nat} {αs : List Name} {Qs : List (Constr S)} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S}
    (hi : p.decls[i]? = some (.func (some ⟨αs, Qs⟩) τ f ps B))
    {σs : List (Ty S)} (hlen : σs.length = αs.length) {Rs : List (Tm S)}
    (hR : TrEntAll p.decls [] (Qs.map (Constr.subst (TSubst.mk αs σs))) Rs) :
    (∃ ti, TrBody p.decls [] (ctx (ps.map (Param.subst (TSubst.mk αs σs))))
      (B.subst (TSubst.mk αs σs)) (τ.subst (TSubst.mk αs σs)) ti) ∧
    ∀ ti, TrBody p.decls [] (ctx (ps.map (Param.subst (TSubst.mk αs σs))))
      (B.subst (TSubst.mk αs σs)) (τ.subst (TSubst.mk αs σs)) ti →
    ∀ vs, VTys p.decls vs ((ps.map (Param.subst (TSubst.mk αs σs))).map Param.ty) → ∀ w,
      T.ev (genv tds) (.app (.lam (locs (ps.map (Param.subst (TSubst.mk αs σs)))) ti)
          (vs.map vtm)) w ↔
        T.ev (genv tds) (.app (.app (.tapp (.var (.glob i))) Rs) (vs.map vtm)) w := by
  have H := program_hyp p had hU hC
  have hok := declsOK_get [] p.decls i _ (items_decls p.items [] had.1) hi
  have hsub : ∀ d, d ∈ [] ++ p.decls.take i → d ∈ p.decls :=
    fun d h => List.mem_of_mem_take (by simpa using h)
  have hTy := instance_typed hsub hU H.wf hok (TrEntAll.ent (fun _ _ h => by cases h) hR)
  refine ⟨TBody.tr (DR := []) (fun _ h => by cases h) hTy, fun ti hti vs hvs w => ?_⟩
  obtain ⟨hGA, _⟩ := program_ga T p had hU hC hD
  obtain ⟨v, hb, _, hev⟩ := instance_ev T p had hU hC hD hi hlen hR hvs
  have hc : B.Cond (readOnly ps) := had.2.1 _ (List.mem_of_getElem? hi)
  have hl : (locs (ps.map (Param.subst (TSubst.mk αs σs)))).length = (vs.map vimg).length := by
    simp [locs, hvs.length]
  have hA : Agree p.decls (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
      ((ctx (ps.map (Param.subst (TSubst.mk αs σs)))).substC []) := by
    rw [substC_nil]; exact agree_params hvs
  have hV : VA ((locs (ps.map (Param.subst (TSubst.mk αs σs)))).zip (vs.map vimg) ++ genv tds)
      (bindParams (ps.map (Param.subst (TSubst.mk αs σs))) vs)
      (ctx (ps.map (Param.subst (TSubst.mk αs σs)))) := va_zip _ _ _ _
  have hbody := agr_body T H (Δ := []) (θ := []) (DR := []) (fun _ h => by cases h)
    (fun _ h => by cases h) (fun _ _ h => by cases h) (fun _ _ h => by cases h) hti
    (fun _ _ h => by cases h) (ga_zip hGA _ (locs_glob _) _) hA hV
    (Body.cond_subst (TSubst.mk αs σs) B hc) v (by rw [Body.subst_nil]; exact hb)
  have hev' : T.ev (genv tds) (.app (.lam (locs (ps.map (Param.subst (TSubst.mk αs σs)))) ti)
      (vs.map vtm)) (vimg v) := T.app T.lam (vtms_ev T _ vs) hl hbody
  exact ⟨fun hw => (T.det hw hev') ▸ hev, fun hw => (T.det hw hev) ▸ hev'⟩

end Main

/-! ## The tests -/

section Tests
variable (T : Target S)

/-- A property of each test of a sequence of items, read in the
declarations `pre` before it and the images `tds` of those declarations;
every declaration has an image, and the property holds at every image. -/
def ItemsWith (Pr : List (Decl S) → List (Tm S) → Test S → Prop) :
    List (Decl S) → List (Tm S) → List (Item S) → Prop
  | _, _, [] => True
  | pre, tds, .decl d :: is => (∃ td, DTr pre d td) ∧
      ∀ td, DTr pre d td → ItemsWith Pr (pre ++ [d]) (tds ++ [td]) is
  | pre, tds, .test t :: is => Pr pre tds t ∧ ItemsWith Pr pre tds is

theorem ItemsWith.mono {Pr Pr' : List (Decl S) → List (Tm S) → Test S → Prop}
    (h : ∀ pre tds t, Pr pre tds t → Pr' pre tds t) :
    ∀ (is : List (Item S)) (pre : List (Decl S)) (tds : List (Tm S)),
      ItemsWith Pr pre tds is → ItemsWith Pr' pre tds is
  | [], _, _, _ => trivial
  | .decl _ :: is, _, _, hw => ⟨hw.1, fun td htd => ItemsWith.mono h is _ _ (hw.2 td htd)⟩
  | .test _ :: is, _, _, hw => ⟨h _ _ _ hw.1, ItemsWith.mono h is _ _ hw.2⟩

/-- A test agrees: it has an image, and at each value `c` it has, every
image evaluates to `c` and nothing else, in the environment of the
declarations before it, and as the closed term of their let chain. -/
def TestAgrees (pre : List (Decl S)) (tds : List (Tm S)) (t : Test S) : Prop :=
  (∃ tt, Tr pre [] [] t (.atom S.bool) tt) ∧
  ∀ c, Eval pre [] t (.atom c) → ∀ tt, Tr pre [] [] t (.atom S.bool) tt →
    (∀ w, T.ev (genv tds) tt w ↔ w = .const c) ∧ T.ev [] (letChain 0 tds tt) (.const c)

theorem items_agree : ∀ (is : List (Item S)) (pre : List (Decl S)) (tds : List (Tm S)),
    DTrs pre tds → ItemsOK pre is → DeclsOK [] pre → (∀ d ∈ pre ++ Item.decls is, d.Cond) →
    (∀ t ∈ Item.tests is, t.Guarded []) → Unique3 (pre ++ Item.decls is) →
    Coherent (pre ++ Item.decls is) → ItemsWith (TestAgrees T) pre tds is
  | [], _, _, _, _, _, _, _, _, _ => trivial
  | .decl d :: is, pre, tds, hD, hok, hpre, hc, hg, hU, hC => by
    refine ⟨DTr.ex hok.1, fun td htd => ?_⟩
    exact items_agree is (pre ++ [d]) (tds ++ [td]) (.snoc hD htd) hok.2
      (declsOK_append [] pre d hpre (by simpa using hok.1)) (by simpa [Item.decls] using hc)
      (by simpa [Item.tests] using hg) (by simpa [Item.decls] using hU)
      (hC.mono (fun x h => by simpa [Item.decls] using h))
  | .test t :: is, pre, tds, hD, hok, hpre, hc, hg, hU, hC => by
    simp only [Item.decls, Item.tests] at hc hg hU hC
    have hsub : ∀ d, d ∈ pre → d ∈ pre ++ Item.decls is := fun d h => List.mem_append_left _ h
    have hU' := hU.mono hsub
    have hC' : Coherent pre := hC.mono hsub
    have hW := wf_decls _ [] hpre
    have hcp : ∀ d ∈ pre, d.Cond := fun d h => hc d (List.mem_append_left _ h)
    have hT := decls_total3 hU' hC' hW pre [] (by simp) hpre hcp (fun _ h => by cases h)
    have hT' : ∀ d ∈ pre, TotalT pre d := by simpa using hT
    have H : Hyp pre pre := ⟨fun _ h => h, hU', hC', hW, hT'⟩
    obtain ⟨hGA, hvals⟩ := ga_genv T hU' hC' hW hT' hD (fun _ h => h) hpre hcp
    have hgt : t.Guarded [] := hg t (List.mem_cons_self ..)
    refine ⟨⟨Typed.tr (DR := []) (fun _ h => by cases h) hok.1, fun c hv tt htr => ?_⟩,
      items_agree is pre tds hD hok.2 hpre hc (fun t' h => hg t' (List.mem_cons_of_mem _ h)) hU hC⟩
    have hev : T.ev (genv tds) tt (vimg (.atom c)) :=
      agr_e T H (Δ := []) (θ := []) (fun _ h => by cases h) (fun _ h => by cases h)
        (fun _ _ h => by cases h) (fun _ _ h => by cases h) htr (fun _ _ h => by cases h) hGA
        (agree_nil _ _) (fun _ _ _ h => by cases h) hgt (gok3_nil _ _ _) _
        (by rw [Expr.subst_nil]; exact hv)
    exact ⟨fun w => ⟨fun hw => T.det hw hev, fun e => e ▸ hev⟩,
      letChain_ev T tds 0 [] _ _ hvals hev⟩

/-- **Agreement for the tests.**  In an admitted program with clause 2b,
every test agrees (`TestAgrees`), each in the declarations before it. -/
theorem tests_agreement (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) : ItemsWith (TestAgrees T) [] [] p.items :=
  items_agree T p.items [] [] .nil had.1 trivial (by simpa [Program.decls] using had.2.1) had.2.2.1
    (by simpa [Program.decls] using hU) (hC.mono (fun x h => by simpa [Program.decls] using h))

/-- A test's images evaluate to `true` and nothing else. -/
def TestImgTrue (pre : List (Decl S)) (tds : List (Tm S)) (t : Test S) : Prop :=
  ∀ tt, Tr pre [] [] t (.atom S.bool) tt →
    (∀ w, T.ev (genv tds) tt w ↔ w = .const S.tt) ∧ T.ev [] (letChain 0 tds tt) (.const S.tt)

theorem items_true : ∀ (is : List (Item S)) (pre : List (Decl S)) (tds : List (Tm S)),
    ItemsWith (TestAgrees T) pre tds is → ItemsHold pre is → ItemsWith (TestImgTrue T) pre tds is
  | [], _, _, _, _ => trivial
  | .decl _ :: is, _, _, hw, hh => ⟨hw.1, fun td htd => items_true is _ _ (hw.2 td htd) hh⟩
  | .test _ :: is, _, _, hw, hh => ⟨fun tt htr => hw.1.2 _ hh.1 tt htr, items_true is _ _ hw.2 hh.2⟩

/-- **Corollary**: in an admitted program with clause 2b whose tests hold,
the image of every test evaluates to `true` and nothing else. -/
theorem program_tests_true (p : Program S) (had : p.admitted) (hU : Unique3 p.decls)
    (hC : Coherent p.decls) (hh : p.holds) : ItemsWith (TestImgTrue T) [] [] p.items :=
  items_true T p.items [] [] (tests_agreement T p had hU hC) hh

end Tests

/-! ## Non-vacuity: the model -/

/-- In the model all the laws hold (it is a `Target`), and an image has at
most one value, so distinct values of FJlt are not identified. -/
theorem model_separates {ρ : TEnv S} {t : Tm S} {v v' : Value S}
    (h : (model S).ev ρ t (vimg v)) (h' : (model S).ev ρ t (vimg v')) : v = v' :=
  vimg_inj ((model S).det h h')

/-! ## The listings -/

namespace Listings

/-- **Listing 1**: under any target, the image of its test evaluates to
`true` and nothing else. -/
theorem listing1_images (T : Target S4) : ItemsWith (TestImgTrue T) [] [] listing1.items :=
  program_tests_true T listing1 listing1_admitted unique1 coherent1 listing1_holds

theorem listing2_images (T : Target S4) : ItemsWith (TestImgTrue T) [] [] listing2.items :=
  program_tests_true T listing2 listing2_admitted unique2 coherent2 listing2_holds

theorem listing3_images (T : Target S4) : ItemsWith (TestImgTrue T) [] [] listing3.items :=
  program_tests_true T listing3 listing3_admitted unique3 coherent3 listing3_holds

theorem listing4_images (T : Target S4) : ItemsWith (TestImgTrue T) [] [] listing4.items :=
  program_tests_true T listing4 listing4_admitted unique4 coherent4 listing4_holds

/-- In the model, the image of each test of Listing 4 (closed by the let
chain of the declarations before it) evaluates to `true` and not to
`false`. -/
theorem listing4_model : ItemsWith (fun pre tds t => ∀ tt, Tr pre [] [] t (.atom S4.bool) tt →
    MEv [] (letChain 0 tds tt) (.const S4.tt) ∧ ¬ MEv [] (letChain 0 tds tt) (.const S4.ff))
    [] [] listing4.items := by
  refine ItemsWith.mono ?_ _ _ _ (listing4_images (model S4))
  intro pre tds t h tt htr
  obtain ⟨_, hl⟩ := h tt htr
  refine ⟨hl, fun hf => ?_⟩
  have := (model S4).det hl hf
  injection this with e
  exact S4.tt_ne_ff e

/-- The test of `holds`: under any target its image, in which the field for
`p(a)` is the call followed by the conversion to `bool`, evaluates to
`true`; in the model it does not evaluate to `false`. -/
theorem pred_images (T : Target S4) : ItemsWith (TestImgTrue T) [] [] predProg.items :=
  program_tests_true T predProg pred_admitted uniqueP coherentP pred_holds

theorem pred_model : ItemsWith (fun pre tds t => ∀ tt, Tr pre [] [] t (.atom S4.bool) tt →
    MEv [] (letChain 0 tds tt) (.const S4.tt) ∧ ¬ MEv [] (letChain 0 tds tt) (.const S4.ff))
    [] [] predProg.items := by
  refine ItemsWith.mono ?_ _ _ _ (pred_images (model S4))
  intro pre tds t h tt htr
  obtain ⟨_, hl⟩ := h tt htr
  refine ⟨hl, fun hf => ?_⟩
  have := (model S4).det hl hf
  injection this with e
  exact S4.tt_ne_ff e

/-- The tests of the conversions to and from `int`: under any target each
image evaluates to `true`; in the model it does not evaluate to `false`. -/
theorem int_images (T : Target S4) : ItemsWith (TestImgTrue T) [] [] intProg.items :=
  program_tests_true T intProg int_admitted uniqueI coherentI int_holds

theorem int_model : ItemsWith (fun pre tds t => ∀ tt, Tr pre [] [] t (.atom S4.bool) tt →
    MEv [] (letChain 0 tds tt) (.const S4.tt) ∧ ¬ MEv [] (letChain 0 tds tt) (.const S4.ff))
    [] [] intProg.items := by
  refine ItemsWith.mono ?_ _ _ _ (int_images (model S4))
  intro pre tds t h tt htr
  obtain ⟨_, hl⟩ := h tt htr
  refine ⟨hl, fun hf => ?_⟩
  have := (model S4).det hl hf
  injection this with e
  exact S4.tt_ne_ff e

end Listings

end Jlt.Featherweight
