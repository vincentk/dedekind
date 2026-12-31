import Jlt.OneType
import Jlt.Agreement
import Jlt.Typing
import Jlt.Bound

/-!
# A program of FJlt: every condition of Table `tab:kernel-conditions`

`Program.admitted` (`Jlt.Featherweight`) holds the rules and the conditions
of the table that the proofs read off the tree.  The other rows live as
separate hypotheses (`Coherent`, `OneType`, `OneReq`), and two were not
written (the struct-parameter row and the better-function row).
`Program.inFJlt` is their conjunction, so that "admitted" in the paper names
one Lean predicate; the headline theorems are restated under it.

Additive only: no definition or theorem of the other modules is changed.
-/

set_option autoImplicit false

namespace Jlt.Featherweight

variable {S : Atoms}

/-! ## The struct-parameter row

"A parameter of a struct occurs only as the type of a field or in the
signature of its call, and the struct is always written applied."

The types *written* in a program are collected below: the declared type of a
local, the type of an aggregate `τ{ē}`, the target of a cast, the arguments
of a concept-id, the types of parameters, results, fields and requirements.
The annotations of the resolved tree (`call f ts`, `ocall τ`, `mem τ`) are
not written in the source and are left out. -/

mutual
/-- The struct `O` occurs unapplied, as `.str O`, in a type. -/
def Ty.Bare (O : Name) : Ty S → Prop
  | .var _ => False
  | .atom _ => False
  | .str O' => O' = O
  | .app _ τs => Ty.BareL O τs
def Ty.BareL (O : Name) : List (Ty S) → Prop
  | [] => False
  | τ :: τs => τ.Bare O ∨ Ty.BareL O τs
end

mutual
/-- The types written in an expression. -/
def Expr.written : Expr S → List (Ty S)
  | .var _ => []
  | .const _ => []
  | .un _ e => e.written
  | .bin _ a b => a.written ++ b.written
  | .pbin _ a b => a.written ++ b.written
  | .cond c a b => c.written ++ a.written ++ b.written
  | .call _ _ es => Expr.writtenL es
  | .ocall _ e es => e.written ++ Expr.writtenL es
  | .agg τ es => τ :: Expr.writtenL es
  | .mem _ e _ => e.written
  | .cast τ e => τ :: e.written
  | .cid _ σs _ => σs
def Expr.writtenL : List (Expr S) → List (Ty S)
  | [] => []
  | e :: es => e.written ++ Expr.writtenL es
end

def Step.written : Step S → List (Ty S)
  | .assign _ e => e.written
  | .ite c _ a _ b => c.written ++ a.written ++ b.written

def Body.written : Body S → List (Ty S)
  | .decl τ _ e B => τ :: e.written ++ B.written
  | .ret e => e.written
  | .ite c a b => c.written ++ a.written ++ b.written
  | .loop _ _ s _ => s.written

def Constr.written : Constr S → List (Ty S)
  | .concept _ τs => τs
  | .requires ps rs => ps.map Param.ty ++ rs.flatMap fun r => r.ty :: r.expr.written

def Header.written (h : Header S) : List (Ty S) := h.reqs.flatMap Constr.written

/-- The signature of a call operator, its result and parameter types. -/
def CallOp.sig (c : CallOp S) : List (Ty S) := c.ret :: c.params.map Param.ty

def Decl.written : Decl S → List (Ty S)
  | .concept _ _ Qs => Qs.flatMap Constr.written
  | .func h τ _ ps B => ((h.map Header.written).getD []) ++ τ :: ps.map Param.ty ++ B.written
  | .struct h _ fs c =>
    ((h.map Header.written).getD []) ++ fs.map Prod.fst ++
      ((c.map fun c => c.sig ++ c.body.written).getD [])

def Item.written : Item S → List (Ty S)
  | .decl d => d.written
  | .test t => t.written

/-- The types written in a program. -/
def Program.written (p : Program S) : List (Ty S) := p.items.flatMap Item.written

/-- The first half of the row, at a struct template: no type parameter occurs
in a type written in the body of its call operator.  The fields and the
signature of the call may hold it; the requires-clause is not asked (the
row's words would exclude it, but `bit_not` of Listing 3 is constrained by
`HasBitFlip<T>`). -/
def Decl.StructParams : Decl S → Prop
  | .struct (some h) _ _ (some c) => ∀ α ∈ h.params, ∀ τ ∈ c.body.written, ¬ τ.Occurs α
  | _ => True

/-- **The struct-parameter row**: the parameters of each struct template
occur only in its fields and the signature of its call (`Decl.StructParams`),
and no type written in the program names a struct template unapplied. -/
def Program.StructRow (p : Program S) : Prop :=
  (∀ d ∈ p.decls, d.StructParams) ∧
  ∀ (h : Header S) (O : Name) (fs : List (Ty S × Name)) (c : Option (CallOp S)),
    Decl.struct (some h) O fs c ∈ p.decls → ∀ τ ∈ p.written, ¬ τ.Bare O

/-! ## The better-function row

"Of two definitions of a name that accept the same argument types, one is
the better function", read as [over.match.best.general]/2 and /3: a viable
function is the best one if it is better than every other viable function;
if exactly one is, it is selected, otherwise the call is ill-formed.  How the
standard decides "better" ([over.match.best], [temp.func.order]) is not
modelled: it is the parameter `Ranking`, of which only asymmetry is asked
(the standard does not state transitivity). -/

/-- The best of the elements `C` under `r`: one of them, better than every
other one. -/
def IsBest {α : Type} (C : α → Prop) (r : α → α → Prop) (c : α) : Prop :=
  C c ∧ ∀ c', C c' → c' ≠ c → r c c'

/-- Ambiguous: some element, and none better than every other one. -/
def IsAmbiguous {α : Type} (C : α → Prop) (r : α → α → Prop) : Prop :=
  (∃ c, C c) ∧ ∀ c, C c → ¬ ∀ c', C c' → c' ≠ c → r c c'

theorem isBest_unique {α : Type} {C : α → Prop} {r : α → α → Prop}
    (asymm : ∀ {a b}, r a b → ¬ r b a) {a b : α} (ha : IsBest C r a) (hb : IsBest C r b) :
    a = b :=
  Classical.byContradiction fun hne => asymm (hb.2 a ha.1 hne) (ha.2 b hb.1 (Ne.symm hne))

theorem isAmbiguous_iff {α : Type} {C : α → Prop} {r : α → α → Prop} :
    IsAmbiguous C r ↔ (∃ c, C c) ∧ ¬ ∃ c, IsBest C r c :=
  ⟨fun ⟨hne, h⟩ => ⟨hne, fun ⟨c, hc, hb⟩ => h c hc hb⟩,
   fun ⟨hne, h⟩ => ⟨hne, fun c hc hb => h ⟨c, hc, hb⟩⟩⟩

/-- A candidate of a call: a declaration, with the template arguments `σ̄`
(empty for a function).  The pair tells apart two instances of one
template. -/
abbrev Cand (S : Atoms) := Decl S × List (Ty S)

/-- **Viable** at `f(ē)` annotated `ts`, at a call under no constraint: a
function of name `f` with parameter types `ts`, or the instance of a template
of name `f` at as many `σ̄` as it has parameters, with parameter types `ts`,
whose constraints hold there, `∅ ⊩ Q̄[σ̄/ᾱ]` (`EntAll P []`, as T-Use asks at
`Δ = ∅` and `templates_total` asks) ([over.match.viable]/3). -/
def Viable (P : List (Decl S)) (f : Name) (ts : List (Ty S)) (c : Cand S) : Prop :=
  c.1 ∈ P ∧
  ((∃ τ ps B, c.1 = .func none τ f ps B ∧ c.2 = [] ∧ ts = ps.map Param.ty) ∨
   (∃ (h : Header S) (τ : Ty S) (ps : List (Param S)) (B : Body S), c.1 = .func (some h) τ f ps B ∧ c.2.length = h.params.length ∧
      EntAll P [] (h.reqs.map (Constr.subst (TSubst.mk h.params c.2))) ∧
      ts = (ps.map (Param.subst (TSubst.mk h.params c.2))).map Param.ty))

/-- The parameters and body of a candidate: of a function its own, of a
template its instance at `σ̄`.  Meaningful at a viable candidate only. -/
def candBody : Cand S → List (Param S) × Body S
  | (.func (some h) _ _ ps B, σs) =>
    (ps.map (Param.subst (TSubst.mk h.params σs)), B.subst (TSubst.mk h.params σs))
  | (.func none _ _ ps B, _) => (ps, B)
  | _ => ([], .ret (.var ""))

/-- **The parameter "better"**, a relation on the viable candidates of a
call `f`, `ts`, asymmetric. -/
structure Ranking (P : List (Decl S)) where
  better : Name → List (Ty S) → Cand S → Cand S → Prop
  asymm : ∀ {f ts a b}, better f ts a b → ¬ better f ts b a

def Ranking.Best {P : List (Decl S)} (R : Ranking P) (f : Name) (ts : List (Ty S)) (c : Cand S) :
    Prop := IsBest (Viable P f ts) (R.better f ts) c

def Ranking.Ambiguous {P : List (Decl S)} (R : Ranking P) (f : Name) (ts : List (Ty S)) : Prop :=
  IsAmbiguous (Viable P f ts) (R.better f ts)

theorem Ranking.best_unique {P : List (Decl S)} (R : Ranking P) {f : Name} {ts : List (Ty S)}
    {a b : Cand S} (ha : R.Best f ts a) (hb : R.Best f ts b) : a = b :=
  isBest_unique R.asymm ha hb

theorem Ranking.ambiguous_iff {P : List (Decl S)} (R : Ranking P) {f : Name} {ts : List (Ty S)} :
    R.Ambiguous f ts ↔ (∃ c, Viable P f ts c) ∧ ¬ ∃ c, R.Best f ts c :=
  isAmbiguous_iff

/-- **The better-function row**: wherever a call has a viable candidate, one
of them is better than every other one. -/
def OneBest {P : List (Decl S)} (R : Ranking P) : Prop :=
  ∀ f ts, (∃ c, Viable P f ts c) → ∃ c, R.Best f ts c

theorem OneBest.not_ambiguous {P : List (Decl S)} {R : Ranking P} (h : OneBest R) (f : Name)
    (ts : List (Ty S)) : ¬ R.Ambiguous f ts := fun ha =>
  (R.ambiguous_iff.1 ha).2 (h f ts (R.ambiguous_iff.1 ha).1)

/-- **Pairwise is weaker than best.**  Three candidates ranked in a cycle are
pairwise ranked, by an asymmetric relation, and yet ambiguous: of two
definitions one is the better, but none is better than all others.  Without
transitivity, the row's pairwise wording is weaker than the standard's. -/
theorem cycle_ambiguous :
    let r : Fin 3 → Fin 3 → Prop := fun a b => b = a + 1
    (∀ a b, r a b → ¬ r b a) ∧ (∀ a b, a ≠ b → r a b ∨ r b a) ∧ IsAmbiguous (fun _ => True) r := by
  intro r
  refine ⟨by decide, by decide, ⟨⟨0, trivial⟩, ?_⟩⟩
  unfold r
  decide

/-! ## The predicate -/

/-- The template header of a declaration, if it has one. -/
def Decl.header : Decl S → Option (Header S)
  | .func h _ _ _ _ => h
  | .struct h _ _ _ => h
  | .concept _ _ _ => none

/-- **A program of FJlt**: every condition of Table `tab:kernel-conditions`,
at the standard's ranking `R` of viable functions.

* `admitted`: the grammar, the static rules, and the rows written in
  `Program.admitted`: fresh local, assigns own locals (1b), body through
  constraints (2a, in the rules), required expression (2a, `ReqShape`; not
  in its own header, `NoSelfReq`), deducible type parameters, conjunction
  (2b, a list), loop variables (3), definitions before (3, `ItemsOK`,
  `ItemsReq`), guard, cast, concept as an expression (`ItemsSat`), exact
  types (in the rules).
* `unique`: no Table row, the standard's [basic.def.odr]: a struct and a
  concept are each defined once.  Used by every theorem below.
* `structRow`: "A parameter of a struct occurs only as the type of a field or
  in the signature of its call, and the struct is always written applied."
  **Used by no proof.**
* `oneBest`: "Of two definitions of a name that accept the same argument
  types, one is the better function", as [over.match.best.general]/2 states
  it over the viable functions.  Used only by `best_call`: the rules
  (E-Call, E-Use) pick any definition that applies, and `coherent` makes that
  choice harmless.
* `oneType`, `oneReq`: "Where two definitions of a name, or two requirements
  of a declaration, accept the same argument types, they give the same result
  type".  Used only by `inFJlt.typed_unique` (`typed_unique'`).
* `coherent`: "Two definitions of a name give the same result at any
  arguments that both accept by number and by type".  Used by the totality,
  agreement and bound theorems.

The integer-literal row and the qualified-call row are readings of the
source and of the resolution, not conditions on the tree. -/
structure Program.inFJlt (p : Program S) (R : Ranking p.decls) : Prop where
  admitted : p.admitted
  unique : Unique3 p.decls
  structRow : p.StructRow
  oneBest : OneBest R
  oneType : OneType p.decls
  oneReq : ∀ d ∈ p.decls, ∀ h, d.header = some h → OneReq p.decls h.reqs
  coherent : Coherent p.decls

namespace Program.inFJlt

variable {p : Program S} {R : Ranking p.decls}

/-! ## The headline theorems under `p.inFJlt R` -/

theorem functions_total (H : p.inFJlt R) {τ : Ty S} {f : Name} {ps : List (Param S)} {B : Body S}
    (hd : Decl.func none τ f ps B ∈ p.decls) (vs : List (Value S))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs) B v' → v' = v :=
  Featherweight.functions_total p H.admitted H.unique H.coherent hd vs hvs

theorem templates_total (H : p.inFJlt R) {h : Header S} {τ : Ty S} {f : Name}
    {ps : List (Param S)} {B : Body S} (hd : Decl.func (some h) τ f ps B ∈ p.decls)
    {σs : List (Ty S)} (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (vs : List (Value S))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v ∧ VTy p.decls v (τ.subst (TSubst.mk h.params σs)) ∧
      ∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs)
        (B.subst (TSubst.mk h.params σs)) v' → v' = v :=
  Featherweight.templates_total p H.admitted H.unique H.coherent hd hlen hQ vs hvs

theorem call_operators_total (H : p.inFJlt R) {O : Name} {fs : List (Ty S × Name)} {τ : Ty S}
    {ps : List (Param S)} {B : Body S} (hd : Decl.struct none O fs (some ⟨τ, ps, B⟩) ∈ p.decls)
    (ws vs : List (Value S)) (hws : VTys p.decls ws (fs.map Prod.fst))
    (hvs : VTys p.decls vs (ps.map Param.ty)) :
    ∃ v, EBody p.decls (bindParams ps vs ++ bindFields fs ws) B v ∧ VTy p.decls v τ ∧
      ∀ v', EBody p.decls (bindParams ps vs ++ bindFields fs ws) B v' → v' = v :=
  Featherweight.call_operators_total p H.admitted H.unique H.coherent hd ws vs hws hvs

theorem struct_templates_total (H : p.inFJlt R) {h : Header S} {O : Name}
    {fs : List (Ty S × Name)} {τ : Ty S} {ps : List (Param S)} {B : Body S}
    (hd : Decl.struct (some h) O fs (some ⟨τ, ps, B⟩) ∈ p.decls) {σs : List (Ty S)}
    (hlen : σs.length = h.params.length)
    (hQ : EntAll p.decls [] (h.reqs.map (Constr.subst (TSubst.mk h.params σs))))
    (ws vs : List (Value S))
    (hws : VTys p.decls ws ((fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)).map Prod.fst))
    (hvs : VTys p.decls vs ((ps.map (Param.subst (TSubst.mk h.params σs))).map Param.ty)) :
    ∃ v, EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)) ws)
        (B.subst (TSubst.mk h.params σs)) v ∧ VTy p.decls v (τ.subst (TSubst.mk h.params σs)) ∧
      ∀ v', EBody p.decls (bindParams (ps.map (Param.subst (TSubst.mk h.params σs))) vs ++
          bindFields (fs.map fun f => (f.1.subst (TSubst.mk h.params σs), f.2)) ws)
        (B.subst (TSubst.mk h.params σs)) v' → v' = v :=
  Featherweight.struct_templates_total p H.admitted H.unique H.coherent hd hlen hQ ws vs hws hvs

theorem tests_agreement (T : Target S) (H : p.inFJlt R) : ItemsWith (TestAgrees T) [] [] p.items :=
  Featherweight.tests_agreement T p H.admitted H.unique H.coherent

theorem decls_typed (H : p.inFJlt R) {tds : List (Tm S)} (hD : DTrs p.decls tds) :
    EnvOK (ienv p.decls) p.decls ∧
    (∀ (a : TVar) (U : FTy S), (a, U) ∈ gty (ienv p.decls) p.decls → ∀ α, ¬ U.Free α) ∧
    ∀ (t : Tm S) (T : FTy S), HasTy (gty (ienv p.decls) p.decls) t T → HasTy [] (letChain 0 tds t) T :=
  Featherweight.decls_typed p H.admitted H.unique hD

theorem within_bound (H : p.inFJlt R) : p.WithinBound p.bound.1 p.bound.2 :=
  Featherweight.within_bound p H.admitted H.unique H.coherent

/-- The declarations of an admitted program are each ok in some
declarations. -/
theorem wf (H : p.inFJlt R) : WF p.decls :=
  wf_decls _ [] (items_decls p.items [] H.admitted.1)

/-- **One type** (Lemma `lem:erasure`, `typed_unique'`): in the body of a
template, under its constraints, and under no constraint, an expression has
at most one type. -/
theorem typed_unique (H : p.inFJlt R) {d : Decl S} (hd : d ∈ p.decls) {h : Header S}
    (hh : d.header = some h) {Γ : Ctx S} (e : Expr S) {τ τ' : Ty S}
    (h1 : Typed p.decls h.reqs Γ e τ) (h2 : Typed p.decls h.reqs Γ e τ') : τ = τ' := by
  have hsh : ∀ Q ∈ h.reqs, Q.Shaped := by
    cases d with
    | concept => simp [Decl.header] at hh
    | func h0 τ0 f0 ps0 B0 =>
      cases h0 with
      | none => simp [Decl.header] at hh
      | some h0 =>
        simp only [Decl.header, Option.some.injEq] at hh; subst hh
        obtain ⟨_, hQ, _⟩ := wf_template H.wf hd
        exact fun Q hq => (hQ Q hq).shaped
    | struct h0 O0 fs0 c0 =>
      cases h0 with
      | none => simp [Decl.header] at hh
      | some h0 =>
        simp only [Decl.header, Option.some.injEq] at hh; subst hh
        obtain ⟨_, hQ, _⟩ := wf_struct_t H.wf hd
        exact fun Q hq => (hQ Q hq).shaped
  exact typed_unique' H.unique H.oneType (shaped_of_wf H.wf hsh) (H.oneReq d hd h hh) e h1 h2

theorem typed_unique_nil (H : p.inFJlt R) {Γ : Ctx S} (e : Expr S) {τ τ' : Ty S}
    (h1 : Typed p.decls [] Γ e τ) (h2 : Typed p.decls [] Γ e τ') : τ = τ' :=
  typed_unique' H.unique H.oneType shaped_nil oneReq_nil e h1 h2

end Program.inFJlt

/-! ## The better function gives the value of the rules -/

/-- A viable candidate is one the rules can pick (`Picks`), at its body. -/
theorem Viable.picks {P : List (Decl S)} {f : Name} {ts : List (Ty S)} {c : Cand S}
    (h : Viable P f ts c) : Picks P f ts (candBody c).1 (candBody c).2 := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, hl, _, hts⟩⟩ := h
  · exact .inl ⟨τ, hm, hts⟩
  · refine .inr ⟨hd, τ, ps, B, σs, τ.subst (TSubst.mk hd.params σs), hm, ?_, hts⟩
    simp [Decl.inst, hl, Decl.subst, candBody]

/-- A call typed under no constraint has a viable candidate (T-Call, T-Use). -/
theorem viable_of_typed {P : List (Decl S)} {Γ : Ctx S} {f : Name} {ts : List (Ty S)}
    {es : List (Expr S)} {τ : Ty S} (h : Typed P [] Γ (.call f ts es) τ) :
    ∃ c, Viable P f ts c := by
  cases h with
  | T_Call hm hts _ => exact ⟨(_, []), hm, .inl ⟨_, _, _, rfl, rfl, hts⟩⟩
  | @T_Use _ _ _ _ _ _ αs Qs ps _ σs hm hl hQ hts _ _ =>
    refine ⟨(_, σs), hm, .inr ⟨⟨αs, Qs⟩, _, ps, _, rfl, hl, hQ, ?_⟩⟩
    rw [hts, List.map_map]; rfl
  | T_Req hn => exact (names_nil' hn).elim
  | T_Conv hn => exact (names_nil' hn).elim

/-- **Evaluation by the best function is evaluation by the rules.**  Let
`f(ē)` annotated `ts` be a call typed under no constraint in a program of
FJlt, whose arguments have values `v̄` of the types `ts`, and let the rules
(E-Call or E-Use) derive `v` for it, by any definition they pick.

(a) There is exactly one best viable candidate: `oneBest` and the asymmetry
of the ranking (and the typing, for a viable candidate).

(b) Its body at `v̄` evaluates to `v`: it is viable, so it is a function or
an instance whose constraints hold, which has a value by `functions_total` or
`templates_total` (`admitted`, `unique`, `coherent`); and `coherent` makes
that value the one the rules derive. -/
theorem best_call {p : Program S} {R : Ranking p.decls} (H : p.inFJlt R) {Γ : Ctx S} {f : Name}
    {ts : List (Ty S)} {es : List (Expr S)} {τ : Ty S} (ht : Typed p.decls [] Γ (.call f ts es) τ)
    {vs : List (Value S)} (hV : VTys p.decls vs ts) {ps₁ : List (Param S)} {B₁ : Body S}
    {v : Value S} (hP : Picks p.decls f ts ps₁ B₁) (hv : EBody p.decls (bindParams ps₁ vs) B₁ v) :
    ∃ c, R.Best f ts c ∧ (∀ c', R.Best f ts c' → c' = c) ∧
      EBody p.decls (bindParams (candBody c).1 vs) (candBody c).2 v := by
  obtain ⟨c, hc⟩ := H.oneBest f ts (viable_of_typed ht)
  refine ⟨c, hc, fun c' hc' => R.best_unique hc' hc, ?_⟩
  -- the best candidate has a value
  have hw : ∃ w, EBody p.decls (bindParams (candBody c).1 vs) (candBody c).2 w := by
    obtain ⟨d, σs⟩ := c
    obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, hl, hQ, hts⟩⟩ := hc.1
    · subst hts
      obtain ⟨w, hw, _⟩ := H.functions_total hm vs hV
      exact ⟨w, hw⟩
    · subst hts
      obtain ⟨w, hw, _⟩ := H.templates_total hm hl hQ vs hV
      exact ⟨w, hw⟩
  obtain ⟨w, hw⟩ := hw
  by_cases heq : candBody c = (ps₁, B₁)
  · rw [heq]; exact hv
  · have := H.coherent hc.1.picks hP heq hV hw hv
    subst this; exact hw

/-! ## The listings -/

namespace Listings
open Four

/-- A ranking that puts a function before a template, as
[over.match.best.general]/2.4 does; asymmetric. -/
def funFirst (P : List (Decl S4)) : Ranking P where
  better _ _ a b := (∃ τ f ps B, a.1 = .func none τ f ps B) ∧ ∃ h τ f ps B, b.1 = .func (some h) τ f ps B
  asymm := by
    rintro _ _ a b ⟨_, ⟨h, τ, f, ps, B, hb⟩⟩ ⟨⟨τ', f', ps', B', hb'⟩, _⟩
    rw [hb] at hb'; cases hb'

/-- **The struct-parameter row of the listings.**  The one struct template,
`bit_not`, has a call body with no written type, and `bit_not` is written
applied throughout. -/
theorem structRow1 : listing1.StructRow := by
  refine ⟨?_, ?_⟩ <;>
    simp [Program.decls, Item.decls, litD, flipD, litOp, Decl.StructParams]

theorem structRow2 : listing2.StructRow := by
  refine ⟨?_, ?_⟩ <;>
    simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD, litOp,
      Decl.StructParams]

theorem structRow3 : listing3.StructRow := by
  refine ⟨?_, ?_⟩ <;>
    simp [Program.decls, Item.decls, Program.written, Item.written, Decl.written, Header.written,
      CallOp.sig, Constr.written, Body.written, Step.written, Expr.written, Expr.writtenL,
      Ty.Bare, Decl.StructParams, litD, litOp, copyConstructibleD,
      copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, euclidD, gcdD, gcdTest]
  intros; subst_vars; decide

theorem structRow4 : listing4.StructRow := by
  refine ⟨?_, ?_⟩ <;>
    simp [Program.decls, Item.decls, Program.written, Item.written, Decl.written, Header.written,
      CallOp.sig, Constr.written, Body.written, Step.written, Expr.written, Expr.writtenL,
      Ty.Bare, Ty.BareL, Decl.StructParams, litD, litOp, copyConstructibleD,
      copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD, euclidD, gcdD, gcdTest, timesOverD,
      timesTest, listing4Test]
  intros; subst_vars; decide

/-- The viable candidates among the declarations of Listing 4: the literal
operator, `gcd`, the overload `times` at `bit_not<byte>, byte, size_t`, and
the template `times` at `F, T`, its arguments read off `ts`. -/
theorem viable4 {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) {f : Name}
    {ts : List (Ty S4)} {c : Cand S4} (h : Viable P f ts c) :
    (c = (litD, []) ∧ f = "operator\"\"_b") ∨ (c = (gcdD, []) ∧ f = "gcd") ∨
    (c = (timesOverD, []) ∧ f = "times" ∧ ts = [tBitNot, tByte, tSize]) ∨
    (∃ F T, c = (timesD, [F, T]) ∧ f = "times" ∧ ts = [F, T, tSize]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, hts⟩ | ⟨hd, τ, ps, B, rfl, hl, -, hts⟩⟩ := h
  · have := hsub _ hm
    simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD,
      euclidD, gcdD, timesOverD] at this
    rcases this with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
    · exact .inl ⟨rfl, rfl⟩
    · exact .inr (.inl ⟨rfl, rfl⟩)
    · exact .inr (.inr (.inl ⟨rfl, rfl, hts⟩))
  · have := hsub _ hm
    simp [litD, copyConstructibleD, copyableD, hasBitFlipD, bitNotD, isEndoD, timesD, pairD,
      euclidD, gcdD, timesOverD] at this
    obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := this
    match σs, hl with
    | [F, T], _ =>
      refine .inr (.inr (.inr ⟨F, T, rfl, rfl, ?_⟩))
      subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst]

/-- **The better-function row of Listings 3 and 4**, at the ranking that puts
a function before a template: at every call with a viable candidate, among
any declarations of Listing 4, one is better than all others.  Of the
listings only Listing 4 has two viable candidates at one call. -/
theorem oneBest4 {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) : OneBest (funFirst P) := by
  intro f ts ⟨c0, hc0⟩
  by_cases hO : Viable P f ts (timesOverD, [])
  · refine ⟨_, hO, fun c' hc' hne => ?_⟩
    rcases viable4 hsub hO with ⟨h1, _⟩ | ⟨h1, _⟩ | ⟨_, rfl, rfl⟩ | ⟨_, _, h1, _⟩
    · simp [timesOverD, litD, litOp] at h1
    · simp [timesOverD, gcdD] at h1
    · rcases viable4 hsub hc' with ⟨_, he⟩ | ⟨_, he⟩ | ⟨rfl, _, _⟩ | ⟨_, _, rfl, _, _⟩
      · exact absurd he (by decide)
      · exact absurd he (by decide)
      · exact absurd rfl hne
      · exact ⟨⟨_, _, _, _, rfl⟩, ⟨_, _, _, _, _, rfl⟩⟩
    · simp [timesOverD, timesD] at h1
  · refine ⟨c0, hc0, fun c' hc' hne => absurd ?_ hne⟩
    rcases viable4 hsub hc0 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ | ⟨F, T, rfl, rfl, rfl⟩ <;>
      rcases viable4 hsub hc' with ⟨rfl, he⟩ | ⟨rfl, he⟩ | ⟨rfl, he, hts⟩ | ⟨F', T', rfl, he, hts⟩
    all_goals first
      | rfl
      | exact absurd hc0 hO
      | exact absurd hc' hO
      | exact absurd he (by decide)
      | (simp only [List.cons.injEq, and_true] at hts
         obtain ⟨rfl, rfl⟩ := hts
         rfl)

/-- `OneReq` at each template header of Listings 3 and 4. -/
theorem oneReq_headers4 {P : List (Decl S4)} (hsub : ∀ d, d ∈ P → d ∈ decls4) :
    ∀ d ∈ P, ∀ h, d.header = some h → OneReq P h.reqs := by
  intro d hd h hh
  have := hsub _ hd
  simp only [List.mem_append, List.mem_cons, List.not_mem_nil, or_false] at this
  rcases this with (rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl) | rfl
  all_goals simp [Decl.header, litD, litOp, copyConstructibleD, copyableD, hasBitFlipD, bitNotD,
    isEndoD, timesD, pairD, euclidD, gcdD, timesOverD] at hh
  all_goals (subst hh; first | exact oneReq_bitNot hsub | exact oneReq_times hsub)

/-- **Listing 3 is a program of FJlt**, at the ranking `funFirst`. -/
theorem listing3_inFJlt : listing3.inFJlt (funFirst listing3.decls) where
  admitted := listing3_admitted
  unique := unique3
  structRow := structRow3
  oneBest := oneBest4 fun _ h => List.mem_append_left _ h
  oneType := oneType3
  oneReq := oneReq_headers4 fun _ h => List.mem_append_left _ h
  coherent := coherent3

/-- **Listing 4 is a program of FJlt**, at the ranking `funFirst`. -/
theorem listing4_inFJlt : listing4.inFJlt (funFirst listing4.decls) where
  admitted := listing4_admitted
  unique := unique4
  structRow := structRow4
  oneBest := oneBest4 fun _ h => h
  oneType := oneType4
  oneReq := oneReq_headers4 fun _ h => h
  coherent := coherent4

/-- Where every call has at most one viable candidate, every ranking meets
the better-function row. -/
theorem oneBest_of_subsingleton {P : List (Decl S4)} (R : Ranking P)
    (h : ∀ {f ts c c'}, Viable P f ts c → Viable P f ts c' → c = c') : OneBest R :=
  fun _ _ ⟨c, hc⟩ => ⟨c, hc, fun _ hc' hne => absurd (h hc' hc) hne⟩

/-! ### Listing 1: two functions of different names -/

theorem viable1 {f : Name} {ts : List (Ty S4)} {c : Cand S4} (h : Viable listing1.decls f ts c) :
    (c = (litD, []) ∧ f = "operator\"\"_b") ∨ (c = (flipD, []) ∧ f = "flip") := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, _, -, _⟩⟩ := h <;>
    simp [Program.decls, Item.decls, litD, flipD] at hm
  rcases hm with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩
  · exact .inl ⟨rfl, rfl⟩
  · exact .inr ⟨rfl, rfl⟩

theorem oneType1 : OneType listing1.decls := by
  intro f ts τ₁ τ₂ h1 h2
  rcases h1 with ⟨_, _, hm1, _⟩ | ⟨_, _, _, _, _, _, hm1, _⟩ <;>
    rcases h2 with ⟨_, _, hm2, _⟩ | ⟨_, _, _, _, _, _, hm2, _⟩ <;>
    simp [Program.decls, Item.decls, litD, flipD] at hm1 hm2
  rcases hm1 with ⟨rfl, rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl, rfl⟩ <;>
    rcases hm2 with ⟨h, he, _, _⟩ | ⟨h, he, _, _⟩ <;> first | exact h.symm | exact absurd he (by decide)

theorem listing1_inFJlt : listing1.inFJlt (funFirst listing1.decls) where
  admitted := listing1_admitted
  unique := unique1
  structRow := structRow1
  oneBest := oneBest_of_subsingleton _ fun h1 h2 => by
    rcases viable1 h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;>
      rcases viable1 h2 with ⟨rfl, he⟩ | ⟨rfl, he⟩ <;> first | rfl | exact absurd he (by decide)
  oneType := oneType1
  oneReq := fun d hd h hh => by
    simp [Program.decls, Item.decls] at hd
    rcases hd with rfl | rfl <;> simp [Decl.header, litD, litOp, flipD] at hh
  coherent := coherent1

/-! ### Listing 2: the literal operator and the template `flip` -/

theorem viable2 {f : Name} {ts : List (Ty S4)} {c : Cand S4} (h : Viable listing2.decls f ts c) :
    (c = (litD, []) ∧ f = "operator\"\"_b") ∨ (∃ σ, c = (flipTD, [σ]) ∧ f = "flip" ∧ ts = [σ]) := by
  obtain ⟨d, σs⟩ := c
  obtain ⟨hm, ⟨τ, ps, B, rfl, rfl, _⟩ | ⟨hd, τ, ps, B, rfl, hl, -, hts⟩⟩ := h
  · simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
    obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
    exact .inl ⟨rfl, rfl⟩
  · simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
    obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := hm
    match σs, hl with
    | [σ], _ =>
      refine .inr ⟨σ, rfl, rfl, ?_⟩
      subst hts; simp [Ty.subst, TSubst.mk, List.lookup, Param.subst]

theorem oneType2 : OneType listing2.decls := by
  intro f ts τ₁ τ₂ h1 h2
  have key : ∀ {τ}, Returns listing2.decls f ts τ →
      (f = "operator\"\"_b" ∧ τ = tByte) ∨ (f = "flip" ∧ ts = [τ]) := by
    intro τ h
    rcases h with ⟨ps, B, hm, hts⟩ | ⟨αs, Qs, τ₀, ps, B, σs, hm, hl, hts, hτ⟩
    · simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
      obtain ⟨rfl, rfl, rfl, rfl⟩ := hm
      exact .inl ⟨rfl, rfl⟩
    · simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hm
      obtain ⟨⟨rfl, rfl⟩, rfl, rfl, rfl, rfl⟩ := hm
      match σs, hl with
      | [σ], _ =>
        refine .inr ⟨rfl, ?_⟩
        subst hts hτ; simp [Ty.subst, TSubst.mk, List.lookup]
  rcases key h1 with ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ <;> rcases key h2 with ⟨he, rfl⟩ | ⟨he, hts⟩
  · rfl
  · exact absurd he (by decide)
  · exact absurd he (by decide)
  · simpa using hts

theorem names_bitFlip2 {Q : Constr S4} (h : Names listing2.decls [.concept "HasBitFlip" [tv "T"]] Q) :
    Q ∈ [.concept "HasBitFlip" [tv "T"], .concept "copy_constructible" [tv "T"], bitFlipReq] := by
  refine names_closed (fun Q hQ => by simp at hQ; simp [hQ]) ?_ h
  intro C σs αs Qs Q hL hc hq
  simp [Program.decls, Item.decls, litD, copyConstructibleD, hasBitFlipD, flipTD] at hc hL
  rcases hc with ⟨rfl, rfl, rfl⟩ | ⟨rfl, rfl, rfl⟩ <;>
    simp at hL <;> subst hL <;> simp at hq ⊢
  rcases hq with rfl | rfl <;>
    simp [Constr.subst, Ty.substL, Ty.subst, TSubst.mk, List.lookup, Param.subst, Req.subst,
      Expr.subst]

/-- `OneReq` for the header of `flip` (Listing 2), as `oneReq_bitNot`. -/
theorem oneReq_flip2 : OneReq listing2.decls [.concept "HasBitFlip" [tv "T"]] := by
  have key : ∀ {ps : List (Param S4)} {rs : List (Req S4)},
      Names listing2.decls [.concept "HasBitFlip" [tv "T"]] (.requires ps rs) →
      ps = [val (tv "T") "a"] ∧ rs = [⟨.un .compl (var "a"), .sameAs, tv "T"⟩] := fun hn => by
    have := names_bitFlip2 hn
    simpa using this
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro ps ps' rs rs' r r' τ τ' hn hr hn' hr' _ _ _ _
    obtain ⟨rfl, rfl⟩ := key hn
    obtain ⟨rfl, rfl⟩ := key hn'
    simp at hr hr'
    rw [hr.2, hr'.2]
  · intro ps rs u a τ b₁ b hn _ hty _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hty
  · intro ps rs o a a' τ b₁ b₂ b hn hr _ _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs f ts es τ τ' hn hr _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr
  · intro ps rs σ a es τ τ' ts hn hr _ _
    obtain ⟨rfl, rfl⟩ := key hn
    simp at hr

theorem listing2_inFJlt : listing2.inFJlt (funFirst listing2.decls) where
  admitted := listing2_admitted
  unique := unique2
  structRow := structRow2
  oneBest := oneBest_of_subsingleton _ fun h1 h2 => by
    rcases viable2 h1 with ⟨rfl, rfl⟩ | ⟨σ, rfl, rfl, rfl⟩ <;>
      rcases viable2 h2 with ⟨rfl, he⟩ | ⟨σ', rfl, he, hts⟩
    · rfl
    · exact absurd he (by decide)
    · exact absurd he (by decide)
    · simp at hts; subst hts; rfl
  oneType := oneType2
  oneReq := fun d hd h hh => by
    simp [Program.decls, Item.decls] at hd
    rcases hd with rfl | rfl | rfl | rfl <;>
      simp [Decl.header, litD, litOp, copyConstructibleD, hasBitFlipD, flipTD] at hh
    subst hh; exact oneReq_flip2
  coherent := coherent2

/-- **The listings are programs of FJlt**, each at the ranking that puts a
function before a template. -/
theorem listings_inFJlt :
    listing1.inFJlt (funFirst _) ∧ listing2.inFJlt (funFirst _) ∧
    listing3.inFJlt (funFirst _) ∧ listing4.inFJlt (funFirst _) :=
  ⟨listing1_inFJlt, listing2_inFJlt, listing3_inFJlt, listing4_inFJlt⟩

end Listings

end Jlt.Featherweight
