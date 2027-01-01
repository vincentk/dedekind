/-
Scratch metaprogram (not part of the repository).  Run from a copy of the
lean directory:  lake env lean <this file>
Prints tab-separated lines:
  DECL  <name> <module> <kind> <parent>      every declaration of a Jlt module
  FIELD <field>                              the fields of Program.admitted
  USES  <theorem> <field> <how>              fields a theorem's proof reaches
  CASES <theorem> <const>                    the proof reaches a casesOn/rec/mk of the structure
-/
import Lean
import Jlt
open Lean Meta

def modOf (env : Environment) (n : Name) : Option Name :=
  (env.getModuleIdxFor? n).map fun i => env.header.moduleNames[i.toNat]!

def isJlt (env : Environment) (n : Name) : Bool :=
  match modOf env n with
  | some m => m.getRoot == `Jlt
  | none => false

def kindOf (env : Environment) (n : Name) (ci : ConstantInfo) : String × String :=
  match ci with
  | .thmInfo _ => ("theorem", "")
  | .defnInfo _ => if isStructure env n then ("structure", "") else
      (if (env.getProjectionFnInfo? n).isSome then ("projection", "") else ("def", ""))
  | .axiomInfo _ => ("axiom", "")
  | .opaqueInfo _ => ("opaque", "")
  | .quotInfo _ => ("quot", "")
  | .inductInfo _ => (if isStructure env n then "structure" else "inductive", "")
  | .ctorInfo c => ("constructor", c.induct.toString)
  | .recInfo _ => ("recursor", "")

/-- Direct constants of a declaration's value, and projections by `Expr.proj`. -/
def directs (ci : ConstantInfo) : NameSet × Array (Name × Nat) := Id.run do
  let some v := ci.value? (allowOpaque := true) | return ({}, #[])
  let cs := v.getUsedConstants.foldl (fun s n => s.insert n) ({} : NameSet)
  -- collect Expr.proj nodes
  let mut projs : Array (Name × Nat) := #[]
  let rec go (e : Expr) (acc : Array (Name × Nat)) (fuel : Nat) : Array (Name × Nat) :=
    match fuel with
    | 0 => acc
    | fuel+1 =>
      match e with
      | .proj s i b => go b (acc.push (s, i)) fuel
      | .app f a => go a (go f acc fuel) fuel
      | .lam _ t b _ => go b (go t acc fuel) fuel
      | .forallE _ t b _ => go b (go t acc fuel) fuel
      | .letE _ t v b _ => go b (go v (go t acc fuel) fuel) fuel
      | .mdata _ b => go b acc fuel
      | _ => acc
  projs := go v #[] 100000
  return (cs, projs)

def main : IO Unit := pure ()

#eval show MetaM Unit from do
  let env ← getEnv
  let adm := `Jlt.Featherweight.Program.admitted
  let fields := getStructureFields env adm
  for f in fields do IO.println s!"FIELD\t{f}"
  -- names of Lean's core library that the paper cites
  for c in [`propext, `Classical.choice, `Quot.sound] do
    if env.contains c then IO.println s!"CORE\t{c}"
  let projFns : NameMap Name := fields.foldl (fun m f => m.insert (adm ++ f) f) {}
  let mut jlt : Array (Name × ConstantInfo) := #[]
  for (n, ci) in env.constants.toList do
    if isJlt env n then
      jlt := jlt.push (n, ci)
      let (k0, p) := kindOf env n ci
      let k := if (env.getProjectionFnInfo? n).isSome then "projection" else k0
      IO.println s!"DECL\t{n}\t{(modOf env n).getD .anonymous}\t{k}\t{p}\t{n.isInternalDetail}"
  -- theorems with an admitted binder
  -- an admitted hypothesis: a binder of the theorem's statement whose type is `Program.admitted _ _`
  let rec binders (t : Expr) (fuel : Nat) : Bool :=
    match fuel, t with
    | 0, _ => false
    | fuel+1, .forallE _ d b _ => d.getAppFn.isConstOf adm || binders b fuel
    | fuel+1, .mdata _ b => binders b fuel
    | _, _ => false
  let hasAdm (t : Expr) : Bool := binders t 1000
  for (n, ci) in jlt do
    match ci with
    | .thmInfo _ =>
      if hasAdm ci.type then
        IO.println s!"ADMTHM\t{n}\t{(directs ci).1.toList.length}"
        -- DFS over Jlt constants
        let mut seen : NameSet := {}
        let mut stack : Array Name := #[n]
        let mut used : NameMap String := {}
        let mut cases : NameSet := {}
        while !stack.isEmpty do
          let c := stack.back!
          stack := stack.pop
          if seen.contains c then continue
          seen := seen.insert c
          let some cci := env.find? c | continue
          let (cs, ps) := directs cci
          for (s, i) in ps do
            if s == adm then
              let f := fields[i]!
              if !used.contains f then used := used.insert f s!"proj@{c}"
          for d in cs.toList do
            if let some f := projFns.find? d then
              if !used.contains f then used := used.insert f (if c == n then "direct" else s!"via {c}")
            else if d == adm ++ `casesOn || d == adm ++ `rec || d == adm ++ `recOn || d == adm ++ `mk then
              cases := cases.insert d
            else if isJlt env d && !seen.contains d then
              stack := stack.push d
        for (f, how) in used.toList do
          IO.println s!"USES\t{n}\t{f}\t{how}"
        for d in cases.toList do
          IO.println s!"CASES\t{n}\t{d}"
    | _ => pure ()
