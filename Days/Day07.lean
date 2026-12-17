import Aoc26.Basic
import Std.Data.HashMap
import Std.Data.HashSet

structure Eqn where
  coeffs : Std.HashMap String Int
  rhs : Int

namespace Eqn

def add (e1 e2 : Eqn) : Eqn := Id.run do
  let mut ncoeffs := {}
  for (a, c1) in e1.coeffs do
    if let some c2 := e2.coeffs.get? a then
      if c1 + c2 != 0 then 
        ncoeffs := ncoeffs.insert a (c1 + c2)
    else
      ncoeffs := ncoeffs.insert a c1
  for (a, c2) in e2.coeffs do
    if e1.coeffs.get? a |>.isNone then
      ncoeffs := ncoeffs.insert a c2
  return Eqn.mk ncoeffs (e1.rhs + e2.rhs)

def mul (eqn : Eqn) (n : Int) :=
  Eqn.mk (eqn.coeffs.map fun _ c => c * n) (eqn.rhs * n)

def eliminate (e1 e2 : Eqn) (a : String) : Eqn :=
  let (ac1, ac2) := (e1.coeffs.get! a, e2.coeffs.get! a)
  let e1sc := e1.mul ac2
  let e2sc := e2.mul (-ac1)
  let res := e1sc.add e2sc
  let g := res.coeffs.fold (fun g _ c => c.natAbs.gcd g) res.rhs.natAbs
  if g == 1 then
    res
  else
    Eqn.mk (res.coeffs.map fun _ c => c / g) (res.rhs / g)

def get? (e : Eqn) (a : String) : Option Int := do
  let true := e.coeffs.size == 1 | none
  let some i := e.coeffs.get? a | none
  return e.rhs / i

end Eqn

deriving instance Inhabited for Eqn

abbrev EqnMap := Std.HashMap Nat Eqn
abbrev LocEqnMap := Std.HashMap String (List Nat)

def parse_coor (cs : String.Slice) : Option (Int × Int) := do
  let [l, r] := cs.toString.splitOn ","  | none
  return (← l.dropPrefix "+" |>.toInt?, ← r.dropPrefix "+" |>.toInt?)

def parse_line (l: String.Slice) : Option (Eqn × Eqn) := do
  let [a, inst] :=  l.toString.splitOn " is " | none
  if let some cs := inst.dropPrefix? "at " then
    let some coor := parse_coor cs | none
    return (Eqn.mk {(a, 1)} coor.1, Eqn.mk {(a, 1)} coor.2)
  else if let some anb := inst.dropPrefix? "between " then
    let [b, c] := anb.toString.splitOn " and " | none
    let coeffs: Std.HashMap String Int := {(a, 2), (b, -1), (c, -1)}
    return (Eqn.mk coeffs 0, Eqn.mk coeffs 0)
  else
    let [cs, b] := inst.splitOn " from " | none
    let some coor := parse_coor cs | none
    let coeffs: Std.HashMap String Int := {(a, 1), (b, -1)}
    return (Eqn.mk coeffs coor.1, Eqn.mk coeffs coor.2)

def parse (s : String) : (EqnMap) × (EqnMap) := Id.run do
  let mut (xEqns, yEqns) := ({}, {})
  for ((xEqn, yEqn), i) in s.lines.filterMap parse_line |>.toList.zipIdx do
    (xEqns, yEqns) := (xEqns.insert i xEqn, yEqns.insert i yEqn)
  return (xEqns, yEqns)

def locEqns (em : EqnMap) : LocEqnMap := Id.run do
  let mut res := {}
  for (s, i) in em.fold (fun l i e => l ++ e.coeffs.keys.map (·, i)) [] do
    res := res.alter s (fun l => some (i :: (l.getD [])))
  return res

def relevLocs (goal : String) (em : EqnMap) : Std.HashSet String := Id.run do
  let leqn := locEqns em
  let mut res := {goal}
  let mut wl := [goal]
  for _ in (0 ... leqn.size) do -- upper bound on 
    let a :: nwl := wl | break
    wl := nwl
    for i in leqn.get! a do 
      for b in (em.get! i).coeffs.keys do
        if res.contains b then continue
        (res, wl) := (res.insert b, b :: wl)
  return res

def relevEqns (goal : String) (em : EqnMap) : EqnMap :=
  let rLocs := relevLocs goal em
  em.filter (fun _ eqn =>
    (eqn.coeffs.iter.find? (fun (a, _) => rLocs.contains a)).isSome)

def eliminateLoc (a : String) (em : EqnMap) (lem : LocEqnMap)
    : (EqnMap × LocEqnMap) := Id.run do
  if let (eqni :: eqnis) := lem.get! a then
    let (eqn, eqns) := (em.get! eqni, eqnis.map (em.get! ·))
    let eliminated := eqns.map (·.eliminate eqn a)
    let mut nem := em.alter eqni (fun _ => none)
    for (i, neqn) in eqnis.zip eliminated do
      nem := nem.insert i neqn
    return (nem, locEqns nem)
  else
    (em, lem)

def solveEqns (goal : String) (em : EqnMap) : Int := Id.run do
  let mut em := relevEqns goal em
  let mut leqn := locEqns em
  for _ in (0 ... leqn.size) do
    let geqns := (leqn.get! goal).map (em.get! ·)
    assert! geqns.length != 0
    if let some i := geqns.iter.filterMap (·.get? goal) |>.first? then
      return i
    let o : String := geqns.iter.filterMap (fun e =>
        (Eqn.coeffs e).iter.filter (·.1 != goal) |>.first?)
      |>.first? |>.get! |>.1
    (em, leqn) := eliminateLoc o em leqn
  panic! "No solution to eqation found!"

def task01 (xyeqns : (EqnMap × EqnMap)) : (Int × Int) :=
  (solveEqns "SHOVEL" xyeqns.1, solveEqns "SHOVEL" xyeqns.2)

def task02 (xyeqns : (EqnMap × EqnMap)) : (Int × Int) :=
  (solveEqns "X" xyeqns.1, solveEqns "X" xyeqns.2)

def main := mainTemplate parse task01 task02
