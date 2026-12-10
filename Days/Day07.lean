import Aoc26.Basic
import Std.Data.HashMap

inductive LocInst where
  | At (x y : Int)
  | Between (a b : String)
  | From (x y : Int) (a : String)

deriving instance Inhabited for LocInst

abbrev LocInstMap := Std.HashMap String LocInst

def parse_coor (cs : String.Slice) : Option (Int × Int) := do
  let [l, r] := cs.toString.splitOn ","  | none
  return (← l.dropPrefix "+" |>.toInt?, ← r.dropPrefix "+" |>.toInt?)

def parse_linst (lis : String.Slice) : Option LocInst := do
  if let some cs := lis.dropPrefix? "at " then
    let some coor := parse_coor cs | none
    return LocInst.At coor.1 coor.2
  else if let some anb := lis.dropPrefix? "between " then
    let [a, b] := anb.toString.splitOn " and " | none
    return LocInst.Between a b
  else
    let [cs, a] := lis.toString.splitOn " from " | none
    let some coor := parse_coor cs | none
    return LocInst.From coor.1 coor.2 a

def parse_line (l: String.Slice) : Option (String × LocInst) := do
  let [a, lis] :=  l.toString.splitOn " is " | none
  let some li := parse_linst lis | none
  return (a, li)

def parse (s : String) : LocInstMap :=
  ({} : LocInstMap).insertMany (s.lines.filterMap parse_line)

def trySimplify (lim : LocInstMap) (a : String) : Option LocInst := do
  let cl := lim.get? a
  if let LocInst.From dx dy b := cl then
    let LocInst.At x y := lim.get? b | none
    return LocInst.At (x + dx) (y + dy)
  else if let LocInst.Between b c := cl then
    let LocInst.At xb yb := lim.get? b | none
    let LocInst.At xc yc := lim.get? c | none
    return LocInst.At ((xb + xc) / 2) ((yb + yc) / 2)
  none 

partial def task01 (lim : LocInstMap) : (Int × Int) :=
  let rec simpTillShovel (lim : LocInstMap) : Option (Int × Int) := do
    if let LocInst.At x y := lim.get? "SHOVEL" then
      return (x, y)
    let simplified := lim.map fun a li => trySimplify lim a |>.getD li
    simpTillShovel simplified
  simpTillShovel lim |>.getD (-1, -1)

def task02 (_ : LocInstMap) : Unit := ()

def main := mainTemplate parse task01 task02
