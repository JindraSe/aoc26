import Aoc26.Basic
import Std.Data.HashMap
import Std.Data.HashSet

abbrev RawCons := Std.HashMap Nat (List Nat)
abbrev FullCons := Std.HashMap Nat (Std.HashSet Nat)

def parseList (ys : String.Slice) : List Nat :=
  ys.split "," |>.filterMap (fun y => y.toNat!) |>.toList

def parseLine (l : String.Slice) : Nat × (List Nat) :=
  if let [x, ys] := l.toString.splitOn "-" then (x.toNat!, parseList ys)
  else panic! "Bad line: {l}"

def parse (s : String) : RawCons :=
  s.lines.map parseLine |>.fold (init := {}) (fun hm (n, nl) => hm.insert n nl)

def collectCons (rc : RawCons) : FullCons :=
  let conPairs := rc.iter.flatMap (fun (x, ys) => ys.map (fun y => (x, y)) |>.iter)
  let addEdge (fc : FullCons) (x y : Nat) : FullCons :=
    fc.alter x (fun l => some ((l.getD {}).insert y))
  conPairs.fold (fun fc (x, y) => addEdge (addEdge fc x y) y x) {}

def remNonmaxCon (fc : FullCons) : FullCons :=
  let max_con := fc.iter.map (·.2.size) |>.fold (max) 0
  let fc_keyclear := fc.filter (fun _ ys => ys.size = max_con)
  fc_keyclear.map (fun _ ys => ys.filter (fun y => fc_keyclear.contains y))

partial def task01 (rc : RawCons) : Int :=
  let fc := collectCons rc
  let rec findLast (fc : FullCons) : Option Nat :=
    let trimmed := remNonmaxCon fc
    if trimmed.size == fc.size then none -- termination on bad input
    else if trimmed.size == 1 then (some trimmed.keys[0]!)
    else findLast trimmed
  if let some r := findLast fc then r else -1

def task02 (_ : RawCons) : Int := 0

def main := mainTemplate parse task01 task02
