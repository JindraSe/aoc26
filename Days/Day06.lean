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

partial def findCenter (fc : FullCons) : Option Nat :=
  let rec lastRemaining (fc : FullCons) : Option Nat :=
    let trimmed := remNonmaxCon fc
    if trimmed.size == fc.size then none -- termination on bad input
    else if trimmed.size == 1 then (some trimmed.keys[0]!)
    else lastRemaining trimmed
  lastRemaining fc

partial def task01 (rc : RawCons) : Int :=
  let fc := collectCons rc
  if let some r := findCenter fc then r else -1

structure CoorMap where
  coorToNum : Std.HashMap (Int × Int) Nat
  numToCoor : Std.HashMap Nat (Int × Int)

namespace CoorMap

def set (cm : CoorMap) (coor : Int × Int) (num : Nat) :=
  CoorMap.mk (cm.coorToNum.insert coor num) (cm.numToCoor.insert num coor)

def mapCoors (cm : CoorMap) (f : (Int × Int) → (Int × Int)) : CoorMap :=
  CoorMap.mk
    (cm.coorToNum.fold (fun nm c n => nm.insert (f c) n) {})
    (cm.numToCoor.map (fun _ c => f c))

def shift (cm : CoorMap) (v : Int × Int) : CoorMap :=
  cm.mapCoors (fun c => (c.1 + v.1, c.2 + v.2))

def rotateCW (cm : CoorMap) : CoorMap := cm.mapCoors (fun (x, y) => (y, -x))

def flipx (cm : CoorMap) : CoorMap := cm.mapCoors (fun (x, y) => (-x, y))

def alignCoor (cm : CoorMap) (n : Nat) (c : (Int × Int)) : CoorMap :=
  let ncoor := cm.numToCoor.get! n
  cm.shift (c.1 - ncoor.1, c.2 - ncoor.2)

def setOrigin (cm : CoorMap) (n : Nat) : CoorMap := cm.alignCoor n (0, 0)

end CoorMap

def _nextRow (fc : FullCons) (rows : List (List Nat)) : (List Nat) :=
  let forbidden := rows.take 2 |>.flatten
  rows[0]!.map (fun n => fc.get! n
    |>.iter.filter (!forbidden.contains ·) |>.first? |>.get!)

def buildCoors (fc : FullCons) : CoorMap :=
  let side_len := fc.size.sqrt
  let corner := fc.iter.find? (·.2.size == 2) |>.get! |>.1
  let row1 := (1 ... side_len).iter.fold (init := [corner]) (fun xs _ => 
    (fc.get! (xs.head!)
      |>.iter.filter (!xs.contains ·)
      |>.find? (fun n => (fc.get! n).size < 4) |>.get!)
    :: xs)
  let rows := (1 ... side_len).iter.fold (init := [row1]) (fun rows _ =>
    (_nextRow fc rows) :: rows)
  let coors := (0 ... side_len).toList.flatMap (fun x =>
    (0 ... side_len).toList.map (fun y => (x, y)))
  coors.foldl (init := CoorMap.mk {} {}) (fun cm (x, y) =>
    cm.set (x, y) rows[x]![y]!) 

def task02 (rc : RawCons) : (Int × Int) := Id.run do
  let fc := collectCons rc
  let center := findCenter fc |>.get!
  let mut cm := buildCoors fc

  let check (cm : CoorMap) : Bool :=
    cm.numToCoor.get! 2 == (29, 59) && cm.numToCoor.get! 3 == (56, 35)

  for _ in 0 ... 2 do
    cm := cm.setOrigin center |>.flipx
    for _ in 0 ... 4 do
      cm := cm.setOrigin center |>.rotateCW |>.alignCoor 1 (47, 30)
      if check cm then
        return cm.numToCoor.get! 2026

  return (-1, -1)

def main := mainTemplate parse task01 task02
