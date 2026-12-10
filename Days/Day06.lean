import Aoc26.Basic
import Std.Data.HashMap
import Std.Data.HashSet

abbrev NeighborsMap := Std.HashMap Nat (Std.HashSet Nat)
abbrev CoordinateMap := Std.HashMap Nat (Int × Int)

def parseList (ys : String.Slice) : List Nat :=
  ys.split "," |>.filterMap (fun y => y.toNat!) |>.toList

def parseLine (l : String.Slice) : Nat × (List Nat) :=
  if let [x, ys] := l.toString.splitOn "-" then (x.toNat!, parseList ys)
  else panic! "Bad line: {l}"

def parse (s : String) : NeighborsMap :=
  let conPairs := s.lines.map parseLine |>.flatMap (fun (x, ys) =>
    ys.map (fun y => (x, y)) |>.iter)
  let addEdge (nb : NeighborsMap) (x y : Nat) : NeighborsMap :=
    nb.alter x (fun l => some ((l.getD {}).insert y))
  conPairs.fold (fun nb (x, y) => addEdge (addEdge nb x y) y x) {}

def remNonmaxCon (nb : NeighborsMap) : NeighborsMap :=
  let max_con := nb.iter.map (·.2.size) |>.fold (max) 0
  let nb_keyclear := nb.filter (fun _ ys => ys.size = max_con)
  nb_keyclear.map (fun _ ys => ys.filter (fun y => nb_keyclear.contains y))

partial def task01 (nb : NeighborsMap) : Int :=
  let rec lastRemaining (nb : NeighborsMap) : Option Nat :=
    let trimmed := remNonmaxCon nb
    if trimmed.size == nb.size then none -- termination on bad input
    else if trimmed.size == 1 then (some trimmed.keys[0]!)
    else lastRemaining trimmed
  if let some r := lastRemaining nb then r else -1

def rotateCW (cm : CoordinateMap) : CoordinateMap := cm.map (fun _ (x, y) => (y, -x))
def flipx (cm : CoordinateMap) : CoordinateMap := cm.map (fun _ (x, y) => (-x, y))

def alignCoor (cm : CoordinateMap) (n : Nat) (c : (Int × Int)) : CoordinateMap :=
  let ncoor := cm.get! n
  cm.map fun _ (x, y) => (x + c.1 - ncoor.1, y + c.2 - ncoor.2)

def _fRow (nb : NeighborsMap) : List Nat :=
  let corner := nb.iter.find? (·.2.size == 2) |>.get! |>.1
  (1 ... nb.size.sqrt).iter.fold (init := [corner]) (fun xs _ => 
    (nb.get! (xs.head!)
      |>.iter.filter (!xs.contains ·)
      |>.find? (fun n => (nb.get! n).size < 4) |>.get!) :: xs)

def _nRow (nb : NeighborsMap) (rows : List (List Nat)) : List Nat :=
  let forbidden := rows.take 2 |>.flatten
  rows[0]!.map (fun n => nb.get! n
    |>.iter.filter (!forbidden.contains ·) |>.first? |>.get!)

def buildCoors (nb : NeighborsMap) : CoordinateMap :=
  let side_len := nb.size.sqrt
  let rows := (1 ... side_len).iter.fold (init := [_fRow nb]) (fun rows _ =>
    (_nRow nb rows) :: rows)
  let coors := (0 ... side_len).iter.flatMap (fun x =>
    (0 ... side_len).toList.map (fun y => (x, y)) |>.iter)
  coors.fold (init := {}) (fun cm (x, y) => cm.insert rows[x]![y]! (x, y))

def task02 (nb : NeighborsMap) : (Int × Int) := Id.run do
  let mut cm := buildCoors nb

  for _ in 0 ... 2 do
    cm := flipx cm
    for _ in 0 ... 4 do
      cm := rotateCW cm |> alignCoor (n := 1) (c := (47, 30))
      if cm.get! 2 == (29, 59) && cm.get! 3 == (56, 35) then
        return cm.get! 2026

  return (-1, -1)

def main := mainTemplate parse task01 task02
