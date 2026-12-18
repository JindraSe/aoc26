import Aoc26.Basic
import Std.Data.Iterators

inductive Tile where
  | Obst | Dama | Vert | Hori | BeRi | BeLe | AbRi | AbLe

deriving instance Inhabited for Tile
deriving instance BEq for Tile

namespace Tile

def cost (t : Tile) : Nat := match t with
| Vert => 2 | Hori => 3 | BeRi => 5 | BeLe => 7 | AbRi => 11 | AbLe => 13
| _ => 0

def toBit (t : Tile) : Nat := match t with
| Vert => 1 | Hori => 2 | BeRi => 4 | BeLe => 8 | AbRi => 16 | AbLe => 32
| _ => 0

end Tile

abbrev Mainboard := Array (Array Tile)

namespace Mainboard

def size (m : Mainboard) : Nat := m.iter.map Array.size |>.fold (· + ·) 0

def cost (m : Mainboard) : Nat := Id.run do
  let pFactor (x y : Nat) : Nat := 1 + 1000 * x + y
  let mut res := 0
  for (y, row) in (0 ... m.size).iter.zip m.iter do
    for (x, t) in (0 ... row.size).iter.zip row.iter do
      res := res + (pFactor x y) * t.cost
  res

def linkedAbove? (m : Mainboard) (x y : Nat) : Option Bool :=
  if y == 0 then false
  else match m[y - 1]![x]! with
  | Tile.Vert | Tile.BeRi | Tile.BeLe => true
  | Tile.Obst | Tile.Hori | Tile.AbRi | Tile.AbLe => false
  | _ => none

def linkedBelow? (m : Mainboard) (x y : Nat) : Option Bool :=
  if let some r := m[y + 1]? then
    match r[x]! with
    | Tile.Vert | Tile.AbRi | Tile.AbLe => true
    | Tile.Obst | Tile.Hori | Tile.BeRi | Tile.BeLe => false
    | _ => none
  else false

def linkedRight? (m : Mainboard) (x y : Nat) : Option Bool :=
  if let some t := m[y]![x + 1]? then
    match t with
    | Tile.Hori | Tile.BeLe | Tile.AbLe => true
    | Tile.Obst | Tile.Vert | Tile.BeRi | Tile.AbRi => false
    | _ => none
  else false

def linkedLeft? (m : Mainboard) (x y : Nat) : Option Bool :=
  if x == 0 then false
  else match m[y]![x - 1]! with
    | Tile.Hori | Tile.BeRi | Tile.AbRi => true
    | Tile.Obst | Tile.Vert | Tile.BeLe | Tile.AbLe => false
    | _ => none
   
def deduce? (m : Mainboard) (x y : Nat) : Option Tile :=
  let la := m.linkedAbove? x y
  let lb := m.linkedBelow? x y
  let lr := m.linkedRight? x y
  let ll := m.linkedLeft? x y
  match (la, lb, lr, ll) with
  | (some true, some true, _, _)
  | (_, _, some false, some false) => some Tile.Vert
  | (some true, _, some true, _)
  | (_, some false, _, some false) => some Tile.AbRi
  | (some true, _, _, some true)
  | (_, some false, some false, _) => some Tile.AbLe
  | (_, some true, some true, _)
  | (some false, _, _, some false) => some Tile.BeRi
  | (_, some true, _, some true)
  | (some false, _, some false, _) => some Tile.BeLe
  | (_, _, some true, some true)
  | (some false, some false, _, _) => some Tile.Hori
  | _ => none

def deduceMany (m : Mainboard) : Mainboard := Id.run do
  let mut m := m
  for _ in 0 ... m.size do
    let mut stable := true
    for (y, row) in (0 ... m.size).iter.zip m.iter do
      for (x, t) in (0 ... row.size).iter.zip row.iter do
        let nt := match t with | Tile.Dama => m.deduce? x y |>.getD t | _ => t
        m := m.set! y (m[y]!.set! x nt)
        stable := stable && nt == t
    if stable then break
  return m

end Mainboard

def parseSymbol (c : Char) : Tile :=
  match c with
  | '#' => Tile.Obst
  | '.' => Tile.Dama
  | '|' => Tile.Vert
  | '-' => Tile.Hori
  | 'F' => Tile.BeRi
  | '7' => Tile.BeLe
  | 'L' => Tile.AbRi
  | 'J' => Tile.AbLe
  | _ => panic! s!"Unexpected tile: {c}!"

def parse (input : String) : Mainboard :=
  input.lines.map (·.chars.map parseSymbol |>.toArray) |>.toArray

def task01 (m : Mainboard) : Nat := m.deduceMany.cost

def task02 (_ : Mainboard) : Unit := ()

def main := mainTemplate parse task01 task02
