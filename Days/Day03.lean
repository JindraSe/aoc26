import Aoc26.Basic
import Std.Data.Iterators

abbrev Forest := Array (Array Bool)

def parse (input : String) : Forest :=
  input.lines.map (fun l => l.chars.map (fun c => c == '#') |>.toArray)
    |>.toArray

def fheight (f : Forest) : Nat := f.size
def fwidth (f : Forest) : Nat := f.map (fun l => l.size) |>.max? |>.getD 0
def get2d (f : Forest) (x y : Nat) : Bool := (f.getD y #[]).getD x false

def isSquare (f : Forest) (x y w : Nat) : Bool :=
  get2d f x y && get2d f (x + w) y
  && get2d f x (y + w) && get2d f (x + w) (y + w)

def task01 (f : Forest) : Int :=
  Int.ofNat <|
    (0 ...= fwidth f).iter.map (fun x =>
      (0 ...= fheight f).iter.map (fun y =>
        (1 ...= fheight f).iter.filter (fun w => isSquare f x y w) |>.length)
      |>.fold (. + .) 0 )
    |>.fold (. + .) 0

def get2di (f : Forest) (x y : Int) : Bool :=
  match (x, y) with
  | (Int.ofNat xn, Int.ofNat yn) => get2d f xn yn
  | _ => false

def isRotSquare (f : Forest) (x y dx dy : Int) : Bool :=
  get2di f x y && get2di f (x + dx) (y + dy)
  && get2di f (x + dx - dy) (y + dy + dx)
  && get2di f (x - dy) (y + dx)

-- nesting goes brrr
def task02 (f : Forest) : Int := Id.run do
  let (width, height) := (fwidth f, fheight f)
  let mut n := 0
  for x in 0 ...= width do
    for y in 0 ...= height do
      if !(get2d f x y) then continue
      for dx in 1 ...= width - x do
        for dy in 0 ...= height - y do
          if isRotSquare f x y dx dy then n := n + 1
  return n

def main := mainTemplate parse task01 task02
