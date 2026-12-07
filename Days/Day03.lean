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
    (0...(fwidth f)).iter.map (fun x =>
      (0...(fheight f)).iter.map (fun y =>
        (1...(fheight f)).iter.filter (fun w => isSquare f x y w) |>.length)
      |>.fold (. + .) 0 )
    |>.fold (. + .) 0

def task02 (_ : Forest) : Int := 0

def main := mainTemplate parse task01 task02
