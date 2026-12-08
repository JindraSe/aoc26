import Aoc26.Basic
import Std.Data.Iterators
import Std.Data.HashSet

def parse (input : String) : Array (Array Nat) :=
  input.lines.filter (!·.isEmpty) |>.map (fun l =>
    l.chars.map (fun c =>
      match c with
        | '?' => 0 | 'r' => 1 | 'o' => 2 | 'y' => 3 | 'g' => 4 | 'b' => 5 | 'v' => 6
        | _ => panic! "Unexpected letter in input!")
      |>.toArray)
    |>.toArray

def forbidFreq (bcode : Array Nat) (ix : Nat) : Std.HashSet Nat := Id.run do
  let vx := bcode.getD ix 0
  if vx == 0 then
    return {}
  let mut forbid := {}
  for frq in 1 ...= bcode.size - ix do
    for n in 1 ...= 1 + (bcode.size - ix) / frq do
      let vy := bcode.getD (ix + n * frq) 0
      if vy != 0 && vy != vx then
        forbid := forbid.insert frq
        break
  return forbid

def mexPos (s : Std.HashSet Nat) : Nat :=
  (1 ...= s.size + 1).iter.find? (· ∉ s) |>.getD (s.size + 1)

def bcodeCost (bc : Array Nat) : Int :=
    (0 ... bc.size).iter.map (forbidFreq bc) |>.fold (· ∪ ·) {} |> mexPos

def task01 (bcodes : Array (Array Nat)) : Int := bcodes.map bcodeCost |>.sum

def task02 (bcodes : Array (Array Nat)) : Int := bcodes.flatten |> bcodeCost

def main := mainTemplate parse task01 task02
