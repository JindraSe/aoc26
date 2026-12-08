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

def freqClassValues (bc : Array Nat) (frq ix : Nat) :=
  (ix ... bc.size).iter.stepSize frq |>.map (bc[·]!) |>.filter (· != 0)

def goodFrequency (bc : Array Nat) (frq : Nat) : Bool :=
  (0 ... frq).iter.all (fun ix =>
    let v := freqClassValues bc frq ix |>.first? |>.getD 0
    freqClassValues bc frq ix |>.all (· == v))

def bcodeCost (bc : Array Nat) : Int :=
  (1 ...= bc.size - 1).iter.find? (goodFrequency bc) |>.getD bc.size

def task01 (bcodes : Array (Array Nat)) : Int := bcodes.map bcodeCost |>.sum

def task02 (bcodes : Array (Array Nat)) : Int := bcodes.flatten |> bcodeCost

def main := mainTemplate parse task01 task02
