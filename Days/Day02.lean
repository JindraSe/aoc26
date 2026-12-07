import Aoc26.Basic

abbrev zeros : (Int × Int) := (0, 0)

def parse (input : String) : List Int :=
   input.lines.first?.getD "" |>.copy.toList.map fun c =>
     match c with
     | 'r' => 0 | 'o' => 1 | 'y' => 2 | 'g' => 3 | 'b' => 4 | 'v' => 5
     | _ => panic! "Unexpected letter in input!"

def dist (loc goal : Int) : Int :=
  if loc >= goal then goal + 6 - loc else goal - loc

def task01 (goals : List Int) : Int :=
  goals.foldl (init := (0, 0)) (fun (l, d) g => (g, d + dist l g)) |>.2

def task02 (_ : List Int) : Int := 0

def main := mainTemplate parse task01 task02
