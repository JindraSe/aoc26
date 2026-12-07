import Aoc26.Basic

def parse (input : String) : List Nat :=
   input.lines.first?.getD "" |>.copy.toList.map fun c => match c with
     | 'r' => 0 | 'o' => 1 | 'y' => 2 | 'g' => 3 | 'b' => 4 | 'v' => 5
     | _ => panic! "Unexpected letter in input!"

def dist (loc goal : Nat) : Nat :=
  if loc >= goal then goal + 6 - loc else goal - loc

def task01 (goals : List Nat) : Int :=
  goals.foldl (init := (0, 0)) (fun (l, d) g => (g, d + dist l g)) |>.2

-- returns final location, steps taken in total
def tdist (loc goal times : Nat) : (Nat × Nat) :=
  if times == 0 then (loc, 0) else (goal, 6 * (times - 1) + dist loc goal)

-- TODO: use set, get and prove correctness?
def task02 (goals : List Nat) : Int :=
  let occs := goals.foldl (init := #[0,0,0,0,0,0]) fun l g => l.set! g (1 + l.getD g 0)
  [0, 5, 4, 3, 2, 1].foldl (init := (0, 0)) (fun (l, d) g =>
    let (nl, dt) := tdist l g (occs.getD g 0) ; (nl, d + dt)
  ) |>.2

def main := mainTemplate parse task01 task02
