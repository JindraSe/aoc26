import Aoc26.Basic
import Std.Data.Iterators

def parse (input : String) : (String × Nat × Nat) :=
  if let [seedl, psl, pll] := input.lines.take 3 |>.toList then
    let seed := seedl.dropPrefix "Seed: " |>.toString
    let ps := psl.dropPrefix "Password start: " |>.toNat!
    let pl := pll.dropPrefix "Password length: " |>.toNat!
    (seed, ps, pl)
  else panic! "Cannot parse input file!"

def sizeAtGen (sl g : Nat) : Nat := sl + ((g + 1) * g) / 2

-- generation of index n when seed had length sl
def generation (sl n : Nat) : Nat :=
  if n < sl then 0 else (1 + (Nat.sqrt (8 * (n - sl) + 1))) / 2

def originator (sl n : Nat) : Nat :=
  let ngen := generation sl n
  2 * ngen + (sizeAtGen sl (ngen - 1)) - n - 2

def symbolAt (seed : String) (n : Nat) : Char := Id.run do
  let mut seedList := seed.toList
  let mut n := n
  for _ in 0 ... n + 2 do
    if let some c := seedList[n]? then
      return c
    else
      n := originator (seed.length) n
  return 'X'

def findPassword (seed : String) (ps pl : Nat) : String := 
  ((ps - 1) ... (ps - 1 + pl)).iter.map (symbolAt seed ·) |>.fold String.push ""

def task01 (seedpspl : (String × Nat × Nat)) : String := Id.run do
  let (seed, ps, pl) := seedpspl
  findPassword seed ps pl

def task02 (seedpspl : (String × Nat × Nat)) : String := Id.run do
  let (seed, ps, pl) := seedpspl
  findPassword seed (ps + 100000000000000) pl

def main := mainTemplate parse task01 task02

