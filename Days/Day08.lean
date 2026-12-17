import Aoc26.Basic

def parse (input : String) : (String × Nat × Nat) :=
  if let [seedl, psl, pll] := input.lines.take 3 |>.toList then
    let seed := seedl.dropPrefix "Seed: " |>.toString
    let ps := psl.dropPrefix "Password start: " |>.toNat!
    let pl := pll.dropPrefix "Password length: " |>.toNat!
    (seed, ps, pl)
  else panic! "Cannot parse input file!"

def step (seq : String) (n : Nat) : String :=
  seq ++ (seq.drop (n - 1) |>.take  n |>.revChars |>.toList |> String.ofList)

def task01 (seedpspl : (String × Nat × Nat)) : String := Id.run do
  let (seed, ps, pl) := seedpspl
  let mut seq := seed
  for i in 1 ... (ps + pl) do -- safe upper bound on number of iterations
    if seq.length > ps + pl then
      return seq.drop (ps - 1) |>.take pl |>.toString
    seq := step seq i
  panic! "unreachable"

def task02 (_ : (String × Nat × Nat)) : Unit := ()

def main := mainTemplate parse task01 task02

