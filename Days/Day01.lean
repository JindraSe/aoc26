import Aoc26
import Std.Data.TreeMap

def parseInput (input: String) : List Int :=
  let lines := input.split "\n"
  let maybeIds := lines.filterMap String.Slice.toInt?
  maybeIds.toList

def task01 (input : String) : String :=
  let ids := parseInput input
  let occ: Std.TreeMap Int Int := ids.foldr (init := {}) fun id occ =>
    occ.alter id fun
    | none => some 1
    | some v => some (v + 1)
  let tt := occ.foldr (init := ((0,0),(0,0),(0,0))) fun id v tt =>
    if v > tt.1.2 then
      ((id, v), tt.1, tt.2.1)
    else if v > tt.2.1.2 then
      (tt.1, (id, v), tt.2.1)
    else if v > tt.2.2.2 then
      (tt.1, tt.2.1, (id, v))
    else tt
  s!"Top three IDs product: {tt.1.1 * tt.2.1.1 * tt.2.2.1}"
  
def main (args : List String) : IO Unit := do
  match args with
  | List.nil =>
    IO.println "Expected path to input file! Terminating."
  | List.cons path _ =>
    IO.println ("Path to input file: " ++ path)
    try
      let input ← IO.FS.readFile path
      IO.println (task01 input)
    catch e =>
      IO.println ("Exception caught: " ++ e.toString)

