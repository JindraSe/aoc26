import Aoc26
import Std.Data.TreeMap

def parseInput (input: String) : List Int :=
  input.split "\n" |>.filterMap String.Slice.toInt? |>.toList

def getOccuranceList (ids: List Int) : List (Int × Int) :=
  let occ: Std.TreeMap Int Int := ids.foldr (init := {}) fun id occ =>
    occ.insert id (1 + occ.getD id 0)
  occ.toList.mergeSort (fun l r => l.2 <= r.2)

def task01 (ids : List Int) : Int :=
  getOccuranceList ids |>.reverse.take 3 |>.unzip.1.prod

def task02 (ids : List Int) : Int :=
  getOccuranceList ids |>.take 3 |>.unzip.1.prod
  
def main (args : List String) : IO Unit := do
  match args with
  | List.nil =>
    IO.println "Expected path to input file! Terminating."
  | List.cons path _ =>
    try
      let input ← IO.FS.readFile path
      let ids := parseInput input
      IO.println s!"Task 01: {task01 ids}"
      IO.println s!"Task 02: {task02 ids}"
    catch e =>
      IO.println ("Exception caught: " ++ e.toString)

