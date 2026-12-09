def mainTemplate {α β γ : Type} [ToString β] [ToString γ]
    (parse : String -> α) (task01 : α -> β) (task02 : α -> γ)
    (args : List String) : IO Unit := do
  match args with
  | [] =>
    IO.println "Expected path to input file! Terminating."
  | path :: _ =>
    try
      let input ← IO.FS.readFile path
      let ids := parse input
      IO.println s!"Task 01: {task01 ids}"
      IO.println s!"Task 02: {task02 ids}"
    catch e =>
      IO.println ("Exception caught: " ++ e.toString)

