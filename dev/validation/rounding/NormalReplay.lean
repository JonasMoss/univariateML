import UnivariateML.Family.NormalFit

open UnivariateML.Normal.WordFit

/-- One sample of decimal unsigned words per line. A blank line is empty data. -/
def main : IO Unit := do
  let input ← IO.getStdin
  repeat
    let line ← input.getLine
    if line.isEmpty then break
    let parts := (line.trimAscii.toString.splitOn " ").filter (· != "")
    let some data := parts.mapM String.toNat? | throw (IO.userError "Expected decimal words")
    let words := data.toArray
    match fit (n := words.size) (fun i ↦ words[i]) with
    | .invalid => IO.println "invalid"
    | .unbounded => IO.println "unbounded"
    | .overflow => IO.println "overflow"
    | .certified m s ok => IO.println s!"{m} {s} {if ok then 1 else 0}"
