/- Transitive axiom audit of every Asymptotics module. Run from dev/lean:
LEAN_NUM_THREADS=1 nice -n 10 lake --packages=/workspace/lean-cloud/packages.json env lean AsymptoticsAudit.lean
Reports every theorem or definition that depends on an axiom other than
propext, Classical.choice and Quot.sound (sorry shows up as sorryAx). -/
import Asymptotics
import Lean
open Lean

set_option maxHeartbeats 0 in
run_cmd do
  let env ← getEnv
  let ok := [`propext, `Classical.choice, `Quot.sound]
  let mut nThm : Nat := 0
  let mut nMod : Nat := 0
  let mut bad : Array String := #[]
  for mod in env.header.moduleNames, idx in [0:env.header.moduleNames.size] do
    unless (`Asymptotics).isPrefixOf mod do continue
    nMod := nMod + 1
    for ci in env.header.moduleData[idx]!.constants do
      if ci.isAxiom then bad := bad.push s!"axiom {ci.name}"
      if ci.isTheorem || ci.isDefinition then
        if ci.isTheorem then nThm := nThm + 1
        for ax in ← collectAxioms ci.name do
          unless ok.contains ax do bad := bad.push s!"{ci.name} -> {ax}"
  logInfo m!"modules {nMod}, theorems {nThm}, bad {bad.size}"
  for b in bad.toList.take 50 do logInfo b
