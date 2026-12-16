import PaperLib.MeasureTheory.Constructions.UscMaximumSelection
import PaperLib.Probability.WeakConvergence.Varadarajan
import PaperLib.Probability.Distributions.OrderStatistic.ExponentialSpacings
import TauCeti.Topology.Semicontinuity.GammaConvergence
import TauCeti.MeasureTheory.Integral.Scheffe
import Lean

/- From dev/lean, using the same package overrides as the build.
Check all theorems in the 27 added modules, including private helpers. -/

open Lean

set_option maxHeartbeats 0 in
run_cmd do
  let env ← getEnv
  let file ← IO.FS.readFile "../roadmap/2026-12-14-pointwise-lean.sha256"
  let paths := file.trimAscii.toString.splitOn "\n"
  unless paths.length == 27 do throwError "unexpected length of source list"
  let mut n : Nat := 0
  for row in paths do
    let path := (row.splitOn "  ").getLast!
    let mod := ((path.dropEnd 5).toString.replace "/" ".").toName
    let some idx := env.getModuleIdx? mod | throwError "missing {mod}"
    for ci in env.header.moduleData[idx.toNat]!.constants do
      if ci.isAxiom then throwError "new axiom {ci.name}"
      if ci.isTheorem then
        n := n + 1
        for ax in ← collectAxioms ci.name do
          unless [`propext, `Classical.choice, `Quot.sound].contains ax do
            throwError "{ci.name} depends on {ax}"
  logInfo m!"Audited {n} theorems in {paths.length} modules"

#print axioms MeasureTheory.exists_measurable_mem_erealArgmaxCorrespondence_of_upperSemicontinuousOn
#print axioms ProbabilityTheory.ae_tendsto_empiricalMeasure_of_finiteDimensional_of_aemeasurable
#print axioms ProbabilityTheory.map_orderStatistic_pi_expMeasure_eq_map_expSpacingVector
#print axioms TauCeti.TendstoGamma.isMinOn_of_tendsto
#print axioms MeasureTheory.tendsto_integral_norm_sub_of_tendsto_integral
