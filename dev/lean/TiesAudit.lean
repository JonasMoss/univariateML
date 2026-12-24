/- Axiom audit of the shared tie-exclusion modules (#65, #66, #67, #75).
Run from dev/lean after building the imports:
LEAN_NUM_THREADS=1 nice -n 10 lake --packages=/workspace/lean-cloud/packages.json env lean TiesAudit.lean
Stops if a declaration in these modules depends on an axiom other than
propext, Classical.choice and Quot.sound (sorry shows up as sorryAx).
`RealSchanuel` is a hypothesis of the theorems that use it, not an axiom. -/
import UnivariateML.Generic.Schanuel
import UnivariateML.Generic.AlgebraicSamples
import UnivariateML.Family.TranscendenceNegBinomial
import UnivariateML.Family.AlgebraicBBinomHeights
import UnivariateML.Family.BBinomStrict
import Lean
open Lean

run_cmd do
  let env ← getEnv
  let ok := [`propext, `Classical.choice, `Quot.sound]
  let targets := [`UnivariateML.Generic.Schanuel, `UnivariateML.Generic.AlgebraicSamples,
    `UnivariateML.Family.TranscendenceNegBinomial, `UnivariateML.Family.AlgebraicBBinomHeights,
    `UnivariateML.Family.BBinomStrict]
  let mut seen : Nat := 0
  for mod in env.header.moduleNames, idx in [0:env.header.moduleNames.size] do
    unless targets.contains mod do continue
    seen := seen + 1
    let mut thms : Nat := 0
    for ci in env.header.moduleData[idx]!.constants do
      if ci.isAxiom then throwError "{mod} declares axiom {ci.name}"
      if ci.isTheorem then thms := thms + 1
      for ax in ← collectAxioms ci.name do
        unless ok.contains ax do throwError "{ci.name} depends on {ax}"
    logInfo m!"{mod}: {thms} theorems, no unexpected axioms"
  unless seen == targets.length do throwError "found {seen} of {targets.length} modules"

open UnivariateML
#print axioms RealSchanuel
#print axioms UnivariateML.RealSchanuel.trdeg_adjoin_le
#print axioms UnivariateML.RealSchanuel.trdeg_le_of_isAlgebraic
#print axioms UnivariateML.RealSchanuel.le_trdeg
#print axioms UnivariateML.RealSchanuel.card_le
#print axioms UnivariateML.RealSchanuel.finrank_span_le
#print axioms UnivariateML.RealSchanuel.transcendental_exp
#print axioms UnivariateML.RealSchanuel.transcendental_log
#print axioms UnivariateML.RealSchanuel.not_linearIndependent_pair
#print axioms UnivariateML.RealSchanuel.exists_rat_mul_of_isAlgebraic_pair
#print axioms UnivariateML.RealSchanuel.independent_of_le_trdeg
#print axioms UnivariateML.RealSchanuel.algebraicIndependent_logs
#print axioms UnivariateML.RealSchanuel.mem_span_logs
#print axioms UnivariateML.AlgebraicSamples.exists_grid
#print axioms UnivariateML.AlgebraicSamples.algebraic_aeval
#print axioms UnivariateML.AlgebraicSamples.algebraic_of_root
#print axioms UnivariateML.AlgebraicSamples.RationalOn.poly
#print axioms UnivariateML.AlgebraicSamples.RationalOn.const
#print axioms UnivariateML.AlgebraicSamples.RationalOn.id
#print axioms UnivariateML.AlgebraicSamples.RationalOn.add
#print axioms UnivariateML.AlgebraicSamples.RationalOn.mul
#print axioms UnivariateML.AlgebraicSamples.RationalOn.div
#print axioms UnivariateML.AlgebraicSamples.RationalOn.pow
#print axioms UnivariateML.AlgebraicSamples.RationalOn.sum
#print axioms UnivariateML.AlgebraicSamples.RationalOn.prod
#print axioms UnivariateML.AlgebraicSamples.RationalOn.algebraic
#print axioms UnivariateML.AlgebraicSamples.RationalOn.clear_denominators
#print axioms UnivariateML.AlgebraicSamples.RationalOn.algebraic_of_eq
#print axioms UnivariateML.NegBinomial.exp_profile_eq
#print axioms UnivariateML.NegBinomial.log_eq_reciprocalSum_div
#print axioms UnivariateML.NegBinomial.transcendental_shape
#print axioms UnivariateML.NegBinomial.transcendental_exp_profile
#print axioms UnivariateML.NegBinomial.transcendental_exp_joint_max
#print axioms UnivariateML.NegBinomial.transcendental_exp_sSup
#print axioms UnivariateML.AlgebraicBBinomHeights.binomial_height_isAlgebraic
#print axioms UnivariateML.AlgebraicBBinomHeights.held_size_height_isAlgebraic
#print axioms UnivariateML.AlgebraicBBinomHeights.held_size_ne_poisson
