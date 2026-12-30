/-
# Axiom audit for the seven families in #167

After building the modules below, run this file with Lean using the project
environment and LEAN_NUM_THREADS=1. The check includes transitive dependencies
of every theorem and definition in the listed modules.
-/
import Asymptotics.Basic.FiniteMass
import Asymptotics.Basic.FiniteRecovery
import Asymptotics.Basic.FiniteSmooth
import Asymptotics.Basic.StrongFit
import Asymptotics.Basic.UnimodalLimit
import Asymptotics.Basic.UnimodalRatio
import Asymptotics.Basic.UnimodalWald
import Asymptotics.ExpFamily.CountableSelection
import Asymptotics.ExpFamily.FullSupport
import Asymptotics.Families.CountSelection
import Asymptotics.Families.CountTilt
import Asymptotics.Families.CountTiltChart
import Asymptotics.Families.CountTiltCompose
import Asymptotics.Families.CountTiltMoments
import Asymptotics.Families.CountTiltNatural
import Asymptotics.Families.CountTiltPoisson
import Asymptotics.Families.CountTiltRegular
import Asymptotics.Families.GandhBounds
import Asymptotics.Families.GandhConsistency
import Asymptotics.Families.GandhCritical
import Asymptotics.Families.GandhDrift
import Asymptotics.Families.GandhDriftGain
import Asymptotics.Families.GandhHalf
import Asymptotics.Families.GandhSections
import Asymptotics.Families.GandhSkewTies
import Asymptotics.Families.GandhSymmetric
import Asymptotics.Families.GandhSymmetricFit
import Asymptotics.Families.GandhTailConsistency
import Asymptotics.Families.GandhTailContrast
import Asymptotics.Families.GandhTailCoordinates
import Asymptotics.Families.GandhTailDensity
import Asymptotics.Families.GandhTailEnvelope
import Asymptotics.Families.GandhTailFit
import Asymptotics.Families.GandhTailGradient
import Asymptotics.Families.GandhTailGrowth
import Asymptotics.Families.GandhTailIdentify
import Asymptotics.Families.GandhTailInformation
import Asymptotics.Families.GandhTailInverse
import Asymptotics.Families.GandhTailLimit
import Asymptotics.Families.GandhTailModel
import Asymptotics.Families.GandhTailProper
import Asymptotics.Families.GandhTailRank
import Asymptotics.Families.GandhTailSelection
import Asymptotics.Families.GandhTailSize
import Asymptotics.Families.GandhTailSmooth
import Asymptotics.Families.GandhTailWald
import Asymptotics.Families.GandhTies
import Asymptotics.Families.GandhZeroConsistency
import Asymptotics.Families.GandhZeroCoordinates
import Asymptotics.Families.GandhZeroDisplacement
import Asymptotics.Families.GandhZeroExpansion
import Asymptotics.Families.GandhZeroLaw
import Asymptotics.Families.GandhZeroLimit
import Asymptotics.Families.GandhZeroModel
import Asymptotics.Families.GandhZeroMoments
import Asymptotics.Families.GandhZeroOracle
import Asymptotics.Families.GandhZeroScore
import Asymptotics.Families.GandhZeroTaylor
import Asymptotics.Families.GandhZeroWald
import Asymptotics.Families.GKBounds
import Asymptotics.Families.GKConsistency
import Asymptotics.Families.GKSkewComparison
import Asymptotics.Families.GKSkewConsistency
import Asymptotics.Families.GKSkewControl
import Asymptotics.Families.GKSkewDerivative
import Asymptotics.Families.GKSkewDifferential
import Asymptotics.Families.GKSkewEnvelope
import Asymptotics.Families.GKSkewEscape
import Asymptotics.Families.GKSkewFit
import Asymptotics.Families.GKSkewGradient
import Asymptotics.Families.GKSkewIdentify
import Asymptotics.Families.GKSkewLevels
import Asymptotics.Families.GKSkewLimit
import Asymptotics.Families.GKSkewLogistic
import Asymptotics.Families.GKSkewMedian
import Asymptotics.Families.GKSkewPointwise
import Asymptotics.Families.GKSkewRank
import Asymptotics.Families.GKSkewRatio
import Asymptotics.Families.GKSkewRegular
import Asymptotics.Families.GKSkewTransfer
import Asymptotics.Families.GKSkewWald
import Asymptotics.Families.GKTailConsistency
import Asymptotics.Families.GKTailDifferential
import Asymptotics.Families.GKTailEnvelope
import Asymptotics.Families.GKTailExtension
import Asymptotics.Families.GKTailFit
import Asymptotics.Families.GKTailGradient
import Asymptotics.Families.GKTailGrowth
import Asymptotics.Families.GKTailIdentify
import Asymptotics.Families.GKTailModel
import Asymptotics.Families.GKTailPointwise
import Asymptotics.Families.GKTailProper
import Asymptotics.Families.GKTailRank
import Asymptotics.Families.GKTailRegular
import Asymptotics.Families.GKTailSelection
import Asymptotics.Families.GKTailSkew
import Asymptotics.Families.GKTailSkewLimits
import Asymptotics.Families.GKTailWald
import Asymptotics.Families.GQuantile
import Asymptotics.Families.GQuantileAttainment
import Asymptotics.Families.GQuantileBounds
import Asymptotics.Families.GQuantileCoordinates
import Asymptotics.Families.GQuantileDerivatives
import Asymptotics.Families.GQuantileHeld
import Asymptotics.Families.GQuantileMLE
import Asymptotics.Families.GQuantileNormal
import Asymptotics.Families.GQuantilePointwise
import Asymptotics.Families.GQuantileTransport
import Asymptotics.Families.GQuantileWald
import Asymptotics.Families.GQuantileWeighted
import Asymptotics.Families.LocScaleHeldLimit
import Asymptotics.Families.LocScaleHeldSelection
import Asymptotics.Families.LocScaleHeldWald
import Asymptotics.Families.PearsonIV
import Asymptotics.Families.PearsonIVAttainment
import Asymptotics.Families.PearsonIVCauchy
import Asymptotics.Families.PearsonIVCollapse
import Asymptotics.Families.PearsonIVCollapseCauchy
import Asymptotics.Families.PearsonIVCollapseFit
import Asymptotics.Families.PearsonIVCollapsePairs
import Asymptotics.Families.PearsonIVCollapseSigns
import Asymptotics.Families.PearsonIVCompact
import Asymptotics.Families.PearsonIVCoordinates
import Asymptotics.Families.PearsonIVDerivatives
import Asymptotics.Families.PearsonIVEnvelope
import Asymptotics.Families.PearsonIVFixedScale
import Asymptotics.Families.PearsonIVFixedScalePower
import Asymptotics.Families.PearsonIVGaussian
import Asymptotics.Families.PearsonIVGaussianBound
import Asymptotics.Families.PearsonIVGaussianLimit
import Asymptotics.Families.PearsonIVGaussianPaths
import Asymptotics.Families.PearsonIVInverseCompact
import Asymptotics.Families.PearsonIVInverseCorner
import Asymptotics.Families.PearsonIVInverseEscape
import Asymptotics.Families.PearsonIVInverseFit
import Asymptotics.Families.PearsonIVInverseKernel
import Asymptotics.Families.PearsonIVInverseLimit
import Asymptotics.Families.PearsonIVInversePartition
import Asymptotics.Families.PearsonIVLimit
import Asymptotics.Families.PearsonIVLocal
import Asymptotics.Families.PearsonIVLocationScale
import Asymptotics.Families.PearsonIVModel
import Asymptotics.Families.PearsonIVPartition
import Asymptotics.Families.PearsonIVPointwise
import Asymptotics.Families.PearsonIVPowerFace
import Asymptotics.Families.PearsonIVPowerScale
import Asymptotics.Families.PearsonIVRank
import Asymptotics.Families.PearsonIVRecovery
import Asymptotics.Families.PearsonIVScore
import Asymptotics.Families.PearsonIVSmall
import Asymptotics.Families.PearsonIVWald
import Asymptotics.Families.Poilog
import Asymptotics.Families.PoilogBoundary
import Asymptotics.Families.PoilogCurvature
import Asymptotics.Families.PoilogFaceScore
import Asymptotics.Families.PoilogFixedFace
import Asymptotics.Families.PoilogJointFace
import Asymptotics.Families.PoilogJointLimit
import Asymptotics.Families.PoilogMixedCurvature
import Asymptotics.Families.PoilogRegular
import Asymptotics.Families.PoilogTilt
import Asymptotics.Families.Powbend
import Asymptotics.Families.PowbendBoundary
import Asymptotics.Families.PowbendConsistency
import Asymptotics.Families.PowbendContact
import Asymptotics.Families.PowbendCritical
import Asymptotics.Families.PowbendCutoff
import Asymptotics.Families.PowbendDrift
import Asymptotics.Families.PowbendEndpoint
import Asymptotics.Families.PowbendExpansion
import Asymptotics.Families.PowbendFaceTest
import Asymptotics.Families.PowbendGap
import Asymptotics.Families.PowbendHeavy
import Asymptotics.Families.PowbendInformation
import Asymptotics.Families.PowbendJoint
import Asymptotics.Families.PowbendJointRates
import Asymptotics.Families.PowbendJointScale
import Asymptotics.Families.PowbendLogMoment
import Asymptotics.Families.PowbendModel
import Asymptotics.Families.PowbendProfile
import Asymptotics.Families.PowbendProfileTest
import Asymptotics.Families.PowbendRates
import Asymptotics.Families.PowbendSelection
import Asymptotics.Families.PowbendSeparation
import Asymptotics.Families.PowbendSingular
import Asymptotics.Families.PowbendThreshold
import Asymptotics.Families.PowbendTilt
import Asymptotics.Families.Sichel
import Asymptotics.Families.SichelAttainment
import Asymptotics.Families.SichelPIG
import Asymptotics.Families.SichelRegular
import Asymptotics.Families.ZipfMandelbrot
import Asymptotics.Families.ZipfMandelbrotExponent
import Asymptotics.Families.ZipfMandelbrotFlat
import Asymptotics.Families.ZipfMandelbrotInformation
import Asymptotics.Families.ZipfMandelbrotLimit
import Asymptotics.Families.ZipfMandelbrotMass
import Asymptotics.Families.ZipfMandelbrotProfile
import Asymptotics.Families.ZipfMandelbrotRecovery
import UnivariateML.Family.Gandh
import UnivariateML.Family.GandhSkew
import UnivariateML.Family.GandhSkewBounds
import UnivariateML.Family.GandhTail
import UnivariateML.Family.GandhTailBounds
import UnivariateML.Family.GandhTailGraph
import UnivariateML.Family.GandhZero
import UnivariateML.Family.GK
import UnivariateML.Family.GKFit
import UnivariateML.Family.GKScale
import UnivariateML.Family.GKTail
import UnivariateML.Family.GKTailBounds
import UnivariateML.Family.GKTailGraph
import UnivariateML.Family.GQuantileNormal
import UnivariateML.Family.PearsonIV
import UnivariateML.Family.PearsonIVScale
import UnivariateML.Family.PearsonIVShape
import UnivariateML.Family.PearsonIVShapeFit
import UnivariateML.Family.Poilog
import UnivariateML.Family.PoilogFixed
import UnivariateML.Family.PoilogHeat
import UnivariateML.Family.PoilogHeatEquation
import UnivariateML.Family.PoilogPosterior
import UnivariateML.Family.PoilogZero
import UnivariateML.Family.Powbend
import UnivariateML.Family.Sichel
import UnivariateML.Family.SichelAxes
import UnivariateML.Family.SichelCells
import UnivariateML.Family.SichelDirections
import UnivariateML.Family.SichelEndpoint
import UnivariateML.Family.SichelEscape
import UnivariateML.Family.SichelExistence
import UnivariateML.Family.SichelFiniteLimit
import UnivariateML.Family.SichelIndex
import UnivariateML.Family.SichelLimit
import UnivariateML.Family.SichelRecovery
import UnivariateML.Family.ZipfMandelbrot
import UnivariateML.Family.ZipfMandelbrotCompact
import UnivariateML.Family.ZipfMandelbrotExponent
import UnivariateML.Family.ZipfMandelbrotJoint
import UnivariateML.Family.ZipfMandelbrotPair
import UnivariateML.Family.ZipfMandelbrotShape
import UnivariateML.Family.ZipfMandelbrotShift
import UnivariateML.Generic.GQuantile
import UnivariateML.Generic.MixedPoisson
import UnivariateML.Generic.MixedPoissonEntropy
import Lean

open Lean

set_option maxHeartbeats 0 in
-- Traverse every declaration and its dependencies in all the imported proof modules.
run_cmd do
  let env ← getEnv
  let ok := [`propext, `Classical.choice, `Quot.sound]
  let targets := env.header.imports.map (·.module) |>.filter fun m ↦
    (`Asymptotics).isPrefixOf m || (`UnivariateML).isPrefixOf m
  let mut nThm : Nat := 0
  let mut nDef : Nat := 0
  let mut nMod : Nat := 0
  for mod in env.header.moduleNames, idx in [0:env.header.moduleNames.size] do
    unless targets.contains mod do continue
    nMod := nMod + 1
    for ci in env.header.moduleData[idx]!.constants do
      if ci.isAxiom then throwError "axiom {ci.name}"
      if ci.isTheorem || ci.isDefinition then
        if ci.isTheorem then nThm := nThm + 1 else nDef := nDef + 1
        for ax in ← collectAxioms ci.name do
          unless ok.contains ax do throwError "{ci.name} depends on {ax}"
  unless nMod > 0 && nMod == targets.size do
    throwError "checked {nMod} of {targets.size} modules"
  logInfo m!"{nMod} modules, {nThm} theorems, {nDef} definitions, no extra axioms"
