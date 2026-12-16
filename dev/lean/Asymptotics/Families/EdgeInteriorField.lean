module

public import Asymptotics.Families.EdgeInteriorWindow

set_option linter.style.header false

/-! # Convergence on a disjoint union of free-shape trials

Joining the two paths preserves their dependence. The continuous
report reads the capped first depth and evaluates the objective at
the chosen trial, along with the exact branch and the fitted coordinates.

## Deviations

The assertion is on one fixed window. The shape constraint is enforced
separately when embedding this window in the finite-sample problem.
-/

public section

open MeasureTheory ProbabilityTheory Set Filter Topology

namespace Asymptotics.ThinEdge
open HalfPoissonFiniteLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c B δ : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}

theorem freeGlue_cont {T U : Type*} [MetricSpace T] [MetricSpace U]
    [CompactSpace T] [CompactSpace U] : Continuous (freeGlue (T := T) (U := U)) := by
  refine continuous_fst.prodMk ?_
  apply ContinuousMap.continuous_of_continuous_uncurry
  apply Homeomorph.prodSumDistrib.symm.comp_continuous_iff'.mp
  apply continuous_sum_dom.mpr
  exact ⟨continuous_eval.comp (continuous_fst.snd.fst.prodMk continuous_snd),
    continuous_eval.comp (continuous_fst.snd.snd.prodMk continuous_snd)⟩

theorem freeReport_cont : Continuous (freeReport (B := B) (δ := δ)) := by
  unfold freeReport
  refine Continuous.prodMk ?_ (continuous_fst.fst.prodMk
    (continuous_eval.comp (continuous_fst.snd.prodMk continuous_snd)))
  apply Homeomorph.prodSumDistrib.symm.comp_continuous_iff'.mp
  apply continuous_sum_dom.mpr
  constructor
  · change Continuous (fun x : (ℝ × C(SoftBox B δ ⊕ RegBox B, ℝ)) × SoftBox B δ ↦
      (x.2.1.val, x.2.2.1.val, x.2.2.2.val, (0 : ℝ)))
    fun_prop
  · change Continuous (fun x : (ℝ × C(SoftBox B δ ⊕ RegBox B, ℝ)) × RegBox B ↦
      (x.1.1, (0 : ℝ), x.2.val, (1 : ℝ)))
    fun_prop

theorem Family.free_arrival_limit (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hφm : Measurable (φ v))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hB : 0 < B) (hd : 0 < δ) :
    TendstoInDistribution (freeActual h s hN hφ hB hd) atTop
      (fun p ↦ freeArrival h J hB hd (clock p.1) p.2) (fun _ ↦ P)
      (spacingLaw.prod (multivariateGaussian 0 J)) := by
  let q := freeBox h.peak hB hd
  have hw := h.free_both s hN hφ hφm hb hs q.pos (softReg B δ) (hardReg B)
    q.D.continuous q.A.continuous q.widths q.cap
  unfold FreeLimit at hw
  exact hw.continuous_comp freeGlue_cont

end Asymptotics.ThinEdge
