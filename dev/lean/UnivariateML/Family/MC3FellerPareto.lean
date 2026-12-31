module

public import UnivariateML.Family.GB4FellerPareto
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.Complex.CauchyIntegral

set_option linter.style.header false

/-! Stationary heights of the held-threshold Feller–Pareto likelihood.

## Deviations
The finite-witness criterion includes equality at the greatest escaping
height. The compactness statement applies at every strictly higher cutoff.
Finiteness of the critical values is not proved in this file. In this library
`FellerParetoChart.finite_of_stirling` gives finitely many stationary components
under two explicit digamma hypotheses. The separate build in `Vendor/stirling`
removes them in `FellerParetoComponents.finite_component_criterion`, where each
component has one height.
-/

@[expose] public section

namespace UnivariateML.MC3FellerPareto

open Set Real GB4Failure GB4FellerPareto

private theorem gamma_analytic {a : ℝ} (ha : 0 < a) : AnalyticAt ℝ Real.Gamma a := by
  have h : DifferentiableOn ℂ Complex.Gamma {z | 0 < z.re} := by
    intro z hz
    apply (Complex.differentiableAt_Gamma z _).differentiableWithinAt
    intro m he
    have hz' : 0 < z.re := hz
    rw [he, Complex.neg_re, Complex.natCast_re] at hz'
    exact (neg_nonpos.mpr (Nat.cast_nonneg m : (0 : ℝ) ≤ m)).not_gt hz'
  have hc := h.analyticAt ((isOpen_lt continuous_const Complex.continuous_re).mem_nhds
    (show (a : ℂ) ∈ {z | 0 < z.re} by simpa using ha))
  simpa only [Complex.Gamma_ofReal, Complex.ofReal_re] using hc.re_ofReal

theorem objective_analytic {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {z : Param}
    (hz : z ∈ Domain) : AnalyticAt ℝ (objective y) z := by
  let a := fun z : Param ↦ z.2.1
  let p := fun z : Param ↦ z.2.2.1
  let q := fun z : Param ↦ z.2.2.2
  have ha : AnalyticAt ℝ a z := analyticAt_fst.comp analyticAt_snd
  have hp : AnalyticAt ℝ p z := analyticAt_fst.comp (analyticAt_snd.comp analyticAt_snd)
  have hq : AnalyticAt ℝ q z := analyticAt_snd.comp (analyticAt_snd.comp analyticAt_snd)
  have hapos : 0 < a z := hz.2.1
  have hppos : 0 < p z := hz.2.2.1
  have hqpos : 0 < q z := hz.2.2.2
  have hG := Gamma_pos_of_pos (add_pos hppos hqpos)
  have hg : AnalyticAt ℝ (fun w ↦ Real.Gamma (p w + q w)) z :=
    (gamma_analytic (add_pos hppos hqpos)).comp (f := fun w ↦ p w + q w) (hp.add hq)
  have hnrm : AnalyticAt ℝ (fun w ↦ Beta.normalizer (p w, q w)) z :=
    (((gamma_analytic hppos).comp hp).mul ((gamma_analytic hqpos).comp hq)).div hg hG.ne'
  have hb : AnalyticAt ℝ (fun w ↦ Beta.logBeta (p w, q w)) z := by
    have hpos : 0 < Beta.normalizer (p z, q z) :=
      div_pos (mul_pos (Gamma_pos_of_pos hppos) (Gamma_pos_of_pos hqpos)) hG
    exact (analyticAt_log hpos).comp (f := fun w ↦ Beta.normalizer (p w, q w)) hnrm
  unfold objective
  refine AnalyticAt.div ?_ analyticAt_const (by exact_mod_cast hn.ne')
  · apply Finset.analyticAt_fun_sum
    intro i _
    let t := fun w : Param ↦ a w * (y i - w.1)
    have ht : AnalyticAt ℝ t z := ha.mul (analyticAt_const.sub analyticAt_fst)
    have hu : AnalyticAt ℝ (fun w ↦ sigmoid (t w)) z := by
      unfold sigmoid
      exact (analyticAt_const.add ht.neg.rexp').inv (add_pos one_pos (exp_pos (-t z))).ne'
    change AnalyticAt ℝ (fun w ↦ log (a w) - Beta.logBeta (p w, q w) +
      p w * log (sigmoid (t w)) + q w * log (1 - sigmoid (t w))) z
    have hlogu := (analyticAt_log (sigmoid_pos (t z))).comp (f := fun w ↦ sigmoid (t w)) hu
    have h1u : AnalyticAt ℝ (fun w ↦ 1 - sigmoid (t w)) z := analyticAt_const.sub hu
    have hlog1u := (analyticAt_log (sub_pos.mpr (sigmoid_lt_one (t z)))).comp
      (f := fun w ↦ 1 - sigmoid (t w)) h1u
    have hloga := (analyticAt_log hapos).comp (f := a) ha
    exact ((hloga.sub hb).add (hp.mul hlogu)).add (hq.mul hlog1u)

/-- For a nonconstant positive-excess sample, stationary heights on each
closed superlevel strictly above the greatest escaping height form a
compact set. At the escaping height itself the attainment test still
uses a weak comparison. -/
theorem min_stationary_heights {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (hx : ∀ i, threshold < x i) :
    let y := logExcess x threshold
    let F := physicalObjective x threshold
    let J := jacobian x threshold
    ((∀ i, x i = x ⟨0, hn⟩) → ∀ c, ∃ z ∈ Domain, c < F z) ∧
    ((∃ i j, x i ≠ x j) → ∃ B, GB4Criterion.GreatestFaceHeight y (B + J) ∧
      ((∃ z ∈ Domain, IsMaxOn F Domain z) ↔
        ∃ z ∈ Domain, fderiv ℝ F z = 0 ∧ B ≤ F z) ∧
      ∀ c > B, IsCompact (F '' {z ∈ Domain | fderiv ℝ F z = 0 ∧ c ≤ F z})) := by
  intro y F J
  obtain ⟨hc, hnc⟩ := min_criterion hn x threshold hx
  refine ⟨hc, fun hnconst ↦ ?_⟩
  obtain ⟨B, hB, hcriterion⟩ := hnc hnconst
  refine ⟨B, hB, hcriterion, fun c hbc ↦ ?_⟩
  have hne : ∃ i j, y i ≠ y j := by
    obtain ⟨i, j, hij⟩ := hnconst
    exact ⟨i, j, fun h ↦ hij (sub_left_injective (strictMonoOn_log.injOn
      (sub_pos.mpr (hx i)) (sub_pos.mpr (hx j)) h))⟩
  have hchart : F = fun z ↦ objective y z - J := funext (physical_chart hx)
  let K := {z ∈ Domain | c ≤ F z}
  have hK : IsCompact K := by
    have hEq : K = {z ∈ Domain | c + J ≤ objective y z} := by
      ext z
      simp only [K, hchart, mem_ofPred_eq, le_sub_iff_add_le]
    rw [hEq]
    exact GB4Criterion.superlevel_compact hn y hne
      (fun f hf ↦ (hB.2 f hf).trans_lt (add_lt_add_left hbc J))
  have hAnalytic (z : Param) (hz : z ∈ K) : AnalyticAt ℝ F z := by
    rw [hchart]
    exact (objective_analytic hn y hz.1).sub analyticAt_const
  let S := {z ∈ Domain | fderiv ℝ F z = 0 ∧ c ≤ F z}
  have hS : S = K ∩ (fderiv ℝ F) ⁻¹' {0} := by
    ext z
    simp only [S, K, mem_ofPred_eq, mem_inter_iff, mem_preimage, mem_singleton_iff]
    tauto
  have hd : ContinuousOn (fderiv ℝ F) K :=
    fun z hz ↦ (hAnalytic z hz).fderiv.continuousAt.continuousWithinAt
  have hs : IsCompact S := by
    rw [hS]
    exact hK.of_isClosed_subset (hd.preimage_isClosed_of_isClosed hK.isClosed isClosed_singleton)
      inter_subset_left
  exact hs.image_of_continuousOn fun z hz ↦
    (hAnalytic z ⟨hz.1, hz.2.2⟩).continuousAt.continuousWithinAt

end UnivariateML.MC3FellerPareto
end
