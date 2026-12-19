module

public import Asymptotics.Families.GenBetaRidgeLikelihood
public import Asymptotics.Families.GenBetaRidgeRecover
public import Asymptotics.Families.GenBetaGammaExclude
import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # Simultaneous rate exclusion along the generalized beta ridge

The unit exponential is a gamma truth. Affinity approaching one forces
pointwise agreement along a subsequence, hence convergence of the
product rate. The uniform empirical comparison therefore excludes
rates outside each neighborhood of one by an order-n margin.

## Deviations

Trials range over all positive powers, rates and upper shapes. The
conclusion concerns the identifiable product rate alone.
-/

public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

open Face
open GenBetaPowerLocal (positiveDomain V)
open GenBetaMoving (logKernel)
open GenBetaSuperunitShape (physicalLog physicalLog_eq)
open GenBetaGamma (ratio log_subseq excludes_of_ratio)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem log_truth {x : ℝ} (hx : 0 < x) : log (gammaPDFReal 1 1 x) = -x := by
  simp [GenBetaGamma.gamma_log one_pos one_pos hx, Real.Gamma_one]

theorem rate_affinity {ε : ℝ} (he : 0 < ε) :
    ∃ η > (0 : ℝ), ∀ v ∈ positiveDomain, ε ≤ |v 0 * v 1 - 1| →
      (∫ x, ratio 1 1 v x ∂expMeasure 1) ≤ 1 - η := by
  by_contra! hn
  choose w hw hout ha using fun n : ℕ ↦ hn (1 / ((n : ℝ) + 1)) (by positivity)
  obtain ⟨f, hf⟩ := log_subseq one_pos one_pos hw ha
  have ht : Tendsto (fun n ↦ w (f n) 0 * w (f n) 1) atTop (𝓝 1) := by
    apply recover_ae (v := w ∘ f) (fun n ↦ hw (f n))
    filter_upwards [hf] with x hx hpos
    rw [← log_truth hpos]
    simp only [physicalLog_eq _ hpos]
    exact hx hpos
  obtain ⟨n, hn⟩ := (ht.eventually (Metric.ball_mem_nhds 1 he)).exists
  exact not_lt_of_ge (hout (f n)) (by simpa [Metric.mem_ball, Real.dist_eq] using hn)

omit [IsProbabilityMeasure P] in
private theorem gain_eq (s : IIDSample P (expMeasure 1)) (n : ℕ) (ω : Ω)
    (hx : ∀ j : ℕ, 0 < s.obs j ω) {a l q : ℝ} (ha : 0 < a) (hl : 0 < l) (hq : 0 < q) :
    gain (fun j : Fin n ↦ s.obs j ω) a l q =
      sampleLogLikelihood s (fun y v ↦ logKernel v y) n ω (WithLp.toLp 2 ![a, l / a, q]) -
        ∑ j ∈ Finset.range n, log (gammaPDFReal 1 1 (s.obs j ω)) := by
  unfold gain sampleLogLikelihood
  rw [← Finset.sum_sub_distrib, ← Fin.sum_univ_eq_sum_range]
  apply Finset.sum_congr rfl
  intro j _
  rw [log_truth (hx _), sub_neg_eq_add, point_physical ha hl hq (hx _), physicalLog_eq _ (hx _)]
  rfl

theorem rate_gap (s : IIDSample P (expMeasure 1)) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ a l q : ℝ, 0 < a → 0 < l → 0 < q →
      ε ≤ |l - 1| → gain (fun j : Fin i.1 ↦ s.obs j i.2) a l q ≤ -(i.1 * δ) := by
  obtain ⟨η, hη, hg⟩ := rate_affinity he
  let D := {v : V | v ∈ positiveDomain ∧ ε ≤ |v 0 * v 1 - 1|}
  obtain ⟨δ, hd, hb⟩ := excludes_of_ratio one_pos one_pos s (D := D) (fun _ hv ↦ hv.1) hη
    (fun v hv ↦ hg v hv.1 hv.2)
  have hp : ∀ᵐ ω ∂P, ∀ j : ℕ, 0 < s.obs j ω := ae_all_iff.mpr fun j ↦
    ((s.law j).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
      (TauCeti.Probability.ae_pos_gammaMeasure 1 1)
  have hp' : ∀ᶠ i in highProbability P, ∀ j : ℕ, 0 < s.obs j i.2 :=
    highProbability_iff.mpr (tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp hp).symm)
  refine ⟨δ, hd, ?_⟩
  filter_upwards [hb, hp'] with i hi hx a l q ha hl hq hbad
  let v : V := WithLp.toLp 2 ![a, l / a, q]
  have hv : v ∈ D := by
    refine ⟨⟨ha, div_pos hl ha, hq⟩, ?_⟩
    change ε ≤ |a * (l / a) - 1|
    rwa [mul_div_cancel₀ _ ha.ne']
  rw [gain_eq s i.1 i.2 hx ha hl hq]
  rw [sub_le_iff_le_add, add_comm, ← sub_eq_add_neg]
  exact hi v hv

theorem rate_consistent (s : IIDSample P (expMeasure 1)) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ a l q : ℝ, 0 < a → 0 < l → 0 < q →
      0 ≤ gain (fun j : Fin i.1 ↦ s.obs j i.2) a l q → |l - 1| < ε := by
  obtain ⟨δ, hd, hg⟩ := rate_gap s he
  filter_upwards [hg, highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
    with i hi hn a l q ha hl hq hwin
  by_contra! h
  exact not_le_of_gt (neg_neg_of_pos (mul_pos (Nat.cast_pos.mpr hn) hd))
    (hwin.trans (hi a l q ha hl hq h))

end Asymptotics.GenBetaRidge
end
