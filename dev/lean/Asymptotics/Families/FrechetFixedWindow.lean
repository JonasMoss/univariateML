module

public import Asymptotics.Families.FrechetBoundConcavity
public import Asymptotics.Families.FrechetLimit
public import Asymptotics.Face.BoundComparison
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Face.Exponential
public import Asymptotics.Local.WindowRule

set_option linter.style.header false

/-!
# A shrinking Fréchet likelihood window at every positive shape

On an isometric slice the smooth extension has a measurable window
maximizer. Every such fit has the inverse-information limit. Clearance
then identifies the entire window with the extended likelihood.

## Deviations

The window depends on the fixed truth. The extension need only agree
locally with the observed likelihood. No global inequality for shapes
below one is assumed.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Frechet

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "U" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- On the window all sample gaps are positive and the extensions agree. -/
theorem fixed_agreement {p : V} (hp : p ∈ vectorAmbient) (s : IIDSample P (law (physicalV p))) :
    ∀ᶠ nw in Face.highProbability P, ∀ q ∈ Metric.closedBall p (window nw.1),
      q ∈ vectorAmbient ∧ (∀ i ∈ Finset.range nw.1, q 1 < s.obs i nw.2) ∧
      (∑ i ∈ Finset.range nw.1, VLogE (s.obs i nw.2) q) =
        (sampleLogLikelihood s (VUpper p) nw.1 nw.2 q : EReal) := by
  have hpD := physicalV_positive.mpr hp
  obtain ⟨r, hr, hsub⟩ := Metric.mem_nhds_iff.mp (vectorAmbient_open.mem_nhds hp)
  have hT : ∀ᶠ nw in Face.highProbability P, ∀ i, p 1 < s.obs i nw.2 := by
    rw [Face.highProbability_iff]
    exact tendsto_const_nhds.congr (fun _ ↦ (ae_iff.mp (all_above_truth_ae p s)).symm)
  have hL : ∀ᶠ nw in Face.highProbability P, ¬ ∃ i : Fin nw.1,
      s.obs i nw.2 < p 1 + clearance (physicalV p) nw.1 := by
    rw [Face.highProbability_iff]
    simpa only [not_not, physicalV] using clearance_failure_tendsto_pos hpD s
  have hW : ∀ᶠ n in atTop, window n < r ∧ window n ≤ clearance (physicalV p) n / 2 := by
    filter_upwards [window_tendsto_zero.eventually (eventually_lt_nhds hr),
      (window_div_clearance_pos hpD).eventually (eventually_lt_nhds (by norm_num : (0 : ℝ) < 1/2)),
      eventually_gt_atTop (0 : ℕ)] with n hn1 hn2 hn
    have hpos : 0 < clearance (physicalV p) n := by
      unfold clearance
      exact mul_pos hp.2 (Real.rpow_pos_of_pos (mul_pos two_pos
        (Real.log_pos (by exact_mod_cast Nat.lt_add_of_pos_left hn))) _)
    exact ⟨hn1, by linarith [(div_lt_iff₀ hpos).mp hn2]⟩
  filter_upwards [hT, hL, Face.highProbability_atTop P hW] with nw hobs hclear hw
  obtain ⟨n, w⟩ := nw
  intro q hq
  have hclose (i : ℕ) (hi : i ∈ Finset.range n) : q 1 - p 1 ≤ (s.obs i w - p 1) / 2 := by
    have hi' : p 1 + clearance (physicalV p) n ≤ s.obs i w :=
      le_of_not_gt fun h ↦ hclear ⟨⟨i, Finset.mem_range.mp hi⟩, h⟩
    have hcoord : q 1 - p 1 ≤ window n := (le_abs_self _).trans
      ((PiLp.norm_apply_le (q - p) 1).trans (Metric.mem_closedBall.mp hq))
    have hw' : window n ≤ clearance (physicalV p) n / 2 := hw.2
    linarith
  refine ⟨hsub (Metric.closedBall_subset_ball hw.1 hq), ?_, ?_⟩
  · intro i hi
    have ho : p 1 < s.obs i w := hobs i
    change q 1 < s.obs i w
    linarith [hclose i hi]
  · unfold sampleLogLikelihood
    rw [coe_sum_ereal]
    exact Finset.sum_congr rfl fun i hi ↦ extension_eq_when_close hp (hobs i) (hclose i hi)

/-- Window membership and optimality are only needed with probability tending to one. -/
def WindowFit {p : V} (s : IIDSample P (law (physicalV p))) (A : U →L[ℝ] V)
    (t : U) (m : EstimatorSequence Ω U) : Prop :=
  ∀ᶠ nw in Face.highProbability P,
    m.estimate nw.1 nw.2 ∈ Metric.closedBall t (window nw.1) ∧
    IsMaxOn (fun x ↦ sampleLogLikelihood s (VUpper p) nw.1 nw.2 (Held.chart A p t x))
      (Metric.closedBall t (window nw.1)) (m.estimate nw.1 nw.2)

omit [IsProbabilityMeasure P] in
theorem window_fit_exists {p : V} (hp : p ∈ vectorAmbient)
    (s : IIDSample P (law (physicalV p))) (A : U →L[ℝ] V) (ha : Isometry A) (t : U) :
    ∃ m, WindowFit (p := p) s A t m := by
  let f := Held.chart A p t
  have hf := Held.chart_isometry A ha p t
  have hft : f t = p := by simp [f, Held.chart]
  obtain ⟨r, hr, hsub⟩ := Metric.mem_nhds_iff.mp (vectorAmbient_open.mem_nhds hp)
  let R := fun n ↦ min (r / 2) (window n)
  have hR (n) : 0 ≤ R n := le_min (half_pos hr).le
    (Real.rpow_pos_of_pos (by positivity : 0 < (n : ℝ) + 1) _).le
  let G := fun x z ↦ VUpper p x (f z)
  have hc (n) : ∀ᵐ x ∂law (physicalV p), ContinuousOn (G x) (Metric.closedBall t (R n)) := by
    filter_upwards [ae_above_threshold (physicalV p)] with x hx
    apply (continuousOn_VUpper hp hx).comp hf.continuous.continuousOn
    intro z hz
    apply hsub
    change f z ∈ Metric.ball p r
    rw [Metric.mem_ball, ← hft, hf.dist_eq]
    exact (Metric.mem_closedBall.mp hz).trans_lt
      ((min_le_left _ _).trans_lt (half_lt_self hr))
  have hl (z : U) : Measurable (fun x ↦ G x z) := by
    unfold G VUpper upperLog smoothGap cutoff UnivariateML.Frechet.logDensity
    fun_prop
  obtain ⟨m, hm⟩ := window_rule s t R hR hc hl
  refine ⟨m, ?_⟩
  have hfit : ∀ᶠ nw in Face.highProbability P,
      m.estimate nw.1 nw.2 ∈ Metric.closedBall t (R nw.1) ∧
      IsMaxOn (sampleLogLikelihood s G nw.1 nw.2) (Metric.closedBall t (R nw.1))
        (m.estimate nw.1 nw.2) := by
    rw [Face.highProbability_iff]
    exact tendsto_const_nhds.congr (fun n ↦ (ae_iff.mp (hm n)).symm)
  unfold WindowFit
  filter_upwards [hfit, Face.highProbability_atTop P
    (window_tendsto_zero.eventually (eventually_lt_nhds (half_pos hr)))] with nw h hw
  rw [show R nw.1 = window nw.1 from min_eq_right hw.le] at h
  exact h

/-- A tight root-n fluctuation lies inside the open window with high probability. -/
theorem inside_window {b : ℕ → Ω → U} (hb : BoundedInProbability P b) :
    ∀ᶠ nw in Face.highProbability P, ‖b nw.1 nw.2‖ < Real.sqrt (nw.1 : ℝ) * window nw.1 := by
  rw [Face.highProbability_iff]
  simpa only [not_lt] using MovingSupport.tight_shrinking_window hb rootN_window_tendsto

theorem window_fit_limit {p : V} (hp : p ∈ vectorAmbient)
    (s : IIDSample P (law (physicalV p))) (A : U →L[ℝ] V) (ha : Isometry A) (t : U)
    (m : EstimatorSequence Ω U) (hm : WindowFit (p := p) s A t m) :
    Efficient P m.estimate t (Held.information A (information (p 0) (p 2))) := by
  let f := Held.chart A p t
  let I := Held.information A (information (p 0) (p 2))
  let b := fun n w ↦ op I⁻¹ (normalizedScore s
    (fun x ↦ A.adjoint (reportedScore (p 0) (p 1) (p 2) x)) n w)
  have hf := Held.chart_isometry A ha p t
  have hft : f t = p := by simp [f, Held.chart]
  have M := Held.scoreMoments_restrict
    (reportedScoreMoments (μ := p 1) hp.1 hp.2) A ha.injective
  have hJ : I.PosDef := M.posDef
  let H := Face.matrixInformation hJ
  have hc : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    M.inverse_information_clt s
  have hi (y : U) : op I (op I⁻¹ y) = y := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
    rfl
  have hT : ∀ᶠ nw in Face.highProbability P, ∀ i, p 1 < s.obs i nw.2 := by
    rw [Face.highProbability_iff]
    exact tendsto_const_nhds.congr (fun _ ↦ (ae_iff.mp (all_above_truth_ae p s)).symm)
  have hrel (δ : ℝ) (hδ : 0 < δ) : ∀ᶠ nw in Face.highProbability P,
      ‖rootNError m.estimate t nw.1 nw.2 - b nw.1 nw.2‖ ≤ δ * ‖b nw.1 nw.2‖ := by
    obtain ⟨ε, hε, hcomp⟩ := Face.relative_comparison U H.positive hδ
    obtain ⟨r, hr, hsub, _, G, hG, hcurv⟩ := vector_curvature_ambient hp s hε
    have hg : ∀ᶠ nw in Face.highProbability P, nw.2 ∈ G nw.1 := hG
    unfold WindowFit at hm
    filter_upwards [hm, hT, hg, inside_window (boundedInProbability_of_limit hc),
      Face.highProbability_atTop P (window_tendsto_zero.eventually
        (eventually_lt_nhds hr))] with nw h ho hw hb hrw
    obtain ⟨n, w⟩ := nw
    obtain ⟨hn, hH⟩ := hcurv n w hw
    have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    let F := fun x ↦ sampleLogLikelihood s (VUpper p) n w (f x)
    let z := normalizedScore s (fun x ↦ A.adjoint (reportedScore (p 0) (p 1) (p 2) x)) n w
    have happrox : ∀ x ∈ Metric.closedBall t (window n),
        |F t - F x - Face.criterion (op I) z (Real.sqrt (n : ℝ) • (x - t))| ≤
          ε * ‖Real.sqrt (n : ℝ) • (x - t)‖ ^ 2 := by
      intro x hx
      have hmem : f x ∈ Metric.closedBall p r := by
        rw [Metric.mem_closedBall, ← hft, hf.dist_eq]
        exact (Metric.mem_closedBall.mp hx).trans hrw.le
      have hq := vector_relative_ambient hp s hr hε.le hsub hn w (fun i _ ↦ ho i) hH _ hmem
      have hx' : Real.sqrt (n : ℝ) • (f x - p) = A (Real.sqrt (n : ℝ) • (x - t)) := by
        simp [f, Held.chart]
      have hz : z = A.adjoint (normalizedScore s (reportedScore (p 0) (p 1) (p 2)) n w) := by
        simp [z, normalizedScore, map_sum]
      dsimp only [Face.criterion] at hq
      rw [hx', ← Held.information_quadratic, ← ContinuousLinearMap.adjoint_inner_left, ← hz,
        ha.norm_map_of_map_zero (map_zero A)] at hq
      unfold F
      rw [hft]
      exact hq
    have htest : t + (Real.sqrt (n : ℝ))⁻¹ • b n w ∈ Metric.closedBall t (window n) := by
      rw [Metric.mem_closedBall, dist_eq_norm, add_sub_cancel_left, norm_smul,
        Real.norm_of_nonneg (inv_nonneg.mpr hs.le), ← div_eq_inv_mul, div_le_iff₀ hs, mul_comm]
      exact hb.le
    exact Face.optimal_relative hs hcomp happrox h.1 h.2 htest (Face.ambient_growth H (hi z) _)
  have herr := Face.relative_tendsto (x := rootNError m.estimate t)
    (boundedInProbability_of_limit hc) (fun δ hδ ↦ Face.highProbability_iff.mp (hrel δ hδ))
  have hx (n : ℕ) : AEMeasurable (rootNError m.estimate t n) P :=
    (((m.measurable_estimate n).sub_const t).const_smul (Real.sqrt (n : ℝ))).aemeasurable
  exact ⟨hJ, limit_of_sub_tendstoInMeasure hc hx herr⟩

end Asymptotics.Frechet

end
