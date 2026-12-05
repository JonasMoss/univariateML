module
public import Asymptotics.Families.SgedSubunitConsistency
public import Asymptotics.Families.SgedReportedChart
import all Asymptotics.Families.ScalarPathLimit
import all Asymptotics.Families.SgedSubunitPath

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix
open scoped ENNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law logDensity logDensity_measurable)
local notation "U" => EuclideanSpace ℝ (Fin 1)

def reportedVector (μ σ v ξ : ℝ) : SgedRegular.V := WithLp.toLp 2 ![μ,σ,v,ξ]

theorem reported_chart_mem {μ σ v ξ : ℝ} (hσ : 0<σ) (hv : 0<v) (hξ : 0<ξ) :
    SgedRegular.chart (reportedVector μ σ v ξ)∈domain := by
  have hw := SgedRegular.fraction_mem hξ
  have hB := div_pos hσ (SgedRegular.sdFactor_pos hv hw)
  exact ⟨hv,mul_pos hB hw.1,mul_pos hB (sub_pos.mpr hw.2)⟩

theorem joinInformation_pos {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) :
    0<joinInformation p := by
  unfold joinInformation
  exact div_pos (mul_pos (div_pos (sq_pos_of_pos hp.1) (mul_pos hp.2.1 hp.2.2))
    (Gamma_pos_of_pos (div_pos (by linarith) hp.1))) (Gamma_pos_of_pos (one_div_pos.mpr hp.1))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A fixed offset between join and reported mean can be absorbed into the
scalar location path. Both the fit and information use mean units. -/
theorem offset_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (k : ℝ) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (fun x u ↦ logDensity x (shift p (u 0-k))) univ m) :
    Consistent P m.estimate (Held.scalar (p.2.1+k)) ∧
      Efficient P m.estimate (Held.scalar (p.2.1+k)) (!![joinInformation p]) := by
  let := probability hp
  let c := p.2.1+k
  let ℓ (x t : ℝ) := logDensity x (shift p (t-k))
  let S (x t : ℝ) := joinScore (shift p (t-k)) x
  let ms : EstimatorSequence Ω ℝ := ⟨fun n w ↦ m.estimate n w 0-k,
    fun n ↦ ((PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)).sub_const k⟩
  have hms : MaximizesInProbability sample (fun x t ↦ logDensity x (shift p t)) univ ms := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    refine ⟨mem_univ _,?_⟩
    intro t _
    have h := hgood.2 (show Held.scalar (t+k)∈univ from mem_univ _)
    change sampleLogLikelihood sample (fun x u ↦ logDensity x (shift p (u 0-k))) n w
      (Held.scalar (t+k)) ≤ sampleLogLikelihood sample (fun x u ↦ logDensity x (shift p (u 0-k))) n w
      (m.estimate n w) at h
    change sampleLogLikelihood sample (fun x t ↦ logDensity x (shift p t)) n w t ≤
      sampleLogLikelihood sample (fun x t ↦ logDensity x (shift p t)) n w (ms.estimate n w)
    simpa [sampleLogLikelihood, Held.scalar,ms] using h
  have hmc := join_consistent hp sample ms hms
  have hc : Consistent P m.estimate (Held.scalar c) := by
    rw [Consistent,tendstoInMeasure_iff_dist] at hmc ⊢
    intro ε hε
    refine (hmc ε hε).congr ?_
    intro n
    apply congrArg P
    ext w
    have he (u : U) : ‖u‖=|u 0| := by
      apply (sq_eq_sq₀ (norm_nonneg _) (abs_nonneg _)).mp
      rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_one,sq_abs]
    simp only [dist_eq_norm,he,PiLp.sub_apply,Real.norm_eq_abs,ms,Held.scalar,c]
    change (ε≤|m.estimate n w 0-k-p.2.1|) ↔ (ε≤|m.estimate n w 0-(p.2.1+k)|)
    rw [show m.estimate n w 0-k-p.2.1=m.estimate n w 0-(p.2.1+k) by ring]
  have hc0 : c-k=p.2.1 := by dsimp [c]; ring
  have hs0 (x : ℝ) : S x c=joinScore p x := by simp [S,hc0,shift_self]
  have ht : Tendsto (fun t : ℝ ↦ t-k) (𝓝 c) (𝓝 p.2.1) := by
    have h : Continuous (fun t : ℝ ↦ t-k) := by fun_prop
    simpa only [hc0] using h.continuousAt (x := c).tendsto
  refine Chaining.scalar_path_mle_limit ℓ S c (joinInformation p) (joinInformation_pos hp hv)
    ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_ sample m hc hm
  · exact fun _ ↦ logDensity_measurable _
  · intro x
    exact (shifted_log_continuous hp x).comp (by fun_prop)
  · exact (join_score_joint_measurable p).comp (show Measurable (fun z : ℝ × ℝ ↦ (z.2-k,z.1)) by fun_prop)
  · exact fun t ↦ (score_shift_bounds hp hv hv1 (t-k)).1
  · simp_rw [hs0]
    exact joinScore_mean hp
  · simp_rw [hs0]
    exact joinScore_variance hp hv
  · simp_rw [hs0]
    exact (join_score_L2_continuous hp hv hv1).comp ht
  · intro x s t hne
    have h := join_unitPath_residual hp (sub_ne_zero.mpr hne) (s := s-k) x
    change (∫ u, S x (s+u*(t-s))-S x c ∂Chaining.unitPath) = _
    rw [hs0]
    have he (u : ℝ) : S x (s+u*(t-s))=joinScore (shift p (s-k+u*(t-s))) x := by
      dsimp [S]
      rw [show s+u*(t-s)-k=s-k+u*(t-s) by ring]
    simp_rw [he]
    rw [h]
    simp only [ℓ,hs0]
    rw [show s-k+(t-s)=t-k by ring]
  · intro h
    have he : c+h-k=p.2.1+h := by dsimp [c];ring
    simpa [ℓ,he,hc0,shift_self] using join_contrast_integrable hp hv1 (p.2.1+h)
  · have he (h : ℝ) : c+h-k=p.2.1+h := by dsimp [c];ring
    simpa [ℓ,he,hc0,shift_self] using join_mean_quadratic hp hv hv1

/-- SGED with shape, standard deviation and skewness held, on the full
positive-shape finite-information cusp interval. -/
theorem held_reported_mean_mle_limit {μ σ v ξ : ℝ} (hσ : 0<σ) (hv : 1/2<v) (hv1 : v≤1) (hξ : 0<ξ)
    (sample : IIDSample P (law (SgedRegular.chart (reportedVector μ σ v ξ))))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun x u ↦ logDensity x (SgedRegular.chart (reportedVector (u 0) σ v ξ))) univ m) :
    Consistent P m.estimate (Held.scalar μ) ∧ Efficient P m.estimate (Held.scalar μ)
      (!![joinInformation (SgedRegular.chart (reportedVector μ σ v ξ))]) := by
  let p := SgedRegular.chart (reportedVector μ σ v ξ)
  let k := SgedRegular.halfMoment v*(p.2.2.2-p.2.2.1)
  have hk : p.2.1+k=μ := by
    dsimp [p,k,SgedRegular.chart,reportedVector]
    ring
  have he (t : ℝ) : SgedRegular.chart (reportedVector t σ v ξ)=shift p (t-k) := rfl
  have hfit : MaximizesInProbability sample (fun x u ↦ logDensity x (shift p (u 0-k))) univ m := by
    simpa only [he] using hm
  have h := offset_mle_limit (reported_chart_mem hσ (by linarith) hξ) hv hv1 k sample m hfit
  rw [hk] at h
  exact h
end Asymptotics.SgedSubunit
end
