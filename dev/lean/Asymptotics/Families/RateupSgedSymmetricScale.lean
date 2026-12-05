module

public import Asymptotics.Families.SgedFixedSkewCuspReported
import all Asymptotics.Families.CuspReportedCoordinates
import all Asymptotics.Families.SgedFixedSkewCuspReported
import all Asymptotics.Families.SgedFixedSkewCuspNuisance
import all Asymptotics.Families.SgedFixedSkewCuspProfile

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.RateupSgedSymmetricScale

section Kernel
open SgedSubunit
open SgedKernel (Parameter loss law)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The scale coordinate with the actual join held is always regular
for positive shape, including the location cusp regime. -/
theorem fixed_join_power_limit {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x b ↦ scaledCriterion p x (p.2.1,b)) (Ioi 0) m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w)^p.1-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 p.1.toNNReal) := by
  apply limit_of_sub_tendstoInMeasure (logMultiplierScore_clt hp sample)
  · intro n
    have hpow : Measurable (fun x : ℝ ↦ x^p.1) := by fun_prop
    exact (((hpow.comp (m.measurable_estimate n)).sub_const _).const_mul _).aemeasurable
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hfit
  let x : Fin n → ℝ := fun i ↦ sample.obs i w
  have hmax : IsMaxOn (fun b ↦ finLogLikelihood (scaledCriterion p) x (p.2.1,b)) (Ioi 0) (m.estimate n w) := by
    intro b hb
    have H := hfit.2 hb
    change sampleLogLikelihood sample (fun x b ↦ scaledCriterion p x (p.2.1,b)) n w b ≤
      sampleLogLikelihood sample (fun x b ↦ scaledCriterion p x (p.2.1,b)) n w (m.estimate n w) at H
    rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at H
    exact H
  have he := multiplier_power_at_max hp hn x hfit.1 hmax
  have hsum : ∑ i : Fin n, loss (x i) (p.1,p.2.1,p.2.2.1,p.2.2.2) =
      ∑ i ∈ Finset.range n,loss (sample.obs i w) p :=
    Fin.sum_univ_eq_sum_range (fun i ↦ loss (sample.obs i w) p) n
  rw [hsum] at he
  have hzero : sqrt (n:ℝ)*((m.estimate n w)^p.1-1) -
      normalizedScore sample (logMultiplierScore p) n w=0 := by
    unfold normalizedScore logMultiplierScore
    rw [he]
    simp only [smul_eq_mul,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one]
    have hs := sqrt_pos_of_pos (Nat.cast_pos.mpr hn)
    field_simp [hs.ne',show (n:ℝ)≠0 by exact_mod_cast hn.ne']
    rw [sq_sqrt (Nat.cast_nonneg n)]
    ring
  change ε≤dist (sqrt (n:ℝ)*((m.estimate n w)^p.1-1)-normalizedScore sample (logMultiplierScore p) n w) 0 at hw
  rw [hzero,dist_self] at hw
  exact hε.not_ge hw

theorem fixed_join_multiplier_limit {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x b ↦ scaledCriterion p x (p.2.1,b)) (Ioi 0) m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*(m.estimate n w-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/p.1).toNNReal) := by
  let v := p.1
  have hv0 : 0<v := hp.1
  let mp : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w)^v,fun n ↦ by
      have hpow : Measurable (fun x : ℝ ↦ x^v) := by fun_prop
      exact hpow.comp (m.measurable_estimate n)⟩
  have hP : TendstoInDistribution (rootNError mp.estimate 1) atTop id
      (fun _ ↦ P) (gaussianReal 0 v.toNNReal) := fixed_join_power_limit hp sample m hm
  let φ : ℝ→ℝ := fun x ↦ x^v⁻¹
  have hd : HasDerivAt φ (1/v) 1 := by
    simpa [φ,one_div] using (hasDerivAt_rpow_const (Or.inl (one_ne_zero : (1:ℝ)≠0)) (p:=v⁻¹))
  have hmeas : Measurable φ := by unfold φ; fun_prop
  have hlim := (ScalarRegular.delta_scalar (m:=mp) hd hmeas hP).2
  have hφ1 : φ 1=1 := by simp [φ]
  let D : NNReal := ⟨(1/v)^2,sq_nonneg _⟩
  have hvar : D*v.toNNReal = (1/v).toNNReal := by
    apply NNReal.eq
    rw [NNReal.coe_mul,Real.coe_toNNReal _ hv0.le,Real.coe_toNNReal _ (by positivity : 0≤1/v)]
    change (1/v)^2*v=1/v
    field_simp
  rw [hφ1,hvar] at hlim
  let a := fun (n:ℕ) w ↦ sqrt (n:ℝ)*(m.estimate n w-1)
  have herr : TendstoInMeasure P (fun n w ↦ a n w -
      rootNError (fun n ↦ φ ∘ mp.estimate n) 1 n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hfit
    have hw' : 0<m.estimate n w := hfit.1
    have he : φ (mp.estimate n w)=m.estimate n w := by
      dsimp [φ,mp]
      rw [rpow_rpow_inv hw'.le hv0.ne']
    change ε≤dist (a n w-rootNError (fun n ↦ φ ∘ mp.estimate n) 1 n w) 0 at hw
    simp only [a,rootNError,Function.comp_apply,he,smul_eq_mul,sub_self,dist_self] at hw
    exact hε.not_ge hw
  exact limit_of_sub_tendstoInMeasure hlim
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_mul _).aemeasurable) herr

end Kernel

section Reported
open SgedRegular
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The fixed mean, shape, and symmetric skew slice is regular even
when the free-location experiment would have infinite information. -/
theorem held_mean_symmetric_scale_limit {p : V}
    (hσ : 0<p 1) (hv : 0<p 2) (hξ : p 3=1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x s ↦ logDensity x (WithLp.toLp 2 ![p 0,s,p 2,p 3])) (Ioi 0) m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*(m.estimate n w-p 1))
      atTop (fun z : ℝ ↦ p 1*z) (fun _ ↦ P) (gaussianReal 0 (1/p 2).toNNReal) := by
  have hx : 0<p 3 := by rw [hξ]; norm_num
  have hq := chart_mem_positive hσ hv hx
  have hoff : joinOffset (p 2) (p 3)=0 := by
    rw [hξ]
    unfold joinOffset fraction
    norm_num
  let k : EstimatorSequence Ω ℝ := ⟨fun n w ↦ m.estimate n w/p 1,
    fun n ↦ (m.measurable_estimate n).div_const _⟩
  have he (x s : ℝ) : logDensity x (WithLp.toLp 2 ![p 0,s,p 2,p 3]) =
      SgedSubunit.scaledCriterion (chart p) x ((chart p).2.1,s/p 1) := by
    unfold logDensity SgedSubunit.scaledCriterion
    rw [fixed_skew_chart hσ (p 0,s),chart_join_eq,hoff]
    simp
  have hk : MaximizesInProbability sample (fun x b ↦ SgedSubunit.scaledCriterion (chart p) x ((chart p).2.1,b))
      (Ioi 0) k := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hfit
    apply hw
    refine ⟨div_pos hfit.1 hσ,?_⟩
    intro b hb
    have H := hfit.2 (show b*p 1∈Ioi 0 from mul_pos hb hσ)
    change sampleLogLikelihood sample (fun x s ↦ logDensity x (WithLp.toLp 2 ![p 0,s,p 2,p 3])) n w (b*p 1) ≤ _ at H
    unfold sampleLogLikelihood at H ⊢
    simp_rw [he] at H
    rw [mul_div_cancel_right₀ _ hσ.ne'] at H
    exact H
  have H := fixed_join_multiplier_limit hq sample k hk
  have G := H.continuous_comp (g:=fun z : ℝ ↦ p 1*z) (continuous_const.mul continuous_id)
  refine G.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [k]
  field_simp [hσ.ne']
  <;> ring

end Reported

end Asymptotics.RateupSgedSymmetricScale
end
