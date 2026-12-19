module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Endpoint.GEVLocalUniform
import all Asymptotics.Edge.General
public import Asymptotics.Endpoint.TriangFit
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Asymptotics.Local.Uniform

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix
namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The critical logarithmic divergence replaces the fractional single-band
curvature argument. The truncation is fixed before the strong law. -/
theorem critical_uniform_inverse_square {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (B : ℝ) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      B*(n:ℝ) ≤ ∑ i ∈ Finset.range n, ((e+s.obs i ω)⁻¹)^2 := by
  let := distanceLaw_probability (α:=2) ha
  let k := coefficient a 2
  have hEdge := edgeLaw ha (by norm_num : (0:ℝ)<2)
  have hDensity := edgeDensity ha (by norm_num : (1:ℝ)<2)
  have hk : 0<k := hEdge.coefficient_pos
  have hl := Edge.Gaussian.critical_second_limit hEdge hDensity
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  let B' := max B 1
  have hB' : 0<B' := lt_of_lt_of_le one_pos (le_max_right _ _)
  obtain ⟨m,hm⟩ := ((hl.eventually (Ioi_mem_nhds (show k/2<k by linarith))).and
    (hlog.eventually (eventually_gt_atTop (8*B'/k)))).exists
  let δ := criticalCutoff m
  have hδ : 0<δ := criticalCutoff_pos m
  let g := fun x ↦ (tailInverse δ x)^2
  have hg : Measurable g := (measurable_tailInverse δ).pow_const 2
  have hgi : Integrable g (distanceLaw a 2) :=
    (memLp_two_iff_integrable_sq (tailInverse_memLp hδ _).aestronglyMeasurable).mp
      (tailInverse_memLp hδ _)
  have hgap : 4*B' < ∫ x,g x ∂distanceLaw a 2 := by
    have hn : 0<Real.log (m:ℝ) := (div_pos (by positivity) hk).trans hm.2
    have h1 := (lt_div_iff₀ hn).mp hm.1
    have h2 := (div_lt_iff₀ hk).mp hm.2
    change 8*B' < Real.log (m:ℝ)*k at h2
    change (k/2)*Real.log (m:ℝ) < ∫ x,g x ∂distanceLaw a 2 at h1
    nlinarith
  have hs : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := hEdge.distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  refine ⟨δ,hδ,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hg hgi,hs] with ω hw hpos
  filter_upwards [hw.eventually (Ioi_mem_nhds hgap),eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  change 4*B' < (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n,g (s.obs i ω) at hn
  have hfixed : 4*B'*(n:ℝ)≤∑ i∈Finset.range n,g (s.obs i ω) :=
    ((lt_div_iff₀ hn').mp (by simpa [div_eq_mul_inv,mul_comm] using hn :
      4*B' < (∑ i ∈ Finset.range n,g (s.obs i ω))/(n:ℝ))).le
  intro e he hf
  have hh := Edge.Gaussian.fixed_curvature_point (d:=fun i ↦ s.obs i ω) hδ
    (fun i _ ↦ hpos i) hfixed ⟨abs_nonneg _,he⟩ ⟨abs_nonneg _,he⟩
  apply (mul_le_mul_of_nonneg_right (le_max_left B 1) hn'.le).trans (hh.trans ?_)
  apply Finset.sum_le_sum
  intro i hi
  have hp : 0<s.obs i ω+|e| := by linarith [hpos i,abs_nonneg e]
  have hq := hf i (Finset.mem_range.mp hi)
  have hle : e+s.obs i ω≤s.obs i ω+|e| := by linarith [le_abs_self e]
  have hinv := (inv_le_inv₀ hp hq).mpr hle
  have hsquare := pow_le_pow_left₀ (inv_nonneg.mpr hp.le) hinv 2
  simpa [mul_comm,mul_inv,pow_two] using hsquare

theorem critical_uniform_inverse_cross {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) {η : ℝ} (hη : 0 < η) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      (∑ i ∈ Finset.range n,(e+s.obs i ω)⁻¹)^2 ≤
        η*(n:ℝ)*(∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2) := by
  let := distanceLaw_probability (α := 2) ha
  let ν := distanceLaw a 2
  have hα : (0:ℝ) < 2 := by norm_num
  have hcdf : Tendsto (fun d : ℝ ↦ ν.real (Iic d)) (𝓝[>] 0) (𝓝 0) := by
    have hh := (Real.continuousAt_rpow_const 0 2 (Or.inr hα.le)).tendsto.mono_left
      (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
    rw [Real.zero_rpow hα.ne'] at hh
    have ht := (edgeLaw ha hα).tail.mul hh
    rw [mul_zero] at ht
    refine ht.congr' ?_
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
    rw [div_mul_cancel₀ _ (Real.rpow_pos_of_pos hd 2).ne']
  obtain ⟨D,hD,hsmall⟩ := ((show ∀ᶠ d : ℝ in 𝓝[>] 0, d ∈ Ioi 0 from self_mem_nhdsWithin).and
    (hcdf.eventually (Iio_mem_nhds (show 0 < η/4 by linarith)))).exists
  have hDp : 0 < D := hD
  let f : ℝ → ℝ := (Iio D).indicator (fun _ ↦ 1)
  have hfm : Measurable f := measurable_const.indicator measurableSet_Iio
  have hfi : Integrable f ν := (integrable_const _).indicator measurableSet_Iio
  have hmean : (∫ d,f d ∂ν) < η/4 := by
    rw [show f = (Iio D).indicator (fun _ ↦ (1:ℝ)) from rfl,integral_indicator measurableSet_Iio,
      setIntegral_const,smul_eq_mul,mul_one]
    exact (measureReal_mono Iio_subset_Iic_self).trans_lt hsmall
  let B := 16/(η*D^2)
  obtain ⟨δ,hδ,hcurv⟩ := critical_uniform_inverse_square ha s B
  let δ' := min δ (D/2)
  refine ⟨δ',lt_min hδ (by positivity),?_⟩
  filter_upwards [hcurv,s.empiricalMean_tendsto_ae hfm hfi] with ω hw hlln
  filter_upwards [hw,hlln.eventually (Iio_mem_nhds hmean),eventually_gt_atTop (0:ℕ)] with n hn hm hn0
  intro e he hf
  have hsplit := inverse_cross_split (fun i ↦ s.obs i ω) hDp (he.trans (min_le_right _ _)) hf
  let m := ((Finset.range n).filter (fun i ↦ s.obs i ω<D)).card
  let Q := ∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2
  have hmc : (m:ℝ) ≤ η/4*(n:ℝ) := by
    have heq : ∑ i ∈ Finset.range n, f (s.obs i ω) = (m:ℝ) := by
      unfold f m
      classical
      have hh : (↑((Finset.range n).filter (fun i ↦ s.obs i ω < D)).card : ℝ) = ∑ i ∈ (Finset.range n).filter (fun i ↦ s.obs i ω < D), (1:ℝ) := by simp
      rw [hh,Finset.sum_filter]
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : s.obs i ω < D <;> simp [Set.indicator,hi]
    have hmp : empiricalMean s f n ω < η/4 := hm
    unfold empiricalMean at hmp
    rw [smul_eq_mul,heq,← div_eq_inv_mul] at hmp
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp hmp).le
  have hQ : B*(n:ℝ) ≤ Q := hn e (he.trans (min_le_left _ _)) hf
  have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn0
  have hfirst := mul_le_mul_of_nonneg_right hmc (show 0 ≤ 2*Q by positivity)
  have hsecond : 8*(n:ℝ)^2/D^2 ≤ η/2*(n:ℝ)*Q := by
    have hh := mul_le_mul_of_nonneg_left hQ (show 0 ≤ η/2*(n:ℝ) by positivity)
    unfold B at hh
    field_simp [hη.ne',hDp.ne'] at hh ⊢
    nlinarith
  change _ ≤ η*(n:ℝ)*Q
  exact hsplit.trans (by change 2*(m:ℝ)*Q+8*(n:ℝ)^2/D^2 ≤ _; nlinarith)

/-- Uniform curvature on a fixed feasible box at the critical shape. -/
theorem critical_uniform_lineCurvature_mixed {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) :
    ∃ δ > 0, δ < ((2:ℝ)-1)/2 ∧ ∃ c > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      0 < n ∧
      ∀ q p : Param, dist q (0,Real.log a,2) ≤ δ →
      (∀ i < n, 0 < q.1+s.obs i ω) →
      (c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2) ≤ ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) ∧
      (c*((∑ i ∈ Finset.range n,((q.1+s.obs i ω)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) :=
  uniform_lineCurvature_mixed_of ha (by norm_num) (by norm_num) s
    (critical_uniform_inverse_square ha s) (fun _ hη ↦ critical_uniform_inverse_cross ha s hη)

end Asymptotics.Endpoint.GEV
end
