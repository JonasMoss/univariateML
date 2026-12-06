module
public import Asymptotics.Families.LeftGB2DoubleParetoDrift
public import Asymptotics.Families.CuspLocalExperiment
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2DoubleParetoExperiment
open LeftGB2DoubleParetoDrift LeftGB2DoubleParetoMoment GB2DoubleParetoEnvelope GB2DoubleParetoLayerDegenerate

noncomputable def information (A B : ℝ) := (A+B)^2*(A*B/(A+B))*(∫ t,kernel t^2)

theorem information_pos {A B : ℝ} (hA : 0<A) (hB : 0<B) : 0 < information A B := by
  unfold information
  positivity [kernel_pow_integral_pos (by norm_num : 0<2)]

theorem bump_mean {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w ↦ (∫ y,bump A B w y ∂law A B)/w^2) (𝓝[>] 0)
      (𝓝 ((A+B)*(A*B/(A+B))*(∫ t,kernel t))) := by
  have H := (scaled_mean hA hB).const_mul (A+B)
  rw [← mul_assoc] at H
  apply H.congr
  intro w
  rw [law_integral,← mul_div_assoc]
  unfold bump
  congr 1
  rw [← integral_const_mul]
  apply integral_congr_ae
  exact ae_of_all _ fun _ ↦ by ring

theorem bump_second {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w ↦ (∫ y,bump A B w y^2 ∂law A B)/w^3) (𝓝[>] 0)
      (𝓝 (information A B)) := by
  have H := (scaled_cubic_moment hA hB).const_mul ((A+B)^2)
  rw [← mul_assoc] at H
  apply H.congr
  intro w
  rw [law_integral,← mul_div_assoc]
  unfold bump
  congr 1
  rw [← integral_const_mul]
  apply integral_congr_ae
  exact ae_of_all _ fun _ ↦ by ring

noncomputable def contrast (A B w y : ℝ) :=
  GB2LogLaw.logDensity 0 w⁻¹ (A*w) (B*w) y-limitLog A B 0 y

theorem contrast_split {A B w : ℝ} (hA : 0<A) (hB : 0<B) (hw : 0<w) (y : ℝ) :
    contrast A B w y=correction (A*w) (B*w)-bump A B w y := by
  unfold contrast
  rw [GB2LayerCommon.doublePareto_split (inv_pos.mpr hw) (mul_pos hA hw) (mul_pos hB hw),
      show w⁻¹*(A*w)=A by field_simp [hw.ne'],
      show w⁻¹*(B*w)=B by field_simp [hw.ne'],
      show w⁻¹*(y-0)=(y-0)/w by ring]
  unfold bump GB2DoubleParetoLayerDegenerate.residual
  ring

theorem bump_memLp {A B w : ℝ} (hA : 0<A) (hB : 0<B) (hw : 0<w) :
    MemLp (bump A B w) 2 (law A B) := by
  letI := probability hA hB
  apply MemLp.of_bound (((residual_measurable 0 w).const_mul w).const_mul (A+B)).aestronglyMeasurable ((A+B)*w)
  exact ae_of_all _ fun y ↦ by
    change ‖bump A B w y‖≤_
    unfold bump
    have h := residual_range 0 w y
    rw [Real.norm_of_nonneg (by positivity [h.1])]
    exact mul_le_mul_of_nonneg_left (by nlinarith only [mul_le_mul_of_nonneg_left h.2 hw.le]) (add_pos hA hB).le

theorem correction_scaled {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w ↦ correction (A*w) (B*w)/w^2) (𝓝[>] 0)
      (𝓝 ((A+B)*(A*B/(A+B))*(∫ t,kernel t))) := by
  have hw0 : Tendsto (fun w : ℝ ↦ w) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have H := (hw0.mul (actual_drift hA hB)).add (bump_mean hA hB)
  simp only [zero_mul,zero_add] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0<w := hw
  field_simp [hw'.ne']
  ring

theorem contrast_second {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w ↦ (∫ y,contrast A B w y^2 ∂law A B)/w^3) (𝓝[>] 0)
      (𝓝 (information A B)) := by
  letI := probability hA hB
  have hw0 : Tendsto (fun w : ℝ ↦ w) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hc := correction_scaled hA hB
  have hm := bump_mean hA hB
  have H := (bump_second hA hB).add (hw0.mul (hc.pow 2)) |>.sub
    ((hw0.mul (hc.mul hm)).const_mul 2)
  simp only [zero_mul,add_zero,sub_zero,mul_zero] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0<w := hw
  let c := correction (A*w) (B*w)
  have hL := bump_memLp hA hB hw'
  have hI := hL.integrable (by norm_num)
  have hQ := hL.integrable_sq
  have he (y : ℝ) : contrast A B w y^2=bump A B w y^2+c^2-2*c*bump A B w y := by rw [contrast_split hA hB hw']; unfold c; ring
  simp_rw [he]
  rw [integral_sub (f:=fun y ↦ bump A B w y^2+c^2) (hQ.add (integrable_const _)) (hI.const_mul _),integral_add hQ (integrable_const _),
    integral_const,integral_const_mul]
  simp [measureReal_def,smul_eq_mul]
  change _=_
  field_simp [hw'.ne']
  unfold c
  ring

theorem contrast_normalized {A B w : ℝ} (hA : 0<A) (hB : 0<B) (hw : 0<w) :
    (∫ y,exp (contrast A B w y) ∂law A B)=1 := by
  rw [law_integral]
  have he (y : ℝ) : exp (limitLog A B 0 y)*exp (contrast A B w y)=
    exp (GB2LogLaw.logDensity 0 w⁻¹ (A*w) (B*w) y) := by rw [← exp_add]; congr 1; unfold contrast; ring
  simp_rw [he]
  have hI := GB2LogLaw.integrable_exp_logDensity 0 (inv_pos.mpr hw) (mul_pos hA hw) (mul_pos hB hw)
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le) hI.aestronglyMeasurable,
    GB2LogLaw.density_normalized 0 (inv_pos.mpr hw) (mul_pos hA hw) (mul_pos hB hw)]
  simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- True likelihood ratios (not just moment calculations) in the
fixed-kink, fixed-tail-rate cubic GB2 experiment. -/
theorem likelihood_ratio_limit {A B : ℝ} (hA : 0<A) (hB : 0<B)
    (w : ℕ→ℝ) (hw : ∀ n,0<w n) (hw0 : Tendsto w atTop (𝓝 0))
    {r : ℝ} (hr : 0<r) (hwr : Tendsto (fun n : ℕ ↦ (n:ℝ)*(w n)^3) atTop (𝓝 r))
    (sample : IIDSample P (law A B)) :
    TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,contrast A B (w n) (sample.obs i ω))
      atTop (fun z : ℝ ↦ z-r*information A B/2) (fun _ ↦ P)
      (gaussianReal 0 (r*information A B).toNNReal) := by
  letI := probability hA hB
  have hw' : Tendsto w atTop (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hw0,Eventually.of_forall hw⟩
  let D (n : ℕ) := contrast A B (w n)
  let C (n : ℕ) := |correction (A*w n) (B*w n)|+(A+B)*w n
  have hmeas (n : ℕ) : Measurable (D n) :=
    (GB2LogLaw.measurable_logDensity _ _ _ _).sub (continuous_limit _ _ _).measurable
  have hbound (n : ℕ) (y : ℝ) : |D n y|≤C n := by
    have h := residual_range 0 (w n) y
    change |contrast A B (w n) y|≤_
    rw [contrast_split hA hB (hw n)]
    apply (abs_sub _ _).trans
    unfold C bump
    rw [abs_of_nonneg (show 0≤(A+B)*(w n*GB2DoubleParetoLayerDegenerate.residual 0 (w n) y) from mul_nonneg (add_pos hA hB).le (mul_nonneg (hw n).le h.1))]
    exact add_le_add (le_refl _) (mul_le_mul_of_nonneg_left (by simpa using mul_le_mul_of_nonneg_left h.2 (hw n).le) (add_pos hA hB).le)
  have hC : Tendsto C atTop (𝓝 0) := by
    have hP : Tendsto (fun n ↦ (A*w n,B*w n)) atTop (𝓝 (0,0)) := by simpa using (hw0.const_mul A).prodMk_nhds (hw0.const_mul B)
    have H := correction_tendsto_zero.tendsto.comp hP
    simpa [C,Function.comp_def,correction_zero] using H.abs.add (hw0.const_mul (A+B))
  have hvar := hwr.mul ((contrast_second hA hB).comp hw')
  have hvar' : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ y,(D n y)^2 ∂law A B) atTop (𝓝 (r*information A B)) := by
    apply hvar.congr
    intro n
    dsimp [Function.comp_def,D]
    field_simp [(hw n).ne']
  exact Cusp.local_contrast_gaussian (mul_pos hr (information_pos hA hB)) sample D hmeas
    (fun n ↦ MemLp.of_bound (hmeas n).aestronglyMeasurable (C n)
      (ae_of_all _ fun y ↦ by simpa [Real.norm_eq_abs] using hbound n y))
    hvar' C hC (Eventually.of_forall hbound)
    (Eventually.of_forall fun n ↦ contrast_normalized hA hB (hw n))

#print axioms likelihood_ratio_limit
end Asymptotics.LeftGB2DoubleParetoExperiment
