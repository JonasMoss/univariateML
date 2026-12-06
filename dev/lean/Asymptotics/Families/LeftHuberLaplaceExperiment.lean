module
public import Asymptotics.Families.LeftHuberLaplaceMoments
public import Asymptotics.Families.CuspLocalExperiment
import all UnivariateML.Family.LocScaleHuber
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftHuberLaplaceExperiment
open HuberLaplaceWindow LeftHuberLaplaceMoments HuberRegular
open UnivariateML.LocScaleHuber

noncomputable def Z (a : ℝ) := ∫ z,exp (-bump a z) ∂law
noncomputable def correction (a : ℝ) := -log (Z a)
noncomputable def contrast (a z : ℝ) := correction a-bump a z

theorem Z_bounds {a : ℝ} (ha : 0<a) : exp (-a/2)≤Z a ∧ Z a≤1 := by
  letI := LeftHuberLaplaceMoments.probability
  have he : Integrable (fun z ↦ exp (-bump a z)) law :=
    (integrable_const (1:ℝ)).mono' (continuous_exp.comp (bump_continuous ha).neg).aestronglyMeasurable
      (ae_of_all _ fun z ↦ by rw [Real.norm_of_nonneg (exp_pos _).le]; exact exp_le_one_iff.mpr (neg_nonpos.mpr (bump_nonneg ha z)))
  have hl := integral_mono (integrable_const (exp (-a/2))) he (fun z ↦ exp_le_exp.mpr (by linarith [bump_le_half ha z]))
  have hu := integral_mono he (integrable_const (1:ℝ)) (fun z ↦ exp_le_one_iff.mpr (neg_nonpos.mpr (bump_nonneg ha z)))
  simpa [Z] using And.intro hl hu

theorem correction_bounds {a : ℝ} (ha : 0<a) : 0≤correction a ∧ correction a≤a/2 := by
  have H := Z_bounds ha
  have hp := (exp_pos _).trans_le H.1
  unfold correction
  constructor
  · exact neg_nonneg.mpr (log_nonpos hp.le H.2)
  · have h := log_le_log (exp_pos _) H.1
    rw [log_exp] at h
    linarith

theorem normalized {a : ℝ} (ha : 0<a) : (∫ z,exp (contrast a z) ∂law)=1 := by
  have hp := (exp_pos _).trans_le (Z_bounds ha).1
  unfold contrast correction
  simp_rw [exp_sub,exp_neg,exp_log hp,div_eq_mul_inv,← exp_neg]
  -- use exp(c-b)=exp(c)*exp(-b), including the exact normalizer
  rw [show (∫ z,(Z a)⁻¹*exp (-bump a z) ∂law)=(Z a)⁻¹*Z a by rw [integral_const_mul]; rfl]
  exact inv_mul_cancel₀ hp.ne'

theorem original_contrast {ε : ℝ} (hε : 0<ε) (z : ℝ) :
    contrast (ε^2) z =
      logDensity z (WithLp.toLp 2 ![0,ε,ε])-( -log 2-|z|) := by
  have h := law_integral (fun z ↦ exp (-bump (ε^2) z))
  have he (z : ℝ) : exp (-|z|)/2*exp (-bump (ε^2) z)=
      exp (-ε^2/2)/2*kernel ε (z/ε) := by
    unfold kernel
    rw [loss_window_identity hε]
    rw [div_mul_eq_mul_div,← exp_add,div_mul_eq_mul_div,← exp_add]
    congr 2 <;> ring
  simp_rw [he,integral_const_mul] at h
  rw [Measure.integral_comp_div,abs_of_pos hε,smul_eq_mul,kernel_integral hε] at h
  change Z (ε^2)=_ at h
  unfold contrast correction logDensity HuberRegular.z
  simp only [WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,sub_zero]
  change -log (Z (ε^2))-bump (ε^2) z=
    -log (ε*normalizer ε)-UnivariateML.Huber.rho ε (z/ε)-(-log 2-|z|)
  rw [h,log_mul (by positivity : exp (-ε^2/2)/2≠0) (mul_pos hε (normalizer_pos hε)).ne',
    log_div (exp_pos _).ne' (by norm_num : (2:ℝ)≠0),log_exp,loss_window_identity hε]
  ring

theorem drift :
    Tendsto (fun a : ℝ ↦ (correction a-(∫ z,bump a z ∂law))/a^3)
      (𝓝[>] 0) (𝓝 (-(1/40:ℝ))) := by
  letI := LeftHuberLaplaceMoments.probability
  have hM := moment_limit (by norm_num : 0<1)
  have hQ := moment_limit (by norm_num : 0<2)
  norm_num at hM hQ
  have H := LeftSmallBumpDrift.cubic_drift (ν:=law) bump (C:=1/2) (m:=1/6) (k:=1/20) (by norm_num)
    (fun a ha ↦ (bump_continuous ha).measurable)
    (fun a ha z ↦ ⟨bump_nonneg ha z,by linarith [bump_le_half ha z]⟩) hM hQ
  norm_num [correction,Z] at H ⊢
  exact H

theorem correction_scaled :
    Tendsto (fun a : ℝ ↦ correction a/a^2) (𝓝[>] 0) (𝓝 (1/6)) := by
  have ha0 : Tendsto (fun a : ℝ ↦ a) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hM := moment_limit (by norm_num : 0<1)
  norm_num at hM
  have H := (ha0.mul drift).add hM
  simp only [zero_mul,zero_add] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with a ha
  have ha' : 0<a := ha
  field_simp [ha'.ne']
  ring

theorem bump_memLp {a : ℝ} (ha : 0<a) : MemLp (bump a) 2 law := by
  letI := LeftHuberLaplaceMoments.probability
  exact MemLp.of_bound (bump_continuous ha).aestronglyMeasurable (a/2) (ae_of_all _ fun z ↦ by
    rw [Real.norm_of_nonneg (bump_nonneg ha z)]
    exact bump_le_half ha z)

theorem contrast_second :
    Tendsto (fun a : ℝ ↦ (∫ z,contrast a z^2 ∂law)/a^3) (𝓝[>] 0) (𝓝 (1/20)) := by
  letI := LeftHuberLaplaceMoments.probability
  have ha0 : Tendsto (fun a : ℝ ↦ a) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hm := moment_limit (by norm_num : 0<1)
  have hq := moment_limit (by norm_num : 0<2)
  norm_num at hm hq
  have H := hq.add (ha0.mul (correction_scaled.pow 2)) |>.sub
    ((ha0.mul (correction_scaled.mul hm)).const_mul 2)
  simp only [zero_mul,add_zero,sub_zero,mul_zero] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with a ha
  have ha' : 0<a := ha
  have hL := bump_memLp ha'
  have hI := hL.integrable (by norm_num)
  have hQ := hL.integrable_sq
  have he (z : ℝ) : contrast a z^2=bump a z^2+(correction a)^2-2*correction a*bump a z := by unfold contrast; ring
  simp_rw [he]
  rw [integral_sub (f:=fun z ↦ bump a z^2+(correction a)^2) (hQ.add (integrable_const _)) (hI.const_mul _),
    integral_add hQ (integrable_const _),integral_const,integral_const_mul]
  simp [measureReal_def,smul_eq_mul]
  field_simp [ha'.ne']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem likelihood_ratio_limit (a : ℕ→ℝ) (ha : ∀ n,0<a n) (ha0 : Tendsto a atTop (𝓝 0))
    {r : ℝ} (hr : 0<r) (har : Tendsto (fun n : ℕ ↦ (n:ℝ)*(a n)^3) atTop (𝓝 r))
    (sample : IIDSample P law) :
    TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,contrast (a n) (sample.obs i ω))
      atTop (fun z : ℝ ↦ z-r/40) (fun _ ↦ P) (gaussianReal 0 (r/20).toNNReal) := by
  letI := LeftHuberLaplaceMoments.probability
  have ha' : Tendsto a atTop (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨ha0,Eventually.of_forall ha⟩
  let D (n : ℕ) := contrast (a n)
  have hm (n : ℕ) : Measurable (D n) := (bump_continuous (ha n)).measurable.const_sub _
  have hb (n : ℕ) (z : ℝ) : |D n z|≤a n := by
    have H := correction_bounds (ha n)
    change |correction (a n)-bump (a n) z|≤_
    apply abs_le.mpr
    constructor <;> linarith [bump_nonneg (ha n) z,bump_le_half (ha n) z,H.1,H.2]
  have hv : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ z,D n z^2 ∂law) atTop (𝓝 (r/20)) := by
    have H := har.mul (contrast_second.comp ha')
    rw [show r*(1/20)=r/20 by ring] at H
    apply H.congr
    intro n
    dsimp [Function.comp_def,D]
    field_simp [(ha n).ne']
  have H := Cusp.local_contrast_gaussian (show 0<r/20 by positivity) sample D hm
    (fun n ↦ MemLp.of_bound (hm n).aestronglyMeasurable (a n)
      (ae_of_all _ fun z ↦ by simpa [Real.norm_eq_abs] using hb n z))
    hv a ha0 (Eventually.of_forall hb) (Eventually.of_forall fun n ↦ normalized (ha n))
  exact H.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun _ ↦ by ring)

#print axioms original_contrast
#print axioms likelihood_ratio_limit
end Asymptotics.LeftHuberLaplaceExperiment
