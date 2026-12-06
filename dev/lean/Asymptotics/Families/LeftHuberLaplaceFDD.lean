module
public import Asymptotics.Families.LeftWindowCovariance
public import Asymptotics.Families.LeftHuberLaplaceExperiment
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftHuberLaplaceFDD
open HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment

theorem bump_scale {a h : ℝ} (ha : 0<a) (hh : 0<h) (x : ℝ) :
    bump (a*h) x=a*bump h (x/a) := by
  have h1 := bump_scaled (mul_pos ha hh) (x/(a*h))
  have h2 := bump_scaled hh (x/(a*h))
  rw [show a*h*(x/(a*h))=x by field_simp [ha.ne',hh.ne']] at h1
  rw [show h*(x/(a*h))=x/a by field_simp [ha.ne',hh.ne']] at h2
  rw [h1,h2]
  ring

theorem product_integrable {s t : ℝ} (hs : 0<s) (ht : 0<t) :
    Integrable (fun x ↦ bump s x*bump t x) := by
  have hi : IntegrableOn (fun _ : ℝ ↦ s/2*(t/2)) (Icc (-s) s) volume := integrableOn_const measure_Icc_lt_top.ne
  have hI := (integrable_indicator_iff measurableSet_Icc).mpr hi
  have hM : Continuous (fun x ↦ bump s x*bump t x) := (bump_continuous hs).mul (bump_continuous ht)
  apply hI.mono' hM.aestronglyMeasurable
  apply ae_of_all
  intro x
  rw [Real.norm_of_nonneg (mul_nonneg (bump_nonneg hs x) (bump_nonneg ht x))]
  by_cases hx : |x|≤s
  · rw [indicator_of_mem (abs_le.mp hx)]
    exact mul_le_mul (bump_le_half hs x) (bump_le_half ht x) (bump_nonneg ht x) (by positivity)
  · rw [indicator_of_notMem (fun h ↦ hx (abs_le.mpr h)),bump,if_neg hx,zero_mul]

noncomputable def cov (s t : ℝ) := (1/2)*(∫ x,bump s x*bump t x)

theorem cross_bump {s t : ℝ} (hs : 0<s) (ht : 0<t) :
    Tendsto (fun w : ℝ ↦ (∫ x,bump (w*s) x*bump (w*t) x ∂law)/w^3)
      (𝓝[>] 0) (𝓝 (cov s t)) := by
  have hp : Continuous (fun x : ℝ ↦ exp (-|x|)/2) := by fun_prop
  have H := LeftWindowCovariance.scaled_product _ (bump s) (bump t) hp (bump_continuous hs)
    (bump_continuous ht) (bump_nonneg hs) (bump_nonneg ht) (M:=1/2) (by norm_num)
    (fun x ↦ by rw [abs_of_nonneg (by positivity)]; exact div_le_div_of_nonneg_right (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _))) (by norm_num))
    (product_integrable hs ht)
  simp only [abs_zero,neg_zero,exp_zero] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw
  have hw' : 0<w := hw
  rw [law_integral]
  congr 1
  apply integral_congr_ae
  exact ae_of_all _ fun x ↦ by
    change exp (-|x|)/2*(w*bump s (x/w))*(w*bump t (x/w))=exp (-|x|)/2*(bump (w*s) x*bump (w*t) x)
    rw [bump_scale hw' hs,bump_scale hw' ht]
    ring

theorem mean_scaled {s : ℝ} (hs : 0<s) :
    Tendsto (fun w : ℝ ↦ (∫ x,bump (w*s) x ∂law)/w^2) (𝓝[>] 0) (𝓝 (s^2/6)) := by
  have hw : Tendsto (fun w : ℝ ↦ w*s) (𝓝[>] 0) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]
    refine ⟨by simpa using (tendsto_id.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds)).mul_const s,?_⟩
    filter_upwards [self_mem_nhdsWithin] with w hw
    exact mul_pos hw hs
  have H := (moment_limit (by norm_num : 0<1)).comp hw |>.const_mul (s^2)
  norm_num at H
  have he : s^2*(1/6)=s^2/6 := by ring
  rw [he] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw'
  have hw0 : 0<w := hw'
  try dsimp [Function.comp_def]
  field_simp [hw0.ne',hs.ne']

theorem correction_scaled_mul {s : ℝ} (hs : 0<s) :
    Tendsto (fun w : ℝ ↦ correction (w*s)/w^2) (𝓝[>] 0) (𝓝 (s^2/6)) := by
  have hw : Tendsto (fun w : ℝ ↦ w*s) (𝓝[>] 0) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]
    refine ⟨by simpa using (tendsto_id.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds)).mul_const s,?_⟩
    filter_upwards [self_mem_nhdsWithin] with w hw
    exact mul_pos hw hs
  have H := (correction_scaled.comp hw).const_mul (s^2)
  rw [show s^2*(1/6)=s^2/6 by ring] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with w hw'
  have hw0 : 0<w := hw'
  dsimp [Function.comp_def]
  field_simp [hw0.ne',hs.ne']

theorem cross_contrast {s t : ℝ} (hs : 0<s) (ht : 0<t) :
    Tendsto (fun w : ℝ ↦ (∫ x,contrast (w*s) x*contrast (w*t) x ∂law)/w^3)
      (𝓝[>] 0) (𝓝 (cov s t)) := by
  letI := LeftHuberLaplaceMoments.probability
  exact LeftWindowCovariance.normalized_cross
    (fun w ↦ bump (w*s)) (fun w ↦ bump (w*t)) (fun w ↦ correction (w*s)) (fun w ↦ correction (w*t))
    (fun w hw ↦ bump_memLp (mul_pos hw hs)) (fun w hw ↦ bump_memLp (mul_pos hw ht))
    (mean_scaled hs) (mean_scaled ht) (correction_scaled_mul hs) (correction_scaled_mul ht) (cross_bump hs ht)

variable {Ω ι : Type*} [MeasurableSpace Ω] [Fintype ι] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Nondegenerate finite-dimensional projections of the actual
fixed-nuisance shrinking-core likelihood contrasts. The widths use
a common n^{-1/3} scale and their Gaussian noises are correlated. -/
theorem finite_projection (w : ℕ→ℝ) (hw : ∀ n,0<w n) (hw0 : Tendsto w atTop (𝓝 0))
    (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*(w n)^3) atTop (𝓝 1))
    (s a : ι→ℝ) (hs : ∀ i,0<s i) {I : ℝ} (hI : 0<I)
    (hIC : I=∑ i,∑ j,a i*a j*cov (s i) (s j)) (sample : IIDSample P law) :
    TendstoInDistribution (fun n ω ↦ ∑ j,a j*(∑ i∈Finset.range n,contrast (w n*s j) (sample.obs i ω)))
      atTop (fun z : ℝ ↦ z-(∑ j,a j*cov (s j) (s j))/2) (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
  letI := LeftHuberLaplaceMoments.probability
  have hw' : Tendsto w atTop (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hw0,Eventually.of_forall hw⟩
  let D (n : ℕ) (i : ι) := contrast (w n*s i)
  have hm (n : ℕ) (i : ι) : Measurable (D n i) := (bump_continuous (mul_pos (hw n) (hs i))).measurable.const_sub _
  have hb (n : ℕ) (i : ι) (x : ℝ) : |D n i x|≤w n*s i := by
    have H := correction_bounds (mul_pos (hw n) (hs i))
    change |correction (w n*s i)-bump (w n*s i) x|≤_
    apply abs_le.mpr
    constructor <;> linarith [bump_nonneg (mul_pos (hw n) (hs i)) x,bump_le_half (mul_pos (hw n) (hs i)) x,H.1,H.2]
  have h2 (n : ℕ) (i : ι) : MemLp (D n i) 2 law := MemLp.of_bound (hm n i).aestronglyMeasurable _
    (ae_of_all _ fun x ↦ by simpa [Real.norm_eq_abs] using hb n i x)
  have hC (i j : ι) : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n i x*D n j x ∂law) atTop (𝓝 (cov (s i) (s j))) := by
    have H := hscale.mul ((cross_contrast (hs i) (hs j)).comp hw')
    rw [one_mul] at H
    apply H.congr
    intro n
    dsimp [Function.comp_def,D]
    field_simp [(hw n).ne']
  let B (n : ℕ) := w n*(∑ i,s i)
  have hB : Tendsto B atTop (𝓝 0) := by simpa [B] using hw0.mul_const (∑ i,s i)
  have hBb : ∀ᶠ n in atTop,∀ i x,|D n i x|≤B n := Eventually.of_forall fun n i x ↦
    (hb n i x).trans (mul_le_mul_of_nonneg_left (Finset.single_le_sum (fun j _ ↦ (hs j).le) (Finset.mem_univ i)) (hw n).le)
  exact Cusp.finite_projection_gaussian sample D hm h2 (fun i j ↦ cov (s i) (s j)) hC B hB hBb
    (fun n i ↦ normalized (mul_pos (hw n) (hs i))) a hI hIC

#print axioms finite_projection
end Asymptotics.LeftHuberLaplaceFDD
