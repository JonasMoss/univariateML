module

public import Asymptotics.Families.GB2CubicFit
public import Asymptotics.Families.GB2CubicZoom
public import Asymptotics.Basic.Decorrelation
import Asymptotics.Families.RateupGlobalWindows
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic

set_option linter.style.header false

/-! # Positive, unique maximizers on a Gaussian likelihood window

Use a coordinate in which the variance is cubic. Regression on
the terminal value gives uniqueness for any continuous drift.
Decorrelation at shrinking scales gives positive gains arbitrarily
close to the origin under the likelihood drift.

## Deviations

This result assumes a continuous path law with the given Gaussian
marginals. It concerns compact windows containing zero.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.CubicGaussian
open RateupArgmaxUnique
open GB2Cubic (Window Paths width lo hi width_bounds width_lo width_hi width_strict
  width_continuous best best_max best_measurable outcome outcome_continuous
  radius radius_pos radius_limit near width_near)
noncomputable section

structure Conditions (T j : ℝ) (C : Window → Window → ℝ) : Prop where
  psd : ∀ I : Finset Window, (Matrix.of (fun s t : I ↦ C s t)).PosSemidef
  left : ∀ s, C s lo = 0
  zero : C lo hi = 0
  diag : ∀ s, C s s = j * width T s ^ 3
  cont : Continuous (fun s ↦ C s hi)
  strict : StrictMono (fun s ↦ C s hi)
  vanish : ∀ s, Tendsto (fun n ↦ (radius n ^ 3)⁻¹ * C s (near n)) atTop (𝓝 0)

def Marginals (C : Window → Window → ℝ) (Q : Measure Paths) :=
  ∀ I : Finset Window, Q.map (fun f : Paths ↦ I.restrict (f : Window → ℝ)) =
    RateupGaussianProcess.gaussianMarginal C I

def penalty (T j : ℝ) : Paths :=
  ⟨fun s ↦ -j / 2 * width T s ^ 3, ((width_continuous T).pow 3).const_mul _⟩

variable {T j : ℝ} {C : Window → Window → ℝ} {Q : Measure Paths} [IsProbabilityMeasure Q]

theorem unique (H : Conditions T j C) (hm : Marginals C Q)
    (hT : 0 < T) (hj : 0 < j) (d : Paths) :
    ∀ᵐ f ∂Q, ∀ s t : Window, IsMaxOn (f+d : Paths) univ s →
      IsMaxOn (f+d : Paths) univ t → s = t := by
  obtain ⟨hG,hC⟩ := gaussian_marginals_process Q _ H.psd hm
  let J := j * T^3
  have hJ : 0 < J := mul_pos hj (pow_pos hT _)
  have h0 (s) : C s lo = 0 := H.left s
  have hv : Var[fun f : Paths ↦ f hi - f lo;Q] = J := by
    rw [← covariance_self (by fun_prop : AEMeasurable (fun f : Paths ↦ f hi - f lo) Q)]
    have hh := covariance_sub_sub (hG.hasGaussianLaw_eval hi).memLp_two
      (hG.hasGaussianLaw_eval lo).memLp_two (hG.hasGaussianLaw_eval hi).memLp_two
      (hG.hasGaussianLaw_eval lo).memLp_two
    simp only [Pi.sub_def] at hh
    rw [hh,hC,hC,hC,hC,h0,h0]
    rw [H.zero,sub_zero,sub_zero,add_zero,H.diag,width_hi]
  let g : Paths := ⟨fun s ↦ C s hi / J,H.cont.div_const J⟩
  have hg : StrictMono g := fun s t h ↦
    (div_lt_div_iff_of_pos_right hJ).mpr (H.strict h)
  apply gaussian_tilt_unique Q hG lo hi g d hg.injective (hv.symm ▸ hJ)
  intro s
  rw [covariance_fun_sub_right (hG.hasGaussianLaw_eval s).memLp_two
    (hG.hasGaussianLaw_eval hi).memLp_two (hG.hasGaussianLaw_eval lo).memLp_two,
    hC,hC,h0,sub_zero,hv]
  exact (div_mul_cancel₀ _ hJ.ne').symm

private def zoom (n : ℕ) (f : Paths) := (radius n ^ 3)⁻¹ * f (near n)

theorem gain_near_zero (H : Conditions T j C) (hm : Marginals C Q)
    (hT : 0 < T) (hj : 0 < j) :
    ∀ᵐ f ∂Q, ∀ ε : ℝ, 0 < ε → ∃ s : Window, width T s ∈ Ioo 0 ε ∧
      0 < (f + penalty T j : Paths) s := by
  obtain ⟨hG,hC⟩ := gaussian_marginals_process Q _ H.psd hm
  have hμ := RateupGlobalWindows.centered_eval_mean Q _ hm
  let V := j * T^3
  have hv : 0 < V := mul_pos (hj) (pow_pos hT _)
  have hz (n) : HasGaussianLaw (zoom n) Q :=
    (hG.hasGaussianLaw_eval (near n)).fun_smul _
  have hmz (n) : (∫ f, zoom n f ∂Q) = 0 := by
    unfold zoom
    rw [integral_const_mul,hμ,mul_zero]
  have hvz (n) : Var[zoom n;Q] = V := by
    unfold zoom
    rw [variance_const_mul,← covariance_self (continuous_eval_const _).measurable.aemeasurable,
      hC,H.diag,width_near]
    have hp := radius_pos n
    unfold V
    field_simp
  have hl (n) : HasLaw (zoom n) (gaussianReal 0 V.toNNReal) Q := by
    refine ⟨(hz n).aemeasurable,?_⟩
    rw [(hz n).map_eq_gaussianReal,hmz,hvz]
  have hs (n) : (∫ f, zoom n f ^ 2 ∂Q) = V := by
    rw [← variance_of_integral_eq_zero (hz n).aemeasurable (hmz n),hvz]
  have hc (i) : Tendsto (fun n ↦ ∫ f, zoom i f * zoom n f ∂Q) atTop (𝓝 0) := by
    have h := (H.vanish (near i)).const_mul ((radius i ^ 3)⁻¹)
    rw [mul_zero] at h
    apply h.congr
    intro n
    rw [← hC]
    simp only [ProbabilityTheory.covariance,hμ,sub_zero,zoom,
      mul_assoc,mul_left_comm _ (radius n ^ 3)⁻¹,integral_const_mul]
  let _ : NullSingletonClass (gaussianReal 0 V.toNNReal) :=
    nullSingletonClass_gaussianReal (Real.toNNReal_pos.mpr hv).ne'
  have hr : Tendsto (fun n ↦ V/2 * radius n ^ 3) atTop (𝓝 0) := by
    simpa using (radius_limit.pow 3).const_mul (V/2)
  have hx := Decorrelation.crosses_frequently (measure_singleton 0)
    (fun n ↦ (continuous_eval_const (near n)).measurable.const_mul ((radius n ^ 3)⁻¹))
    hl (fun n ↦ (hz n).memLp_two) hv hs hc hr
  filter_upwards [hx] with f hf
  intro ε hε
  have ht : Tendsto (fun n ↦ T * radius n ^ 2) atTop (𝓝 0) := by
    simpa using (radius_limit.pow 2).const_mul T
  obtain ⟨n, hn, he⟩ := (hf.and_eventually (ht.eventually (gt_mem_nhds hε))).exists
  refine ⟨near n, ?_, ?_⟩
  · rw [width_near]
    exact ⟨mul_pos hT (pow_pos (radius_pos n) _), he⟩
  change V/2 * radius n ^ 3 < (radius n ^ 3)⁻¹ * f (near n) at hn
  rw [← div_eq_inv_mul,lt_div_iff₀ (pow_pos (radius_pos n) 3)] at hn
  simp only [ContinuousMap.add_apply,penalty,ContinuousMap.coe_mk,width_near]
  unfold V at hn
  linarith only [hn]

theorem positive (H : Conditions T j C) (hm : Marginals C Q) (hT : 0 < T) (hj : 0 < j) :
    ∀ᵐ f ∂Q, let g := f + penalty T j
      0 < width T (best g) ∧ 0 < g (best g) := by
  obtain ⟨hG,hC⟩ := gaussian_marginals_process Q _ H.psd hm
  have hv : Var[fun f : Paths ↦ f lo;Q] = 0 := by
    rw [← covariance_self (continuous_eval_const _).measurable.aemeasurable,hC,H.left]
  have he := ae_eq_integral_of_variance_eq_zero (hG.hasGaussianLaw_eval lo).memLp_two hv
  rw [RateupGlobalWindows.centered_eval_mean Q _ hm lo] at he
  filter_upwards [he,gain_near_zero H hm hT hj] with f hf hg
  obtain ⟨t,_,ht⟩ := hg T hT
  let g := f + penalty T j
  have hx : 0 < g (best g) := ht.trans_le (best_max g (mem_univ t))
  refine ⟨(width_bounds hT (best g)).1.lt_of_ne ?_,hx⟩
  intro hw
  have hl := (width_strict hT).injective ((width_lo T).trans hw)
  rw [← hl] at hx
  change f lo = 0 at hf
  simp [g,penalty,hf] at hx

def solution (T j : ℝ) (f : Paths) :=
  outcome T (f + penalty T j) (best (f + penalty T j))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Transfer the compact winner law to any likelihood path with the
same drifted Gaussian limit, including a profiled path. -/
theorem report_of_path_limit (H : Conditions T j C) (hj : 0 < j) (hT : 0 < T)
    {Q : ProbabilityMeasure Paths} (hm : Marginals C Q) {L : ℕ → Ω → Paths}
    (hL : TendstoInDistribution L atTop (fun f : Paths ↦ f + penalty T j)
      (fun _ ↦ P) (Q : Measure Paths)) :
      (∀ n, AEMeasurable (fun ω ↦ best (L n ω)) P) ∧
      ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
        Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
        TendstoInDistribution (fun n ω ↦ outcome T (L n ω) (a n ω)) atTop
          (solution T j) (fun _ ↦ P) (Q : Measure Paths) := by
  refine ⟨fun n ↦ best_measurable.comp_aemeasurable (hL.forall_aemeasurable n), ?_⟩
  intro a ha hmax
  have hdiag := hL.continuous_comp (g := fun f ↦ (f,f)) (continuous_id.prodMk continuous_id)
  apply compact_winner_report (outcome_continuous T) hdiag
  · exact fun n ↦ (outcome_continuous T).measurable.comp_aemeasurable
      ((hL.forall_aemeasurable n).prodMk (ha n))
  · exact (outcome_continuous T).measurable.comp_aemeasurable
      (hL.aemeasurable_limit.prodMk (best_measurable.comp_aemeasurable hL.aemeasurable_limit))
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    exact fun ω h hwin ↦ h ⟨a n ω,hwin,rfl⟩
  · filter_upwards [unique H hm hT hj (penalty T j)] with f hf t ht
    rw [hf _ _ ht (best_max _)]
    rfl

end
end Asymptotics.CubicGaussian
end
