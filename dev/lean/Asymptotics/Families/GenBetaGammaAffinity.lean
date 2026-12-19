module

public import Asymptotics.Families.GenBetaGammaRecover
import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # Affinity of finite generalized beta trials at gamma truth

When affinity tends to one, the squared error of the square-root
likelihood ratio tends to zero in mean. Along a subsequence the log
densities then converge at almost every positive argument.

## Deviations

This comparison concerns positive finite trial triples. The gamma
log density is used on the positive half-line. A uniform gap away
from truth requires the true shape to differ from one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real TauCeti.Probability
open scoped ENNReal
namespace Asymptotics.GenBetaGamma
noncomputable section

open GenBetaPowerLocal (positiveDomain)
open GenBetaMoving (logKernel)
open GenBetaGammaScore (V)
variable {q r : ℝ} {v : V}
local notation "μ" => gammaMeasure q r

def ratio (q r : ℝ) (v : V) :=
  (Ioi 0).indicator (fun x ↦ exp ((logKernel v x - log (gammaPDFReal q r x)) / 2))

theorem ratio_measurable (q r : ℝ) (v : V) : Measurable (ratio q r v) := by
  unfold ratio logKernel
  apply Measurable.indicator _ measurableSet_Ioi
  have := measurable_gammaPDFReal q r
  fun_prop

theorem ratio_square (hq : 0 < q) (hr : 0 < r) (hv : v ∈ positiveDomain) :
    (∫ x, ratio q r v x ^ 2 ∂μ) = 1 := by
  refine Eq.trans ?_ (GenBetaSuperunitShape.physical_integrable hv).2
  rw [integral_gammaMeasure_eq_integral_Ioi hq hr]
  apply setIntegral_congr_fun measurableSet_Ioi
  intro x hx
  have hx' : 0 < x := hx
  have he := GenBetaMoving.density_eq_kernel (p := v) hx'
  rw [sub_zero, GenBetaSuperunitShape.density_eq v hx'] at he
  dsimp only
  rw [smul_eq_mul, ← gammaPDFReal_of_nonneg hx'.le, he,
    ratio, indicator_of_mem hx, ← exp_nat_mul]
  conv_lhs => lhs; rw [← exp_log (gammaPDFReal_pos hq hr hx')]
  rw [← exp_add]
  congr 1
  push_cast
  ring

private theorem square_integrable (hq : 0 < q) (hr : 0 < r) (hv : v ∈ positiveDomain) :
    Integrable (fun x ↦ ratio q r v x ^ 2) μ := by
  by_contra hi
  have he := ratio_square hq hr hv
  rw [integral_undef hi] at he
  exact zero_ne_one he

theorem ratio_integrable (hq : 0 < q) (hr : 0 < r) (hv : v ∈ positiveDomain) :
    Integrable (ratio q r v) μ := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  exact ((memLp_two_iff_integrable_sq (ratio_measurable q r v).aestronglyMeasurable).mpr
    (square_integrable hq hr hv)).integrable (by norm_num)

private theorem error_integral (hq : 0 < q) (hr : 0 < r) (hv : v ∈ positiveDomain) :
    Integrable (fun x ↦ (ratio q r v x - 1)^2) μ ∧
    (∫ x, (ratio q r v x - 1)^2 ∂μ) = 2 * (1 - ∫ x, ratio q r v x ∂μ) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have hi := square_integrable hq hr hv
  have hd := (ratio_integrable hq hr hv).const_mul 2
  have hsub : Integrable (fun x ↦ ratio q r v x ^ 2 - 2 * ratio q r v x) μ := hi.sub hd
  have h1 : Integrable (fun _ : ℝ ↦ (1 : ℝ)) μ := integrable_const 1
  simp_rw [sub_sq, mul_one, one_pow]
  refine ⟨hsub.add h1, ?_⟩
  rw [integral_add hsub h1, integral_sub hi hd, integral_const_mul, integral_const,
    probReal_univ, one_smul, ratio_square hq hr hv]
  ring

/-- Near-unit affinity forces a subsequence of log kernels to agree in
the limit with the gamma log density at almost every positive point. -/
theorem log_subseq (hq : 0 < q) (hr : 0 < r) {w : ℕ → V}
    (hw : ∀ n, w n ∈ positiveDomain)
    (ha : ∀ n : ℕ, 1 - 1 / ((n : ℝ) + 1) < ∫ x, ratio q r (w n) x ∂μ) :
    ∃ f : ℕ → ℕ, ∀ᵐ x : ℝ ∂volume, 0 < x →
      Tendsto (fun n ↦ logKernel (w (f n)) x) atTop (𝓝 (log (gammaPDFReal q r x))) := by
  let D (n : ℕ) (x : ℝ) := (ratio q r (w n) x - 1)^2
  have hi (n : ℕ) : Integrable (D n) μ := (error_integral hq hr (hw n)).1
  have ht : Tendsto (fun n ↦ ∫ x, D n x ∂μ) atTop (𝓝 0) := by
    have hlim := (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).const_mul 2
    rw [mul_zero] at hlim
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim
      (fun n ↦ integral_nonneg (fun x ↦ sq_nonneg _)) ?_
    intro n
    exact (error_integral hq hr (hw n)).2.trans_le (by linarith only [ha n])
  have hm : TendstoInMeasure μ D atTop 0 := by
    apply tendstoInMeasure_of_tendsto_eLpNorm (p := 1) one_ne_zero
    have h := ENNReal.tendsto_ofReal ht
    rw [ENNReal.ofReal_zero] at h
    refine h.congr' (Eventually.of_forall fun n ↦ ?_)
    dsimp only
    rw [sub_zero, eLpNorm_one_eq_lintegral_eNorm (hi n).aestronglyMeasurable,
      ← ofReal_integral_norm_eq_lintegral_eNorm (hi n)]
    simp only [D, Real.norm_eq_abs, abs_of_nonneg (sq_nonneg (_ : ℝ))]
  obtain ⟨f, _, hf⟩ := hm.exists_seq_tendsto_ae
  have hp : Measurable (gammaPDF q r) := (measurable_gammaPDFReal _ _).ennreal_ofReal
  refine ⟨f, ?_⟩
  filter_upwards [(ae_withDensity_iff hp).mp hf] with x hx
  intro hx'
  have h := hx (ENNReal.ofReal_pos.mpr (gammaPDFReal_pos hq hr hx')).ne'
  have hr' : Tendsto (fun n ↦ ratio q r (w (f n)) x) atTop (𝓝 1) := by
    rw [tendsto_iff_dist_tendsto_zero]
    simpa only [D, Real.dist_eq, Pi.zero_apply, sqrt_zero, Real.sqrt_sq_eq_abs] using h.sqrt
  have hg := ((hr'.log one_ne_zero).const_mul 2).add_const (log (gammaPDFReal q r x))
  rw [log_one, mul_zero, zero_add] at hg
  refine hg.congr' (Eventually.of_forall fun n ↦ ?_)
  rw [ratio, indicator_of_mem (mem_Ioi.mpr hx'), log_exp]
  ring

/-- Uniform Hellinger separation off any neighborhood of the gamma face
in adjusted rate, upper shape and squared power. -/
theorem affinity_gap (hq : 0 < q) (hr : 0 < r) (h1 : q ≠ 1) {U : Set V} (hU : U ∈ 𝓝 0) :
    ∃ η > 0, ∀ v ∈ positiveDomain, fromFinite q r v ∉ U →
      (∫ x, ratio q r v x ∂μ) ≤ 1 - η := by
  by_contra! hn
  choose w hw hout ha using fun n : ℕ ↦ hn (1 / ((n : ℝ) + 1)) (by positivity)
  obtain ⟨f, hf⟩ := log_subseq hq hr hw ha
  have ht := recover_ae hq hr h1 (v := w ∘ f) (fun n ↦ hw (f n)) hf
  obtain ⟨n, hn⟩ := (ht.eventually hU).exists
  exact hout (f n) hn

end
end Asymptotics.GenBetaGamma
end
