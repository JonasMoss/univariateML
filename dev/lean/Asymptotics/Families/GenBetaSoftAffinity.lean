module

public import Asymptotics.Families.GenBetaSoftRecover
import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # Affinity at a shifted exponential truth

The trial may put mass below the lower endpoint of the true support.
The squared error of the root likelihood ratio and this missing mass
together equal twice the affinity deficit. Near-unit affinity therefore
forces both to vanish, and yields a subsequence with convergent log
densities almost everywhere above the endpoint.

## Deviations

The shift and exponential rate are strictly positive. Trial parameters
range over the entire finite positive chart.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real TauCeti.Probability
open scoped ENNReal
namespace Asymptotics.GenBetaSoft
noncomputable section

open GenBetaPowerLocal (V positiveDomain)
open GenBetaSuperunitShape (physicalLog physicalLog_measurable physical_integrable)

variable {c r : ℝ} {v : V}
local notation "μ" => expMeasure r

def ratio (c r : ℝ) (v : V) (x : ℝ) :=
  exp ((physicalLog v (c + x) - (log r - r * x)) / 2)

theorem ratio_measurable (c r : ℝ) (v : V) : Measurable (ratio c r v) := by
  unfold ratio
  have := physicalLog_measurable v
  fun_prop

theorem ratio_square (c : ℝ) (hr : 0 < r) (v : V) :
    (∫ x, ratio c r v x ^ 2 ∂μ) = ∫ y in Ioi c, exp (physicalLog v y) := by
  have ht := (measurePreserving_add_left volume c).setIntegral_preimage_emb
    (Homeomorph.addLeft c).measurableEmbedding (fun y ↦ exp (physicalLog v y)) (Ioi c)
  have hs : (fun x ↦ c + x) ⁻¹' Ioi c = Ioi 0 := by ext x; simp
  rw [hs] at ht
  rw [expMeasure, integral_gammaMeasure_eq_integral_Ioi one_pos hr, ← ht]
  apply setIntegral_congr_fun measurableSet_Ioi
  intro x _
  dsimp only
  simp only [Real.rpow_one, Real.Gamma_one, div_one, sub_self, Real.rpow_zero, mul_one,
    smul_eq_mul, ratio, ← exp_nat_mul]
  rw [show r * exp (-(r * x)) = exp (log r - r * x) by
    rw [sub_eq_add_neg, exp_add, exp_log hr], ← exp_add]
  congr 1
  push_cast
  ring

private theorem square_integrable (hc : 0 < c) (hr : 0 < r) (hv : v ∈ positiveDomain) :
    Integrable (fun x ↦ ratio c r v x ^ 2) μ := by
  have hi := (physical_integrable hv).1.mono_set (Ioi_subset_Ioi hc.le)
  have hp : 0 < ∫ y in Ioi c, exp (physicalLog v y) := by
    rw [setIntegral_pos_iff_support_of_nonneg_ae (ae_of_all _ fun x ↦ (exp_pos _).le) hi]
    simp [Function.support]
  rw [← ratio_square c hr v] at hp
  by_contra hn
  rw [integral_undef hn] at hp
  exact lt_irrefl _ hp

theorem ratio_integrable (hc : 0 < c) (hr : 0 < r) (hv : v ∈ positiveDomain) :
    Integrable (ratio c r v) μ := by
  let _ := isProbabilityMeasure_expMeasure hr
  exact ((memLp_two_iff_integrable_sq (ratio_measurable c r v).aestronglyMeasurable).mpr
    (square_integrable hc hr hv)).integrable (by norm_num)

private theorem mass_identity (hc : 0 < c) (hr : 0 < r) (hv : v ∈ positiveDomain) :
    (∫ x, ratio c r v x ^ 2 ∂μ) + (∫ y in Ioc 0 c, exp (physicalLog v y)) = 1 := by
  obtain ⟨hi, hm⟩ := physical_integrable hv
  rw [ratio_square c hr, add_comm, ← setIntegral_union, Ioc_union_Ioi_eq_Ioi hc.le, hm]
  · exact disjoint_left.mpr fun x hx hy ↦ not_lt.mpr hx.2 hy
  · exact measurableSet_Ioi
  · exact hi.mono_set fun _ hx ↦ hx.1
  · exact hi.mono_set (Ioi_subset_Ioi hc.le)

theorem affinity_deficit (hc : 0 < c) (hr : 0 < r) (hv : v ∈ positiveDomain) :
    Integrable (fun x ↦ (ratio c r v x - 1)^2) μ ∧
    (∫ x, (ratio c r v x - 1)^2 ∂μ) + (∫ y in Ioc 0 c, exp (physicalLog v y)) =
      2 * (1 - ∫ x, ratio c r v x ∂μ) := by
  let _ := isProbabilityMeasure_expMeasure hr
  have hi := square_integrable hc hr hv
  have hd := (ratio_integrable hc hr hv).const_mul 2
  have hsub : Integrable (fun x ↦ ratio c r v x ^ 2 - 2 * ratio c r v x) μ := hi.sub hd
  have h1 : Integrable (fun _ : ℝ ↦ (1 : ℝ)) μ := integrable_const 1
  simp_rw [sub_sq, mul_one, one_pow]
  refine ⟨hsub.add h1, ?_⟩
  rw [integral_add hsub h1, integral_sub hi hd, integral_const_mul, integral_const,
    probReal_univ, one_smul]
  linarith [mass_identity hc hr hv]

theorem log_subseq (hc : 0 < c) (hr : 0 < r) {w : ℕ → V}
    (hw : ∀ n, w n ∈ positiveDomain)
    (ha : ∀ n : ℕ, 1 - 1 / ((n : ℝ) + 1) < ∫ x, ratio c r (w n) x ∂μ) :
    ∃ f : ℕ → ℕ, (∀ᵐ x : ℝ ∂volume, 0 < x →
      Tendsto (fun n ↦ physicalLog (w (f n)) (c + x)) atTop (𝓝 (log r - r * x))) ∧
      Tendsto (fun n ↦ ∫ x in Ioc 0 c, exp (physicalLog (w (f n)) x)) atTop (𝓝 0) := by
  let D (n : ℕ) (x : ℝ) := (ratio c r (w n) x - 1)^2
  let M (n : ℕ) := ∫ x in Ioc 0 c, exp (physicalLog (w n) x)
  have hi (n : ℕ) : Integrable (D n) μ := (affinity_deficit hc hr (hw n)).1
  have hd (n : ℕ) : 0 ≤ ∫ x, D n x ∂μ := integral_nonneg fun x ↦ sq_nonneg _
  have hp (n : ℕ) : 0 ≤ M n := integral_nonneg fun x ↦ (exp_pos _).le
  have ht : Tendsto (fun n ↦ (∫ x, D n x ∂μ) + M n) atTop (𝓝 0) := by
    have hlim := (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).const_mul 2
    rw [mul_zero] at hlim
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim
      (fun n ↦ add_nonneg (hd n) (hp n)) ?_
    intro n
    exact (affinity_deficit hc hr (hw n)).2.trans_le (by linarith only [ha n])
  have ht₁ : Tendsto (fun n ↦ ∫ x, D n x ∂μ) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht hd
      (fun n ↦ le_add_of_nonneg_right (hp n))
  have ht₂ : Tendsto M atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht hp
      (fun n ↦ le_add_of_nonneg_left (hd n))
  have hm : TendstoInMeasure μ D atTop 0 := by
    apply tendstoInMeasure_of_tendsto_eLpNorm (p := 1) one_ne_zero
    have h := ENNReal.tendsto_ofReal ht₁
    rw [ENNReal.ofReal_zero] at h
    refine h.congr' (Eventually.of_forall fun n ↦ ?_)
    dsimp only
    rw [sub_zero, eLpNorm_one_eq_lintegral_eNorm (hi n).aestronglyMeasurable,
      ← ofReal_integral_norm_eq_lintegral_eNorm (hi n)]
    simp only [D, Real.norm_eq_abs, abs_of_nonneg (sq_nonneg (_ : ℝ))]
  obtain ⟨f, hmono, hf⟩ := hm.exists_seq_tendsto_ae
  have hg : Measurable (gammaPDF 1 r) := (measurable_gammaPDFReal _ _).ennreal_ofReal
  refine ⟨f, ?_, ht₂.comp hmono.tendsto_atTop⟩
  filter_upwards [(ae_withDensity_iff hg).mp hf] with x hx
  intro hx'
  have h := hx (ENNReal.ofReal_pos.mpr (gammaPDFReal_pos one_pos hr hx')).ne'
  have hr' : Tendsto (fun n ↦ ratio c r (w (f n)) x) atTop (𝓝 1) := by
    rw [tendsto_iff_dist_tendsto_zero]
    simpa only [D, Real.dist_eq, Pi.zero_apply, sqrt_zero, Real.sqrt_sq_eq_abs] using h.sqrt
  have hl := ((hr'.log one_ne_zero).const_mul 2).add_const (log r - r * x)
  rw [log_one, mul_zero, zero_add] at hl
  refine hl.congr' (Eventually.of_forall fun n ↦ ?_)
  rw [ratio, log_exp]
  ring

/-- Outside any prescribed large-power and near-rate region, all finite
trials lose a fixed amount of affinity. -/
theorem affinity_gap (hc : 0 < c) (hr : 0 < r) (A : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∃ η > 0, ∀ v ∈ positiveDomain, ¬ (A < v 0 ∧ |v 0 * v 1 - r| < ε) →
      (∫ x, ratio c r v x ∂μ) ≤ 1 - η := by
  by_contra! hn
  choose w hw hout ha using fun n : ℕ ↦ hn (1 / ((n : ℝ) + 1)) (by positivity)
  obtain ⟨f, hf, hm⟩ := log_subseq hc hr hw ha
  obtain ⟨hp, ht⟩ := recover_ae hc hr (v := w ∘ f) (fun n ↦ hw (f n)) hf hm
  obtain ⟨n, hpow, hrate⟩ := ((hp.eventually (eventually_gt_atTop A)).and
    (ht.eventually (Metric.ball_mem_nhds r he))).exists
  apply not_lt_of_ge (hout (f n) hpow)
  simpa [Metric.mem_ball, Real.dist_eq] using hrate

end
end Asymptotics.GenBetaSoft
end
