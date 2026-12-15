module

public import Asymptotics.Families.GenBetaJointIdentify

set_option linter.style.header false

/-!
# Affinity and pointwise recovery of a moving beta density

The square root likelihood ratio vanishes outside the trial support.
Its second moment under the true law is bounded by one even if the
trial law puts mass outside the true support. As affinity approaches
one, a subsequence gives convergence of log densities at every positive
integer translate of a common point in the true support. Five of these
values recover the parameters, yielding a uniform affinity gap.

## Deviations

The data are negative log observations, shifted so the true threshold
equals zero. The trial threshold is unrestricted. The moving-edge shape
is fixed above one for the parameter separation theorem.
-/

public section

open Set Filter Topology MeasureTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaJointAffinity

open GenBetaPowerLocal GenBetaMoving

variable {p v : V}

@[expose] noncomputable def ratio (p : V) (u : ℝ) (v : V) :=
  (Ioi u).indicator (fun x ↦ exp ((logKernel v (x - u) - logKernel p x) / 2))

theorem ratio_measurable (p : V) (u : ℝ) (v : V) : Measurable (ratio p u v) := by
  unfold ratio logKernel
  apply Measurable.indicator _ measurableSet_Ioi
  fun_prop

private theorem square_bound (p : V) (u : ℝ) (v : V) (x : ℝ) :
    density 0 p x * ratio p u v x ^ 2 ≤ density u v x := by
  by_cases hx : 0 < x
  · by_cases hu : u < x
    · rw [density_eq_kernel hx, density_eq_kernel hu, sub_zero,
        ratio, indicator_of_mem (mem_Ioi.mpr hu), ← exp_nat_mul, ← exp_add]
      apply le_of_eq
      congr 1
      push_cast
      ring
    · rw [ratio, indicator_of_notMem (mt mem_Ioi.mp hu), zero_pow (by decide), mul_zero]
      exact density_nonneg u v x
  · rw [density, ite_eq_right hx, zero_mul]
    exact density_nonneg u v x

private theorem square_integral (hp : p ∈ positiveDomain) (hv : v ∈ positiveDomain) (u : ℝ) :
    Integrable (fun x ↦ ratio p u v x ^ 2) (physicalLaw 0 p) ∧
    (∫ x, ratio p u v x ^ 2 ∂physicalLaw 0 p) ≤ 1 := by
  have hm := (density_measurable hp 0).ennreal_ofReal
  have hf : ∀ᵐ x ∂volume, ENNReal.ofReal (density 0 p x) < ∞ :=
    ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  have h : Integrable (fun x ↦ density 0 p x * ratio p u v x ^ 2) := by
    refine (density_integrable hv u).1.mono'
      ((density_measurable hp 0).mul ((ratio_measurable p u v).pow_const 2)).aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (density_nonneg 0 p x) (sq_nonneg _))]
      exact square_bound p u v x
  constructor
  · rw [physicalLaw, integrable_withDensity_iff_integrable_smul' hm hf]
    simpa only [ENNReal.toReal_ofReal (density_nonneg _ _ _), smul_eq_mul] using h
  · rw [physicalLaw, integral_withDensity_eq_integral_toReal_smul hm hf]
    simp only [ENNReal.toReal_ofReal (density_nonneg _ _ _), smul_eq_mul]
    exact (integral_mono h (density_integrable hv u).1 (square_bound p u v)).trans_eq
      (density_integrable hv u).2

theorem ratio_integrable (hp : p ∈ positiveDomain) (hv : v ∈ positiveDomain) (u : ℝ) :
    Integrable (ratio p u v) (physicalLaw 0 p) := by
  let := physicalLaw_probability hp 0
  refine ((square_integral hp hv u).1.add (integrable_const 1)).mono'
    (ratio_measurable p u v).aestronglyMeasurable ?_
  apply ae_of_all
  intro x
  change ‖ratio p u v x‖ ≤ ratio p u v x ^ 2 + 1
  rw [Real.norm_eq_abs, abs_le]
  constructor <;> nlinarith [sq_nonneg (ratio p u v x - 1), sq_nonneg (ratio p u v x + 1)]

private theorem error_bound (hp : p ∈ positiveDomain) (hv : v ∈ positiveDomain) (u : ℝ) :
    let ν := physicalLaw 0 p
    let R := ratio p u v
    Integrable (fun x ↦ (R x - 1)^2) ν ∧
    (∫ x, (R x - 1)^2 ∂ν) ≤ 2 * (1 - ∫ x, R x ∂ν) := by
  let := physicalLaw_probability hp 0
  dsimp only
  obtain ⟨hi, hb⟩ := square_integral hp hv u
  have hr := (ratio_integrable hp hv u).const_mul 2
  have h1 : Integrable (fun _ : ℝ ↦ (1 : ℝ)) (physicalLaw 0 p) := integrable_const 1
  simp_rw [sub_sq, mul_one, one_pow]
  constructor
  · exact (hi.sub hr).add h1
  · have hsub : Integrable (fun x ↦ ratio p u v x ^ 2 - 2 * ratio p u v x)
        (physicalLaw 0 p) := hi.sub hr
    rw [integral_add hsub h1, integral_sub hi hr, integral_const_mul, integral_const]
    simp only [probReal_univ, one_smul]
    linarith

private theorem ratio_subseq (hp : p ∈ positiveDomain) (u : ℕ → ℝ) (v : ℕ → V)
    (hv : ∀ n, v n ∈ positiveDomain)
    (ha : ∀ n : ℕ, 1 - 1 / ((n : ℝ) + 1) < ∫ x, ratio p (u n) (v n) x ∂physicalLaw 0 p) :
    ∃ f : ℕ → ℕ, ∀ᵐ x ∂physicalLaw 0 p,
      Tendsto (fun n ↦ ratio p (u (f n)) (v (f n)) x) atTop (𝓝 1) := by
  let ν := physicalLaw 0 p
  let D (n : ℕ) (x : ℝ) := (ratio p (u n) (v n) x - 1)^2
  have hi (n : ℕ) : Integrable (D n) ν := (error_bound hp (hv n) (u n)).1
  have ht : Tendsto (fun n ↦ ∫ x, D n x ∂ν) atTop (𝓝 0) := by
    have hlim := (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).const_mul 2
    rw [mul_zero] at hlim
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim
      (fun n ↦ integral_nonneg (fun x ↦ sq_nonneg _)) ?_
    intro n
    exact (error_bound hp (hv n) (u n)).2.trans (by linarith only [ha n])
  have hm : TendstoInMeasure ν D atTop 0 := by
    apply tendstoInMeasure_of_tendsto_eLpNorm (p := 1) one_ne_zero
    have h := ENNReal.tendsto_ofReal ht
    rw [ENNReal.ofReal_zero] at h
    refine h.congr' (Eventually.of_forall fun n ↦ ?_)
    dsimp only
    rw [sub_zero, eLpNorm_one_eq_lintegral_eNorm (hi n).aestronglyMeasurable,
      ← ofReal_integral_norm_eq_lintegral_eNorm (hi n)]
    simp only [D, Real.norm_eq_abs, abs_of_nonneg (sq_nonneg (_ : ℝ))]
  obtain ⟨f, _, hf⟩ := hm.exists_seq_tendsto_ae
  refine ⟨f, ?_⟩
  filter_upwards [hf] with x hx
  rw [tendsto_iff_dist_tendsto_zero]
  simpa only [D, Real.dist_eq, Pi.zero_apply, sqrt_zero, Real.sqrt_sq_eq_abs] using hx.sqrt

private theorem ratio_to_log {u : ℕ → ℝ} {v : ℕ → V} {x : ℝ}
    (h : Tendsto (fun n ↦ ratio p (u n) (v n) x) atTop (𝓝 1)) :
    (∀ᶠ n in atTop, u n < x) ∧
    Tendsto (fun n ↦ logKernel (v n) (x - u n)) atTop (𝓝 (logKernel p x)) := by
  have hu : ∀ᶠ n in atTop, u n < x := by
    filter_upwards [h.eventually (Ioi_mem_nhds zero_lt_one)] with n hn
    by_contra h'
    rw [ratio, indicator_of_notMem (mt mem_Ioi.mp h')] at hn
    exact (lt_irrefl (0 : ℝ)) hn
  refine ⟨hu, ?_⟩
  have ht := ((h.log one_ne_zero).const_mul 2).add_const (logKernel p x)
  rw [log_one, mul_zero, zero_add] at ht
  apply ht.congr'
  filter_upwards [hu] with n hn
  rw [ratio, indicator_of_mem (mem_Ioi.mpr hn), log_exp]
  ring

/-- One countable intersection gives convergence on an entire positive lattice. -/
theorem lattice_subseq (hp : p ∈ positiveDomain) (u : ℕ → ℝ) (v : ℕ → V)
    (hv : ∀ n, v n ∈ positiveDomain)
    (ha : ∀ n : ℕ, 1 - 1 / ((n : ℝ) + 1) < ∫ x, ratio p (u n) (v n) x ∂physicalLaw 0 p) :
    ∃ (f : ℕ → ℕ) (x : ℝ), 0 < x ∧ (∀ᶠ n in atTop, u (f n) < x) ∧
      ∀ i : ℕ, Tendsto (fun n ↦ logKernel (v (f n)) (x + i - u (f n))) atTop
        (𝓝 (logKernel p (x + i))) := by
  let := physicalLaw_probability hp 0
  obtain ⟨f, hf⟩ := ratio_subseq hp u v hv ha
  let good (x : ℝ) := Tendsto (fun n ↦ ratio p (u (f n)) (v (f n)) x) atTop (𝓝 1)
  have hm := (density_measurable hp 0).ennreal_ofReal
  have hg : ∀ᵐ x ∂volume, 0 < x → good x := by
    filter_upwards [(ae_withDensity_iff (μ := volume) hm).mp hf] with x hx
    exact fun h ↦ hx (ENNReal.ofReal_ne_zero_iff.mpr (density_pos p h))
  have h : ∀ᵐ x ∂physicalLaw 0 p, 0 < x ∧ ∀ i : ℕ, good (x + i) := by
    apply (ae_withDensity_iff (μ := volume) hm).mpr
    have ht : ∀ᵐ (x : ℝ) ∂volume, ∀ i : ℕ, 0 < x + i → good (x + i) :=
      ae_all_iff.mpr fun i ↦
        (measurePreserving_add_right volume (i : ℝ)).quasiMeasurePreserving.ae hg
    filter_upwards [ht] with x hx
    intro hpos
    have h0 : 0 < x := by
      by_contra hn
      simp [density, hn] at hpos
    exact ⟨h0, fun i ↦ hx i (by positivity)⟩
  obtain ⟨x, hx, hi⟩ := h.exists
  refine ⟨f, x, hx, ?_, fun i ↦ (ratio_to_log (hi i)).2⟩
  simpa using (ratio_to_log (hi 0)).1

/-- The affinity separates the truth uniformly from every external competing
fit, without compactness restrictions on the two free shapes or threshold. -/
theorem affinity_gap (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    {U : Set (ℝ × V)} (hU : U ∈ 𝓝 ((0 : ℝ), p)) :
    ∃ η > 0, ∀ (u : ℝ) (v : V), v ∈ positiveDomain → v 2 = p 2 → (u, v) ∉ U →
      (∫ x, ratio p u v x ∂physicalLaw 0 p) ≤ 1 - η := by
  by_contra! hn
  choose u v hv he hout ha using fun n : ℕ ↦ hn (1 / ((n : ℝ) + 1)) (by positivity)
  obtain ⟨f, x, hx, hu, h⟩ := lattice_subseq hp u v hv ha
  obtain ⟨ht, hs⟩ := GenBetaJointIdentify.recover (u := u ∘ f) (v := v ∘ f)
    hx hp hq (fun n ↦ hv (f n)) (fun n ↦ he (f n)) hu (fun i _ ↦ h i)
  obtain ⟨n, hn⟩ := (show ∀ᶠ n in atTop, (u (f n), v (f n)) ∈ U from
    (ht.prodMk_nhds hs) hU).exists
  exact hout (f n) hn

end Asymptotics.GenBetaJointAffinity
end
