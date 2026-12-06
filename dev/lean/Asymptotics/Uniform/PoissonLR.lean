module

public import Asymptotics.Uniform.Poisson
public import Asymptotics.Uniform.Mapping
public import Asymptotics.Uniform.Coverage
import Mathlib.Analysis.Calculus.Taylor

set_option linter.style.header false

/-! # Compact-uniform coverage of Poisson likelihood-ratio intervals -/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology
open scoped Real NNReal

namespace Asymptotics.Uniform.Poisson

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]

/-- Twice the fitted log likelihood minus the log likelihood at the trial rate.
For a zero fitted mean the product with the logarithm is zero. -/
@[expose] noncomputable def likelihoodRatio {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) (n : ℕ) (x : Ω n) : ℝ :=
  2 * n * (estimate sample n x * Real.log (estimate sample n x / r n) -
    estimate sample n x + r n)

private noncomputable def core (s : ℝ) : ℝ := (1 + s) * Real.log (1 + s) - s

private noncomputable def ψ (s : ℝ) : ℝ := if s = 0 then 1 else 2 * core s / s^2

private theorem measurable_ψ : Measurable ψ :=
  measurable_const.ite (measurableSet_singleton 0)
    (by unfold core; fun_prop : Measurable (fun s : ℝ ↦ 2 * core s / s^2))

private theorem continuousAt_ψ : ContinuousAt ψ 0 := by
  let s := Ioi (-1 : ℝ)
  have h0 : (0 : ℝ) ∈ s := by norm_num [s]
  have hd (u : ℝ) (hu : u ∈ s) : HasDerivAt core (Real.log (1 + u)) u := by
    have hnz : 1 + u ≠ 0 := by have : -1 < u := hu; linarith
    have h := (hasDerivAt_id u).const_add (1 : ℝ)
    have h' := (h.mul (h.log hnz)).sub (hasDerivAt_id u)
    change HasDerivAt core (1 * Real.log (1 + u) + (1 + u) * (1 / (1 + u)) - 1) u at h'
    rw [one_mul, mul_one_div_cancel hnz, add_sub_cancel_right] at h'
    exact h'
  have hc (u : ℝ) (hu : u ∈ s) : ContDiffAt ℝ 2 core u := by
    have hnz : 1 + u ≠ 0 := by have : -1 < u := hu; linarith
    have h : ContDiffAt ℝ 2 (fun u : ℝ ↦ 1 + u) u := by fun_prop
    exact (h.mul (h.log hnz)).sub contDiffAt_id
  have hf : ContDiffOn ℝ 2 core s := fun u hu ↦ (hc u hu).contDiffWithinAt
  have hds : deriv core =ᶠ[𝓝 0] fun u ↦ Real.log (1 + u) :=
    (show ∀ᶠ u in 𝓝 0, u ∈ s from isOpen_Ioi.mem_nhds h0).mono fun u hu ↦ (hd u hu).deriv
  have hdd : iteratedDeriv 2 core 0 = 1 := by
    rw [iteratedDeriv_succ', iteratedDeriv_one, hds.deriv_eq]
    simpa using (((hasDerivAt_id (0 : ℝ)).const_add 1).log (by norm_num)).deriv
  have hpol (u : ℝ) : taylorWithinEval core 2 s 0 u = u^2 / 2 := by
    rw [taylorWithinEval_succ core 1, taylorWithinEval_succ core 0, taylor_within_zero_eval]
    have hd₀ : derivWithin core s 0 = 0 := by
      rw [derivWithin_of_isOpen (show IsOpen s from isOpen_Ioi) h0, (hd 0 h0).deriv]
      simp
    norm_num [smul_eq_mul, iteratedDerivWithin_one, hd₀,
      iteratedDerivWithin_eq_iteratedDeriv isOpen_Ioi.uniqueDiffOn
        (hc 0 h0) h0, hdd, core]
    ring
  have h := taylor_tendsto (show Convex ℝ s from convex_Ioi _) h0 hf
  rw [nhdsWithin_eq_nhds.mpr (isOpen_Ioi.mem_nhds h0)] at h
  simp_rw [hpol, sub_zero, smul_eq_mul] at h
  have h' := (h.const_mul 2).const_add 1
  simp only [mul_zero, add_zero] at h'
  change Tendsto ψ (𝓝 0) (𝓝 (ψ 0))
  rw [show ψ 0 = 1 by simp [ψ]]
  refine h'.congr' (Eventually.of_forall fun u ↦ ?_)
  by_cases hu : u = 0
  · simp [hu, ψ, core]
  · simp only [ψ, ite_eq_right hu]
    field_simp
    ring

private theorem square_map {r : ℝ≥0} (hr : 0 < r) :
    (gaussianReal 0 r).map (fun x : ℝ ↦ x^2 / r) =
      (gaussianReal 0 1).map (fun x : ℝ ↦ x^2) := by
  have hr' : 0 < (r : ℝ) := by exact_mod_cast hr
  have hdiv : (gaussianReal 0 r).map (· / √(r : ℝ)) = gaussianReal 0 1 := by
    rw [gaussianReal_map_div_const, zero_div]
    congr 1
    apply NNReal.eq
    simp [Real.sq_sqrt hr'.le, hr'.ne']
  rw [← hdiv, Measure.map_map (by fun_prop) (by fun_prop)]
  congr 1
  funext x
  simp only [Function.comp_apply, div_pow, Real.sq_sqrt hr'.le]

/-- Along a convergent sequence of positive rates, the Poisson likelihood-ratio
coverage tends to the central standard normal mass at the square-root cutoff. -/
theorem lr_coverage_tendsto {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) {r₀ : ℝ≥0}
    (hr : Tendsto r atTop (𝓝 r₀)) (hpos : ∀ n, 0 < r n) (hr₀ : 0 < r₀)
    {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ (P n).real {x | likelihoodRatio sample n x ≤ z^2}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  let X (n : ℕ) (x : Ω n) := √(n : ℝ) * (estimate sample n x - r n)
  let H (u : ℝ × ℝ) (x : ℝ) := x^2 / u.1 * ψ (u.2 * x / u.1)
  let g (n : ℕ) := H ((r n : ℝ), (√(n : ℝ))⁻¹)
  let f (x : ℝ) := x^2 / (r₀ : ℝ)
  have hE : TendstoInDistribution X atTop id P (gaussianReal 0 r₀) := mle_limit sample hr
  have hf : Continuous f := by unfold f; fun_prop
  have hg (n : ℕ) : Measurable (g n) := by
    unfold g H
    exact (by fun_prop : Measurable (fun x : ℝ ↦ x^2 / (r n : ℝ))).mul
      (measurable_ψ.comp (by fun_prop))
  have hunif (K : Set ℝ) (hK : IsCompact K) : TendstoUniformlyOn g f atTop K := by
    have hpair : Tendsto (fun (n : ℕ) ↦ ((r n : ℝ), (√(n : ℝ))⁻¹)) atTop
        (𝓝 ((r₀ : ℝ), 0)) :=
      (NNReal.continuous_coe.continuousAt.tendsto.comp hr).prodMk_nhds
        (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop))
    have hr' : 0 < (r₀ : ℝ) := by exact_mod_cast hr₀
    have hcont (x : ℝ) :
        ContinuousAt (fun u : (ℝ × ℝ) × ℝ ↦ H u.1 u.2) (((r₀ : ℝ), 0), x) := by
      have ha : ContinuousAt (fun u : (ℝ × ℝ) × ℝ ↦ u.1.2 * u.2 / u.1.1)
          (((r₀ : ℝ), 0), x) := ContinuousAt.div (by fun_prop) (by fun_prop) hr'.ne'
      have hb : ContinuousAt (fun u : (ℝ × ℝ) × ℝ ↦ u.2^2 / u.1.1)
          (((r₀ : ℝ), 0), x) := ContinuousAt.div (by fun_prop) (by fun_prop) hr'.ne'
      have hc : Tendsto (fun u : (ℝ × ℝ) × ℝ ↦ u.1.2 * u.2 / u.1.1)
          (𝓝 (((r₀ : ℝ), 0), x)) (𝓝 0) := by simpa using ha.tendsto
      have hp : ContinuousAt (fun u : (ℝ × ℝ) × ℝ ↦ ψ (u.1.2 * u.2 / u.1.1))
          (((r₀ : ℝ), 0), x) := by
        have ht := continuousAt_ψ.tendsto.comp hc
        unfold ContinuousAt
        change Tendsto _ _ (𝓝 (ψ (0 * x / (r₀ : ℝ))))
        rw [zero_mul, zero_div]
        exact ht.congr fun _ ↦ rfl
      exact hb.mul hp
    have ht := tendstoUniformlyOn_of_jointly_continuousAt hK hpair (H := H) (fun x _ ↦ hcont x)
    simpa [H, ψ, g, f] using ht
  have hh := continuous_comp_of_uniformOn_compacts hE hf hg hunif
  let Q := (gaussianReal 0 1).map (fun x : ℝ ↦ x^2)
  have hQ : (gaussianReal 0 r₀).map f = Q := square_map hr₀
  have hlim : TendstoInDistribution (fun n ↦ g n ∘ X n) atTop id P Q := by
    refine ⟨hh.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa only [Measure.map_id, hQ] using hh.tendsto
  have hsq : (fun x : ℝ ↦ x^2) ⁻¹' Iic (z^2) = Icc (-z) z := by
    ext x
    change x^2 ≤ z^2 ↔ _
    rw [← sq_abs x, sq_le_sq₀ (abs_nonneg _) hz, abs_le]
    rfl
  have hbd : Q (frontier (Iic (z^2))) = 0 := by
    dsimp only [Q]
    rw [frontier_Iic, Measure.map_apply (by fun_prop) (measurableSet_singleton _)]
    let := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
    have he : (fun x : ℝ ↦ x^2) ⁻¹' {z^2} ⊆ {-z, z} := by
      intro x hx
      change x^2 = z^2 at hx
      rcases sq_eq_sq_iff_eq_or_eq_neg.mp hx with h | h <;> simp [h]
    exact measure_mono_null he (Set.Countable.measure_zero (by simp) _)
  have hc := coverage_tendsto hlim measurableSet_Iic hbd
  have hhQ : Q.real (Iic (z^2)) = (gaussianReal 0 1).real (Icc (-z) z) := by
    dsimp only [Q]
    rw [Measure.real, Measure.map_apply (by fun_prop) measurableSet_Iic, hsq]
    rfl
  rw [hhQ] at hc
  refine hc.congr' ((eventually_gt_atTop (0 : ℕ)).mono fun n hn ↦ ?_)
  congr 1
  ext x
  have hrn : 0 < (r n : ℝ) := by exact_mod_cast hpos n
  have npos : (0 : ℝ) < n := by exact_mod_cast hn
  have hroot := Real.sqrt_pos.2 npos
  let e := estimate sample n x
  have harg : (√(n : ℝ))⁻¹ * X n x / (r n : ℝ) = (e - r n) / r n := by
    dsimp only [X, e]
    rw [← mul_assoc, inv_mul_cancel₀ hroot.ne', one_mul]
  have heval : g n (X n x) = likelihoodRatio sample n x := by
    dsimp only [g, H]
    rw [harg]
    change (√(n : ℝ) * (e - r n))^2 / r n * ψ ((e - r n) / r n) =
      2 * n * (e * Real.log (e / r n) - e + r n)
    by_cases he : e = (r n : ℝ)
    · simp [he, hrn.ne']
    · have hne : (e - (r n : ℝ)) / r n ≠ 0 := div_ne_zero (sub_ne_zero.mpr he) hrn.ne'
      have h1 : 1 + (e - (r n : ℝ)) / r n = e / r n := by field_simp; ring
      simp only [ψ, ite_eq_right hne, core, h1, mul_pow,
        Real.sq_sqrt npos.le]
      field_simp [sub_ne_zero.mpr he]
      ring
  exact Iff.of_eq (by
    change (g n (X n x) ≤ z^2) = _
    rw [heval]
    rfl)

/-- Uniform Poisson likelihood-ratio coverage on compact sets of positive rates. -/
theorem lr_coverage_uniform
    (laws : ℝ≥0 → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (poissonMeasure r))
    {K : Set ℝ≥0} (hK : IsCompact K) (hpos : K ⊆ Ioi 0)
    {z : ℝ} (hz : 0 ≤ z) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real
        {x | likelihoodRatio (r := fun _ ↦ r) (samples r) n x ≤ z^2})
      (fun _ ↦ (gaussianReal 0 1).real (Icc (-z) z)) atTop K := by
  apply uniformOn_of_drifting hK
  intro r p hr hp hlim
  exact lr_coverage_tendsto (P := fun n ↦ laws (r n) n) (fun n ↦ samples (r n) n)
    hlim (fun n ↦ hpos (hr n)) (hpos hp) hz

end Asymptotics.Uniform.Poisson

end
