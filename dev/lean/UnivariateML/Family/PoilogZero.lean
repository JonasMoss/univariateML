module
public import UnivariateML.Family.Poilog
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.Normed.Module.FiniteDimension
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Poisson-lognormal all-zero data with the log location held

Averaging over opposite Gaussian signs reduces the comparison to an
even function of the offset. It decreases before any interior turning
point and increases thereafter, so only the two endpoints can compete.

## Deviations

All comparisons are over real parameters. Rounding of the numerical
threshold in the binary64 implementation is outside this statement.
-/

namespace UnivariateML.Poilog

private noncomputable def f (t : ℝ) := Real.exp (-Real.exp t)

private noncomputable def pair (μ x : ℝ) := f (μ+x) + f (μ-x)

private noncomputable def ratio (μ x : ℝ) :=
  (Real.exp (μ+x) - Real.exp (μ-x))/x

private theorem ratio_strict (μ : ℝ) : StrictMonoOn (ratio μ) (Ioi 0) := by
  let g (x : ℝ) := (Real.exp (μ+x) + Real.exp (μ-x))*x -
      (Real.exp (μ+x) - Real.exp (μ-x))
  have hu (x : ℝ) : HasDerivAt (fun t ↦ Real.exp (μ+t)) (Real.exp (μ+x)) x := by
    simpa using (((hasDerivAt_id' x).const_add μ).exp)
  have hv (x : ℝ) : HasDerivAt (fun t ↦ Real.exp (μ-t)) (-Real.exp (μ-x)) x := by
    simpa using (((hasDerivAt_id' x).const_sub μ).exp)
  have hmono : StrictMonoOn g (Ici 0) := by
    apply strictMonoOn_of_deriv_pos (convex_Ici _) (by unfold g; fun_prop)
    intro x hx
    rw [interior_Ici, mem_Ioi] at hx
    have he := (((hu x).add (hv x)).mul (hasDerivAt_id' x)).sub ((hu x).sub (hv x))
    have he' : HasDerivAt g ((Real.exp (μ+x) - Real.exp (μ-x))*x) x := by
      convert he using 1
      simp only [Pi.add_apply]
      ring
    rw [he'.deriv]
    exact mul_pos (sub_pos.mpr (Real.exp_lt_exp.mpr (by linarith))) hx
  apply strictMonoOn_of_deriv_pos (convex_Ioi _) (by
    intro x hx
    have h : x ≠ 0 := (show 0 < x from hx).ne'
    unfold ratio
    fun_prop (disch := exact h))
  intro x hx
  have hx' : 0 < x := interior_subset hx
  have he : HasDerivAt (ratio μ) (g x / x^2) x := by
    convert ((hu x).sub (hv x)).div (hasDerivAt_id' x) hx'.ne' using 1
    · rfl
    · dsimp [g]; ring
  rw [he.deriv]
  have h := hmono (show (0:ℝ) ∈ Ici 0 from le_rfl) hx'.le hx'
  have h0 : g 0 = 0 := by simp [g]
  rw [h0] at h
  positivity

private theorem derivative_pair (μ x : ℝ) :
    deriv (pair μ) x =
      Real.exp (μ-x-Real.exp (μ-x)) - Real.exp (μ+x-Real.exp (μ+x)) := by
  have hu := ((((hasDerivAt_id' x).const_add μ).exp).neg).exp
  have hv := ((((hasDerivAt_id' x).const_sub μ).exp).neg).exp
  have h : HasDerivAt (pair μ)
      (Real.exp (μ-x-Real.exp (μ-x)) - Real.exp (μ+x-Real.exp (μ+x))) x := by
    convert hu.add hv using 1
    · rfl
    · rw [show μ-x-Real.exp (μ-x) = -(Real.exp (μ-x)) + (μ-x) by ring,
        show μ+x-Real.exp (μ+x) = -(Real.exp (μ+x)) + (μ+x) by ring,
        Real.exp_add, Real.exp_add (-(Real.exp (μ+x)))]
      simp only [Pi.neg_apply]
      ring
  exact h.deriv

private theorem pair_limit (μ : ℝ) : Tendsto (pair μ) atTop (𝓝 1) := by
  have hu : Tendsto (fun x : ℝ ↦ μ+x) atTop atTop := tendsto_atTop_add_const_left _ _ tendsto_id
  have hv : Tendsto (fun x : ℝ ↦ μ-x) atTop atBot := by
    simp_rw [sub_eq_add_neg]
    exact tendsto_atBot_add_const_left _ _ tendsto_neg_atTop_atBot
  have h1 := Real.tendsto_exp_atBot.comp
    (tendsto_neg_atTop_atBot.comp (Real.tendsto_exp_atTop.comp hu))
  have h2 := ((Real.tendsto_exp_atBot.comp hv).neg).rexp
  have h := h1.add h2
  simp only [neg_zero,Real.exp_zero,zero_add] at h
  exact h

private theorem pair_strict {μ x : ℝ} (hx : 0 < x) :
    pair μ x < max (pair μ 0) 1 := by
  rcases le_or_gt (ratio μ x) 2 with h|h
  · have hanti : StrictAntiOn (pair μ) (Icc 0 x) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _) (by unfold pair f; fun_prop)
      intro y hy
      rw [interior_Icc] at hy
      have he := (ratio_strict μ hy.1 hx hy.2).trans_le h
      rw [ratio, div_lt_iff₀ hy.1] at he
      rw [derivative_pair,sub_neg,Real.exp_lt_exp]
      linarith
    exact (hanti (left_mem_Icc.mpr hx.le) (right_mem_Icc.mpr hx.le) hx).trans_le (le_max_left _ _)
  · have hmono : StrictMonoOn (pair μ) (Ici x) := by
      apply strictMonoOn_of_deriv_pos (convex_Ici _) (by unfold pair f; fun_prop)
      intro y hy
      rw [interior_Ici,mem_Ioi] at hy
      have he := h.trans (ratio_strict μ hx (hx.trans hy) hy)
      rw [ratio, lt_div_iff₀ (hx.trans hy)] at he
      rw [derivative_pair,sub_pos,Real.exp_lt_exp]
      linarith
    have hh : pair μ (x+1) ≤ 1 := by
      apply ge_of_tendsto (pair_limit μ)
      filter_upwards [eventually_ge_atTop (x+1)] with y hy
      exact hmono.monotoneOn (by change x ≤ x+1; linarith) (by change x ≤ y; linarith) hy
    have hl := hmono (show x ∈ Ici x from le_rfl) (show x ≤ x+1 by linarith)
      (show x < x+1 by linarith)
    exact (hl.trans_le hh).trans_le (le_max_right _ _)

private theorem integrable_pair (μ s : ℝ) :
    Integrable (fun z ↦ pair μ (s*z)) (gaussianReal 0 1) := by
  have h (b : ℝ) : Integrable (fun z ↦ f (μ+b*z)) (gaussianReal 0 1) := by
    have hi := MixedPoisson.integrable_pmf (measurable_rate (μ,b)) (rate_pos _) 0
    simpa [MixedPoisson.pmf,rate,f] using hi
  unfold pair
  simp only [sub_eq_add_neg,← neg_mul]
  exact (h s).add (h (-s))

private theorem doubled (μ s : ℝ) :
    ∫ z, pair μ (s*z) ∂gaussianReal 0 1 = 2 * mass (μ,s) 0 := by
  let g (z : ℝ) := f (μ+s*z)
  have hg : Integrable g (gaussianReal 0 1) := by
    have hi := MixedPoisson.integrable_pmf (measurable_rate (μ,s)) (rate_pos _) 0
    simpa [MixedPoisson.pmf,rate,f,g] using hi
  have hneg : (gaussianReal 0 1).map (fun z ↦ -z) = gaussianReal 0 1 := by
    rw [gaussianReal_map_neg,neg_zero]
  have hg' : Integrable g ((gaussianReal 0 1).map (fun z ↦ -z)) := hneg.symm ▸ hg
  have he := integral_map (μ := gaussianReal 0 1)
    (φ := fun z ↦ -z) (by fun_prop) hg'.aestronglyMeasurable
  rw [hneg] at he
  have hsum (z : ℝ) : pair μ (s*z) = g z + g (-z) := by simp [pair,g,sub_eq_add_neg]
  simp_rw [hsum]
  have hi : Integrable (fun z ↦ g (-z)) (gaussianReal 0 1) := hg'.comp_measurable (by fun_prop)
  rw [integral_add hg hi, ← he, ← two_mul]
  simp [mass,MixedPoisson.mass,MixedPoisson.pmf,rate,f,g]

private theorem even_pair (μ x : ℝ) : pair μ |x| = pair μ x := by
  rcases le_total 0 x with h|h
  · rw [abs_of_nonneg h]
  · simp [abs_of_nonpos h,pair,sub_eq_add_neg,add_comm]

private theorem gaussian_nonzero : ∀ᵐ z ∂gaussianReal 0 1, z ≠ 0 := by
  let _ : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  rw [ae_iff]
  simp

theorem zero_limit (μ : ℝ) :
    Tendsto (fun s ↦ 2 * mass (μ,s) 0) atTop (𝓝 1) := by
  simp_rw [← doubled]
  have h := tendsto_integral_filter_of_dominated_convergence
    (μ := gaussianReal 0 1) (l := atTop)
    (F := fun s z ↦ pair μ (s*z)) (f := fun _ ↦ (1:ℝ)) (fun _ ↦ 2)
    (Eventually.of_forall fun s ↦ (integrable_pair μ s).aestronglyMeasurable)
    (Eventually.of_forall fun s ↦ ae_of_all _ fun z ↦ by
      have hh (x : ℝ) : f x ≤ 1 :=
        Real.exp_le_one_iff.mpr (neg_nonpos.mpr (Real.exp_pos _).le)
      have hp (x : ℝ) : 0 < f x := Real.exp_pos _
      rw [Real.norm_eq_abs, pair, abs_of_pos (add_pos (hp _) (hp _))]
      linarith [hh (μ+s*z),hh (μ-s*z)])
    (integrable_const (2:ℝ)) (by
      filter_upwards [gaussian_nonzero] with z hz
      apply ((pair_limit μ).comp
        (tendsto_id.atTop_mul_const (abs_pos.mpr hz))).congr'
      filter_upwards [eventually_ge_atTop 0] with s hs
      simp only [Function.comp_apply,id_eq]
      simpa only [abs_mul, abs_of_nonneg hs] using even_pair μ (s*z))
  simpa using h

theorem zero_upper (μ : ℝ) {s : ℝ} (hs : 0 < s) :
    2 * mass (μ,s) 0 < max (2 * mass (μ,0) 0) 1 := by
  have h := MixedPoisson.integral_strict (integrable_pair μ s)
    (integrable_const (max (pair μ 0) 1)) (by
      filter_upwards [gaussian_nonzero] with z hz
      rw [← even_pair]
      exact pair_strict (abs_pos.mpr (mul_ne_zero hs.ne' hz)))
  rw [doubled,integral_const,probReal_univ,one_smul] at h
  have he : 2 * mass (μ,0) 0 = pair μ 0 := by
    rw [← doubled]
    simp
  rwa [he]

private theorem below (μ : ℝ) :
    1 ≤ 2 * mass (μ,0) 0 ↔ μ ≤ Real.log (Real.log 2) := by
  simp only [mass_zero_scale, MixedPoisson.pmf, pow_zero, Nat.factorial_zero, Nat.cast_one,
    mul_one,div_one, Real.exp_neg]
  rw [← div_eq_mul_inv, le_div_iff₀ (Real.exp_pos _), one_mul,
    Real.le_log_iff_exp_le (Real.log_pos (by norm_num)), Real.le_log_iff_exp_le (by norm_num)]

private theorem zero_formula {n : ℕ} {x : ℕ → ℕ} (hx : ∀ i < n, x i = 0) (μ s : ℝ) :
    logLikelihood x n (μ,s) = n * Real.log (mass (μ,s) 0) := by
  unfold logLikelihood
  rw [Finset.sum_congr (g := fun _ ↦ Real.log (mass (μ,s) 0)) rfl
    (fun i hi ↦ by rw [hx i (Finset.mem_range.mp hi)])]
  simp

theorem zero_held_strict {n : ℕ} (hn : 0 < n) {x : ℕ → ℕ} (hx : ∀ i < n, x i = 0)
    {μ : ℝ} (hμ : μ ≤ Real.log (Real.log 2)) {s : ℝ} (hs : 0 < s) :
    logLikelihood x n (μ,s) < logLikelihood x n (μ,0) := by
  have h := zero_upper μ hs
  rw [max_eq_left ((below μ).mpr hμ)] at h
  rw [zero_formula hx, zero_formula hx]
  apply mul_lt_mul_of_pos_left _ (by positivity)
  exact Real.log_lt_log (mass_pos _ _) (by linarith)

/-- The supremum at a larger fixed location is n log(1/2), approached
only in the limit. This is a nonattainment, not a zero point mass. -/
theorem zero_held_unattained {n : ℕ} (hn : 0 < n) {x : ℕ → ℕ} (hx : ∀ i < n, x i = 0)
    {μ : ℝ} (hμ : Real.log (Real.log 2) < μ) :
    Tendsto (fun s ↦ logLikelihood x n (μ,s)) atTop (𝓝 (n * Real.log (1/2))) ∧
    (∀ s ≥ 0, logLikelihood x n (μ,s) < n * Real.log (1/2)) ∧
    ¬ ∃ s ∈ Ici (0:ℝ), IsMaxOn (fun t ↦ logLikelihood x n (μ,t)) (Ici 0) s := by
  have hl : Tendsto (fun s ↦ logLikelihood x n (μ,s)) atTop (𝓝 (n * Real.log (1/2))) := by
    have h := (zero_limit μ).div_const 2
    have ht : Tendsto (fun s ↦ mass (μ,s) 0) atTop (𝓝 (1/2)) := by
      simpa using h
    simp_rw [zero_formula hx]
    exact (ht.log (by norm_num)).const_mul _
  have hlt (s : ℝ) (hs : 0 ≤ s) : logLikelihood x n (μ,s) < n * Real.log (1/2) := by
    have hb : 2 * mass (μ,0) 0 < 1 := lt_of_not_ge (fun h ↦ hμ.not_ge ((below μ).mp h))
    rw [zero_formula hx]
    apply mul_lt_mul_of_pos_left _ (by positivity)
    apply Real.log_lt_log (mass_pos _ _)
    rcases hs.eq_or_lt with h|h
    · subst s
      linarith
    · have he := zero_upper μ h
      rw [max_eq_right hb.le] at he
      linarith
  refine ⟨hl,hlt,?_⟩
  rintro ⟨s,hs,hmax⟩
  apply (hlt s hs).not_ge
  apply le_of_tendsto hl
  filter_upwards [eventually_ge_atTop 0] with t ht
  exact hmax ht
end UnivariateML.Poilog
end
