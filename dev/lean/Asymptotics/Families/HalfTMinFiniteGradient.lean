module

public import Asymptotics.Families.HalfTMinFinite
public import Asymptotics.Families.HalfTMinSelect
public import Asymptotics.Families.HalfTMinFiniteHessian
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Analysis.Calculus.TangentCone.Real

set_option linter.style.header false

/-! # Paired finite half-t score expansion

Evaluate the nuisance scores at a trial and at the true nuisance
parameters with the same location. Applying the scalar mean value theorem
to each empirical row removes the location column exactly.

## Deviations

These estimates operate on a positive reciprocal-shape neighbourhood,
which may include the Cauchy bound. They require no rate for the trial
location. Localization of the global estimator remains separate.
-/

public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open ContinuousLinearMap
namespace Asymptotics.HalfTMin

open Threshold Face.StudentT StudentCommon

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {D : Measure ℝ}

/-- Agreement holds up to and including reciprocal shape one. -/
theorem finite_gradient_eq (x : ℝ) {p : V} (hp : p ∈ domain) (ht : 0 < p 2) (i : Fin 3) :
    gradientCoord x p i = scoreCoord x p i := by
  have hs : (interior domain).Nonempty := by
    refine ⟨finitePoint 0 1 3, mem_interior_iff_mem_nhds.mpr ?_⟩
    apply mem_of_superset (regularDomain_open.mem_nhds
      (show finitePoint 0 1 3 ∈ regularDomain from
        show 0 < (3:ℝ)⁻¹ ∧ (3:ℝ)⁻¹ < 1 / 2 by norm_num))
    exact fun q hq ↦ ⟨hq.1.le, by linarith [hq.2]⟩
  have h := (uniqueDiffOn_convex domain_convex hs p hp).eq
    (logDensity_gradient_within x hp) (gradient_deriv x ht).hasFDerivWithinAt
  have hh := DFunLike.congr_fun h (EuclideanSpace.single i 1)
  simp only [sum_apply, smul_apply, smul_eq_mul, coordCLM, innerSL_apply_apply, axis_inner] at hh
  simpa [PiLp.single_apply, Pi.single_apply] using hh

private theorem finite_line_deriv (s : IIDSample P D) (n : ℕ) (ω : Ω) (b u : V)
    (hu : u 0 = 0) (i : Fin 2) (t : ℝ) (ht : 0 < (b + t • u) 2) :
    HasDerivAt
      (fun a : ℝ ↦ empiricalMean s (fun x ↦ scoreCoord x (b + a • u) i.succ) n ω)
      (empiricalMean s (fun x ↦ hessEntry x (b + t • u) i.succ 1) n ω * u 1 +
       empiricalMean s (fun x ↦ hessEntry x (b + t • u) i.succ 2) n ω * u 2) t := by
  have hline : HasDerivAt (fun a : ℝ ↦ b + a • u) u t := by
    simpa using ((hasDerivAt_id' t).smul_const u).const_add b
  have hobs (j : ℕ) : HasDerivAt
      (fun a : ℝ ↦ scoreCoord (s.obs j ω) (b + a • u) i.succ)
      (hessEntry (s.obs j ω) (b + t • u) i.succ 1 * u 1 +
       hessEntry (s.obs j ω) (b + t • u) i.succ 2 * u 2) t := by
    have h := (scoreCoord_deriv (s.obs j ω) ht i.succ).comp_hasDerivAt t hline
    simpa only [Function.comp_def, add_apply, smul_apply, smul_eq_mul, coordCLM,
      innerSL_apply_apply, axis_inner, Fin.sum_univ_three, hu, mul_zero, zero_add] using h
  have h := (HasDerivAt.fun_sum (u := Finset.range n) (fun j _ ↦ hobs j)).const_mul (n:ℝ)⁻¹
  simpa only [empiricalMean, smul_eq_mul, Finset.sum_add_distrib, ← Finset.sum_mul,
    mul_add, mul_assoc] using h

/-- A common intermediate point for the two columns of one empirical row. -/
theorem finite_line_mvt (s : IIDSample P D) (n : ℕ) (ω : Ω) (i : Fin 2)
    {p b θ : V} {r : ℝ} (hr : r < θ 2)
    (hp : ‖p - θ‖ ≤ r) (hb : ‖b - θ‖ ≤ r) (he : p 0 = b 0) :
    ∃ q : V, ‖q - θ‖ ≤ r ∧
      empiricalMean s (fun x ↦ scoreCoord x p i.succ) n ω -
      empiricalMean s (fun x ↦ scoreCoord x b i.succ) n ω =
      empiricalMean s (fun x ↦ hessEntry x q i.succ 1) n ω * (p 1 - b 1) +
      empiricalMean s (fun x ↦ hessEntry x q i.succ 2) n ω * (p 2 - b 2) := by
  let y (t : ℝ) := b + t • (p - b)
  have hball (q : V) : q ∈ Metric.closedBall θ r ↔ ‖q - θ‖ ≤ r := by
    rw [Metric.mem_closedBall, dist_eq_norm]
  have hseg (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : ‖y t - θ‖ ≤ r := by
    rw [← hball, show y t = (1 - t) • b + t • p by
      unfold y
      rw [sub_smul, one_smul, smul_sub]
      abel]
    exact (convex_closedBall θ r) ((hball b).mpr hb) ((hball p).mpr hp)
      (sub_nonneg.mpr ht.2) ht.1 (sub_add_cancel _ _)
  have hpos (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : 0 < y t 2 := by
    have h : |y t 2 - θ 2| ≤ r := (PiLp.norm_apply_le (y t - θ) 2).trans (hseg t ht)
    linarith [(abs_le.mp h).1]
  let F (t : ℝ) := empiricalMean s (fun x ↦ scoreCoord x (y t) i.succ) n ω
  let G (t : ℝ) := empiricalMean s (fun x ↦ hessEntry x (y t) i.succ 1) n ω * (p 1 - b 1) +
    empiricalMean s (fun x ↦ hessEntry x (y t) i.succ 2) n ω * (p 2 - b 2)
  have hder (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt F (G t) t :=
    finite_line_deriv s n ω b (p - b) (sub_eq_zero.mpr he) i t (hpos t ht)
  obtain ⟨t,ht,h⟩ := exists_hasDerivAt_eq_slope F G zero_lt_one
    (fun t ht ↦ (hder t ht).continuousAt.continuousWithinAt)
    (fun t ht ↦ hder t (Ioo_subset_Icc_self ht))
  refine ⟨y t, hseg t (Ioo_subset_Icc_self ht), ?_⟩
  simpa only [F, y, one_smul, add_sub_cancel, zero_smul, add_zero, sub_zero, div_one] using h.symm


variable {μ σ ν : ℝ}

private theorem base_distance (p : V) :
    ‖finitePoint (p 0) σ ν - finitePoint μ σ ν‖ ≤ ‖p - finitePoint μ σ ν‖ := by
  have h : ‖finitePoint (p 0) σ ν - finitePoint μ σ ν‖ = |p 0 - μ| := by
    simp [finitePoint, EuclideanSpace.norm_eq, Fin.sum_univ_three, Real.sqrt_sq_eq_abs]
  rw [h, ← Real.norm_eq_abs]
  exact PiLp.norm_apply_le (p - finitePoint μ σ ν) 0

private theorem finite_at_base (hσ : 0 < σ) (hν : 0 < ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (i : Fin 2) (n : ℕ) (ω : Ω)
    {p : V} (he : p 0 = sampleMin s n ω) :
    finiteSampleScore s n ω i =
      (∑ j ∈ Finset.range n, scoreCoord (s.obs j ω) (finitePoint (p 0) σ ν) i.succ) /
        sqrt n := by
  simp only [finiteSampleScore, normalizedScore, PiLp.smul_apply, WithLp.ofLp_sum,
    Finset.sum_apply, smul_eq_mul, div_eq_inv_mul, ← he]
  congr 1
  apply Finset.sum_congr rfl
  intro j _
  rw [nuisance_gradient hσ hν, Held.includeCoordinates_adjoint_apply]
  rfl

private theorem sqrt_mean (n : ℕ) (a : ℝ) : a / sqrt n = sqrt n * ((n:ℝ)⁻¹ * a) := by
  by_cases hn : n = 0
  · simp [hn]
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hs := sqrt_pos.mpr hn'
  field_simp
  rw [sq_sqrt hn'.le]

/-- Deterministic relative linearization on any sample satisfying a local
Hessian bound. The two trials use the same observed minimum. -/
theorem finite_pair_bound (hσ : 0 < σ) (hν : 0 < ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (i : Fin 2) (n : ℕ) (ω : Ω)
    {δ r : ℝ} (hδ : 0 < δ) (hr : r < ν⁻¹)
    (hH : ∀ q : V, ‖q - finitePoint μ σ ν‖ ≤ r → ∀ j : Fin 2,
        |empiricalMean s (fun x ↦ hessEntry x q i.succ j.succ) n ω +
          finiteInfo μ σ ν i j| ≤ δ / 2)
    (p : V) (hp : p ∈ domain) (hpr : ‖p - finitePoint μ σ ν‖ ≤ r)
    (he : p 0 = sampleMin s n ω) :
    |gradSum n (fun j ↦ s.obs j ω) p i.succ / sqrt n - finiteSampleScore s n ω i +
      (finiteInfo μ σ ν i 0 * (sqrt n * (p 1 - log σ)) +
       finiteInfo μ σ ν i 1 * (sqrt n * (p 2 - ν⁻¹)))| ≤
      δ * (sqrt n * ‖p - finitePoint μ σ ν‖) := by
  let b := finitePoint (p 0) σ ν
  let θ := finitePoint μ σ ν
  have hbase : ‖b - θ‖ ≤ r := (base_distance p).trans hpr
  have hd1 : |p 1 - b 1| ≤ ‖p - θ‖ := PiLp.norm_apply_le (p - θ) 1
  have hd2 : |p 2 - b 2| ≤ ‖p - θ‖ := PiLp.norm_apply_le (p - θ) 2
  have ht : 0 < p 2 := by
    have h : |p 2 - ν⁻¹| ≤ r := hd2.trans hpr
    linarith [(abs_le.mp h).1]
  obtain ⟨q,hq,h⟩ := finite_line_mvt s n ω i (show r < θ 2 from hr) hpr hbase rfl
  let err (j : Fin 2) := empiricalMean s (fun x ↦ hessEntry x q i.succ j.succ) n ω +
    finiteInfo μ σ ν i j
  have hsum : |err 0 * (p 1 - b 1) + err 1 * (p 2 - b 2)| ≤ δ * ‖p - θ‖ := by
    apply (abs_add_le _ _).trans
    rw [abs_mul, abs_mul]
    exact (add_le_add (mul_le_mul (hH q hq 0) hd1 (abs_nonneg _) (half_pos hδ).le)
      (mul_le_mul (hH q hq 1) hd2 (abs_nonneg _) (half_pos hδ).le)).trans_eq (by ring)
  have hh := mul_le_mul_of_nonneg_left hsum (sqrt_nonneg (n : ℝ))
  rw [← abs_of_nonneg (sqrt_nonneg (n : ℝ)), ← abs_mul, abs_of_nonneg (sqrt_nonneg _),
    mul_left_comm (sqrt n) δ] at hh
  rw [finite_at_base hσ hν s i n ω he]
  unfold gradSum
  simp_rw [finite_gradient_eq _ hp ht, sqrt_mean]
  refine le_trans (le_of_eq ?_) hh
  congr 1
  change sqrt n * empiricalMean s (fun x ↦ scoreCoord x p i.succ) n ω -
      sqrt n * empiricalMean s (fun x ↦ scoreCoord x b i.succ) n ω +
        (finiteInfo μ σ ν i 0 * (sqrt n * (p 1 - b 1)) +
         finiteInfo μ σ ν i 1 * (sqrt n * (p 2 - b 2))) = _
  rw [← mul_sub, h]
  unfold err
  simp only [Fin.succ_zero_eq_one, show (1:Fin 2).succ = (2:Fin 3) from rfl]
  ring

variable [IsProbabilityMeasure P]

/-- One event controls both score equations and all nearby trials, allowing
an arbitrary data-dependent choice of location at the sample minimum. -/
theorem finite_paired_block (hσ : 0 < σ) (hν : 0 < ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) {δ : ℝ} (hδ : 0 < δ) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ p : V, p ∈ domain → ‖p - finitePoint μ σ ν‖ ≤ r →
        p 0 = sampleMin s n ω → ∀ i : Fin 2,
        |gradSum n (fun j ↦ s.obs j ω) p i.succ / sqrt n - finiteSampleScore s n ω i +
          (finiteInfo μ σ ν i 0 * (sqrt n * (p 1 - log σ)) +
           finiteInfo μ σ ν i 1 * (sqrt n * (p 2 - ν⁻¹)))| ≤
          δ * (sqrt n * ‖p - finitePoint μ σ ν‖) := by
  obtain ⟨r,hr,G,hG,h⟩ := finite_hessian_block hσ hν s (half_pos hδ)
  refine ⟨min r (ν⁻¹ / 2), by positivity, G,hG, ?_⟩
  intro n ω hω p hp hpr he i
  apply finite_pair_bound hσ hν s i n ω hδ _ _ p hp hpr he
  · exact (min_le_right _ _).trans_lt (half_lt_self (inv_pos.mpr hν))
  · exact fun q hq ↦ h n ω hω q (hq.trans (min_le_left _ _)) i

theorem finite_paired_score_event (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (i : Fin 2) {δ : ℝ} (hδ : 0 < δ) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n → ∀ p : V, p ∈ domain → ‖p - finitePoint μ σ ν‖ ≤ r →
        p 0 = sampleMin s n ω →
        |gradSum n (fun j ↦ s.obs j ω) p i.succ / sqrt n - finiteSampleScore s n ω i +
          (finiteInfo μ σ ν i 0 * (sqrt n * (p 1 - log σ)) +
           finiteInfo μ σ ν i 1 * (sqrt n * (p 2 - ν⁻¹)))| ≤
          δ * (sqrt n * ‖p - finitePoint μ σ ν‖) := by
  obtain ⟨r,hr,G,hG,h⟩ := finite_paired_block hσ (zero_lt_one.trans_le hν) s hδ
  exact ⟨r,hr,G,hG,fun n ω hω _ p hp hpr he ↦ h n ω hω p hp hpr he i⟩

end Asymptotics.HalfTMin
