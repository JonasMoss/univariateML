module

public import Asymptotics.Threshold.Contact
public import Asymptotics.Families.ParetoClanEdge
public import UnivariateML.Family.Endpoint3FellerPareto
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inclusive threshold fits at unit lower power

At `p * γ = 1`, use the finite right limit of the density at contact.
The unique global threshold fit is the sample minimum, also with ties.

## Deviations

The law is expressed using the strict-support density of `ParetoClanMoving`.
The criterion changes only the density value at equality, where a moving
threshold can meet the data.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.ParetoClanContact

open ParetoClanEdge ParetoClanMoving UnivariateML

variable {n : ℕ} {μ s γ p q : ℝ}

/-- Fill in the contact value given by `ParetoClanEdge.unit_edge`. -/
noncomputable def contactDensity (v s γ p q x : ℝ) :=
  if x = v then coefficient s γ p q else density v s γ p q x

theorem contact_law (v s γ p q : ℝ) :
    volume.withDensity (fun x ↦ ENNReal.ofReal (contactDensity v s γ p q x)) =
      law v s γ p q := by
  apply withDensity_congr_ae
  have h : ∀ᵐ x ∂(volume : Measure ℝ), x ≠ v := by
    rw [ae_iff]
    simp
  filter_upwards [h] with x hx
  simp [contactDensity, hx]

/-- The likelihood on the whole physical threshold axis, including contact. -/
noncomputable def likelihood (s γ p q : ℝ) (x : Fin n → ℝ) (v : ℝ) :=
  ∏ i, contactDensity v s γ p q (x i)

private theorem contact_formula (hs : 0 < s) (hγ : 0 < γ) (ha : p * γ = 1)
    {v x : ℝ} (hx : v ≤ x) :
    contactDensity v s γ p q x = coefficient s γ p q /
      (1 + ((x - v) / s) ^ γ) ^ (p + q) := by
  rcases hx.eq_or_lt with rfl | h
  · simp [contactDensity, Real.zero_rpow hγ.ne']
  rw [contactDensity, ite_eq_right h.ne', positive_gap_formula hs h, ha, sub_self, Real.rpow_zero,
    mul_one, Real.div_rpow (sub_nonneg.mpr h.le) hs.le, Real.rpow_neg hs.le,
    div_eq_mul_inv ((x - v) ^ γ), mul_comm (s ^ γ)⁻¹]

/-- The physical density product and the existing gap criterion agree on
the full feasible set, including equality at the smallest observation. -/
theorem likelihood_eq_exp (hs : 0 < s) (hγ : 0 < γ) (ha : p * γ = 1)
    {x : Fin n → ℝ} {m v : ℝ} (hm : ∀ i, m ≤ x i) (hv : v ≤ m) :
    likelihood s γ p q x v = exp (Endpoint2FellerPareto.logLik (fun i ↦ x i - m)
      (p * γ) (q * γ) γ s (log (coefficient s γ p q)) (m - v)) := by
  rw [likelihood, Endpoint2FellerPareto.logLik, Real.exp_sum]
  apply Finset.prod_congr rfl
  intro i _
  have hx := hv.trans (hm i)
  have hb : 0 < 1 + ((x i - v) / s) ^ γ :=
    add_pos_of_pos_of_nonneg one_pos (Real.rpow_nonneg (div_nonneg (sub_nonneg.mpr hx) hs.le) _)
  rw [contact_formula hs hγ ha hx, show m - v + (x i - m) = x i - v by ring,
    show (p * γ + q * γ) / γ = p + q by rw [← add_mul, mul_div_cancel_right₀ _ hγ.ne'],
    ha, sub_self, zero_mul, add_zero, Real.exp_sub, Real.exp_log (show 0 < coefficient s γ p q
      from exp_pos _), Real.rpow_def_of_pos hb, mul_comm (p + q)]

/-- Uniqueness without restrictions on the sample, beyond being nonempty. -/
theorem unique_global (hs : 0 < s) (hγ : 0 < γ) (hq : 0 < q) (ha : p * γ = 1)
    (hn : 0 < n) (x : Fin n → ℝ) :
    ∀ v ≠ Endpoint.sampleMin hn x, likelihood s γ p q x v <
      likelihood s γ p q x (Endpoint.sampleMin hn x) := by
  let m := Endpoint.sampleMin hn x
  have hm (i : Fin n) : m ≤ x i :=
    Finset.min'_le _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩)
  obtain ⟨j, _, hj⟩ := Finset.mem_image.mp (show m ∈ Finset.univ.image x from Finset.min'_mem _ _)
  let d (i : Fin n) := x i - m
  have hd (i : Fin n) : 0 ≤ d i := sub_nonneg.mpr (hm i)
  have hz : ∃ i, d i = 0 := ⟨j, sub_eq_zero.mpr hj⟩
  obtain ⟨hmax, hu⟩ := (Endpoint3FellerPareto.fixed_regular_threshold_uniqueness
    hd hz (a := p * γ) (K := log (coefficient s γ p q)) (mul_pos hq hγ) hγ hs).1 ha
  intro v hv
  rw [likelihood_eq_exp hs hγ ha hm (le_refl m), sub_self]
  rcases lt_or_gt_of_ne hv with h | h
  · rw [likelihood_eq_exp hs hγ ha hm h.le, Real.exp_lt_exp]
    have ht : m - v ∈ Ici (0 : ℝ) := sub_nonneg.mpr h.le
    refine lt_of_not_ge fun he ↦ ?_
    have heq := hu _ ht (fun _ ht' ↦ (hmax ht').trans he)
    exact (sub_pos.mpr h).ne' heq
  · have hlt : x j < v := hj.trans_lt h
    have hz' : likelihood s γ p q x v = 0 := by
      apply Finset.prod_eq_zero (Finset.mem_univ j)
      simp [contactDensity, hlt.ne, density, hlt.not_gt]
    rw [hz']
    exact exp_pos _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The same statistic uniquely maximizes the inclusive likelihood at every
positive sample size and has an exponential limit at the stated rate. -/
structure ContactLimit (sample : IIDSample P (law μ s γ p q)) {r : ℝ} (hr : 0 < r) : Prop where
  unique : ∀ (n : ℕ), 0 < n → ∀ (ω : Ω) (v : ℝ), v ≠ Threshold.sampleMin sample n ω →
    likelihood s γ p q (fun i : Fin n ↦ sample.obs i ω) v <
      likelihood s γ p q (fun i : Fin n ↦ sample.obs i ω) (Threshold.sampleMin sample n ω)
  limit :
    let := isProbabilityMeasure_expMeasure hr
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * (Threshold.sampleMin sample n ω - μ))
      atTop id (fun _ ↦ P) (expMeasure r)

theorem fpareto (hs : 0 < s) (hγ : 0 < γ) (hp : 0 < p) (hq : 0 < q)
    (ha : p * γ = 1) (sample : IIDSample P (law μ s γ p q)) :
    ContactLimit sample (r := coefficient s γ p q) (exp_pos _) := by
  constructor
  · intro n hn ω
    rw [Threshold.sampleMin_eq_fin sample hn]
    exact unique_global hs hγ hq ha hn _
  · have hr : 0 < coefficient s γ p q := exp_pos _
    simpa only [ha, inv_one, Real.rpow_one, div_one, Threshold.weibull_one hr] using
      physical_minimum_limit hs hγ hp hq sample

theorem coefficient_pareto4 (hs : 0 < s) (hq : 0 < q) :
    coefficient s 1 1 q = q / s := by
  have hβ : Beta.logBeta (1, q) = -log q := by
    unfold Beta.logBeta Beta.normalizer
    dsimp
    rw [Gamma_one, one_mul, add_comm, Gamma_add_one hq.ne',
      log_div (Gamma_pos_of_pos hq).ne' (mul_ne_zero hq.ne' (Gamma_pos_of_pos hq).ne'),
      log_mul hq.ne' (Gamma_pos_of_pos hq).ne']
    ring
  rw [coefficient, hβ, log_one, zero_sub, neg_neg, one_mul, one_mul,
    exp_sub, exp_log hq, exp_log hs]

/-- Pareto IV has `p = 1`, so unit lower power fixes `γ = 1`. -/
theorem pareto4 (hs : 0 < s) (hq : 0 < q) (sample : IIDSample P (law μ s 1 1 q)) :
    ContactLimit sample (div_pos hq hs) := by
  simpa only [coefficient_pareto4 hs hq] using
    fpareto hs one_pos one_pos hq (one_mul _) sample

/-- Pareto III further fixes `q = 1`. -/
theorem pareto3 (hs : 0 < s) (sample : IIDSample P (law μ s 1 1 1)) :
    ContactLimit sample (div_pos one_pos hs) :=
  pareto4 hs one_pos sample

end Asymptotics.ParetoClanContact
end
