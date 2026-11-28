module

public import Mathlib.Analysis.Analytic.IsolatedZeros
public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
public import Mathlib.Analysis.Calculus.FDeriv.Analytic
public import Mathlib.Topology.Compactness.Compact

@[expose] public section

namespace UnivariateML.AF3RootIsolation

open Filter Set Real
open scoped Topology

private theorem power_zero {r : ℝ} (hr : 0 < r) :
    Tendsto (fun x : ℝ ↦ x^r) (𝓝[>] 0) (𝓝 0) := by
  simpa only [zero_rpow hr.ne'] using
    (continuousAt_rpow_const (0 : ℝ) r (Or.inr hr.le)).continuousWithinAt.tendsto

/-- Two continuous coefficients with distinct real power orders cannot
cancel arbitrarily close to the right of zero if each has nonzero limit. -/
theorem separated_powers {A B : ℝ → ℝ} (hA : ContinuousAt A 0)
    (hB : ContinuousAt B 0) (hA₀ : A 0 ≠ 0) (hB₀ : B 0 ≠ 0)
    {r s : ℝ} (hrs : r ≠ s) :
    ∀ᶠ x in 𝓝[>] (0 : ℝ), x^r*A x+x^s*B x ≠ 0 := by
  wlog hlt : r < s generalizing A B r s
  · simpa only [add_comm] using this hB hA hB₀ hA₀ hrs.symm
      (lt_of_le_of_ne (le_of_not_gt hlt) hrs.symm)
  have ht : Tendsto (fun x : ℝ ↦ A x + x^(s-r)*B x)
      (𝓝[>] 0) (𝓝 (A 0)) := by
    simpa only [zero_mul, add_zero] using hA.continuousWithinAt.tendsto.add
      ((power_zero (sub_pos.mpr hlt)).mul hB.continuousWithinAt.tendsto)
  filter_upwards [self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0),
    ht.eventually (eventually_ne_nhds hA₀)] with x hx hne
  change 0 < x at hx
  rw [show s=r+(s-r) by ring, rpow_add hx, mul_assoc, ← mul_add]
  exact mul_ne_zero (rpow_pos_of_pos hx _).ne' hne

/-- An analytic term cannot cancel a nonzero fractional-order contact
term arbitrarily close to the contact. The same statement works for
negative exponents, even if they are integers. -/
theorem fractional_contact {A B : ℝ → ℝ} (hA : ContinuousAt A 0)
    (hA₀ : A 0 ≠ 0) (hB : AnalyticAt ℝ B 0) {r : ℝ}
    (hr : ∀ n : ℕ, r ≠ (n : ℝ)) :
    ∀ᶠ x in 𝓝[>] (0 : ℝ), x^r*A x+B x ≠ 0 := by
  by_cases h₀ : ∀ᶠ x in 𝓝 0, B x = 0
  · filter_upwards [h₀.filter_mono nhdsWithin_le_nhds,
      (hA.tendsto.eventually (eventually_ne_nhds hA₀)).filter_mono nhdsWithin_le_nhds,
      self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0)] with x hBx hAx hx
    simpa only [hBx, add_zero] using mul_ne_zero (rpow_pos_of_pos hx r).ne' hAx
  · obtain ⟨n, C, hC, hC₀, he⟩ := hB.exists_eventuallyEq_pow_smul_ne_zero_iff.mpr h₀
    filter_upwards [he.filter_mono nhdsWithin_le_nhds,
      separated_powers hA hC.continuousAt hA₀ hC₀ (hr n)] with x hx hh
    simpa only [hx, sub_zero, smul_eq_mul, rpow_natCast] using hh

/-- A one-sided fractional contact in a height cannot accumulate
stationary points if its leading coefficient is nonzero. -/
theorem fractional_contact_score {A B : ℝ → ℝ} (hA : AnalyticAt ℝ A 0)
    (hB : AnalyticAt ℝ B 0) (hA₀ : A 0 ≠ 0) {p : ℝ}
    (hp : p ≠ 0) (hne : ∀ n : ℕ, p-1 ≠ (n : ℝ)) :
    ∀ᶠ x in 𝓝[>] (0 : ℝ), deriv (fun y ↦ y^p*A y+B y) x ≠ 0 := by
  let C (x : ℝ) := p*A x+x*deriv A x
  have hC : ContinuousAt C 0 :=
    (hA.continuousAt.const_mul p).add (continuousAt_id.mul hA.deriv.continuousAt)
  have hc : C 0 ≠ 0 := by simpa [C] using mul_ne_zero hp hA₀
  filter_upwards [fractional_contact hC hc hB.deriv hne,
    self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0),
    hA.eventually_analyticAt.filter_mono nhdsWithin_le_nhds,
    hB.eventually_analyticAt.filter_mono nhdsWithin_le_nhds] with x hx hx₀ hAx hBx
  have hx' : 0 < x := hx₀
  have hd := ((hasDerivAt_rpow_const (p := p) (Or.inl hx'.ne')).mul
    hAx.differentiableAt.hasDerivAt).add hBx.differentiableAt.hasDerivAt
  change deriv ((fun y : ℝ ↦ y^p) * A + B) x ≠ 0
  rw [hd.deriv]
  have he : x^p=x^(p-1)*x := by
    conv_lhs => rw [show p=(p-1)+1 by ring]
    rw [rpow_add hx',rpow_one]
  rw [he]
  convert hx using 1
  unfold C
  ring

/-- Local zero exclusion throughout a compact closure implies a finite
root set. Each point of the closure may use its own punctured neighborhood. -/
theorem finite_of_local_exclusion {s : Set ℝ} {K : Set ℝ} (hK : IsCompact K)
    (hs : s ⊆ K) (hlocal : ∀ x ∈ K, ∀ᶠ y in 𝓝[≠] x, y ∉ s) : s.Finite := by
  by_contra! hi
  obtain ⟨x,hx,hAcc⟩ := hi.exists_accPt_of_subset_isCompact hK hs
  rw [accPt_iff_frequently_nhdsNE] at hAcc
  exact hAcc (hlocal x hx)

end UnivariateML.AF3RootIsolation
end
