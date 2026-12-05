module

public import Asymptotics.Families.NSBetaMixedContrast

set_option linter.style.header false

@[expose] public section
open Set Real
open scoped BigOperators

namespace Asymptotics.SupportDeletedExtreme

/-- Far from the deleted observation the log perturbation is controlled by
a fractional inverse moment, rather than the potentially infinite first
inverse moment. -/
theorem far_log_bound {m d q : ℝ} (hm : 0≤m) (hd : 0<d)
    (hfar : 2*m≤d) (hq : 0≤q) (hq1 : q≤1) :
    |log (d-m)-log d|≤2*(m/d)^q := by
  have h := NSBetaMixedContrast.log_shift_bound hd
    (t := -m) (by rw [abs_neg,abs_of_nonneg hm]; linarith)
  rw [abs_neg,abs_of_nonneg hm,← sub_eq_add_neg] at h
  have hx : 0≤m/d := div_nonneg hm hd.le
  have hx1 : m/d≤1 := (div_le_iff₀ hd).mpr (by linarith)
  have hh : m/d≤(m/d)^q := by
    rcases hx.eq_or_lt with hz | hp
    · rw [← hz]
      positivity
    calc
      m/d = (m/d)^(1:ℝ) := (rpow_one _).symm
      _ ≤ _ := Real.rpow_le_rpow_of_exponent_ge hp hx1 hq1
  rw [mul_div_assoc] at h
  linarith

/-- For near observations, a polynomial spacing bound suffices. The
logarithmic cost per observation is bounded by log(D/δ). -/
theorem near_log_bound {m d δ D : ℝ} (hm : 0≤m)
    (hδ : 0<δ) (hgap : δ≤d-m) (hd : d≤D) :
    |log (d-m)-log d|≤log D-log δ := by
  have hg : 0<d-m := hδ.trans_le hgap
  have hd0 : 0<d := by linarith
  have hD : 0<D := hd0.trans_le hd
  have h₁ := Real.log_le_log hg (show d-m≤d by linarith)
  have h₂ := Real.log_le_log hδ hgap
  have h₃ := Real.log_le_log hd0 hd
  rw [abs_of_nonpos (sub_nonpos.mpr h₁)]
  linarith

/-- Deterministic decomposition of the entire singular conditional score.
The near count and fractional inverse moment can be controlled separately.
The extremal observation is excluded from both sums. -/
theorem deleted_log_bound {n : ℕ} (d : Fin n→ℝ) (j : Fin n)
    {m δ D q : ℝ} (hm : 0≤m) (hδ : 0<δ)
    (hg : ∀ i, i≠j → δ≤d i-m)
    (hD : ∀ i, d i≤D) (hq : 0≤q) (hq1 : q≤1) :
    let S := Finset.univ.erase j
    let N := S.filter (fun i ↦ d i<2*m)
    |∑ i ∈ S, (log (d i-m)-log (d i))| ≤
      (N.card:ℝ)*(log D-log δ)+2*∑ i ∈ S, (m/d i)^q := by
  classical
  dsimp only
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  rw [Finset.mul_sum, ← nsmul_eq_mul, ← Finset.sum_const]
  rw [Finset.sum_filter]
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_le_sum
  intro i hi
  have hij : i≠j := (Finset.mem_erase.mp hi).1
  have hd : 0<d i := by linarith [hg i hij]
  have hn : 0≤(m/d i)^q := Real.rpow_nonneg (div_nonneg hm hd.le) _
  by_cases h : d i<2*m
  · simp only [h,if_true]
    linarith [near_log_bound hm hδ (hg i hij) (hD i)]
  · simp only [h,if_false,zero_add]
    exact far_log_bound hm hd (le_of_not_gt h) hq hq1

end Asymptotics.SupportDeletedExtreme
