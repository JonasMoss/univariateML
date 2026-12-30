module

public import Asymptotics.Families.PearsonIVEnvelope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The Pearson IV Gaussian shape limit at arbitrary skew

Center at the mode and measure distance in modal widths. Cauchy's
mean value theorem gives an exact expression for the log density
ratio in terms of the Pearson quadratic at an intermediate point.
Its variation on bounded standardized intervals tends to zero at
every skew rate.

## Deviations

The shape limit compares values with the modal height. The
normalizing integral is treated separately.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

variable {ι : Type*} {l : Filter ι} {P : ι → V} {p : V} {w u c : ℝ}

def contrast (p : V) (u : ℝ) := L (mode p + u * width p) p - H p

def ratio (p : V) (z : ℝ) := Q (coeff p) z / width p ^ 2

theorem intermediate (hp : p ∈ proper) (u : ℝ) :
    ∃ z, |z - mode p| ≤ |u| * width p ∧ contrast p u = -u^2 / (2 * ratio p z) := by
  have hw := width_pos hp
  by_cases hu : u = 0
  · exact ⟨mode p, by simp [hu], by simp [hu, contrast, H]⟩
  let t := |u * width p|
  have ht : 0 < t := abs_pos.mpr (mul_ne_zero hu hw.ne')
  obtain ⟨e,he,hd⟩ := exists_ray p (mode p + u * width p)
  rw [add_sub_cancel_left] at hd
  have hder := ray_deriv hp he
  obtain ⟨r,hr,hs⟩ := exists_ratio_hasDerivAt_eq_ratio_slope
    (ray p e) (fun r ↦ -r / Q (coeff p) (mode p + e*r)) ht
    (fun z _ ↦ (hder z).continuousAt.continuousWithinAt) (fun z _ ↦ hder z)
    (fun r ↦ r^2) (fun r ↦ 2*r) (by fun_prop)
    (fun z _ ↦ by simpa [Pi.pow_def] using (hasDerivAt_id' z).pow 2)
  let z := mode p + e * r
  refine ⟨z, ?_, ?_⟩
  · unfold z
    rw [add_sub_cancel_left, abs_mul, he, one_mul, abs_of_pos hr.1,
      ← abs_of_pos hw, ← abs_mul]
    exact hr.2.le
  have hq := Q_pos hp z
  have hr' := hr.1
  have heq : contrast p u * (2*r) = t^2 * (-r / Q (coeff p) z) := by
    simpa only [ray, t, hd, z, contrast, H, zero_pow (by norm_num : 2 ≠ 0), sub_zero,
      mul_zero, add_zero] using hs.symm
  rw [show t^2 = u^2 * width p^2 by unfold t; rw [sq_abs,mul_pow]] at heq
  unfold ratio
  field_simp at heq ⊢
  linarith

theorem ratio_bound (hp : p ∈ proper) {z : ℝ}
    (hz : |z - mode p| ≤ |u| * width p) :
    |ratio p z - 1| ≤ 2 * |u| / sqrt (2*p 2) + |u|^2 / (2*p 2) := by
  have hm' : 0 < p 2 := by linarith [hp.2]
  have hm : 0 < 2*p 2 := by linarith [hp.2]
  have hw := width_pos hp
  have hs := sqrt_pos.mpr hm
  let a := z - mode p
  let b := mode p - p 0
  have hb : |b| ≤ sqrt (2*p 2) * width p := loc_width hp
  have he : ratio p z - 1 = (2*a*b + a^2) / ((2*p 2)*width p^2) := by
    unfold ratio a b
    rw [width_sq hp, Q_eq hp, Q_eq hp]
    have h := hp.1
    field_simp
    ring
  rw [he, abs_div, abs_of_pos (by positivity : 0 < 2 * p 2 * width p^2)]
  calc
    _ ≤ (2 * (|u| * width p) * (sqrt (2*p 2) * width p) + (|u| * width p)^2) /
        ((2*p 2) * width p^2) := by
      apply div_le_div_of_nonneg_right _ (by positivity)
      refine (abs_add_le _ _).trans ?_
      rw [abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ) < 2),abs_pow]
      have ha : |a| ≤ |u| * width p := hz
      gcongr
    _ = _ := by
      field_simp
      nlinarith [congrArg (fun b ↦ b * |u|) (sq_sqrt hm.le)]

theorem root_limit (hm : Tendsto (fun i ↦ P i 2) l atTop) :
    Tendsto (fun i ↦ sqrt (2 * P i 2)) l atTop :=
  tendsto_sqrt_atTop.comp (Tendsto.const_mul_atTop two_pos hm)

theorem shape_limit (hp : ∀ᶠ i in l, P i ∈ proper) (hm : Tendsto (fun i ↦ P i 2) l atTop)
    {U : ι → ℝ} (hu : Tendsto U l (𝓝 u)) :
    Tendsto (fun i ↦ contrast (P i) (U i)) l (𝓝 (-u^2 / 2)) := by
  have hx (i : ι) : ∃ z, P i ∈ proper →
      |z - mode (P i)| ≤ |U i| * width (P i) ∧
      contrast (P i) (U i) = -(U i)^2 / (2 * ratio (P i) z) := by
    by_cases h : P i ∈ proper
    · obtain ⟨z,hz⟩ := intermediate h (U i)
      exact ⟨z,fun _ ↦ hz⟩
    exact ⟨0,fun h' ↦ (h h').elim⟩
  choose z hz using hx
  have hr : Tendsto (fun i ↦ ratio (P i) (z i)) l (𝓝 1) := by
    apply tendsto_iff_dist_tendsto_zero.mpr
    have hb := ((hu.abs.const_mul 2).div_atTop (root_limit hm)).add
      ((hu.abs.pow 2).div_atTop (Tendsto.const_mul_atTop two_pos hm))
    rw [zero_add] at hb
    refine squeeze_zero' (.of_forall fun _ ↦ dist_nonneg) ?_ hb
    filter_upwards [hp] with i hi
    rw [Real.dist_eq]
    exact ratio_bound hi (hz i hi).1
  have ht := (hu.pow 2).neg.div (hr.const_mul 2) (by norm_num)
  rw [mul_one] at ht
  exact ht.congr' (hp.mono fun i hi ↦ (hz i hi).2.symm)

end Power

end
end Asymptotics.PearsonIV.Mixed
end
