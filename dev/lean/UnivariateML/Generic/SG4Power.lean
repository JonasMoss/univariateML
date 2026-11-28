module

public import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false

/-! # Two-term weighted power minimization -/

@[expose] public section

open Real

namespace UnivariateML.SG4Power

private theorem powered_weight {q w A : ℝ} (hq : 1 < q) (hw : 0 < w) (hA : 0 < A) :
    let α := (w/A)^(1/(q-1))
    A*α^q = w*α := by
  intro α
  have ha : 0 < α := rpow_pos_of_pos (div_pos hw hA) _
  have hpow : α^(q-1) = w/A := by
    change ((w/A)^(1/(q-1)))^(q-1) = w/A
    rw [← rpow_mul (div_nonneg hw.le hA.le),one_div,inv_mul_cancel₀ (sub_pos.mpr hq).ne',
      rpow_one]
  rw [show q=q-1+1 by ring,rpow_add ha,rpow_one,hpow]
  field_simp

/-- Optimizing two positive multiplicities subject to a weighted linear
distance constraint gives the generalized power-mean denominator. -/
theorem two_term_bound {q w A B x y : ℝ} (hq : 1 < q)
    (hw : 0 < w) (hw' : w < 1) (hA : 0 < A) (hB : 0 < B)
    (hx : 0 ≤ x) (hy : 0 ≤ y) :
    let α := (w/A)^(1/(q-1))
    let β := ((1-w)/B)^(1/(q-1))
    let d := w*α + (1-w)*β
    (w*x+(1-w)*y)^q / d^(q-1) ≤ A*x^q+B*y^q := by
  intro α β d
  have h₁ : 0 < 1-w := sub_pos.mpr hw'
  have ha : 0 < α := rpow_pos_of_pos (div_pos hw hA) _
  have hb : 0 < β := rpow_pos_of_pos (div_pos h₁ hB) _
  have hd : 0 < d := add_pos (mul_pos hw ha) (mul_pos h₁ hb)
  have hα : A*α^q = w*α := powered_weight hq hw hA
  have hβ : B*β^q = (1-w)*β := powered_weight hq h₁ hB
  obtain ⟨_,hc⟩ := convexOn_rpow hq.le
  have hweights : w*α/d+(1-w)*β/d = 1 := by
    rw [← add_div]
    exact div_self hd.ne'
  have h := hc (div_nonneg hx ha.le) (div_nonneg hy hb.le)
    (div_nonneg (mul_nonneg hw.le ha.le) hd.le) (div_nonneg (mul_nonneg h₁.le hb.le) hd.le)
    hweights
  simp only [smul_eq_mul] at h
  have hl : w*α/d*(x/α)+(1-w)*β/d*(y/β) = (w*x+(1-w)*y)/d := by
    field_simp
  have hr₁ : w*α/d*(x/α)^q = A*x^q/d := by
    rw [div_rpow hx ha.le,← hα]
    field_simp [(rpow_pos_of_pos ha q).ne']
  have hr₂ : (1-w)*β/d*(y/β)^q = B*y^q/d := by
    rw [div_rpow hy hb.le,← hβ]
    field_simp [(rpow_pos_of_pos hb q).ne']
  rw [hl,hr₁,hr₂,← add_div,div_rpow (by positivity) hd.le] at h
  apply (div_le_iff₀ (rpow_pos_of_pos hd _)).mpr
  have H := (div_le_div_iff₀ (rpow_pos_of_pos hd q) hd).mp h
  rw [show d^q = d^(q-1)*d by nth_rw 1 [show q=q-1+1 by ring]; rw [rpow_add hd,rpow_one]] at H
  exact (mul_le_mul_iff_left₀ hd).mp (by simpa only [mul_assoc,mul_left_comm,mul_comm] using H)

/-- Scaling both optimized weights to satisfy the distance constraint
attains the two-term lower bound. -/
theorem two_term_eq {q w A B r : ℝ} (hq : 1 < q)
    (hw : 0 < w) (hw' : w < 1) (hA : 0 < A) (hB : 0 < B) (hr : 0 ≤ r) :
    let α := (w/A)^(1/(q-1))
    let β := ((1-w)/B)^(1/(q-1))
    let d := w*α+(1-w)*β
    A*(r*α/d)^q+B*(r*β/d)^q = r^q / d^(q-1) := by
  intro α β d
  have h₁ : 0 < 1-w := sub_pos.mpr hw'
  have ha : 0 < α := rpow_pos_of_pos (div_pos hw hA) _
  have hb : 0 < β := rpow_pos_of_pos (div_pos h₁ hB) _
  have hd : 0 < d := add_pos (mul_pos hw ha) (mul_pos h₁ hb)
  have hα : A*α^q = w*α := powered_weight hq hw hA
  have hβ : B*β^q = (1-w)*β := powered_weight hq h₁ hB
  rw [div_rpow (mul_nonneg hr ha.le) hd.le,div_rpow (mul_nonneg hr hb.le) hd.le,
    mul_rpow hr ha.le,mul_rpow hr hb.le,
    show A*(r^q*α^q/d^q)=r^q*(A*α^q)/d^q by ring,
    show B*(r^q*β^q/d^q)=r^q*(B*β^q)/d^q by ring,
    hα,hβ,← add_div,← mul_add]
  change r^q*d/d^q = _
  rw [show d^q = d^(q-1)*d by nth_rw 1 [show q=q-1+1 by ring]; rw [rpow_add hd,rpow_one]]
  field_simp [(rpow_pos_of_pos hd (q-1)).ne']

end UnivariateML.SG4Power
end
