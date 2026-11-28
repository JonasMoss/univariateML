module

public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.SpecialFunctions.Log.Basic

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

namespace UnivariateML.D7Trace

open Set

/-- A covariance matrix with trace below one makes the profiled
curvature of its difference from the identity strictly negative. -/
theorem schur_complement_neg {v w c : ℝ} (hv : 0 ≤ v) (hw : 0 ≤ w)
    (hc : c^2 ≤ v*w) (htrace : v+w < 1) :
    v-1+c^2/(1-w) < 0 := by
  have hp : 0 < 1-w := by linarith
  have hBound : c^2/(1-w) ≤ v*w/(1-w) :=
    div_le_div_of_nonneg_right hc hp.le
  have h : v-1+v*w/(1-w) < 0 := by
    have he : v-1+v*w/(1-w) = (v+w-1)/(1-w) := by
      field_simp [hp.ne']
      ring
    rw [he]
    exact div_neg_of_neg_of_pos (by linarith) hp
  linarith

/-- A profile score with negative curvature below the cutoff and a
strictly negative upper tail has at most one positive stationary shape. -/
theorem stationary_unique_of_trace (P : ℝ → ℝ) {A : ℝ}
    (hupper : ∀ a ≥ A, 0 < a → deriv P a < 0)
    (hcurv : ∀ a ∈ Ioo 0 A, ∃ v w c s : ℝ,
      0 ≤ v ∧ 0 ≤ w ∧ c^2 ≤ v*w ∧ v+w < 1 ∧ 0 < s ∧
        HasDerivAt (deriv P) (s * (v-1+c^2/(1-w))) a) :
    {a ∈ Ioi (0 : ℝ) | deriv P a = 0}.Subsingleton := by
  have hanti : StrictAntiOn (deriv P) (Ioo 0 A) := by
    apply strictAntiOn_of_deriv_neg (convex_Ioo 0 A)
    · intro a ha
      obtain ⟨v,w,c,s,hv,hw,hc,htrace,hs,hderiv⟩ := hcurv a ha
      exact hderiv.continuousAt.continuousWithinAt
    · intro a ha
      rw [interior_Ioo] at ha
      obtain ⟨v,w,c,s,hv,hw,hc,htrace,hs,hderiv⟩ := hcurv a ha
      rw [hderiv.deriv]
      exact mul_neg_of_pos_of_neg hs (schur_complement_neg hv hw hc htrace)
  intro a ha b hb
  have ha' : a ∈ Ioo 0 A := ⟨ha.1, lt_of_not_ge fun h ↦ (hupper a h ha.1).ne ha.2⟩
  have hb' : b ∈ Ioo 0 A := ⟨hb.1, lt_of_not_ge fun h ↦ (hupper b h hb.1).ne hb.2⟩
  exact hanti.injOn ha' hb' (ha.2.trans hb.2.symm)

end UnivariateML.D7Trace
end
