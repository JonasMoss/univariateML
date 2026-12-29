module

public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Tactic

set_option linter.style.header false

/-! # Integrated logarithmic cost at FKML contact, issue #142

The primitive extends continuously to zero, so a derivative bound on
the open interval also gives a comparison from the contact itself.
-/

public section
noncomputable section
open Real Set
namespace Asymptotics.FKMLContact

theorem left_cost {l d : ℝ} {F : ℝ → ℝ} (hl : 0 ≤ l) (hd : d ∈ Ioc (0:ℝ) 1)
    (hle : l ≤ d) (hc : ContinuousOn F (Icc l d))
    (h : ∀ u ∈ Ioo l d, ∃ D, HasDerivAt F D u ∧ -(500*(1+|log u|)) ≤ D) :
    F l ≤ F d + 500*d*(2+|log d|) := by
  let G := fun u ↦ F u + 500*(2*u-u*log u)
  have hg : ContinuousOn G (Icc l d) := hc.add
    (continuous_const.mul ((continuous_const.mul continuous_id').sub continuous_mul_log)).continuousOn
  have hG (u : ℝ) (hu : u ∈ Ioo l d) : ∃ E, HasDerivAt G E u ∧ 0 ≤ E := by
    obtain ⟨D,hD,hb⟩ := h u hu
    have hu0 := hl.trans_lt hu.1
    have he := hD.add ((((hasDerivAt_id' u).const_mul 2).sub
      ((hasDerivAt_id' u).mul (hasDerivAt_log hu0.ne'))).const_mul 500)
    rw [abs_of_nonpos (log_nonpos hu0.le (hu.2.le.trans hd.2))] at hb
    refine ⟨_,he,?_⟩
    rw [mul_inv_cancel₀ hu0.ne']
    linarith
  have hm : MonotoneOn G (Icc l d) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _) hg <;> rw [interior_Icc]
    · intro u hu
      obtain ⟨_,hE,_⟩ := hG u hu
      exact hE.differentiableAt.differentiableWithinAt
    intro u hu
    obtain ⟨_,hE,hE'⟩ := hG u hu
    rwa [hE.deriv]
  have h' := hm (left_mem_Icc.mpr hle) (right_mem_Icc.mpr hle) hle
  unfold G at h'
  rw [abs_of_nonpos (log_nonpos hd.1.le hd.2)]
  linarith only [h',hl,mul_nonpos_of_nonneg_of_nonpos hl (log_nonpos hl (hle.trans hd.2))]

end Asymptotics.FKMLContact
