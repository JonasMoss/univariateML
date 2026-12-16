module

public import Asymptotics.Families.EdgePhysical

set_option linter.style.header false

/-! # Identifiability of the right half law in the two-piece chart

The left tail distinguishes all positive left widths from the right
half law. The support then fixes the join, and the one-sided height
at the join fixes the right width.

## Deviations

The truth has join zero and right width one. Shape is fixed, with
either width of the competitor allowed to vanish.
-/

@[expose] public section

open Real Set Filter MeasureTheory
namespace Asymptotics.ThinEdge

variable {L φ : ℝ → ℝ} {c d a b : ℝ}

private theorem RadialLoss.right_continuous (h : RadialLoss L φ c) (hb : 0 < b) :
    ContinuousOn (fun x ↦ physicalDensity φ c x 0 0 b) (Ici 0) := by
  have hc : Continuous (fun x ↦ c * exp (physicalLog φ x 0 0 b)) := by
    have hf := h.cont
    unfold physicalLog
    fun_prop
  apply hc.continuousOn.congr
  intro x hx
  simp [physicalDensity,hb.ne',not_lt.mpr (mem_Ici.mp hx)]

theorem RadialLoss.physical_identifiable (h : RadialLoss L φ c)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hw : 0 < a + b)
    (heq : (fun x ↦ physicalDensity φ c x d a b) =ᵐ[volume]
      (fun x ↦ physicalDensity φ c x 0 0 1)) :
    d = 0 ∧ a = 0 ∧ b = 1 := by
  have witness (s t : ℝ) (hst : s < t) : ∃ x ∈ Ioo s t,
      physicalDensity φ c x d a b = physicalDensity φ c x 0 0 1 :=
    Measure.exists_mem_of_measure_ne_zero_of_ae (show volume (Ioo s t) ≠ 0 by
      rw [Real.volume_Ioo]; exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hst)).ne')
      (ae_restrict_of_ae heq)
  have hleft : a = 0 := by
    obtain ⟨x,hx,he⟩ := witness (min d 0 - 1) (min d 0) (by linarith)
    obtain ⟨hxd,hx0⟩ := lt_min_iff.mp hx.2
    by_contra hne
    simp [physicalDensity,hne,hxd.not_gt,hx0,h.peak.ne'] at he
  subst a
  have hb' : 0 < b := lt_of_le_of_ne hb (by intro he; linarith)
  have hd : d = 0 := by
    rcases lt_trichotomy d 0 with hd|hd|hd
    · obtain ⟨x,hx,he⟩ := witness d 0 hd
      simp [physicalDensity,hx.1.not_gt,hx.2,hb'.ne',h.peak.ne'] at he
    · exact hd
    · obtain ⟨x,hx,he⟩ := witness 0 d hd
      simp [physicalDensity,hx.1.not_gt,hx.2,h.peak.ne'] at he
  subst d
  refine ⟨rfl,rfl,?_⟩
  have hjoin := Measure.eqOn_of_ae_eq (ae_restrict_of_ae heq)
    (h.right_continuous hb') (h.right_continuous one_pos)
    (by rw [interior_Ici,closure_Ioi]) (mem_Ici.mpr le_rfl)
  have he : c * exp (-log b) = c := by
    simpa [physicalDensity,physicalLog,h.zero] using hjoin
  rw [exp_neg,exp_log hb',← div_eq_mul_inv,div_eq_iff hb'.ne'] at he
  exact mul_left_cancel₀ h.peak.ne' (he.symm.trans (mul_one c).symm)

end Asymptotics.ThinEdge
