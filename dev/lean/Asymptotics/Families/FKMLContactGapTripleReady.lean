module

public import Asymptotics.Families.FKMLContactGapTripleFit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Feasibility of fitted and trial steps at a pinned FKML contact, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
namespace Asymptotics.FKMLContact.Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

theorem continuous_fitStep (t : ℝ) : Continuous (fitStep t) := by
  change Continuous (WithLp.toLp 2 ∘ fun q : Chart ↦ ![q.1.2-1,q.2.2-t])
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp <;> fun_prop

include ht

theorem fit_ready (h : GlobalFit s t locScaleOpposite Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      (Q n w).1.1-(Q n w).1.2 = sampleMin (leftGaps s 1 t) n w ∧
      (Q n w).2.2 < 1 ∧ shifted t (fitStep t (Q n w)) ∈ domain := by
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  filter_upwards [pin_ae hr s (f:=locScaleOpposite) rfl rfl h,
    fit_tendsto s ⟨hr.1,hr.2.le⟩ h,h] with w hp hc hf
  have hu : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := hc.snd_nhds.snd_nhds
  filter_upwards [hp,hu.eventually_lt_const hr.2,eventually_ge_atTop 3] with n hn hb hn'
  have hq := (hf n hn').1.1
  refine ⟨hn,hb,shifted_domain ?_ ?_⟩
  · simpa [fitStep] using hq.1
  · simpa [fitStep] using (show (Q n w).2.2 ∈ Ico (-1:ℝ) 1 from ⟨hq.2.2.1,hb⟩)

theorem fit_step_zero (h : GlobalFit s t locScaleOpposite Q) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ fitStep t (Q n w)) atTop (𝓝 0) := by
  filter_upwards [fit_tendsto s ⟨ht.1,by linarith [ht.2]⟩ h] with w hw
  have he : fitStep t (trueParam 1 t) = 0 := by
    ext i
    fin_cases i <;> simp [fitStep,trueParam]
  rw [← he]
  exact ((continuous_fitStep t).tendsto _).comp hw

theorem trial_ready (R : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ v : V, ‖v‖ ≤ R → (t = -1 → 0 ≤ v 1) →
      t+((√(n:ℝ))⁻¹ • v) 1 ∈ Ico (-1:ℝ) 1 := by
  have hl : Tendsto (fun n : ℕ ↦ R/√(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hlower : ∀ᶠ n : ℕ in atTop, t = -1 ∨ R/√(n:ℝ) < t+1 := by
    rcases ht.1.eq_or_lt with he|he
    · exact Eventually.of_forall fun _ ↦ Or.inl he.symm
    exact (hl.eventually_lt_const (by linarith : 0 < t+1)).mono fun _ hn ↦ Or.inr hn
  filter_upwards [hlower,hl.eventually_lt_const (by linarith [ht.2] : 0 < 1-t)]
    with n hn hu v hv hb
  have hp : |v 1| ≤ R := (PiLp.norm_apply_le v 1).trans hv
  have hm : |v 1/√(n:ℝ)| ≤ R/√(n:ℝ) := by
    rw [abs_div,abs_of_nonneg (sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right hp (sqrt_nonneg _)
  change t+(√(n:ℝ))⁻¹ * v 1 ∈ Ico (-1:ℝ) 1
  rw [← div_eq_inv_mul]
  refine ⟨?_,by linarith [(abs_le.mp hm).2]⟩
  rcases hn with he|he
  · exact ht.1.trans (le_add_of_nonneg_right (div_nonneg (hb he) (sqrt_nonneg _)))
  linarith [(abs_le.mp hm).1]

end Asymptotics.FKMLContact.Triple
