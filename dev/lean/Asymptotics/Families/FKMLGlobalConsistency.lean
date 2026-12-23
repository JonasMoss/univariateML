module

public import Asymptotics.Families.FKMLGlobalNuisance
public import Asymptotics.Families.FKMLGlobalCompact
public import Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Simultaneous consistency on the fitted FKML square

Location and scale confinement reduce exterior exclusion to a compact
set separated from the true parameter. The same high-probability event
controls every competitor within one unit of the true total log likelihood.

## Deviations
The true shapes are both fractional. No measurable selection is needed
for this uniform statement.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {t r : ℝ} {S : Set Chart}

/-- Compact trapping box in ordinary scale coordinates. -/
def trap (M H : ℝ) : Set Chart :=
  (Icc (-M) M ×ˢ Icc (exp (-H)) (exp H)) ×ˢ (Icc (-1) 1 ×ˢ Icc (-1) 1)

theorem trap_compact (M H : ℝ) : IsCompact (trap M H) :=
  (isCompact_Icc.prod isCompact_Icc).prod (isCompact_Icc.prod isCompact_Icc)

theorem trap_domain (M H : ℝ) : trap M H ⊆ domain :=
  fun _ h ↦ ⟨(exp_pos _).trans_le h.1.2.1,h.2⟩

theorem mem_trap {q : Chart} {M H : ℝ} (hq : q ∈ domain)
    (hm : |q.1.1| ≤ M) (hh : |log q.1.2| ≤ H) : q ∈ trap M H := by
  have hl := abs_le.mp hh
  refine ⟨⟨abs_le.mp hm,?_,?_⟩,hq.2⟩
  · exact (exp_le_exp.mpr hl.1).trans_eq (exp_log hq.1)
  · exact (exp_log hq.1).symm.trans_le (exp_le_exp.mpr hl.2)

/-- Strict uniform exterior gap in mean log likelihood. -/
theorem global_exclusion (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (sample : IIDSample P (gapLaw t r)) (hS : IsOpen S) (hts : trueParam t r ∈ S) :
    ∃ δ > 0, Excludes P (extendedMeanGap sample
      (fun x ↦ log (density x (trueParam t r))) logE) (domain \ S) δ := by
  obtain ⟨M,H,_,_,hn⟩ := nuisance_excludes ht hr (density_measurable (true_mem ht hr)) sample
  have hA : IsCompact (trap M H \ S) := (trap_compact M H).diff hS
  obtain ⟨δ,hδ,hc⟩ := compact_exclusion ht hr sample hA
    (fun _ h ↦ trap_domain M H h.1) (fun h ↦ h.2 hts)
  refine ⟨_,lt_min (by norm_num : (0:ℝ) < 1/2) hδ,(hn.union hc).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ trap M H
  · exact Or.inr ⟨h,hq.2⟩
  exact Or.inl ⟨hq.1,fun hb ↦ h (mem_trap hq.1 hb.1 hb.2)⟩

/-- Every competitor within one log unit of the truth lies simultaneously
in any prescribed open neighborhood, with probability tending to one. -/
theorem global_consistency (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (sample : IIDSample P (gapLaw t r)) (hS : IsOpen S) (hts : trueParam t r ∈ S) :
    ∀ᶠ i in highProbability P, ∀ q ∈ domain,
      extendedTotal sample logE i.1 i.2 (trueParam t r) ≤
        extendedTotal sample logE i.1 i.2 q + 1 → q ∈ S := by
  obtain ⟨δ,hδ,he⟩ := global_exclusion ht hr sample hS hts
  have hp : ∀ᵐ x ∂gapLaw t r,
      logE x (trueParam t r) = (log (density x (trueParam t r)) : EReal) := by
    filter_upwards [true_positive ht hr] with x hx
    exact ite_eq_right hx.ne'
  obtain ⟨G,hG,h⟩ := he.benchmark hδ.le hp
  have hgood : ∀ᶠ i in highProbability P, i.2 ∈ G i.1 := highProbability_iff.mpr hG
  filter_upwards [hgood,highProbability_atTop P
    ((tendsto_natCast_atTop_atTop.atTop_mul_const hδ).eventually
      (eventually_ge_atTop 1))] with i hi hn
  intro q hq hfit
  by_contra hs
  have h1 : (1 : EReal) ≤ ((i.1 : ℝ) * δ : ℝ) := by exact_mod_cast hn
  exact (h _ _ hi q ⟨hq,hs⟩).not_ge (hfit.trans (add_le_add le_rfl h1))

end Asymptotics.FKMLGlobal
