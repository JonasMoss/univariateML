module

public import Asymptotics.Families.GenBetaJointBasic
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Attainment on unrestricted beta slices

Writing the support factor as a power of the positive part gives
continuity at contact. Any chart with a positive gap off a compact
neighborhood of truth therefore admits measurable global fits.

## Deviations

The moving-edge shape exceeds one. Attainment is on events with
probability tending to one. The exterior gap is an input here.
-/

@[expose] public section
open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GenBetaJoint
open GenBetaMoving GenBetaPowerLocal

variable {E Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {p : V} {φ : E → ℝ × V}

theorem density_eq_power (u x : ℝ) {v : V} (hv : v ∈ positiveDomain) (hq : 1 < v 2) :
    density u v x = exp (log (v 0) - UnivariateML.Beta.logBeta (v 1,v 2) - v 0*v 1*(x-u)) *
      (max (1 - exp (-(v 0*(x-u)))) 0) ^ (v 2 - 1) := by
  by_cases h : u < x
  · have hpos := sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hv.1 (sub_pos.mpr h))))
    rw [density_eq_kernel h, logKernel, exp_add, max_eq_left hpos.le, rpow_def_of_pos hpos,
      mul_comm (v 2 - 1)]
  · have hn := neg_nonneg.mpr (mul_nonpos_of_nonneg_of_nonpos hv.1.le
      (sub_nonpos.mpr (le_of_not_gt h)))
    rw [density, ite_eq_right h, max_eq_right (sub_nonpos.mpr (one_le_exp_iff.mpr hn)),
      Real.zero_rpow (sub_pos.mpr hq).ne', mul_zero]

variable [TopologicalSpace E]

theorem continuous_density_chart {f : ℝ → ℝ} (hf : Continuous f)
    (hc : Continuous φ) (hq : ∀ z, 1 < (φ z).2 2) :
    ContinuousOn (fun w : ℝ × E ↦ density (φ w.2).1 (φ w.2).2 (f w.1))
      (univ ×ˢ region φ) := by
  have hv := (hc.comp (continuous_snd (X := ℝ))).snd
  have hu := (hc.comp (continuous_snd (X := ℝ))).fst
  have hx := hf.comp (continuous_fst (Y := E) (X := ℝ))
  have h0 := (PiLp.continuous_apply 2 _ 0).comp hv
  have h1 := (PiLp.continuous_apply 2 _ 1).comp hv
  have h2 := (PiLp.continuous_apply 2 _ 2).comp hv
  intro w hw
  have hp : (φ w.2).2 ∈ positiveDomain := hw.2
  have hB := ((continuousOn_logBeta _ hp).continuousAt
    (isOpen_positiveDomain.mem_nhds hp)).comp
      (f := fun z : ℝ × E ↦ (φ z.2).2) (x := w) hv.continuousAt
  have hd := hx.sub hu
  have he := Real.continuous_exp.continuousAt.comp (((h0.continuousAt.log hp.1.ne').sub hB).sub
    (((h0.mul h1).mul hd).continuousAt))
  have hb := ((continuous_const (y := (1 : ℝ))).sub (Real.continuous_exp.comp (h0.mul hd).neg)).max
    (continuous_const (y := (0 : ℝ)))
  have h := ContinuousAt.mul he ((hb.continuousAt).rpow
    ((h2.sub (continuous_const (y := (1 : ℝ)))).continuousAt)
    (Or.inr (sub_pos.mpr (hq w.2))))
  exact h.continuousWithinAt.congr (fun z hz ↦ density_eq_power _ _ hz.2 (hq z.2))
    (density_eq_power _ _ hp (hq w.2))

omit [TopologicalSpace E] in
theorem criterion_log (φ : E → ℝ × V) (y : ℝ) (z : E) :
    criterion φ y z = ENNReal.log (ENNReal.ofReal
      (density (φ z).1 (φ z).2 (exp y))) := by
  rw [criterion, LocalRootExtended.densityLog, ENNReal.log_ofReal]
  split_ifs <;> first | rfl | linarith

theorem open_region (hc : Continuous φ) : IsOpen (region φ) :=
  isOpen_positiveDomain.preimage hc.snd

variable [MeasurableSpace E] [PolishSpace E] [BorelSpace E] [LocallyCompactSpace E]

/-- The observations for this rule are negative log distances to the
held endpoint (negative log observations for generalized beta). The chart
supplies absolute trial locations. No true moving endpoint is needed. -/
theorem data_rule (hc : Continuous φ) (hq : ∀ z, 1 < (φ z).2 2) (hne : (region φ).Nonempty) :
    let L := fun x z ↦ LocalRootExtended.densityLog (density (φ z).1 (φ z).2 x)
    ∃ a : (n : ℕ) → (Fin n → ℝ) → E, ∀ n, Measurable (a n) ∧
      ∀ x, a n x ∈ region φ ∧ ((∃ z ∈ region φ,
        IsMaxOn (fun w ↦ ∑ i, L (x i) w) (region φ) z) →
        IsMaxOn (fun w ↦ ∑ i, L (x i) w) (region φ) (a n x)) := by
  intro L
  have hσ : IsSigmaCompact (region φ) := by
    let := (open_region hc).locallyCompactSpace
    exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  refine exists_density_rule hσ hne
    (fun _ h _ _ ↦ (continuous_density_chart continuous_id hc hq).mono (Set.prod_mono_right h))
    ?_
  intro x z
  unfold L
  change LocalRootExtended.densityLog (density (φ z).1 (φ z).2 x) =
    ENNReal.log (ENNReal.ofReal (density (φ z).1 (φ z).2 x))
  rw [LocalRootExtended.densityLog, ENNReal.log_ofReal]
  split_ifs <;> first | rfl | linarith

theorem fit_of_exterior (hp : p ∈ positiveDomain) {b : E} (ht : φ b = (0, p))
    (hφ : Continuous φ) (hq : ∀ z, 1 < (φ z).2 2) (s : IIDSample P (law p))
    (hg : ∀ K ∈ 𝓝 b, ∃ δ > 0, ExteriorGap P (extendedTotal s (criterion φ)) (region φ) K δ) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion φ)) (region φ) m := by
  have hb : b ∈ region φ := by simpa [region, ht] using hp
  obtain ⟨K, hc, hK, hKD⟩ := exists_compact_subset (open_region hφ) hb
  obtain ⟨δ,hδ,g⟩ := hg K (mem_interior_iff_mem_nhds.mp hK)
  exact g.exists_exact_density s hδ.le hKD hc ⟨b, interior_subset hK⟩
    ((continuous_density_chart continuous_exp hφ hq).mono (Set.prod_mono_right hKD))
    (criterion_log φ)

end Asymptotics.GenBetaJoint
end
