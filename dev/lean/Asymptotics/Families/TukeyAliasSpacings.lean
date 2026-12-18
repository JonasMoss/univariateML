module

public import Asymptotics.Families.TukeyAliasProfileLaw
public import Asymptotics.Endpoint.UnitSpacing
import all Asymptotics.Threshold.Uniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform spacings on each admissible Tukey endpoint group

## Deviations

For a held center the distance to the nearer endpoint is itself
uniform. This folds both sides before removing a single minimum.
Only negligibility at n times the square root of n is asserted.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

open Face

def distance (held right : Bool) (u : ℝ) :=
  if held then 1 - |2*u-1| else if right then 1-u else u

def width (held : Bool) : ℝ := if held then 1 else 2

theorem distance_meas (held right : Bool) : Measurable (distance held right) := by
  unfold distance
  cases held <;> cases right <;> simp only [Bool.false_eq_true, ite_false, ite_true] <;> fun_prop

theorem distance_law (held right : Bool) :
    (uniformLaw 0 1).map (distance held right) = uniformLaw 0 1 := by
  let := uniformLaw_probability zero_lt_one
  have hm := distance_meas held right
  let : IsProbabilityMeasure ((uniformLaw 0 1).map (distance held right)) :=
    (Measure.isProbabilityMeasure_map_iff hm.aemeasurable).mpr inferInstance
  apply Measure.ext_of_Iic
  intro x
  rw [← compl_Ioi, measure_compl measurableSet_Ioi (measure_ne_top _ _),
    measure_compl measurableSet_Ioi (measure_ne_top _ _),
    measure_univ, measure_univ]
  congr 1
  rw [Measure.map_apply hm measurableSet_Ioi,
    show uniformLaw 0 1 = volume.restrict (Ioo (0:ℝ) 1) by simp [uniformLaw],
    Measure.restrict_apply (hm measurableSet_Ioi), Measure.restrict_apply measurableSet_Ioi]
  by_cases hx : x < 0
  · congr 1
    ext u
    simp only [mem_inter_iff, mem_preimage, mem_Ioi, mem_Ioo]
    cases held <;> cases right <;> simp [distance, lt_sub_comm (a := x), abs_lt] <;> grind
  have hp := le_of_not_gt hx
  rw [show Ioi x ∩ Ioo (0:ℝ) 1 = Ioo x 1 by ext; simp only [mem_inter_iff, mem_Ioo, mem_Ioi]; grind,
    Real.volume_Ioo]
  cases held
  · cases right
    · rw [show distance false false ⁻¹' Ioi x ∩ Ioo (0:ℝ) 1 = Ioo x 1 by
        ext; simp [distance]; grind, Real.volume_Ioo]
    rw [show distance false true ⁻¹' Ioi x ∩ Ioo (0:ℝ) 1 = Ioo 0 (1-x) by
      ext; simp [distance]; grind, Real.volume_Ioo, sub_zero]
  rw [show distance true right ⁻¹' Ioi x ∩ Ioo (0:ℝ) 1 = Ioo (x/2) (1-x/2) by
    ext u
    simp only [mem_inter_iff, mem_preimage, mem_Ioo, mem_Ioi, distance, ite_true,
      lt_sub_comm (a := x), abs_lt]
    constructor
    · rintro ⟨⟨h,h'⟩,_⟩
      constructor <;> linarith
    · rintro ⟨h,h'⟩
      constructor <;> constructor <;> linarith, Real.volume_Ioo]
  congr 1
  ring

theorem unit_edge : Edge.EdgeLaw (uniformLaw 0 1) 1 1 := by
  refine ⟨one_pos, one_pos, unit_ae.mono fun _ hu ↦ hu.1, ?_⟩
  apply tendsto_const_nhds.congr'
  filter_upwards [self_mem_nhdsWithin, (gt_mem_nhds one_pos : Iio (1:ℝ) ∈ 𝓝 0) |>.filter_mono
    nhdsWithin_le_nhds] with x hx hx'
  have h : 0 < x := hx
  have h' : x < 1 := hx'
  rw [measureReal_def, show uniformLaw 0 1 = volume.restrict (Ioo (0:ℝ) 1) by simp [uniformLaw],
    Measure.restrict_apply measurableSet_Iic, show Iic x ∩ Ioo (0:ℝ) 1 = Ioc 0 x by
      ext; simp; grind, Real.volume_Ioc, sub_zero, ENNReal.toReal_ofReal h.le,
    rpow_one, div_self h.ne']

theorem unit_density : Edge.EdgeDensity (uniformLaw 0 1) 1 1 (fun _ ↦ 1) := by
  refine ⟨measurable_const, fun _ ↦ zero_le_one, ⟨1, one_pos, ?_⟩, ?_⟩
  · simp [uniformLaw, restrict_Ioo_eq_restrict_Ioc, Measure.restrict_restrict]
  simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

def distances (U : IIDSample P (uniformLaw 0 1)) (held right : Bool) :
    IIDSample P (uniformLaw 0 1) := by
  let f := distance held right
  have hf := distance_meas held right
  exact { obs := fun i ω ↦ f (U.obs i ω)
          independent := U.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
          law := fun i ↦ by
            have ht : HasLaw f ((uniformLaw 0 1).map (distance held right)) (uniformLaw 0 1) :=
              ⟨hf.aemeasurable, rfl⟩
            rw [distance_law] at ht
            exact ht.comp (U.law i) }

def Sparse (n : ℕ) (D : Fin n → ℝ) (d a : ℝ) :=
  d ≤ 1/4 ∧ ∃ j, D j = d ∧ (∀ i ∈ Finset.univ.erase j, 0 < D i - d) ∧
    (∑ i ∈ Finset.univ.erase j, (D i-d)⁻¹) ≤ a * (n * √(n:ℝ))

theorem sparse (U : IIDSample P (uniformLaw 0 1)) {a : ℝ} (ha : 0 < a) :
    ∀ᶠ nw in highProbability P,
      Sparse nw.1 (fun i ↦ U.obs i nw.2) (sampleMin U nw.1 nw.2) a := by
  let := uniformLaw_probability zero_lt_one
  let : NullSingletonClass (uniformLaw 0 1) := by
    rw [show uniformLaw 0 1 = volume.restrict (Ioo (0:ℝ) 1) by simp [uniformLaw]]
    infer_instance
  have hs : ∀ᶠ nw in highProbability P, sampleMin U nw.1 nw.2 ≤ 1/4 := by
    rw [highProbability_iff]
    refine tendsto_order.mpr ⟨fun _ h ↦ (not_lt_of_ge bot_le h).elim, ?_⟩
    intro η hη
    obtain ⟨R, _, hr⟩ := boundedInProbability_of_limit (joint U) η hη
    filter_upwards [hr, tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (2*R)),
      eventually_gt_atTop 0] with n hn h hn'
    apply lt_of_le_of_lt _ hn
    apply measure_mono
    intro ω hw
    by_contra hh
    have hu : ‖input U n ω‖ ≤ R := le_of_not_gt hh
    simp only [input, Prod.norm_def, max_le_iff, Real.norm_eq_abs] at hu
    change ¬ sampleMin U n ω ≤ 1/4 at hw
    nlinarith [(le_abs_self _).trans hu.1.1, show 0 < (n:ℝ) from Nat.cast_pos.mpr hn']
  filter_upwards [hs, Endpoint.UnitProfile.residual_small unit_edge unit_density U ha,
    highProbability_atTop P (eventually_gt_atTop 0)] with nw h ht hn
  obtain ⟨j, hj, hg⟩ := ht
  have hh := hg 0 le_rfl
  simp only [add_zero] at hh
  have hp : 0 < (nw.1:ℝ) := Nat.cast_pos.mpr hn
  exact ⟨h, j, hj, hh.1, ((div_lt_iff₀ (by positivity)).mp hh.2).le⟩

end Asymptotics.TukeyLambdaRegular.Alias
end
end
