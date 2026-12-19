module

public import Asymptotics.Families.GB2CubicHalfLine
public import Asymptotics.Families.HuberGaussianWindow
import all Asymptotics.Families.GB2CubicHalfLine

set_option linter.style.header false

/-! # A positive, unique Huber optimum on the half-line

Coherence makes crossings of the cubic envelope on nested windows
increasing events. A uniform probability bound therefore controls all
widths at once. The global criterion decays to minus infinity, so its
unique compact maximizers eventually agree.

## Deviations

The result assumes coherent Gaussian sections with the specified cubic
drift and a uniform probability bound for crossing a cubic envelope.
-/

public section
open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.HuberHalfLine
open RateupGlobalWindows
open GB2Cubic (Window Paths Field cap cap_pos width width_surj sectionPath section_eq
  section_continuous UniqueBest unique_meas localReport pick pick_meas Solved solve)

private theorem decay (H : ProbabilityMeasure Field)
    (hcoh : ∀ᵐ f ∂(H : Measure Field), Coherent f)
    (hbound : ∃ c > (0 : ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ B : ℝ, ∀ j,
      (H : Measure Field) {f | ∃ t : Window, B - c * width (cap j) t ^ 3 < sectionPath j f t} ≤ η) :
    ∀ᵐ f ∂(H : Measure Field), Tendsto (globalValue f) atTop atBot := by
  obtain ⟨c,hc,h⟩ := hbound
  rw [ae_iff]
  apply le_antisymm _ bot_le
  apply ENNReal.le_of_forall_pos_le_add
  intro η hη _
  obtain ⟨B,hB⟩ := h (η : ℝ≥0∞) (by exact_mod_cast hη)
  let E (j : ℕ) := {f : Field | ∃ u ∈ Icc 0 (cap j), B - c*u^3 < globalValue f u}
  have hmono : Monotone E := by
    rintro i j hij f ⟨u,hu,he⟩
    exact ⟨u,⟨hu.1,hu.2.trans (radius_mono hij)⟩,he⟩
  have hE : (H : Measure Field) (⋃ j, E j) ≤ (η : ℝ≥0∞) := by
    rw [hmono.measure_iUnion]
    apply iSup_le
    intro j
    refine (measure_mono_ae ?_).trans (hB j)
    filter_upwards [hcoh] with f hf
    rintro ⟨u,hu,hu'⟩
    obtain ⟨t,rfl⟩ := width_surj (cap_pos j) hu
    exact ⟨t,by rwa [section_eq hf]⟩
  rw [bot_eq_zero,zero_add]
  refine (measure_mono ?_).trans hE
  intro f hf
  by_contra hnot
  apply hf
  have hglobal (u : ℝ) (hu : 0 ≤ u) : globalValue f u ≤ B - c*u^3 := by
    obtain ⟨j,hj⟩ := (radius_tendsto.eventually (eventually_ge_atTop u)).exists
    exact le_of_not_gt fun ht ↦ hnot (mem_iUnion.mpr ⟨j,u,⟨hu,hj⟩,ht⟩)
  refine tendsto_atBot.mpr fun a ↦ ?_
  filter_upwards [eventually_ge_atTop (1 : ℝ),eventually_ge_atTop ((B-a)/c)] with u hu hu'
  have h3 : u ≤ u^3 := by nlinarith [mul_le_mul_of_nonneg_left hu (sq_nonneg u)]
  exact (hglobal u (zero_le_one.trans hu)).trans
    (by linarith only [(div_le_iff₀ hc).mp (hu'.trans h3)])

theorem solved (H : ProbabilityMeasure Field) {k : ℝ} (hk : 0 < k)
    (hcoh : ∀ᵐ f ∂(H : Measure Field), Coherent f)
    (hsec : ∀ j, ∃ (C : Window → Window → ℝ) (Q : ProbabilityMeasure Paths),
      CubicGaussian.Conditions (cap j) k C ∧ CubicGaussian.Marginals C Q ∧
      (H : Measure Field).map (sectionPath j) =
        (Q : Measure Paths).map (fun g ↦ g + CubicGaussian.penalty (cap j) k))
    (hbound : ∃ c > (0 : ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ B : ℝ, ∀ j,
      (H : Measure Field) {f | ∃ t : Window, B - c * width (cap j) t ^ 3 < sectionPath j f t} ≤ η) :
    ∀ᵐ f ∂(H : Measure Field), Solved f := by
  have hw : ∀ᵐ f ∂(H : Measure Field), ∀ j, UniqueBest (sectionPath j f) ∧
      0 < (localReport j f).1 ∧ 0 < (localReport j f).2 := by
    apply ae_all_iff.mpr
    intro j
    obtain ⟨C,Q,hC,hm,he⟩ := hsec j
    let S := {g : Paths | UniqueBest g ∧ 0 < (pick j g).1 ∧ 0 < (pick j g).2}
    have hS : MeasurableSet S := unique_meas.inter
      ((measurableSet_lt measurable_const (pick_meas j).fst).inter
        (measurableSet_lt measurable_const (pick_meas j).snd))
    change ∀ᵐ f ∂(H : Measure Field), sectionPath j f ∈ S
    apply (ae_map_iff (p := fun g ↦ g ∈ S) (section_continuous j).measurable.aemeasurable hS).mp
    rw [he]
    apply (ae_map_iff (p := fun g ↦ g ∈ S) (measurable_id.add measurable_const).aemeasurable hS).mpr
    filter_upwards [CubicGaussian.unique hC hm (cap_pos j) hk (CubicGaussian.penalty (cap j) k),
      CubicGaussian.positive hC hm (cap_pos j) hk] with g hu hp
    exact ⟨hu,hp⟩
  filter_upwards [hcoh,hw,decay H hcoh hbound] with f hf hu ht
  exact solve hf hu ht

end Asymptotics.HuberHalfLine
end
