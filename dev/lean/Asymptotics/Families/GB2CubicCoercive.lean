module

public import Asymptotics.Families.GB2CubicNested

set_option linter.style.header false

/-! # A cubic upper bound for the entire limiting criterion

An open crossing event transfers the empirical likelihood bound
to each compact limit with the same constants. On the common path
these events increase with window size. Thus almost surely the path
is bounded above by a finite intercept minus a fixed cubic penalty.

## Deviations

The bound concerns the drifted likelihood on nonnegative widths.
The intercept is random and no moment bound on it is asserted.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit
open RateupGlobalWindows hiding radius radius_pos

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ} {H : Measure Field} [IsProbabilityMeasure H]

private theorem window_bound (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    (hw : Windows hA hB s H) :
    ∃ k > (0:ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ K : ℝ, ∀ j,
      H {f | ∃ p : Window, K - k * width (cap j) p ^ 3 < sectionPath j f p} ≤ η := by
  obtain ⟨b,k,hb,hk,h⟩ := joint_upper hA hB s
  refine ⟨k,hk,?_⟩
  intro η hη
  obtain ⟨K,_,hK⟩ := h η hη
  refine ⟨K,?_⟩
  intro j
  let E := {g : Paths | ∃ p : Window, K - k * width (cap j) p ^ 3 < g p}
  have he : IsOpen E := by
    simp only [E,ofPred_exists]
    exact isOpen_iUnion fun p ↦ isOpen_lt continuous_const (continuous_eval_const p)
  have hl := hw j
  let L := likelihood hA hB (cap_pos j) s
  have hlim : (H.map (sectionPath j)) E ≤ liminf (fun n ↦ (P.map (L n)) E) atTop :=
    ProbabilityMeasure.le_liminf_measure_open_of_tendsto hl.tendsto he
  rw [Measure.map_apply (section_continuous j).measurable he.measurableSet] at hlim
  refine hlim.trans (liminf_le_of_frequently_le (Eventually.frequently ?_))
  have hr : Tendsto (fun n ↦ (step n * cap j)^3) atTop (𝓝 0) := by
    simpa using (((tendsto_nhdsWithin_iff.mp step_limit).1.mul_const (cap j)).pow 3)
  filter_upwards [hK,eventually_gt_atTop 0,hr.eventually (gt_mem_nhds hb)] with n hn hn' hr'
  rw [Measure.map_apply_of_aemeasurable (hl.forall_aemeasurable n) he.measurableSet]
  refine (measure_mono ?_).trans hn.le
  rintro ω ⟨p,hp⟩
  have ht := scaled_width (cap_pos j) n p
  refine ⟨center,fixedTruth_mem (sharpModel A B),_,ht,?_,?_⟩
  · simp only [energy,sub_self,norm_zero,zero_pow (by decide : 2 ≠ 0),zero_add]
    exact (pow_le_pow_left₀ ht (mul_le_mul_of_nonneg_left
      (width_bounds (cap_pos j) p).2 (step_nonneg n)) 3).trans hr'.le
  · have heq : n * energy center (step n * width (cap j) p) = width (cap j) p ^ 3 := by
      simp only [energy,sub_self,norm_zero,zero_pow (by decide : 2 ≠ 0),zero_add,
        mul_pow,← mul_assoc,step_cube hn',one_mul]
    change K - k * width (cap j) p ^ 3 < likelihood hA hB (cap_pos j) s n ω p at hp
    rw [heq,regular_center,joint_gain,add_sub_cancel_left]
    rw [gain_path] at hp
    exact hp.le

theorem cubic_envelope (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    (hh : HalfLaw A B H) (hw : Windows hA hB s H) :
    ∃ k > (0:ℝ), ∀ᵐ f ∂H, ∃ K : ℝ, ∀ u : ℝ, 0 ≤ u → globalValue f u ≤ K - k*u^3 := by
  obtain ⟨k,hk,h⟩ := window_bound hA hB s hw
  refine ⟨k,hk,?_⟩
  rw [ae_iff]
  apply le_antisymm _ bot_le
  apply ENNReal.le_of_forall_pos_le_add
  intro η hη _
  obtain ⟨K,hK⟩ := h (η:ℝ≥0∞) (by exact_mod_cast hη)
  let E (j : ℕ) := {f : Field | ∃ u ∈ Icc 0 (cap j), K - k*u^3 < globalValue f u}
  have hmono : Monotone E := by
    rintro i j hij f ⟨u,hu,he⟩
    exact ⟨u,⟨hu.1,hu.2.trans (radius_mono hij)⟩,he⟩
  have he : H (⋃ j, E j) ≤ (η:ℝ≥0∞) := by
    rw [hmono.measure_iUnion]
    apply iSup_le
    intro j
    refine (measure_mono_ae ?_).trans (hK j)
    filter_upwards [hh.coherent] with f hf
    rintro ⟨u,hu,hu'⟩
    obtain ⟨p,rfl⟩ := width_surj (cap_pos j) hu
    exact ⟨p,by rwa [section_eq hf]⟩
  rw [bot_eq_zero,zero_add]
  refine (measure_mono ?_).trans he
  intro f hf
  by_contra hnot
  apply hf
  refine ⟨K,?_⟩
  intro u hu
  obtain ⟨j,hj⟩ := (radius_tendsto.eventually (eventually_ge_atTop u)).exists
  exact le_of_not_gt fun ht ↦ hnot (mem_iUnion.mpr ⟨j,u,⟨hu,hj⟩,ht⟩)

theorem coercive (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    (hh : HalfLaw A B H) (hw : Windows hA hB s H) :
    ∀ᵐ f ∂H, Tendsto (globalValue f) atTop atBot := by
  obtain ⟨k,hk,h⟩ := cubic_envelope hA hB s hh hw
  filter_upwards [h] with f hf
  obtain ⟨K,hK⟩ := hf
  refine tendsto_atBot.mpr fun a ↦ ?_
  filter_upwards [eventually_ge_atTop (1:ℝ),eventually_ge_atTop ((K-a)/k)] with u hu hu'
  have h3 : u ≤ u^3 := by nlinarith [mul_le_mul_of_nonneg_left hu (sq_nonneg u)]
  exact (hK u (zero_le_one.trans hu)).trans
    (by linarith only [(div_le_iff₀ hk).mp (hu'.trans h3)])

end Asymptotics.GB2Cubic
end
