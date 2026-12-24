module

public import Asymptotics.Families.FKMLFractionalResidual
public import Asymptotics.Families.FKMLJointCrossing
public import Asymptotics.Families.FKMLJointQuadrants
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Replacing the two fitted endpoints by crossing tests

The joint tail indicator of an accurate report disagrees with the
intersection of its two zero-threshold score crossings with vanishing
probability. A bounded score characteristic function preserves this transfer.

## Deviations
Accuracy is required here. The global likelihood supplies it separately.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.Pair

namespace Asymptotics.FKMLFractional

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r : ℝ}

private theorem nm {μ : Measure ℝ} (s : IIDSample P μ) (c α v a : ℝ) (n : ℕ) :
    NullMeasurableSet (crossing c α s v a n) P := by
  let r := scale c α n
  have hm : AEMeasurable (fun ω i ↦ s.obs i ω) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  have hf : MeasurableSet {f : ℕ → ℝ | feasible r n f v} := by
    simp only [feasible,ofPred_forall]
    exact MeasurableSet.iInter fun i ↦ MeasurableSet.iInter fun _ ↦
      measurableSet_lt measurable_const (by fun_prop)
  have hs : Measurable (fun f : ℕ → ℝ ↦ Edge.score μ α r n f v) := by
    unfold Edge.score
    fun_prop
  exact hm.nullMeasurable (hf.compl.union (measurableSet_lt measurable_const hs))

theorem pair_disagreement [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (Y : ℕ → Ω → ℝ × ℝ)
    (hY : ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ P.real {w |
      ¬ (Accurate (leftGaps s t r) n w (Y n w).1 ε ∧
         Accurate (rightGaps s t r) n w (Y n w).2 ε)}) atTop (𝓝 0)) (u v : ℝ) :
    let B (n : ℕ) := Y n ⁻¹' (Ioi u ×ˢ Ioi v)
    let A (n : ℕ) := crossing 1 (1 / t) (leftGaps s t r) u 0 n ∩
      crossing 1 (1 / r) (rightGaps s t r) v 0 n
    Tendsto (fun n ↦ P.real ((B n \ A n) ∪ (A n \ B n))) atTop (𝓝 0) := by
  dsimp only
  let B (n : ℕ) := Y n ⁻¹' (Ioi u ×ˢ Ioi v)
  let A (e : ℝ) (n : ℕ) := crossing 1 (1 / t) (leftGaps s t r) u e n ∩
    crossing 1 (1 / r) (rightGaps s t r) v e n
  let bad (e : ℝ) (n : ℕ) := {w | ¬ (Accurate (leftGaps s t r) n w (Y n w).1 e ∧
    Accurate (rightGaps s t r) n w (Y n w).2 e)}
  let F (e : ℝ) := (poissonLaw (1 / t)).real (poissonThresholdCrossing (1 / t) u e) *
    (poissonLaw (1 / r)).real (poissonThresholdCrossing (1 / r) v e)
  have hc {e : ℕ → ℝ} (he : Tendsto e atTop (𝓝 0)) :
      Tendsto (fun k ↦ F (e k)) atTop (𝓝 (F 0)) :=
    (poissonThresholdCrossing_zero_continuous (exponent ht).1 (exponent ht).2 u he).mul
      (poissonThresholdCrossing_zero_continuous (exponent hr).1 (exponent hr).2 v he)
  let e (k : ℕ) := ((k : ℝ) + 1)⁻¹
  have he : Tendsto e atTop (𝓝 0) :=
    (tendsto_atTop_add_const_right _ 1 tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  change Tendsto (fun n ↦ P.real ((B n \ A 0 n) ∪ (A 0 n \ B n))) atTop (𝓝 0)
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le measureReal_nonneg,?_⟩
  intro η hη
  have hneg : Tendsto (fun k ↦ -e k) atTop (𝓝 0) := by simpa using he.neg
  have hd := (hc hneg).sub (hc he)
  rw [sub_self] at hd
  obtain ⟨k,hk⟩ := (hd.eventually (gt_mem_nhds hη)).exists
  let ε := e k
  have hε : 0 < ε := by unfold ε e; positivity
  have hh := ((gap_crossing_pair s ht hr u v (-ε) (-ε)).sub
    (gap_crossing_pair s ht hr u v ε ε)).add (hY ε hε)
  rw [add_zero] at hh
  filter_upwards [hh.eventually (gt_mem_nhds hk)] with n hn
  have hmono {x y : ℝ} (h : x ≤ y) : A y n ⊆ A x n :=
    fun _ hw ↦ ⟨hw.1.imp_right (h.trans_lt ·),hw.2.imp_right (h.trans_lt ·)⟩
  have hs : (B n \ A 0 n) ∪ (A 0 n \ B n) ⊆ (A (-ε) n \ A ε n) ∪ bad ε n := by
    intro w hw
    apply or_iff_not_imp_right.mpr
    intro hgood
    have hg := not_not.mp (show ¬ ¬ _ from hgood)
    have h1 := bracket ht hg.1 u
    have h2 := bracket hr hg.2 v
    rcases hw with h|h
    · exact ⟨⟨h1.2 h.1.1,h2.2 h.1.2⟩,fun he ↦ h.2 (hmono hε.le he)⟩
    exact ⟨hmono (neg_nonpos.mpr hε.le) h.1,fun he ↦ h.2 ⟨h1.1 he.1,h2.1 he.2⟩⟩
  have hm : NullMeasurableSet (A ε n) P := (nm _ _ _ _ _ _).inter (nm _ _ _ _ _ _)
  have ha := measureReal_inter_add_sdiff₀ (μ := P) (s := A (-ε) n) hm
  rw [inter_eq_self_of_subset_right (hmono (neg_le_self hε.le))] at ha
  apply lt_of_le_of_lt ((measureReal_mono (μ := P) hs).trans (measureReal_union_le _ _))
  change P.real (A (-ε) n) - P.real (A ε n) + P.real (bad ε n) < η at hn
  linarith

open RealInnerProductSpace
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

theorem fitted_joint [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (Y : ℕ → Ω → ℝ × ℝ) (hm : ∀ n, AEMeasurable (Y n) P)
    (hl : LocalFits t r (orientedLeft s) (fun n w ↦ (Y n w).1))
    (hu : LocalFits r t (orientedRight s) (fun n w ↦ (Y n w).2))
    {G : ℝ → E} (hG : Measurable G) (h2 : MemLp G 2 unitLaw)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) Q) :
    let := poissonLaw_probability (1 / t)
    let := poissonLaw_probability (1 / r)
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / t)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / r)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
    TendstoInDistribution (fun n w ↦ (Y n w,normalizedScore s G n w)) atTop id (fun _ ↦ P)
      ((((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
        ((poissonLaw (1 / r)).map (poissonRoot (1 / r)))).prod Q) := by
  intro hQ hR hL hK
  apply Threshold.joint_of_quadrant_char hm hclt.forall_aemeasurable
  intro u v z
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [Measure.real, Measure.prod_prod, ENNReal.toReal_mul, ← Measure.real, ← Measure.real,
    root_tail_eq ((one_lt_div ht0).mpr ht.2) ((div_lt_iff₀ ht0).mpr (by linarith [ht.1])),
    root_tail_eq ((one_lt_div hr0).mpr hr.2) ((div_lt_iff₀ hr0).mpr (by linarith [hr.1]))]
  refine Window.mixed_tail_transfer
    (fun n ↦ (hm n).nullMeasurable (measurableSet_Ioi.prod measurableSet_Ioi))
    (fun n ↦ (nm _ _ _ _ _ _).inter (nm _ _ _ _ _ _)) _
    (fun n ↦ ?_) (fun n w ↦ by simp [Complex.norm_exp])
    (pair_disagreement s ht hr Y ?_ u v) ?_
  · have := hclt.forall_aemeasurable
    fun_prop
  · intro ε hε
    have l := residual ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hl hε
    have u := residual hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hu hε
    simpa only [Measure.real, Function.comp_def, ENNReal.toReal_zero] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (Face.highProbability_iff.mp (l.and u))
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have hr' : r ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [hr.1], hr.2⟩
  have ht'' : t ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [ht.1], ht.2.le⟩
  have hr'' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1], hr.2.le⟩
  exact fractional_mixed_pair s (leftGaps s t r) (rightGaps s t r)
    ((measurable_gap t r).comp measurable_inside)
    ((measurable_gap r t).comp (measurable_const.sub measurable_inside))
    (fun _ _ ↦ rfl) (fun _ _ ↦ rfl) one_pos (unit_le_gaps ht' hr')
    (gap_edge ht' hr'') (gap_density ht' hr'') ((one_lt_div ht'.1).mpr ht.2)
    ((div_lt_iff₀ ht'.1).mpr (by linarith [ht.1]))
    (gap_edge hr' ht'') (gap_density hr' ht'') ((one_lt_div hr'.1).mpr hr.2)
    ((div_lt_iff₀ hr'.1).mpr (by linarith [hr.1])) hG h2 hclt z u v 0 0

end Asymptotics.FKMLFractional
