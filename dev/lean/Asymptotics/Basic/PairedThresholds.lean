module

public import Asymptotics.Basic.PositiveThresholds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Recovering a joint weak law from thresholds away from zero

Two convergent marginals give tightness. If probabilities of lower
rectangles converge to a candidate joint law at all thresholds away
from zero in the second coordinate, compactness identifies the joint
limit even if that coordinate has a mass at zero.

## Deviations

No independence assumption is made. The target is a probability
measure on two real coordinates.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.PositiveThresholds

noncomputable section

abbrev Plane := ℝ × ℝ

def box (a b : ℝ) : Set Plane := Iic a ×ˢ Iic b

theorem boxes {μ ν : Measure Plane} [IsFiniteMeasure μ] [IsFiniteMeasure ν]
    (h : ∀ a b, μ (box a b) = ν (box a b)) : μ = ν := by
  apply Measure.ext_prod
  intro S T hS hT
  have he (a : ℝ) : μ (Iic a ×ˢ T) = ν (Iic a ×ˢ T) := by
    let f (P : Measure Plane) := (P.restrict (Prod.fst ⁻¹' Iic a)).map Prod.snd
    have hf (P : Measure Plane) (A : Set ℝ) (ha : MeasurableSet A) :
        f P A = P (Iic a ×ˢ A) := by
      unfold f
      rw [Measure.map_apply measurable_snd ha,Measure.restrict_apply (measurable_snd ha),
        inter_comm]
      rfl
    have hh : f μ = f ν := by
      unfold f
      apply Measure.ext_of_Iic
      intro b
      exact (hf μ _ measurableSet_Iic).trans ((h a b).trans (hf ν _ measurableSet_Iic).symm)
    exact (hf μ T hT).symm.trans ((congrArg (fun P : Measure ℝ ↦ P T) hh).trans (hf ν T hT))
  let g (P : Measure Plane) := (P.restrict (Prod.snd ⁻¹' T)).map Prod.fst
  have hg (P : Measure Plane) (A : Set ℝ) (ha : MeasurableSet A) :
      g P A = P (A ×ˢ T) := by
    unfold g
    rw [Measure.map_apply measurable_fst ha,Measure.restrict_apply (measurable_fst ha)]
    rfl
  have hh : g μ = g ν := by
    unfold g
    apply Measure.ext_of_Iic
    intro a
    exact (hg μ _ measurableSet_Iic).trans ((he a).trans (hg ν _ measurableSet_Iic).symm)
  exact (hg μ S hS).symm.trans ((congrArg (fun P : Measure ℝ ↦ P S) hh).trans (hg ν S hS))

theorem approach (μ : Measure Plane) [IsFiniteMeasure μ] (a b : ℝ) :
    Tendsto (fun t ↦ μ (box (a+t) (b+t))) (𝓝[>] 0) (𝓝 (μ (box a b))) := by
  let f (p : Plane) := max (p.1-a) (p.2-b)
  have hm : Measurable f := by unfold f; fun_prop
  have he (t : ℝ) : μ.map f (Iic t) = μ (box (a+t) (b+t)) := by
    rw [Measure.map_apply hm measurableSet_Iic]
    congr 1
    ext p
    change max (p.1-a) (p.2-b) ≤ t ↔ p.1 ≤ a+t ∧ p.2 ≤ b+t
    rw [max_le_iff,sub_le_iff_le_add',sub_le_iff_le_add']
  have ht := right_zero (μ.map f)
  simp_rw [he,add_zero] at ht
  exact ht

theorem compare {μ ν : Measure Plane} [IsFiniteMeasure ν]
    (h : ∀ a b : ℝ, b ≠ 0 → μ (Iio a ×ˢ Iio b) ≤ ν (box a b)) (a b : ℝ) :
    μ (box a b) ≤ ν (box a b) := by
  apply ge_of_tendsto (approach ν a b)
  have he : ∀ᶠ t : ℝ in 𝓝[>] 0, b+t ≠ 0 := by
    rcases lt_or_ge b 0 with hb|hb
    · filter_upwards [mem_nhdsWithin_of_mem_nhds (gt_mem_nhds (neg_pos.mpr hb))] with t ht
      exact (show b+t < 0 by change t < -b at ht; linarith).ne
    filter_upwards [self_mem_nhdsWithin] with t ht
    exact (add_pos_of_nonneg_of_pos hb ht).ne'
  filter_upwards [he,self_mem_nhdsWithin] with t ht ht'
  refine le_trans (measure_mono ?_) (h _ _ ht)
  intro p hp
  exact ⟨lt_add_of_le_of_pos hp.1 ht',lt_add_of_le_of_pos hp.2 ht'⟩

theorem pair {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {X Y : ℕ → Ω → ℝ} {Q R : Measure ℝ} [IsProbabilityMeasure Q] [IsProbabilityMeasure R]
    {J : Measure Plane} [IsProbabilityMeasure J]
    (hx : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hy : TendstoInDistribution Y atTop id (fun _ ↦ P) R)
    (he : ∀ a b : ℝ, b ≠ 0 →
      Tendsto (fun n ↦ P {ω | X n ω ≤ a ∧ Y n ω ≤ b}) atTop (𝓝 (J (box a b)))) :
    TendstoInDistribution (fun n ω ↦ (X n ω,Y n ω)) atTop id (fun _ ↦ P) J := by
  let Z n ω := (X n ω,Y n ω)
  have hm (n) : AEMeasurable (Z n) P :=
    (hx.forall_aemeasurable n).prodMk (hy.forall_aemeasurable n)
  let M (n : ℕ) : ProbabilityMeasure Plane := ⟨P.map (Z n),inferInstance⟩
  have hc : IsCompact (closure (range M)) := by
    apply isCompact_closure_of_isTightMeasureSet
    convert pair_tight hx hy using 1
    ext x
    constructor
    · rintro ⟨u,⟨n,rfl⟩,rfl⟩
      exact ⟨n,rfl⟩
    · rintro ⟨n,rfl⟩
      exact ⟨M n,⟨n,rfl⟩,rfl⟩
  refine ⟨hm,aemeasurable_id,?_⟩
  have hmem : ∀ᶠ n in atTop, M n ∈ closure (range M) :=
    .of_forall fun n ↦ subset_closure (mem_range_self n)
  apply hc.tendsto_nhds_of_unique_mapClusterPt hmem
  intro μ _ hμ
  apply Subtype.ext
  change (μ : Measure Plane) = J.map id
  rw [Measure.map_id]
  let l := 𝓝 μ ⊓ map M atTop
  have : NeBot l := hμ
  have h : Tendsto id l (𝓝 μ) := tendsto_id.mono_left inf_le_left
  have ht (a b : ℝ) (hb : b ≠ 0) :
      Tendsto (fun u : ProbabilityMeasure Plane ↦ (u : Measure Plane) (box a b)) l
        (𝓝 (J (box a b))) := by
    apply Tendsto.mono_left _ (show l ≤ map M atTop from inf_le_right)
    rw [tendsto_map'_iff]
    refine (he a b hb).congr (fun n ↦ ?_)
    exact (Measure.map_apply_of_aemeasurable (hm n)
      (measurableSet_Iic.prod measurableSet_Iic)).symm
  have h₁ : ∀ a b : ℝ, b ≠ 0 → (μ : Measure Plane) (Iio a ×ˢ Iio b) ≤ J (box a b) := by
    intro a b hb
    refine (ProbabilityMeasure.le_liminf_measure_open_of_tendsto h
      (isOpen_Iio.prod isOpen_Iio)).trans ?_
    rw [← (ht a b hb).liminf_eq]
    exact liminf_le_liminf (.of_forall fun _ ↦ measure_mono
      (Set.prod_mono Iio_subset_Iic_self Iio_subset_Iic_self))
  have h₂ : ∀ a b : ℝ, b ≠ 0 → J (Iio a ×ˢ Iio b) ≤ (μ : Measure Plane) (box a b) := by
    intro a b hb
    refine (measure_mono (Set.prod_mono Iio_subset_Iic_self Iio_subset_Iic_self)).trans ?_
    exact (ht a b hb).limsup_eq.symm.le.trans
      (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto h (isClosed_Iic.prod isClosed_Iic))
  exact boxes fun a b ↦ le_antisymm (compare h₁ a b) (compare h₂ a b)

end
end Asymptotics.PositiveThresholds
end
