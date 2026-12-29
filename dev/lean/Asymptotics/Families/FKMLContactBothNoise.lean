module

public import Asymptotics.Families.FKMLContactSpanLimit
public import Asymptotics.Families.FKMLContactTripleRelative
import all Asymptotics.Families.FKMLContactShapeNoise
import all Asymptotics.Families.FKMLContactLeftNoiseLimit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Sample controls for two free shapes at an FKML contact, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ}

omit [IsProbabilityMeasure P] in
theorem fixed_nonneg (ht : t ∈ Ico (-1:ℝ) 1) :
    ∀ᶠ i in highProbability P, 0 ≤ fixedEdge s t i.1 i.2 := by
  have hm : ∀ᶠ i in highProbability P, ∀ j ∈ Finset.range i.1, margin i.1 ≤ s.obs j i.2 := by
    rw [highProbability_iff]
    have hlim : Tendsto (fun n : ℕ ↦ ENNReal.ofReal ((n:ℝ)*margin n)) atTop (𝓝 0) := by
      rw [← ENNReal.ofReal_zero]
      apply ENNReal.tendsto_ofReal
      apply ((tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<1/8)).comp
        tendsto_natCast_atTop_atTop).congr'
      filter_upwards [eventually_gt_atTop 0] with n hn
      rw [Function.comp_apply,margin,mul_comm,← rpow_add_one (by positivity : (n:ℝ) ≠ 0)]
      norm_num
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards with n
    let A := Iio (margin n)
    have h (j : ℕ) : P (s.obs j ⁻¹' A) ≤ ENNReal.ofReal (margin n) := by
      rw [← Measure.map_apply_of_aemeasurable (s.law j).aemeasurable measurableSet_Iio,
        (s.law j).map_eq,unitLaw,Measure.restrict_apply measurableSet_Iio]
      exact (measure_mono (s:=A ∩ Ioo (0:ℝ) 1) (t:=Ioo 0 (margin n)) (fun _ h ↦ ⟨h.2.1,h.1⟩)).trans_eq
        (by rw [volume_Ioo,sub_zero])
    refine (measure_mono (t:=⋃ j ∈ Finset.range n, s.obs j ⁻¹' A) ?_).trans
      ((measure_biUnion_finset_le _ _).trans ((Finset.sum_le_sum fun j _ ↦ h j).trans_eq ?_))
    · intro w hw
      simp only [mem_ofPred_eq,not_forall,not_le] at hw
      exact mem_iUnion₂.mpr hw
    rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul,← ENNReal.ofReal_natCast,
      ← ENNReal.ofReal_mul (Nat.cast_nonneg n)]
  have hu : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hm,highProbability_atTop P (eventually_gt_atTop 0),
    hu] with i hi hn hp
  rw [fixedEdge,sub_nonneg,sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne'),
    Finset.le_inf'_iff]
  intro j hj
  change margin i.1 ≤ gap 1 t (inside (s.obs j i.2))
  rw [inside,ite_eq_left (hp j)]
  apply (hi j hj).trans
  simpa only [Real.rpow_one] using power_le_gap one_pos
    (show t ∈ Icc (-1:ℝ) 1 from ⟨ht.1,ht.2.le⟩) ⟨(hp j).1.le,(hp j).2⟩

def bothNoise (t p : ℝ) := FKMLMixed.remainder t 1 p - t*FKMLMixed.score t 1 p 1

set_option maxHeartbeats 800000 in
theorem both_noise_small (ht : t ∈ Ico (1/2:ℝ) 1) :
    Tendsto (fun i ↦ (∑ j ∈ Finset.range i.1, bothNoise t (1-s.obs j i.2))/profileRate t i.1)
      (highProbability P) (𝓝 0) := by
  have hh : Tendsto (fun i ↦ (∑ j ∈ Finset.range i.1, bothNoise t
      ((orientedRight s).obs j i.2))/profileRate t i.1) (highProbability P) (𝓝 0) := by
    rcases ht.1.eq_or_lt with he|he
    · subst t
      have hi := noise_lp ht (show (2:ℝ) ∈ Icc (1:ℝ) 2 by constructor <;> norm_num)
        (by norm_num)
      norm_num at hi
      exact regular_small (orientedRight s) ht (noise_meas _) hi
        (noise_mean ht (hi.integrable (by norm_num)))
    simp only [profileRate,ite_eq_right he.ne']
    exact noise_small (orientedRight s) ⟨he,ht.2⟩
  have hu : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  apply hh.congr'
  filter_upwards [hu] with i hp
  congr 1
  exact Finset.sum_congr rfl fun j _ ↦ by simp only [orientedRight,inside,ite_eq_left (hp j)]

end Asymptotics.FKMLContact
