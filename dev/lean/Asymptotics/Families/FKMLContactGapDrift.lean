module

public import Asymptotics.Families.FKMLContactRegularAbsorb
import all Asymptotics.Families.FKMLContactRegularAbsorb
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform pole drift at a fitted FKML profile, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)

def rawPole (t : ℝ) (n : ℕ) (w : Ω) (H : ℝ) :=
  ∑ j ∈ Finset.range n, poleTerm t 1 (1-s.obs j w) H

variable [IsProbabilityMeasure P] {t k : ℝ}

theorem profile_drift (ht : t ∈ Ico (1/2:ℝ) 1) (hk : 0 < k) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ H : ℝ, |H| ≤ δ →
      (∀ j < i.1, 0 < gap t 1 (1-s.obs j i.2)+H) →
      (i.1:ℝ)*|H| ≤ k*|rawPole s t i.1 i.2 H-rawPole s t i.1 i.2 0| ∧
      (∑ j ∈ Finset.range i.1, |poleTerm t 1 (1-s.obs j i.2) H-basePole t 1 (1-s.obs j i.2)|) =
        |rawPole s t i.1 i.2 H-rawPole s t i.1 i.2 0| := by
  obtain ⟨δ,hδ,hd⟩ := secant_lower s ht (inv_pos.mpr hk)
  have ht0 : 0 < t := by linarith [ht.1]
  have hb := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hd,hi] with i hl hu H hH hf
  let d := fun j ↦ gap t 1 (1-s.obs j i.2)
  have hg (j) : (rightGaps s 1 t).obs j i.2 = d j := by
    simp only [d,rightGaps,inside,ite_eq_left (hu j)]
  have hx (j) : 0 < d j := by
    have hp : 1-s.obs j i.2 ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr (hu j).2,sub_lt_self _ (hu j).1⟩
    exact (rpow_pos_of_pos hp.1 _).trans_le
      (power_le_gap ht0 ⟨by norm_num,le_rfl⟩ ⟨hp.1.le,hp.2⟩)
  have hy (j) (hj : j ∈ Finset.range i.1) : 0 < d j + H := hf j (Finset.mem_range.mp hj)
  have hs (j) (hj : j ∈ Finset.range i.1) : 0 < secant t (d j) H :=
    div_pos hb (mul_pos (hx j) (hy j hj))
  have hl' : k⁻¹ * i.1 ≤ ∑ j ∈ Finset.range i.1, secant t (d j) H := by
    apply hl.trans
    refine Finset.sum_le_sum fun j hj ↦ ?_
    rw [hg]
    exact div_le_div_of_nonneg_left hb.le (mul_pos (hx j) (hy j hj))
      (mul_le_mul_of_nonneg_left (add_le_add_right ((le_abs_self H).trans hH) _) (hx j).le)
  have he : rawPole s t i.1 i.2 H-rawPole s t i.1 i.2 0 =
      -H * ∑ j ∈ Finset.range i.1, secant t (d j) H := by
    rw [rawPole,rawPole,← Finset.sum_sub_distrib,Finset.mul_sum]
    exact Finset.sum_congr rfl fun j hj ↦ pole_diff (hx j) (hy j hj)
  rw [he,abs_mul,abs_neg,abs_of_nonneg (Finset.sum_nonneg fun j hj ↦ (hs j hj).le)]
  constructor
  · rw [← inv_mul_le_iff₀ hk,← mul_assoc,mul_comm |H|]
    exact mul_le_mul_of_nonneg_right hl' (abs_nonneg _)
  rw [Finset.mul_sum]
  refine Finset.sum_congr rfl fun j hj ↦ ?_
  rw [pole_diff (hx j) (hy j hj),abs_mul,abs_neg,abs_of_pos (hs j hj)]

end Asymptotics.FKMLContact
