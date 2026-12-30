module

public import Asymptotics.Families.FKMLContactGapVectorFit
public import Asymptotics.Families.FKMLContactVectorStep
public import Asymptotics.Families.FKMLContactShiftFit
public import Asymptotics.Families.FKMLContactBothNoise
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Interior shifted samples for regular FKML contact fits, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Vector

def shiftedSum (t : ℝ) (n : ℕ) (u : ℕ → ℝ) (z : V) :=
  ∑ j ∈ Finset.range n, logAt (trueParam 1 t) (u j) (step z)

private theorem margin_lower :
    ∀ᶠ n : ℕ in atTop, 3*(n:ℝ)^(-2:ℝ) ≤ margin n := by
  have hh := (tendsto_rpow_atTop (by norm_num : (0:ℝ)<7/8)).comp tendsto_natCast_atTop_atTop
  filter_upwards [hh.eventually (eventually_ge_atTop 3),eventually_gt_atTop 0] with n hn hn'
  apply (mul_le_mul_of_nonneg_right hn (by positivity : 0 ≤ (n:ℝ)^(-2:ℝ))).trans
  rw [Function.comp_apply,← rpow_add (Nat.cast_pos.mpr hn'),margin]
  norm_num

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {t : ℝ}

theorem sample (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      ∀ m ∈ Icc 0 (fixedEdge s t n w),
      ∃ u : ℕ → ℝ, Regular.ShiftSample (fun j ↦ s.obs j w) u t m n ∧
        ∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (.of_forall fun _ ↦ sample_interior s)
  filter_upwards [fixed_nonneg s ht',hp,highProbability_atTop P margin_lower,
    highProbability_atTop P (eventually_gt_atTop 0)] with i _ hu hlo hn
  intro n w m hm'
  have hn' : 0 < n := hn
  have hg (j) (hj : j < n) : margin n ≤ gap 1 t (s.obs j w)-m := by
    have hh : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
      simp only [w,leftGaps,inside,ite_eq_left (hu j)]
    rw [← hh]
    have hl : sampleMin (leftGaps s 1 t) n w ≤ (leftGaps s 1 t).obs j w := by
      rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne')]
      exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
    have hle := hm'.2
    unfold fixedEdge at hle
    linarith
  have h (j) (hj : j < n) := shifted_prob_exists t (hu j) hm'.1
    (sub_nonneg.mp ((margin_mem hn').1.le.trans (hg j hj)))
  choose! u hv using h
  refine ⟨u,fun j hj ↦ ⟨hu j,hv j hj⟩,?_⟩
  intro j hj
  have hv' := (hv j hj).1
  have h₁ := (hlo.trans (hg j hj))
  rw [← (hv j hj).2.1] at h₁
  have h₂ := (FKMLWindows.opposite_bounds ht.1 ht'.2.le hv'.1 hv'.2).2
  rw [gap,rpow_one,one_mul] at h₁
  by_cases hsmall : u j ≤ 1/2
  · have h₃ : u j/(1-u j) ≤ 2*u j := by
      rw [div_le_iff₀ (sub_pos.mpr hv'.2)]
      nlinarith [hv'.1]
    linarith only [h₁,h₂,h₃]
  have hh := (margin_mem hn').2
  change 3*(n:ℝ)^(-2:ℝ) ≤ margin n at hlo
  linarith

end Asymptotics.FKMLContact.Vector
