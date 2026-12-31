module

public import Asymptotics.Families.FKMLContactFractionalSlope
public import Asymptotics.Families.FKMLContactGapScaleNoise
import all Asymptotics.Families.FKMLFractionalAbsorb
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # Controlling scale score increments by the opposite pole, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {t p : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)

private theorem score_cont (hp : p ∈ Ioc (0:ℝ) 1) (t : ℝ) :
    ContinuousAt (fun x ↦ anchoredScore t (1-x)) p := by
  simp only [anchoredScore_eq,sub_sub_cancel,contribution,sub_self,rpow_zero]
  have h := hp.1
  refine ContinuousAt.sub (ContinuousAt.mul (ContinuousAt.add (by fun_prop)
    (tail_deriv t h).continuousAt) ?_) continuousAt_const
  fun_prop (disch := first | left; positivity | positivity)

include ht in
theorem fractional_increment {k : ℝ} (hk : 0 < k) :
    ∃ C > (0:ℝ), ∀ p ∈ Ioc (0:ℝ) 1, ∀ u ∈ Ioc (0:ℝ) 1,
      |(anchoredScore t (1-u)/(1+t)-anchoredScore t (1-p)/(1+t))-
        (basePole t 1 u-basePole t 1 p)| ≤
        C*|gap t 1 u-gap t 1 p|+k*|basePole t 1 u-basePole t 1 p| := by
  obtain ⟨C,hC,hb⟩ := fractional_slope_bound ht hk
  have ht0 : 0 < t := by linarith [ht.1]
  let f := fun p ↦ anchoredScore t (1-p)/(1+t) - basePole t 1 p
  let g := fun p ↦ (C+1)*gap t 1 p-k*basePole t 1 p
  have hpos {x : ℝ} (hx : 0 < x) : 0 < gap t 1 x := by rw [opposite_contact_gap]; positivity
  have hm (a : ℝ) (ha : a = 1 ∨ a = -1) :
      StrictMonoOn (fun p ↦ g p + a*f p) (Ioc (0:ℝ) 1) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioc _ _)
    · intro x hx
      have hx0 := hx.1
      have hd : ContinuousAt (gap t 1) x := by
        rw [funext (opposite_contact_gap t)]
        fun_prop (disch := left; positivity)
      have he : ContinuousAt (basePole t 1) x := by
        unfold basePole poleTerm
        simp only [add_zero]
        fun_prop (disch := exact (hpos hx0).ne')
      have hf := score_cont hx t
      apply ContinuousAt.continuousWithinAt
      unfold f g
      fun_prop
    rw [interior_Ioc]
    intro x hx
    have hq := gap_deriv (r:=1) ht0 hx
    have hp : HasDerivAt (basePole t 1)
        (-((1/t-1)/(gap t 1 x)^2)*jac t 1 x) x := by
      unfold basePole poleTerm
      simp only [add_zero]
      convert ((hq.inv (hpos hx.1).ne').sub_const
        (∫ y, y⁻¹ ∂gapLaw t 1)).const_mul (1/t-1) using 1
      ring
    have hu : 1-x ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hx.2,sub_lt_self _ hx.1⟩
    have hs : HasDerivAt (fun y ↦ anchoredScore t (1-y)/(1+t))
        (-(anchoredSlope t (1-x)/(t*(1+t)))*jac t 1 x) x := by
      rw [anchored_eq]
      convert ((FKMLMixed.derivS (r:=t) one_pos hu).comp x
        ((hasDerivAt_id' x).const_sub 1)).div_const (1+t) using 1
      all_goals try rfl
      simp only [jac,sub_self,rpow_zero,sub_sub_cancel,anchoredSlope]
      field_simp
      ring
    erw [(((hq.const_mul (C+1)).sub (hp.const_mul k)).add ((hs.sub hp).const_mul a)).deriv]
    have hh := abs_le.mp (hb x hx)
    have hJ := jac_pos (r:=1) ht0 hx
    have h₁ := mul_le_mul_of_nonneg_right hh.1 hJ.le
    have h₂ := mul_le_mul_of_nonneg_right hh.2 hJ.le
    rcases ha with rfl|rfl <;> linarith only [hJ,h₁,h₂]
  refine ⟨C+1,by positivity,?_⟩
  have hpair (p u : ℝ) (hp : p ∈ Ioc (0:ℝ) 1) (hu : u ∈ Ioc (0:ℝ) 1) (hle : p ≤ u) :
      |f u-f p| ≤ (C+1)*|gap t 1 u-gap t 1 p|+k*|basePole t 1 u-basePole t 1 p| := by
    have h₁ := (hm 1 (.inl rfl)).monotoneOn hp hu hle
    have h₂ := (hm (-1) (.inr rfl)).monotoneOn hp hu hle
    unfold g at h₁ h₂
    have ha := mul_le_mul_of_nonneg_left (le_abs_self (gap t 1 u-gap t 1 p))
      (show 0 ≤ C+1 by positivity)
    have he := mul_le_mul_of_nonneg_left (neg_le_abs (basePole t 1 u-basePole t 1 p)) hk.le
    rw [abs_le]
    constructor <;> linarith
  intro p hp u hu
  rw [sub_sub_sub_comm]
  rcases le_total p u with h|h
  · exact hpair p u hp hu h
  · simpa only [abs_sub_comm (f p),abs_sub_comm (gap t 1 p),abs_sub_comm (basePole t 1 p)]
      using hpair u p hu hp h

end Asymptotics.FKMLContact
