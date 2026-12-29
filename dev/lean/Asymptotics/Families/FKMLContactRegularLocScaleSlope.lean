module

public import Asymptotics.Families.FKMLContactRegularLocScaleScore
public import Asymptotics.Families.FKMLMixedScaleInfo
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # Positive physical derivative of the FKML anchored scale score

Issue #142. Using the tail identity before estimating the derivative
keeps both terms nonnegative down to the shape bound of minus one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {r p : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)

def anchoredSlope (r : ℝ) := FKMLMixed.slopeS 1 r

theorem anchored_eq (r : ℝ) : anchoredScore r = FKMLMixed.S 1 r := by
  ext u
  change _ = scaleScore 1 r u + locationScore 1 r u / 1
  rw [div_one,add_comm]
  rfl

theorem anchored_gap_deriv (r : ℝ) (hp : p ∈ Ioo (0:ℝ) 1) :
    HasDerivAt (anchoredScore r ∘ cdfGap 1 r) (anchoredSlope r p) (gap 1 r p) := by
  rw [anchored_eq]
  exact FKMLMixed.gap_derivS one_pos hp

theorem contact_gap_eq (r p : ℝ) : gap 1 r p = p + tail r (1-p) := by
  rw [gap,rpow_one,one_mul]
  rfl

theorem anchored_slope_eq (r : ℝ) (hp : p ∈ Ioo (0:ℝ) 1) :
    let y := 1-p
    let A := y^(r-1)
    let g := gap 1 r p
    anchoredSlope r p = (1-r)*A / (y^2*(1+A)^4) *
      (((1-r)*y+(1+r))*(1+A)+2*(1-r)*g) := by
  have hy := sub_pos.mpr hp.2
  have hg : r * gap 1 r p = r*p+1-(1-p)*(1-p)^(r-1) := by
    rw [contact_gap_eq,rpow_sub_one hy.ne']
    by_cases h : r = 0
    · simp [h,hy.ne']
    rw [tail,ite_eq_right h]
    field_simp
    ring
  dsimp only [anchoredSlope,FKMLMixed.slopeS,FKMLFractionalDensity.curvature,
    FKMLFractionalDensity.score]
  rw [show r-3 = r-1-1-1 by ring, show r-2 = r-1-1 by ring,
    rpow_sub_one hy.ne' (r-1-1),rpow_sub_one hy.ne' (r-1)]
  simp only [sub_self,rpow_zero,zero_mul,zero_sub,one_mul,zero_add,one_pow,neg_div,neg_neg]
  have ha : 0 < (1-p)^(r-1) := by positivity
  generalize (1-p)^(r-1) = a at *
  field_simp
  linear_combination (1-r)*(1+a)*hg

include hr in
theorem anchored_slope_bound (hp : p ∈ Ioo (0:ℝ) 1) :
    0 < anchoredSlope r p ∧ anchoredSlope r p ≤ 24 * ((1-p)^(-r))^2 := by
  let A := (1-p)^(r-1)
  let g := gap 1 r p
  have hy := sub_pos.mpr hp.2
  have ha : 0 < A := rpow_pos_of_pos hy _
  have hr' := sub_pos.mpr hr.2
  have hr0 : 0 ≤ 1+r := by linarith [hr.1]
  have hg : 0 < g := (rpow_pos_of_pos hp.1 _).trans_le
    (power_le_gap one_pos ⟨hr.1,hr.2.le⟩ ⟨hp.1.le,hp.2⟩)
  rw [anchored_slope_eq r hp]
  constructor
  · change 0 < (1-r)*A / ((1-p)^2*(1+A)^4) *
      (((1-r)*(1-p)+(1+r))*(1+A)+2*(1-r)*g)
    positivity
  have ht := (tail_mvt r ⟨hy,sub_lt_self _ hp.1⟩ hr.2.le).2
  rw [sub_sub_cancel] at ht
  have h₁ : g ≤ 1+A := by
    unfold g
    rw [contact_gap_eq]
    exact add_le_add hp.2.le (ht.trans (mul_le_of_le_one_left ha.le hp.2.le))
  have h₂ : (1-r)*(1-p)+(1+r) ≤ 2 := by nlinarith [mul_pos hr' hp.1]
  have h₃ : ((1-r)*(1-p)+(1+r))*(1+A)+2*(1-r)*g ≤ 6*(1+A) := by
    nlinarith [mul_le_mul_of_nonneg_right h₂ ha.le, mul_le_mul_of_nonneg_right
      (show 1-r ≤ 2 by linarith) hg.le]
  have he : (1-p)^(-r) = ((1-p)*A)⁻¹ := by
    rw [rpow_neg hy.le]
    unfold A
    rw [rpow_sub_one hy.ne',mul_div_cancel₀ _ hy.ne']
  rw [he]
  apply (mul_le_mul_of_nonneg_left h₃ (by positivity : 0 ≤ (1-r)*A / ((1-p)^2*(1+A)^4))).trans
  field_simp
  nlinarith [mul_le_mul_of_nonneg_right (show 1-r ≤ 2 by linarith) (pow_nonneg ha.le 3),
    sq_nonneg A, pow_nonneg ha.le 3]

include hr in
theorem anchored_mono : StrictMonoOn (anchoredScore r) (Ico (0:ℝ) 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Ico _ _)
  · intro p hp
    rw [show anchoredScore r = fun u ↦ (u+tail r (1-u))*contribution r 1 (1-u)-1 from
      funext (anchoredScore_eq r)]
    have hy : 0 < 1-p := sub_pos.mpr hp.2
    have h : ContinuousAt (fun x : ℝ ↦ 1-x) p := by fun_prop
    have hw (a : ℝ) := h.rpow_const (p := a) (Or.inl hy.ne')
    simp only [contribution,sub_self,rpow_zero]
    refine ContinuousAt.continuousWithinAt ?_
    refine ContinuousAt.sub (ContinuousAt.mul (ContinuousAt.add continuousAt_id ?_) ?_) continuousAt_const
    · exact (tail_deriv r hy).continuousAt.comp h
    · exact (continuousAt_const.mul (hw (r-2))).div (((hw (r-1)).add continuousAt_const).pow 2) (by positivity)
  rw [interior_Ico]
  intro p hp
  rw [anchored_eq,(FKMLMixed.derivS one_pos hp).deriv]
  exact mul_pos (anchored_slope_bound hr hp).1 (jac_pos one_pos hp)

end Asymptotics.FKMLContact
