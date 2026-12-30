module

public import Asymptotics.Families.FKMLMixedDrift
public import Asymptotics.Families.FKMLFractionalEdge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A log-likelihood remainder controlled by the endpoint log contrast

Integrate the signed location score bound after taking out the
linear term and the exact log of the moving gap. The comparison
primitives have their maximum at the original probability. The
error is quadratic in the gap displacement plus an arbitrarily
small multiple of the nonnegative log remainder.

## Deviations
One fast shape in the half-open interval from one half to one,
opposite shape below one half. Fixed shapes and scale. Both
probabilities must be interior and a positive opposite shape
requires the displayed distance bound.
-/

@[expose] public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
open Asymptotics.FKMLFractionalDensity (logDensity)
namespace Asymptotics.FKMLMixed

variable {q : Chart} {p u t r ε : ℝ}

def gapRemainder (t r p u : ℝ) :=
  (1 / t - 1) * (log (gap t r u) - log (gap t r p) - (gap t r u - gap t r p) / gap t r p)

def gapError (t r p u : ℝ) :=
  logDensity t r u - logDensity t r p -
    (gap t r u - gap t r p) * FKMLFractionalDensity.score t r p - gapRemainder t r p u

private theorem gap_pos_fast (ht : 0 < t) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hu : u ∈ Ioo (0 : ℝ) 1) : 0 < gap t r u :=
  (rpow_pos_of_pos hu.1 t).trans_le (power_le_gap ht hr ⟨hu.1.le,hu.2⟩)

private theorem primitive_deriv (ht : 0 < q.2.1) (hr : q.2.2 ∈ Icc (-1 : ℝ) 1)
    (hu : u ∈ Ioo (0 : ℝ) 1) (p a B ε : ℝ) :
    let t := q.2.1
    let r := q.2.2
    HasDerivAt (fun v ↦ a * gapError t r p v - B * (gap t r v - gap t r p)^2 / 2 +
      ε * gapRemainder t r p v)
      ((a * (regularPart q u - regularPart q p) - B * (gap t r u - gap t r p) +
        ε * (basePole t r u - basePole t r p)) * jac t r u) u := by
  intro t r
  have hg := gap_deriv (r:=r) ht hu
  have hL := (FKMLFractionalDensity.score_derivative (r:=r) ht hu).2.2
  have hr' := ((((hg.log (gap_pos_fast ht hr hu).ne').sub_const (log (gap t r p))).sub
    ((hg.sub_const (gap t r p)).div_const (gap t r p))).const_mul (1/t-1))
  have he := (((hL.sub_const (logDensity t r p)).sub
    ((hg.sub_const (gap t r p)).mul_const (FKMLFractionalDensity.score t r p))).sub hr')
  convert ((he.const_mul a).sub ((((hg.sub_const (gap t r p)).pow 2).const_mul B).div_const 2)).add
    (hr'.const_mul ε) using 1
  all_goals try rfl
  simp only [regularPart,basePole,poleTerm,add_zero,t,r,jac,div_eq_mul_inv]
  ring

private theorem signed_gap_error (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Icc (-1 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    {B a : ℝ}
    (h : ∀ v ∈ Ioo (0 : ℝ) 1, v ≤ max p u → ∀ b : ℝ, b = a ∨ b = -a →
      b * (regularPart q v - regularPart q p) ≤
        B * |gap q.2.1 q.2.2 v - gap q.2.1 q.2.2 p| +
          ε * |basePole q.2.1 q.2.2 v - basePole q.2.1 q.2.2 p|) :
    a * gapError q.2.1 q.2.2 p u ≤ B * (gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p)^2 / 2 -
      ε * gapRemainder q.2.1 q.2.2 p u := by
  let t := q.2.1
  let r := q.2.2
  have ht₀ : 0 < t := by unfold t; linarith [ht.1]
  let F := fun v ↦ a * gapError t r p v - B * (gap t r v - gap t r p)^2 / 2 +
    ε * gapRemainder t r p v
  have hd (v : ℝ) (hv : v ∈ Ioo (0 : ℝ) 1) := primitive_deriv ht₀ hr hv p a B ε
  have hc : DifferentiableOn ℝ F (Ioo 0 1) :=
    fun v hv ↦ (hd v hv).differentiableAt.differentiableWithinAt
  have hb : AntitoneOn (basePole t r) (Ioo 0 1) := by
    intro x hx y hy hxy
    unfold basePole poleTerm
    simp only [add_zero]
    exact mul_le_mul_of_nonneg_left (sub_le_sub (inv_anti₀ (gap_pos_fast ht₀ hr hx)
      ((gap_strictMonoOn ht₀ r).monotoneOn hx hy hxy)) le_rfl)
      (sub_nonneg.mpr ((one_le_div ht₀).mpr ht.2.le))
  have hz : F p = 0 := by simp [F,gapError,gapRemainder]
  suffices hF : F u ≤ F p by
    rw [hz] at hF
    unfold F t r at hF
    linarith only [hF]
  have hj (v : ℝ) (hv : v ∈ Ioo (0 : ℝ) 1) : 0 < jac t r v :=
    (FKMLFractionalDensity.score_derivative ht₀ hv).1
  rcases le_total p u with hpu|hpu
  · have hs : Icc p u ⊆ Ioo (0:ℝ) 1 :=
      fun _ hv ↦ ⟨hp.1.trans_le hv.1,hv.2.trans_lt hu.2⟩
    apply antitoneOn_of_deriv_nonpos (convex_Icc p u) (hc.continuousOn.mono hs)
      (hc.mono (interior_subset.trans hs)) _ (left_mem_Icc.mpr hpu) (right_mem_Icc.mpr hpu) hpu
    intro v hv
    have hv' := interior_subset hv
    have hh := h v (hs hv') (hv'.2.trans (le_max_right _ _)) a (.inl rfl)
    rw [abs_of_nonneg (sub_nonneg.mpr ((gap_strictMonoOn ht₀ r).monotoneOn hp (hs hv') hv'.1)),
      abs_of_nonpos (sub_nonpos.mpr (hb hp (hs hv') hv'.1))] at hh
    rw [show deriv F v = _ from (hd v (hs hv')).deriv]
    exact mul_nonpos_of_nonpos_of_nonneg (by linarith only [hh]) (hj _ (hs hv')).le
  have hs : Icc u p ⊆ Ioo (0:ℝ) 1 :=
    fun _ hv ↦ ⟨hu.1.trans_le hv.1,hv.2.trans_lt hp.2⟩
  apply monotoneOn_of_deriv_nonneg (convex_Icc u p) (hc.continuousOn.mono hs)
    (hc.mono (interior_subset.trans hs)) _ (left_mem_Icc.mpr hpu) (right_mem_Icc.mpr hpu) hpu
  intro v hv
  have hv' := interior_subset hv
  have hh := h v (hs hv') (hv'.2.trans (le_max_left _ _)) (-a) (.inr rfl)
  rw [abs_of_nonpos (sub_nonpos.mpr ((gap_strictMonoOn ht₀ r).monotoneOn (hs hv') hp hv'.2)),
    abs_of_nonneg (sub_nonneg.mpr (hb (hs hv') hp hv'.2))] at hh
  rw [show deriv F v = _ from (hd v (hs hv')).deriv]
  exact mul_nonneg (by linarith only [hh]) (hj _ (hs hv')).le

theorem gap_error_bound (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hε : 0 < ε) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      (q.2.2 ≤ 0 ∨ gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p ≤ (1-p)^q.2.2 / 2) →
      |gapError q.2.1 q.2.2 p u| ≤
        (C + 300 * weight q.2.2 p) * (gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p)^2 / 2 -
          ε * gapRemainder q.2.1 q.2.2 p u := by
  obtain ⟨C,hC,h⟩ := signed_increment_closed ht hr hε
  refine ⟨C,hC,?_⟩
  intro p hp u hu hguard
  have hr' : q.2.2 ∈ Icc (-1:ℝ) 1 := ⟨hr.1,by linarith [hr.2]⟩
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  have H (v : ℝ) (hv : v ∈ Ioo (0:ℝ) 1) (hle : v ≤ max p u)
      (a : ℝ) (ha : a = 1 ∨ a = -1) := h p hp v hv a ha (Or.inr (hguard.imp_right fun hh ↦ by
    rcases le_max_iff.mp hle with hvp|hvu
    · exact (sub_nonpos.mpr ((gap_strictMonoOn ht₀ _).monotoneOn hv hp hvp)).trans
        (div_nonneg (rpow_nonneg (sub_nonneg.mpr hp.2.le) _) (by norm_num))
    exact (sub_le_sub ((gap_strictMonoOn ht₀ _).monotoneOn hv hu hvu) le_rfl).trans hh))
  have h₁ := signed_gap_error ht hr' hp hu (a:=1) H
  have h₂ := signed_gap_error ht hr' hp hu (a:= -1) (ε:=ε)
    (B:=C+300*weight q.2.2 p)
    (fun v hv hle a ha ↦ H v hv hle a (by simpa [or_comm] using ha))
  rw [abs_le]
  constructor <;> linarith only [h₁,h₂]

theorem gap_remainder_eq (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) {m : ℝ}
    (he : gap t r u = gap t r p + m) :
    gapRemainder t r p u = (1/t-1) * (log (1 + m/gap t r p) - m/gap t r p) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have h₁ := gap_pos_fast ht₀ hr hp
  have h₂ := gap_pos_fast ht₀ hr hu
  rw [gapRemainder,← log_div h₂.ne' h₁.ne',he,add_sub_cancel_left,add_div,div_self h₁.ne']

end Asymptotics.FKMLMixed
