module

public import Asymptotics.Families.SkewTHalfMidpoint

set_option linter.style.header false

/-! # Stability of the exact inverse-df endpoint decision

Away from a zero efficient score, a projected interior point is separated
from the boundary. In the opposite direction, a projected boundary point
has a strictly signed shape score. Pinning the shape to the endpoint at
the fitted scale then gives a first-order gain along the entire segment
unless the fit is already at the endpoint.

## Deviations

This deterministic lemma takes a relative gradient bound, projection
accuracy and a linear bound on the cost of pinning the shape as inputs.
An absolute likelihood regret bound alone would not give exact selection.
-/

@[expose] public section
open Real Set
namespace Asymptotics.SkewTHalfDecisionBound
open Face.StudentT HalfTMin
open SkewTHalfMoments (info scoreMoments)
open SkewTHalfCone (proj)
open SkewTHalfMidpoint (scale accurate)
open SkewTHalfGradient (θ)

local notation "U" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)

noncomputable def eff (t : ℝ) (z : E) := z 1 - (info 1 t 1 0 / info 1 t 0 0) * z 0

def contact (t : ℝ) (z : E) : Prop := if t = 0 then eff t z ≤ 0 else 0 ≤ eff t z

variable {t B ε δ r : ℝ} {z : E} {p : U}

private noncomputable def strength (t : ℝ) :=
  info 1 t 1 1 - HalfTMin.slope false (info 1 t) * info 1 t 0 1

private theorem interval (ht : t ∈ ({0,1} : Set ℝ)) : t ∈ Icc (0 : ℝ) 1 := by
  rcases ht with rfl | h
  · norm_num
  · rw [mem_singleton_iff.mp h]
    norm_num

private theorem strength_pos (ht : t ∈ ({0,1} : Set ℝ)) : 0 < strength t :=
  efficient_info_pos false (scoreMoments one_pos (interval ht)).posDef

private theorem normal_eff (z : E) : eff 0 z = z 1 - z 0 := by
  norm_num [eff, info, standardInfo]

private theorem contact_score (ht : t ∈ ({0,1} : Set ℝ)) (h : contact t z) :
    z 1 - info 1 t 1 0 * (proj t z).1 = eff t z := by
  rcases ht with rfl | ht
  · simp only [contact, ite_true, normal_eff] at h
    have hz : 2*(z 1-z 0)/3 ≤ 0 := by linarith
    rw [normal_eff]
    simp only [info, proj, ite_true, standardInfo, projectedPair, max_eq_left hz]
    change z 1 - 2 * (z 0 / 2 - 0) = _
    ring
  · rw [mem_singleton_iff.mp ht] at h ⊢
    simp only [contact, one_ne_zero, ite_false] at h
    have he : efficient false (info 1 1) z = eff 1 z := rfl
    simp only [proj, one_ne_zero, ite_false, decide_true, HalfTMin.projected, ite_true, he,
      min_eq_left h, zero_div, mul_zero, sub_zero, Bool.false_eq_true]
    unfold eff
    ring

private theorem interior_score (ht : t ∈ ({0,1} : Set ℝ)) (h : ¬ contact t z) :
    strength t * (proj t z).2 = eff t z := by
  have hd := strength_pos ht
  rcases ht with rfl | ht
  · simp only [contact, ite_true, normal_eff, not_le] at h
    have hz : 0 ≤ 2*(z 1-z 0)/3 := by linarith
    have hd0 : strength 0 = 3/2 := by norm_num [strength, HalfTMin.slope, info, standardInfo]
    rw [hd0,normal_eff]
    simp only [proj, ite_true, projectedPair, max_eq_right hz]
    ring
  · rw [mem_singleton_iff.mp ht] at h hd ⊢
    simp only [contact, one_ne_zero, ite_false, not_le] at h
    have he : efficient false (info 1 1) z = eff 1 z := rfl
    simp only [proj, one_ne_zero, ite_false, decide_true, HalfTMin.projected, ite_true, he,
      min_eq_right h.le]
    exact mul_div_cancel₀ _ hd.ne'

private theorem pinned_norm {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) :
    let a : U := WithLp.toLp 2 ![p 0,p 1,t]
    ‖p + u • (a-p) - θ t‖ ≤ ‖p - θ t‖ := by
  intro a
  have ha : ‖a - θ t‖ ≤ ‖p - θ t‖ := by
    simp only [EuclideanSpace.norm_eq, Fin.sum_univ_three, PiLp.sub_apply]
    apply Real.sqrt_le_sqrt
    change ‖p 0-θ t 0‖^2 + ‖p 1-θ t 1‖^2 + ‖t-t‖^2 ≤ _
    rw [sub_self, norm_zero, zero_pow (by decide : 2 ≠ 0), add_zero]
    exact le_add_of_nonneg_right (sq_nonneg _)
  rw [show p + u • (a-p) - θ t = (1-u) • (p - θ t) + u • (a - θ t) by
    simp only [sub_smul, one_smul, smul_sub]
    abel]
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul, norm_smul, norm_eq_abs, norm_eq_abs, abs_of_nonneg hu.1,
    abs_of_nonneg (sub_nonneg.mpr hu.2)]
  linarith only [mul_le_mul_of_nonneg_left ha hu.1]

private theorem signed_step {g L v y a : ℝ} (ht : t ∈ ({0,1} : Set ℝ))
    (hc : contact t z) (he : ε < |eff t z|) (hL : 0 < L)
    (hy : y ∈ Icc (0 : ℝ) 1) (hv : v ∈ Icc (0 : ℝ) 1) (ha : 0 < a)
    (hs : |g / L + a * (L * (v - t)) - eff t z| + δ < ε)
    (hg : g * (t - y) ≤ δ * (L * |y - t|)) : y = t := by
  have haL := mul_pos ha hL
  rcases ht with rfl | ht
  · simp only [contact, ite_true] at hc
    rw [abs_of_nonpos hc] at he
    have h : g / L < -δ := by
      linarith only [le_abs_self (g / L + a * (L * (v-0)) - eff 0 z), hs, he,
        mul_nonneg haL.le hv.1]
    have h' := (div_lt_iff₀ hL).mp h
    rw [sub_zero, abs_of_nonneg hy.1] at hg
    exact hy.1.eq_or_lt.resolve_right (fun hpos ↦ by
      linarith only [hg, mul_lt_mul_of_pos_right h' hpos]) |>.symm
  · rw [mem_singleton_iff.mp ht] at hc he hs hg ⊢
    simp only [contact, one_ne_zero, ite_false] at hc
    rw [abs_of_nonneg hc] at he
    have h : δ < g / L := by
      linarith only [neg_le_abs (g / L + a * (L * (v-1)) - eff 1 z), hs, he,
        mul_nonpos_of_nonneg_of_nonpos haL.le (sub_nonpos.mpr hv.2)]
    have h' := (lt_div_iff₀ hL).mp h
    rw [abs_of_nonpos (sub_nonpos.mpr hy.2)] at hg
    exact hy.2.eq_or_lt.resolve_right (fun hlt ↦ by
      linarith only [hg, mul_lt_mul_of_pos_right h' (sub_pos.mpr hlt)])

/-- In a bounded local window, contact of the inverse-df coordinate is
exactly the decision from the sign of the efficient score, provided
that score is separated from zero and the stated errors are small. -/
theorem decision (ht : t ∈ ({0,1} : Set ℝ)) (hB : 0 < B) (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ {n : ℕ} {x : ℕ → ℝ} {z : E} {p : U} {r : ℝ},
      0 < n → p ∈ domain → ‖p - θ t‖ ≤ r → sqrt n * ‖p - θ t‖ ≤ B →
      accurate t δ r n x (p 0) z → ‖scale (sqrt n) t p - proj t z‖ ≤ δ →
      ε < |eff t z| →
      (let a : U := WithLp.toLp 2 ![p 0,p 1,t]
       objective n x a - objective n x p ≤ δ * (sqrt n * |p 2-t|)) →
      (p 2 = t ↔ contact t z) := by
  let D := strength t + 2 + B + |info 1 t 1 0|
  have hJ := strength_pos ht
  have hD : 0 < D := by unfold D; positivity
  let d := ε / D
  have hd : 0 < d := div_pos hε hD
  have heq : d * D = ε := div_mul_cancel₀ _ hD.ne'
  have h₁ : strength t * d < ε := by
    unfold D at heq
    linarith only [heq, hd, mul_pos hd hB, mul_nonneg hd.le (abs_nonneg (info 1 t 1 0))]
  have h₂ : d*(1+B) + |info 1 t 1 0| * d + d < ε := by
    unfold D at heq
    linarith only [heq, mul_pos hd hJ]
  refine ⟨d,hd,?_⟩
  intro n x z p r hn hp hpr hb hg hc he hgain
  have hL : 0 < sqrt n := by positivity
  rw [Prod.norm_def, max_le_iff, norm_eq_abs, norm_eq_abs] at hc
  constructor
  · intro h
    by_contra hnc
    have h₃ : |(proj t z).2| ≤ d := by
      simpa only [Prod.snd_sub, scale, h, sub_self, mul_zero, zero_sub, abs_neg] using hc.2
    rw [← interior_score ht hnc, abs_mul, abs_of_pos hJ] at he
    exact (he.trans_le (mul_le_mul_of_nonneg_left h₃ hJ.le)).not_ge h₁.le
  intro h
  let a : U := WithLp.toLp 2 ![p 0,p 1,t]
  have ha : a ∈ domain := interval ht
  have ha₀ : a 0 = p 0 := rfl
  have ha₁ : a 1 = p 1 := rfl
  have ha₂ : a 2 = t := rfl
  obtain ⟨u,hu,hin⟩ := SkewTHalfSegment.increment n x hp ha ha₀
    (show (1 : ℝ) ∈ Ioc 0 1 from ⟨one_pos,le_rfl⟩)
  let w := p + u • (a-p)
  have hline : objective n x a - objective n x p = gradSum n x w 2 * (t-p 2) := by
    simpa only [one_smul, add_sub_cancel, ha₁, ha₂, sub_self, mul_zero, zero_add, one_mul]
      using hin
  change objective n x a - objective n x p ≤ _ at hgain
  rw [hline] at hgain
  have hw : w ∈ domain := SkewTHalfSegment.mem_domain hp ha (Ioo_subset_Icc_self hu)
  have hw₀ : w 0 = p 0 := by simp [w, ha₀]
  have hw₁ : w 1 = p 1 := by simp [w, ha₁]
  have hnorm : ‖w - θ t‖ ≤ ‖p - θ t‖ := pinned_norm (Ioo_subset_Icc_self hu)
  have hgrad := (hg w hw (hnorm.trans hpr) hw₀ 1).trans
    (mul_le_mul_of_nonneg_left
      (add_le_add_right ((mul_le_mul_of_nonneg_left hnorm hL.le).trans hb) 1) hd.le)
  change |gradSum n x w 2 / sqrt n - z 1 + (info 1 t 1 0 * (sqrt n * w 1) +
    info 1 t 1 1 * (sqrt n * (w 2-t)))| ≤ d * (1+B) at hgrad
  rw [hw₁] at hgrad
  have hI : 0 < info 1 t 1 1 := (scoreMoments one_pos (interval ht)).posDef.diag_pos
  refine signed_step ht h he hL hp hw hI ?_ hgain
  have hscale : |sqrt n * p 1 - (proj t z).1| ≤ d := hc.1
  rw [← contact_score ht h]
  rw [show gradSum n x w 2 / sqrt n + info 1 t 1 1 * (sqrt n * (w 2-t)) -
      (z 1 - info 1 t 1 0 * (proj t z).1) =
      (gradSum n x w 2 / sqrt n - z 1 + (info 1 t 1 0 * (sqrt n * p 1) +
        info 1 t 1 1 * (sqrt n * (w 2-t)))) - info 1 t 1 0 * (sqrt n * p 1 - (proj t z).1)
      by ring]
  refine lt_of_le_of_lt (add_le_add (abs_sub _ _) le_rfl) ?_
  rw [abs_mul]
  exact lt_of_le_of_lt (add_le_add (add_le_add hgrad
    (mul_le_mul_of_nonneg_left hscale (abs_nonneg _))) le_rfl) h₂

end Asymptotics.SkewTHalfDecisionBound
