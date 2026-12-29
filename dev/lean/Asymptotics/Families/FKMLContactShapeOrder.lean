module

public import Asymptotics.Families.FKMLGlobalBase
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Pointwise likelihood ordering at a single FKML contact

Issue #142. At a fixed location, scale and opposite shape at most one,
moving the left shape down from one reduces the density at every
interior quantile of the original distribution.
-/

@[expose] public section
noncomputable section
open Real Set Filter MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {q z : Chart} {a p : ℝ}

theorem tail_one_lt (ha : a < 1) (hp : p ∈ Ioo (0:ℝ) 1) :
    tail 1 p < tail a p := by
  obtain ⟨v,hv,he⟩ := exists_hasDerivAt_eq_slope (tail a) (fun u ↦ -(u ^ (a-1))) hp.2
    (fun u hu ↦ (tail_deriv a (hp.1.trans_le hu.1)).continuousAt.continuousWithinAt)
    (fun u hu ↦ tail_deriv a (hp.1.trans hu.1))
  rw [show tail a 1 = 0 by simp [tail],eq_div_iff (sub_pos.mpr hp.2).ne'] at he
  have h := one_lt_rpow_of_pos_of_lt_one_of_neg (hp.1.trans hv.1) hv.2 (sub_neg.mpr ha)
  rw [show tail 1 p = 1-p by simp [tail]]
  linarith only [he,mul_lt_mul_of_pos_right h (sub_pos.mpr hp.2)]

theorem contact_shape_dominates (hq : q ∈ domain) (hz : z ∈ domain)
    (hl : q.2.1 = 1) (he : z.1 = q.1)
    (hb : z.2.2 = q.2.2) (ha : z.2.1 < 1) (hp : p ∈ Ioo (0:ℝ) 1) :
    density (physical q p) z < density (physical q p) q := by
  rw [density_on hq hp,density]
  split
  · rename_i h
    let v := h.choose
    have hv : v ∈ Ioo (0:ℝ) 1 := h.choose_spec.1
    have hlt : physical z p < physical z v := by
      rw [show physical z v = physical q p from h.choose_spec.2]
      simp only [physical,he,hb,hl]
      exact add_lt_add_right (mul_lt_mul_of_pos_left
        (sub_lt_sub_left (tail_one_lt ha hp) _) hq.1) _
    have hpv := (physical_strictMono hz).lt_iff_lt hp hv |>.mp hlt
    have h₁ := one_lt_rpow_of_pos_of_lt_one_of_neg hv.1 hv.2 (sub_neg.mpr ha)
    have h₂ := rpow_le_rpow_of_nonpos (sub_pos.mpr hv.2) (sub_le_sub_left hpv.le 1)
      (sub_nonpos.mpr hq.2.2.2)
    unfold weight
    rw [he,hb,hl,sub_self,rpow_zero]
    apply inv_strictAnti₀ (by have := hq.1; have := sub_pos.mpr hp.2; positivity)
    exact mul_lt_mul_of_pos_left (add_lt_add_of_lt_of_le h₁ h₂) hq.1
  have hnc : ¬contact z (physical q p) := by
    rintro (⟨h,_⟩|⟨h,e⟩)
    · exact ha.ne h
    rw [physical,hl,show q.2.2 = 1 from hb.symm.trans h,he] at e
    simp only [tail,one_ne_zero,↓reduceIte,rpow_one,div_one] at e
    linarith only [e,mul_pos hq.1 (sub_pos.mpr hp.2)]
  rw [ite_eq_right hnc]
  exact weight_pos hq hp

theorem contact_shape_total_lt {n : ℕ} (hn : 0 < n) (u : ℕ → ℝ)
    (hu : ∀ i < n, u i ∈ Ioo (0:ℝ) 1)
    (hq : q ∈ domain) (hz : z ∈ domain)
    (hl : q.2.1 = 1) (he : z.1 = q.1)
    (hb : z.2.2 = q.2.2) (ha : z.2.1 < 1) :
    (∑ i ∈ Finset.range n, logE (physical q (u i)) z) <
      ∑ i ∈ Finset.range n, logE (physical q (u i)) q := by
  let x := fun i ↦ physical q (u i)
  let L := fun i ↦ log (density (x i) q)
  let U := fun i ↦ if density (x i) z = 0 then L i - 1 else log (density (x i) z)
  have hu' (i) (hi : i ∈ Finset.range n) : U i < L i := by
    unfold U
    split
    · exact sub_lt_self _ one_pos
    rename_i h
    exact log_lt_log ((density_nonneg hz _).lt_of_ne (Ne.symm h))
      (contact_shape_dominates hq hz hl he hb ha (hu i (Finset.mem_range.mp hi)))
  have hL : (∑ i ∈ Finset.range n, logE (x i) q) = (↑(∑ i ∈ Finset.range n, L i) : EReal) := by
    refine Eq.trans ?_ (map_sum Real.toERealAddHom _ _).symm
    refine Finset.sum_congr rfl fun i hi ↦ ite_eq_right ?_
    have h := hu i (Finset.mem_range.mp hi)
    rw [show x i = physical q (u i) from rfl,density_on hq h]
    exact (weight_pos hq h).ne'
  change _ < ∑ i ∈ Finset.range n, logE (x i) q
  rw [hL]
  refine lt_of_le_of_lt ?_ (EReal.coe_lt_coe_iff.mpr
    (Finset.sum_lt_sum_of_nonempty (Finset.nonempty_range_iff.mpr hn.ne') hu'))
  refine le_trans ?_ (map_sum Real.toERealAddHom U (Finset.range n)).symm.le
  refine Finset.sum_le_sum fun i _ ↦ ?_
  change logE (x i) z ≤ ↑(U i)
  unfold logE AffinityWindow.logL U
  split
  · exact bot_le
  exact le_rfl

end Asymptotics.FKMLContact
