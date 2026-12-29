module

public import Asymptotics.Families.FKMLContactStripEdge
public import Asymptotics.Families.FKMLContactStripInterior
import Mathlib.Tactic

set_option linter.style.header false

/-! # A polynomial modulus outside the contact strip, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact
open Strip

variable {t γ : ℝ}

private theorem radius (hg : 0 < γ) :
    ∃ L : ℕ, ∀ᶠ n : ℕ in atTop, let d := ((n:ℝ)^L)⁻¹
      d ∈ Ioc (0:ℝ) (1/2) ∧ 1000*d^γ ≤ ((n:ℝ)^20)⁻¹ := by
  obtain ⟨L,hL⟩ := exists_nat_gt (20/γ)
  have hL' := (div_lt_iff₀ hg).mp hL
  have hl : 0 < L := by exact_mod_cast (show (0:ℝ)<L by exact lt_trans (by positivity) hL)
  have ht := (tendsto_rpow_atTop (show 0 < L*γ-20 by linarith)).comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  refine ⟨L,?_⟩
  filter_upwards [eventually_ge_atTop (2:ℕ),ht.eventually (eventually_ge_atTop 1000)] with n hn he
  have hn' : (2:ℝ) ≤ n := by exact_mod_cast hn
  have hn0 : 0 < (n:ℝ) := by linarith
  have h₁ : 2 ≤ (n:ℝ)^L := hn'.trans (le_self_pow₀ (by linarith) hl.ne')
  dsimp only
  refine ⟨⟨by positivity,by rw [inv_le_iff_one_le_mul₀ (by positivity : 0 < (n:ℝ)^L)];linarith⟩,?_⟩
  change 1000 ≤ (n:ℝ)^(L*γ-20:ℝ) at he
  rw [rpow_sub hn0,rpow_mul hn0.le,rpow_natCast,show (20:ℝ) = (↑(20:ℕ):ℝ) by norm_num,
    rpow_natCast] at he
  rw [inv_rpow (by positivity),← div_eq_mul_inv,div_le_iff₀ (by positivity),inv_mul_eq_div]
  exact he

theorem strip_bound (ht : t ∈ Ico (-1:ℝ) 1) :
    ∃ R > (0:ℝ), ∃ k : ℕ, ∀ᶠ n : ℕ in atTop,
      ∀ q ∈ domain ∩ Metric.ball (trueParam 1 t) R,
      ∀ z ∈ domain ∩ Metric.ball (trueParam 1 t) R,
      ‖q-z‖ ≤ ((n:ℝ)^k)⁻¹ → ∀ x : ℝ, ((n:ℝ)^20)⁻¹ ≤ |x-(z.1.1-z.1.2/z.2.1)| →
        density x q - density x z ≤ ((n:ℝ)^20)⁻¹ := by
  let γ := min (1/2:ℝ) ((1-t)/2)
  have hg : 0 < γ := lt_min (by norm_num) (half_pos (sub_pos.mpr ht.2))
  have hg' : γ ≤ 1/2 := min_le_left _ _
  have hnear (q : Chart) (hq : q ∈ Metric.ball (trueParam 1 t) γ) :
      q.1.2 ∈ Icc (1/2:ℝ) 2 ∧ 1/2 ≤ q.2.1 ∧ γ ≤ 1-q.2.2 := by
    simp only [Metric.mem_ball,dist_eq_norm,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,
      norm_eq_abs,max_lt_iff,abs_lt] at hq
    have : γ ≤ (1-t)/2 := min_le_right _ _
    exact ⟨⟨by linarith,by linarith⟩,by linarith,by linarith⟩
  obtain ⟨L,hL⟩ := radius hg
  refine ⟨γ,hg,L*15,?_⟩
  filter_upwards [hL] with n hd q hq z hz hn x hx
  let d := ((n:ℝ)^L)⁻¹
  obtain ⟨hd,hD⟩ := hd
  obtain ⟨hs,ha,hb⟩ := hnear q hq.2
  obtain ⟨hs',ha',_⟩ := hnear z hz.2
  rw [pow_mul,← inv_pow] at hn
  have hd1 : d ≤ 1 := hd.2.trans (by norm_num)
  have hle : d ≤ d^γ := self_le_rpow_of_le_one hd.1.le hd1 (by linarith)
  have hdist := edge_close ha ha' hs' (hn.trans (pow_le_of_le_one hd.1.le hd1 (by decide)))
  have hD0 := rpow_pos_of_pos hd.1 γ
  have hfar : 8*d^γ < |x-edge q| := by
    have htri := abs_sub_le x (edge q) (edge z)
    change _ ≤ |x-edge z| at hx
    linarith only [htri,hx,hdist,hD,hle,hD0]
  have hz0 := density_nonneg hz.1 x
  by_cases hi : ∃ u ∈ Ioo (0:ℝ) 1, physical q u = x
  · obtain ⟨p,hp,rfl⟩ := hi
    have hp₀ : d ≤ p := le_of_not_gt fun h ↦
      hfar.not_ge (edge_distance hq.1 hs.2 ha hg' hd hp h.le)
    rcases le_total p (1-d) with hu|hu
    · exact (interior hq.1 hz.1 hs hs' hd ⟨hp₀,hu⟩ hn).trans
        ((mul_le_mul_of_nonneg_left hle (by norm_num)).trans hD)
    have hh := opposite_small hq.1 hs.1 hg hb hp (show 1-p ≤ d by linarith)
    linarith only [hh,hD,hD0,hz0]
  have hc : ¬contact q x := by
    rintro (⟨h,rfl⟩|⟨h,_⟩)
    · simp [edge,h] at hfar
      linarith
    linarith
  rw [density,dite_eq_right hi,ite_eq_right hc]
  exact (sub_nonpos.mpr hz0).trans (by positivity)

end Asymptotics.FKMLContact
