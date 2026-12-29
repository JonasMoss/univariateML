module

public import Asymptotics.Families.FKMLContactFit
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Endpoint bounds for likelihood nets near an FKML contact

Issue #142. At the left end we retain a narrow exceptional interval.
At the opposite end the density itself has a uniform power bound.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact.Strip

def edge (q : Chart) := q.1.1 - q.1.2 / q.2.1

variable {q z : Chart} {p d γ : ℝ}

theorem edge_close (ha : 1/2 ≤ q.2.1) (hb : 1/2 ≤ z.2.1)
    (hs : z.1.2 ∈ Icc (1/2:ℝ) 2) (hn : ‖q-z‖ ≤ d) :
    |edge q - edge z| ≤ 11*d := by
  simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,norm_eq_abs,max_le_iff] at hn
  have h₀ : 0 < q.2.1 := by linarith
  have h₁ : 0 < z.2.1 := by linarith
  have hd := (abs_nonneg _).trans hn.1.1
  have hc : |(q.2.1)⁻¹-(z.2.1)⁻¹| ≤ 4*d := by
    rw [inv_sub_inv h₀.ne' h₁.ne',abs_div,abs_sub_comm,abs_of_pos (mul_pos h₀ h₁),
      div_le_iff₀ (mul_pos h₀ h₁)]
    nlinarith [hn.2.1,mul_le_mul_of_nonneg_left (mul_le_mul ha hb (by norm_num) h₀.le) hd]
  rw [edge,edge,sub_sub_sub_comm,div_eq_mul_inv,div_eq_mul_inv,
    show q.1.2*q.2.1⁻¹ - z.1.2*z.2.1⁻¹ =
      (q.1.2-z.1.2)*q.2.1⁻¹ + z.1.2*(q.2.1⁻¹-z.2.1⁻¹) by ring]
  apply (abs_sub _ _).trans
  apply (add_le_add hn.1.1 (abs_add_le _ _)).trans
  rw [abs_mul,abs_mul,abs_of_pos (inv_pos.mpr h₀),abs_of_pos (by linarith [hs.1] : 0 < z.1.2)]
  have hi : q.2.1⁻¹ ≤ 2 := by rw [inv_le_iff_one_le_mul₀ h₀];linarith
  linarith only [mul_le_mul hn.1.2 hi (by positivity) hd,
    mul_le_mul hs.2 hc (abs_nonneg _) (by norm_num)]

theorem edge_distance (hq : q ∈ domain) (hs : q.1.2 ≤ 2) (ha : 1/2 ≤ q.2.1)
    (hg : γ ≤ 1/2) (hd : d ∈ Ioc (0:ℝ) (1/2))
    (hp : p ∈ Ioo (0:ℝ) 1) (h : p ≤ d) :
    |physical q p - edge q| ≤ 8*d^γ := by
  have ha' : 0 < q.2.1 := by linarith
  have hd' : d ≤ 1 := by linarith [hd.2]
  have hD : d ≤ d^γ := self_le_rpow_of_le_one hd.1.le hd' (by linarith)
  have hp' := hp.1
  have hu := FKMLWindows.opposite_bounds hq.2.2.1 hq.2.2.2 hp.1.le hp.2
  have h₁ : tail q.2.2 (1-p) ≤ 2*d := by
    apply hu.2.trans
    rw [div_le_iff₀ (sub_pos.mpr hp.2)]
    nlinarith [hd.2,hd.1]
  have h₂ : p^q.2.1/q.2.1 ≤ 2*d^γ := by
    rw [div_le_iff₀ ha']
    have hl := (rpow_le_rpow hp.1.le h ha'.le).trans
      (rpow_le_rpow_of_exponent_ge hd.1 hd' (hg.trans ha))
    nlinarith [mul_le_mul_of_nonneg_left ha (rpow_pos_of_pos hd.1 γ).le]
  have he : physical q p-edge q = q.1.2*(tail q.2.2 (1-p) + p^q.2.1/q.2.1) := by
    rw [physical,edge,show tail q.2.1 p = (1-p^q.2.1)/q.2.1 by simp [tail,ha'.ne']]
    ring
  have h₃ : 0 ≤ tail q.2.2 (1-p) := hp.1.le.trans hu.1
  rw [he,abs_of_nonneg (mul_nonneg hq.1.le (add_nonneg h₃ (by positivity)))]
  linarith only [mul_le_mul_of_nonneg_right hs
    (show 0 ≤ tail q.2.2 (1-p)+p^q.2.1/q.2.1 by positivity),h₁,h₂,hD]

theorem opposite_small (hq : q ∈ domain) (hs : 1/2 ≤ q.1.2) (hg : 0 < γ)
    (hb : γ ≤ 1-q.2.2) (hp : p ∈ Ioo (0:ℝ) 1) (h : 1-p ≤ d) :
    density (physical q p) q ≤ 2*d^γ := by
  have hy := sub_pos.mpr hp.2
  have hx := hp.1
  have hh : (1-p)^(1-q.2.2) ≤ d^γ :=
    (rpow_le_rpow_of_exponent_ge hy (sub_le_self _ hx.le) hb).trans
      (rpow_le_rpow hy.le h hg.le)
  rw [density_on hq hp,weight]
  apply le_trans _ (mul_le_mul_of_nonneg_left hh (by norm_num : (0:ℝ) ≤ 2))
  rw [show 1-q.2.2 = -(q.2.2-1) by ring,rpow_neg hy.le,← div_eq_mul_inv,
    le_div_iff₀ (by positivity),inv_mul_eq_div,div_le_iff₀ (by have := hq.1; positivity)]
  nlinarith [mul_le_mul_of_nonneg_right hs (rpow_pos_of_pos hy (q.2.2-1)).le,
    mul_pos hq.1 (rpow_pos_of_pos hx (q.2.1-1))]

theorem density_bound (hq : q ∈ domain) (hs : 1/2 ≤ q.1.2) (x : ℝ) :
    density x q ≤ 1 := by
  unfold density
  split
  · rename_i h
    obtain ⟨hp,_⟩ := h.choose_spec
    have ha := one_le_rpow_of_pos_of_le_one_of_nonpos hp.1 hp.2.le (sub_nonpos.mpr hq.2.1.2)
    have hb := one_le_rpow_of_pos_of_le_one_of_nonpos (sub_pos.mpr hp.2)
      (sub_le_self _ hp.1.le) (sub_nonpos.mpr hq.2.2.2)
    have hh := mul_le_mul_of_nonneg_left (add_le_add ha hb) hq.1.le
    exact inv_le_one_of_one_le₀ (by linarith)
  split
  · exact inv_le_one_of_one_le₀ (by linarith)
  exact zero_le_one

end Asymptotics.FKMLContact.Strip
