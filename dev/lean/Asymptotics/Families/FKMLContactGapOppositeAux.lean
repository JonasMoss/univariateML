module

public import Asymptotics.Families.FKMLFastLimit
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing fast shapes at a fixed physical distance from the endpoint

Issue #142. Write c=1/a, h=u^a and z=h^(c-1). The distance is
h*(c+z). At fixed distance the change in z is uniformly Lipschitz in c
when the shape stays in a compact subinterval of (0,1).
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

theorem contact_distance {a u : ℝ} (ha : 0 < a) (hu : 0 < u) :
    gap a 1 u / a = u^a * (1/a + (u^a)^(1/a-1)) := by
  rw [mul_add,rpow_sub_one (rpow_pos_of_pos hu a).ne',
    mul_div_cancel₀ _ (rpow_pos_of_pos hu a).ne',← rpow_mul hu.le,
    mul_one_div_cancel ha.ne',rpow_one]
  simp [gap,FKMLWindows.opposite]
  field_simp

theorem distance_score {a u d : ℝ} (ha : 0 < a) (hu : u ∈ Ioc (0:ℝ) 1)
    (hd : d = gap a 1 u / a) :
    let c := 1/a
    let h := u^a
    let z := h^(c-1)
    let l := h*log h
    d*(-a*leftScore a 1 u) = (c+z)*(l/(1+z)+(c-1)*(1-h+l)/(1+z)^2) := by
  have hx := hu.1
  have hv : velocity a u = 1/a^2 + u^a*log u/a - u^a/a^2 := by
    rcases hu.2.eq_or_lt with h|h
    · rw [h]; simp [velocity]
    exact fast_velocity ha ⟨hx,h⟩
  have hz : (u^a)^(1/a-1) = (u^(a-1))⁻¹ := by
    rw [← rpow_mul hx.le,show a*(1/a-1) = -(a-1) by field_simp; ring,rpow_neg hx.le]
  have hr : u^(a-2) = (u^(a-1))^2/u^a := by
    rw [← rpow_two,← rpow_mul hx.le,← rpow_sub hx]
    ring_nf
  dsimp only
  rw [hd,contact_distance ha hx,hz,leftScore,hv,log_rpow hx]
  simp only [displacement,locationScore,contribution,sub_self,rpow_zero,zero_mul,zero_div,
    zero_sub,hr]
  have h₀ := rpow_pos_of_pos hx a
  have h₁ := rpow_pos_of_pos hx (a-1)
  field_simp
  ring

theorem distance_power {c b x y δ : ℝ} (hδ : 0 < δ)
    (hb : 1+δ ≤ b) (hc : c ≤ 4) (h : b ≤ c)
    (hx : x ∈ Ioc (0:ℝ) 1) (hy : y ∈ Ioc (0:ℝ) 1)
    (he : x*(c+x^(c-1)) = y*(b+y^(b-1))) :
    |x^(c-1)-y^(b-1)| ≤ (1/δ+3)*(c-b) := by
  let z := x^(c-1)
  let w := y^(b-1)
  have hz : 0 < z := rpow_pos_of_pos hx.1 _
  have hw : 0 < w := rpow_pos_of_pos hy.1 _
  have hw1 : w ≤ 1 := rpow_le_one hy.1.le hy.2 (by linarith)
  change x*(c+z) = y*(b+w) at he
  have hzw : z ≤ w := by
    by_contra! hh
    have hxy : x ≤ y := by
      apply le_of_mul_le_mul_right _ (show 0 < c+z by linarith)
      rw [he]
      exact mul_le_mul_of_nonneg_left (by linarith) hy.1.le
    exact hh.not_ge ((rpow_le_rpow hx.1.le hxy (show 0 ≤ c-1 by linarith)).trans
      (rpow_le_rpow_of_exponent_ge hy.1 hy.2 (by linarith)))
  have hratio : log y - log x ≤ c-b := by
    have hh : y/x ≤ 1+(c-b) := by
      rw [div_le_iff₀ hx.1]
      apply le_of_mul_le_mul_right _ (show 0 < b+w by linarith)
      rw [← he,mul_comm (1+(c-b)),mul_assoc]
      apply mul_le_mul_of_nonneg_left _ hx.1.le
      nlinarith [mul_nonneg (sub_nonneg.mpr h) (show 0 ≤ b+w-1 by linarith)]
    have hh' := log_le_sub_one_of_pos (div_pos hy.1 hx.1)
    rw [log_div hy.1.ne' hx.1.ne'] at hh'
    linarith
  have hlog : -(log y)*w ≤ 1/δ := by
    have hlog' := abs_log_mul_self_rpow_lt y (b-1) hy.1 hy.2 (by linarith)
    rw [neg_mul]
    exact (neg_le_abs _).trans (hlog'.le.trans (one_div_le_one_div_of_le hδ (by linarith)))
  have hu : w-z ≤ (log w-log z)*w := by
    have hh := log_le_sub_one_of_pos (div_pos hz hw)
    rw [log_div hz.ne' hw.ne'] at hh
    have hh' : (w-z)/w ≤ log w-log z := by rw [sub_div,div_self hw.ne']; linarith
    exact (div_le_iff₀ hw).mp hh'
  change |z-w| ≤ _
  rw [abs_of_nonpos (sub_nonpos.mpr hzw)]
  apply le_trans (by linarith only [hu] : -(z-w) ≤ (log w-log z)*w)
  have hl : log w-log z = (c-b)*(-log y) + (c-1)*(log y-log x) := by
    unfold w z
    rw [log_rpow hy.1,log_rpow hx.1]
    ring
  rw [hl,add_mul,mul_assoc,mul_assoc]
  have h₁ := mul_le_mul_of_nonneg_left hlog (sub_nonneg.mpr h)
  have h₂ := mul_le_mul_of_nonneg_left
    ((mul_le_mul_of_nonneg_right hratio hw.le).trans (mul_le_of_le_one_right (sub_nonneg.mpr h) hw1))
    (show 0 ≤ c-1 by linarith)
  nlinarith only [h₁,h₂,mul_le_mul_of_nonneg_right (show c-1 ≤ 3 by linarith) (sub_nonneg.mpr h)]

end Asymptotics.FKMLContact
