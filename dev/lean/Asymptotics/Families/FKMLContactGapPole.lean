module

public import Asymptotics.Families.FKMLContactFractionalIncrement
import Mathlib.Tactic

set_option linter.style.header false

/-! # Pole approximation along a moving FKML contact profile, issue #142 -/

public section
noncomputable section
open Real Set Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

variable {t k : ℝ}

private theorem pole_error {z y g d a : ℝ} (ha : a ∈ Icc (0:ℝ) 1)
    (hg : 0 < g) (hz : 0 < z) (hy : 0 < y) (hd : 0 ≤ d) (hd' : d ≤ k/100)
    (h : |y-z| ≤ 10*d*z) :
    |a*(z⁻¹-y⁻¹)| ≤ k/4*|a*(y⁻¹-g⁻¹)| + 10*d*g⁻¹ := by
  have h₁ : |a*(z⁻¹-y⁻¹)| ≤ 10*d*(a*y⁻¹) := by
    rw [show a*(z⁻¹-y⁻¹) = (y-z)/z*(a*y⁻¹) by field_simp,
      abs_mul,abs_div,abs_of_pos hz,abs_of_nonneg (mul_nonneg ha.1 (inv_pos.mpr hy).le)]
    exact mul_le_mul_of_nonneg_right ((div_le_iff₀ hz).mpr h)
      (mul_nonneg ha.1 (inv_pos.mpr hy).le)
  have h₂ : a*y⁻¹ ≤ |a*(y⁻¹-g⁻¹)| + g⁻¹ := by
    linarith [le_abs_self (a*(y⁻¹-g⁻¹)),mul_le_of_le_one_left (inv_pos.mpr hg).le ha.2]
  apply h₁.trans
  apply (mul_le_mul_of_nonneg_left h₂ (by positivity : 0 ≤ 10*d)).trans
  rw [mul_add]
  exact add_le_add_left (mul_le_mul_of_nonneg_right (by linarith) (abs_nonneg _)) _

theorem profile_pole (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) :
    ∃ C > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioo (0:ℝ) 1, ∀ H d : ℝ,
      let g := gap t 1 (1-p)
      let z := gap t 1 (1-v)
      0 ≤ d → d ≤ k/100 → 0 < g → 0 < z → 0 < g+H →
      |z-g| ≤ 21*d → |g+H-z| ≤ 10*d*z →
      |(anchoredScore t v/(1+t)-anchoredScore t p/(1+t)) -
        (poleTerm t 1 (1-p) H-basePole t 1 (1-p))| ≤
        C*(1+g⁻¹)*d + k*|poleTerm t 1 (1-p) H-basePole t 1 (1-p)| := by
  obtain ⟨C,hC,hb⟩ := fractional_increment ht (half_pos hk.1)
  refine ⟨21*C+20,by positivity,?_⟩
  intro p hp v hv H d g z hd hd' hg hz hy hs hrel
  have ht0 : 0 < t := by linarith [ht.1]
  have ha : 1/t-1 ∈ Icc (0:ℝ) 1 := by
    constructor
    · exact sub_nonneg.mpr ((le_div_iff₀ ht0).mpr (by linarith [ht.2]))
    · rw [sub_le_iff_le_add,div_le_iff₀ ht0]
      linarith [ht.1]
  let A := basePole t 1 (1-v)-basePole t 1 (1-p)
  let B := poleTerm t 1 (1-p) H-basePole t 1 (1-p)
  let D := anchoredScore t v/(1+t)-anchoredScore t p/(1+t)
  have hab : |A-B| ≤ k/4*|B| + 10*d*g⁻¹ := by
    have he : A-B = (1/t-1)*(z⁻¹-(g+H)⁻¹) := by
      simp only [A,B,g,z,basePole,poleTerm,add_zero]
      ring
    have he' : B = (1/t-1)*((g+H)⁻¹-g⁻¹) := by
      simp only [B,g,basePole,poleTerm,add_zero]
      ring
    rw [he,he']
    exact pole_error ha hg hz hy hd hd' hrel
  have hh := hb (1-p) ⟨sub_pos.mpr hp.2,sub_le_self _ hp.1.le⟩
    (1-v) ⟨sub_pos.mpr hv.2,sub_le_self _ hv.1.le⟩
  rw [sub_sub_cancel,sub_sub_cancel] at hh
  change |D-A| ≤ C*|z-g| + k/2*|A| at hh
  change |D-B| ≤ (21*C+20)*(1+g⁻¹)*d+k*|B|
  have ha' := mul_le_mul_of_nonneg_left (abs_sub_abs_le_abs_sub A B) (half_pos hk.1).le
  have hk' := mul_le_of_le_one_left (abs_nonneg (A-B)) (by linarith [hk.2] : k/2 ≤ 1)
  linarith only [hh,hab,ha',hk',abs_sub_le D A B,mul_le_mul_of_nonneg_left hs hC.le,
    show 0 ≤ C*g⁻¹*d by positivity,hd]

end Asymptotics.FKMLContact
