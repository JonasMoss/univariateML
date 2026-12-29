module

public import Asymptotics.Families.FKMLContactGapSpan
public import Asymptotics.Families.FKMLContactLeftSpanScore
public import Asymptotics.Families.FKMLContactProfileUniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite endpoint score with both location and scale free, issue #142 -/

@[expose] public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

def spanDistance (a e H : ℝ) := |H|+|e|+2*(1-a)

def spanScore (a t v : ℝ) := (scaleScore a t v+locationScore a t v/a)/(1+t)

def spanRatio (t e H : ℝ) := (1+H+t*(1-e))/(1+t)

def spanNoise (t p : ℝ) := anchoredScore t p/(1+t) - basePole t 1 (1-p)

variable {t a e H d p v k : ℝ}

theorem span_geometry (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hd : spanDistance a e H ≤ d) (hs : d ≤ 1/256) :
    spanScale t e H a ∈ Icc (1/2:ℝ) 2 ∧ |spanScale t e H a-1| ≤ d ∧
    spanRatio t e H ∈ Icc (1/2:ℝ) 2 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha0 : 0 < a := by linarith [ha.1]
  unfold spanDistance at hd
  have h₀ : 0 ≤ d := by linarith [abs_nonneg H,abs_nonneg e,ha.2]
  have hh : |H-t*e| ≤ |H|+|e| := by
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_pos ht0]
    exact add_le_add le_rfl (mul_le_of_le_one_left (abs_nonneg _) ht.2.le)
  have hw : 1 ≤ t*(1/a+1/t) := by
    rw [mul_add,mul_one_div,mul_one_div,div_self ht0.ne']
    linarith [div_pos ht0 ha0]
  have hx : 0 ≤ t*(1/a+1/t)-(1+t) ∧ t*(1/a+1/t)-(1+t) ≤ 2*(1-a) := by
    rw [mul_add,mul_one_div,mul_one_div,div_self ht0.ne']
    have h : t/a-t = t*(1-a)/a := by field_simp
    have h' : t*(1-a)/a ≤ 2*(1-a) := (div_le_iff₀ ha0).mpr (by
      nlinarith [mul_le_mul_of_nonneg_right (show t ≤ 2*a by linarith [ht.2,ha.1])
        (sub_nonneg.mpr ha.2)])
    have hnn := div_nonneg (mul_nonneg ht0.le (sub_nonneg.mpr ha.2)) ha0.le
    constructor <;> linarith
  have hy := abs_le.mp hh
  have hu : |spanScale t e H a-1| ≤ d := by
    have hpos := zero_lt_one.trans_le hw
    have hd' := le_mul_of_one_le_right h₀ hw
    rw [spanScale,abs_le,le_sub_iff_add_le,le_div_iff₀ hpos,sub_le_iff_le_add,div_le_iff₀ hpos]
    constructor <;> linarith
  have hv := abs_le.mp hu
  refine ⟨⟨by linarith,by linarith⟩,hu,?_⟩
  rw [spanRatio,mem_Icc,le_div_iff₀ (by positivity),div_le_iff₀ (by positivity)]
  constructor <;> linarith [ha.2]

private theorem span_change (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hv : v ∈ Ioo (0:ℝ) 1) {g σ : ℝ} (hy : 0 < g+H)
    (he : σ*gap t a (1-v) = g+H) (hσ : σ ∈ Icc (1/2:ℝ) 2) (hd : 1-a ≤ d)
    (hs : d ≤ k*(1/t-1)/600) :
    |spanScore a t v-anchoredScore t v/(1+t)| ≤
      300*(1+g⁻¹)*d+k/2*|(1/t-1)*((g+H)⁻¹-g⁻¹)| := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht1 : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hv0 := sub_pos.mpr hv.2
  have hgap : g+H ≤ 6*(1-v)^t := by
    rw [← he]
    have hσ0 : 0 < σ := by linarith [hσ.1]
    exact (mul_le_mul_of_nonneg_left (opposite_gap_upper ht ha hv) hσ0.le).trans
      (by nlinarith [mul_le_mul_of_nonneg_right hσ.2 (rpow_pos_of_pos hv0 t).le])
  have hpow : (1-v)^(-t) ≤ 6*(g+H)⁻¹ := by
    rw [rpow_neg hv0.le,← div_eq_mul_inv,le_div_iff₀ hy,inv_mul_eq_div,
      div_le_iff₀ (by positivity)]
    exact hgap
  have hpos : 0 ≤ d := (sub_nonneg.mpr ha.2).trans hd
  have hb := left_span_score_power ht ha hv
  have h₁ := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hd (by norm_num : (0:ℝ) ≤ 50))
    (show 0 ≤ 1+(1-v)^(-t) by positivity)
  have h₂ := mul_le_mul_of_nonneg_left hpow (show 0 ≤ 50*d by positivity)
  have h₃ := mul_le_mul_of_nonneg_left (le_abs_self ((g+H)⁻¹-g⁻¹)) hpos
  have h₄ := mul_le_mul_of_nonneg_right hs (abs_nonneg ((g+H)⁻¹-g⁻¹))
  rw [abs_mul,abs_of_pos ht1]
  unfold spanScore
  linarith only [hb,h₁,h₂,h₃,h₄,hpos]

theorem span_error (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) :
    ∃ C > (0:ℝ), ∃ δ > (0:ℝ), ∀ {a e H p v : ℝ}, a ∈ Icc (1/2:ℝ) 1 →
      spanDistance a e H ≤ δ → p ∈ Ioo (0:ℝ) 1 → v ∈ Ioo (0:ℝ) 1 →
      spanScale t e H a * gap t a (1-v) = 1+H-t*(gap 1 t p-1) →
      |spanScore a t v - poleTerm t 1 (1-p) H - spanNoise t p| ≤
        C*(1+(gap t 1 (1-p))⁻¹)*spanDistance a e H +
        k*|poleTerm t 1 (1-p) H-basePole t 1 (1-p)| := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ht1 : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hk0 := hk.1
  obtain ⟨C,hC,hpole⟩ := profile_pole ht (show k/2 ∈ Ioc (0:ℝ) 1 from
    ⟨half_pos hk.1,by linarith [hk.2]⟩)
  refine ⟨300+C,by positivity,min (1/256) (min (k/2/100) (k*(1/t-1)/600)),by positivity,?_⟩
  intro a e H p v ha hd hp hv he
  let d := spanDistance a e H
  have h₀ : |H| ≤ d := by unfold d spanDistance; linarith [abs_nonneg e,ha.2]
  have h₁ : 1-a ≤ d := by unfold d spanDistance; linarith [abs_nonneg e,abs_nonneg H,ha.2]
  have h₂ := (abs_nonneg H).trans h₀
  simp only [le_min_iff] at hd
  obtain ⟨hσ,hσ',_⟩ := span_geometry ht ha le_rfl hd.1
  have hgap : gap t 1 (1-p)+H = spanScale t e H a * gap t a (1-v) := by
    have h := contact_gap_complement ht0 (1-p)
    rw [sub_sub_cancel] at h
    linarith
  obtain ⟨hg,hz,hy,hh,hj⟩ := gap_perturbation ht h₀ hd.1 hp hv hσ hσ' ha
    (by linarith) hgap
  have h₃ := hpole p hp v hv H d h₂ hd.2.1 hg hz hy hh hj
  have h₄ := span_change ht ha hv hy hgap.symm hσ h₁ hd.2.2
  have heq : poleTerm t 1 (1-p) H-basePole t 1 (1-p) =
      (1/t-1)*((gap t 1 (1-p)+H)⁻¹-(gap t 1 (1-p))⁻¹) := by
    rw [basePole,poleTerm,poleTerm,add_zero,← mul_sub,sub_sub_sub_cancel_right]
  rw [← heq] at h₄
  have h := (abs_add_le _ _).trans (add_le_add h₃ h₄)
  unfold spanNoise
  unfold d at h
  rw [abs_le] at h ⊢
  constructor <;> linarith only [h]

end Asymptotics.FKMLContact
