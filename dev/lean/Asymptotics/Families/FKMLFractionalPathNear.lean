module

public import Asymptotics.Families.FKMLFractionalPathShape
public import Asymptotics.Families.FKMLFractionalPathDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Nuisance comparison at the true near-edge gap

Multiplying the normalized score by the true gap isolates three changes:
the pole coefficient, the span and the bounded product of gap and spatial score.

## Deviations
The comparison is local to true gaps at most 1/16 and uses a log-weighted
integrable envelope.
-/

@[expose] public section
noncomputable section
open Real Set
namespace Asymptotics.FKMLFractional.Path

variable {t r a b p w y L D C η : ℝ}

private theorem half_quantile (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hy : gap t r p ≤ 1 / 2) : p ∈ Ioc (0 : ℝ) (1/2) :=
  ⟨hp.1,(self_le_rpow_of_le_one hp.1.le hp.2.le ht.2.le).trans
    ((power_le_gap (by linarith [ht.1] : 0 < t)
    (show r ∈ Icc (-1:ℝ) 1 from ⟨by linarith [hr.1],hr.2.le⟩) ⟨hp.1.le,hp.2⟩).trans hy)⟩

private theorem half_H (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) : |H t r p| ≤ 57 := by
  have h : |H t r p - (1/t-1)| ≤ 56 * p ^ (1-t) :=
    FKMLFractionalDensity.pole_error ht ⟨by linarith [hr.1],hr.2.le⟩ hp
  have ht0 : 0 < t := by linarith [ht.1]
  have hc : 1/t < 2 := (div_lt_iff₀ ht0).mpr (by linarith [ht.1])
  have hd := Real.rpow_le_one hp.1.le (by linarith [hp.2]) (sub_nonneg.mpr ht.2.le)
  rw [abs_le] at h ⊢
  constructor <;> linarith [one_div_pos.mpr ht0]

private theorem ratio_near (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (_ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (h1 : |a - t| ≤ D) (h2 : |b - r| ≤ D) : |a/b-t/r| ≤ 6*D := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hD := (abs_nonneg _).trans h1
  have h3 : t/r ≤ 2 := (div_le_iff₀ hr0).mpr (by linarith [hr.1,ht.2])
  rw [show a/b-t/r = ((a-t) - t/r*(b-r))/b by field_simp; ring,
    abs_div,abs_of_pos hb0,div_le_iff₀ hb0]
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_of_pos (div_pos ht0 hr0)]
  nlinarith [mul_le_mul h3 h2 (abs_nonneg _) (by norm_num),hb.1]

private theorem scalar_near (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (ha : a ∈ Ioo (1 / 2 : ℝ) 1)
    (h1 : |a - t| ≤ D) (hη : 0 < η) (hβ : η ≤ 1 / a - 1) :
    |(1/t-1)/(1/a-1) - 1| ≤ 4*D/η := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha0 : 0 < a := by linarith [ha.1]
  have hb := hη.trans_le hβ
  have hD := (abs_nonneg _).trans h1
  have h : |1/t-1/a| ≤ 4*D := by
    rw [show 1/t-1/a = (a-t)/(a*t) by field_simp,
      abs_div,abs_of_pos (mul_pos ha0 ht0),div_le_iff₀ (mul_pos ha0 ht0)]
    nlinarith [mul_le_mul ha.1.le ht.1.le (by norm_num) ha0.le,
      mul_le_mul_of_nonneg_left (mul_le_mul ha.1.le ht.1.le (by norm_num) ha0.le) hD]
  rw [show (1/t-1)/(1/a-1) - 1 = (1/t-1/a)/(1/a-1) by
      rw [div_sub_one hb.ne']; congr 1; ring,
    abs_div,abs_of_pos hb]
  exact div_le_div₀ (by positivity) h hη hβ

private theorem algebra_near {s A B W E : ℝ}
    (hy : y ∈ Ioc (0 : ℝ) 1) (hL : 1 ≤ L) (hW : 1 ≤ W)
    (hD : 0 ≤ D) (hE : D ≤ E) (hη : 0 < η)
    (hs : |s - 1| ≤ 4 * D / η) (hd : |L - W| ≤ 3 * D)
    (hA : |A| ≤ 57) (hB : |B| ≤ 57) (hAB : |A - B| ≤ 10 * C * E) :
    |s*((1-y/L)*A-y/L) - ((1-y/W)*B-y/W)| ≤ (232/η+174+10*C)*E := by
  have hL0 := zero_lt_one.trans_le hL
  have hW0 := zero_lt_one.trans_le hW
  have hy0 := hy.1
  have hl := div_pos hy0 hL0
  have hl' := (div_le_self hy0.le hL).trans hy.2
  have h₁ : |1-y/L| ≤ 1 := by
    rw [abs_of_nonneg (sub_nonneg.mpr hl')]
    linarith
  have h₂ : |(1-y/L)*A-y/L| ≤ 58 := by
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_pos hl]
    linarith [mul_le_mul h₁ hA (abs_nonneg _) (by norm_num)]
  have h₃ : |B+1| ≤ 58 := by
    apply (abs_add_le _ _).trans
    rw [abs_one]
    linarith
  have h₄ : |y/W-y/L| ≤ 3*D := by
    rw [show y/W-y/L = (y/L)*(L-W)/W by field_simp,
      abs_div,abs_mul,abs_of_pos hW0,abs_of_pos hl]
    exact (div_le_self (by positivity) hW).trans
      ((mul_le_of_le_one_left (abs_nonneg _) hl').trans hd)
  rw [show s*((1-y/L)*A-y/L) - ((1-y/W)*B-y/W) =
      (s-1)*((1-y/L)*A-y/L) + (1-y/L)*(A-B) + (y/W-y/L)*(B+1) by ring]
  refine (abs_add_le _ _).trans ((add_le_add (abs_add_le _ _) le_rfl).trans ?_)
  rw [abs_mul,abs_mul,abs_mul]
  refine (add_le_add (add_le_add (mul_le_mul hs h₂ (abs_nonneg _) (by positivity))
    ((mul_le_of_le_one_left (abs_nonneg _) h₁).trans hAB))
    (mul_le_mul h₄ h₃ (abs_nonneg _) (by positivity))).trans ?_
  have h₅ := mul_le_mul_of_nonneg_left hE (inv_pos.mpr hη).le
  simp only [div_eq_mul_inv]
  linarith

private theorem scaled_eq (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hL : 1 ≤ L) (hy : 0 < y) (hg : gap a b w = (1 + a / b) * y / L) :
    y * (endpointScore a b w * ((1/t-1)/(L*(1/a-1)))) =
      (1/t-1)/(1/a-1) * ((1-y/L) * H a b w - y/L) := by
  have hL0 := zero_lt_one.trans_le hL
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hc : 0 < 1/a-1 := sub_pos.mpr ((lt_div_iff₀ ha0).mpr (by linarith [ha.2]))
  unfold endpointScore H
  rw [hg]
  field_simp

private theorem relative_near (hL : 1 ≤ L) (hy : 0 < y) (hd : |1 + a / b - L| ≤ 9 * D) :
    rel ((1+a/b)*y/L) y ≤ 9*D := by
  have hL0 := zero_lt_one.trans_le hL
  unfold rel
  refine (div_le_div_of_nonneg_left (abs_nonneg _) hy (le_max_right _ _)).trans ?_
  rw [show (1+a/b)*y/L - y = (1+a/b-L)/L*y by field_simp,
    abs_mul,abs_of_pos hy,mul_div_cancel_right₀ _ hy.ne',abs_div,abs_of_pos hL0]
  exact (div_le_self (abs_nonneg _) hL).trans hd

/-- The path comparison at the true gap, on the active side. -/
theorem path_compare_near (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hη : η ∈ Ioo (0 : ℝ) 1) :
    ∃ K : ℝ, 0 < K ∧ ∀ {q : Chart} {p u : ℝ},
      q.2.1 ∈ Ioo (1/2:ℝ) 1 → q.2.2 ∈ Ioo (1/2:ℝ) 1 →
      η ≤ 1/q.2.1-1 → spanUnits t r q ∈ Icc (1:ℝ) 4 → ‖q - truth t r‖ ≤ 1/64 →
      p ∈ Ioo (0:ℝ) 1 → u ∈ Ioo (0:ℝ) 1 →
      gap q.2.1 q.2.2 u = (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q →
      let β := 1/t-1
      let y := gap t r p
      let L := spanUnits t r q
      let R := pathR q.2.1 q.2.2 L β
      let B := K * ‖q-truth t r‖ * ((1+|log p|)/y + (1+|log (1-p)|)/gap r t (1-p))
      y ≤ 1/16 → |R y + β/y - endpointScore t r p/(1+t/r)| ≤ B := by
  obtain ⟨C,hC,h⟩ := H_comparison (show (1/2:ℝ) < 1 by norm_num)
  have hη0 := hη.1
  let K := 232/η+174+10*C
  have hK : 0 < K := by unfold K; positivity
  refine ⟨K,hK,?_⟩
  intro q p u ha hb hβ hL _ hp _ _
  let a := q.2.1
  let b := q.2.2
  let D := ‖q-truth t r‖
  let L := spanUnits t r q
  let y := gap t r p
  let W := 1+t/r
  intro β _ _ R B hsmall
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < a := by unfold a; linarith [ha.1]
  have hb0 : 0 < b := by unfold b; linarith [hb.1]
  have hy : 0 < y := gap_pos' ht hr hp
  have hW : 1 ≤ W := le_add_of_nonneg_right (by positivity)
  have hL0 : 0 < L := zero_lt_one.trans_le hL.1
  have hD : 0 ≤ D := norm_nonneg _
  have h1 : |a-t| ≤ D := by simp [a,D,truth,Prod.norm_def,Real.norm_eq_abs]
  have h2 : |b-r| ≤ D := by simp [b,D,truth,Prod.norm_def,Real.norm_eq_abs]
  have h3 : |q.1.1| ≤ D := by simp [D,truth,Prod.norm_def,Real.norm_eq_abs]
  have h4 : |q.1.2| ≤ D := by simp [D,truth,Prod.norm_def,Real.norm_eq_abs]
  have hd : |L-W| ≤ 3*D := by
    have hh : t/r ≤ 2 := (div_le_iff₀ hr0).mpr (by linarith [ht.2,hr.1])
    rw [show L-W = q.1.1 + t/r * q.1.2 by unfold L W spanUnits; ring]
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_of_pos (div_pos ht0 hr0)]
    linarith [mul_le_mul hh h4 (abs_nonneg _) (by norm_num)]
  have hd' : |1+a/b-L| ≤ 9*D := by
    have hh : |a/b-t/r| ≤ 6*D := ratio_near ht hr ha hb h1 h2
    unfold W at hd
    rw [abs_le] at hh hd ⊢
    constructor <;> linarith
  have hw : (1+a/b)*y/L ∈ Ioc (0 : ℝ) (1/2) := by
    have hh : a/b ≤ 2 := (div_le_iff₀ hb0).mpr (by unfold a b; linarith [ha.2,hb.1])
    refine ⟨by positivity,(div_le_iff₀ hL0).mpr ?_⟩
    have hh' : y ≤ 1/16 := hsmall
    have hL' : 1 ≤ L := hL.1
    nlinarith
  obtain ⟨w,hw',he⟩ := solve_gap ha0 hb0
    (show (1+a/b)*y/L ∈ Ioo 0 (1+a/b) from
      ⟨hw.1,by linarith [hw.2,div_pos ha0 hb0]⟩)
  have hp' := half_quantile ht hr hp (by linarith [hsmall])
  have hw'' : w ∈ Ioc (0:ℝ) (1/2) := half_quantile ha hb hw' (he.trans_le hw.2)
  have hE : D ≤ D * (1+|log p|) :=
    le_mul_of_one_le_right hD (le_add_of_nonneg_right (abs_nonneg _))
  have hAB : |H a b w - H t r p| ≤ 10*C*(D * (1+|log p|)) := by
    apply (h ha hb ht hr hp' hw'' h1 h2).trans
    change C * (D * (1 + |log p|) + rel (gap a b w) y) ≤ _
    rw [he]
    have hh := relative_near hL.1 hy hd'
    nlinarith
  have hx := algebra_near (show y ∈ Ioc (0:ℝ) 1 from ⟨hy, by unfold y; linarith [hsmall]⟩)
    hL.1 hW hD hE hη0 (scalar_near ht ha h1 hη0 hβ) hd
    (half_H ha hb hw'') (half_H ht hr hp') hAB
  have hz := gap_pos' hr ht (show 1-p ∈ Ioo (0:ℝ) 1 from ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩)
  apply le_trans _ (show K*D*((1+|log p|)/y) ≤ B from
    mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (by positivity))
  rw [← mul_div_assoc,le_div_iff₀ hy,mul_comm _ y,← abs_of_pos hy,← abs_mul]
  have hc : cdfGap a b ((1+a/b)*y/L) = w := by
    rw [← he]
    exact gap_cdf_eq ha0 b hw'
  have heq : y * (endpointScore t r p / W) = (1-y/W) * H t r p - y/W := by
    have hW0 := zero_lt_one.trans_le hW
    unfold endpointScore H
    change y * (((W-y)*FKMLFractionalDensity.score t r p - 1) / W) =
      (1-y/W) * (y*FKMLFractionalDensity.score t r p) - y/W
    field_simp
  change |y * (endpointScore a b (cdfGap a b ((1+a/b)*y/L)) * ((1/t-1)/(L*(1/a-1))) -
    (1/t-1)/y + (1/t-1)/y - endpointScore t r p/W)| ≤ _
  rw [hc,sub_add_cancel,mul_sub,heq,scaled_eq ha hb hL.1 hy he,mul_assoc K]
  exact hx

end Asymptotics.FKMLFractional.Path
