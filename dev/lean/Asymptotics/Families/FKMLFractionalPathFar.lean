module

public import Asymptotics.Families.FKMLFractionalMLE
public import Asymptotics.Families.FKMLFractionalPathShape
import all Asymptotics.Families.FKMLFractionalIntegrable
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML score comparison away from the active endpoint

Reflect the chart to control a possible approach to the opposite endpoint.
A relative gap estimate allows displacements larger than that gap.

## Deviations

The estimate is local in the endpoint displacements and the two shapes.
-/

public section
noncomputable section

open Set Real

namespace Asymptotics.FKMLFractional.Path

variable {a b t r p u η L N D : ℝ}

private theorem clip (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (h : 1 / 128 ≤ gap t r p) :
    1 - p ∈ Ioc (0 : ℝ) (1 - 1/200000) := by
  have hr0 : 0 < r := by linarith [hr.1]
  have h₁ := self_le_rpow_of_le_one (sub_nonneg.mpr hp.2.le)
    (sub_le_self 1 hp.1.le) hr.2.le
  have h₂ := self_le_rpow_of_le_one hp.1.le hp.2.le ht.2.le
  have hhi : gap t r p ≤ 3 * p ^ t := by
    rw [gap,FKMLWindows.opposite,ite_eq_right hr0.ne',← mul_div_assoc,
      ← le_sub_iff_add_le',div_le_iff₀ hr0]
    nlinarith [ht.2,hr.1,ht.1,hp.1]
  have h₃ := rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ht.1.le
  rw [← Real.sqrt_eq_rpow] at h₃
  refine ⟨sub_pos.mpr hp.2, ?_⟩
  nlinarith [Real.sq_sqrt hp.1.le]

private theorem delta_span {q : Chart}
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hx : |q.1.1| ≤ D) (hy : |q.1.2| ≤ D) :
    |spanUnits t r q - (1+t/r)| ≤ 3*D := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have h : |t/r| ≤ 2 := by
    rw [abs_of_pos (div_pos ht0 hr0), div_le_iff₀ hr0]
    linarith [ht.2,hr.1]
  unfold spanUnits
  rw [show 1 + t/r + q.1.1 + t/r*q.1.2 - (1+t/r) = q.1.1 + t/r*q.1.2 by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul]
  linarith only [hx,mul_le_mul h hy (abs_nonneg _) (by norm_num)]

private theorem beta_delta (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (ha : a ∈ Ioo (1 / 2 : ℝ) 1)
    (h : |a - t| ≤ D) : |(1/t-1)-(1/a-1)| ≤ 4*D := by
  have ht0 : 0 < t := by linarith [ht.1]
  have ha0 : 0 < a := by linarith [ha.1]
  have hlo : 1/4 ≤ t*a := by nlinarith [ht.1,ha.1]
  rw [show 1/t-1-(1/a-1) = (a-t)/(t*a) by field_simp;ring,abs_div,abs_of_pos (mul_pos ht0 ha0)]
  refine (div_le_div₀ ((abs_nonneg _).trans h) h (by norm_num : (0:ℝ)<1/4) hlo).trans ?_
  linarith

private theorem multiplier (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (ha : a ∈ Ioo (1 / 2 : ℝ) 1)
    (h : |a - t| ≤ D) (hL : 1 ≤ L) (hN : 1 ≤ N) (hh : |L - N| ≤ 3 * D)
    (hη : 0 < η) (hb : η ≤ 1 / a - 1) :
    |(1/t-1)/(L*(1/a-1))| ≤ 1/η ∧
    |(1/t-1)/(L*(1/a-1)) - 1/N| ≤ (4/η + 3)*D := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hL0 := zero_lt_one.trans_le hL
  have hN0 := zero_lt_one.trans_le hN
  have hb0 := hη.trans_le hb
  have hd := hb.trans (le_mul_of_one_le_left hb0.le hL)
  have ht1 : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  constructor
  · rw [abs_of_pos (by positivity)]
    exact div_le_div₀ zero_le_one (by
      linarith [(div_lt_iff₀ ht0).mpr (show 1 < 2*t by linarith [ht.1])])
      hη hd
  refine (abs_sub_le _ (1/L) _).trans ?_
  rw [show (1/t-1)/(L*(1/a-1))-1/L = ((1/t-1)-(1/a-1))/(L*(1/a-1)) by field_simp,
      show 1/L-1/N = (N-L)/(L*N) by field_simp,abs_div,abs_div,abs_of_pos (mul_pos hL0 hb0),
      abs_of_pos (mul_pos hL0 hN0),abs_sub_comm N]
  have hD := (abs_nonneg _).trans h
  rw [add_mul,div_mul_eq_mul_div]
  exact add_le_add (div_le_div₀ (by positivity) (beta_delta ht ha h) hη hd)
    ((div_le_self (abs_nonneg _) (one_le_mul_of_one_le_of_one_le hL hN)).trans hh)

private theorem ratio_delta (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (h₁ : |a - t| ≤ D) (h₂ : |b - r| ≤ D) :
    |b/a-r/t| ≤ 6*D := by
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < a := by linarith [ha.1]
  have hD := (abs_nonneg _).trans h₁
  have he := beta_delta ht ha h₁
  rw [sub_sub_sub_cancel_right,abs_sub_comm] at he
  rw [show b/a-r/t = (b-r)/a + r*(1/a-1/t) by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_div,abs_of_pos ha0,abs_mul,abs_of_pos hr0]
  have hh := div_le_div₀ hD h₂ (by norm_num : (0:ℝ)<1/2) ha.1.le
  linarith only [hh,(mul_le_of_le_one_left (abs_nonneg _) hr.2.le).trans he]

private theorem opposite_delta {q : Chart}
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (ha : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hb : q.2.2 ∈ Ioo (1 / 2 : ℝ) 1)
    (hL : 1 ≤ spanUnits t r q)
    (h₁ : |q.2.1 - t| ≤ D) (h₂ : |q.2.2 - r| ≤ D) (hy : |q.1.2| ≤ D)
    (hh : |spanUnits t r q - (1 + t / r)| ≤ 3 * D)
    (hp : p ∈ Ioo (0 : ℝ) 1)
    (he : gap q.2.1 q.2.2 u =
      (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q) :
    |gap q.2.2 q.2.1 (1-u) - gap r t (1-p)| ≤ 51*D := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < q.2.1 := by linarith [ha.1]
  have hb0 : 0 < q.2.2 := by linarith [hb.1]
  have hL0 := zero_lt_one.trans_le hL
  have hD := (abs_nonneg _).trans hy
  have htr : t/r ≤ 2 := (div_le_iff₀ hr0).mpr (by linarith [ht.2,hr.1])
  have hx := gap_inside hr0 ht0 (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩)
  have hx' : |gap r t (1-p)| ≤ 3 := by
    rw [abs_of_pos hx.1]
    have hrt : r/t ≤ 2 := (div_le_iff₀ ht0).mpr (by linarith [hr.2,ht.1])
    linarith [hx.2]
  let k := (1 + q.2.2/q.2.1) * (t/r) / spanUnits t r q
  have hk : |k| ≤ 6 := by
    unfold k
    rw [abs_of_pos (by positivity)]
    refine (div_le_self (by positivity) hL).trans ?_
    have hba : q.2.2/q.2.1 ≤ 2 := (div_le_iff₀ ha0).mpr (by linarith [ha.1,hb.2])
    nlinarith [div_pos ht0 hr0]
  have hk' : |k-1| ≤ 15*D := by
    have heq : k-1 = ((q.2.2/q.2.1-r/t)*(t/r) - (spanUnits t r q - (1+t/r))) /
        spanUnits t r q := by unfold k; field_simp; ring
    rw [heq,abs_div,abs_of_pos hL0]
    refine (div_le_self (abs_nonneg _) hL).trans ((abs_sub _ _).trans ?_)
    rw [abs_mul,abs_of_pos (div_pos ht0 hr0)]
    linarith only [hh,mul_le_mul (ratio_delta ht hr ha h₁ h₂) htr
      (div_pos ht0 hr0).le (by positivity)]
  have hx0 := gap_reflect ht0 hr0 (by positivity : 0 < 1+t/r)
    (show gap t r p = (1+t/r)*gap t r p/(1+t/r) by field_simp)
  have hnew : gap q.2.2 q.2.1 (1-u) = k * (gap r t (1-p) + q.1.2) := by
    rw [gap_reflect ha0 hb0 hL0 he,hx0]
    unfold k spanUnits
    field_simp
    ring
  rw [hnew,show k * (gap r t (1-p) + q.1.2) - gap r t (1-p) =
    (k-1) * gap r t (1-p) + k * q.1.2 by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul,abs_mul]
  linarith only [mul_le_mul hk' hx' (abs_nonneg _) (by positivity),
    mul_le_mul hk hy (abs_nonneg _) (by norm_num)]

private theorem err_bound {x y l : ℝ} (hx : 0 < x) (hx3 : x ≤ 3)
    (hD : 0 ≤ D) (hl : 0 ≤ l) (h : |y - x| ≤ 51 * D) :
    D * (1 + l) + rel y x ≤ 54*D*((1+l)/x) ∧ D ≤ 3*D*((1+l)/x) := by
  have he : rel y x ≤ (51*D)/x :=
    div_le_div₀ (by positivity) h hx (le_max_right _ _)
  have hm := mul_le_mul_of_nonneg_left hx3 (show 0 ≤ D*(1+l) by positivity)
  constructor
  · refine (add_le_add le_rfl he).trans ?_
    rw [← mul_div_assoc, add_div' _ _ _ hx.ne',div_le_div_iff_of_pos_right hx]
    nlinarith [mul_nonneg hD hl]
  rw [← mul_div_assoc, le_div_iff₀ hx]
  nlinarith

theorem path_compare_far (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hη : η ∈ Ioo (0 : ℝ) 1) :
    ∃ K : ℝ, 0 < K ∧ ∀ {q : Chart} {p u : ℝ},
      q.2.1 ∈ Ioo (1/2:ℝ) 1 → q.2.2 ∈ Ioo (1/2:ℝ) 1 →
      η ≤ 1/q.2.1-1 → spanUnits t r q ∈ Icc (1:ℝ) 4 →
      ‖q - truth t r‖ ≤ 1/64 → p ∈ Ioo (0:ℝ) 1 → u ∈ Ioo (0:ℝ) 1 →
      gap q.2.1 q.2.2 u = (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q →
      let β := 1/t-1
      let y := gap t r p
      let L := spanUnits t r q
      let a := β / (L * (1/q.2.1 - 1))
      let B := K * ‖q-truth t r‖ * ((1+|log p|)/y + (1+|log (1-p)|)/gap r t (1-p))
      1/16 < y → |endpointScore q.2.1 q.2.2 u * a - endpointScore t r p/(1+t/r)| ≤ B := by
  obtain ⟨C,hC,h⟩ := H_comparison (show (1-1/200000:ℝ) < 1 by norm_num)
  let F := C + |H r t (1/2)| + 1
  let K := C * 54 * (1/η) + F * (4/η + 3) * 3
  have hη0 := hη.1
  have hF : 0 < F := by unfold F; positivity
  have hK : 0 < K := by unfold K; positivity
  refine ⟨K,hK,?_⟩
  intro q p u ha hb hβ hL hd hp hu he β y L a B hy
  let d := ‖q-truth t r‖
  have hd0 : 0 ≤ d := norm_nonneg _
  have hx : |q.1.1| ≤ d ∧ |q.1.2| ≤ d ∧ |q.2.1-t| ≤ d ∧ |q.2.2-r| ≤ d := by
    simp [d,truth,Prod.norm_def,Real.norm_eq_abs]
  obtain ⟨hx,hw,h₁,h₂⟩ := hx
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < q.2.1 := by linarith [ha.1]
  have hb0 : 0 < q.2.2 := by linarith [hb.1]
  have hL0 := zero_lt_one.trans_le hL.1
  change 1/16 < gap t r p at hy
  have hp' := clip ht hr hp (by linarith)
  have hu' := clip ha hb hu (by
    rw [he, le_div_iff₀ hL0]
    have hsmall := (abs_le.mp (hx.trans hd)).1
    have hj : 0 < gap t r p + q.1.1 := by linarith
    nlinarith [hL.2,div_pos ha0 hb0])
  have hspan := delta_span ht hr hx hw
  have hgap := opposite_delta ht hr ha hb hL.1 h₁ h₂ hw hspan hp he
  have hi := gap_inside hr0 ht0 (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩)
  have h3 : gap r t (1-p) ≤ 3 := by
    have hrt : r/t ≤ 2 := (div_le_iff₀ ht0).mpr (by linarith [hr.2,ht.1])
    linarith [hi.2]
  have hbound := err_bound hi.1 h3 hd0 (abs_nonneg (log (1-p))) hgap
  have hscore := (h hb ha hr ht hp' hu' h₂ h₁).trans
    (mul_le_mul_of_nonneg_left hbound.1 hC.le)
  have hscore' : |endpointScore q.2.1 q.2.2 u - endpointScore t r p| ≤
      C * (54*d*((1+|log (1-p)|)/gap r t (1-p))) := by
    rw [reflected_score ha0 hb0 hu,reflected_score ht0 hr0 hp,
      neg_sub_neg,add_sub_add_right_eq_sub,abs_sub_comm]
    exact hscore
  have hfix : |endpointScore t r p| ≤ F := by
    have h₀ := h hr ht hr ht (show (1/2:ℝ) ∈ Ioc 0 (1-1/200000) by
        constructor <;> norm_num) hp' (by simp : |r-r| ≤ 0) (by simp)
    have hmid := gap_inside hr0 ht0 (show (1/2:ℝ) ∈ Ioo 0 1 by constructor <;> norm_num)
    have hrel : rel (gap r t (1-p)) (gap r t (1/2)) ≤ 1 := by
      rw [rel,div_le_one (by positivity [hi.1]),abs_le]
      constructor <;> linarith [hi.1,hmid.1,le_max_left (gap r t (1-p)) (gap r t (1/2)),
        le_max_right (gap r t (1-p)) (gap r t (1/2))]
    rw [zero_mul,zero_add] at h₀
    rw [reflected_score ht0 hr0 hp,abs_neg]
    change |H r t (1-p) + 1| ≤ _
    unfold F
    have he₀ := h₀.trans (mul_le_of_le_one_right hC.le hrel)
    rw [abs_le] at he₀ ⊢
    constructor <;> linarith [le_abs_self (H r t (1/2)),neg_le_abs (H r t (1/2))]
  obtain ⟨hm,hm'⟩ := multiplier ht ha h₁ hL.1
    (le_add_of_nonneg_right (by positivity) : 1 ≤ 1+t/r) hspan hη0 hβ
  let E := (1+|log (1-p)|)/gap r t (1-p)
  have hE : 0 < E := by unfold E; positivity [hi.1]
  have hside : K*d*E ≤ B := by
    have hg : 0 < y := by unfold y; linarith
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (by positivity)) (by positivity)
  refine le_trans ?_ hside
  rw [show endpointScore q.2.1 q.2.2 u * a - endpointScore t r p/(1+t/r) =
    (endpointScore q.2.1 q.2.2 u - endpointScore t r p)*a +
    endpointScore t r p * (a - 1/(1+t/r)) by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul,abs_mul]
  refine (add_le_add (mul_le_mul hscore' hm (abs_nonneg _) (by positivity [hi.1]))
    (mul_le_mul hfix hm' (abs_nonneg _) hF.le)).trans ?_
  have hlast := mul_le_mul_of_nonneg_left hbound.2 (show 0 ≤ F*(4/η + 3) by positivity)
  unfold K E
  linarith only [hlast]

end Asymptotics.FKMLFractional.Path
