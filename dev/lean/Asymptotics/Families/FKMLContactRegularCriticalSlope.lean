module

public import Asymptotics.Families.FKMLContactRegularLocScaleSlope
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Reciprocal-gap expansion of the critical anchored scale score

Issue #142. Writing z for the square root of the surviving probability,
the right distance is z + z²/2. The remainder after the reciprocal pole
is a smooth rational function on the whole closed z interval.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.CriticalScale

def distance (u : ℝ) := gap (1/2) 1 (1-u)

private def rest (z : ℝ) := -1 - (13+10*z+z^2)/(2*(2+z)*(1+z)^2)

variable {u v : ℝ}

theorem distance_eq (hu : u ∈ Ico (0:ℝ) 1) :
    distance u = √(1-u) + (√(1-u))^2/2 := by
  rw [distance,gap,← sqrt_eq_rpow,sq_sqrt (sub_pos.mpr hu.2).le]
  norm_num [FKMLWindows.opposite]
  ring

theorem distance_range (hu : u ∈ Ico (0:ℝ) 1) : distance u ∈ Ioc (0:ℝ) (3/2) := by
  rw [distance_eq hu]
  have hy := sub_pos.mpr hu.2
  have hz := sqrt_le_one.mpr (sub_le_self 1 hu.1)
  exact ⟨by positivity,by linarith [sq_sqrt hy.le,hu.1]⟩

private theorem pole (hu : u ∈ Ico (0:ℝ) 1) :
    anchoredScore (1/2) u = 3/2 * (distance u)⁻¹ + rest (√(1-u)) := by
  have hy := sub_pos.mpr hu.2
  rw [anchoredScore_eq,distance_eq hu]
  simp only [contribution,sub_self,rpow_zero,tail,ite_eq_right (by norm_num : (1/2:ℝ) ≠ 0)]
  rw [show (1/2:ℝ)-2 = 1/2-1-1 by ring,rpow_sub_one hy.ne' (1/2-1),
    rpow_sub_one hy.ne' (1/2),← sqrt_eq_rpow]
  have hz := sqrt_pos.mpr hy
  have hs := sq_sqrt hy.le
  generalize √(1-u) = z at *
  rw [show u = 1-z^2 by linarith,sub_sub_cancel]
  unfold rest
  field_simp
  ring

theorem remainder_bound :
    ∃ L ≥ (0:ℝ), ∀ u ∈ Ico (0:ℝ) 1, ∀ v ∈ Ico (0:ℝ) 1,
      |anchoredScore (1/2) v - anchoredScore (1/2) u -
        3/2 * ((distance v)⁻¹ - (distance u)⁻¹)| ≤ L * |distance v - distance u| := by
  have h : ContDiffOn ℝ 1 rest (Icc 0 1) := by
    unfold rest
    refine ContDiffOn.sub (by fun_prop) (ContDiffOn.div (by fun_prop) (by fun_prop) ?_)
    intro z hz
    have := hz.1
    positivity
  obtain ⟨K,hK⟩ := h.exists_lipschitzOnWith one_ne_zero (convex_Icc _ _) isCompact_Icc
  refine ⟨K,K.coe_nonneg,?_⟩
  intro u hu v hv
  have hm (x : ℝ) (hx : x ∈ Ico (0:ℝ) 1) : √(1-x) ∈ Icc (0:ℝ) 1 :=
    ⟨sqrt_nonneg _,sqrt_le_one.mpr (sub_le_self _ hx.1)⟩
  have hh := hK.dist_le_mul _ (hm v hv) _ (hm u hu)
  rw [Real.dist_eq,Real.dist_eq] at hh
  rw [pole hv,pole hu,show ∀ a b c d : ℝ, 3/2*a+b-(3/2*c+d)-3/2*(a-c)=b-d by
    intros;ring]
  apply hh.trans
  apply mul_le_mul_of_nonneg_left _ K.coe_nonneg
  rw [distance_eq hv,distance_eq hu,
    show ∀ a b : ℝ, a+a^2/2-(b+b^2/2)=(a-b)*(1+(a+b)/2) by intros;ring,abs_mul]
  exact le_mul_of_one_le_right (abs_nonneg _) (le_trans (le_add_of_nonneg_right
    (by positivity)) (le_abs_self _))

private theorem reciprocal_bound {a t d e b η : ℝ} (ha : 0 < a) (hd : 0 < d)
    (hη : η ∈ Ioc (0:ℝ) (1/2)) (hb : |b| ≤ η*d)
    (hz : |a*b - 3/2*t| ≤ η) (he : e * (1+t/a) = d+b) (hs : 1/2 ≤ 1+t/a) :
    |a * (e⁻¹-d⁻¹) + 3/2*t*(d⁻¹)^2| ≤
      2*|t| *d⁻¹ + (2+3*|t|)*η*(d⁻¹)^2 := by
  have hy : d/2 ≤ d+b := by
    linarith [(abs_le.mp hb).1,mul_le_mul_of_nonneg_right hη.2 hd.le]
  have hy' := (half_pos hd).trans_le hy
  have hk : (d+b)⁻¹ ≤ 2*d⁻¹ := by
    simpa [div_eq_mul_inv,mul_comm] using inv_anti₀ (half_pos hd) hy
  have hw := Edge.Gaussian.shift_error hd hη.1.le hη.2 hb
  have hpos : 0 < 1+t/a := by linarith
  have heq : e⁻¹ = (1+t/a)/(d+b) := by
    have he0 := pos_of_mul_pos_left (he.symm ▸ hy' : 0 < e * (1+t/a)) hpos.le
    rw [eq_div_iff hy'.ne',← he,inv_mul_cancel_left₀ he0.ne']
  rw [heq, show a*((1+t/a)/(d+b)-d⁻¹)+3/2*t*(d⁻¹)^2 =
      t*(d+b)⁻¹ - (a*b - 3/2*t)*(d*(d+b))⁻¹ -
      3/2*t*((d*(d+b))⁻¹-(d⁻¹)^2) by field_simp;ring]
  apply (abs_sub _ _).trans
  apply (add_le_add (abs_sub _ _) le_rfl).trans
  rw [abs_mul,abs_mul,abs_mul,abs_mul,abs_of_pos (by positivity : 0 < (d+b)⁻¹),
    abs_of_pos (by positivity : 0 < (d*(d+b))⁻¹),abs_of_pos (by norm_num : (0:ℝ)<3/2)]
  have hw' : (d*(d+b))⁻¹ ≤ 2*(d⁻¹)^2 := by
    rw [mul_inv]
    linarith only [mul_le_mul_of_nonneg_left hk (inv_nonneg.mpr hd.le)]
  linarith only [mul_le_mul_of_nonneg_left hk (abs_nonneg t),
    mul_le_mul hz hw' (by positivity) hη.1.le, mul_le_mul_of_nonneg_left hw (abs_nonneg t)]

theorem change_bound (t : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∃ η > (0:ℝ), ∃ C ≥ (0:ℝ), ∀ a > (0:ℝ), 1/2 ≤ 1+t/a →
      ∀ u ∈ Ico (0:ℝ) 1, ∀ v ∈ Ico (0:ℝ) 1, ∀ b : ℝ, |b| ≤ η*distance u →
        |a*b - 3/2*t| ≤ η → distance v * (1+t/a) = distance u + b →
        |a * (anchoredScore (1/2) v - anchoredScore (1/2) u)
          + t*(9/4)*((distance u)⁻¹)^2| ≤ ε*((distance u)⁻¹)^2 + C := by
  obtain ⟨L,hL,h⟩ := remainder_bound
  let η := min (1/2:ℝ) (ε/(3*(2+3*|t|)))
  have hη : η ∈ Ioc (0:ℝ) (1/2) := ⟨by unfold η; positivity,min_le_left _ _⟩
  have hk := (le_div_iff₀ (by positivity : 0 < 3*(2+3*|t|))).mp
    (show η ≤ ε/(3*(2+3*|t|)) from min_le_right _ _)
  refine ⟨η,hη.1,L*(2+6*|t|)+9*t^2/(2*ε),by positivity,?_⟩
  intro a ha hs u hu v hv b hb hz he
  have hd := distance_range hu
  have hr := reciprocal_bound ha hd.1 hη hb hz he hs
  have hm : a * |distance v-distance u| ≤ 2+6*|t| := by
    have h₁ := abs_le.mp hz
    have h₂ := abs_le.mp (show |distance v*t| ≤ 3/2*|t| by
      rw [abs_mul,abs_of_pos (distance_range hv).1]
      exact mul_le_mul_of_nonneg_right (distance_range hv).2 (abs_nonneg _))
    have he' : a * (distance v-distance u) = a*b - distance v*t := by
      field_simp at he
      linarith
    rw [← abs_of_pos ha,← abs_mul,he']
    rw [abs_le]
    constructor <;> linarith [hη.2,le_abs_self t,neg_le_abs t]
  let x := (distance u)⁻¹
  have hlin : 3*|t| *x ≤ ε/2*x^2 + 9*t^2/(2*ε) := by
    have h₁ := sq_nonneg (ε*x-3*|t|)
    have h₂ := sq_abs t
    field_simp
    nlinarith only [h₁,h₂]
  have hs₀ := mul_le_mul_of_nonneg_left (h u hu v hv) ha.le
  rw [← abs_of_pos ha,← abs_mul,abs_of_pos ha] at hs₀
  have hs₁ := abs_le.mp hs₀
  rw [abs_le]
  constructor <;> linarith only [hs₁.1,hs₁.2, (abs_le.mp hr).1,(abs_le.mp hr).2,
    mul_le_mul_of_nonneg_right hk (sq_nonneg x),hlin,mul_le_mul_of_nonneg_left hm hL]

end Asymptotics.FKMLContact.CriticalScale
