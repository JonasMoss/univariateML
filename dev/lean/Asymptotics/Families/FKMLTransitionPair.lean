module

public import Asymptotics.Families.FKMLTransitionDrift
import all Asymptotics.Families.FKMLMixedResidual
import all Asymptotics.Families.FKMLFractionalCentered
import Mathlib.Tactic

set_option linter.style.header false

/-! # Linked location and scale score errors for issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed
namespace Asymptotics.FKMLTransition

variable {t r p u h e : ℝ}

def link (loc : Bool) (t r : ℝ) := if loc then -(r/t) else 1
def stretch (loc : Bool) (h : ℝ) := if loc then 1 else 1+h
def load (loc : Bool) (x : ℝ) := if loc then 1 else 1-x
def actual (loc : Bool) (t r p : ℝ) :=
  load loc (gap t r p) * FKMLFractionalDensity.score t r p - (if loc then 0 else 1)
def raw (t r p : ℝ) := (1/t-1) * (gap t r p)⁻¹
def core (t r p : ℝ) := FKMLFractionalDensity.score t r p - raw t r p + r/t * raw r t (1-p)
def bias (loc : Bool) (t r : ℝ) := if loc then 0 else -(1/t-1)-(1/r-1)-1

theorem core_int (ht : t ∈ Range) (hr : r ∈ Range) : Integrable (core t r) unitLaw := by
  have hl : Integrable (FKMLFractionalDensity.score t r) unitLaw := by
    simp_rw [show FKMLFractionalDensity.score t r = fun p ↦ -FKMLRegular.locationScore t r p / t
      from funext (shift_eq _ _)]
    exact (loc_int ht.2 hr.2).neg.div_const _
  have hi := (inv_integrable ⟨pos ht,ht.2⟩ (dom hr)).const_mul (1/t-1)
  have hj := (inv_integrable ⟨pos hr,hr.2⟩ (dom ht)).const_mul (1/r-1)
  exact (hl.sub hi).add (((FKMLRegular.reflection.integrable_comp hj.aestronglyMeasurable).mpr
    hj).const_mul _)

theorem core_meas (t r : ℝ) : Measurable (core t r) := by
  have hg := measurable_gap t r
  have hh := measurable_gap r t
  unfold core raw FKMLFractionalDensity.score
  fun_prop

private theorem split (loc : Bool) (ht : t ∈ Range) (hr : r ∈ Range) (hp : p ∈ Ioo (0:ℝ) 1) :
    actual loc t r p = raw t r p + link loc t r * raw r t (1-p) +
      (load loc (gap t r p) * core t r p + bias loc t r) := by
  have h1 : gap t r p * raw t r p = 1/t-1 := by
    unfold raw
    rw [mul_left_comm,mul_inv_cancel₀ (gap_inside (pos ht) (pos hr) hp).1.ne',mul_one]
  have h2 : gap r t (1-p) * raw r t (1-p) = 1/r-1 := by
    unfold raw
    rw [mul_left_comm,mul_inv_cancel₀ (gap_inside (pos hr) (pos ht) (rev hp)).1.ne',mul_one]
  rw [mirror ht hr] at h2
  cases loc <;> simp only [actual,load,link,bias,core,Bool.false_eq_true,↓reduceIte]
  · linear_combination -h1 - h2
  ring

theorem actual_eq (loc : Bool) (ht : t ∈ Range) (hr : r ∈ Range) (p : ℝ) :
    actual loc t r p = endpointScore t r p / (1+t/r) +
      link loc t r * (endpointScore r t (1-p) / (1+r/t)) := by
  have ht0 := pos ht
  have hr0 := pos hr
  unfold actual endpointScore
  rw [mirror ht hr,mirror_score ht hr]
  cases loc <;> simp only [link,load,Bool.false_eq_true,↓reduceIte] <;> field_simp <;> ring

private theorem diff (ht : t ∈ Range) (hr : r ∈ Range) (loc : Bool)
    (hp : p ∈ Ioo (0:ℝ) 1) (hu : u ∈ Ioo (0:ℝ) 1)
    (hh : 0 < stretch loc h) (hd : gap t r p+h = stretch loc h * gap t r u) :
    basePole t r u - basePole t r p =
      load loc (gap t r p) * (poleTerm t r p h - basePole t r p) := by
  have hg := (gap_inside (pos ht) (pos hr) hp).1
  have hx := (gap_inside (pos ht) (pos hr) hu).1
  have hy : 0 < gap t r p + h := hd.symm ▸ mul_pos hh hx
  unfold basePole poleTerm
  rw [add_zero,add_zero,← mul_sub,sub_sub_sub_cancel_right,← mul_sub,
    sub_sub_sub_cancel_right,mul_left_comm]
  congr 1
  cases loc <;> simp only [stretch,load,Bool.false_eq_true,↓reduceIte] at hd ⊢
  · field_simp
    linear_combination (gap t r p) * hd
  rw [hd,one_mul,one_mul]

theorem load_bound (loc : Bool) (ht : t ∈ Range) (hr : r ∈ Range)
    (hp : p ∈ Ioo (0:ℝ) 1) : |load loc (gap t r p)| ≤ 2 := by
  have h := gap_inside (pos ht) (pos hr) hp
  have hh : t/r ≤ 2 := (div_le_iff₀ (pos hr)).mpr (by linarith [ht.2,hr.1])
  cases loc <;> simp only [load,Bool.false_eq_true,↓reduceIte,abs_le] <;>
    constructor <;> linarith [h.1,h.2]

private theorem raw_fit (hρ : 0 < e) (hd : gap t r p+h = e * gap t r u) :
    raw t r u = e * (raw t r p + (poleTerm t r p h - basePole t r p)) := by
  unfold raw basePole poleTerm
  rw [add_zero,hd,mul_inv]
  field_simp
  ring

theorem link_bounds (loc : Bool) (ht : t ∈ Range) (hr : r ∈ Range) :
    1/2 ≤ |link loc t r| ∧ |link loc t r| ≤ 2 := by
  have h := div_pos (pos hr) (pos ht)
  cases loc
  · norm_num [link]
  simp only [link,↓reduceIte,abs_neg,abs_of_pos h,le_div_iff₀ (pos ht),div_le_iff₀ (pos ht)]
  constructor <;> linarith [ht.1,hr.1,ht.2,hr.2]

theorem shift_other (loc : Bool) (ht : t ∈ Range) (hr : r ∈ Range)
    (hd : gap t r p+h = stretch loc h * gap t r u) :
    gap r t (1-p)+link loc t r*h = stretch loc h * gap r t (1-u) := by
  rw [mirror ht hr,mirror ht hr]
  cases loc <;> simp only [link,stretch,Bool.false_eq_true,↓reduceIte] at hd ⊢ <;>
    linear_combination -(r/t)*hd

def change (t r p h : ℝ) := poleTerm t r p h - basePole t r p

theorem comparison (loc : Bool) (ht : t ∈ Range) (hr : r ∈ Range) (he : 0 < e) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
    ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1, ∀ h : ℝ, |h| ≤ 1/2 →
    gap t r p+h = stretch loc h * gap t r u →
    |actual loc t r u / stretch loc h - (actual loc t r p +
      (change t r p h + link loc t r * change r t (1-p) (link loc t r*h)))| ≤
      W p * |h| + e * (|change t r p h| + |change r t (1-p) (link loc t r*h)|) := by
  obtain ⟨C,hC,hc⟩ := increment ht hr (show 0 < e/16 by positivity)
  refine ⟨fun p ↦ (8*C+2*|bias loc t r|)+8*|core t r p|, ?_,
    (integrable_const _).add ((core_int ht hr).abs.const_mul 8), ?_⟩
  · have := core_meas t r
    fun_prop
  intro p hp u hu h hh hd
  let ρ := stretch loc h
  let c := link loc t r
  let X := change t r p h
  let Y := change r t (1-p) (c*h)
  have hρ : 1/2 ≤ ρ := by
    cases loc <;> simp only [ρ,stretch,Bool.false_eq_true,↓reduceIte] <;> linarith [(abs_le.mp hh).1]
  have hρ0 : 0 < ρ := by linarith
  have hρ' : |1-ρ| ≤ |h| := by cases loc <;> simp [ρ,stretch]
  have hd' := shift_other loc ht hr hd
  have hw := load_bound loc ht hr hu
  have hw' := load_bound loc ht hr hp
  have hg : |gap t r u-gap t r p| ≤ 2*|h| := by
    rw [show gap t r u-gap t r p = h*load loc (gap t r u) by
      cases loc <;> simp only [load,stretch,Bool.false_eq_true,↓reduceIte] at hd ⊢ <;> linarith,
      abs_mul,mul_comm]
    exact mul_le_mul_of_nonneg_right hw (abs_nonneg _)
  have hl : |load loc (gap t r u)-ρ*load loc (gap t r p)| ≤ 4*|h| := by
    rw [show ∀ x y : ℝ, x-ρ*y = (x-y)+(1-ρ)*y by intros;ring]
    apply (abs_add_le _ _).trans
    rw [abs_mul]
    have h1 := mul_le_mul hρ' hw' (abs_nonneg _) (abs_nonneg _)
    cases loc <;> simp only [load,Bool.false_eq_true,↓reduceIte,sub_self,abs_zero,
      sub_sub_sub_cancel_left,abs_sub_comm (gap t r p)] at h1 ⊢ <;> linarith [abs_nonneg h]
  have hcore : |core t r u-core t r p| ≤ 2*C*|h|+e/4*(|X|+|Y|) := by
    rw [show core t r u-core t r p = rest t r u-rest t r p by
      simp only [core,raw,rest,basePole,poleTerm,add_zero]; ring]
    apply (hc _ hp _ hu).trans
    rw [diff ht hr loc hp hu hρ0 hd, diff hr ht loc (rev hp) (rev hu)
      (h := c*h) (by change 0 < stretch loc (link loc t r*h); cases loc <;> simp [link,stretch]; linarith [(abs_le.mp hh).1])
      (by cases loc <;> simpa [c,link,stretch] using hd'),abs_mul,abs_mul]
    have hrt : r/t ≤ 2 := (div_le_iff₀ (pos ht)).mpr (by linarith [hr.2,ht.1])
    have hx := mul_le_mul_of_nonneg_right hw' (abs_nonneg X)
    have hy := mul_le_mul hrt
      (mul_le_mul_of_nonneg_right (load_bound loc hr ht (rev hp)) (abs_nonneg Y))
      (by positivity) (by norm_num)
    change C * |gap t r u-gap t r p| + e/16*(|load loc (gap t r p)|  * |X| + r/t*(|load loc (gap r t (1-p))|  * |Y|)) ≤ _
    linarith only [mul_le_mul_of_nonneg_left hg hC.le,
      mul_le_mul_of_nonneg_left hx he.le, mul_le_mul_of_nonneg_left hy he.le,
      mul_nonneg he.le (abs_nonneg X)]
  have eq : actual loc t r u / ρ - (actual loc t r p + (X+c*Y)) =
      (load loc (gap t r u)*(core t r u-core t r p) +
        (load loc (gap t r u)-ρ*load loc (gap t r p))*core t r p + (1-ρ)*bias loc t r)/ρ := by
    rw [split loc ht hr hu,split loc ht hr hp,raw_fit hρ0 hd,raw_fit hρ0 hd']
    unfold X Y c change
    field_simp
    ring
  rw [eq, abs_div, abs_of_pos hρ0, div_le_iff₀ hρ0]
  apply (abs_add_le _ _).trans
  apply (add_le_add_left (abs_add_le _ _) _).trans
  rw [abs_mul,abs_mul,abs_mul]
  apply le_trans _ (mul_le_mul_of_nonneg_left hρ (by positivity))
  linarith only [mul_le_mul hw hcore (abs_nonneg _) (by norm_num),
    mul_le_mul_of_nonneg_right hl (abs_nonneg (core t r p)),
    mul_le_mul_of_nonneg_right hρ' (abs_nonneg (bias loc t r))]

end Asymptotics.FKMLTransition
