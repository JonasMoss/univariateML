module

public import Asymptotics.Families.FKMLContactGapVectorMax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Adjusting between the FKML regular cone and the finite contact slice, issue #142 -/

public section
noncomputable section
open Set Filter Real
namespace Asymptotics.FKMLContact.Vector

variable {t r m R : ℝ} {x : V} {f : Free}

private theorem norm_first {x y : V} (h₁ : x 1 = y 1) (h₂ : x 2 = y 2) :
    ‖x-y‖ = |x 0-y 0| := by
  simp [EuclideanSpace.norm_eq,Fin.sum_univ_three,h₁,h₂,sqrt_sq_eq_abs]

theorem adjust_fit (hr : 0 < r) (hm : 0 ≤ m) (hx : admissible t m f x)
    (hf : f.loc = true ∨ f.scale = true) : ∃ y ∈ cone t f, ‖r • x-y‖ ≤ r*m := by
  let y : V := r • !₂[if f.loc then x 0 else x 1,x 1,x 2]
  obtain ⟨_,ha,hb,hs,hl,ho⟩ := hx
  refine ⟨y,?_,?_⟩
  · simp only [cone,mem_ofPred_eq,y,PiLp.smul_apply,smul_eq_mul]
    simp
    refine ⟨mul_nonpos_of_nonneg_of_nonpos hr.le (by linarith [ha.2]),?_,?_,?_,?_⟩
    · intro h
      have hloc := hf.resolve_right (by simp [h])
      simp [hloc,hs h]
    · intro h; simp [h]
    · intro h; simp [ho h]
    intro h
    exact mul_nonneg hr.le (by linarith [hb.1])
  rw [norm_first (by simp [y]) (by simp [y])]
  change |r*x 0-r*(if f.loc then x 0 else x 1)| ≤ _
  cases h : f.loc
  · have he := (div_eq_iff ha.1.ne').mp
      (show (1+x 0)/(1+x 1) = 1-m by linarith [hl h])
    rw [ite_eq_right (by decide),show r*x 0-r*x 1 = -(r*m*(1+x 1)) by
      linear_combination r*he,abs_neg,abs_of_nonneg (mul_nonneg (mul_nonneg hr.le hm) ha.1.le)]
    exact mul_le_of_le_one_right (mul_nonneg hr.le hm) ha.2
  simp [mul_nonneg hr.le hm]

theorem adjust_trial (ht : t ∈ Ico (-1:ℝ) (1/2)) (hf : f.loc = true ∨ f.scale = true)
    (hR : 0 < R) : ∀ᶠ r : ℝ in atTop, ∀ m ∈ Ico (0:ℝ) (1/2), ∀ v ∈ cone t f,
      ‖v‖ ≤ R → ∃ z : V, admissible t m f z ∧ ‖r • z-v‖ ≤ r*m := by
  let d := if t = -1 then (1/2:ℝ) else min (1/2) (t+1)
  have hd : 0 < d := by
    unfold d
    split
    · norm_num
    · rename_i hne
      exact lt_min (by norm_num) (by linarith [lt_of_le_of_ne ht.1 (Ne.symm hne)])
  have hd' : d ≤ 1/2 := by unfold d; split; exact le_rfl; exact min_le_left _ _
  filter_upwards [eventually_gt_atTop (R/d)] with r hr'
  have hr := (div_pos hR hd).trans hr'
  intro m hm v hv hv'
  have hu (j) : |v j/r| < d := by
    rw [abs_div,abs_of_pos hr,div_lt_iff₀ hr]
    exact ((PiLp.norm_apply_le v j).trans hv').trans_lt ((div_lt_iff₀' hd).mp hr')
  obtain ⟨ha,hs,hl,ho,hb⟩ := hv
  have ha' : 1+v 1/r ∈ Ioc (0:ℝ) 1 :=
    ⟨by linarith [(abs_lt.mp (hu 1)).1],by linarith [div_nonpos_of_nonpos_of_nonneg ha hr.le]⟩
  have hb' : t+v 2/r ∈ Ico (-1:ℝ) 1 := by
    refine ⟨?_,by linarith [(abs_lt.mp (hu 2)).2,ht.2]⟩
    by_cases ht' : t = -1
    · exact ht' ▸ (le_add_of_nonneg_right (div_nonneg (hb ht') hr.le))
    have hd'' : d ≤ t+1 := by rw [show d = min (1/2) (t+1) by simp [d,ht']]; exact min_le_right _ _
    linarith [(abs_lt.mp (hu 2)).1]
  let c := if f.loc then v 0/r else (1-m)*(1+v 1/r)-1
  let z : V := !₂[c,v 1/r,v 2/r]
  refine ⟨z,⟨?_,ha',hb',?_,?_,?_⟩,?_⟩
  · change 0 < 1+c
    unfold c
    split
    · linarith [(abs_lt.mp (hu 0)).1]
    rw [add_sub_cancel]
    exact mul_pos (by linarith [hm.2]) ha'.1
  · intro h
    have hloc := hf.resolve_right (by simp [h])
    simp [z,c,hloc,hs h]
  · intro h
    change m+(1+c)/(1+v 1/r) = 1
    simp [c,h,ha'.1.ne']
  · intro h; simp [z,ho h]
  rw [norm_first (by simp [z,mul_div_cancel₀ _ hr.ne']) (by simp [z,mul_div_cancel₀ _ hr.ne'])]
  change |r*c-v 0| ≤ _
  unfold c
  split
  · simp [mul_div_cancel₀ _ hr.ne',mul_nonneg hr.le hm.1]
  · rename_i h
    have he := hl (Bool.eq_false_of_not_eq_true h)
    rw [he,show r*((1-m)*(1+v 1/r)-1)-v 1 = -(r*m*(1+v 1/r)) by field_simp; ring,
      abs_neg,abs_of_nonneg (mul_nonneg (mul_nonneg hr.le hm.1) ha'.1.le)]
    exact mul_le_of_le_one_right (mul_nonneg hr.le hm.1) ha'.2

end Asymptotics.FKMLContact.Vector
