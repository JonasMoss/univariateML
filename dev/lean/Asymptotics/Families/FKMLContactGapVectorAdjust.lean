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

theorem adjust_fit {B : ℝ} (hr : 0 < r) (hm : 0 ≤ m) (hx : admissible t m f x)
    (hf : active f = false → m = 0) (hB : 0 ≤ B) (hb : f.fast = false → |x 1| ≤ B) :
    ∃ y ∈ cone t f, ‖r • x-y‖ ≤ 2*(r*(m+B)) := by
  obtain ⟨_,ha,ho,hs,hl,hu⟩ := hx
  let a := if f.fast then x 1 else 0
  let c := if f.loc then x 0 else a
  let y : V := !₂[c,a,x 2]
  have ha' : a ≤ 0 := by unfold a; split <;> linarith [ha.2]
  have hd : |x 1-a| ≤ B := by
    cases h : f.fast
    · simpa [a,h] using hb h
    simp [a,h,hB]
  have hloc (h : f.loc = false) : |x 0-x 1| ≤ m := by
    have he := (div_eq_iff ha.1.ne').mp
      (show (1+x 0)/(1+x 1) = 1-m by linarith [hl h])
    rw [show x 0-x 1 = -(m*(1+x 1)) by linarith,abs_neg,
      abs_of_nonneg (mul_nonneg hm ha.1.le)]
    exact mul_le_of_le_one_right hm ha.2
  have hscale (h : f.scale = false) : c = 0 := by
    cases h' : f.loc
    · have he := hf (by simp [active,h,h'])
      have hz := hloc h'
      rw [he,hs h] at hz
      have hz' : x 1 = 0 := by simpa using hz
      simp [c,h',a,hz']
    simp [c,h',hs h]
  refine ⟨r • y,?_,?_⟩
  · simp only [cone,mem_ofPred_eq,PiLp.smul_apply,smul_eq_mul]
    refine ⟨mul_nonpos_of_nonneg_of_nonpos hr.le ha',?_,?_,?_,?_,?_⟩
    · intro h; simp [y,hscale h]
    · intro h; simp [y,c,h]
    · intro h; simp [y,hu h]
    · intro h
      change 0 ≤ r*x 2
      exact mul_nonneg hr.le (by linarith [ho.1])
    · intro h; simp [y,a,h]
  have hc : |x 0-c| ≤ m+B := by
    cases h : f.loc
    · simpa [c,h] using (abs_sub_le (x 0) (x 1) a).trans (add_le_add (hloc h) hd)
    simp [c,h,add_nonneg hm hB]
  rw [← smul_sub,norm_smul,Real.norm_eq_abs,abs_of_pos hr,mul_left_comm]
  apply mul_le_mul_of_nonneg_left _ hr.le
  rw [EuclideanSpace.norm_eq,Fin.sum_univ_three]
  apply sqrt_le_iff.mpr ⟨by positivity,?_⟩
  simp [y]
  nlinarith [sq_abs (x 0-c),sq_abs (x 1-a),pow_le_pow_left₀ (abs_nonneg _) hc 2,
    pow_le_pow_left₀ (abs_nonneg _) hd 2]

theorem adjust_trial (ht : t ∈ Ico (-1:ℝ) (1/2))
    (hR : 0 < R) : ∀ᶠ r : ℝ in atTop, ∀ m ∈ Ico (0:ℝ) (1/2),
      (active f = false → m = 0) → ∀ v ∈ cone t f,
      ‖v‖ ≤ R → ∃ z : V, admissible t m f z ∧ (f.fast = false → z 1 = 0) ∧ ‖r • z-v‖ ≤ r*m := by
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
  intro m hm hf v hv hv'
  have hu (j) : |v j/r| < d := by
    rw [abs_div,abs_of_pos hr,div_lt_iff₀ hr]
    exact ((PiLp.norm_apply_le v j).trans hv').trans_lt ((div_lt_iff₀' hd).mp hr')
  obtain ⟨ha,hs,hl,ho,hb,hfast⟩ := hv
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
  refine ⟨z,⟨?_,ha',hb',?_,?_,?_⟩,?_,?_⟩
  · change 0 < 1+c
    unfold c
    split
    · linarith [(abs_lt.mp (hu 0)).1]
    rw [add_sub_cancel]
    exact mul_pos (by linarith [hm.2]) ha'.1
  · intro h
    cases hloc : f.loc
    · have he := hf (by simp [active,h,hloc])
      simp [z,c,hloc,he,← hl hloc,hs h]
    simp [z,c,hloc,hs h]
  · intro h
    change m+(1+c)/(1+v 1/r) = 1
    simp [c,h,ha'.1.ne']
  · intro h; simp [z,ho h]
  · intro h; simp [z,hfast h]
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
