module

public import Asymptotics.Families.FKMLContactLeftBothProjection
import Mathlib.Tactic

set_option linter.style.header false

/-! # Approximate maximization of the two FKML shapes at fixed endpoints, issue #142

Compare the fit to the midpoint of the segment toward the constrained
quadratic optimizer. The derivative on that half segment controls the
distance to the optimizer even if the fit is outside every fixed ball.
-/

public section
noncomputable section
open Real Set Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact.Both

variable {t R ε c η : ℝ}

theorem project_bound (v w : Pair) : |project v w| ≤ 2*‖v‖*‖w‖ := by
  rw [project,Prod.norm_def,Prod.norm_def]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul,two_mul,add_mul]
  simp only [Real.norm_eq_abs]
  exact add_le_add (mul_le_mul (le_max_left _ _) (le_max_left _ _) (abs_nonneg _)
    (le_trans (abs_nonneg _) (le_max_left _ _)))
    (mul_le_mul (le_max_right _ _) (le_max_right _ _) (abs_nonneg _)
      (le_trans (abs_nonneg _) (le_max_left _ _)))

private theorem scalar_close (hc : 0 < c) (hε : 0 < ε)
    (h₁ : η ≤ c/16) (h₂ : η*(1+R) ≤ c*ε/16) (h₃ : η ≤ c*ε^2/16)
    {r : ℝ} (h : c*r^2/2 ≤ 2*η + 2*r*(η*(1+R+r))) : r < ε := by
  by_contra! hfar
  have hr := hε.trans_le hfar
  have hsq := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hε.le hfar 2) hc.le
  have hmul := mul_le_mul_of_nonneg_left hfar (mul_pos hc hr).le
  linarith only [h,h₃,hsq,hmul,mul_le_mul_of_nonneg_right h₁ (sq_nonneg r),
    mul_le_mul_of_nonneg_right h₂ hr.le,mul_pos hc (sq_pos_of_pos hr)]

private theorem segment_lower (ht : t ∈ Ico (1/2:ℝ) 1) (hc : 0 < c)
    (hl : ∀ v : Pair, c*‖v‖^2 ≤ project v (fisher t v))
    {x Z : Pair} (hx : x.1 ≤ 0) {a : ℝ} (ha : a ≤ 1/2) :
    let u := projectShape t Z
    let v := u-x
    c*‖v‖^2/2 ≤ project v (Z-fisher t (x+a • v)) := by
  intro u v
  have hn : 0 ≤ project v (Z-fisher t u) := projectShape_normal ht Z hx
  have he : project v (Z-fisher t (x+a • v)) =
      project v (Z-fisher t u) + (1-a)*project v (fisher t v) := by
    simp only [v,project,fisher,Prod.fst_sub,Prod.snd_sub,Prod.fst_add,Prod.snd_add,
      Prod.smul_fst,Prod.smul_snd,smul_eq_mul]
    ring
  rw [he]
  have hp := (mul_nonneg hc.le (sq_nonneg ‖v‖)).trans (hl v)
  linarith only [hn,hl v,mul_le_mul_of_nonneg_right ha hp]

theorem shape_argmax (ht : t ∈ Ico (1/2:ℝ) 1) (hR : 0 < R) (hε : 0 < ε) :
    ∃ η > (0:ℝ), ∀ {F : Pair → ℝ} {G : Pair → Pair} {x Z : Pair} {cost : ℝ},
      ‖projectShape t Z‖ ≤ R → cost ≤ η → x.1 ≤ 0 →
      let u := projectShape t Z
      let v := u-x
      let y := fun a : ℝ ↦ x+a • v
      F (y (1/2)) ≤ F x+cost →
      (∀ a ∈ Icc (0:ℝ) (1/2), HasDerivAt (F ∘ y) (project v (G (y a))) a) →
      (∀ a ∈ Icc (0:ℝ) (1/2), ‖G (y a) - (Z - fisher t (y a))‖ ≤ η*(1+‖y a‖)) →
      ‖x-u‖ < ε := by
  obtain ⟨c,hc,hl⟩ := fisher_lower ht
  let η := min (c/16) (min (c*ε/16/(1+R)) (c*ε^2/16))
  have hη : 0 < η := by unfold η; positivity
  refine ⟨η,hη,?_⟩
  intro F G x Z cost hu hcost hx u v y hmax hF hG
  obtain ⟨a,ha,he⟩ := exists_hasDerivAt_eq_slope (F ∘ y) (fun b ↦ project v (G (y b)))
    (by norm_num : (0:ℝ) < 1/2) (fun b hb ↦ (hF b hb).continuousAt.continuousWithinAt)
    (fun b hb ↦ hF b (Ioo_subset_Icc_self hb))
  have h₀ : y 0 = x := by simp [y]
  rw [Function.comp_apply,Function.comp_apply,h₀,sub_zero,div_div_eq_mul_div,div_one] at he
  have hupper : project v (G (y a)) ≤ 2*η := by linarith only [he,hmax,hcost]
  have hy : ‖y a‖ ≤ R+‖v‖ := by
    rw [show y a = u-(1-a) • v by simp [y,v,sub_smul,smul_sub]; abel]
    apply (norm_sub_le _ _).trans
    refine add_le_add hu ?_
    rw [norm_smul,Real.norm_eq_abs]
    exact mul_le_of_le_one_left (norm_nonneg _) (by rw [abs_le]; constructor <;> linarith [ha.1,ha.2])
  have herr := (project_bound v (G (y a)-(Z-fisher t (y a)))).trans
    (mul_le_mul_of_nonneg_left ((hG a (Ioo_subset_Icc_self ha)).trans
      (mul_le_mul_of_nonneg_left (by linarith : 1+‖y a‖ ≤ 1+R+‖v‖) hη.le)) (by positivity))
  rw [show project v (G (y a)-(Z-fisher t (y a))) =
      project v (G (y a)) - project v (Z-fisher t (y a)) by
        simp only [project,Prod.fst_sub,Prod.snd_sub]; ring] at herr
  have hlow : c*‖v‖^2/2 ≤ project v (Z-fisher t (y a)) := segment_lower ht hc hl hx ha.2.le
  rw [norm_sub_rev]
  apply scalar_close hc hε (η:=η) (R:=R) (min_le_left _ _) _ _ _
  · exact (le_div_iff₀ (by positivity : 0 < 1+R)).mp
      ((min_le_right _ _).trans (min_le_left _ _))
  · exact (min_le_right _ _).trans (min_le_right _ _)
  change c*‖v‖^2/2 ≤ _
  linarith only [hlow,hupper,(abs_le.mp herr).1]

end Asymptotics.FKMLContact.Both
