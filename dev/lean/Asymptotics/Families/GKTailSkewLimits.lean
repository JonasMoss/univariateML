module

public import Asymptotics.Families.GKTailFit

set_option linter.style.header false

/-!
# Two infinite-skew likelihood limits in g-and-k

The limit for an observation off the median is its log density in
the symmetric family after multiplying scale by either 1/5 or 9/5.
The Jacobian at the median is exactly the original scale for every
finite value of skew, so that observation needs a separate convention.

## Deviations

These limits vary skew with all three other parameters fixed.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GKTail

noncomputable section


variable {p q : Param} {g z : ℝ}

variable {a x : ℝ}

private def coeff (t : ℝ) := (9 * exp t + 1) / (5 * (exp t + 1))
private def slope (t : ℝ) := ((9 * exp t + 1) * (exp t + 1) + 8 * t * exp t) /
  (5 * (exp t + 1)^2)

private theorem pos_limits :
    Tendsto coeff atTop (𝓝 (9/5)) ∧ Tendsto slope atTop (𝓝 (9/5)) := by
  have he := tendsto_exp_neg_atTop_nhds_zero
  have ht : Tendsto (fun t : ℝ ↦ t * exp (-t)) atTop (𝓝 0) := by
    simpa using tendsto_pow_mul_exp_neg_atTop_nhds_zero 1
  have hc := ((he.const_add 9).div ((he.add_const 1).const_mul 5) (by norm_num))
  have hd := (((he.const_add 9).mul (he.add_const 1)).add (ht.const_mul 8)).div
    (((he.add_const 1).pow 2).const_mul 5) (by norm_num)
  constructor
  · norm_num only [zero_add, add_zero, mul_one] at hc
    refine hc.congr (fun t ↦ ?_)
    simp only [coeff, exp_neg, Pi.div_apply]
    field_simp
    exact add_comm _ _
  · norm_num at hd
    refine hd.congr (fun t ↦ ?_)
    simp only [slope, exp_neg, Pi.div_apply]
    field_simp
    ring

private theorem neg_limits :
    Tendsto coeff atBot (𝓝 (1/5)) ∧ Tendsto slope atBot (𝓝 (1/5)) := by
  have he := tendsto_exp_atBot
  have ht : Tendsto (fun t : ℝ ↦ t * exp t) atBot (𝓝 0) := by
    simpa [Function.comp_def] using
      ((tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).comp tendsto_neg_atBot_atTop).neg
  have hc := (((he.const_mul 9).add_const 1).div ((he.add_const 1).const_mul 5) (by norm_num))
  have hd := ((((he.const_mul 9).add_const 1).mul (he.add_const 1)).add
    (ht.const_mul 8)).div (((he.add_const 1).pow 2).const_mul 5) (by norm_num)
  constructor
  · norm_num at hc
    exact hc.congr (fun t ↦ by simp only [coeff, Pi.div_apply])
  · norm_num at hd
    refine hd.congr (fun t ↦ ?_)
    simp [slope, mul_assoc]

def resized (p : Param) (c : ℝ) : Param := ((p.1.1, p.1.2 * c), p.2)

private theorem mem_resize (hp : p ∈ D) {c : ℝ} (hc : 0 < c) : resized p c ∈ D :=
  ⟨mul_pos hp.1 hc, hp.2⟩

private theorem pos_coeff (t : ℝ) : 0 < coeff t := by unfold coeff; positivity

private theorem resize_Q (p : Param) (z c : ℝ) :
    Q 0 (resized p c) z = p.1.1 + p.1.2 * exp (p.2 * log (1 + z ^ 2)) * (z * c) := by
  norm_num [Q, forward, GK.shape, resized]
  ring

private theorem as_Q (p : Param) (g z : ℝ) :
    Q g p z = Q 0 (resized p (coeff (g * z))) z := (resize_Q p z _).symm

private theorem as_inv (hp : p ∈ D) (g x : ℝ) :
    inv 0 x (resized p (coeff (g * inv g x p))) = inv g x p := by
  apply (mono (mem_resize hp (pos_coeff _)) 0).injective
  rw [eval_inv (mem_resize hp (pos_coeff _)), ← as_Q, eval_inv hp]

private theorem signed (hp : p ∈ D) (g x : ℝ) :
    ∃ t : ℝ, 0 < t ∧ x - p.1.1 = t * inv g x p := by
  let z := inv g x p
  refine ⟨p.1.2 * exp (p.2 * log (1 + z ^ 2)) * coeff (g * z),
    mul_pos (mul_pos hp.1 (exp_pos _)) (pos_coeff _), ?_⟩
  have h : Q g p z = x := eval_inv hp g x
  rw [as_Q, resize_Q] at h
  change x - p.1.1 = _ * z
  linarith

private theorem compare (hp : p ∈ D) (g x : ℝ) :
    (a * (x - p.1.1) > 0 →
      a * inv 0 x (resized p (9/5)) ≤ a * inv g x p) ∧
    (a * (x - p.1.1) < 0 →
      a * inv g x p ≤ a * inv 0 x (resized p (9/5))) := by
  let r := resized p (9/5)
  have hr : r ∈ D := mem_resize hp (by norm_num)
  let z := inv g x p
  have e : Q g p z = x := eval_inv hp g x
  rw [as_Q, resize_Q] at e
  have hz : 0 < p.1.2 * exp (p.2 * log (1 + z ^ 2)) := mul_pos hp.1 (exp_pos _)
  have hc : coeff (g * z) ≤ 9/5 := by unfold coeff; field_simp; linarith
  have hpos (h : 0 < x - p.1.1) : inv 0 x r ≤ z := by
    have h' : 0 < z * coeff (g * z) := pos_of_mul_pos_right (by linarith [e] :
      0 < p.1.2 * exp (p.2 * log (1 + z ^ 2)) * (z * coeff (g * z))) hz.le
    apply (mono hr 0).le_iff_le.mp
    rw [eval_inv hr, show r = resized p (9/5) from rfl, resize_Q]
    exact e.ge.trans (add_le_add le_rfl (mul_le_mul_of_nonneg_left
      (mul_le_mul_of_nonneg_left hc (pos_of_mul_pos_left h' (pos_coeff _).le).le) hz.le))
  have hneg (h : x - p.1.1 < 0) : z ≤ inv 0 x r := by
    have h' : z * coeff (g * z) < 0 := neg_of_mul_neg_right (by linarith [e] :
      p.1.2 * exp (p.2 * log (1 + z ^ 2)) * (z * coeff (g * z)) < 0) hz.le
    apply (mono hr 0).le_iff_le.mp
    rw [eval_inv hr, show r = resized p (9/5) from rfl, resize_Q]
    exact le_trans (add_le_add le_rfl (mul_le_mul_of_nonneg_left
      (mul_le_mul_of_nonpos_left hc (neg_of_mul_neg_left h' (pos_coeff _).le).le) hz.le)) e.le
  constructor
  · intro h
    rcases mul_pos_iff.mp h with ⟨ha, hx⟩ | ⟨ha, hx⟩
    · exact mul_le_mul_of_nonneg_left (hpos hx) ha.le
    · exact mul_le_mul_of_nonpos_left (hneg hx) ha.le
  · intro h
    rcases mul_neg_iff.mp h with ⟨ha, hx⟩ | ⟨ha, hx⟩
    · exact mul_le_mul_of_nonneg_left (hneg hx) ha.le
    · exact mul_le_mul_of_nonpos_left (hpos hx) ha.le

private def J (p : Param) (z c d : ℝ) :=
  p.1.2 * exp (p.2 * log (1 + z ^ 2)) * (d + p.2 * ((2 * z / (1 + z ^ 2)) * (z * c)))

private theorem J_eq (p : Param) (z g : ℝ) :
    jac (GK.shape g) p.1.2 p.2 z = J p z (coeff (g * z)) (slope (g * z)) := by
  simp only [J, jac, GK.shape, coeff, slope, mul_assoc]

private theorem J_sym (p : Param) (z c : ℝ) :
    jac (GK.shape 0) (resized p c).1.2 (resized p c).2 z = J p z c c := by
  norm_num [jac, J, resized, GK.shape]
  ring

private theorem score_limit (hp : p ∈ D) {c : ℝ} (hc : 0 < c)
    (hb : Tendsto (fun t ↦ coeff (a * t * inv (a * t) x p)) atTop (𝓝 c))
    (hd : Tendsto (fun t ↦ slope (a * t * inv (a * t) x p)) atTop (𝓝 c)) :
    Tendsto (fun t ↦ L (a * t) x p) atTop (𝓝 (L 0 x (resized p c))) := by
  let r := resized p c
  have hr : r ∈ D := mem_resize hp hc
  have hz : Tendsto (fun t ↦ inv (a * t) x p) atTop (𝓝 (inv 0 x r)) := by
    have ht : Continuous (resized p) := by unfold resized; fun_prop
    have hw : Tendsto (fun t ↦ resized p (coeff (a * t * inv (a * t) x p)))
        atTop (𝓝[D] r) := tendsto_nhdsWithin_iff.mpr
      ⟨(ht.tendsto c).comp hb, Eventually.of_forall fun _ ↦ mem_resize hp (pos_coeff _)⟩
    simpa only [Function.comp_def, as_inv hp] using (continuous_inv 0 x r hr).tendsto.comp hw
  have hj := (GK.regular 0).positive hr.1 hr.2 (inv 0 x r)
  change 0 < jac _ (resized p c).1.2 (resized p c).2 _ at hj
  rw [J_sym] at hj
  have hJ : Continuous (fun w : ℝ × ℝ × ℝ ↦ J p w.1 w.2.1 w.2.2) := by
    unfold J
    fun_prop (disch := intros; positivity)
  have hlim := (hJ.tendsto (inv 0 x r, c, c)).comp (hz.prodMk_nhds (hb.prodMk_nhds hd))
  have hh := ((hz.pow 2).neg.div_const 2).sub (hlim.log hj.ne')
  rw [L_inv (mem_resize hp hc), score, J_sym]
  simpa only [Function.comp_def, L_inv hp, score, J_eq, r] using hh

def endScore (a x : ℝ) (p : Param) :=
  if x = p.1.1 then -log p.1.2 else
    L 0 x (resized p (if 0 < a * (x - p.1.1) then 9/5 else 1/5))

theorem skew_limit (hp : p ∈ D) (ha : a ≠ 0) (x : ℝ) :
    Tendsto (fun t ↦ L (a * t) x p) atTop (𝓝 (endScore a x p)) := by
  by_cases hx : x = p.1.1
  · subst x
    have he (g : ℝ) : L g p.1.1 p = -log p.1.2 := by
      rw [L_inv hp]
      exact UnivariateML.GKTail.median_score _ g hp.1 hp.2 (eval_inv hp g _)
    simp only [endScore, ite_true, he]
    exact tendsto_const_nhds
  let r := resized p (9/5)
  have hr : r ∈ D := mem_resize hp (by norm_num)
  obtain ⟨u, hu, he⟩ := signed hr 0 x
  have h : a * (x - p.1.1) = u * (a * inv 0 x r) := by
    change x - p.1.1 = _ at he
    rw [he]
    ring
  rw [endScore, ite_eq_right hx]
  rcases lt_or_gt_of_ne (mul_ne_zero ha (sub_ne_zero.mpr hx)) with hneg|hpos
  · rw [ite_eq_right hneg.not_gt]
    have ht : Tendsto (fun t ↦ a * t * inv (a * t) x p) atTop atBot := by
      have hl := tendsto_id.atTop_mul_neg (neg_of_mul_neg_right
        (h ▸ hneg : u * (a * inv 0 x r) < 0) hu.le) tendsto_const_nhds
      refine tendsto_atBot_mono' atTop ?_ hl
      filter_upwards [eventually_ge_atTop (0:ℝ)] with t ht
      simp only [id, mul_comm a t, mul_assoc]
      exact mul_le_mul_of_nonneg_left ((compare hp _ _).2 hneg) ht
    exact score_limit hp (by norm_num) (neg_limits.1.comp ht) (neg_limits.2.comp ht)
  · rw [ite_eq_left hpos]
    have ht : Tendsto (fun t ↦ a * t * inv (a * t) x p) atTop atTop := by
      have hl := tendsto_id.atTop_mul_pos (pos_of_mul_pos_right
        (h ▸ hpos : 0 < u * (a * inv 0 x r)) hu.le) tendsto_const_nhds
      refine tendsto_atTop_mono' atTop ?_ hl
      filter_upwards [eventually_ge_atTop (0:ℝ)] with t ht
      simp only [id, mul_comm a t, mul_assoc]
      exact mul_le_mul_of_nonneg_left ((compare hp _ _).1 hpos) ht
    exact score_limit hp (by norm_num) (pos_limits.1.comp ht) (pos_limits.2.comp ht)

end
end Asymptotics.GKTail
end
