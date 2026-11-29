module

public import UnivariateML.Family.BW1HeldPower
public import UnivariateML.Generic.BW1Bounds

import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.longLine false
set_option linter.style.whitespace false

@[expose] public section

open Real Set
open UnivariateML.BW1HeldPower

namespace UnivariateML.BW1HeldCurvature

noncomputable section

private def qVec (r t : ℝ) (i : Fin 4) : ℝ := (1+exp (t+logData r i))⁻¹
private def Q (r t : ℝ) : ℝ := Lomax.avg (qVec r t)
private def C (r t : ℝ) : ℝ := Lomax.avg (fun i ↦ qVec r t i * (1-qVec r t i))

private def ratioScore (r t : ℝ) : ℝ :=
  LomaxTwoPoint.H (poweredData r) (exp t)

private theorem Q_pos (r t : ℝ) : 0 < Q r t := by
  unfold Q Lomax.avg
  exact div_pos (Finset.sum_pos (fun i _ ↦ by unfold qVec; positivity) Finset.univ_nonempty)
    (by norm_num)

private theorem avg_mono {f g : Fin 4 → ℝ} (h : ∀ i, f i ≤ g i) :
    Lomax.avg f ≤ Lomax.avg g :=
  div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ h i) (by norm_num)

private theorem Q_le (r t : ℝ) : Q r t ≤ 1 := by
  have h := avg_mono (f := qVec r t) (g := fun _ ↦ (1 : ℝ)) (fun i : Fin 4 ↦ by
    unfold qVec
    exact inv_le_one_of_one_le₀ (by linarith [exp_pos (t+logData r i)]))
  simpa [Q,Lomax.avg,Fin.sum_univ_succ] using h

private theorem eu (r t : ℝ) :
    LomaxTwoPoint.U (poweredData r) (exp t) = Q r t := by
  unfold LomaxTwoPoint.U Q
  congr 1
  funext i
  simp only [qVec,poweredData,exp_add]

private theorem ec (r t : ℝ) :
    LomaxTwoPoint.C (poweredData r) (exp t) = C r t := by
  unfold LomaxTwoPoint.C C
  congr 1
  funext i
  rw [poweredData, ← exp_add]
  unfold qVec
  field_simp [(show 0 < 1+exp (t+logData r i) by positivity).ne']
  ring

private theorem ea (r t : ℝ) :
    LomaxTwoPoint.Ar (poweredData r) (exp t) = G r t := by
  unfold LomaxTwoPoint.Ar G
  congr 1
  funext i
  simp only [poweredData,BurrHeld.softplus,exp_add]

private theorem ratio_eq (r t : ℝ) : score r t = Q r t * ratioScore r t := by
  unfold score ratioScore LomaxTwoPoint.H LomaxTwoPoint.B
  rw [ea,eu]
  change G r t * Q r t - (1-Q r t) = Q r t * (G r t - (1-Q r t)/Q r t)
  field_simp [(Q_pos r t).ne']

private theorem ratio_deriv (r t : ℝ) :
    HasDerivAt (ratioScore r) (1-Q r t-C r t/(Q r t)^2) t := by
  have h := LomaxTwoPoint.score_logRate_deriv (x := poweredData r) (by decide)
    (fun i ↦ exp_pos (logData r i)) t
  unfold LomaxTwoPoint.B at h
  rwa [eu,ec] at h

private theorem negative_of_q_bounds {r t : ℝ} {l u : Fin 4 → ℝ}
    (h₀ : ∀ i, 0 ≤ l i) (h₁ : ∀ i, u i ≤ 1)
    (h : ∀ i, qVec r t i ∈ Icc (l i) (u i))
    (hgap : (1-Lomax.avg l)*(Lomax.avg u)^2 <
      Lomax.avg (fun i ↦ l i*(1-u i))) :
    1-Q r t-C r t/(Q r t)^2 < 0 := by
  have hLo : Lomax.avg l ≤ Q r t := avg_mono (fun i ↦ (h i).1)
  have hHi : Q r t ≤ Lomax.avg u := avg_mono (fun i ↦ (h i).2)
  have hC : Lomax.avg (fun i ↦ l i*(1-u i)) ≤ C r t :=
    avg_mono (fun i ↦ mul_le_mul (h i).1 (sub_le_sub_left (h i).2 1)
      (sub_nonneg.mpr (h₁ i)) ((h₀ i).trans (h i).1))
  have hQ := Q_pos r t
  have hsq : (Q r t)^2 ≤ (Lomax.avg u)^2 := pow_le_pow_left₀ hQ.le hHi _
  have hcomp := mul_le_mul (sub_le_sub_left hLo 1) hsq
    (sq_nonneg _) (sub_nonneg.mpr (hLo.trans (Q_le r t)))
  apply sub_neg.mpr
  exact (lt_div_iff₀ (sq_pos_of_pos hQ)).mpr (hcomp.trans_lt (hgap.trans_le hC))

private theorem q_bounds_of_exp {a b l u x : ℝ} (ha : 0 ≤ a)
    (hlo : a ≤ exp x) (hhi : exp x ≤ b)
    (hL : l ≤ (1+b)⁻¹) (hU : (1+a)⁻¹ ≤ u) :
    (1+exp x)⁻¹ ∈ Icc l u := by
  have he : 0 < 1+exp x := by positivity
  have hb : 0 < 1+b := he.trans_le (add_le_add_right hhi 1)
  have ha' : 0 < 1+a := by linarith
  exact ⟨hL.trans ((inv_le_inv₀ hb he).mpr (add_le_add_right hhi 1)),
    ((inv_le_inv₀ he ha').mpr (add_le_add_right hlo 1)).trans hU⟩

private theorem roots_unique {r a b : ℝ}
    (h : ∀ t ∈ Icc a b, 1-Q r t-C r t/(Q r t)^2 < 0) :
    ∀ t ∈ Icc a b, ∀ u ∈ Icc a b, score r t = 0 → score r u = 0 → t = u := by
  have hanti : StrictAntiOn (ratioScore r) (Icc a b) :=
    strictAntiOn_of_deriv_neg (convex_Icc _ _)
      ((continuous_iff_continuousAt.mpr (fun t ↦ (ratio_deriv r t).continuousAt)).continuousOn)
      (fun t ht ↦ by rw [(ratio_deriv r t).deriv]; exact h t (interior_subset ht))
  intro t ht u hu h₁ h₂
  rw [ratio_eq] at h₁ h₂
  exact hanti.injOn ht hu
    (((mul_eq_zero.mp h₁).resolve_left (Q_pos r t).ne').trans
      ((mul_eq_zero.mp h₂).resolve_left (Q_pos r u).ne').symm)

local macro "exp_num" : tactic => `(tactic| norm_num [Finset.sum_range_succ])
private theorem left_neg {r t : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100))
    (ht : t ∈ leftBand) : 1-Q r t-C r t/(Q r t)^2 < 0 := by
  have hr₀ := hr.1
  have hr₁ := hr.2
  have ht₀ : (-114/25) ≤ t := by have h := ht.1; norm_num [leftBand] at h ⊢; exact h
  have ht₁ : t ≤ (-9/2) := by have h := ht.2; norm_num [leftBand] at h ⊢; exact h
  let l : Fin 4 → ℝ := ![(989013/1000000),(354343/1000000),(179461/1000000),(458/15625)]
  let u : Fin 4 → ℝ := ![(989647/1000000),(92047/250000),(193099/1000000),(31069/1000000)]
  apply negative_of_q_bounds (l := l) (u := u)
  · intro i; fin_cases i <;> norm_num [l]
  · intro i; fin_cases i <;> norm_num [u]
  · intro i
    unfold qVec
    fin_cases i
    · apply q_bounds_of_exp (a := (5231/500000)) (b := (11109/1000000)) (by norm_num)
      · have H : (5231/500000) ≤ exp (-114/25) := BW1Bounds.exp_lower (by norm_num) (by exp_num)
        exact H.trans (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₀,ht₀]))
      · have H : exp (-9/2) ≤ (11109/1000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
        exact (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₁,ht₁])).trans H
      · norm_num [l]
      · norm_num [u]
    · apply q_bounds_of_exp (a := (4290017/2500000)) (b := (18221189/10000000)) (by norm_num)
      · have H : (4290017/2500000) ≤ exp (27/50) := BW1Bounds.exp_lower (by norm_num) (by exp_num)
        exact H.trans (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₀,ht₀]))
      · have H : exp (3/5) ≤ (18221189/10000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
        exact (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₁,ht₁])).trans H
      · norm_num [l]
      · norm_num [u]
    · apply q_bounds_of_exp (a := (41786991/10000000)) (b := (11430563/2500000)) (by norm_num)
      · have H : (41786991/10000000) ≤ exp (143/100) := BW1Bounds.exp_lower (by norm_num) (by exp_num)
        exact H.trans (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₀,ht₀]))
      · have H : exp (38/25) ≤ (11430563/2500000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
        exact (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₁,ht₁])).trans H
      · norm_num [l]
      · norm_num [u]
    · apply q_bounds_of_exp (a := (311869581/10000000)) (b := (8278863/250000)) (by norm_num)
      · have H : (311869581/10000000) ≤ exp (86/25) := BW1Bounds.exp_lower (by norm_num) (by exp_num)
        exact H.trans (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₀,ht₀]))
      · have H : exp (7/2) ≤ (8278863/250000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
        exact (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₁,ht₁])).trans H
      · norm_num [l]
      · norm_num [u]
  · norm_num [Lomax.avg,l,u,Fin.sum_univ_succ]

private theorem right_neg {r t : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100))
    (ht : t ∈ rightBand) : 1-Q r t-C r t/(Q r t)^2 < 0 := by
  have hr₀ := hr.1
  have hr₁ := hr.2
  have ht₀ : (-139/100) ≤ t := by have h := ht.1; norm_num [rightBand] at h ⊢; exact h
  have ht₁ : t ≤ (-33/25) := by have h := ht.2; norm_num [rightBand] at h ⊢; exact h
  let l : Fin 4 → ℝ := ![(789181/1000000),(22313/1000000),(9013/1000000),(627/500000)]
  let u : Fin 4 → ℝ := ![(800593/1000000),(23893/1000000),(311/31250),(673/500000)]
  apply negative_of_q_bounds (l := l) (u := u)
  · intro i; fin_cases i <;> norm_num [l]
  · intro i; fin_cases i <;> norm_num [u]
  · intro i
    unfold qVec
    fin_cases i
    · apply q_bounds_of_exp (a := (2490753/10000000)) (b := (1335677/5000000)) (by norm_num)
      · have H : (2490753/10000000) ≤ exp (-139/100) := BW1Bounds.exp_lower (by norm_num) (by exp_num)
        exact H.trans (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₀,ht₀]))
      · have H : exp (-33/25) ≤ (1335677/5000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
        exact (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₁,ht₁])).trans H
      · norm_num [l]
      · norm_num [u]
    · apply q_bounds_of_exp (a := (81707613/2000000)) (b := (219080209/5000000)) (by norm_num)
      · have H : (81707613/2000000) ≤ exp (371/100) := BW1Bounds.exp_lower (by norm_num) (by exp_num)
        exact H.trans (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₀,ht₀]))
      · have H : exp (189/50) ≤ (219080209/5000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
        exact (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₁,ht₁])).trans H
      · norm_num [l]
      · norm_num [u]
    · apply q_bounds_of_exp (a := (248710789/2500000)) (b := (43978869/400000)) (by norm_num)
      · have H : (248710789/2500000) ≤ exp (23/5) := BW1Bounds.exp_lower (by norm_num) (by exp_num)
        exact H.trans (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₀,ht₀]))
      · have H : exp (47/10) ≤ (43978869/400000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
        exact (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₁,ht₁])).trans H
      · norm_num [l]
      · norm_num [u]
    · apply q_bounds_of_exp (a := (296993207/400000)) (b := (7963191121/10000000)) (by norm_num)
      · have H : (296993207/400000) ≤ exp (661/100) := BW1Bounds.exp_lower (by norm_num) (by exp_num)
        exact H.trans (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₀,ht₀]))
      · have H : exp (167/25) ≤ (7963191121/10000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
        exact (exp_le_exp.mpr (by norm_num [logData]; linarith only [hr₁,ht₁])).trans H
      · norm_num [l]
      · norm_num [u]
  · norm_num [Lomax.avg,l,u,Fin.sum_univ_succ]


/-- Throughout the deformation, the lower log-rate band contains at most
one stationary point of the profiled held-power likelihood. -/
theorem left_root_unique {r : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100)) :
    ∀ t ∈ leftBand, ∀ u ∈ leftBand, score r t = 0 → score r u = 0 → t = u :=
  roots_unique (fun _ ht ↦ left_neg hr ht)

/-- Throughout the deformation, the upper log-rate band contains at most
one stationary point of the profiled held-power likelihood. -/
theorem right_root_unique {r : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100)) :
    ∀ t ∈ rightBand, ∀ u ∈ rightBand, score r t = 0 → score r u = 0 → t = u :=
  roots_unique (fun _ ht ↦ right_neg hr ht)

end

end UnivariateML.BW1HeldCurvature

end
