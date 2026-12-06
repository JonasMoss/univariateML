module

public import Asymptotics.Families.PGWLocalTail

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real

namespace Asymptotics.PGW
open UnivariateML.PGWEnvelope (softplus logistic)
local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem reference_left_lower {k : ℝ} (hk : 0<k) {y : ℝ} (hy : y≤0) :
    2*log k+k*y-log 2-exp (k*log 2)≤L y !₂[k,1,k] := by
  have hz : z y !₂[k,1,k]=k*y := by simp [z]
  have hS := softplus_upper (k*y)
  rw [max_eq_right (mul_nonpos_of_nonneg_of_nonpos hk.le hy),add_zero] at hS
  have hE := exp_le_exp.mpr (mul_le_mul_of_nonneg_left hS hk.le)
  have hs0 := softplus_nonneg (k*y)
  rw [L_formula,hz]
  simp only [Fin.isValue,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two]
  change _≤log k+log k+k*y-softplus (k*y)+k*softplus (k*y)+1-exp (k*softplus (k*y))
  linarith [mul_nonneg hk.le hs0]

theorem reference_right_lower {k : ℝ} (hk : 0<k) {y : ℝ} (hy : 0≤y) :
    2*log k-log 2-exp (k*log 2+k*k*y)≤L y !₂[k,1,k] := by
  have hz : z y !₂[k,1,k]=k*y := by simp [z]
  have hS := softplus_upper (k*y)
  rw [max_eq_left (mul_nonneg hk.le hy)] at hS
  have hE := exp_le_exp.mpr (show k*softplus (k*y)≤k*log 2+k*k*y by
    nlinarith only [mul_le_mul_of_nonneg_left hS hk.le])
  rw [L_formula,hz]
  change _≤log k+log k+k*y-softplus (k*y)+k*softplus (k*y)+1-exp (k*softplus (k*y))
  linarith [mul_nonneg hk.le (softplus_nonneg (k*y))]

/-- A single heavier-tailed PGW reference dominates all density ratios
on any fixed positive parameter box. -/
theorem box_ratio_bound {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ∃ r : V, r∈vectorDomain ∧ ∃ C>0,
      ∀ y p, p∈box a b → LocalDensity.ratio L r p y≤C := by
  let k := a/2
  have hk : 0<k := half_pos ha
  let r : V := !₂[k,1,k]
  have hr : r∈vectorDomain := ⟨hk,one_pos,hk⟩
  let D := a*b*(|log a|+|log b|)
  let F := 2*log b+1+b*(log 2+b*(|log a|+|log b|))-2*log k+log 2
  let R := max 0 ((k*log 2+D+log 2)/(a*a-k*k))
  have hk2 : 0<a*a-k*k := by unfold k; nlinarith
  have hR : 0≤R := le_max_left _ _
  have hRc : k*log 2+D+log 2≤(a*a-k*k)*R := by
    have H := (div_le_iff₀ hk2).mp (le_max_right (0:ℝ) ((k*log 2+D+log 2)/(a*a-k*k)))
    linarith
  let u := exp (-D)*(a*a)^2/4
  have hu : 0<u := by unfold u; positivity
  let M₀ := 2*log b+b*(|log a|+|log b|)-2*log k+log 2+exp (k*log 2)
  let M₁ := F+b*b*R+exp (k*log 2+k*k*R)
  let M₂ := F+(b*b)^2/(4*u)
  refine ⟨r,hr,exp (max M₀ (max M₁ M₂)),exp_pos _,?_⟩
  intro y p hp
  unfold LocalDensity.ratio
  apply exp_le_exp.mpr
  by_cases hy : y≤0
  · have H := box_left_log_upper ha hp hy
    have H' := reference_left_lower hk hy
    have hkA : k≤a := by unfold k; linarith
    have HH : L y p-L y r≤M₀ := by
      dsimp [r] at *
      unfold M₀
      linarith [mul_le_mul_of_nonpos_right hkA hy]
    exact HH.trans (le_max_left _ _)
  · have hy' := (le_of_not_ge hy)
    have H := box_right_log_upper ha hp hy'
    have H' := reference_right_lower hk hy'
    have Hdiff : L y p-L y r≤F+b*b*y-exp (a*a*y-D)+exp (k*log 2+k*k*y) := by
      change _≤L y r at H'
      unfold F D
      linarith
    by_cases hyR : y≤R
    · have HM : L y p-L y r≤M₁ := by
        unfold M₁
        linarith [Hdiff,mul_le_mul_of_nonneg_left hyR (mul_nonneg hb.le hb.le),
          exp_le_exp.mpr (show k*log 2+k*k*y≤k*log 2+k*k*R by
            linarith [mul_le_mul_of_nonneg_left hyR (mul_nonneg hk.le hk.le)]),
          exp_pos (a*a*y-D)]
      exact HM.trans ((le_max_left _ _).trans (le_max_right _ _))
    · have hyR' := le_of_not_ge hyR
      have Hexp : exp (k*log 2+k*k*y)≤exp (a*a*y-D)/2 := by
        have H := mul_le_mul_of_nonneg_left hyR' hk2.le
        rw [show exp (a*a*y-D)/2=exp (a*a*y-D-log 2) by
          rw [exp_sub (a*a*y-D) (log 2),exp_log (by norm_num : (0:ℝ)<2)]]
        exact exp_le_exp.mpr (by nlinarith only [hRc,H])
      have Hquad : u*y^2≤exp (a*a*y-D)/2 := by
        rw [sub_eq_add_neg,exp_add]
        have H := quadratic_le_exp_of_nonneg (show 0≤a*a*y by positivity)
        have H' := mul_le_mul_of_nonneg_right (show (a*a*y)^2/2≤exp (a*a*y) by nlinarith) (exp_pos (-D)).le
        unfold u
        nlinarith only [H']
      have hsq : 0≤u*(y-b*b/(2*u))^2 := mul_nonneg hu.le (sq_nonneg _)
      rw [show u*(y-b*b/(2*u))^2=u*y^2-b*b*y+(b*b)^2/(4*u) by field_simp [hu.ne']; ring] at hsq
      have HM : L y p-L y r≤M₂ := by unfold M₂; linarith
      exact HM.trans ((le_max_right _ _).trans (le_max_right _ _))

end Asymptotics.PGW
end
