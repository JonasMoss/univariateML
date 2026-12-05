module

public import Asymptotics.Families.ExpWeibullLocalTail

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ExpWeibull

local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem reference_left_lower {k : ℝ} (hk : 0<k) {y : ℝ} (hy : y≤0) :
    2*log k+k*k*y-1-k≤L y !₂[k,1,k] := by
  have hz : z y !₂[k,1,k]=k*y := by simp [z]
  have he := exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos hk.le hy)
  have hF := (logcdfZ_bounds (k*y)).1
  have hR := (residue_bounds (k*y)).1
  have H := mul_le_mul_of_nonneg_left hF hk.le
  have H' := mul_le_mul_of_nonneg_left he hk.le
  rw [L_formula,hz]
  change _≤log k+log k+residueZ (k*y)+k*logcdfZ (k*y)
  linarith

theorem reference_right_lower {k : ℝ} (hk : 0<k) {y : ℝ} (hy : 0≤y) :
    2*log k+k*logcdfZ 0-exp (k*y)≤L y !₂[k,1,k] := by
  have hz : z y !₂[k,1,k]=k*y := by simp [z]
  have hF := mul_le_mul_of_nonneg_left (logcdfZ_mono (mul_nonneg hk.le hy)) hk.le
  have hR := (residue_bounds (k*y)).1
  rw [L_formula,hz]
  change _≤log k+log k+residueZ (k*y)+k*logcdfZ (k*y)
  linarith

/-- A single heavier-tailed PGW reference dominates all density ratios
on any fixed positive parameter box. -/
theorem box_ratio_bound {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ∃ r : V, r∈vectorDomain ∧ ∃ C>0,
      ∀ y p, p∈box a b → LocalDensity.ratio L r p y≤C := by
  let k := a/2
  have hk : 0<k := half_pos ha
  let r : V := !₂[k,1,k]
  have hr : r∈vectorDomain := ⟨hk,one_pos,hk⟩
  let D := b*(|log a|+|log b|)
  let F := 2*log b+D-logcdfZ (-D)-2*log k-k*logcdfZ 0
  let R := max 0 ((D+log 2)/(a-k))
  have hk2 : 0<a-k := by unfold k; nlinarith
  have hR : 0≤R := le_max_left _ _
  have hRc : D+log 2≤(a-k)*R := by
    have H := (div_le_iff₀ hk2).mp (le_max_right (0:ℝ) ((D+log 2)/(a-k)))
    linarith
  let u := exp (-D)*a^2/4
  have hu : 0<u := by unfold u; positivity
  let M₀ := 2*log b+b*b*(|log a|+|log b|)-2*log k+1+k
  let M₁ := F+b*R+exp (k*R)
  let M₂ := F+b^2/(4*u)
  refine ⟨r,hr,exp (max M₀ (max M₁ M₂)),exp_pos _,?_⟩
  intro y p hp
  unfold LocalDensity.ratio
  apply exp_le_exp.mpr
  by_cases hy : y≤0
  · have H := box_left_log_upper ha hp hy
    have H' := reference_left_lower hk hy
    have hkA : k*k≤a*a := by unfold k; nlinarith [sq_nonneg a]
    have HH : L y p-L y r≤M₀ := by
      dsimp [r] at *
      unfold M₀
      linarith [mul_le_mul_of_nonpos_right hkA hy]
    exact HH.trans (le_max_left _ _)
  · have hy' := (le_of_not_ge hy)
    have H := box_right_log_upper ha hp hy'
    have H' := reference_right_lower hk hy'
    have Hdiff : L y p-L y r≤F+b*y-exp (a*y-D)+exp (k*y) := by
      change _≤L y r at H'
      unfold F D
      rw [show -(b*(|log a|+|log b|)) = -b*(|log a|+|log b|) by ring]
      linarith
    by_cases hyR : y≤R
    · have HM : L y p-L y r≤M₁ := by
        unfold M₁
        linarith [Hdiff,mul_le_mul_of_nonneg_left hyR (hb.le),
          exp_le_exp.mpr (show k*y≤k*R by
            linarith [mul_le_mul_of_nonneg_left hyR (hk.le)]),
          exp_pos (a*y-D)]
      exact HM.trans ((le_max_left _ _).trans (le_max_right _ _))
    · have hyR' := le_of_not_ge hyR
      have Hexp : exp (k*y)≤exp (a*y-D)/2 := by
        have H := mul_le_mul_of_nonneg_left hyR' hk2.le
        rw [show exp (a*y-D)/2=exp (a*y-D-log 2) by
          rw [exp_sub (a*y-D) (log 2),exp_log (by norm_num : (0:ℝ)<2)]]
        exact exp_le_exp.mpr (by nlinarith only [hRc,H])
      have Hquad : u*y^2≤exp (a*y-D)/2 := by
        rw [sub_eq_add_neg,exp_add]
        have H := quadratic_le_exp_of_nonneg (show 0≤a*y by positivity)
        have H' := mul_le_mul_of_nonneg_right (show (a*y)^2/2≤exp (a*y) by nlinarith) (exp_pos (-D)).le
        unfold u
        nlinarith only [H']
      have hsq : 0≤u*(y-b/(2*u))^2 := mul_nonneg hu.le (sq_nonneg _)
      rw [show u*(y-b/(2*u))^2=u*y^2-b*y+b^2/(4*u) by field_simp [hu.ne']; ring] at hsq
      have HM : L y p-L y r≤M₂ := by unfold M₂; linarith
      exact HM.trans ((le_max_right _ _).trans (le_max_right _ _))

end Asymptotics.ExpWeibull
end
