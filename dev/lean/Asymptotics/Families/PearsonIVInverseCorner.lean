module

public import Asymptotics.Families.PearsonIVInverseLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Simultaneous scale collapse and divergent skew

At a limiting center t, evaluate central observations in width
units. Their signed residual is zero for a held location and
can be chosen at the mode for a free location. The resulting
product has a limit even as width and inverse skew vanish jointly.

## Deviations

This module treats critical and subcritical multiplicities at
fixed power. A negative margin already causes divergence at
fixed skew, without any joint analysis.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Inverse

variable {ι : Type*} {l : Filter ι} {n : ℕ} {x : Fin n → ℝ}
variable {m e d w μ t h : ℝ}

def coeffAt (m e d w t μ h y : ℝ) :=
  (if y ≠ t then factor m d w (e * (y - μ)) else factor m d 1 h) / Z m d

def product (x : Fin n → ℝ) (m e d w t μ h : ℝ) :=
  ∏ i, coeffAt m e d w t μ h (x i)

def corner (x : Fin n → ℝ) (m e t h : ℝ) :=
  ∏ i, (if x i ≠ t then endpoint m 0 (e * (x i - t)) else endpoint m 1 h) / Z₀ m

theorem decompose (hm : 1 / 2 < m) (he : |e| = 1) (hd : 0 < d) (hw : 0 < w)
    (x : Fin n → ℝ) (μ t : ℝ) :
    exp (logLik x μ (d*w) m (-e/d)) =
      product x m e d w t μ (e*(t-μ)/w) * exp (margin x t m * log w) := by
  have aux (y : ℝ) : exp (logDensity μ (d*w) m (-e/d) y) =
      coeffAt m e d w t μ (e*(t-μ)/w) y *
        exp ((if y ≠ t then (1:ℝ) else 0) * (2*m*log w) - log w) := by
    rw [density hm he hd hw, coeffAt]
    by_cases h : y = t
    · subst y
      simp only [ne_eq, not_true_eq_false, ite_false, zero_mul, zero_sub]
      rw [div_mul_eq_mul_div, div_mul_eq_mul_div, factor, factor, ← exp_add, ← exp_add]
      have hq : (d*1)^2 + (e*(t-μ)/w)^2 = ((d*w)^2 + (e*(t-μ))^2) / w^2 := by
        field_simp
      rw [hq, log_div (by positivity) (by positivity), log_pow, Nat.cast_ofNat, gap, gap,
        mul_one, show e*(t-μ)/w/d = e*(t-μ)/(d*w) by ring]
      congr 2
      ring
    rw [ite_eq_left h, ite_eq_left h, one_mul, show (2*m-1)*log w = 2*m*log w-log w by ring]
  rw [logLik, Real.exp_sum]
  simp_rw [aux]
  rw [Finset.prod_mul_distrib, ← Real.exp_sum, Finset.sum_sub_distrib, ← Finset.sum_mul,
    Finset.sum_boole, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  unfold product margin
  congr 2
  ring

theorem product_limit (hm : 1 / 2 < m) (he : |e| = 1) {D W M : ι → ℝ}
    (hd : Tendsto D l (𝓝[>] 0)) (hw : Tendsto W l (𝓝[>] 0)) (hμ : Tendsto M l (𝓝 t))
    (x : Fin n → ℝ) (h : ℝ) :
    Tendsto (fun i ↦ product x m e (D i) (W i) t (M i) h) l (𝓝 (corner x m e t h)) := by
  unfold product coeffAt corner
  apply tendsto_finsetProd
  intro j _
  apply Tendsto.div _ ((Z_limit hm).comp hd) (Z₀_pos hm).ne'
  by_cases hj : x j ≠ t
  · simp only [ite_eq_left hj]
    have hne := mul_ne_zero (abs_pos.mp (he.symm ▸ one_pos : 0 < |e|)) (sub_ne_zero.mpr hj)
    exact factor_limit hd (tendsto_nhds_of_tendsto_nhdsWithin hw)
      (hw.eventually self_mem_nhdsWithin) ((hμ.const_sub (x j)).const_mul e)
      (fun hh ↦ (hne hh).elim) m
  simp only [ite_eq_right hj]
  exact (pointwise m h).comp hd

/-- The offset multiplier is zero for a held location and the
mode's coefficient for a free location. -/
structure Policy (C : Set ℝ) (m h : ℝ) : Prop where
  closed : IsClosed C
  path : ∀ t ∈ C, ∀ r : ℝ, t + r * h ∈ C
  center : h = 1 / (2*m) ∨ h = 0 ∧ ∀ t ∈ C, ∀ μ ∈ C, t = μ

variable {C : Set ℝ}

theorem upper (hc : Policy C m h) (hm : 1 / 2 < m) (he : |e| = 1)
    (hd : 0 < d) (hw : 0 < w) (ht : t ∈ C) (hμ : μ ∈ C) (x : Fin n → ℝ) :
    exp (logLik x μ (d*w) m (-e/d)) ≤
      product x m e d w t μ h * exp (margin x t m * log w) := by
  rw [decompose hm he hd hw x μ t]
  apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
  have hz := Z_pos hm hd
  apply Finset.prod_le_prod₀
  · intro i _
    unfold coeffAt
    split <;> exact (div_pos (exp_pos _) hz).le
  intro i _
  unfold coeffAt
  apply div_le_div_of_nonneg_right _ hz.le
  split
  · exact le_rfl
  rcases hc.center with ha|⟨ha,hb⟩
  · rw [ha]
    exact factor_peak hm hd _
  rw [hb _ ht _ hμ, ha]
  simp

theorem path_limit (hm : 1 / 2 < m) (he : |e| = 1) (hk : margin x t m = 0) (h : ℝ) :
    Tendsto (fun d ↦ exp (logLik x (t + (-e*d)*h) (d*d) m (-e/d))) (𝓝[>] 0)
      (𝓝 (corner x m e t h)) := by
  have hμ : Tendsto (fun d ↦ t + (-e*d)*h) (𝓝[>] 0) (𝓝 t) := by
    simpa using (show Continuous (fun d : ℝ ↦ t + (-e*d)*h) by fun_prop).continuousWithinAt
      (x := 0) (s := Ioi 0) |>.tendsto
  apply (product_limit hm he tendsto_id tendsto_id hμ x h).congr'
  filter_upwards [self_mem_nhdsWithin] with d hd
  have hd' : 0 < d := hd
  have he' : e^2 = 1 := by rw [← sq_abs, he, one_pow]
  have hh : e*(t - (t + (-e*d)*h))/d = h := by
    rw [div_eq_iff hd'.ne']
    linear_combination d*h*he'
  rw [decompose hm he hd' hd' x _ t, hk, zero_mul, exp_zero, mul_one, hh]
  rfl

end Inverse

end
end Asymptotics.PearsonIV.Mixed
end
