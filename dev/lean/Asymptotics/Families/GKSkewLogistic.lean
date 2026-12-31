module

public import Asymptotics.Families.GKTailEnvelope

set_option linter.style.header false

/-!
# Logistic factors for the g-and-k skew derivative

The skew factor is affine in a bounded logistic variable. All derivatives
needed below are polynomials in that variable. In particular the derivative
with respect to skew is strictly positive after division by the square of
a nonzero normal coordinate.

## Deviations

These are algebraic and differential identities for the public fixed
coefficient 4/5 in the skew factor.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds (M)
open RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKSkew.Regular

open GKTail
open GKTail.Regular (Ext ext_open extend pos_jac M_lower M_pos' inv_bound
  eval inverse increasing inv_data log_data logD logD_eq Grow Smooth R)

noncomputable section

def logistic (t : ℝ) := exp t / (exp t + 1)
def bell (t : ℝ) := logistic t * (1 - logistic t)
def factor (t : ℝ) := 1 / 5 + (8 / 5) * logistic t
def slope (t : ℝ) := (8 / 5) * bell t
def second (t : ℝ) := slope t * (1 - 2 * logistic t)
def head (t : ℝ) := factor t + t * slope t
def turn (t : ℝ) := slope t + (slope t + t * second t)

theorem logistic_bounds (t : ℝ) : 0 < logistic t ∧ logistic t < 1 := by
  unfold logistic
  exact ⟨by positivity, (div_lt_one (by positivity)).mpr (lt_add_one _)⟩

theorem factor_pos (t : ℝ) : 0 < factor t := by
  unfold factor
  have := (logistic_bounds t).1
  positivity

theorem slope_pos (t : ℝ) : 0 < slope t := by
  have h := logistic_bounds t
  exact mul_pos (by norm_num) (mul_pos h.1 (sub_pos.mpr h.2))

theorem deriv_logistic (t : ℝ) : HasDerivAt logistic (bell t) t := by
  have he := hasDerivAt_exp t
  convert he.div (he.add_const 1) (by dsimp; positivity) using 1 <;> try rfl
  unfold bell logistic
  field_simp

theorem deriv_factor (t : ℝ) : HasDerivAt factor (slope t) t :=
  ((deriv_logistic t).const_mul (8 / 5)).const_add (1 / 5)

theorem deriv_slope (t : ℝ) : HasDerivAt slope (second t) t := by
  have h := deriv_logistic t
  convert (h.mul (h.const_sub 1)).const_mul (8 / 5) using 1 <;> try rfl
  unfold second slope
  ring

theorem deriv_head (t : ℝ) : HasDerivAt head (turn t) t := by
  convert (deriv_factor t).add ((hasDerivAt_id' t).mul (deriv_slope t)) using 1 <;> try rfl
  unfold turn
  ring

theorem shape_B (g z : ℝ) : (GK.shape g).B z = z * factor (g * z) := by
  dsimp only [GK.shape, factor, logistic]
  field_simp
  ring

theorem shape_D (g z : ℝ) : (GK.shape g).D z = head (g * z) := by
  dsimp only [GK.shape, head, slope, bell, factor, logistic]
  field_simp
  ring

theorem shape_L (g z : ℝ) : (GK.shape g).L z = (GK.shape 0).L z := rfl

theorem shape_P (g z : ℝ) : (GK.shape g).P z = (GK.shape 0).P z := rfl

variable {d : ℕ} {K : Set (EuclideanSpace ℝ (Fin d))}
  {t : ℝ → EuclideanSpace ℝ (Fin d) → ℝ}

theorem grow_logistic (t : ℝ → EuclideanSpace ℝ (Fin d) → ℝ) :
    Grow K (fun x q ↦ logistic (t x q)) := by
  refine Grow.bound (M := 1) fun x q _ ↦ ?_
  rw [Real.norm_eq_abs, abs_of_pos (logistic_bounds _).1]
  exact (logistic_bounds _).2.le

theorem smooth_factors (ht : Smooth K t) :
    Smooth K (fun x q ↦ factor (t x q)) ∧ Smooth K (fun x q ↦ slope (t x q)) ∧
      Smooth K (fun x q ↦ head (t x q)) ∧ Smooth K (fun x q ↦ turn (t x q)) := by
  have hu := grow_logistic (K := K) t
  have hc : Continuous bell := by unfold bell logistic; fun_prop (disch := intros; positivity)
  have u := ht.comp deriv_logistic hc hu (hu.mul ((Grow.const (1:ℝ)).sub hu))
  have f := (Smooth.const (1 / 5:ℝ)).add ((Smooth.const (8 / 5:ℝ)).mul u)
  have s := (Smooth.const (8 / 5:ℝ)).mul (u.mul ((Smooth.const (1:ℝ)).sub u))
  have a := s.mul ((Smooth.const (1:ℝ)).sub ((Smooth.const (2:ℝ)).mul u))
  exact ⟨f, s, f.add (ht.mul s), s.add (s.add (ht.mul a))⟩

end
end Asymptotics.GKSkew.Regular
end
