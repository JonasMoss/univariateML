module

public import Asymptotics.Families.GedPhysicalClosure
import all UnivariateML.Family.TwoPieceGED
import all UnivariateML.Family.Ged

set_option linter.style.header false

/-! # The symmetric slice is the GED likelihood in reported units

The total kernel width is twice the GED kernel scale. The closed score
at skew fraction one half therefore recovers the ordinary GED score in
mean and standard deviation, with no observation-dependent constant.

## Deviations

The fitted shape is at least one. The ordinary class below has free
mean and scale. The score identity also holds when the mean is fixed.
-/

@[expose] public section

open Real Set
namespace Asymptotics.GedPhysical
open Twopiece3SgedUniformChart
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)
open UnivariateML.TwoPieceGED (kernelLogLik kernelLogLik_eq sdFactor_pos)

variable {n : ℕ} {x : Fin n → ℝ} {v b : ℝ} {p : Param}

theorem symmetric (x : Fin n → ℝ) (m : ℝ) (hv : 0 < v) (hb : 0 < b) :
    freeShapeLogLik x (1/2) v m b = kernelLogLik v x m (b/2) := by
  have hd (y : ℝ) : distance (1/2) y = 2*|y| := by
    rcases le_total y 0 with h|h
    · rw [distance,max_eq_left (by linarith),max_eq_right h,abs_of_nonpos h]
      ring
    · rw [distance,max_eq_right (by linarith),max_eq_left h,abs_of_nonneg h]
      ring
  have hg : 0 < Gamma (1+1/v) := Gamma_pos_of_pos (by positivity)
  rw [as_ged_eq x hv (by constructor <;> norm_num) hb,kernelLogLik,kernelLogLik,
    show 2*(b/2) = b by ring,mul_assoc,log_mul two_ne_zero (mul_pos hb hg).ne']
  have he (i : Fin n) : |distance (1/2) (x i-m)-0| / b = |x i-m| / (b/2) := by
    rw [sub_zero,hd,abs_of_nonneg (by positivity : 0 ≤ 2*|x i-m|)]
    ring
  simp_rw [he]
  ring

theorem symmetric_sd (hv : 0 < v) (b : ℝ) :
    b * sqrt (varianceExt (1/v) (1/2)) = b/2 * UnivariateML.Ged.sdFactor v := by
  have h : varianceExt (1/v) (1/2) = (Gamma (3/v) / Gamma (1/v)) / 2^2 := by
    rw [varianceExt_eq hv,SgedRegular.varianceFactor,SgedRegular.secondMoment]
    ring
  rw [h, Real.sqrt_div' _ (by norm_num),sqrt_sq (by norm_num : (0:ℝ) ≤ 2)]
  unfold UnivariateML.Ged.sdFactor
  ring

theorem ged_score {held : Bool} (hp : p ∈ domain held) (ht : 0 < p.2) (x : Fin n → ℝ) :
    score (1/2) x p = UnivariateML.Ged.logLik (1/p.2) x
      (p.1.1, breadth p * sqrt (varianceExt p.2 (1/2))) := by
  have hv := one_div_pos.mpr ht
  have hb := breadth_pos hp
  have he : join (1/2) p = p.1.1 := by rw [join_eq _ hp]; ring
  have hs := symmetric_sd hv (breadth p)
  rw [show 1 / (1 / p.2) = p.2 by simp] at hs
  rw [score,ite_eq_left ht,he,symmetric x _ hv hb,kernelLogLik_eq hv (by positivity),hs]

theorem ged_ordinary (x : Fin n → ℝ) :
    ordinary (1/2) false x =
      {y | ∃ v m s : ℝ, 1 ≤ v ∧ 0 < s ∧ y = UnivariateML.Ged.logLik v x (m,s)} := by
  ext y
  constructor
  · rintro ⟨v,m,b,hv,hb,_,rfl⟩
    have h := zero_lt_one.trans_le hv
    exact ⟨v,m,_,hv,mul_pos (div_pos hb two_pos) (sdFactor_pos h),
      (symmetric x m h hb).trans (kernelLogLik_eq h (by positivity) _ _)⟩
  · rintro ⟨v,m,s,hv,hs,rfl⟩
    have h := zero_lt_one.trans_le hv
    have hg := sdFactor_pos h
    have hb : 0 < 2*s / UnivariateML.Ged.sdFactor v := by positivity
    refine ⟨v,m,_,hv,hb,by simp,?_⟩
    rw [symmetric x m h hb,kernelLogLik_eq h (by positivity)]
    congr 2
    field_simp

theorem ged_optimal_value (hw : win (1 / 2) false x p) :
    IsLUB {y | ∃ v m s : ℝ, 1 ≤ v ∧ 0 < s ∧ y = UnivariateML.Ged.logLik v x (m,s)}
      (score (1 / 2) x p) := by
  rw [← ged_ordinary]
  exact optimal_value (by constructor <;> norm_num) hw

end Asymptotics.GedPhysical
