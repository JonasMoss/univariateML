module

public import Asymptotics.Families.Disc2HyperPoissonZero
public import Asymptotics.Families.Disc2BNBinomPoissonFit
import all Asymptotics.Families.Disc2BNBinomPoissonZero
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Disc2HyperPoissonPoly
open Disc2BNBinomPoissonZero (cellPoly zeroPoly stepPoly)
open Disc2BNBinomPoissonFit (productCoeff cellPoly_split product_difference)
open Face.NBinom (jointQuadratic truth logDensity score)

noncomputable def env (μ : ℝ) (k : ℕ) :=
  2*k/μ^3+1/2+μ^2+μ+1/3+(μ+1)^2/2+(μ+1)+(k:ℝ)^2/2

theorem env_integrable (μ : ℝ) : Integrable (env μ) (poissonMeasure μ.toNNReal) := by
  have H := Face.NBinom.poly_integrable μ.toNNReal 0 0 (1/2) (2/μ^3)
    (1/2+μ^2+μ+1/3+(μ+1)^2/2+(μ+1))
  convert H using 1
  ext k; unfold env; ring

theorem factorial_log (k : ℕ) : ∑ j∈Finset.range k, log ((j:ℝ)+1)=log (k.factorial:ℝ) := by
  induction k with
  | zero => simp
  | succ k ih =>
    rw [Finset.sum_range_succ,ih,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ,
      log_mul (by positivity : (k:ℝ)+1≠0) (by positivity : (k.factorial:ℝ)≠0)]
    ring

theorem cell_identity (μ δ τ w : ℝ) (hμ : 0<μ) (k : ℕ) :
    cellPoly (μ+δ) τ w k-logDensity k (truth μ)-
      jointQuadratic k μ (δ+μ^2*τ) τ-
      (2*μ*δ*τ+μ^3*τ^2)*((k:ℝ)-μ)/μ-w*productCoeff μ k =
      (k:ℝ)*(log (μ+δ)-log μ-δ/μ+δ^2/(2*μ^2))-
      τ*δ^2/2-τ^2*(μ^2*δ+μ*δ^2+δ^3/3)+w*(productCoeff (μ+δ) k-productCoeff μ k) := by
  rw [cellPoly_split]
  unfold cellPoly zeroPoly stepPoly jointQuadratic logDensity truth
  simp only [Matrix.cons_val_zero, Matrix.cons_val_one, WithLp.ofLp_toLp, ite_true, mul_zero,
    sub_zero,add_zero,Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.sum_mul,← Finset.sum_div,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul, factorial_log]
  rw [Face.NBinom.sum_counts]
  field_simp [hμ.ne']
  ring

/-- The normalized polynomial has the signed Poisson information of the
NB corner after a linear shear. The additional quadratic terms have
centered coefficients, so no artificial dispersion information is introduced. -/
theorem polynomial_remainder {μ δ τ w R : ℝ} (hμ : 0<μ) (hR : 0≤R)
    (hR1 : R≤1) (hRμ : R≤μ/2) (hd : |δ|≤R) (ht : |τ|≤R)
    (hw : 0≤w) (hwR : w≤R^2) (k : ℕ) :
    |cellPoly (μ+δ) τ w k-logDensity k (truth μ)-
      jointQuadratic k μ (δ+μ^2*τ) τ-
      (2*μ*δ*τ+μ^3*τ^2)*((k:ℝ)-μ)/μ-w*productCoeff μ k|≤R^3*env μ k := by
  rw [cell_identity μ δ τ w hμ k]
  let A := (k:ℝ)*(log (μ+δ)-log μ-δ/μ+δ^2/(2*μ^2))
  let B := τ*δ^2/2
  let C := τ^2*(μ^2*δ+μ*δ^2+δ^3/3)
  let D := w*(productCoeff (μ+δ) k-productCoeff μ k)
  have hpos : 0<μ+δ := by linarith [(abs_le.mp hd).1]
  have hM : μ+δ≤μ+1 := by linarith [(abs_le.mp hd).2]
  have hδ2 : |δ|^2≤R := (pow_le_pow_left₀ (abs_nonneg _) hd 2).trans (by nlinarith [mul_nonneg hR (sub_nonneg.mpr hR1)])
  have hδ3 : |δ|^3≤R := by
    calc
      _≤R^3 := pow_le_pow_left₀ (abs_nonneg _) hd 3
      _=R^2*R := by ring
      _≤R := by nlinarith [mul_nonneg (sq_nonneg R) (sub_nonneg.mpr hR1),mul_nonneg hR (sub_nonneg.mpr hR1)]
  have hA : |A|≤R^3*(2*k/μ^3) := by
    unfold A
    rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg k)]
    calc
      _≤(k:ℝ)*(2*|δ|^3/μ^3) := mul_le_mul_of_nonneg_left (Face.NBinom.mean_log_remainder hμ (hd.trans hRμ)) (Nat.cast_nonneg k)
      _≤(k:ℝ)*(2*R^3/μ^3) := by gcongr
      _=_ := by ring
  have hB : |B|≤R^3/2 := by
    unfold B
    rw [abs_div,abs_mul,abs_pow,abs_of_pos (by norm_num : (0:ℝ)<2)]
    calc
      _≤R*R^2/2 := by gcongr
      _=_ := by ring
  have hC : |C|≤R^3*(μ^2+μ+1/3) := by
    unfold C
    rw [abs_mul,abs_pow]
    calc
      _≤|τ|^2*(|μ^2*δ|+|μ*δ^2|+|δ^3/3|) := by
        apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
        exact (abs_add_le _ _).trans (add_le_add (abs_add_le _ _) le_rfl)
      _≤R^2*(μ^2*R+μ*R+R/3) := by
        simp only [abs_mul,abs_pow,abs_of_pos hμ,abs_div,abs_of_pos (by norm_num : (0:ℝ)<3)]
        gcongr
      _=_ := by ring
  have hD : |D|≤R^3*((μ+1)^2/2+(μ+1)+(k:ℝ)^2/2) := by
    unfold D
    rw [abs_mul,abs_of_nonneg hw]
    calc
      _≤w*(|μ+δ-μ| *((μ+1)^2/2+(μ+1)+(k:ℝ)^2/2)) :=
        mul_le_mul_of_nonneg_left (product_difference hpos hμ hM (by linarith) k) hw
      _≤R^2*(R*((μ+1)^2/2+(μ+1)+(k:ℝ)^2/2)) := by
        rw [add_sub_cancel_left]
        gcongr
      _=_ := by ring
  change |A-B-C+D| ≤ _
  have H := (abs_add_le (A-B-C) D).trans
    (add_le_add ((abs_sub _ _).trans (add_le_add (abs_sub _ _) le_rfl)) le_rfl)
  unfold env
  linarith only [H,hA,hB,hC,hD]

#print axioms polynomial_remainder
end Asymptotics.Disc2HyperPoissonPoly
end
