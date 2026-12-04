module

public import Asymptotics.Families.WeibullClanLaw
public import UnivariateML.Family.PGWEnvelope
public import UnivariateML.Family.EVExpWeibull

set_option linter.style.header false

public section

open Set Filter Topology Real

namespace Asymptotics.WeibullClan

/-- The PGW threshold-face profile on log data has a simple upper envelope
in terms of mean distance to the threshold. The envelope does not require
optimizing, or even bounding, the remaining shape product. -/
theorem pgw_threshold_mean_upper {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {s k : ℝ} (hk : 0 < k) (hs : ∀ i, s ≤ y i)
    (hD : 0 < ∑ i, (y i-s)) :
    UnivariateML.PGWEnvelope.thresholdProduct y s k ≤
      -(n:ℝ)*Real.log ((∑ i, (y i-s))/n) := by
  have hnR : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  let D := (∑ i, (y i-s))/n
  have hDp : 0 < D := div_pos hD hnR
  have hl (u : ℝ) (hu : 0 ≤ u) : UnivariateML.PGWEnvelope.loss u ≤ 1-u := by
    unfold UnivariateML.PGWEnvelope.loss
    have he := quadratic_le_exp_of_nonneg hu
    nlinarith [sq_nonneg (u-1)]
  have hsum := Finset.sum_le_sum (fun i (_ : i ∈ (Finset.univ : Finset (Fin n))) ↦
    add_le_add_right (hl (k*(y i-s)) (mul_nonneg hk.le (sub_nonneg.mpr (hs i)))) (Real.log k))
  change UnivariateML.PGWEnvelope.thresholdProduct y s k ≤ _ at hsum
  rw [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,nsmul_eq_mul,← Finset.mul_sum] at hsum
  have hlog := Real.log_le_sub_one_of_pos (mul_pos hk hDp)
  rw [Real.log_mul hk.ne' hDp.ne'] at hlog
  have he : (n:ℝ)*D=∑ i, (y i-s) := by unfold D; field_simp
  change UnivariateML.PGWEnvelope.thresholdProduct y s k ≤ -(n:ℝ)*Real.log D
  have hm := mul_le_mul_of_nonneg_left hlog hnR.le
  nlinarith only [hsum,hm,congrArg (fun z : ℝ ↦ k*z) he]

/-- The same upper bound for every lower threshold, using the sample-minimum
mean distance. This also bounds the contact trace since its correction
is nonpositive. -/
theorem pgw_threshold_uniform_upper {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {s m k : ℝ} (hk : 0 < k) (hs : s ≤ m) (hm : ∀ i, m ≤ y i)
    (hD : 0 < ∑ i, (y i-m)) :
    UnivariateML.PGWEnvelope.thresholdProduct y s k ≤
      -(n:ℝ)*Real.log ((∑ i, (y i-m))/n) := by
  have he : (∑ i, (y i-m)) ≤ ∑ i, (y i-s) :=
    Finset.sum_le_sum fun i _ ↦ sub_le_sub_left hs _
  apply (pgw_threshold_mean_upper hn y hk (fun i ↦ hs.trans (hm i)) (hD.trans_le he)).trans
  apply mul_le_mul_of_nonpos_left _ (neg_nonpos.mpr (Nat.cast_nonneg n))
  exact Real.log_le_log (div_pos hD (Nat.cast_pos.mpr hn))
    (div_le_div_of_nonneg_right he (Nat.cast_nonneg _))

/-- The optimized ExpWeibull power face is exactly a mean-distance
expression in the upper endpoint. -/
theorem expweibull_power_mean_eq {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {m : ℝ} (_hD : 0 < ∑ i, (m-y i)) :
    UnivariateML.EVExpWeibull.powerValue y m =
      -(n:ℝ)*(Real.log ((∑ i, (m-y i))/n)+1) := by
  unfold UnivariateML.EVExpWeibull.powerValue
  have hnR : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  rw [show (n:ℝ)/(∑ i, (m-y i)) = ((∑ i, (m-y i))/n)⁻¹ by rw [inv_div],
    Real.log_inv]
  ring

end Asymptotics.WeibullClan

end
