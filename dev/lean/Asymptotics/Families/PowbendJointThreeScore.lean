module

public import Asymptotics.Families.PowbendJointThreeMixing
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.Independence.CharacteristicFunction
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Independent normal limits of the two critical power-bend scores

The rank score has a larger normalizing factor than the log-rank score.
The resulting characteristic functions separate up to a term bounded
by a constant times the reciprocal square root of the log sample size.

## Deviations

The proof applies the continuity theorem in the Euclidean product.
This lets us use the scalar marginal limits directly.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

local notation "Plane" => WithLp 2 (ℝ × ℝ)

private def pack (x y : ℝ) : Plane := WithLp.toLp 2 (x, y)

private def u (n k : ℕ) := (sqrt (n:ℝ))⁻¹ * logTerm k
private def v (n k : ℕ) := (criticalScale n)⁻¹ * rankTerm k
private def vec (n k : ℕ) := pack (u n k) (v n k)

private theorem cf_separation (t : Plane) (n : ℕ) :
    ‖charFun (μ.map (vec n)) t -
      charFun (μ.map (u n)) t.ofLp.1 * charFun (μ.map (v n)) t.ofLp.2‖ ≤
      (2 * |t.ofLp.1 * (sqrt (n:ℝ))⁻¹|) *
      (2 * |t.ofLp.2 * (criticalScale n)⁻¹|) * interaction := by
  rw [charFun_apply, charFun_apply_real, charFun_apply_real,
    integral_map Measurable.of_discrete.aemeasurable (by fun_prop),
    integral_map Measurable.of_discrete.aemeasurable (by fun_prop),
    integral_map Measurable.of_discrete.aemeasurable (by fun_prop)]
  simpa [phase, WithLp.prod_inner_apply, vec, pack, u, v, mul_assoc] using
    phase_separation (t.ofLp.1 * (sqrt (n:ℝ))⁻¹) (t.ofLp.2 * (criticalScale n)⁻¹)

private theorem cf_error (t : Plane) {n : ℕ} (hn : 1 < n) :
    ‖charFun (μ.map (vec n)) t ^ n -
      (charFun (μ.map (u n)) t.ofLp.1 * charFun (μ.map (v n)) t.ofLp.2) ^ n‖ ≤
      4 * |t.ofLp.1| * |t.ofLp.2| * interaction / sqrt (log (n:ℝ)) := by
  let _ := prob (valid (by norm_num : (1:ℝ) < 3) le_rfl)
  have hp : ‖charFun (μ.map (u n)) t.ofLp.1 * charFun (μ.map (v n)) t.ofLp.2‖ ≤ 1 := by
    rw [norm_mul]
    exact (mul_le_of_le_one_right (norm_nonneg _) (norm_charFun_le_one _)).trans
      (norm_charFun_le_one _)
  refine (power_separation (norm_charFun_le_one _) hp n).trans
    ((mul_le_mul_of_nonneg_left (cf_separation t n) (Nat.cast_nonneg _)).trans_eq ?_)
  have hc : (1:ℝ) < n := by exact_mod_cast hn
  have ha := sqrt_pos.mpr (zero_lt_one.trans hc)
  have hb := sqrt_pos.mpr (log_pos hc)
  rw [abs_mul, abs_mul, abs_inv, abs_inv, abs_of_pos ha, abs_of_pos (scale_pos hn), scale_eq]
  field_simp
  rw [Real.sq_sqrt (Nat.cast_nonneg n)]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P μ)

private def sumRV {E : Type*} [AddCommMonoid E] (f : ℕ → E) (n : ℕ) (ω : Ω) :=
  ∑ i : Fin n, f (sample.obs i ω)

private theorem product_cf {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    (f : ℕ → E) (n : ℕ) (t : E) :
    charFun (P.map (sumRV sample f n)) t = charFun (μ.map f) t ^ n := by
  let X (i : Fin n) := f ∘ sample.obs i
  have hm (i : Fin n) : AEMeasurable (X i) P :=
    Measurable.of_discrete.comp_aemeasurable (sample.law i).aemeasurable
  have hi : iIndepFun X P :=
    (sample.independent.precomp (g := fun i : Fin n ↦ i.val) Fin.val_injective).comp
      (fun _ ↦ f) (fun _ ↦ Measurable.of_discrete)
  have he (i : Fin n) : P.map (X i) = μ.map f :=
    (((sample.law i).identDistrib HasLaw.id).comp
      (show Measurable f from Measurable.of_discrete)).map_eq
  change charFun (P.map (fun ω ↦ ∑ i, X i ω)) t = _
  rw [hi.charFun_map_fun_sum_eq_prod hm]
  simp only [he, Finset.prod_const, Finset.card_univ, Fintype.card_fin, Pi.pow_apply]

private theorem sum_u (n : ℕ) : Singular.score sample n = sumRV sample (u n) n := by
  funext ω
  simp only [sumRV, u, logTerm, Singular.score, Singular.total, data, ← Finset.mul_sum,
    Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]

private theorem sum_v (n : ℕ) : score sample n = sumRV sample (v n) n := by
  funext ω
  simp only [sumRV, v, rankTerm, score, total, data, ← Finset.mul_sum,
    Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    div_eq_inv_mul]

private theorem pack_sum {ι : Type*} (s : Finset ι) (a b : ι → ℝ) :
    ∑ i ∈ s, pack (a i) (b i) = pack (∑ i ∈ s, a i) (∑ i ∈ s, b i) := by
  classical
  induction s using Finset.induction_on with
  | empty => simp only [Finset.sum_empty]; rfl
  | @insert i s hi ih =>
    rw [Finset.sum_insert hi, Finset.sum_insert hi, Finset.sum_insert hi, ih]
    rfl

def coupled (n : ℕ) (ω : Ω) : Plane :=
  WithLp.toLp 2 (Singular.score sample n ω, score sample n ω)

private theorem sum_vec (n : ℕ) : coupled sample n = sumRV sample (vec n) n := by
  funext ω
  simp only [coupled, sum_u, sum_v, sumRV, vec, pack_sum]
  rfl

abbrev jointLaw : Measure Param :=
  (gaussianReal 0 (Singular.I 3).toNNReal).prod (gaussianReal 0 J.toNNReal)

theorem joint_clt [IsProbabilityMeasure P] :
    TendstoInDistribution (coupled sample) atTop (WithLp.toLp 2)
      (fun _ ↦ P) jointLaw := by
  have ha := Singular.log_clt sample (by norm_num : (1:ℝ) < 3)
  have hb := score_clt sample
  have ht : Continuous (WithLp.toLp 2 : Param → Plane) := WithLp.prod_continuous_toLp 2 ℝ ℝ
  refine TendstoInDistribution.of_tendsto_charFun
    (fun n ↦ ht.measurable.comp_aemeasurable
      ((ha.forall_aemeasurable n).prodMk (hb.forall_aemeasurable n)))
    ht.measurable.aemeasurable ?_
  intro t
  rw [jointLaw, charFun_prod]
  have hm := (ha.tendsto_charFun t.ofLp.1).mul (hb.tendsto_charFun t.ofLp.2)
  rw [Measure.map_id, Measure.map_id] at hm
  have hd : Tendsto (fun n ↦ charFun (P.map (coupled sample n)) t -
      charFun (P.map (Singular.score sample n)) t.ofLp.1 *
      charFun (P.map (score sample n)) t.ofLp.2) atTop (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    refine squeeze_zero' (.of_forall fun _ ↦ norm_nonneg _) ?_
      ((tendsto_const_nhds (x := 4 * |t.ofLp.1| * |t.ofLp.2| * interaction)).div_atTop
        rootLog_top)
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    rw [sum_vec, sum_u, sum_v, product_cf, product_cf, product_cf, ← mul_pow]
    exact cf_error t hn
  have hw := hd.add hm
  rw [zero_add] at hw
  exact hw.congr fun n ↦ sub_add_cancel _ _

end
end Asymptotics.Powbend.Three
end
