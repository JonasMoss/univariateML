module

public import Asymptotics.Families.PowbendStableAtomless
public import Asymptotics.Families.PowbendJointThreeMixing
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Separation of Gaussian and stable fluctuations for the power-bend law

The mixed moment of log rank and a fractional power of rank is finite.
The power can be chosen larger than half the stable index. This
controls the accumulated interaction of the characteristic functions.
A deterministic shift in the rank statistic multiplies the interaction
by a factor of modulus one.

## Deviations

The cutoff is zero and the exponent lies strictly between one and
three. The result concerns the statistics before the estimator map.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {s : ℝ} {n : ℕ}

private def logTerm (s : ℝ) (k : ℕ) := Singular.L k - Singular.M s 0

private def logRow (s : ℝ) (n k : ℕ) := (sqrt (n : ℝ))⁻¹ * logTerm s k

private def absMean (s : ℝ) := ∫ k, |logTerm s k| ∂μ s

private def load (s : ℝ) (k : ℕ) := (|logTerm s k| + absMean s) * rank k ^ beta s

private def interaction (s : ℝ) := ∫ k, load s k ∂μ s

private theorem log_int (hs : 1 < s) : Integrable (logTerm s) (μ s) := by
  let _ := prob (valid hs le_rfl)
  exact ((Singular.log_L2 hs).integrable (by norm_num)).sub (integrable_const _)

private theorem mixed (hs : 1 < s) (hu : s < 3) : Integrable (load s) (μ s) := by
  let _ := prob (valid hs le_rfl)
  have hb := (beta_spec hs hu).2.2.1
  have hi : Integrable (fun k ↦ Singular.L k * rank k ^ beta s) (μ s) := by
    rw [← Measure.sum_smul_dirac (μ s)]
    apply integrable_sum_dirac (fun k ↦ measure_ne_top _ _)
    have he (k : ℕ) : (μ s {k}).toReal * ‖Singular.L k * rank k ^ beta s‖ =
        weight (s - beta s, 0) k * Singular.L k / Z (s, 0) := by
      change (μ s).real {k} * _ = _
      rw [Real.norm_of_nonneg (mul_nonneg (Singular.L_nonneg _)
        (rpow_nonneg (rank_pos k).le _)), rank_mass hs, ← Singular.wt_rpow]
      ring
    simp_rw [he]
    exact (Singular.sum_B (show 1 < s - beta s by linarith) le_rfl).div_const _
  have hr := moment hs hb
  have h := (hi.sub (hr.const_mul (Singular.M s 0))).abs.add (hr.const_mul (absMean s))
  refine h.congr (ae_of_all _ fun k ↦ ?_)
  simp only [Pi.add_apply, Pi.sub_apply, load, logTerm]
  rw [← sub_mul, abs_mul, abs_of_nonneg (rpow_nonneg (rank_pos k).le _), add_mul]

private theorem phase_linear (t x : ℝ) : ‖phase t x - 1‖ ≤ 2 * (|t| * |x|) := by
  rw [← abs_mul]
  exact Three.phase_diff _

private theorem phase_fractional (hs : 1 < s) (hu : s < 3) (t : ℝ) {x : ℝ} (hx : 0 < x) :
    ‖phase t x - 1‖ ≤ (2 * (|t| + 1)) * x ^ beta s := by
  rcases le_total x 1 with h|h
  · have hx' : x ≤ x ^ beta s :=
      (rpow_one x).symm.trans_le (rpow_le_rpow_of_exponent_ge hx h (beta_spec hs hu).2.1)
    refine (phase_linear t x).trans ?_
    rw [abs_of_pos hx, ← mul_assoc]
    exact mul_le_mul (by linarith) hx' hx.le (by positivity)
  · have hb : 0 ≤ beta s := by linarith [(beta_spec hs hu).2.2.2]
    refine (norm_sub_le _ _).trans ?_
    rw [phase_norm, norm_one]
    exact le_trans (by linarith [abs_nonneg t] : (1 : ℝ) + 1 ≤ 2 * (|t| + 1))
      (le_mul_of_one_le_right (by positivity) (one_le_rpow h hb))

private def A (a : ℝ) (n : ℕ) := 2 * |a| * (sqrt (n : ℝ))⁻¹
private def B (s b : ℝ) (n : ℕ) := 2 * (|b| + 1) / scale s n ^ beta s

private theorem phase_log (s a : ℝ) (n k : ℕ) :
    ‖phase a (logRow s n k) - 1‖ ≤ A a n * |logTerm s k| := by
  refine (phase_linear _ _).trans_eq ?_
  rw [logRow, abs_mul, abs_inv, abs_of_nonneg (sqrt_nonneg _), A]
  ring

private theorem phase_rank (hs : 1 < s) (hu : s < 3) (hn : 0 < n) (b : ℝ) (k : ℕ) :
    ‖phase b (row s n k) - phase b (-baseline s n)‖ ≤ B s b n * rank k ^ beta s := by
  rw [row, phase_sub, ← mul_sub_one, norm_mul, phase_norm, one_mul]
  refine (phase_fractional hs hu b (scaled_pos s hn k)).trans_eq ?_
  rw [scaled, div_rpow (rank_pos k).le (scale_pos s hn).le, B]
  ring

private theorem phase_any (hs : 1 < s) (a : ℝ) (f : ℕ → ℝ) :
    Integrable (fun k ↦ phase a (f k)) (μ s) := by
  let _ := prob (valid hs le_rfl)
  exact (integrable_const (1 : ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun _ ↦ (phase_norm _ _).le)

private theorem phase_mean (hs : 1 < s) (a : ℝ) (n k : ℕ) :
    ‖phase a (logRow s n k) - (∫ j, phase a (logRow s n j) ∂μ s)‖ ≤
      A a n * (|logTerm s k| + absMean s) := by
  let _ := prob (valid hs le_rfl)
  have hh : ‖∫ j, phase a (logRow s n j) - 1 ∂μ s‖ ≤
      ∫ j, A a n * |logTerm s j| ∂μ s :=
    norm_integral_le_of_norm_le ((log_int hs).abs.const_mul _) (ae_of_all _ (phase_log s a n))
  rw [integral_sub (phase_any hs _ _) (integrable_const _), integral_const, probReal_univ,
    one_smul, integral_const_mul] at hh
  rw [mul_add]
  refine (norm_sub_le_norm_sub_add_norm_sub _ 1 _).trans (add_le_add (phase_log _ _ _ _) ?_)
  rw [norm_sub_rev]
  exact hh

private theorem separation (hs : 1 < s) (hu : s < 3) (hn : 0 < n) (a b : ℝ) :
    ‖(∫ k, phase a (logRow s n k) * phase b (row s n k) ∂μ s) -
      (∫ k, phase a (logRow s n k) ∂μ s) * (∫ k, phase b (row s n k) ∂μ s)‖ ≤
        A a n * B s b n * interaction s := by
  let _ := prob (valid hs le_rfl)
  let F (k : ℕ) := phase a (logRow s n k)
  let G (k : ℕ) := phase b (row s n k)
  let m := ∫ k, F k ∂μ s
  let c := phase b (-baseline s n)
  have hf : Integrable F (μ s) := phase_any hs _ _
  have hg : Integrable G (μ s) := phase_any hs _ _
  have hfg : Integrable (fun k ↦ F k * G k) (μ s) := by
    refine (integrable_const (1 : ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ ?_)
    simp only [F, G, norm_mul, phase_norm, one_mul, le_refl]
  have hi : ‖∫ k, F k * G k - F k * c - m * G k + m * c ∂μ s‖ ≤
      ∫ k, (A a n * B s b n) * load s k ∂μ s := by
    refine norm_integral_le_of_norm_le ((mixed hs hu).const_mul _) (ae_of_all _ fun k ↦ ?_)
    rw [show F k * G k - F k * c - m * G k + m * c = (F k - m) * (G k - c) by ring,
      norm_mul]
    have h1 := phase_mean hs a n k
    refine (mul_le_mul h1 (phase_rank hs hu hn b k) (norm_nonneg _)
      ((norm_nonneg _).trans h1)).trans_eq ?_
    unfold load
    ring
  have hd : Integrable (fun k ↦ F k * G k - F k * c) (μ s) := hfg.sub (hf.mul_const c)
  have he : Integrable (fun k ↦ F k * G k - F k * c - m * G k) (μ s) :=
    hd.sub (hg.const_mul m)
  rw [integral_add he (integrable_const _),
    integral_sub hd (hg.const_mul m), integral_sub hfg (hf.mul_const c),
    integral_mul_const, integral_const_mul, integral_const, probReal_univ, one_smul,
    integral_const_mul] at hi
  change ‖(∫ k, F k * G k ∂μ s) - m * (∫ k, G k ∂μ s)‖ ≤ _
  unfold m at *
  refine le_trans (le_of_eq ?_) hi
  congr 1
  ring

private theorem rate (hs : 1 < s) (hu : s < 3) :
    Tendsto (fun n : ℕ ↦ sqrt (n : ℝ) / scale s n ^ beta s) atTop (𝓝 0) := by
  have hp : 0 < 2 * beta s - (s - 1) := sub_pos.mpr (beta_spec hs hu).2.2.2
  have ht := (tendsto_const_nhds (x := (1 : ℝ))).div_atTop
    ((tendsto_rpow_atTop hp).comp (scale_limit hs))
  apply (show Tendsto (fun n : ℕ ↦ sqrt (1 / scale s n ^ (2 * beta s - (s-1))))
      atTop (𝓝 0) from by simpa using ht.sqrt).congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  rw [rpow_sub (scale_pos _ hn), scale_pow hs, mul_comm 2,
    rpow_mul (scale_pos _ hn).le, rpow_ofNat, one_div_div, Real.sqrt_div (by positivity),
    sqrt_sq (rpow_nonneg (scale_pos _ hn).le _)]


local notation "Plane" => WithLp 2 (ℝ × ℝ)

private def pack (x y : ℝ) : Plane := WithLp.toLp 2 (x, y)

private def vec (s : ℝ) (n k : ℕ) := pack (logRow s n k) (row s n k)

private theorem cf_separation (hs : 1 < s) (hu : s < 3) (hn : 0 < n) (t : Plane) :
    ‖charFun ((μ s).map (vec s n)) t -
      charFun ((μ s).map (logRow s n)) t.ofLp.1 * charFun ((μ s).map (row s n)) t.ofLp.2‖ ≤
      A t.ofLp.1 n * B s t.ofLp.2 n * interaction s := by
  rw [charFun_apply, charFun_apply_real, charFun_apply_real,
    integral_map Measurable.of_discrete.aemeasurable (by fun_prop),
    integral_map Measurable.of_discrete.aemeasurable (by fun_prop),
    integral_map Measurable.of_discrete.aemeasurable (by fun_prop)]
  simpa [phase, WithLp.prod_inner_apply, vec, pack, add_mul, Complex.exp_add] using
    separation hs hu hn t.ofLp.1 t.ofLp.2

private theorem cf_error (hs : 1 < s) (hu : s < 3) (hn : 0 < n) (t : Plane) :
    ‖charFun ((μ s).map (vec s n)) t ^ n -
      (charFun ((μ s).map (logRow s n)) t.ofLp.1 * charFun ((μ s).map (row s n)) t.ofLp.2) ^ n‖ ≤
      sqrt (n : ℝ) / scale s n ^ beta s *
        (4 * |t.ofLp.1| * (|t.ofLp.2| + 1) * interaction s) := by
  let _ := prob (valid hs le_rfl)
  have hp : ‖charFun ((μ s).map (logRow s n)) t.ofLp.1 *
      charFun ((μ s).map (row s n)) t.ofLp.2‖ ≤ 1 := by
    rw [norm_mul]
    exact (mul_le_of_le_one_right (norm_nonneg _) (norm_charFun_le_one _)).trans
      (norm_charFun_le_one _)
  refine (Three.power_separation (norm_charFun_le_one _) hp n).trans
    ((mul_le_mul_of_nonneg_left (cf_separation hs hu hn t) (Nat.cast_nonneg _)).trans_eq ?_)
  have ha : 0 < sqrt (n : ℝ) := by positivity
  have hb := rpow_pos_of_pos (scale_pos s hn) (beta s)
  unfold A B
  field_simp
  rw [Real.sq_sqrt (Nat.cast_nonneg n)]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (μ s))

private def sumRV {E : Type*} [AddCommMonoid E] (f : ℕ → E) (n : ℕ) (ω : Ω) :=
  ∑ i : Fin n, f (sample.obs i ω)

private theorem product_cf {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    (f : ℕ → E) (n : ℕ) (t : E) :
    charFun (P.map (sumRV sample f n)) t = charFun ((μ s).map f) t ^ n := by
  let X (i : Fin n) := f ∘ sample.obs i
  have hm (i : Fin n) : AEMeasurable (X i) P :=
    Measurable.of_discrete.comp_aemeasurable (sample.law i).aemeasurable
  have hi : iIndepFun X P :=
    (sample.independent.precomp (g := fun i : Fin n ↦ i.val) Fin.val_injective).comp
      (fun _ ↦ f) (fun _ ↦ Measurable.of_discrete)
  have he (i : Fin n) : P.map (X i) = (μ s).map f :=
    (((sample.law i).identDistrib HasLaw.id).comp
      (show Measurable f from Measurable.of_discrete)).map_eq
  change charFun (P.map (fun ω ↦ ∑ i, X i ω)) t = _
  rw [hi.charFun_map_fun_sum_eq_prod hm]
  simp only [he, Finset.prod_const, Finset.card_univ, Fintype.card_fin, Pi.pow_apply]

private theorem sum_u (n : ℕ) : Singular.score sample n = sumRV sample (logRow s n) n := by
  funext ω
  simp only [sumRV, logRow, logTerm, Singular.score, Singular.total, data, ← Finset.mul_sum,
    Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]

private theorem sum_v (n : ℕ) : fluctuation sample n = sumRV sample (row s n) n := by
  funext ω
  rw [fluctuation, ← Fin.sum_univ_eq_sum_range]
  rfl

private theorem pack_sum {ι : Type*} (s : Finset ι) (a b : ι → ℝ) :
    ∑ i ∈ s, pack (a i) (b i) = pack (∑ i ∈ s, a i) (∑ i ∈ s, b i) := by
  classical
  induction s using Finset.induction_on with
  | empty => simp only [Finset.sum_empty]; rfl
  | @insert i s hi ih =>
    rw [Finset.sum_insert hi, Finset.sum_insert hi, Finset.sum_insert hi, ih]
    rfl

private def coupled (n : ℕ) (ω : Ω) : Plane :=
  WithLp.toLp 2 (Singular.score sample n ω, fluctuation sample n ω)

private theorem sum_vec (n : ℕ) : coupled sample n = sumRV sample (vec s n) n := by
  funext ω
  simp only [coupled, sum_u, sum_v, sumRV, vec, pack_sum]
  rfl

private abbrev pairLaw (s : ℝ) (Q : Measure ℝ) : Measure Param :=
  (gaussianReal 0 (Singular.I s).toNNReal).prod Q

variable [IsProbabilityMeasure P]

private theorem joint_clt (hs : 1 < s) (hu : s < 3)
    {Q : Measure ℝ} [IsProbabilityMeasure Q] (hQ : charFun Q = characteristic s) :
    TendstoInDistribution (coupled sample) atTop (WithLp.toLp 2)
      (fun _ ↦ P) (pairLaw s Q) := by
  have ha := Singular.log_clt sample hs
  have hb := fluctuation_limit sample hs hu hQ
  have ht : Continuous (WithLp.toLp 2 : Param → Plane) := WithLp.prod_continuous_toLp 2 ℝ ℝ
  refine TendstoInDistribution.of_tendsto_charFun
    (fun n ↦ ht.measurable.comp_aemeasurable
      ((ha.forall_aemeasurable n).prodMk (hb.forall_aemeasurable n)))
    ht.measurable.aemeasurable ?_
  intro t
  rw [pairLaw, charFun_prod]
  have hm := (ha.tendsto_charFun t.ofLp.1).mul (hb.tendsto_charFun t.ofLp.2)
  rw [Measure.map_id, Measure.map_id] at hm
  have hd : Tendsto (fun n ↦ charFun (P.map (coupled sample n)) t -
      charFun (P.map (Singular.score sample n)) t.ofLp.1 *
      charFun (P.map (fluctuation sample n)) t.ofLp.2) atTop (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    have hr := (rate hs hu).mul_const (4 * |t.ofLp.1| * (|t.ofLp.2| + 1) * interaction s)
    rw [zero_mul] at hr
    refine squeeze_zero' (.of_forall fun _ ↦ norm_nonneg _) ?_ hr
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [sum_vec, sum_u, sum_v, product_cf, product_cf, product_cf, ← mul_pow]
    exact cf_error hs hu hn t
  have hw := hd.add hm
  rw [zero_add] at hw
  exact hw.congr fun n ↦ sub_add_cancel _ _

/-- The log-rank normal limit and the compensated rank limit are independent. -/
theorem pair_limit (hs : 1 < s) (hu : s < 3)
    {Q : Measure ℝ} [IsProbabilityMeasure Q] (hQ : charFun Q = characteristic s) :
    TendstoInDistribution (fun n ω ↦ (Singular.score sample n ω, fluctuation sample n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 (Singular.I s).toNNReal).prod Q) :=
  (joint_clt sample hs hu hQ).continuous_comp (WithLp.prod_continuous_ofLp 2 ℝ ℝ)

/-- Joint limit with existence and atomlessness of the rank law included. -/
theorem exists_pair (hs : 1 < s) (hu : s < 3) :
    ∃ Q : Measure ℝ, ∃ _ : IsProbabilityMeasure Q,
      NullSingletonClass Q ∧ charFun Q = characteristic s ∧
      TendstoInDistribution (fun n ω ↦ (Singular.score sample n ω, fluctuation sample n ω))
        atTop id (fun _ ↦ P) ((gaussianReal 0 (Singular.I s).toNNReal).prod Q) := by
  obtain ⟨Q, hq, hQ⟩ := exists_measure hs hu sample
  exact ⟨Q, hq, atomless hs hu hQ, hQ, pair_limit sample hs hu hQ⟩

end
end Asymptotics.Powbend.Stable
end
