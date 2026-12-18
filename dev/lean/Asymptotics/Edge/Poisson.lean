module

public import Asymptotics.Threshold.Extreme
public import Mathlib.Probability.Distributions.Poisson.PoissonLimitThm
public import Mathlib.Probability.Independence.InfinitePi
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Data.Fintype.Perm
public import Mathlib.Probability.Moments.Variance
import Mathlib.Analysis.PSeries
import Mathlib.Analysis.Normed.Group.FunctionSeries
import Mathlib.MeasureTheory.Integral.Bochner.ContinuousLinearMap
import Mathlib.MeasureTheory.Integral.Indicator
import Mathlib.MeasureTheory.Function.Floor

set_option linter.style.header false

/-! # The canonical Poisson edge limit

Family-free objects behind every fractional power edge with exponent α:
the canonical power distance law, the marked Poisson process on integer
boxes with intensity α y^(α-1) dy, its compensated score, the unique
feasible score root, the limit log-likelihood, and the rare-box count limit
for iid samples. Names stay in `Asymptotics.Endpoint` for continuity with
`Endpoint.PowerBeta`, where they were first proved.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint

/-- Distance from the true upper edge has density `α d^(α-1)` on (0,1). -/
theorem power_tail_integral {α s : ℝ} (hα : 0 < α) :
    (∫ d in 0..s, α * d ^ (α - 1)) = s ^ α := by
  rw [intervalIntegral.integral_const_mul, integral_rpow (Or.inl (by linarith)),
    sub_add_cancel, Real.zero_rpow hα.ne', sub_zero]
  field_simp

/-- The integral controlling the compensated score variance at the far edge. -/
theorem inverse_square_tail_bound {α M R : ℝ} (hα : α < 2)
    (hM : 0 < M) (hR : M ≤ R) :
    (∫ y in M..R, y ^ (α - 3)) ≤ M ^ (α - 2) / (2 - α) := by
  rw [integral_rpow (Or.inr ⟨by linarith, by
    rw [uIcc_of_le hR]
    exact fun h ↦ (not_le_of_gt hM) h.1⟩)]
  have he : α - 3 + 1 = α - 2 := by ring
  rw [he]
  rw [div_le_iff_of_neg (show α - 2 < 0 by linarith)]
  have hz : 0 ≤ R ^ (α - 2) := Real.rpow_nonneg (hM.le.trans hR) _
  have hd : M ^ (α - 2) / (2 - α) * (α - 2) = -(M ^ (α - 2)) := by
    field_simp
    ring
  rw [hd]
  linarith

/-- Finite-box pgf asymptotics, for arbitrary fixed real pgf arguments.
The input is the vector of scaled cell masses. -/
theorem rare_box_pgf {J : Type*} [Fintype J] (p : ℕ → J → ℝ)
    (m z : J → ℝ)
    (h : ∀ j, Tendsto (fun n : ℕ ↦ (n : ℝ) * p n j) atTop (𝓝 (m j))) :
    Tendsto (fun n : ℕ ↦ (1 + ∑ j, p n j * (z j - 1)) ^ n)
      atTop (𝓝 (Real.exp (∑ j, m j * (z j - 1)))) := by
  apply Real.tendsto_one_add_pow_exp_of_tendsto
  simpa only [Finset.mul_sum, mul_assoc] using
    (tendsto_finsetSum Finset.univ fun j _ ↦ (h j).mul_const (z j - 1))

/-- Coefficient limit for the multinomial mass function. The factorial
coefficient is written using the binomial coefficient for the total count.
This is a statement about the mass expression, independently of its iid
count interpretation. -/
theorem rare_box_mass_limit {J : Type*} [Fintype J] (p : ℕ → J → ℝ)
    (m : J → ℝ) (k : J → ℕ)
    (h : ∀ j, Tendsto (fun n : ℕ ↦ (n : ℝ) * p n j) atTop (𝓝 (m j))) :
    Tendsto (fun n : ℕ ↦
      (n.choose (∑ j, k j) : ℝ) * ((∑ j, k j).factorial : ℝ) *
        (∏ j, (p n j) ^ (k j) / ((k j).factorial : ℝ)) *
        (1 - ∑ j, p n j) ^ (n - ∑ j, k j))
      atTop (𝓝 (Real.exp (-∑ j, m j) * ∏ j, (m j) ^ (k j) / ((k j).factorial : ℝ))) := by
  let K := ∑ j, k j
  have h1 : Tendsto (fun n : ℕ ↦ (n : ℝ) * (1 / (n : ℝ))) atTop (𝓝 1) := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
  have hc := (ProbabilityTheory.tendsto_choose_mul_pow_atTop K h1).mul_const
    (K.factorial : ℝ)
  have hK : (K.factorial : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.factorial_ne_zero K)
  simp only [one_pow, div_mul_cancel₀ _ hK] at hc
  have hp := tendsto_finsetProd Finset.univ
    (fun j _ ↦ ((h j).pow (k j)).div_const ((k j).factorial : ℝ))
  have hm : Tendsto (fun n : ℕ ↦ (n : ℝ) * ∑ j, p n j) atTop (𝓝 (∑ j, m j)) := by
    simpa only [Finset.mul_sum] using tendsto_finsetSum Finset.univ (fun j _ ↦ h j)
  have hq := ProbabilityTheory.tendsto_zero_of_tendsto_mul_atTop hm
  have ht := Real.tendsto_one_add_pow_exp_of_tendsto
    (show Tendsto (fun n : ℕ ↦ (n : ℝ) * -(∑ j, p n j)) atTop (𝓝 (-∑ j, m j)) by
      simpa only [mul_neg] using hm.neg)
  have ht' : Tendsto (fun n : ℕ ↦ (1 - ∑ j, p n j) ^ (n - K))
      atTop (𝓝 (Real.exp (-∑ j, m j))) := by
    have he : (fun n : ℕ ↦ (1 - ∑ j, p n j) ^ (n - K)) =ᶠ[atTop]
        fun n ↦ (1 - ∑ j, p n j) ^ n * ((1 - ∑ j, p n j) ^ K)⁻¹ := by
      filter_upwards [eventually_ge_atTop K,
        hq.eventually (Iio_mem_nhds (show (0 : ℝ) < 1 by norm_num))]
        with n hn hsmall
      rw [pow_sub₀ _ (sub_pos.mpr hsmall).ne' hn]
    have hbase : Tendsto (fun n : ℕ ↦ 1 - ∑ j, p n j) atTop (𝓝 1) := by
      simpa using tendsto_const_nhds.sub hq
    have hpow := (hbase.pow K).inv₀ (by simp)
    simpa [sub_eq_add_neg] using (ht.mul hpow).congr' he.symm
  have hall := (hc.mul hp).mul ht'
  rw [one_mul, mul_comm] at hall
  refine hall.congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hn' : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr hn.ne'
  have he : (∏ j, ((n : ℝ) * p n j) ^ k j / (k j).factorial) =
      (n : ℝ) ^ K * (∏ j, p n j ^ k j / (k j).factorial) := by
    simp_rw [mul_pow, mul_div_assoc, Finset.prod_mul_distrib]
    rw [Finset.prod_pow_eq_pow_sum]
  rw [he]
  change (n.choose K : ℝ) * (1 / (n : ℝ)) ^ K * K.factorial *
      ((n : ℝ) ^ K * (∏ j, p n j ^ k j / (k j).factorial)) *
      (1 - ∑ j, p n j) ^ (n - K) = _
  rw [div_pow, one_pow]
  field_simp [pow_ne_zero K hn']
  ring

/-- A generic transfer using all strict upper tails; the model-specific
probabilistic work is precisely convergence of the crossing probabilities. -/
theorem crossing_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (T : ℕ → Ω → ℝ) (hT : ∀ n, AEMeasurable (T n) P)
    (E : ℕ → ℝ → Set Ω)
    (he : ∀ n a, T n ⁻¹' Ioi a = E n a)
    (h : ∀ a, Tendsto (fun n ↦ P.real (E n a)) atTop (𝓝 (Q.real (Ioi a)))) :
    TendstoInDistribution T atTop id (fun _ ↦ P) Q :=
  Threshold.distribution_of_tails hT (by simpa only [he] using h)

/-- Truth-distance law, via an exponential of rate α. -/
@[expose] noncomputable def distanceLaw (α : ℝ) : Measure ℝ :=
  (expMeasure α).map (fun t ↦ Real.exp (-t))

theorem distanceLaw_probability {α : ℝ} (hα : 0 < α) :
    IsProbabilityMeasure (distanceLaw α) := by
  let := isProbabilityMeasure_expMeasure hα
  unfold distanceLaw
  infer_instance

/-- Exact strict lower tail on (0,1]. The strict version is convenient for
half-open cells and requires no separate absence-of-atoms argument. -/
theorem distanceLaw_tail {α s : ℝ} (hα : 0 < α) (hs : 0 < s) (hs1 : s ≤ 1) :
    (distanceLaw α).real (Iio s) = s ^ α := by
  rw [distanceLaw, measureReal_def, Measure.map_apply (by fun_prop) measurableSet_Iio]
  have he : (fun t : ℝ ↦ Real.exp (-t)) ⁻¹' Iio s = Ioi (-Real.log s) := by
    ext t
    change Real.exp (-t) < s ↔ -Real.log s < t
    rw [← Real.lt_log_iff_exp_lt hs]
    constructor <;> intro h <;> linarith
  rw [he, ← measureReal_def, Threshold.exp_tail hα, ite_eq_left]
  · rw [Real.rpow_def_of_pos hs]
    congr 1
    ring
  · exact neg_nonneg.mpr (Real.log_nonpos hs.le hs1)

/-- Exact rare-cell masses on the scale n^(1/α), whenever the
upper edge of the cell lies within the support. -/
theorem scaled_cell_mass {α a b : ℝ} (hα : 0 < α) (ha : 0 < a) (hab : a ≤ b)
    {n : ℕ} (hn : 0 < n) (hb : b ≤ (n : ℝ) ^ α⁻¹) :
    (n : ℝ) * (distanceLaw α).real
      (Ico (a / (n : ℝ) ^ α⁻¹) (b / (n : ℝ) ^ α⁻¹)) = b ^ α - a ^ α := by
  let := distanceLaw_probability hα
  have hr : 0 < (n : ℝ) ^ α⁻¹ := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have he : Ico (a / (n : ℝ) ^ α⁻¹) (b / (n : ℝ) ^ α⁻¹) =
      Iio (b / (n : ℝ) ^ α⁻¹) \ Iio (a / (n : ℝ) ^ α⁻¹) := by
    ext x
    simp only [mem_Ico, Set.mem_sdiff, mem_Iio, not_lt]
    tauto
  rw [he, measureReal_sdiff (Iio_subset_Iio (div_le_div_of_nonneg_right hab hr.le))
    measurableSet_Iio, distanceLaw_tail hα (div_pos (ha.trans_le hab) hr)
    ((div_le_one₀ hr).mpr hb), distanceLaw_tail hα (div_pos ha hr)
    ((div_le_one₀ hr).mpr (hab.trans hb))]
  rw [Real.div_rpow (ha.trans_le hab).le hr.le, Real.div_rpow ha.le hr.le,
    ← Real.rpow_mul (Nat.cast_nonneg n), inv_mul_cancel₀ hα.ne', Real.rpow_one]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']

/-- Unit-width boxes, with intensity mass given by the power-tail increment. -/
@[expose] noncomputable def boxMass (α : ℝ) (j : ℕ) : ℝ≥0 :=
  (((j : ℝ) + 1) ^ α - (j : ℝ) ^ α).toNNReal

/-- Count and independent exponential marks in each box. Transform the
marks by the inverse conditional power CDF to get locations in the box. -/
abbrev PoissonSpace := ℕ → ℕ × (ℕ → ℝ)

@[expose] noncomputable def boxLaw (α : ℝ) (j : ℕ) :
    Measure (ℕ × (ℕ → ℝ)) :=
  (poissonMeasure (boxMass α j)).prod
    (Measure.infinitePi (fun _ : ℕ ↦ expMeasure 1))

@[expose] noncomputable def poissonLaw (α : ℝ) : Measure PoissonSpace :=
  Measure.infinitePi (boxLaw α)

theorem poissonLaw_probability (α : ℝ) : IsProbabilityMeasure (poissonLaw α) := by
  have := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have (j : ℕ) : IsProbabilityMeasure (boxLaw α j) := by
    unfold boxLaw
    infer_instance
  unfold poissonLaw
  infer_instance

/-- The box coordinates really are independent with the specified laws. -/
theorem independent_boxes (α : ℝ) :
    iIndepFun (fun j (ω : PoissonSpace) ↦ ω j) (poissonLaw α) ∧
    ∀ j, HasLaw (fun ω : PoissonSpace ↦ ω j) (boxLaw α j) (poissonLaw α) := by
  have := poissonLaw_probability α
  have := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have (j : ℕ) : IsProbabilityMeasure (boxLaw α j) := by unfold boxLaw; infer_instance
  have hl (j : ℕ) : HasLaw (fun ω : PoissonSpace ↦ ω j) (boxLaw α j) (poissonLaw α) :=
    (measurePreserving_eval_infinitePi (boxLaw α) j).hasLaw
  refine ⟨?_, hl⟩
  rw [iIndepFun_iff_map_fun_eq_infinitePi_map (by fun_prop)]
  change (poissonLaw α).map id = _
  rw [Measure.map_id]
  unfold poissonLaw
  congr 1
  funext j
  exact (hl j).map_eq.symm

@[expose] noncomputable def location (α : ℝ) (ω : PoissonSpace) (j i : ℕ) : ℝ :=
  ((j : ℝ) ^ α + (boxMass α j : ℝ) * Real.exp (-(ω j).2 i)) ^ α⁻¹

/-- Strict positivity of every integer-box intensity mass. -/
theorem boxMass_pos {α : ℝ} (hα : 0 < α) (j : ℕ) : 0 < boxMass α j := by
  unfold boxMass
  exact Real.toNNReal_pos.mpr (sub_pos.mpr
    (Real.rpow_lt_rpow (Nat.cast_nonneg _) (by linarith) hα))

/-- The mark law before transforming a coordinate into its location. -/
theorem poisson_mark_law (α : ℝ) (j i : ℕ) :
    HasLaw (fun ω : PoissonSpace ↦ (ω j).2 i) (expMeasure 1) (poissonLaw α) := by
  have := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have h := (independent_boxes α).2 j
  have hs : HasLaw (fun p : ℕ × (ℕ → ℝ) ↦ p.2) 
      (Measure.infinitePi (fun _ : ℕ ↦ expMeasure 1)) (boxLaw α j) :=
    (measurePreserving_snd).hasLaw
  have hi := (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ expMeasure 1) i).hasLaw
  exact hi.comp (hs.comp h)

/-- The count in a box has its specified Poisson marginal. -/
theorem poisson_count_law (α : ℝ) (j : ℕ) :
    HasLaw (fun ω : PoissonSpace ↦ (ω j).1) (poissonMeasure (boxMass α j)) (poissonLaw α) := by
  have := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have h : HasLaw (fun p : ℕ × (ℕ → ℝ) ↦ p.1)
      (poissonMeasure (boxMass α j)) (boxLaw α j) := measurePreserving_fst.hasLaw
  exact h.comp ((independent_boxes α).2 j)

/-- First two moments of Mathlib's Poisson measure, obtained directly by
shifting the factorial series (including rate zero). -/
theorem poisson_count_moments (r : ℝ≥0) :
    MemLp (fun n : ℕ ↦ (n : ℝ)) 2 (poissonMeasure r) ∧
    (∫ n : ℕ, (n : ℝ) ∂poissonMeasure r) = (r : ℝ) ∧
    variance (fun n : ℕ ↦ (n : ℝ)) (poissonMeasure r) = (r : ℝ) := by
  let w (n : ℕ) := Real.exp (- (r : ℝ)) * (r : ℝ) ^ n / (n.factorial : ℝ)
  have hw := hasSum_one_poissonMeasure r
  have h1 : HasSum (fun n : ℕ ↦ w n * (n : ℝ)) (r : ℝ) := by
    have h := hw.mul_left (r : ℝ)
    have he (n : ℕ) : w (n + 1) * ((n + 1 : ℕ) : ℝ) = (r : ℝ) * w n := by
      simp only [w, Nat.factorial_succ, Nat.cast_mul, Nat.cast_add, Nat.cast_one, pow_succ]
      field_simp
    have hh : HasSum (fun n : ℕ ↦ w (n + 1) * ((n + 1 : ℕ) : ℝ)) (r : ℝ) := by
      simpa only [he, mul_one] using h
    rw [← hasSum_nat_add_iff' 1]
    simpa using hh
  have h2 : HasSum (fun n : ℕ ↦ w n * ((n : ℝ) * ((n : ℝ) - 1))) ((r : ℝ)^2) := by
    have h := hw.mul_left ((r : ℝ)^2)
    have he (n : ℕ) : w (n + 2) * (((n + 2 : ℕ) : ℝ) * (((n + 2 : ℕ) : ℝ) - 1)) =
        (r : ℝ)^2 * w n := by
      simp only [w, show n + 2 = (n + 1) + 1 by omega, Nat.factorial_succ, Nat.cast_mul,
        Nat.cast_add, Nat.cast_one, pow_succ]
      field_simp
      ring
    have hh : HasSum (fun n : ℕ ↦ w (n + 2) *
        (((n + 2 : ℕ) : ℝ) * (((n + 2 : ℕ) : ℝ) - 1))) ((r : ℝ)^2) := by
      simpa only [he, mul_one] using h
    rw [← hasSum_nat_add_iff' 2]
    simpa [Finset.sum_range_succ] using hh
  have hsq : HasSum (fun n : ℕ ↦ w n * (n : ℝ)^2) ((r : ℝ)^2 + r) := by
    convert h2.add h1 using 1
    ext n
    ring
  have hi : Integrable (fun n : ℕ ↦ (n : ℝ)^2) (poissonMeasure r) := by
    rw [integrable_poissonMeasure_iff]
    simpa [w, Real.norm_eq_abs] using hsq.summable
  have hm : MemLp (fun n : ℕ ↦ (n : ℝ)) 2 (poissonMeasure r) :=
    (memLp_two_iff_integrable_sq (by fun_prop)).mpr hi
  have he : (∫ n : ℕ, (n : ℝ) ∂poissonMeasure r) = (r : ℝ) := by
    rw [integral_poissonMeasure]
    exact h1.tsum_eq
  refine ⟨hm, he, ?_⟩
  rw [variance_eq_sub hm]
  change (∫ n : ℕ, (n : ℝ)^2 ∂poissonMeasure r) -
    (∫ n : ℕ, (n : ℝ) ∂poissonMeasure r)^2 = _
  rw [he, integral_poissonMeasure]
  change (∑' n, w n * (n : ℝ)^2) - (r : ℝ)^2 = _
  rw [hsq.tsum_eq]
  ring

/-- Bound the mass of box j by its increasing density at the right endpoint. -/
theorem boxMass_upper {α : ℝ} (hα : 1 < α) (j : ℕ) :
    (boxMass α j : ℝ) ≤ α * ((j : ℝ) + 1) ^ (α - 1) := by
  have ha : 0 ≤ (j : ℝ) := by positivity
  have hlt : (j : ℝ) < (j : ℝ) + 1 := by linarith
  have hd (x : ℝ) : HasDerivAt (fun x : ℝ ↦ x ^ α) (α * x ^ (α - 1)) x :=
    Real.hasDerivAt_rpow_const (Or.inr hα.le)
  obtain ⟨z, hz, he⟩ := exists_deriv_eq_slope (fun x : ℝ ↦ x ^ α) hlt
    (fun x _ ↦ (hd x).continuousAt.continuousWithinAt)
    (fun x _ ↦ (hd x).differentiableAt.differentiableWithinAt)
  rw [(hd z).deriv, show (j : ℝ) + 1 - j = 1 by ring, div_one] at he
  unfold boxMass
  rw [Real.coe_toNNReal _ (sub_nonneg.mpr (Real.rpow_le_rpow ha hlt.le (by linarith))),
    ← he]
  exact mul_le_mul_of_nonneg_left
    (Real.rpow_le_rpow (ha.trans hz.1.le) hz.2.le (by linarith)) (by linarith)

/-- The box-count inverse-square bound is summable in the fractional regime. -/
theorem summable_boxMass_inverse_square {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    Summable (fun j : ℕ ↦ (boxMass α (j+1) : ℝ) / ((j+1 : ℕ) : ℝ)^2) := by
  have hs : Summable (fun j : ℕ ↦ ((j+1 : ℕ) : ℝ) ^ (α-3)) :=
    (summable_nat_add_iff 1).mpr (Real.summable_nat_rpow.mpr (by linarith))
  apply Summable.of_nonneg_of_le (fun j ↦ by positivity) _ (hs.mul_left (α * 2 ^ (α-1)))
  intro j
  let x : ℝ := (j+1 : ℕ)
  have hx : 0 < x := by positivity
  have hx1 : 1 ≤ x := by
    dsimp [x]
    exact_mod_cast Nat.succ_le_succ (Nat.zero_le j)
  calc
    _ ≤ α * (x+1) ^ (α-1) / x^2 :=
      div_le_div_of_nonneg_right (boxMass_upper hα (j+1)) (sq_nonneg x)
    _ ≤ α * (2*x) ^ (α-1) / x^2 := by
      gcongr
      linarith
    _ = α * 2 ^ (α-1) * x ^ (α-3) := by
      rw [Real.mul_rpow (by norm_num) hx.le, ← Real.rpow_natCast x 2]
      rw [← mul_assoc, mul_div_assoc, ← Real.rpow_sub hx]
      rw [show α - 1 - (2 : ℕ) = α - 3 by norm_num; ring]

/-- A series of nonnegative integrable random variables with a summable
series of expectations is summable almost surely. -/
private theorem ae_summable_nonneg {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (X : ℕ → Ω → ℝ) (hX : ∀ j, Integrable (X j) P) (hn : ∀ j ω, 0 ≤ X j ω)
    (hs : Summable (fun j ↦ ∫ ω, X j ω ∂P)) :
    ∀ᵐ ω ∂P, Summable (fun j ↦ X j ω) := by
  have hm (j : ℕ) : AEMeasurable (fun ω ↦ ENNReal.ofReal (X j ω)) P :=
    (hX j).aemeasurable.ennreal_ofReal
  have hh : ∀ᵐ ω ∂P, ∑' j, ENNReal.ofReal (X j ω) < ∞ := by
    apply ae_lt_top' (AEMeasurable.tsum hm)
    rw [lintegral_tsum hm]
    simp_rw [← ofReal_integral_eq_lintegral_ofReal (hX _) (ae_of_all _ (hn _))]
    exact hs.tsum_ofReal_ne_top
  filter_upwards [hh] with ω hw
  apply Summable.of_norm
  apply tsum_eNorm_ne_top_iff_summable_norm.mp
  convert hw.ne using 1
  congr with j
  rw [Real.eNorm_eq_ofReal_abs, abs_of_nonneg (hn j ω)]

/-- The weighted counts controlling all inverse-square location tails are
summable almost surely. No independence is needed for this step. -/
theorem poisson_ae_inverse_square_counts {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α,
      Summable (fun j : ℕ ↦ (((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ)^2)) := by
  let X (j : ℕ) (ω : PoissonSpace) := ((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ)^2
  have hi (j : ℕ) : Integrable (fun ω : PoissonSpace ↦ ((ω (j+1)).1 : ℝ)) (poissonLaw α) :=
    (poisson_count_law α (j+1)).integrable_fun_comp
      ((poisson_count_moments (boxMass α (j+1))).1.integrable one_le_two)
  apply ae_summable_nonneg X (fun j ↦ (hi j).div_const _) (fun j ω ↦ by positivity)
  have he (j : ℕ) : (∫ ω, X j ω ∂poissonLaw α) =
      (boxMass α (j+1) : ℝ) / ((j+1 : ℕ) : ℝ)^2 := by
    rw [show X j = fun ω ↦ ((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ)^2 from rfl,
      integral_div, ← (poisson_count_moments (boxMass α (j+1))).2.1]
    congr 1
    exact (poisson_count_law α (j+1)).integral_comp (by fun_prop)
  simpa only [he] using summable_boxMass_inverse_square hα hα2

/-- Integer-box proxy for the centered inverse-distance tail. -/
@[expose] noncomputable def centeredCountTail (α : ℝ) (M R : ℕ) (ω : PoissonSpace) : ℝ :=
  ∑ j ∈ Finset.Ico M R, (((ω j).1 : ℝ) - (boxMass α j : ℝ)) / (j : ℝ)

/-- Exact mean and variance of the finite proxy, by independence of boxes. -/
theorem centeredCountTail_moments (α : ℝ) (M R : ℕ) :
    MemLp (centeredCountTail α M R) 2 (poissonLaw α) ∧
    (∫ ω, centeredCountTail α M R ω ∂poissonLaw α) = 0 ∧
    variance (centeredCountTail α M R) (poissonLaw α) =
      ∑ j ∈ Finset.Ico M R, (boxMass α j : ℝ) / (j : ℝ)^2 := by
  have := poissonLaw_probability α
  let X (j : ℕ) (ω : PoissonSpace) := ((ω j).1 : ℝ)
  let Z (j : ℕ) (ω : PoissonSpace) := (X j ω - (boxMass α j : ℝ)) / (j : ℝ)
  have hX (j : ℕ) : MemLp (X j) 2 (poissonLaw α) :=
    (poisson_count_law α j).memLp_fun_comp (poisson_count_moments (boxMass α j)).1
  have hm (j : ℕ) : (∫ ω, X j ω ∂poissonLaw α) = (boxMass α j : ℝ) := by
    rw [← (poisson_count_moments (boxMass α j)).2.1]
    exact (poisson_count_law α j).integral_comp (by fun_prop)
  have hv (j : ℕ) : variance (X j) (poissonLaw α) = (boxMass α j : ℝ) := by
    rw [← (poisson_count_moments (boxMass α j)).2.2,
      ← covariance_self (hX j).aemeasurable,
      ← covariance_self (poisson_count_moments (boxMass α j)).1.aemeasurable]
    exact (poisson_count_law α j).covariance_fun_comp (by fun_prop) (by fun_prop)
  have hZ (j : ℕ) : MemLp (Z j) 2 (poissonLaw α) := by
    have h := ((hX j).sub (memLp_const (boxMass α j : ℝ))).const_mul (j : ℝ)⁻¹
    simpa [Z, div_eq_mul_inv, mul_comm] using h
  have hZm (j : ℕ) : (∫ ω, Z j ω ∂poissonLaw α) = 0 := by
    dsimp [Z]
    rw [integral_div, integral_sub ((hX j).integrable one_le_two) (integrable_const _),
      hm, integral_const, probReal_univ, one_smul, sub_self, zero_div]
  have hZv (j : ℕ) : variance (Z j) (poissonLaw α) =
      (boxMass α j : ℝ) / (j : ℝ)^2 := by
    change variance (fun ω ↦ (X j ω - (boxMass α j : ℝ)) * (j : ℝ)⁻¹) _ = _
    rw [variance_mul_const, variance_sub_const (hX j).aestronglyMeasurable, hv]
    rw [inv_pow, div_eq_mul_inv, mul_comm]
  have hZind : iIndepFun Z (poissonLaw α) := by
    exact (independent_boxes α).1.comp
      (fun j p ↦ ((p.1 : ℝ) - (boxMass α j : ℝ)) / (j : ℝ)) (fun j ↦ by fun_prop)
  have he : centeredCountTail α M R = ∑ j ∈ Finset.Ico M R, Z j := by
    funext ω
    simp [centeredCountTail, Z, X, Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ fun j _ ↦ hZ j, ?_, ?_⟩
  · simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun j _ ↦ (hZ j).integrable one_le_two)]
    simp_rw [hZm]
    simp
  · rw [IndepFun.variance_sum (fun j _ ↦ hZ j) (fun i _ j _ hij ↦ hZind.indepFun hij)]
    simp_rw [hZv]

/-- The mean count across a window is the power-tail increment. -/
theorem boxMass_sum_Ico {α : ℝ} (hα : 0 < α) {M R : ℕ} (hMR : M ≤ R) :
    ∑ j ∈ Finset.Ico M R, (boxMass α j : ℝ) = (R : ℝ)^α - (M : ℝ)^α := by
  have he (j : ℕ) : (boxMass α j : ℝ) = ((j+1 : ℕ) : ℝ)^α - (j : ℝ)^α := by
    unfold boxMass
    push_cast
    exact Real.coe_toNNReal _ (sub_nonneg.mpr (Real.rpow_le_rpow
      (Nat.cast_nonneg _) (by linarith) hα.le))
  simp_rw [he]
  rw [Finset.sum_Ico_eq_sub _ hMR, Finset.sum_range_sub (fun n : ℕ ↦ (n : ℝ)^α),
    Finset.sum_range_sub (fun n : ℕ ↦ (n : ℝ)^α)]
  ring

/-- Variance bound on the integer-count proxy over a finite tail window. -/
theorem centeredCountTail_variance_le {α : ℝ} (hα : 0 < α) {M R : ℕ}
    (hM : 0 < M) (hMR : M ≤ R) :
    variance (centeredCountTail α M R) (poissonLaw α) ≤
      ((R : ℝ)^α - (M : ℝ)^α) / (M : ℝ)^2 := by
  rw [(centeredCountTail_moments α M R).2.2, ← boxMass_sum_Ico hα hMR,
    Finset.sum_div]
  apply Finset.sum_le_sum
  intro j hj
  have hm : (0 : ℝ) < M := Nat.cast_pos.mpr hM
  have hMj : (M : ℝ) ≤ j := Nat.cast_le.mpr (Finset.mem_Ico.mp hj).1
  exact div_le_div_of_nonneg_left (by positivity) (sq_pos_of_pos hm)
    (by nlinarith)

/-- Dyadic annulus errors of the centered count proxy are absolutely
summable almost surely, by a geometric first-moment bound. -/
theorem centeredCountTail_dyadic_ae {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α,
      Summable (fun q : ℕ ↦ |centeredCountTail α (2^q) (2^(q+1)) ω|) := by
  have := poissonLaw_probability α
  let Z (q : ℕ) := centeredCountTail α (2^q) (2^(q+1))
  let a := (2 : ℝ)^((α-2)/2)
  have ha : 0 < a := Real.rpow_pos_of_pos (by norm_num) _
  have ha1 : a < 1 := Real.rpow_lt_one_of_one_lt_of_neg (by norm_num) (by linarith)
  have hm (q : ℕ) := centeredCountTail_moments α (2^q) (2^(q+1))
  have hsq (q : ℕ) : (∫ ω, Z q ω ^ 2 ∂poissonLaw α) ≤ (2:ℝ)^α * (a^q)^2 := by
    have hv := centeredCountTail_variance_le (show 0 < α by linarith)
      (M := 2^q) (R := 2^(q+1)) (by positivity) (by rw [pow_succ]; omega)
    rw [variance_of_integral_eq_zero (hm q).1.aemeasurable (hm q).2.1] at hv
    change (∫ ω, Z q ω ^ 2 ∂poissonLaw α) ≤ _
    refine hv.trans ?_
    push_cast
    have hpos : 0 < (2 : ℝ)^q := by positivity
    calc
      _ ≤ ((2 : ℝ)^(q+1))^α / ((2 : ℝ)^q)^2 := by
        gcongr
        exact sub_le_self _ (Real.rpow_nonneg hpos.le _)
      _ = (2 : ℝ)^α * ((2 : ℝ)^q)^(α-2) := by
        rw [pow_succ, Real.mul_rpow hpos.le (by norm_num), mul_comm (((2:ℝ)^q)^α),
          ← Real.rpow_natCast ((2:ℝ)^q) 2, mul_div_assoc, ← Real.rpow_sub hpos]
        norm_num
      _ = _ := by
        congr 1
        dsimp [a]
        rw [← Real.rpow_natCast_mul (by norm_num : (0:ℝ) ≤ 2),
          ← pow_mul, ← Real.rpow_mul_natCast (by norm_num : (0:ℝ) ≤ 2)]
        congr 1
        push_cast
        ring
  have hi (q : ℕ) : Integrable (fun ω ↦ |Z q ω|) (poissonLaw α) :=
    ((hm q).1.integrable one_le_two).abs
  have hbound (q : ℕ) : (∫ ω, |Z q ω| ∂poissonLaw α) ≤ ((2:ℝ)^α + 1) / 2 * a^q := by
    let b := a^q
    have hb : 0 < b := by positivity
    have hs := (hm q).1.integrable_sq
    have he : (∫ ω, |Z q ω| ∂poissonLaw α) ≤
        (∫ ω, ((Z q ω)^2 + b^2) / (2*b) ∂poissonLaw α) := by
      apply integral_mono (hi q) ((hs.add (integrable_const _)).div_const _)
      intro ω
      apply (le_div_iff₀ (by positivity : 0 < 2*b)).mpr
      change |Z q ω| * (2*b) ≤ (Z q ω)^2 + b^2
      nlinarith [sq_nonneg (|Z q ω| - b), sq_abs (Z q ω)]
    rw [integral_div, integral_add hs (integrable_const _), integral_const, probReal_univ,
      one_smul] at he
    apply he.trans
    change _ ≤ ((2:ℝ)^α + 1) / 2 * b
    apply (div_le_iff₀ (show 0 < 2*b by positivity)).mpr
    nlinarith [hsq q]
  apply ae_summable_nonneg (fun q ω ↦ |Z q ω|) hi (fun _ _ ↦ abs_nonneg _)
  exact Summable.of_nonneg_of_le (fun q ↦ integral_nonneg (fun _ ↦ abs_nonneg _)) hbound
    ((summable_geometric_of_lt_one ha.le ha1).mul_left _)

/-- Consequently the centered count sums, cut off at dyadic windows,
converge almost surely. -/
theorem centeredCountTail_dyadic_limit {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α, ∃ z : ℝ,
      Tendsto (fun q : ℕ ↦ centeredCountTail α 1 (2^q) ω) atTop (𝓝 z) := by
  filter_upwards [centeredCountTail_dyadic_ae hα hα2] with ω hw
  have hs : Summable (fun q : ℕ ↦ centeredCountTail α (2^q) (2^(q+1)) ω) :=
    Summable.of_norm (by simpa [Real.norm_eq_abs] using hw)
  refine ⟨_, hs.hasSum.tendsto_sum_nat.congr ?_⟩
  intro n
  have he (q : ℕ) : centeredCountTail α (2^q) (2^(q+1)) ω =
      centeredCountTail α 1 (2^(q+1)) ω - centeredCountTail α 1 (2^q) ω := by
    unfold centeredCountTail
    rw [Finset.sum_Ico_eq_sub _ (show 2^q ≤ 2^(q+1) by rw [pow_succ]; omega),
      Finset.sum_Ico_eq_sub _ (show 1 ≤ 2^(q+1) by exact Nat.one_le_pow _ _ (by omega)),
      Finset.sum_Ico_eq_sub _ (show 1 ≤ 2^q by exact Nat.one_le_pow _ _ (by omega))]
    ring
  simp_rw [he]
  rw [Finset.sum_range_sub (fun q : ℕ ↦ centeredCountTail α 1 (2^q) ω)]
  simp [centeredCountTail]

/-- Deterministic compensator increment for box j. -/
@[expose] noncomputable def compensatorStep (α : ℝ) (j : ℕ) : ℝ :=
  α / (α-1) * (((j:ℝ)+1)^(α-1) - (j:ℝ)^(α-1))

/-- Replacing a deterministic box compensator by the integer-box proxy
has summable inverse-square error. -/
theorem compensatorStep_error {α : ℝ} (hα : 1 < α) {j : ℕ} (hj : 0 < j) :
    0 ≤ (boxMass α j : ℝ) / (j : ℝ) - compensatorStep α j ∧
    (boxMass α j : ℝ) / (j : ℝ) - compensatorStep α j ≤
      (boxMass α j : ℝ) / (j : ℝ)^2 := by
  let x : ℝ := j
  have hx : 0 < x := Nat.cast_pos.mpr hj
  have hab : x ≤ x+1 := by linarith
  have hf : ContinuousOn (fun y : ℝ ↦ α * y^(α-1)) (Icc x (x+1)) :=
    continuousOn_const.mul (continuousOn_id.rpow_const (fun y hy ↦ Or.inl (hx.trans_le hy.1).ne'))
  have hg : ContinuousOn (fun y : ℝ ↦ α * y^(α-2)) (Icc x (x+1)) :=
    continuousOn_const.mul (continuousOn_id.rpow_const (fun y hy ↦ Or.inl (hx.trans_le hy.1).ne'))
  have hfi := hf.intervalIntegrable_of_Icc (μ := volume) hab
  have hgi := hg.intervalIntegrable_of_Icc (μ := volume) hab
  have hmass : (∫ y in x..x+1, α * y^(α-1)) = (boxMass α j : ℝ) := by
    rw [intervalIntegral.integral_const_mul, integral_rpow (Or.inl (by linarith)), sub_add_cancel]
    unfold boxMass
    rw [Real.coe_toNNReal _ (sub_nonneg.mpr (Real.rpow_le_rpow hx.le hab (by linarith)))]
    field_simp
  have hstep : (∫ y in x..x+1, α * y^(α-2)) = compensatorStep α j := by
    rw [intervalIntegral.integral_const_mul, integral_rpow (Or.inl (by linarith))]
    unfold compensatorStep
    have he : α-2+1 = α-1 := by ring
    rw [he]
    ring
  have heq (y : ℝ) (hy : 0 < y) : α * y^(α-2) = (α * y^(α-1))/y := by
    rw [mul_div_assoc]
    congr 1
    calc
      _ = y ^ (α - 1 - 1) := by congr 1; ring
      _ = y ^ (α - 1) / y ^ (1 : ℝ) := Real.rpow_sub hy _ _
      _ = _ := by rw [Real.rpow_one]
  have hlo : (boxMass α j : ℝ) / (x+1) ≤ compensatorStep α j := by
    have h := intervalIntegral.integral_mono_on hab (hfi.div_const (x+1)) hgi (fun y hy ↦ by
      rw [heq y (hx.trans_le hy.1)]
      exact div_le_div_of_nonneg_left
        (mul_nonneg (by linarith) (Real.rpow_nonneg (hx.trans_le hy.1).le _))
        (hx.trans_le hy.1) hy.2)
    rw [intervalIntegral.integral_div, hmass, hstep] at h
    exact h
  have hhi : compensatorStep α j ≤ (boxMass α j : ℝ) / x := by
    have h := intervalIntegral.integral_mono_on hab hgi (hfi.div_const x) (fun y hy ↦ by
      rw [heq y (hx.trans_le hy.1)]
      exact div_le_div_of_nonneg_left
        (mul_nonneg (by linarith) (Real.rpow_nonneg (hx.trans_le hy.1).le _)) hx hy.1)
    rw [intervalIntegral.integral_div, hmass, hstep] at h
    exact h
  constructor
  · exact sub_nonneg.mpr hhi
  · calc
      _ ≤ (boxMass α j : ℝ) / x - (boxMass α j : ℝ) / (x+1) := sub_le_sub_left hlo _
      _ = (boxMass α j : ℝ) / (x*(x+1)) := by field_simp; ring
      _ ≤ _ := by
        exact div_le_div_of_nonneg_left (by positivity) (sq_pos_of_pos hx) (by nlinarith)

/-- Marks lie strictly inside their boxes almost surely, simultaneously for
every box and every mark (including unused marks). -/
theorem poisson_location_support {α : ℝ} (hα : 0 < α) :
    ∀ᵐ ω ∂poissonLaw α, ∀ (j i : ℕ), (j : ℝ) < location α ω j i ∧
      location α ω j i < (j : ℝ) + 1 := by
  have h : ∀ᵐ ω ∂poissonLaw α, ∀ j i, 0 < (ω j).2 i := by
    apply ae_all_iff.mpr
    intro j
    apply ae_all_iff.mpr
    intro i
    rw [(poisson_mark_law α j i).ae_iff (by fun_prop)]
    rw [ae_iff]
    change expMeasure 1 (Ioi 0)ᶜ = 0
    have := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
    have he := Threshold.exp_tail (show (0 : ℝ) < 1 by norm_num) 0
    simp at he
    rw [measureReal_def, ENNReal.toReal_eq_one_iff] at he
    rw [measure_compl measurableSet_Ioi (measure_ne_top _ _), measure_univ, he, tsub_self]
  filter_upwards [h] with ω hw
  intro j i
  have hm := NNReal.coe_pos.mpr (boxMass_pos hα j)
  have hmass : (boxMass α j : ℝ) = ((j : ℝ) + 1) ^ α - (j : ℝ) ^ α := by
    unfold boxMass
    apply Real.coe_toNNReal
    exact sub_nonneg.mpr (Real.rpow_le_rpow (Nat.cast_nonneg _) (by linarith) hα.le)
  have hu : 0 < Real.exp (-(ω j).2 i) := Real.exp_pos _
  have hu1 : Real.exp (-(ω j).2 i) < 1 := Real.exp_lt_one_iff.mpr (neg_neg_of_pos (hw j i))
  have hz : 0 ≤ (j : ℝ) ^ α + (boxMass α j : ℝ) * Real.exp (-(ω j).2 i) := by positivity
  have hj : 0 ≤ (j : ℝ) := Nat.cast_nonneg _
  have hj' : 0 ≤ ((j : ℝ) + 1) := by positivity
  unfold location
  rw [← Real.rpow_lt_rpow_iff hj (Real.rpow_nonneg hz _) hα,
    ← Real.rpow_lt_rpow_iff (Real.rpow_nonneg hz _) hj' hα,
    ← Real.rpow_mul hz, inv_mul_cancel₀ hα.ne', Real.rpow_one]
  constructor
  · linarith [mul_pos hm hu]
  · nlinarith [mul_lt_mul_of_pos_left hu1 hm]

/-- The exact conditional CDF of a single location in its integer box.
All marks have this marginal, independently of whether the mark is used. -/
theorem poisson_location_tail {α : ℝ} (hα : 0 < α) (j i : ℕ) {a : ℝ}
    (ha : (j : ℝ) < a) (ha' : a ≤ (j : ℝ) + 1) :
    (poissonLaw α).real {ω | location α ω j i < a} =
      (a ^ α - (j : ℝ) ^ α) / (boxMass α j : ℝ) := by
  have hm := NNReal.coe_pos.mpr (boxMass_pos hα j)
  have hj : 0 ≤ (j : ℝ) := Nat.cast_nonneg _
  have hz : 0 < (a ^ α - (j : ℝ) ^ α) / (boxMass α j : ℝ) :=
    div_pos (sub_pos.mpr (Real.rpow_lt_rpow hj ha hα)) hm
  have hmass : (boxMass α j : ℝ) = ((j : ℝ) + 1) ^ α - (j : ℝ) ^ α := by
    unfold boxMass
    apply Real.coe_toNNReal
    exact sub_nonneg.mpr (Real.rpow_le_rpow hj (by linarith) hα.le)
  have hz1 : (a ^ α - (j : ℝ) ^ α) / (boxMass α j : ℝ) ≤ 1 := by
    rw [div_le_one₀ hm, hmass]
    exact sub_le_sub_right (Real.rpow_le_rpow (hj.trans ha.le) ha' hα.le) _
  let z := (a ^ α - (j : ℝ) ^ α) / (boxMass α j : ℝ)
  have he : {ω | location α ω j i < a} =
      (fun ω : PoissonSpace ↦ (ω j).2 i) ⁻¹' Ioi (-Real.log z) := by
    ext ω
    have hb : 0 ≤ (j : ℝ) ^ α + (boxMass α j : ℝ) * Real.exp (-(ω j).2 i) := by positivity
    change ((j : ℝ) ^ α + (boxMass α j : ℝ) * Real.exp (-(ω j).2 i)) ^ α⁻¹ < a ↔
      -Real.log z < (ω j).2 i
    rw [← Real.rpow_lt_rpow_iff (Real.rpow_nonneg hb _) (hj.trans ha.le) hα,
      ← Real.rpow_mul hb, inv_mul_cancel₀ hα.ne', Real.rpow_one,
      ]
    have hi : -Real.log z < (ω j).2 i ↔ Real.exp (-(ω j).2 i) < z := by
      rw [← Real.lt_log_iff_exp_lt hz]
      constructor <;> intro h <;> linarith
    rw [hi, lt_div_iff₀ hm]
    constructor <;> intro h <;> linarith
  rw [he, measureReal_def, ← Measure.map_apply_of_aemeasurable
    (poisson_mark_law α j i).aemeasurable measurableSet_Ioi, (poisson_mark_law α j i).map_eq,
    ← measureReal_def, Threshold.exp_tail (show (0 : ℝ) < 1 by norm_num),
    ite_eq_left (neg_nonneg.mpr (Real.log_nonpos hz.le hz1))]
  simp [Real.exp_log hz, z]

/-- Feasibility below contact for the reflected (upper-edge) shift. -/
@[expose] def poissonFeasible (α : ℝ) (ω : PoissonSpace) (v : ℝ) : Prop :=
  ∀ j i, i < (ω j).1 → 0 < location α ω j i + v

/-- Compensated score for upper shift v, cutoff at the integer M. -/
@[expose] noncomputable def poissonScore (α : ℝ) (ω : PoissonSpace) (M : ℕ) (v : ℝ) : ℝ :=
  (α - 1) * (∑ j ∈ Finset.range M, ∑ i ∈ Finset.range (ω j).1,
    (location α ω j i + v)⁻¹) - α * (M : ℝ) ^ (α - 1)

/-- Corresponding log criterion, only used on the feasible open side.
Outside this side a likelihood ratio of zero must be used instead. -/
@[expose] noncomputable def poissonLog (α : ℝ) (ω : PoissonSpace) (M : ℕ) (v : ℝ) : ℝ :=
  (α - 1) * (∑ j ∈ Finset.range M, ∑ i ∈ Finset.range (ω j).1,
    Real.log (1 + v / location α ω j i)) - α * v * (M : ℝ) ^ (α - 1)

/-- The difference between a point's inverse distance and the box proxy. -/
private theorem inv_box_error {x y : ℝ} (hx : 0 < x) (hy : x ≤ y)
    (hy' : y ≤ x+1) : |y⁻¹ - x⁻¹| ≤ x⁻¹^2 := by
  have hy0 := hx.trans_le hy
  have hle : y⁻¹ ≤ x⁻¹ := (inv_le_inv₀ hy0 hx).mpr hy
  rw [abs_of_nonpos (sub_nonpos.mpr hle), neg_sub, ← one_div, ← one_div]
  have he : 1 / x - 1 / y = (y-x)/(x*y) := by field_simp
  rw [he, one_div_pow]
  exact (div_le_div_of_nonneg_right (show y-x ≤ 1 by linarith) (by positivity)).trans
    (div_le_div_of_nonneg_left (by norm_num) (sq_pos_of_pos hx) (by nlinarith))

/-- At shift zero the total box approximation error is absolutely summable. -/
private theorem score_zero_error_summable {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (ω : PoissonSpace)
    (hloc : ∀ (j i : ℕ), (j : ℝ) < location α ω j i ∧ location α ω j i < (j : ℝ)+1)
    (hcount : Summable (fun j : ℕ ↦ (((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ)^2))) :
    Summable (fun j : ℕ ↦ (∑ i ∈ Finset.range (ω (j+1)).1,
      (location α ω (j+1) i)⁻¹) - ((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ) +
      (boxMass α (j+1) : ℝ) / ((j+1 : ℕ) : ℝ) - compensatorStep α (j+1)) := by
  apply Summable.of_norm
  apply Summable.of_nonneg_of_le (fun j ↦ norm_nonneg _) _
    (hcount.add (summable_boxMass_inverse_square hα hα2))
  intro j
  have hj : (0 : ℝ) < ((j+1 : ℕ) : ℝ) := by positivity
  have hd := compensatorStep_error hα (j := j+1) (by omega)
  let x : ℝ := (j+1 : ℕ)
  have hs : |(∑ i ∈ Finset.range (ω (j+1)).1, (location α ω (j+1) i)⁻¹) -
      ((ω (j+1)).1 : ℝ) / x| ≤ ((ω (j+1)).1 : ℝ) / x^2 := by
    have he : ((ω (j+1)).1 : ℝ) / x = ∑ _i ∈ Finset.range (ω (j+1)).1, x⁻¹ := by
      simp [div_eq_mul_inv]
    rw [he, ← Finset.sum_sub_distrib]
    calc
      _ ≤ ∑ i ∈ Finset.range (ω (j+1)).1, |(location α ω (j+1) i)⁻¹ - x⁻¹| :=
        Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ _i ∈ Finset.range (ω (j+1)).1, x⁻¹^2 :=
        Finset.sum_le_sum fun i _ ↦ inv_box_error hj (hloc (j+1) i).1.le (hloc (j+1) i).2.le
      _ = _ := by simp [div_eq_mul_inv, inv_pow]
  rw [Real.norm_eq_abs, add_sub_assoc]
  exact (abs_add_le _ _).trans (add_le_add hs (by rw [abs_of_nonneg hd.1]; exact hd.2))

/-- The deterministic compensator telescopes over a finite integer window. -/
theorem compensatorStep_sum {α : ℝ} (M R : ℕ) (hMR : M ≤ R) :
    ∑ j ∈ Finset.Ico M R, compensatorStep α j =
      α / (α-1) * ((R:ℝ)^(α-1) - (M:ℝ)^(α-1)) := by
  unfold compensatorStep
  rw [← Finset.mul_sum, Finset.sum_Ico_eq_sub _ hMR]
  have he (j : ℕ) : (j : ℝ) + 1 = ((j+1 : ℕ) : ℝ) := by push_cast; rfl
  simp_rw [he]
  rw [Finset.sum_range_sub (fun j : ℕ ↦ (j:ℝ)^(α-1)),
    Finset.sum_range_sub (fun j : ℕ ↦ (j:ℝ)^(α-1))]
  ring

/-- The compensated Poisson score at zero converges along dyadic cutoffs
almost surely. The proof uses integer-box count proxies, not a point
process convergence theorem. -/
theorem poissonScore_zero_limit {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α, ∃ z : ℝ,
      Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) 0) atTop (𝓝 z) := by
  filter_upwards [poisson_location_support (show 0 < α by linarith),
    poisson_ae_inverse_square_counts hα hα2, centeredCountTail_dyadic_limit hα hα2]
    with ω hloc hcount hcenter
  obtain ⟨z,hz⟩ := hcenter
  let E (j : ℕ) := (∑ i ∈ Finset.range (ω (j+1)).1, (location α ω (j+1) i)⁻¹) -
    ((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ) +
    (boxMass α (j+1) : ℝ) / ((j+1 : ℕ) : ℝ) - compensatorStep α (j+1)
  have hs : Summable E := score_zero_error_summable hα hα2 ω hloc hcount
  have hpow : Tendsto (fun q : ℕ ↦ (2^q - 1 : ℕ)) atTop atTop :=
    (tendsto_atTop_atTop_of_monotone (fun a b hab ↦ Nat.sub_le_sub_right
      (Nat.pow_le_pow_right (by norm_num) hab) _) (by
        intro b
        obtain ⟨q,hq⟩ := ((tendsto_pow_atTop_atTop_of_one_lt (show (1:ℕ)<2 by norm_num)).eventually
          (eventually_ge_atTop (b+1))).exists
        exact ⟨q, by omega⟩))
  have ht := (hs.hasSum.tendsto_sum_nat.comp hpow).add hz
  let C := (∑ i ∈ Finset.range (ω 0).1, (location α ω 0 i)⁻¹) - α/(α-1)
  refine ⟨(α-1)*(∑' j, E j + z + C), ?_⟩
  refine ((ht.add_const C).const_mul (α-1)).congr ?_
  intro q
  dsimp only [Function.comp_apply]
  have hm : 1 ≤ (2^q : ℕ) := Nat.one_le_pow _ _ (by omega)
  have hsum : ∑ j ∈ Finset.range (2^q-1), E j =
      ∑ j ∈ Finset.Ico 1 (2^q), ((∑ i ∈ Finset.range (ω j).1, (location α ω j i)⁻¹) -
        ((ω j).1 : ℝ) / (j : ℝ) + (boxMass α j : ℝ) / (j : ℝ) - compensatorStep α j) := by
    rw [Finset.sum_Ico_eq_sum_range]
    apply Finset.sum_congr rfl
    intro j _
    simp [E, Nat.add_comm]
  rw [hsum]
  unfold centeredCountTail poissonScore
  simp only [add_zero]
  simp_rw [sub_div]
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    Finset.sum_sub_distrib, compensatorStep_sum 1 (2^q) hm,
    Finset.sum_Ico_eq_sub _ hm]
  simp only [Nat.cast_one, Real.one_rpow, Finset.sum_range_one]
  dsimp [C]
  field_simp [sub_ne_zero.mpr hα.ne']
  ring


/-- Per-box score difference relative to the feasible truth v = 0. -/
@[expose] noncomputable def scoreShift (α : ℝ) (ω : PoissonSpace) (j : ℕ) (v : ℝ) : ℝ :=
  ∑ i ∈ Finset.range (ω j).1,
    ((location α ω j i + v)⁻¹ - (location α ω j i)⁻¹)

/-- Uniform summable far-box bound for shifts in a bounded interval. -/
private theorem scoreShift_bound {α : ℝ} (ω : PoissonSpace)
    (hloc : ∀ (j i : ℕ), (j : ℝ) < location α ω j i ∧ location α ω j i < (j : ℝ)+1)
    {K : ℝ} (hK : 0 ≤ K) {j : ℕ} (hj : 0 < (j : ℝ)) (hjK : 2*K ≤ j)
    {v : ℝ} (hv : |v| ≤ K) :
    ‖scoreShift α ω j v‖ ≤ 2*K * (((ω j).1 : ℝ) / (j : ℝ)^2) := by
  rw [Real.norm_eq_abs, scoreShift]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  have hterm (i : ℕ) : |(location α ω j i + v)⁻¹ - (location α ω j i)⁻¹| ≤
      2*K / (j : ℝ)^2 := by
    let y := location α ω j i
    have hy : (j : ℝ) < y := (hloc j i).1
    have hyp : 0 < y := hj.trans hy
    have hleft : (j : ℝ)/2 ≤ y + v := by linarith [(abs_le.mp hv).1]
    have hpos : 0 < y + v := (by linarith : 0 < (j : ℝ)/2).trans_le hleft
    change |(y+v)⁻¹-y⁻¹| ≤ _
    have he : (y+v)⁻¹ - y⁻¹ = -v / ((y+v)*y) := by
      field_simp
      ring
    rw [he, abs_div, abs_neg, abs_of_pos (mul_pos hpos hyp)]
    have hden : (j : ℝ)^2 / 2 ≤ (y+v)*y := by
      nlinarith [mul_le_mul hleft hy.le hj.le hpos.le]
    calc
      _ ≤ K / ((y+v)*y) := div_le_div_of_nonneg_right hv (by positivity)
      _ ≤ K / ((j : ℝ)^2/2) := div_le_div_of_nonneg_left hK (by positivity) hden
      _ = _ := by ring
  calc
    _ ≤ ∑ _i ∈ Finset.range (ω j).1, 2*K/(j:ℝ)^2 :=
      Finset.sum_le_sum fun i _ ↦ hterm i
    _ = _ := by simp; ring

/-- The score-difference series converges uniformly on every bounded
parameter set. Early infeasible values may use Lean's total inverse;
the convergence statement used below is restricted to feasible points. -/
theorem scoreShift_uniform {α : ℝ} (ω : PoissonSpace)
    (hloc : ∀ (j i : ℕ), (j : ℝ) < location α ω j i ∧ location α ω j i < (j : ℝ)+1)
    (hc : Summable (fun j : ℕ ↦ (((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ)^2)))
    {K : ℝ} (hK : 0 ≤ K) :
    TendstoUniformlyOn (fun M v ↦ ∑ j ∈ Finset.range M, scoreShift α ω j v)
      (fun v ↦ ∑' j, scoreShift α ω j v) atTop {v | |v| ≤ K} := by
  have hs : Summable (fun j : ℕ ↦ ((ω j).1 : ℝ) / (j:ℝ)^2) :=
    (summable_nat_add_iff 1).mp hc
  apply tendstoUniformlyOn_tsum_nat_eventually (hs.mul_left (2*K))
  obtain ⟨J,hJ⟩ := exists_nat_gt (max (2*K) 0)
  filter_upwards [eventually_ge_atTop J] with j hj v hv
  have hcast : (J : ℝ) ≤ j := Nat.cast_le.mpr hj
  exact scoreShift_bound ω hloc hK (by linarith [le_max_right (2*K) 0])
    (by linarith [le_max_left (2*K) 0]) hv

/-- A pathwise score limit built from the zero-shift limit and the
absolutely convergent series of differences. -/
theorem poissonScore_shift_limit {α : ℝ} (ω : PoissonSpace)
    (hloc : ∀ (j i : ℕ), (j : ℝ) < location α ω j i ∧ location α ω j i < (j : ℝ)+1)
    (hc : Summable (fun j : ℕ ↦ (((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ)^2)))
    {z : ℝ} (hz : Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) 0) atTop (𝓝 z))
    (v : ℝ) :
    Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop
      (𝓝 (z + (α-1) * (∑' j, scoreShift α ω j v))) := by
  have ht := (scoreShift_uniform ω hloc hc (abs_nonneg v)).tendsto_at
    (show v ∈ {v : ℝ | |v| ≤ |v|} from (show |v| ≤ |v| from le_rfl))
  have hpow : Tendsto (fun q : ℕ ↦ (2^q : ℕ)) atTop atTop :=
    tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
  refine (hz.add ((ht.comp hpow).const_mul (α-1))).congr ?_
  intro q
  simp only [Function.comp_apply, scoreShift, Finset.sum_sub_distrib, poissonScore, add_zero]
  ring

/-- Continuity of the shifted score on every bounded feasible set. -/
theorem scoreShift_continuousOn {α : ℝ} (ω : PoissonSpace)
    (hloc : ∀ (j i : ℕ), (j : ℝ) < location α ω j i ∧ location α ω j i < (j : ℝ)+1)
    (hc : Summable (fun j : ℕ ↦ (((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ)^2)))
    {K : ℝ} (hK : 0 ≤ K) :
    ContinuousOn (fun v ↦ ∑' j, scoreShift α ω j v)
      {v | |v| ≤ K ∧ poissonFeasible α ω v} := by
  have hu := (scoreShift_uniform ω hloc hc hK).mono
    (show {v | |v| ≤ K ∧ poissonFeasible α ω v} ⊆ {v | |v| ≤ K} from fun _ h ↦ h.1)
  apply hu.continuousOn
  apply Frequently.of_forall
  intro M
  apply continuousOn_finsetSum
  intro j _
  unfold scoreShift
  apply continuousOn_finsetSum
  intro i hi
  apply ContinuousOn.sub _ continuousOn_const
  exact (continuousOn_const.add continuousOn_id).inv₀
    (fun v hv ↦ (hv.2 j i (Finset.mem_range.mp hi)).ne')

/-- Almost-sure dyadic score convergence at every real shift, in particular
at every feasible shift, with continuity on bounded feasible sets. -/
theorem poissonScore_path_convergence {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α, ∃ S : ℝ → ℝ,
      (∀ v, Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop (𝓝 (S v))) ∧
      (∀ K ≥ 0, ContinuousOn S {v | |v| ≤ K ∧ poissonFeasible α ω v}) := by
  filter_upwards [poissonScore_zero_limit hα hα2,
    poisson_location_support (show 0 < α by linarith),
    poisson_ae_inverse_square_counts hα hα2] with ω hz hloc hc
  obtain ⟨z,hz⟩ := hz
  refine ⟨fun v ↦ z + (α-1) * (∑' j, scoreShift α ω j v), ?_, ?_⟩
  · exact poissonScore_shift_limit ω hloc hc hz
  · intro K hK
    exact continuousOn_const.add ((scoreShift_continuousOn ω hloc hc hK).const_mul _)

/-- Any finite set of retained points supplies a lower bound on the
difference of two feasible limiting scores. -/
theorem score_limit_diff_lower {α : ℝ} (hα : 1 < α) {ω : PoissonSpace}
    {S : ℝ → ℝ}
    (hS : ∀ v, Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop (𝓝 (S v)))
    {v w : ℝ} (hv : poissonFeasible α ω v) (hw : poissonFeasible α ω w) (hvw : v ≤ w)
    (M : ℕ) :
    (α-1) * (∑ j ∈ Finset.range M, ∑ i ∈ Finset.range (ω j).1,
      ((location α ω j i + v)⁻¹ - (location α ω j i + w)⁻¹)) ≤ S v - S w := by
  apply ge_of_tendsto ((hS v).sub (hS w))
  have hp : Tendsto (fun q : ℕ ↦ (2^q : ℕ)) atTop atTop :=
    tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
  filter_upwards [hp.eventually (eventually_ge_atTop M)] with q hq
  have hnon (j i : ℕ) (hi : i < (ω j).1) :
      0 ≤ (location α ω j i + v)⁻¹ - (location α ω j i + w)⁻¹ :=
    sub_nonneg.mpr ((inv_le_inv₀ (hw j i hi) (hv j i hi)).mpr (by linarith))
  have hle := Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_mono hq)
    (f := fun j ↦ ∑ i ∈ Finset.range (ω j).1,
      ((location α ω j i + v)⁻¹ - (location α ω j i + w)⁻¹))
    (fun j _ _ ↦ Finset.sum_nonneg fun i hi ↦ hnon j i (Finset.mem_range.mp hi))
  have he : poissonScore α ω (2^q) v - poissonScore α ω (2^q) w =
      (α-1)*(∑ j ∈ Finset.range (2^q), ∑ i ∈ Finset.range (ω j).1,
        ((location α ω j i + v)⁻¹ - (location α ω j i + w)⁻¹)) := by
    simp only [poissonScore, Finset.sum_sub_distrib]
    ring
  rw [he]
  exact mul_le_mul_of_nonneg_left hle (by linarith)

/-- If a retained point exists, the limiting score is strictly decreasing
on its feasible domain. -/
theorem score_limit_strictAnti {α : ℝ} (hα : 1 < α) {ω : PoissonSpace}
    {S : ℝ → ℝ}
    (hS : ∀ v, Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop (𝓝 (S v)))
    (hne : ∃ j, 0 < (ω j).1) :
    StrictAntiOn S {v | poissonFeasible α ω v} := by
  obtain ⟨j,hj⟩ := hne
  intro v hv w hw hvw
  have h := score_limit_diff_lower hα hS hv hw hvw.le (j+1)
  have hpos (k i : ℕ) (hi : i < (ω k).1) : 0 <
      (location α ω k i + v)⁻¹ - (location α ω k i + w)⁻¹ :=
    sub_pos.mpr ((inv_lt_inv₀ (hw k i hi) (hv k i hi)).mpr (by linarith))
  have hp : 0 < ∑ k ∈ Finset.range (j+1), ∑ i ∈ Finset.range (ω k).1,
      ((location α ω k i + v)⁻¹ - (location α ω k i + w)⁻¹) := by
    apply Finset.sum_pos'
    · intro k _
      exact Finset.sum_nonneg fun i hi ↦ (hpos k i (Finset.mem_range.mp hi)).le
    · refine ⟨j, Finset.mem_range.mpr (by omega), ?_⟩
      exact Finset.sum_pos' (fun i hi ↦ (hpos j i (Finset.mem_range.mp hi)).le)
        ⟨0, Finset.mem_range.mpr hj, hpos j 0 hj⟩
  linarith [mul_pos (sub_pos.mpr hα) hp]

/-- Divergence of the uncentered inverse-distance sum follows from the
compensator and the existence of the finite zero-shift limit. -/
theorem poisson_inverse_sum_diverges {α : ℝ} (hα : 1 < α) {ω : PoissonSpace}
    {z : ℝ} (hz : Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) 0) atTop (𝓝 z)) :
    Tendsto (fun q : ℕ ↦ ∑ j ∈ Finset.range (2^q),
      ∑ i ∈ Finset.range (ω j).1, (location α ω j i)⁻¹) atTop atTop := by
  have hp : Tendsto (fun q : ℕ ↦ ((2^q : ℕ) : ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  have hd := ((tendsto_rpow_atTop (sub_pos.mpr hα)).comp hp).const_mul_atTop
    (show 0 < α by linarith)
  have ht := (hz.add_atTop hd).atTop_mul_const (inv_pos.mpr (sub_pos.mpr hα))
  refine ht.congr ?_
  intro q
  simp only [poissonScore, add_zero, sub_add_cancel, Function.comp_apply]
  field_simp [sub_ne_zero.mpr hα.ne']

/-- Positive score somewhere on the feasible side and negative score
somewhere on the feasible side, for any path with the proved limiting
properties. -/
theorem score_limit_brackets {α : ℝ} (hα : 1 < α) {ω : PoissonSpace}
    (hloc : ∀ (j i : ℕ), (j : ℝ) < location α ω j i ∧ location α ω j i < (j : ℝ)+1)
    {S : ℝ → ℝ}
    (hS : ∀ v, Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop (𝓝 (S v))) :
    ∃ a b : ℝ, a < b ∧ poissonFeasible α ω a ∧ poissonFeasible α ω b ∧
      0 < S a ∧ S b < 0 := by
  have hdiv := poisson_inverse_sum_diverges hα (hS 0)
  have hne : ∃ j, 0 < (ω j).1 := by
    by_contra! hn
    obtain ⟨q,hq⟩ := (hdiv.eventually (eventually_gt_atTop (0:ℝ))).exists
    have he (j : ℕ) : (ω j).1 = 0 := by have := hn j; omega
    simp [he] at hq
  let j0 := Nat.find hne
  have hj0 : 0 < (ω j0).1 := Nat.find_spec hne
  have hjmin (j : ℕ) (hj : 0 < (ω j).1) : j0 ≤ j := Nat.find_min' hne hj
  obtain ⟨i0,hi0,himin⟩ := Finset.exists_min_image (Finset.range (ω j0).1)
    (location α ω j0) ⟨0, Finset.mem_range.mpr hj0⟩
  let m := location α ω j0 i0
  have hm : 0 < m := (Nat.cast_nonneg j0).trans_lt (hloc j0 i0).1
  have hmin (j i : ℕ) (hi : i < (ω j).1) : m ≤ location α ω j i := by
    have hj := hjmin j (by omega)
    rcases hj.eq_or_lt with he | hlt
    · subst j
      exact himin i (Finset.mem_range.mpr hi)
    · have hcast : (j0 : ℝ)+1 ≤ (j : ℝ) := by exact_mod_cast hlt
      exact ((hloc j0 i0).2.le.trans hcast).trans (hloc j i).1.le
  have hfeas (v : ℝ) (hv : -m < v) : poissonFeasible α ω v := by
    intro j i hi
    linarith [hmin j i hi]
  have hzero : poissonFeasible α ω 0 := hfeas 0 (by linarith)
  let C := (|S 0| + 1)/(α-1) + m⁻¹ + 1
  have hC : 0 < C := by positivity
  let δ := min (m/2) (1/C)
  have hδ : 0 < δ := lt_min (by positivity) (by positivity)
  have hδm : δ ≤ m/2 := min_le_left _ _
  let a := -m + δ
  have ha : a < 0 := by dsimp [a]; linarith
  have haf := hfeas a (by dsimp [a]; linarith)
  have hlow := score_limit_diff_lower hα hS haf hzero ha.le (j0+1)
  have hnon (j i : ℕ) (hi : i < (ω j).1) : 0 ≤
      (location α ω j i + a)⁻¹ - (location α ω j i + 0)⁻¹ :=
    sub_nonneg.mpr ((inv_le_inv₀ (hzero j i hi) (haf j i hi)).mpr (by linarith))
  have hsingle : (m+a)⁻¹ - m⁻¹ ≤ ∑ j ∈ Finset.range (j0+1),
      ∑ i ∈ Finset.range (ω j).1,
        ((location α ω j i + a)⁻¹ - (location α ω j i + 0)⁻¹) := by
    have h1 := Finset.single_le_sum (f := fun i ↦
      (location α ω j0 i + a)⁻¹ - (location α ω j0 i + 0)⁻¹)
      (fun i hi ↦ hnon j0 i (Finset.mem_range.mp hi)) hi0
    have h2 := Finset.single_le_sum (f := fun j ↦ ∑ i ∈ Finset.range (ω j).1,
      ((location α ω j i + a)⁻¹ - (location α ω j i + 0)⁻¹))
      (fun j _ ↦ Finset.sum_nonneg fun i hi ↦ hnon j i (Finset.mem_range.mp hi))
      (Finset.mem_range.mpr (show j0 < j0+1 by omega))
    simpa [m] using h1.trans h2
  have hδC : C ≤ (m+a)⁻¹ := by
    have hma : m+a = δ := by dsimp [a]; ring
    rw [hma, ← inv_inv C]
    exact (inv_le_inv₀ (inv_pos.mpr hC) hδ).mpr (by
      simpa only [one_div] using (show δ ≤ 1/C from min_le_right _ _))
  have hpos : 0 < S a := by
    have he := mul_le_mul_of_nonneg_left ((sub_le_sub_right hδC (m⁻¹)).trans hsingle)
      (sub_nonneg.mpr hα.le)
    have hc : (α-1)*(C-m⁻¹) = |S 0| + 1 + (α-1) := by
      dsimp [C]
      field_simp [sub_ne_zero.mpr hα.ne']
      ring
    rw [hc] at he
    linarith [le_abs_self (-(S 0)), neg_abs_le (S 0)]
  obtain ⟨q,hq⟩ := (hdiv.eventually (eventually_gt_atTop ((|S 0|+1)/(α-1)+1))).exists
  let M := 2^q
  let N : ℝ := ∑ j ∈ Finset.range M, ((ω j).1 : ℝ)
  let b := N+1
  have hN : 0 ≤ N := by dsimp [N]; positivity
  have hb : 0 < b := by dsimp [b]; linarith
  have hbf := hfeas b (by linarith)
  have hupper := score_limit_diff_lower hα hS hzero hbf hb.le M
  have hsum : (∑ j ∈ Finset.range M,
      ∑ i ∈ Finset.range (ω j).1, (location α ω j i + b)⁻¹) ≤ 1 := by
    calc
      _ ≤ ∑ j ∈ Finset.range M, ∑ _i ∈ Finset.range (ω j).1, b⁻¹ :=
        Finset.sum_le_sum fun j _ ↦ Finset.sum_le_sum fun i _ ↦
          (inv_le_inv₀ (by
            linarith [(hloc j i).1, (Nat.cast_nonneg j : (0:ℝ) ≤ j)] :
              0 < location α ω j i + b) hb).mpr
            (by linarith [(hloc j i).1, Nat.cast_nonneg (α := ℝ) j])
      _ = N/b := by simp [N, ← Finset.sum_mul, div_eq_mul_inv]
      _ ≤ 1 := (div_le_one₀ hb).mpr (by dsimp [b]; linarith)
  have hneg : S b < 0 := by
    simp only [add_zero, Finset.sum_sub_distrib] at hupper
    have hq' : (|S 0|+1)/(α-1)+1 < ∑ j ∈ Finset.range M,
        ∑ i ∈ Finset.range (ω j).1, (location α ω j i)⁻¹ := hq
    have hlt : (|S 0|+1)/(α-1)+1-1 <
        (∑ j ∈ Finset.range M, ∑ i ∈ Finset.range (ω j).1, (location α ω j i)⁻¹) -
        (∑ j ∈ Finset.range M, ∑ i ∈ Finset.range (ω j).1, (location α ω j i + b)⁻¹) := by linarith
    have hh := mul_lt_mul_of_pos_left hlt (sub_pos.mpr hα)
    have he : (α-1)*((|S 0|+1)/(α-1)+1-1) = |S 0|+1 := by
      field_simp [sub_ne_zero.mpr hα.ne']
      ring
    rw [he] at hh
    linarith [le_abs_self (S 0)]
  exact ⟨a,b,ha.trans hb,haf,hbf,hpos,hneg⟩

/-- Exact compensator: the first inverse-distance moment in the
window, multiplied by α-1, is α M^(α-1). -/
theorem compensator_integral {α M : ℝ} (hα : 1 < α) :
    (∫ y in 0..M, α * (α - 1) * y ^ (α - 2)) = α * M ^ (α - 1) := by
  rw [intervalIntegral.integral_const_mul, integral_rpow (Or.inl (by linarith))]
  have he : α - 2 + 1 = α - 1 := by ring
  rw [he, Real.zero_rpow (sub_ne_zero.mpr hα.ne'), sub_zero]
  field_simp [sub_ne_zero.mpr hα.ne']

/-- The derivative of the truncated reflected log experiment is exactly
the compensated score. Positivity is explicit because Lean's real log at
zero is not the extended-real likelihood. -/
theorem poissonLog_deriv {α : ℝ} (ω : PoissonSpace) (M : ℕ) {v : ℝ}
    (hpos : ∀ j < M, ∀ i < (ω j).1, 0 < location α ω j i)
    (hf : poissonFeasible α ω v) :
    HasDerivAt (poissonLog α ω M) (poissonScore α ω M v) v := by
  have hterm (j : ℕ) (hj : j ∈ Finset.range M) (i : ℕ)
      (hi : i ∈ Finset.range (ω j).1) :
      HasDerivAt (fun t ↦ Real.log (1 + t / location α ω j i))
        (location α ω j i + v)⁻¹ v := by
    have hp := hpos j (Finset.mem_range.mp hj) i (Finset.mem_range.mp hi)
    have hq := hf j i (Finset.mem_range.mp hi)
    have he : 1 + v / location α ω j i =
        (location α ω j i + v) / location α ω j i := by
      field_simp [hp.ne']
    have hh := ((hasDerivAt_id v).div_const (location α ω j i)).const_add 1
    have hd := hh.log (show 1 + v / location α ω j i ≠ 0 by rw [he]; positivity)
    convert hd using 1
    · rfl
    change (location α ω j i + v)⁻¹ = 1 / location α ω j i / (1 + v / location α ω j i)
    rw [he]
    field_simp [hp.ne', hq.ne']
  have hsum := HasDerivAt.fun_sum (u := Finset.range M) (fun j hj ↦
    HasDerivAt.fun_sum (u := Finset.range (ω j).1) (hterm j hj))
  have hl := ((hasDerivAt_id v).const_mul α).mul_const ((M : ℝ) ^ (α - 1))
  convert (hsum.const_mul (α - 1)).sub hl using 1
  · rfl
  · simp [poissonScore]

/-- The limit crossing event on the canonical space. Only feasible scores
enter the second branch, so values assigned to the score elsewhere are immaterial. -/
@[expose] def poissonCrossing (α : ℝ) (S : PoissonSpace → ℝ → ℝ) (v : ℝ) :
    Set PoissonSpace :=
  {ω | ¬ poissonFeasible α ω v ∨ 0 < S ω v}

/-- Deterministic analogue of the crossing identity for an infinite process.
Feasibility is an upper ray, even without any bound on the first point. -/
theorem poisson_root_tail {α : ℝ} {ω : PoissonSpace} {S : ℝ → ℝ}
    (hs : StrictAntiOn S {v | poissonFeasible α ω v}) {u v : ℝ}
    (hu : poissonFeasible α ω u) (hz : S u = 0) :
    v < u ↔ ¬ poissonFeasible α ω v ∨ 0 < S v := by
  by_cases hv : poissonFeasible α ω v
  · rw [iff_false_intro (not_not_intro hv), false_or]
    constructor
    · intro h
      simpa [hz] using hs hv hu h
    · intro h
      by_contra! hle
      rcases hle.eq_or_lt with he | he
      · subst v
        linarith
      · linarith [hs hu hv he]
  · have h : v < u := by
      by_contra! hle
      apply hv
      intro j i hi
      linarith [hu j i hi]
    simp [hv, h]

open Classical in
/-- Cardinality of a histogram fiber, multiplied by the within-cell
permutation factors. Each bijection to labeled slots has exactly one histogram
assignment, and each assignment has the same number of bijections. -/
private theorem histogram_card_mul {I J : Type*} [Fintype I] [Fintype J]
    [DecidableEq I] [DecidableEq J]
    (k : J → ℕ) (hk : ∑ j, k j = Fintype.card I) :
    Fintype.card {f : I → J // ∀ j, Fintype.card {i // f i = j} = k j} *
      (∏ j, (k j).factorial) = (Fintype.card I).factorial := by
  classical
  let A := Σ j : J, Fin (k j)
  let H := {f : I → J // ∀ j, Fintype.card {i // f i = j} = k j}
  have hA : Fintype.card A = Fintype.card I := by simp [A, hk]
  let e : I ≃ A := Fintype.equivOfCardEq hA.symm
  let F : (I ≃ A) → H := fun g ↦ ⟨fun i ↦ (g i).1, fun j ↦ by
    let E : {i // (g i).1 = j} ≃ Fin (k j) := {
      toFun := fun i ↦ cast (congrArg (fun j ↦ Fin (k j)) i.property) (g i.val).2
      invFun := fun l ↦ ⟨g.symm ⟨j,l⟩, by simp⟩
      left_inv := by
        intro i
        apply Subtype.ext
        apply g.injective
        simp only [Equiv.apply_symm_apply]
        exact Sigma.ext i.property.symm (cast_heq _ _)
      right_inv := by
        intro l
        apply eq_of_heq
        dsimp
        exact (cast_heq _ _).trans ((Sigma.ext_iff.mp (g.apply_symm_apply ⟨j,l⟩)).2)
    }
    simpa using Fintype.card_congr E⟩
  have hf (f : H) : Fintype.card {g // F g = f} = ∏ j, (k j).factorial := by
    let E : {g // F g = f} ≃ (∀ j, {i // f.val i = j} ≃ Fin (k j)) := {
      toFun := fun g j ↦ {
        toFun := fun i ↦ cast (congrArg (fun j ↦ Fin (k j))
          ((congrArg (fun f : H ↦ f.val i.val) g.property).trans i.property))
            (g.val i.val).2
        invFun := fun l ↦ ⟨g.val.symm ⟨j,l⟩, by
          have h := congrArg (fun f : H ↦ f.val (g.val.symm ⟨j,l⟩)) g.property
          change (g.val (g.val.symm ⟨j,l⟩)).1 = _ at h
          simpa using h.symm⟩
        left_inv := by
          intro i
          apply Subtype.ext
          apply g.val.injective
          simp only [Equiv.apply_symm_apply]
          have h : (g.val i.val).1 = j :=
            (congrArg (fun f : H ↦ f.val i.val) g.property).trans i.property
          exact Sigma.ext h.symm (cast_heq _ _)
        right_inv := by
          intro l
          apply eq_of_heq
          dsimp
          exact (cast_heq _ _).trans
            ((Sigma.ext_iff.mp (g.val.apply_symm_apply ⟨j,l⟩)).2)
      }
      invFun := fun g ↦ ⟨(Equiv.sigmaFiberEquiv f.val).symm.trans
        (Equiv.sigmaCongrRight g), by
          apply Subtype.ext
          funext i
          rfl⟩
      left_inv := by
        intro g
        apply Subtype.ext
        apply Equiv.ext
        intro i
        change Sigma.mk (f.val i) _ = g.val i
        have h := congrArg (fun f : H ↦ f.val i) g.property
        change (g.val i).1 = f.val i at h
        exact Sigma.ext h.symm (cast_heq _ _)
      right_inv := by
        intro g
        funext j
        ext i
        obtain ⟨i,hi⟩ := i
        dsimp
        cases hi
        rfl
    }
    rw [Fintype.card_congr E, Fintype.card_pi]
    apply Finset.prod_congr rfl
    intro j _
    rw [Fintype.card_equiv (Fintype.equivOfCardEq (by simpa using f.property j)), f.property j]
  have hh := Fintype.card_congr (Equiv.sigmaFiberEquiv F)
  rw [Fintype.card_sigma, Finset.sum_congr rfl (fun f _ ↦ hf f),
    Finset.sum_const, nsmul_eq_mul, Fintype.card_equiv e] at hh
  simpa [H] using hh

open Classical in
private theorem categorical_mass {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    (s : IIDSample P ν) {J : Type*} [Fintype J] (C : J → Set ℝ)
    (hC : ∀ j, MeasurableSet (C j))
    (hd : Pairwise (fun j k ↦ Disjoint (C j) (C k)))
    (hc : ∀ x : ℝ, ∃ j, x ∈ C j)
    (n : ℕ) (k : J → ℕ) (hk : ∑ j, k j = n) :
    P.real {ω | ∀ j, Fintype.card {i : Fin n // s.obs i ω ∈ C j} = k j} =
      (n.factorial : ℝ) * ∏ j, (ν.real (C j)) ^ k j / ((k j).factorial : ℝ) := by
  classical
  let H := {f : Fin n → J // ∀ j, Fintype.card {i // f i = j} = k j}
  let E (f : H) : Set Ω := {ω | ∀ i : Fin n, s.obs i ω ∈ C (f.val i)}
  have hE : {ω | ∀ j, Fintype.card {i : Fin n // s.obs i ω ∈ C j} = k j} =
      ⋃ f : H, E f := by
    ext ω
    constructor
    · intro hw
      let f (i : Fin n) := (hc (s.obs i ω)).choose
      have hf (i : Fin n) : s.obs i ω ∈ C (f i) := (hc _).choose_spec
      have he (i : Fin n) (j : J) : f i = j ↔ s.obs i ω ∈ C j := by
        constructor
        · rintro rfl
          exact hf i
        · intro h
          by_contra hne
          exact Set.disjoint_left.mp (hd hne) (hf i) h
      let g : H := ⟨f, fun j ↦ by
        rw [Fintype.card_congr (Equiv.subtypeEquiv (p := fun i ↦ f i = j)
          (q := fun i : Fin n ↦ s.obs i ω ∈ C j) (Equiv.refl (Fin n)) (fun i ↦ he i j))]
        exact hw j⟩
      exact mem_iUnion.mpr ⟨g, hf⟩
    · intro hw
      obtain ⟨f,hf⟩ := mem_iUnion.mp hw
      intro j
      have he (i : Fin n) : f.val i = j ↔ s.obs i ω ∈ C j := by
        constructor
        · intro h
          simpa [h] using hf i
        · intro h
          by_contra hne
          exact Set.disjoint_left.mp (hd hne) (hf i) h
      rw [← Fintype.card_congr (Equiv.subtypeEquiv (p := fun i ↦ f.val i = j)
        (q := fun i : Fin n ↦ s.obs i ω ∈ C j) (Equiv.refl (Fin n)) he)]
      exact f.property j
  have hdE : Pairwise (fun f g ↦ Disjoint (E f) (E g)) := by
    intro f g hne
    apply Set.disjoint_left.mpr
    intro ω hf hg
    apply hne
    apply Subtype.ext
    funext i
    by_contra hi
    exact Set.disjoint_left.mp (hd hi) (hf i) (hg i)
  have heE (f : H) : E f = ⋂ i : Fin n, s.obs i ⁻¹' C (f.val i) := by
    ext ω
    simp [E]
  have hmE (f : H) : NullMeasurableSet (E f) P := by
    rw [heE]
    exact NullMeasurableSet.iInter fun i ↦
      (s.law i).aemeasurable.nullMeasurableSet_preimage (hC _)
  have hpE (f : H) : P.real (E f) = ∏ j, (ν.real (C j)) ^ k j := by
    have hi := s.independent.precomp (g := fun i : Fin n ↦ (i : ℕ)) Fin.val_injective
    rw [heE, measureReal_def, hi.meas_iInter (fun i ↦ ⟨C (f.val i), hC _, rfl⟩),
      ENNReal.toReal_prod]
    have hm (i : Fin n) : P (s.obs i ⁻¹' C (f.val i)) = ν (C (f.val i)) := by
      rw [← Measure.map_apply_of_aemeasurable (s.law i).aemeasurable (hC _), (s.law i).map_eq]
    simp_rw [hm, ← measureReal_def]
    rw [← Fintype.prod_fiberwise' f.val (fun j ↦ ν.real (C j))]
    simp [f.property]
  rw [hE, measureReal_def, measure_iUnion₀ (hdE.mono fun _ _ h ↦ h.aedisjoint) hmE,
    tsum_fintype, ENNReal.toReal_sum (fun _ _ ↦ measure_ne_top _ _)]
  simp_rw [← measureReal_def, hpE, Finset.sum_const, nsmul_eq_mul, Finset.card_univ]
  have hh := histogram_card_mul (I := Fin n) k (by simpa using hk)
  have hh' : (Fintype.card H : ℝ) * ∏ j, ((k j).factorial : ℝ) = n.factorial := by
    rw [Fintype.card_fin] at hh
    exact_mod_cast hh
  rw [← hh', Finset.prod_div_distrib]
  have hne : (∏ j, ((k j).factorial : ℝ)) ≠ 0 := by
    exact Finset.prod_ne_zero_iff.mpr fun j _ ↦ by positivity
  field_simp

/-! ## Exact finite count probabilities -/

open Classical in
/-- Joint rare-cell count masses converge to the independent Poisson masses.
The complement cell accounts for observations outside the specified boxes. -/
theorem rare_box_counts_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    (s : IIDSample P ν) {J : Type*} [Fintype J] (B : ℕ → J → Set ℝ)
    (hB : ∀ n j, MeasurableSet (B n j))
    (hd : ∀ n, Pairwise (fun j k ↦ Disjoint (B n j) (B n k)))
    (m : J → ℝ≥0) (k : J → ℕ)
    (h : ∀ j, Tendsto (fun n : ℕ ↦ (n : ℝ) * ν.real (B n j)) atTop (𝓝 (m j : ℝ))) :
    Tendsto (fun n ↦ P.real {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ s.obs i ω ∈ B n j)).card = k j})
      atTop (𝓝 (∏ j, (poissonMeasure (m j)).real {k j})) := by
  classical
  have : IsProbabilityMeasure ν := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  have ht := rare_box_mass_limit (fun n j ↦ ν.real (B n j)) (fun j ↦ (m j : ℝ)) k h
  have he : (Real.exp (-∑ j, (m j : ℝ)) * ∏ j, (m j : ℝ) ^ k j / (k j).factorial) =
      ∏ j, (poissonMeasure (m j)).real {k j} := by
    simp only [poissonMeasure_real_singleton, mul_div_assoc]
    rw [Finset.prod_mul_distrib, ← Real.exp_sum, Finset.sum_neg_distrib]
  rw [he] at ht
  refine ht.congr' ?_
  filter_upwards [eventually_ge_atTop (∑ j, k j)] with n hn
  let C : Option J → Set ℝ := fun j ↦ j.elim (⋃ j, B n j)ᶜ (B n)
  let q : Option J → ℕ := fun j ↦ j.elim (n - ∑ j, k j) k
  have hC (j : Option J) : MeasurableSet (C j) := by
    cases j with
    | none => exact (MeasurableSet.iUnion (hB n)).compl
    | some j => exact hB n j
  have hdC : Pairwise (fun j l ↦ Disjoint (C j) (C l)) := by
    intro j l hne
    cases j <;> cases l
    · exact (hne rfl).elim
    · exact disjoint_left.mpr fun x hx hy ↦ hx (mem_iUnion.mpr ⟨_,hy⟩)
    · exact disjoint_left.mpr fun x hx hy ↦ hy (mem_iUnion.mpr ⟨_,hx⟩)
    · exact hd n (fun h ↦ hne (congrArg Option.some h))
  have hc (x : ℝ) : ∃ j, x ∈ C j := by
    by_cases hx : ∃ j, x ∈ B n j
    · obtain ⟨j,hj⟩ := hx
      exact ⟨some j,hj⟩
    · exact ⟨none, by simpa [C] using hx⟩
  have hq : ∑ j, q j = n := by
    rw [Fintype.sum_option]
    simp only [q, Option.elim_none, Option.elim_some]
    omega
  have hmass := categorical_mass s C hC hdC hc n q hq
  have hcount (ω : Ω) (j : J) :
      Fintype.card {i : Fin n // s.obs i ω ∈ B n j} =
        ((Finset.range n).filter (fun i ↦ s.obs i ω ∈ B n j)).card := by
    rw [← Fintype.card_coe]
    apply Fintype.card_congr
    exact {
      toFun := fun i ↦ ⟨i.val.val, Finset.mem_filter.mpr
        ⟨Finset.mem_range.mpr i.val.isLt, i.property⟩⟩
      invFun := fun i ↦ ⟨⟨i.val, Finset.mem_range.mp (Finset.mem_filter.mp i.property).1⟩,
        (Finset.mem_filter.mp i.property).2⟩
      left_inv := fun i ↦ by ext; rfl
      right_inv := fun i ↦ by ext; rfl
    }
  have htotal (ω : Ω) : ∑ j : Option J, Fintype.card {i : Fin n // s.obs i ω ∈ C j} = n := by
    let f (i : Fin n) := (hc (s.obs i ω)).choose
    have hf (i : Fin n) : s.obs i ω ∈ C (f i) := (hc _).choose_spec
    have hcard (j : Option J) :
        Fintype.card {i : Fin n // s.obs i ω ∈ C j} = Fintype.card {i // f i = j} := by
      apply Fintype.card_congr
      refine Equiv.subtypeEquiv (Equiv.refl (Fin n)) ?_
      intro i
      change s.obs i ω ∈ C j ↔ f i = j
      constructor
      · intro h
        by_contra hne
        exact disjoint_left.mp (hdC hne) (hf i) h
      · rintro rfl
        exact hf i
    simp_rw [hcard]
    simpa only [Fintype.card_sigma, Fintype.card_fin] using
      Fintype.card_congr (Equiv.sigmaFiberEquiv f)
  have hset : {ω | ∀ j : Option J, Fintype.card {i : Fin n // s.obs i ω ∈ C j} = q j} =
      {ω | ∀ j, ((Finset.range n).filter (fun i ↦ s.obs i ω ∈ B n j)).card = k j} := by
    ext ω
    constructor
    · intro hw j
      rw [← hcount]
      exact hw (some j)
    · intro hw j
      cases j with
      | some j => exact (hcount ω j).trans (hw j)
      | none =>
        have htot := htotal ω
        rw [Fintype.sum_option] at htot
        have hs : (∑ j : J, Fintype.card {i : Fin n // s.obs i ω ∈ C (some j)}) =
            ∑ j, k j := Finset.sum_congr rfl fun j _ ↦ (hcount ω j).trans (hw j)
        rw [hs] at htot
        change _ = n - ∑ j, k j
        omega
  rw [← hset, hmass, Fintype.prod_option]
  have hp : ν.real (C none) = 1 - ∑ j, ν.real (B n j) := by
    change ν.real (⋃ j, B n j)ᶜ = _
    rw [probReal_compl_eq_one_sub (MeasurableSet.iUnion (hB n)),
      measureReal_iUnion_fintype (hd n) (hB n)]
  simp only [q, C, Option.elim_some, Option.elim_none] at *
  rw [hp]
  have hf : (n.choose (∑ j, k j) : ℝ) * ((∑ j, k j).factorial : ℝ) *
      ((n - ∑ j, k j).factorial : ℝ) = n.factorial := by
    exact_mod_cast Nat.choose_mul_factorial_mul_factorial hn
  rw [← hf]
  field_simp

/-- The canonical dyadic score limit, defined on every path by limsup.
On the full-measure set of good paths this is the actual finite limit. -/
@[expose] noncomputable def poissonScoreLimit (α : ℝ) (ω : PoissonSpace) (v : ℝ) : ℝ :=
  limsup (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop

theorem measurable_poissonScore (α : ℝ) (M : ℕ) (v : ℝ) :
    Measurable (fun ω ↦ poissonScore α ω M v) := by
  unfold poissonScore
  apply Measurable.sub _ measurable_const
  apply Measurable.const_mul
  apply Finset.measurable_sum
  intro j _
  let f (p : ℕ × (ℕ → ℝ)) : ℝ := ∑ i ∈ Finset.range p.1,
    (((j : ℝ)^α + (boxMass α j : ℝ)*Real.exp (-p.2 i))^α⁻¹ + v)⁻¹
  have hm : Measurable f := by
    apply measurable_from_prod_countable_right
    intro n
    dsimp [f]
    apply Finset.measurable_sum
    intro i _
    fun_prop
  exact hm.comp (measurable_pi_apply j)

theorem measurable_poissonScoreLimit (α v : ℝ) :
    Measurable (fun ω ↦ poissonScoreLimit α ω v) :=
  Measurable.limsup fun q ↦ measurable_poissonScore α (2^q) v

theorem measurableSet_poissonFeasible (α v : ℝ) :
    MeasurableSet {ω | poissonFeasible α ω v} := by
  have he : {ω | poissonFeasible α ω v} =
      ⋂ j : ℕ, ⋂ i : ℕ, ({ω : PoissonSpace | i < (ω j).1}ᶜ ∪
        {ω | 0 < location α ω j i + v}) := by
    ext ω
    simp [poissonFeasible, imp_iff_not_or]
  rw [he]
  apply MeasurableSet.iInter
  intro j
  apply MeasurableSet.iInter
  intro i
  apply MeasurableSet.union
  · apply MeasurableSet.compl
    exact measurableSet_lt measurable_const ((measurable_pi_apply j).fst)
  · apply measurableSet_lt measurable_const
    unfold location
    fun_prop

theorem measurableSet_poissonCrossing (α v : ℝ) :
    MeasurableSet (poissonCrossing α (poissonScoreLimit α) v) := by
  change MeasurableSet ({ω | poissonFeasible α ω v}ᶜ ∪
    {ω | 0 < poissonScoreLimit α ω v})
  apply MeasurableSet.union (measurableSet_poissonFeasible α v).compl
  exact measurableSet_lt measurable_const (measurable_poissonScoreLimit α v)

/-- Select the root as the supremum of rational strict lower cuts. The
extended-real sentinel makes the definition measurable even on bad paths. -/
@[expose] noncomputable def poissonRoot (α : ℝ) (ω : PoissonSpace) : ℝ := by
  classical
  exact (⨆ q : ℚ, if ω ∈ poissonCrossing α (poissonScoreLimit α) (q : ℝ) then
    ((q : ℝ) : EReal) else ⊥).toReal

theorem measurable_poissonRoot (α : ℝ) : Measurable (poissonRoot α) := by
  unfold poissonRoot
  apply Measurable.ereal_toReal
  apply Measurable.iSup
  intro q
  exact measurable_const.piecewise (measurableSet_poissonCrossing α q) measurable_const

/-- The rational selector agrees with any feasible strictly decreasing
score's zero on a path where such a zero exists. -/
theorem poissonRoot_eq {α : ℝ} {ω : PoissonSpace} {u : ℝ}
    (hu : poissonFeasible α ω u) (hz : poissonScoreLimit α ω u = 0)
    (hs : StrictAntiOn (poissonScoreLimit α ω) {v | poissonFeasible α ω v}) :
    poissonRoot α ω = u := by
  classical
  unfold poissonRoot
  have he : (⨆ q : ℚ, if ω ∈ poissonCrossing α (poissonScoreLimit α) (q:ℝ) then
      ((q:ℝ):EReal) else ⊥) = (u:EReal) := by
    apply le_antisymm
    · apply iSup_le
      intro q
      by_cases hq : (q:ℝ) < u
      · have hm : ω ∈ poissonCrossing α (poissonScoreLimit α) (q:ℝ) :=
          (poisson_root_tail hs hu hz).mp hq
        rw [ite_eq_left hm]
        exact EReal.coe_le_coe hq.le
      · have hm : ω ∉ poissonCrossing α (poissonScoreLimit α) (q:ℝ) :=
          fun h ↦ hq ((poisson_root_tail hs hu hz).mpr h)
        simp [hm]
    · by_contra! h
      obtain ⟨q,hq,huq⟩ := EReal.exists_rat_btwn_of_lt h
      have huq' : (q:ℝ) < u := EReal.coe_lt_coe_iff.mp huq
      have hm : ω ∈ poissonCrossing α (poissonScoreLimit α) (q:ℝ) :=
        (poisson_root_tail hs hu hz).mp huq'
      have hle := le_iSup (fun q : ℚ ↦ if ω ∈
        poissonCrossing α (poissonScoreLimit α) (q:ℝ) then ((q:ℝ):EReal) else ⊥) q
      rw [ite_eq_left hm] at hle
      exact (not_le_of_gt hq) hle
  rw [he]
  rfl

/-- The canonical measurable root of the limiting score exists almost
surely in the entire fractional regime. It is unique on the feasible
side, without requiring a process argmax theorem. -/
theorem poisson_path_limit {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α,
      poissonFeasible α ω (poissonRoot α ω) ∧
      poissonScoreLimit α ω (poissonRoot α ω) = 0 ∧
      StrictAntiOn (poissonScoreLimit α ω) {v | poissonFeasible α ω v} ∧
      ∀ v, Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop
        (𝓝 (poissonScoreLimit α ω v)) := by
  filter_upwards [poissonScore_path_convergence hα hα2,
    poisson_location_support (show 0 < α by linarith)] with ω hw hloc
  obtain ⟨S,hS,hcont⟩ := hw
  have hEq : poissonScoreLimit α ω = S := by
    funext v
    exact (hS v).limsup_eq
  obtain ⟨a,b,hab,ha,hb,hsa,hsb⟩ := score_limit_brackets hα hloc hS
  have hne : ∃ j, 0 < (ω j).1 := by
    by_contra! hn
    obtain ⟨q,hq⟩ := ((poisson_inverse_sum_diverges hα (hS 0)).eventually
      (eventually_gt_atTop (0:ℝ))).exists
    have he (j : ℕ) : (ω j).1 = 0 := by have := hn j; omega
    simp [he] at hq
  have hanti := score_limit_strictAnti hα hS hne
  let K := max |a| |b|
  have hK : 0 ≤ K := (abs_nonneg a).trans (le_max_left _ _)
  have hsub : Icc a b ⊆ {v | |v| ≤ K ∧ poissonFeasible α ω v} := by
    intro v hv
    constructor
    · apply abs_le.mpr
      constructor
      · linarith [neg_abs_le a, le_max_left |a| |b|, hv.1]
      · exact hv.2.trans ((le_abs_self b).trans (le_max_right _ _))
    · intro j i hi
      linarith [ha j i hi, hv.1]
  obtain ⟨u,hu,hzu⟩ := intermediate_value_Icc' hab.le ((hcont K hK).mono hsub)
    (show (0:ℝ) ∈ Icc (S b) (S a) from ⟨hsb.le,hsa.le⟩)
  have huf := (hsub hu).2
  have hroot : poissonRoot α ω = u := by
    apply poissonRoot_eq huf
    · rw [hEq]
      exact hzu
    · rw [hEq]
      exact hanti
  rw [hroot,hEq]
  exact ⟨huf,hzu,hanti,hS⟩

/-- Replacing one coordinate of an independent product by a fresh draw
from its marginal preserves the product law. -/
private theorem infinitePi_resample {I A : Type*} [DecidableEq I] [MeasurableSpace A]
    (μ : I → Measure A) [∀ i, IsProbabilityMeasure (μ i)] (j : I) :
    ((Measure.infinitePi μ).prod (μ j)).map
      (fun p : (I → A) × A ↦ Function.update p.1 j p.2) = Measure.infinitePi μ := by
  apply Measure.eq_infinitePi
  intro s t ht
  rw [Measure.map_apply measurable_update' (MeasurableSet.pi s.countable_toSet fun i _ ↦ ht i)]
  by_cases hj : j ∈ s
  · have he : (fun p : (I → A) × A ↦ Function.update p.1 j p.2) ⁻¹' ((s : Set I).pi t) =
        ((s.erase j : Finset I) : Set I).pi t ×ˢ t j := by
      ext p
      simp only [mem_preimage, Set.mem_pi, Finset.mem_coe, mem_prod]
      constructor
      · intro h
        refine ⟨fun i hi ↦ ?_, ?_⟩
        · simp only [Finset.mem_erase] at hi
          simpa [Function.update_of_ne hi.1] using h i hi.2
        · simpa using h j hj
      · rintro ⟨h,hj'⟩ i hi
        by_cases hne : i = j
        · subst i
          simpa using hj'
        · simpa [Function.update_of_ne hne] using h i (Finset.mem_erase.mpr ⟨hne,hi⟩)
    rw [he, Measure.prod_prod, Measure.infinitePi_pi _ (fun i _ ↦ ht i),
      Finset.prod_erase_mul _ _ hj]
  · have he : (fun p : (I → A) × A ↦ Function.update p.1 j p.2) ⁻¹' ((s : Set I).pi t) =
        (s : Set I).pi t ×ˢ (univ : Set A) := by
      ext p
      simp only [mem_preimage, Set.mem_pi, Finset.mem_coe, mem_prod, mem_univ, and_true]
      apply forall_congr'
      intro i
      constructor <;> intro h hi
      · simpa [Function.update_of_ne (show i ≠ j from fun h ↦ hj (h ▸ hi))] using h hi
      · simpa [Function.update_of_ne (show i ≠ j from fun h ↦ hj (h ▸ hi))] using h hi
    rw [he, Measure.prod_prod, measure_univ, mul_one, Measure.infinitePi_pi _ (fun i _ ↦ ht i)]

/-- A measurable event is null when every one-coordinate section is null. -/
private theorem infinitePi_null_of_sections {I A : Type*} [DecidableEq I] [MeasurableSpace A]
    (μ : I → Measure A) [∀ i, IsProbabilityMeasure (μ i)] (j : I)
    (E : Set (I → A)) (hE : MeasurableSet E)
    (hs : ∀ x, μ j {y | Function.update x j y ∈ E} = 0) :
    Measure.infinitePi μ E = 0 := by
  rw [← infinitePi_resample μ j, Measure.map_apply measurable_update' hE]
  apply Measure.measure_prod_null_of_ae_null (measurable_update' hE)
  exact ae_of_all _ hs

/-- Changing a single used mark in a fixed box changes the finite
score by precisely its one reciprocal contribution. -/
private theorem poissonScore_replace_mark {α : ℝ} (ω : PoissonSpace) (j n : ℕ)
    (hn : 0 < n) (p : ℕ → ℝ) (t u v : ℝ) {M : ℕ} (hM : j < M) :
    let w := Function.update ω j (n, Function.update p 0 t)
    let w' := Function.update ω j (n, Function.update p 0 u)
    poissonScore α w M v - poissonScore α w' M v =
      (α-1) * ((location α w j 0 + v)⁻¹ - (location α w' j 0 + v)⁻¹) := by
  dsimp only
  let w := Function.update ω j (n, Function.update p 0 t)
  let w' := Function.update ω j (n, Function.update p 0 u)
  change poissonScore α w M v - poissonScore α w' M v = _
  have hcount (k : ℕ) : (w k).1 = (w' k).1 := by
    by_cases hk : k=j
    · subst k
      simp [w,w']
    · simp [w,w', Function.update_of_ne hk]
  have he (k l : ℕ) (hk : k ≠ j ∨ l ≠ 0) : location α w k l = location α w' k l := by
    rcases hk with hk | hl
    · simp [location,w,w',Function.update_of_ne hk]
    · by_cases hk : k=j
      · subst k
        simp [location,w,w',Function.update_of_ne hl]
      · simp [location,w,w',Function.update_of_ne hk]
  unfold poissonScore
  rw [sub_sub_sub_cancel_right, ← mul_sub, ← Finset.sum_sub_distrib]
  congr 1
  rw [Finset.sum_eq_single_of_mem j (Finset.mem_range.mpr hM)]
  · have hj : (w j).1 = n := by simp [w]
    rw [hj, ← hcount j, hj, ← Finset.sum_sub_distrib]
    exact Finset.sum_eq_single_of_mem 0 (Finset.mem_range.mpr hn)
      (fun i _ hi ↦ by rw [he j i (Or.inr hi), sub_self])
  · intro k _ hk
    simp_rw [he k _ (Or.inl hk), hcount k, sub_self]

/-- The feasible zero-score event has no atom at any fixed shift.
On each nonempty box, condition on the count and all marks but its first:
that mark has a continuous law and its contribution is injective. -/
theorem poisson_score_level_no_atom {α : ℝ} (hα : 1 < α) (hα2 : α < 2) (v level : ℝ) :
    (poissonLaw α) {ω | poissonFeasible α ω v ∧ poissonScoreLimit α ω v = level} = 0 := by
  have := poissonLaw_probability α
  have := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have (j : ℕ) : IsProbabilityMeasure (boxLaw α j) := by unfold boxLaw; infer_instance
  have hnull : NullSingletonClass (expMeasure 1) := by
    unfold expMeasure gammaMeasure
    infer_instance
  let E (j : ℕ) : Set PoissonSpace := {ω | 0 < (ω j).1 ∧ poissonFeasible α ω v ∧
    Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) v) atTop (𝓝 level)}
  have hE (j : ℕ) : MeasurableSet (E j) := by
    exact (measurableSet_lt measurable_const (measurable_pi_apply j).fst).inter
      ((measurableSet_poissonFeasible α v).inter
        (measurableSet_tendsto_fun (fun q ↦ measurable_poissonScore α (2^q) v)
          measurable_const))
  have hz (j : ℕ) : poissonLaw α (E j) = 0 := by
    apply infinitePi_null_of_sections (boxLaw α) j (E j) (hE j)
    intro ω
    let F : Set (ℕ × (ℕ → ℝ)) := {b | Function.update ω j b ∈ E j}
    have hF : MeasurableSet F := measurable_update ω (hE j)
    unfold boxLaw
    apply Measure.measure_prod_null_of_ae_null hF
    apply ae_of_all
    intro n
    let G : Set (ℕ → ℝ) := {p | Function.update ω j (n,p) ∈ E j}
    have hG : MeasurableSet G := hF.preimage (by fun_prop)
    apply infinitePi_null_of_sections (fun _ : ℕ ↦ expMeasure 1) 0 G hG
    intro p
    let H : Set ℝ := {t | Function.update p 0 t ∈ G}
    have hsub : H.Subsingleton := by
      intro t ht u hu
      have ht' : (Function.update ω j (n,Function.update p 0 t)) ∈ E j := ht
      have hu' : (Function.update ω j (n,Function.update p 0 u)) ∈ E j := hu
      have hn : 0 < n := by simpa [E] using ht'.1
      let w := Function.update ω j (n,Function.update p 0 t)
      let w' := Function.update ω j (n,Function.update p 0 u)
      have htlim := ht'.2.2
      have hulim := hu'.2.2
      have hdiff := htlim.sub hulim
      rw [sub_self] at hdiff
      have he : (α-1)*((location α w j 0+v)⁻¹-(location α w' j 0+v)⁻¹) = 0 := by
        apply tendsto_nhds_unique _ hdiff
        refine tendsto_const_nhds.congr' ?_
        have hp : Tendsto (fun q : ℕ ↦ (2^q : ℕ)) atTop atTop :=
          tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
        filter_upwards [hp.eventually (eventually_gt_atTop j)] with q hq
        exact (poissonScore_replace_mark ω j n hn p t u v hq).symm
      have hinv : (location α w j 0+v)⁻¹ = (location α w' j 0+v)⁻¹ := by
        exact sub_eq_zero.mp ((mul_eq_zero.mp he).resolve_left (sub_ne_zero.mpr hα.ne'))
      have hloc : location α w j 0 = location α w' j 0 :=
        add_right_cancel (inv_injective hinv)
      have hmass : 0 < (boxMass α j : ℝ) := NNReal.coe_pos.mpr (boxMass_pos (by linarith) j)
      simp [location,w,w'] at hloc
      have htbase : 0 ≤ (j:ℝ)^α + (boxMass α j : ℝ)*Real.exp (-t) := by positivity
      have hubase : 0 ≤ (j:ℝ)^α + (boxMass α j : ℝ)*Real.exp (-u) := by positivity
      have hbase := congrArg (fun x : ℝ ↦ x^α) hloc
      rw [Real.rpow_inv_rpow htbase (by linarith : α ≠ 0),
        Real.rpow_inv_rpow hubase (by linarith : α ≠ 0)] at hbase
      have hExp : Real.exp (-t) = Real.exp (-u) := mul_left_cancel₀ hmass.ne'
        (add_left_cancel hbase)
      exact neg_injective (Real.exp_injective hExp)
    rcases H.eq_empty_or_nonempty with h | ⟨t,ht⟩
    · change expMeasure 1 H = 0
      simp [h]
    · have hle : H ⊆ {t} := fun u hu ↦ by simpa using hsub hu ht
      exact measure_mono_null hle (measure_singleton t)
  have hcover : {ω | poissonFeasible α ω v ∧ poissonScoreLimit α ω v = level} ≤ᵐ[poissonLaw α]
      ⋃ j, E j := by
    filter_upwards [poisson_path_limit hα hα2] with ω hw
    intro h
    have hne : ∃ j, 0 < (ω j).1 := by
      by_contra! hn
      obtain ⟨q,hq⟩ := ((poisson_inverse_sum_diverges hα (hw.2.2.2 0)).eventually
        (eventually_gt_atTop (0:ℝ))).exists
      have he (j : ℕ) : (ω j).1 = 0 := by have := hn j; omega
      simp [he] at hq
    obtain ⟨j,hj⟩ := hne
    exact mem_iUnion.mpr ⟨j,hj,h.1,by rw [← h.2]; exact hw.2.2.2 v⟩
  exact measure_mono_null_ae hcover (measure_iUnion_null hz)

/-- The zero-crossing boundary in particular carries no mass. -/
theorem poisson_score_no_atom {α : ℝ} (hα : 1 < α) (hα2 : α < 2) (v : ℝ) :
    (poissonLaw α) {ω | poissonFeasible α ω v ∧ poissonScoreLimit α ω v = 0} = 0 :=
  poisson_score_level_no_atom hα hα2 v 0

/-- Reflected truth distance mapped to the interval (0,R). -/
@[expose] noncomputable def scaledDistanceLaw (α R : ℝ) : Measure ℝ :=
  (distanceLaw α).map (fun d ↦ R*d)

/-- Exact density of a scaled power distance. The proof identifies the
measures by their distribution functions, using the exact strict tail. -/
theorem scaledDistanceLaw_density {α R : ℝ} (hα : 1 < α) (hR : 0 < R) :
    scaledDistanceLaw α R =
      (volume.restrict (Ioc 0 R)).withDensity
        (fun y ↦ ENNReal.ofReal (α*y^(α-1)/R^α)) := by
  have := distanceLaw_probability (show 0 < α by linarith)
  have hP : IsProbabilityMeasure (scaledDistanceLaw α R) := by
    unfold scaledDistanceLaw
    infer_instance
  have hα' : 0 < α := by linarith
  have hRp : 0 < R^α := Real.rpow_pos_of_pos hR α
  have hsupp : ∀ᵐ d ∂distanceLaw α, 0 < d ∧ d < 1 := by
    have h1 : (distanceLaw α).real (Iio 1) = 1 := by
      rw [distanceLaw_tail hα' (by norm_num) le_rfl, Real.one_rpow]
    have h2 : ∀ᵐ d ∂distanceLaw α, d < 1 := by
      rw [ae_iff]
      change distanceLaw α (Iio 1)ᶜ = 0
      rw [measure_compl measurableSet_Iio (measure_ne_top _ _), measure_univ]
      rw [measureReal_def, ENNReal.toReal_eq_one_iff] at h1
      rw [h1, tsub_self]
    have h3 : ∀ᵐ d ∂distanceLaw α, 0 < d := by
      unfold distanceLaw
      rw [ae_map_iff (by fun_prop) measurableSet_Ioi]
      exact ae_of_all _ fun t ↦ Real.exp_pos _
    filter_upwards [h2,h3] with d hd hd'
    exact ⟨hd',hd⟩
  have hstrict (a : ℝ) : (scaledDistanceLaw α R).real (Iio a) =
      if a ≤ 0 then 0 else (min a R)^α/R^α := by
    unfold scaledDistanceLaw
    rw [measureReal_def, Measure.map_apply (by fun_prop) measurableSet_Iio]
    have he : (fun d : ℝ ↦ R*d) ⁻¹' Iio a = Iio (a/R) := by
      ext d
      change R*d < a ↔ d < a/R
      rw [lt_div_iff₀ hR, mul_comm]
    rw [he, ← measureReal_def]
    split_ifs with ha
    · have hh : distanceLaw α (Iio (a/R)) = 0 := by
        apply measure_mono_null_ae _ (ae_iff.mp (hsupp.mono (fun d hd ↦ hd.1)))
        filter_upwards [hsupp] with d hd
        intro hh
        have hh' : d < a/R := hh
        linarith [div_nonpos_of_nonpos_of_nonneg ha hR.le]
      simp [measureReal_def, hh]
    · have ha' : 0 < a := lt_of_not_ge ha
      by_cases har : a ≤ R
      · rw [min_eq_left har, distanceLaw_tail hα' (div_pos ha' hR)
          ((div_le_one₀ hR).mpr har), Real.div_rpow ha'.le hR.le]
      · have huniv : distanceLaw α (Iio (a/R)) = 1 := by
          have he : Iio (a/R) =ᵐ[distanceLaw α] (univ : Set ℝ) := by
            filter_upwards [hsupp] with d hd
            simp only [mem_Iio, mem_univ, iff_true]
            exact hd.2.trans ((one_lt_div₀ hR).mpr (lt_of_not_ge har))
          rw [measure_congr he, measure_univ]
        rw [min_eq_right (le_of_not_ge har), div_self hRp.ne']
        simp [measureReal_def, huniv]
  have hatom (a : ℝ) : scaledDistanceLaw α R {a} = 0 := by
    have : NullSingletonClass (expMeasure α) := by unfold expMeasure gammaMeasure; infer_instance
    unfold scaledDistanceLaw distanceLaw
    rw [Measure.map_map (by fun_prop) (by fun_prop),
      Measure.map_apply (by fun_prop) (measurableSet_singleton a)]
    let A : Set ℝ := (fun t : ℝ ↦ R*Real.exp (-t)) ⁻¹' {a}
    change expMeasure α A = 0
    have hsub : A.Subsingleton := by
      intro t ht u hu
      have he : R * Real.exp (-t) = R * Real.exp (-u) := by
        exact ht.trans hu.symm
      exact neg_injective (Real.exp_injective (mul_left_cancel₀ hR.ne' he))
    rcases A.eq_empty_or_nonempty with he | ⟨t,ht⟩
    · simp [he]
    · exact measure_mono_null (fun u hu ↦ by simpa using hsub hu ht) (measure_singleton t)
  have hcdf (a : ℝ) : (scaledDistanceLaw α R).real (Iic a) =
      if a ≤ 0 then 0 else (min a R)^α/R^α := by
    have he : Iic a =ᵐ[scaledDistanceLaw α R] Iio a := by
      filter_upwards [show ∀ᵐ x ∂scaledDistanceLaw α R, x ≠ a from by
        rw [ae_iff]; simpa using hatom a] with x hx
      simp only [mem_Iic, mem_Iio]
      exact le_iff_lt_or_eq.trans (by simp [hx])
    rw [measureReal_def, measure_congr he, ← measureReal_def, hstrict]
  apply Measure.ext_of_Iic
  intro a
  rw [withDensity_apply _ measurableSet_Iic, Measure.restrict_restrict measurableSet_Iic]
  have hres : Iic a ∩ Ioc (0:ℝ) R = Ioc 0 (min a R) := by ext y; simp [and_left_comm]
  rw [hres]
  by_cases ha : a ≤ 0
  · have he : Ioc (0:ℝ) (min a R) = ∅ := Ioc_eq_empty_of_le (min_le_left a R |>.trans ha)
    rw [he, Measure.restrict_empty, lintegral_zero_measure]
    have h := hcdf a
    rw [ite_eq_left ha, measureReal_def, ENNReal.toReal_eq_zero_iff] at h
    exact h.resolve_right (measure_ne_top _ _)
  · have Hb : 0 < min a R := lt_min (lt_of_not_ge ha) hR
    have hi : IntegrableOn (fun y : ℝ ↦ α*y^(α-1)/R^α) (Ioc 0 (min a R)) := by
      have hcont : Continuous (fun y : ℝ ↦ α*y^(α-1)/R^α) :=
        (continuous_const.mul (continuous_id.rpow_const fun _ ↦ Or.inr (by linarith))).div_const _
      exact (hcont.intervalIntegrable 0 (min a R)).1
    have hnon : ∀ᵐ y ∂volume.restrict (Ioc 0 (min a R)), 0 ≤ α*y^(α-1)/R^α := by
      filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
      exact div_nonneg (mul_nonneg hα'.le (Real.rpow_nonneg hy.1.le _)) hRp.le
    rw [← ofReal_integral_eq_lintegral_ofReal hi hnon, ← intervalIntegral.integral_of_le Hb.le,
      intervalIntegral.integral_div, power_tail_integral hα']
    have h := hcdf a
    rw [ite_eq_right ha] at h
    rw [← h, measureReal_def, ENNReal.ofReal_toReal (measure_ne_top _ _)]

/-- On any positive tail window the scaled distance law has the exact
power-density inverse moments (before subtraction of their means). -/
theorem scaledDistance_tail_moment {α R M : ℝ} (hα : 1 < α)
    (hM : 0 < M) (hMR : M ≤ R) (k : ℕ) :
    (∫ y in Ioi M, (y⁻¹)^k ∂scaledDistanceLaw α R) =
      α/R^α * (∫ y in M..R, y^(α-1-(k:ℝ))) := by
  have hR := hM.trans_le hMR
  have hRp : 0 < R^α := Real.rpow_pos_of_pos hR α
  rw [scaledDistanceLaw_density hα hR, restrict_withDensity measurableSet_Ioi,
    Measure.restrict_restrict measurableSet_Ioi]
  have he : Ioi M ∩ Ioc (0:ℝ) R = Ioc M R := by
    ext y
    simp only [mem_inter_iff, mem_Ioi, mem_Ioc]
    constructor
    · exact fun h ↦ ⟨h.1,h.2.2⟩
    · exact fun h ↦ ⟨h.1,hM.trans h.1,h.2⟩
  rw [he, integral_withDensity_eq_integral_toReal_smul (by fun_prop)
    (ae_of_all _ fun y ↦ ENNReal.ofReal_lt_top) _]
  rw [← intervalIntegral.integral_of_le hMR, ← intervalIntegral.integral_const_mul]
  simp only [intervalIntegral.integral_of_le hMR]
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
  have hy0 : 0 < y := hM.trans hy.1
  rw [ENNReal.toReal_ofReal (div_nonneg (mul_nonneg (by linarith)
    (Real.rpow_nonneg hy0.le _)) hRp.le), smul_eq_mul]
  have hp : (y⁻¹)^k = y ^ (-(k:ℝ)) := by
    rw [Real.rpow_neg hy0.le, Real.rpow_natCast, inv_pow]
  rw [hp, div_mul_eq_mul_div, mul_assoc, ← Real.rpow_add hy0]
  ring_nf

/-- The exact inverse first moment on the tail. -/
theorem scaledDistance_tail_first {α R M : ℝ} (hα : 1 < α)
    (hM : 0 < M) (hMR : M ≤ R) :
    (∫ y in Ioi M, y⁻¹ ∂scaledDistanceLaw α R) =
      α/R^α * ((R^(α-1)-M^(α-1))/(α-1)) := by
  simpa only [pow_one, Nat.cast_one, show α-1-1 = α-2 by ring] using
    (scaledDistance_tail_moment hα hM hMR 1).trans (by
      rw [Nat.cast_one, show α-1-1 = α-2 by ring, integral_rpow (Or.inl (by linarith)),
        show α-2+1 = α-1 by ring])

/-- The inverse second moment gives the actual sample-side tail bound,
not merely the deterministic integral. -/
theorem scaledDistance_tail_second {α R M : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (hM : 0 < M) (hMR : M ≤ R) :
    (∫ y in Ioi M, (y⁻¹)^2 ∂scaledDistanceLaw α R) ≤
      α/R^α * (M^(α-2)/(2-α)) := by
  rw [scaledDistance_tail_moment hα hM hMR 2, Nat.cast_ofNat,
    show α-1-2 = α-3 by ring]
  exact mul_le_mul_of_nonneg_left (inverse_square_tail_bound hα2 hM hMR)
    (div_nonneg (by linarith) (Real.rpow_nonneg (hM.le.trans hMR) _))

/-- Inverse distance truncated from below, avoiding the singularity at zero. -/
@[expose] noncomputable def tailInverse (M : ℝ) (y : ℝ) : ℝ :=
  (Ioi M).indicator (fun y : ℝ ↦ y⁻¹) y

theorem measurable_tailInverse (M : ℝ) : Measurable (tailInverse M) :=
  (measurable_inv).indicator measurableSet_Ioi

theorem tailInverse_memLp {M : ℝ} (hM : 0 < M) (μ : Measure ℝ) [IsFiniteMeasure μ] :
    MemLp (tailInverse M) 2 μ := by
  apply memLp_of_bounded (a := 0) (b := M⁻¹) _ (measurable_tailInverse M).aestronglyMeasurable
  filter_upwards with y
  by_cases hy : M < y
  · rw [tailInverse, indicator_of_mem hy]
    exact ⟨inv_nonneg.mpr (hM.trans hy).le, (inv_le_inv₀ (hM.trans hy) hM).mpr hy.le⟩
  · rw [tailInverse, indicator_of_notMem hy]
    exact ⟨le_rfl, inv_nonneg.mpr hM.le⟩

theorem tailInverse_integral {α R M : ℝ} (hα : 1 < α) (hM : 0 < M) (hMR : M ≤ R) :
    (∫ y, tailInverse M y ∂scaledDistanceLaw α R) =
      α/R^α * ((R^(α-1)-M^(α-1))/(α-1)) := by
  unfold tailInverse
  rw [integral_indicator measurableSet_Ioi, scaledDistance_tail_first hα hM hMR]

theorem tailInverse_second {α R M : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (hM : 0 < M) (hMR : M ≤ R) :
    (∫ y, (tailInverse M y)^2 ∂scaledDistanceLaw α R) ≤
      α/R^α * (M^(α-2)/(2-α)) := by
  have he : (fun y ↦ (tailInverse M y)^2) = (Ioi M).indicator (fun y : ℝ ↦ (y⁻¹)^2) := by
    funext y
    by_cases hy : y ∈ Ioi M <;> simp [tailInverse, hy]
  rw [he, integral_indicator measurableSet_Ioi]
  exact scaledDistance_tail_second hα hα2 hM hMR

/-- The shift correction in a far-window inverse summand is of order
inverse distance squared. -/
theorem shifted_inverse_error {M y v : ℝ} (hM : 0 < M) (hMv : 2*|v| ≤ M)
    (hy : M < y) :
    |(y+v)⁻¹-y⁻¹| ≤ 2*|v| * (y⁻¹)^2 := by
  have hy0 := hM.trans hy
  have hleft : y/2 ≤ y+v := by linarith [(abs_le.mp (le_refl |v|)).1]
  have hp : 0 < y+v := (by positivity : 0 < y/2).trans_le hleft
  have he : (y+v)⁻¹-y⁻¹ = -v / ((y+v)*y) := by field_simp; ring
  rw [he, abs_div, abs_neg, abs_of_pos (mul_pos hp hy0)]
  have hd : y^2/2 ≤ (y+v)*y := by nlinarith [mul_le_mul_of_nonneg_right hleft hy0.le]
  calc
    _ ≤ |v|/(y^2/2) := div_le_div_of_nonneg_left (abs_nonneg _) (by positivity) hd
    _ = _ := by field_simp

/-- The score limits already proved pointwise are uniform on every bounded
shift set; this is useful for integrating back to the log experiment. -/
private theorem poissonScore_uniform_path {α : ℝ} (hα : 1 < α)
    (ω : PoissonSpace)
    (hloc : ∀ (j i : ℕ), (j : ℝ) < location α ω j i ∧ location α ω j i < (j : ℝ)+1)
    (hc : Summable (fun j : ℕ ↦ (((ω (j+1)).1 : ℝ) / ((j+1 : ℕ) : ℝ)^2)))
    {z : ℝ} (hz : Tendsto (fun q : ℕ ↦ poissonScore α ω (2^q) 0) atTop (𝓝 z))
    {K : ℝ} (hK : 0 ≤ K) :
    TendstoUniformlyOn (fun q : ℕ ↦ poissonScore α ω (2^q))
      (poissonScoreLimit α ω) atTop {v | |v| ≤ K} := by
  have he (v : ℝ) : poissonScoreLimit α ω v =
      z + (α-1)*(∑' j, scoreShift α ω j v) :=
    (poissonScore_shift_limit ω hloc hc hz v).limsup_eq
  have hu := scoreShift_uniform ω hloc hc hK
  rw [Metric.tendstoUniformlyOn_iff] at hu ⊢
  intro ε hε
  have hp : Tendsto (fun q : ℕ ↦ (2^q:ℕ)) atTop atTop :=
    tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
  have hε' : 0 < ε/(2*(α-1)) := div_pos hε (by linarith)
  have hzero := Metric.tendsto_nhds.mp hz (ε/2) (by linarith)
  filter_upwards [hzero,hp.eventually (hu _ hε')] with q hq hs v hv
  rw [he, Real.dist_eq]
  have hq' : |z-poissonScore α ω (2^q) 0| < ε/2 := by
    rw [abs_sub_comm]
    simpa only [Real.dist_eq] using hq
  have hs' : |(∑' j, scoreShift α ω j v) -
      ∑ j ∈ Finset.range (2^q), scoreShift α ω j v| < ε/(2*(α-1)) := by
    simpa only [Real.dist_eq] using hs v hv
  have h : z+(α-1)*(∑' j, scoreShift α ω j v)-poissonScore α ω (2^q) v =
      (z-poissonScore α ω (2^q) 0) +
        (α-1)*((∑' j, scoreShift α ω j v) -
          ∑ j ∈ Finset.range (2^q), scoreShift α ω j v) := by
    simp only [poissonScore, scoreShift, Finset.sum_sub_distrib, add_zero]
    ring
  rw [h]
  calc
    _ ≤ |z-poissonScore α ω (2^q) 0| +
        |(α-1)*((∑' j, scoreShift α ω j v) -
          ∑ j ∈ Finset.range (2^q), scoreShift α ω j v)| := abs_add_le _ _
    _ < ε := by
      rw [abs_mul, abs_of_pos (sub_pos.mpr hα)]
      have hm := mul_lt_mul_of_pos_left hs' (sub_pos.mpr hα)
      have he : (α-1)*(ε/(2*(α-1))) = ε/2 := by
        field_simp [sub_ne_zero.mpr hα.ne']
      rw [he] at hm
      linarith

/-- The feasible side contains the entire segment between two feasible points. -/
private theorem feasible_uIcc {α : ℝ} {ω : PoissonSpace} {a b : ℝ}
    (ha : poissonFeasible α ω a) (hb : poissonFeasible α ω b) :
    ∀ v ∈ uIcc a b, poissonFeasible α ω v := by
  intro v hv j i hi
  have hmin : -location α ω j i < min a b := lt_min (by linarith [ha j i hi])
    (by linarith [hb j i hi])
  linarith [hmin.trans_le hv.1]

private theorem score_continuousOn_uIcc {α : ℝ} {ω : PoissonSpace}
    (hcont : ∀ K ≥ 0, ContinuousOn (poissonScoreLimit α ω)
      {v | |v| ≤ K ∧ poissonFeasible α ω v})
    {a b : ℝ} (ha : poissonFeasible α ω a) (hb : poissonFeasible α ω b) :
    ContinuousOn (poissonScoreLimit α ω) (uIcc a b) := by
  let K := max |a| |b|
  apply (hcont K ((abs_nonneg a).trans (le_max_left _ _))).mono
  intro v hv
  refine ⟨?_,feasible_uIcc ha hb v hv⟩
  apply abs_le.mpr
  constructor
  · have h₁ : -K ≤ a := by dsimp [K]; linarith [neg_abs_le a,le_max_left |a| |b|]
    have h₂ : -K ≤ b := by dsimp [K]; linarith [neg_abs_le b,le_max_right |a| |b|]
    exact (le_min h₁ h₂).trans hv.1
  · exact hv.2.trans (max_le ((le_abs_self a).trans (le_max_left _ _))
      ((le_abs_self b).trans (le_max_right _ _)))

/-- The genuine feasible-side log experiment is the integral of the
limiting score, normalized to be zero at the truth. -/
@[expose] noncomputable def poissonLogLimit (α : ℝ) (ω : PoissonSpace) (v : ℝ) : ℝ :=
  ∫ x in (0:ℝ)..v, poissonScoreLimit α ω x

/-- The reflected Poisson log likelihood converges on the feasible side,
and its unique global maximizer is the canonical score root. This proves
the identification with the reflected lower-endpoint argmax, without
claiming a finite real log across support contact. -/
theorem poissonLog_argmax_ae {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α,
      (∀ v, poissonFeasible α ω v →
        Tendsto (fun q : ℕ ↦ poissonLog α ω (2^q) v) atTop
          (𝓝 (poissonLogLimit α ω v))) ∧
      poissonFeasible α ω (poissonRoot α ω) ∧
      (∀ v, poissonFeasible α ω v → v ≠ poissonRoot α ω →
        poissonLogLimit α ω v < poissonLogLimit α ω (poissonRoot α ω)) := by
  filter_upwards [poisson_path_limit hα hα2,poissonScore_path_convergence hα hα2,
    poisson_location_support (show 0 < α by linarith),
    poisson_ae_inverse_square_counts hα hα2] with ω hw hpath hloc hc
  obtain ⟨S,hS,hcont⟩ := hpath
  have he : poissonScoreLimit α ω = S := funext fun v ↦ (hS v).limsup_eq
  have hcont' : ∀ K ≥ 0, ContinuousOn (poissonScoreLimit α ω)
      {v | |v| ≤ K ∧ poissonFeasible α ω v} := by rw [he]; exact hcont
  have hf0 : poissonFeasible α ω 0 := by
    intro j i _
    simpa using (Nat.cast_nonneg j).trans_lt (hloc j i).1
  have hint {a b : ℝ} (ha : poissonFeasible α ω a) (hb : poissonFeasible α ω b) :
      IntervalIntegrable (poissonScoreLimit α ω) volume a b :=
    (score_continuousOn_uIcc hcont' ha hb).intervalIntegrable
  refine ⟨?_,hw.1,?_⟩
  · intro v hv
    have hsub : uIcc 0 v ⊆ {x : ℝ | |x| ≤ |v|} := by
      intro x hx
      exact abs_le.mpr ⟨(le_min (by simp) (neg_abs_le v)).trans hx.1,
        hx.2.trans (max_le (abs_nonneg v) (le_abs_self v))⟩
    have hu := (poissonScore_uniform_path hα ω hloc hc (hw.2.2.2 0) (abs_nonneg v)).mono hsub
    have hder (q : ℕ) (x : ℝ) (hx : x ∈ uIcc 0 v) :
        HasDerivAt (poissonLog α ω (2^q)) (poissonScore α ω (2^q) x) x :=
      poissonLog_deriv ω (2^q) (fun j _ i _ ↦ (Nat.cast_nonneg j).trans_lt (hloc j i).1)
        (feasible_uIcc hf0 hv x hx)
    have hci (q : ℕ) : ContinuousOn (poissonScore α ω (2^q)) (uIcc 0 v) := by
      unfold poissonScore
      apply ContinuousOn.sub _ continuousOn_const
      apply ContinuousOn.const_mul
      apply continuousOn_finsetSum
      intro j _
      apply continuousOn_finsetSum
      intro i hi
      exact (continuousOn_const.add continuousOn_id).inv₀
        (fun x hx ↦ (feasible_uIcc hf0 hv x hx j i (Finset.mem_range.mp hi)).ne')
    have hfinite (q : ℕ) : (∫ x in (0:ℝ)..v, poissonScore α ω (2^q) x) =
        poissonLog α ω (2^q) v := by
      rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (hder q) (hci q).intervalIntegrable]
      simp [poissonLog]
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hε' : 0 < ε/(|v|+1) := div_pos hε (by positivity)
    filter_upwards [(Metric.tendstoUniformlyOn_iff.mp hu _ hε')] with q hq
    rw [← hfinite, poissonLogLimit, Real.dist_eq, ← Real.norm_eq_abs,
      ← intervalIntegral.integral_sub (hci q).intervalIntegrable (hint hf0 hv)]
    have hb := intervalIntegral.norm_integral_le_of_norm_le_const (f := fun x ↦
      poissonScore α ω (2^q) x - poissonScoreLimit α ω x) (C := ε/(|v|+1))
      (a:=0) (b:=v) (fun x hx ↦ by
        have hh := hq x (uIoc_subset_uIcc hx)
        rw [Real.dist_eq,abs_sub_comm,← Real.norm_eq_abs] at hh
        exact hh.le)
    apply hb.trans_lt
    rw [sub_zero,div_mul_eq_mul_div]
    apply (div_lt_iff₀ (by positivity : 0 < |v|+1)).mpr
    nlinarith
  · intro v hv hne
    let u := poissonRoot α ω
    have hfu : poissonFeasible α ω u := hw.1
    have hroot : poissonScoreLimit α ω u = 0 := hw.2.1
    have hanti := hw.2.2.1
    have hdiff : poissonLogLimit α ω u - poissonLogLimit α ω v =
        ∫ x in v..u, poissonScoreLimit α ω x := by
      unfold poissonLogLimit
      have hh := intervalIntegral.integral_add_adjacent_intervals (hint hf0 hv) (hint hv hfu)
      linarith
    apply sub_pos.mp
    rw [hdiff]
    rcases lt_or_gt_of_ne hne with hlt | hgt
    · have hci := score_continuousOn_uIcc hcont' hv hfu
      rw [uIcc_of_le hlt.le] at hci
      apply intervalIntegral.integral_pos hlt hci
      · intro x hx
        have hxf := feasible_uIcc hv hfu x (Icc_subset_uIcc (Ioc_subset_Icc_self hx))
        rcases hx.2.eq_or_lt with rfl | hxu
        · rw [hroot]
        · have hh := hanti hxf hfu hxu
          linarith
      · refine ⟨v,⟨le_rfl,hlt.le⟩,?_⟩
        have hh := hanti hv hfu hlt
        linarith
    · rw [intervalIntegral.integral_symm, ← intervalIntegral.integral_neg]
      have hci := score_continuousOn_uIcc hcont' hfu hv
      rw [uIcc_of_le hgt.le] at hci
      apply intervalIntegral.integral_pos hgt hci.neg
      · intro x hx
        have hxf := feasible_uIcc hfu hv x (Icc_subset_uIcc (Ioc_subset_Icc_self hx))
        have hh := hanti hfu hxf hx.1
        change 0 ≤ -poissonScoreLimit α ω x
        linarith
      · refine ⟨v,⟨hgt.le,le_rfl⟩,?_⟩
        have hh := hanti hfu hv hgt
        change 0 < -poissonScoreLimit α ω v
        linarith

/-- The exponentiated limit experiment is defined on the whole real
line, with zero likelihood at and beyond support contact. -/
@[expose] noncomputable def poissonLikelihoodLimit (α : ℝ) (ω : PoissonSpace) (v : ℝ) : ℝ := by
  classical
  exact if poissonFeasible α ω v then Real.exp (poissonLogLimit α ω v) else 0

/-- The score root is almost surely the unique global maximizer of the
reflected Poisson likelihood, including infeasible endpoint shifts. -/
theorem poissonLikelihood_argmax_ae {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α, ∀ v : ℝ,
      IsMaxOn (poissonLikelihoodLimit α ω) univ v ↔ v = poissonRoot α ω := by
  filter_upwards [poissonLog_argmax_ae hα hα2] with ω hw
  have hroot := hw.2.1
  have hstrict (v : ℝ) (hne : v ≠ poissonRoot α ω) :
      poissonLikelihoodLimit α ω v < poissonLikelihoodLimit α ω (poissonRoot α ω) := by
    unfold poissonLikelihoodLimit
    rw [ite_eq_left hroot]
    split_ifs with hv
    · exact Real.exp_lt_exp.mpr (hw.2.2 v hv hne)
    · exact Real.exp_pos _
  intro v
  constructor
  · intro h
    by_contra hne
    exact (hstrict v hne).not_ge (h (mem_univ _))
  · rintro rfl
    intro a _
    by_cases he : a = poissonRoot α ω
    · rw [he]; exact le_rfl
    · exact (hstrict a he).le

/-- Exponentiated finite Poisson windows, with support violations kept
separate from the real logarithm. -/
@[expose] noncomputable def poissonLikelihoodCut (α : ℝ) (ω : PoissonSpace) (M : ℕ)
    (v : ℝ) : ℝ := by
  classical
  exact if ∀ j < M, ∀ i < (ω j).1, 0 < location α ω j i+v then
    Real.exp (poissonLog α ω M v) else 0

/-- Pointwise convergence of the exponentiated Poisson experiment on
the entire line, including at support contact. -/
theorem poissonLikelihood_limit_ae {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    ∀ᵐ ω ∂poissonLaw α, ∀ v,
      Tendsto (fun q : ℕ ↦ poissonLikelihoodCut α ω (2^q) v) atTop
        (𝓝 (poissonLikelihoodLimit α ω v)) := by
  filter_upwards [poissonLog_argmax_ae hα hα2] with ω hw
  intro v
  by_cases hf : poissonFeasible α ω v
  · unfold poissonLikelihoodLimit
    rw [ite_eq_left hf]
    have ht := Real.continuous_exp.continuousAt.tendsto.comp (hw.1 v hf)
    refine ht.congr ?_
    intro q
    unfold poissonLikelihoodCut
    rw [ite_eq_left (fun j _ i hi ↦ hf j i hi)]
    rfl
  · unfold poissonLikelihoodLimit
    rw [ite_eq_right hf]
    apply tendsto_const_nhds.congr'
    have hb : ∃ j i, i < (ω j).1 ∧ location α ω j i+v ≤ 0 := by
      unfold poissonFeasible at hf
      push Not at hf
      exact hf
    obtain ⟨j,i,hi,hb⟩ := hb
    have hp : Tendsto (fun q : ℕ ↦ (2^q:ℕ)) atTop atTop :=
      tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
    filter_upwards [hp.eventually (eventually_gt_atTop j)] with q hq
    unfold poissonLikelihoodCut
    rw [ite_eq_right (fun h ↦ (not_lt_of_ge hb) (h j hq i hi))]

end Asymptotics.Endpoint

end
