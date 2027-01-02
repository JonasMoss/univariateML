module

public import Asymptotics.Uniform.Cutoff
public import Asymptotics.Uniform.MonotoneRatio
import TauCeti.MeasureTheory.Integral.Pi
import Mathlib.Tactic

set_option linter.style.header false

/-! # One-parameter exponential families: a cutoff for every sample size

Let `ν` be a measure on `X`, `T : X → ℝ` a statistic and
`Z η = ∫ exp (η T) dν`. The full family has the densities `exp (η T) / Z η` for all real `η`
with `0 < Z η < ∞`. The natural parameter set need not be open, and may be a single point.

**Closure.** As `η` runs to the end of the natural parameter set the laws may converge to the
base measure conditioned on `T` being at an end of its range. These limit laws are added as
members of their own.

* `Member.upper b` is `ν` conditioned on `T = b`, where `T ≤ b` almost everywhere and
  `{T = b}` has positive finite mass.
* `Member.lower a` is the same at a lower end.

Limits at finite ends of the natural parameter set are natural members already.
The truth may be any member, natural or at an end.

`lrStat_tail` proves `P (D > c) ≤ 2 exp (-c / 2)` for the likelihood ratio statistic of the full
parameter over the closure, for every sample size, truth and `c ≥ 0`.
`lrStat_tail_fiber` is the same for any function of the parameter and any submodel that
contains the truth. `valid_two_log_forty` says that `c = 2 log 40 = 7.38` is uniformly
valid at level `0.05`.

This is the proposition in `dev/research/uniform-wilks/rare.md`.

## Deviations

* The written proof uses `D / 2 = n KL (mean, μ)`. Here `D` is defined by the suprema and this
  identity is neither used nor proved.
* If `T` has a finite end `b` without an atom of `ν`, the laws may converge to a law with `T = b`
  that has no density. It is not a member here. It has likelihood zero for almost every
  sample from the members, but it is not covered as a truth.
* An undefined statistic counts as a rejection, see `Asymptotics.Uniform.lrStat`.
-/

public section

open Set MeasureTheory Filter
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.ExpTail

/-- Parameters of the closed family: natural ones and the laws at the two ends. -/
inductive Member where
  | natural (η : ℝ)
  | upper (b : ℝ)
  | lower (a : ℝ)

variable {X : Type*} [MeasurableSpace X]

/-- The normalizer `∫ exp (η T) dν`. -/
@[expose] noncomputable def normalizer (ν : Measure X) (T : X → ℝ) (η : ℝ) : ℝ≥0∞ :=
  ∫⁻ x, ENNReal.ofReal (Real.exp (η * T x)) ∂ν

/-- The density of a member as a function of the value of `T`. -/
@[expose] noncomputable def weight (ν : Measure X) (T : X → ℝ) : Member → ℝ → ℝ≥0∞
  | .natural η, t => ENNReal.ofReal (Real.exp (η * t)) / normalizer ν T η
  | .upper b, t => if t = b then (ν {x | T x = b})⁻¹ else 0
  | .lower a, t => if t = a then (ν {x | T x = a})⁻¹ else 0

/-- The closed family: which parameters give a probability law. -/
@[expose] def closedFamily (ν : Measure X) (T : X → ℝ) : Set Member :=
  {m | match m with
    | .natural η => normalizer ν T η ≠ 0 ∧ normalizer ν T η ≠ ∞
    | .upper b => (∀ᵐ x ∂ν, T x ≤ b) ∧ ν {x | T x = b} ≠ 0 ∧ ν {x | T x = b} ≠ ∞
    | .lower a => (∀ᵐ x ∂ν, a ≤ T x) ∧ ν {x | T x = a} ≠ 0 ∧ ν {x | T x = a} ≠ ∞}

/-- The law of one observation. -/
@[expose] noncomputable def law (ν : Measure X) (T : X → ℝ) (m : Member) : Measure X :=
  ν.withDensity fun x ↦ weight ν T m (T x)

/-- The log likelihood of a sample. -/
@[expose] noncomputable def logLik {ι : Type*} [Fintype ι] (ν : Measure X) (T : X → ℝ)
    (x : ι → X) (m : Member) : EReal :=
  ENNReal.log (∏ i, weight ν T m (T (x i)))

variable {ν : Measure X} {T : X → ℝ} {m m₀ : Member}

theorem measurable_weight (m : Member) : Measurable (weight ν T m) := by
  cases m with
  | natural η => exact (by fun_prop : Measurable fun t : ℝ ↦
      ENNReal.ofReal (Real.exp (η * t))).div_const _
  | upper b => exact Measurable.ite (measurableSet_singleton b) measurable_const measurable_const
  | lower a => exact Measurable.ite (measurableSet_singleton a) measurable_const measurable_const

private theorem lintegral_atom (hT : Measurable T) {b : ℝ} (h0 : ν {x | T x = b} ≠ 0)
    (h1 : ν {x | T x = b} ≠ ∞) :
    ∫⁻ x, (if T x = b then (ν {x | T x = b})⁻¹ else 0) ∂ν = 1 := by
  have he : (fun x ↦ if T x = b then (ν {x | T x = b})⁻¹ else 0) =
      {x | T x = b}.indicator fun _ ↦ (ν {x | T x = b})⁻¹ := by
    ext x; simp [indicator_apply]
  have hs : MeasurableSet {x | T x = b} := hT (measurableSet_singleton b)
  rw [he, lintegral_indicator_const hs, ENNReal.inv_mul_cancel h0 h1]

theorem lintegral_weight (hT : Measurable T) (hm : m ∈ closedFamily ν T) :
    ∫⁻ x, weight ν T m (T x) ∂ν = 1 := by
  cases m with
  | natural η =>
    simp only [weight, div_eq_mul_inv]
    rw [lintegral_mul_const _ (by fun_prop)]
    exact ENNReal.mul_inv_cancel hm.1 hm.2
  | upper b => exact lintegral_atom hT hm.2.1 hm.2.2
  | lower a => exact lintegral_atom hT hm.2.1 hm.2.2

theorem isProbabilityMeasure_law (hT : Measurable T) (hm : m ∈ closedFamily ν T) :
    IsProbabilityMeasure (law ν T m) :=
  ⟨by rw [law, withDensity_apply _ MeasurableSet.univ, setLIntegral_univ, lintegral_weight hT hm]⟩

/-- No member has a larger density on an end of the range than the law at that end. -/
private theorem weight_le_inv (hT : Measurable T) (hm : m ∈ closedFamily ν T) (b : ℝ) :
    weight ν T m b ≤ (ν {x | T x = b})⁻¹ := by
  rw [ENNReal.le_inv_iff_mul_le]
  calc weight ν T m b * ν {x | T x = b} = ∫⁻ x in {x | T x = b}, weight ν T m (T x) ∂ν := by
        have hs : MeasurableSet {x | T x = b} := hT (measurableSet_singleton b)
        rw [setLIntegral_congr_fun (g := fun _ ↦ weight ν T m b) hs
          fun x hx ↦ by rw [show T x = b from hx], setLIntegral_const]
    _ ≤ ∫⁻ x, weight ν T m (T x) ∂ν := setLIntegral_le_lintegral _ _
    _ = 1 := lintegral_weight hT hm

/-- The range of `T` is respected by all end members at once. -/
private theorem ae_range : ∀ᵐ x ∂ν, (∀ b, .upper b ∈ closedFamily ν T → T x ≤ b) ∧
    ∀ a, .lower a ∈ closedFamily ν T → a ≤ T x := by
  refine Filter.Eventually.and ?_ ?_
  · by_cases h : ∃ b, .upper b ∈ closedFamily ν T
    · obtain ⟨b, hb⟩ := h
      filter_upwards [hb.1] with x hx b' hb'
      refine hx.trans (not_lt.mp fun hlt ↦ hb.2.1 (measure_mono_null ?_ (ae_iff.mp hb'.1)))
      exact fun y (hy : T y = b) ↦ not_le.mpr (hlt.trans_eq hy.symm)
    · exact ae_of_all _ fun x b hb ↦ (h ⟨b, hb⟩).elim
  · by_cases h : ∃ a, .lower a ∈ closedFamily ν T
    · obtain ⟨a, ha⟩ := h
      filter_upwards [ha.1] with x hx a' ha'
      refine le_trans (not_lt.mp fun hlt ↦ ha.2.1 (measure_mono_null ?_ (ae_iff.mp ha'.1))) hx
      exact fun y (hy : T y = a) ↦ not_le.mpr (hy.trans_lt hlt)
    · exact ae_of_all _ fun x a ha ↦ (h ⟨a, ha⟩).elim

variable {ι : Type*} [Fintype ι]

private theorem prod_ite_end {t : ι → ℝ} {b : ℝ} (ht : ∀ i, t i ≤ b) (k : ℝ≥0∞) :
    ∏ i, (if t i = b then k else 0) =
      if Fintype.card ι * b ≤ ∑ i, t i then k ^ Fintype.card ι else 0 := by
  have hs : ∑ i : ι, b = Fintype.card ι * b := by simp
  by_cases h : ∀ i, t i = b
  · simp [h]
  · obtain ⟨j, hj⟩ := not_forall.mp h
    have hlt : ∑ i, t i < Fintype.card ι * b := by
      rw [← hs]
      exact Finset.sum_lt_sum (fun i _ ↦ ht i) ⟨j, Finset.mem_univ j, (ht j).lt_of_ne hj⟩
    rw [ite_eq_right hlt.not_ge, Finset.prod_eq_zero (Finset.mem_univ j) (ite_eq_right hj)]

private theorem prod_ite_start {t : ι → ℝ} {a : ℝ} (ht : ∀ i, a ≤ t i) (k : ℝ≥0∞) :
    ∏ i, (if t i = a then k else 0) =
      if ∑ i, t i ≤ Fintype.card ι * a then k ^ Fintype.card ι else 0 := by
  have := prod_ite_end (t := fun i ↦ -t i) (b := -a) (fun i ↦ neg_le_neg (ht i)) k
  simpa only [neg_inj, mul_neg, Finset.sum_neg_distrib, neg_le_neg_iff] using this

/-- The ratio of sample likelihoods against a natural truth, as a function of the sum of `T`. -/
private noncomputable def ratio (ν : Measure X) (T : X → ℝ) (η₀ : ℝ) (n : ℕ) :
    Member → ℝ → ℝ≥0∞
  | .natural η, s => ENNReal.ofReal (Real.exp ((η - η₀) * s)) *
      (normalizer ν T η₀ / normalizer ν T η) ^ n
  | .upper b, s => if n * b ≤ s then
      ((ν {x | T x = b})⁻¹ * (weight ν T (.natural η₀) b)⁻¹) ^ n else 0
  | .lower a, s => if s ≤ n * a then
      ((ν {x | T x = a})⁻¹ * (weight ν T (.natural η₀) a)⁻¹) ^ n else 0

private theorem ratio_mono (η₀ : ℝ) (n : ℕ) (m : Member) :
    Monotone (ratio ν T η₀ n m) ∨ Antitone (ratio ν T η₀ n m) := by
  cases m with
  | natural η =>
    rcases le_total η₀ η with h | h
    · refine .inl fun s t hst ↦ ?_
      have := mul_le_mul_of_nonneg_left hst (sub_nonneg.mpr h)
      simp only [ratio]
      gcongr
    · refine .inr fun s t hst ↦ ?_
      have := mul_le_mul_of_nonpos_left hst (sub_nonpos.mpr h)
      simp only [ratio]
      gcongr
  | upper b =>
    refine .inl fun s t hst ↦ ?_
    simp only [ratio]
    split_ifs with h1 h2
    · exact le_rfl
    · exact (h2 (h1.trans hst)).elim
    · exact bot_le
    · exact le_rfl
  | lower a =>
    refine .inr fun s t hst ↦ ?_
    simp only [ratio]
    split_ifs with h1 h2
    · exact le_rfl
    · exact (h2 (hst.trans h1)).elim
    · exact bot_le
    · exact le_rfl

private theorem weight_natural_pos {η₀ : ℝ} (h0 : .natural η₀ ∈ closedFamily ν T) (t : ℝ) :
    weight ν T (.natural η₀) t ≠ 0 ∧ weight ν T (.natural η₀) t ≠ ∞ := by
  simp only [weight]
  exact ⟨ENNReal.div_ne_zero.mpr ⟨(ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne', h0.2⟩,
    ENNReal.div_ne_top ENNReal.ofReal_ne_top h0.1⟩

private theorem prod_eq_ratio {η₀ : ℝ} (h0 : .natural η₀ ∈ closedFamily ν T)
    (hm : m ∈ closedFamily ν T) {t : ι → ℝ}
    (hu : ∀ i, ∀ b, .upper b ∈ closedFamily ν T → t i ≤ b)
    (hl : ∀ i, ∀ a, .lower a ∈ closedFamily ν T → a ≤ t i) :
    ∏ i, weight ν T m (t i) = ratio ν T η₀ (Fintype.card ι) m (∑ i, t i) *
      ∏ i, weight ν T (.natural η₀) (t i) := by
  have hcancel (k : ℝ≥0∞) (b : ℝ) : ((k * (weight ν T (.natural η₀) b)⁻¹) ^ Fintype.card ι) *
      (weight ν T (.natural η₀) b) ^ Fintype.card ι = k ^ Fintype.card ι := by
    obtain ⟨h1, h2⟩ := weight_natural_pos h0 b
    rw [← mul_pow, mul_assoc, ENNReal.inv_mul_cancel h1 h2, mul_one]
  have hall {b : ℝ} (h : ∀ i, t i = b) : ∏ i, weight ν T (.natural η₀) (t i) =
      (weight ν T (.natural η₀) b) ^ Fintype.card ι := by simp [h]
  cases m with
  | natural η =>
    simp only [weight, ratio, div_eq_mul_inv, Finset.prod_mul_distrib, Finset.prod_const,
      Finset.card_univ, mul_pow]
    rw [← ENNReal.ofReal_prod_of_nonneg fun _ _ ↦ (Real.exp_pos _).le, ← Real.exp_sum,
      ← ENNReal.ofReal_prod_of_nonneg fun _ _ ↦ (Real.exp_pos _).le, ← Real.exp_sum,
      ← Finset.mul_sum, ← Finset.mul_sum, sub_mul, Real.exp_sub, div_eq_mul_inv, ← Real.exp_neg]
    have h1 : normalizer ν T η₀ ^ Fintype.card ι * (normalizer ν T η₀)⁻¹ ^ Fintype.card ι = 1 := by
      rw [← mul_pow, ENNReal.mul_inv_cancel h0.1 h0.2, one_pow]
    have h2 : ENNReal.ofReal (Real.exp (-(η₀ * ∑ i, t i))) *
        ENNReal.ofReal (Real.exp (η₀ * ∑ i, t i)) = 1 := by
      rw [← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
      simp
    rw [ENNReal.ofReal_mul (Real.exp_pos _).le]
    calc _ = ENNReal.ofReal (Real.exp (η * ∑ i, t i)) * (normalizer ν T η)⁻¹ ^ Fintype.card ι *
          (normalizer ν T η₀ ^ Fintype.card ι * (normalizer ν T η₀)⁻¹ ^ Fintype.card ι) *
          (ENNReal.ofReal (Real.exp (-(η₀ * ∑ i, t i))) *
            ENNReal.ofReal (Real.exp (η₀ * ∑ i, t i))) := by rw [h1, h2, mul_one, mul_one]
      _ = _ := by ring
  | upper b =>
    have hb := fun i ↦ hu i b hm
    simp only [weight, ratio]
    rw [prod_ite_end hb]
    split_ifs with h
    · have ha : ∀ i, t i = b := by
        by_contra hn
        obtain ⟨j, hj⟩ := not_forall.mp hn
        have := Finset.sum_lt_sum (fun i _ ↦ hb i) ⟨j, Finset.mem_univ j, (hb j).lt_of_ne hj⟩
        simp only [Finset.sum_const, Finset.card_univ, nsmul_eq_mul] at this
        exact this.not_ge h
      exact ((congrArg _ (hall ha)).trans (hcancel _ b)).symm
    · rw [zero_mul]
  | lower a =>
    have hb := fun i ↦ hl i a hm
    simp only [weight, ratio]
    rw [prod_ite_start hb]
    split_ifs with h
    · have ha : ∀ i, t i = a := by
        by_contra hn
        obtain ⟨j, hj⟩ := not_forall.mp hn
        have := Finset.sum_lt_sum (fun i _ ↦ hb i)
          ⟨j, Finset.mem_univ j, (hb j).lt_of_ne (Ne.symm hj)⟩
        simp only [Finset.sum_const, Finset.card_univ, nsmul_eq_mul] at this
        exact this.not_ge h
      exact ((congrArg _ (hall ha)).trans (hcancel _ a)).symm
    · rw [zero_mul]

private theorem ae_pi_of_ae [∀ m : closedFamily ν T, IsProbabilityMeasure (law ν T m)]
    (hm : m₀ ∈ closedFamily ν T) {p : X → Prop} (h : ∀ᵐ x ∂law ν T m₀, p x) :
    ∀ᵐ x ∂Measure.pi (fun _ : ι ↦ law ν T m₀), ∀ i, p (x i) :=
  have : IsProbabilityMeasure (law ν T m₀) := inferInstanceAs
    (IsProbabilityMeasure (law ν T (⟨m₀, hm⟩ : closedFamily ν T)))
  eventually_all.2 fun _ ↦ Measure.tendsto_eval_ae_ae.eventually h

private theorem tail_natural (hT : Measurable T) {η₀ : ℝ} (h0 : .natural η₀ ∈ closedFamily ν T)
    (c : ℝ≥0) :
    Measure.pi (fun _ : ι ↦ law ν T (.natural η₀))
      {x | c < lrStat (logLik ν T x) (closedFamily ν T) {.natural η₀}} ≤
      2 * ENNReal.ofReal (Real.exp (-c / 2)) := by
  have hp := fun m : closedFamily ν T ↦ isProbabilityMeasure_law hT m.2
  have hp0 := isProbabilityMeasure_law hT h0
  have hr := ae_pi_of_ae (ι := ι) h0
    ((withDensity_absolutelyContinuous ν _).ae_le (ae_range (ν := ν) (T := T)))
  have heq : ∀ᵐ x ∂Measure.pi (fun _ : ι ↦ law ν T (.natural η₀)), ∀ m ∈ closedFamily ν T,
      ∏ i, weight ν T m (T (x i)) = ratio ν T η₀ (Fintype.card ι) m (∑ i, T (x i)) *
        ∏ i, weight ν T (.natural η₀) (T (x i)) := by
    filter_upwards [hr] with x hx m hm
    exact prod_eq_ratio h0 hm (fun i ↦ (hx i).1) fun i ↦ (hx i).2
  refine lrStat_tail_of_monotone_ratio (S := fun x ↦ ∑ i, T (x i))
    (r := ratio ν T η₀ (Fintype.card ι))
    (Finset.measurable_sum _ fun i _ ↦ hT.comp (measurable_pi_apply i)).aemeasurable
    (fun m _ ↦ ratio_mono η₀ _ m)
    (fun m hm ↦ ?_) (ae_of_all _ fun x ↦ ?_) (heq.mono fun x hx m hm ↦ (hx m hm).le) c
  · have he : ∀ᵐ x ∂Measure.pi (fun _ : ι ↦ law ν T (.natural η₀)),
        ratio ν T η₀ (Fintype.card ι) m (∑ i, T (x i)) =
          ∏ i, weight ν T m (T (x i)) * (weight ν T (.natural η₀) (T (x i)))⁻¹ := by
      filter_upwards [heq] with x hx
      rw [Finset.prod_mul_distrib, hx m hm, mul_assoc, ← Finset.prod_mul_distrib]
      rw [Finset.prod_eq_one fun i _ ↦ ENNReal.mul_inv_cancel (weight_natural_pos h0 _).1
        (weight_natural_pos h0 _).2, mul_one]
    have hmeas : Measurable fun x ↦ weight ν T m (T x) * (weight ν T (.natural η₀) (T x))⁻¹ :=
      ((measurable_weight m).comp hT).mul ((measurable_weight _).comp hT).inv
    rw [lintegral_congr_ae he, TauCeti.lintegral_fintype_prod_eq_prod _ fun _ ↦ hmeas]
    refine Finset.prod_le_one fun i _ ↦ ?_
    have hw : Measurable fun x ↦ weight ν T (.natural η₀) (T x) := (measurable_weight _).comp hT
    rw [law, lintegral_withDensity_eq_lintegral_mul _ hw hmeas,
      ← lintegral_weight hT hm]
    refine lintegral_mono fun x ↦ ?_
    obtain ⟨h1, h2⟩ := weight_natural_pos h0 (T x)
    simp only [Pi.mul_apply]
    rw [mul_left_comm, ENNReal.mul_inv_cancel h1 h2, mul_one]
  · exact ⟨Finset.prod_ne_zero_iff.mpr fun i _ ↦ (weight_natural_pos h0 _).1,
      ENNReal.prod_ne_top fun i _ ↦ (weight_natural_pos h0 _).2⟩

/-- At an end the truth has the largest likelihood, so the statistic is zero. -/
private theorem tail_end (hT : Measurable T) (hm : m₀ ∈ closedFamily ν T) {b : ℝ}
    (hw : weight ν T m₀ = fun t ↦ if t = b then (ν {x | T x = b})⁻¹ else 0)
    (h0 : ν {x | T x = b} ≠ 0) (h1 : ν {x | T x = b} ≠ ∞) (c : ℝ≥0) :
    Measure.pi (fun _ : ι ↦ law ν T m₀) {x | c < lrStat (logLik ν T x) (closedFamily ν T) {m₀}} ≤
      2 * ENNReal.ofReal (Real.exp (-c / 2)) := by
  have hp := fun m : closedFamily ν T ↦ isProbabilityMeasure_law hT m.2
  have hp0 := isProbabilityMeasure_law hT hm
  have hb : ∀ᵐ x ∂law ν T m₀, T x = b := by
    have hw' : Measurable fun x ↦ weight ν T m₀ (T x) := (measurable_weight _).comp hT
    rw [law, ae_withDensity_iff hw']
    refine ae_of_all _ fun x hx ↦ by_contra fun hn ↦ hx ?_
    simp [hw, hn]
  have hall := ae_pi_of_ae (ι := ι) hm hb
  refine lrStat_tail_of_monotone_ratio (S := fun _ ↦ 0) (r := fun _ _ ↦ 1) aemeasurable_const
    (fun _ _ ↦ .inl monotone_const) (fun _ _ ↦ by simp) ?_ ?_ c
  · filter_upwards [hall] with x hx
    simp only [hx, hw, ite_true]
    exact ⟨Finset.prod_ne_zero_iff.mpr fun _ _ ↦ ENNReal.inv_ne_zero.mpr h1,
      ENNReal.prod_ne_top fun _ _ ↦ ENNReal.inv_ne_top.mpr h0⟩
  · filter_upwards [hall] with x hx m hm'
    rw [one_mul]
    refine Finset.prod_le_prod fun i _ ↦ ?_
    rw [hx i, hw]
    simpa using weight_le_inv hT hm' b

/-- **The bound at every sample size.** In a closed one-parameter exponential family the
likelihood ratio statistic of the parameter exceeds `c` with probability at most
`2 exp (-c / 2)`, for every sample size and every truth in the closed family. -/
theorem lrStat_tail (hT : Measurable T) (hm : m₀ ∈ closedFamily ν T) (c : ℝ≥0) :
    Measure.pi (fun _ : ι ↦ law ν T m₀) {x | c < lrStat (logLik ν T x) (closedFamily ν T) {m₀}} ≤
      2 * ENNReal.ofReal (Real.exp (-c / 2)) := by
  cases m₀ with
  | natural η => exact tail_natural hT hm c
  | upper b => exact tail_end hT hm rfl hm.2.1 hm.2.2 c
  | lower a => exact tail_end hT hm rfl hm.2.1 hm.2.2 c

/-- The same bound for any function `φ` of the parameter and any submodel containing the truth,
in particular for the family without its limit laws. -/
theorem lrStat_tail_fiber {Φ : Type*} (φ : Member → Φ) (hT : Measurable T) {M : Set Member}
    (hM : M ⊆ closedFamily ν T) (hm : m₀ ∈ M) (c : ℝ≥0) :
    Measure.pi (fun _ : ι ↦ law ν T m₀)
      {x | c < lrStat (logLik ν T x) M {m ∈ M | φ m = φ m₀}} ≤
      2 * ENNReal.ofReal (Real.exp (-c / 2)) :=
  (measure_mono fun _ hx ↦ lt_of_lt_of_le hx
    ((lrStat_fiber_le φ hm).trans (lrStat_mono_model hM))).trans (lrStat_tail hT (hM hm) c)

/-- **The cutoff 7.38.** For any sequence of one-parameter exponential families, which may change
with `n` together with the sample size, `2 log 40` is uniformly valid at level `0.05`. -/
theorem valid_two_log_forty {X : ℕ → Type*} [∀ n, MeasurableSpace (X n)]
    {ν : ∀ n, Measure (X n)} {T : ∀ n, X n → ℝ} (hT : ∀ n, Measurable (T n)) (k : ℕ → ℕ) :
    Valid (Θ := fun n ↦ closedFamily (ν n) (T n))
      (fun n m ↦ Measure.pi fun _ : Fin (k n) ↦ law (ν n) (T n) m)
      (fun n m x ↦ lrStat (logLik (ν n) (T n) x) (closedFamily (ν n) (T n)) {(m : Member)})
      (ENNReal.ofReal (1 / 20)) (ENNReal.ofReal (2 * Real.log 40)) := by
  refine valid_of_forall_le fun n m ↦ ?_
  refine (lrStat_tail (hT n) m.2 (2 * Real.log 40).toNNReal).trans_eq ?_
  rw [Real.coe_toNNReal _ (by positivity), neg_div, mul_div_cancel_left₀ _ two_ne_zero,
    Real.exp_neg, Real.exp_log (by norm_num), ← ENNReal.ofReal_ofNat,
    ← ENNReal.ofReal_mul (by norm_num)]
  norm_num

end Asymptotics.Uniform.ExpTail

end
