module

public import Asymptotics.Families.HalfTMinNormal
public import Asymptotics.Face.StudentTUnconditional
public import Asymptotics.Face.ExactSelection

set_option linter.style.header false

/-! # Half-t face selection at half-normal truth

In the closed chart (location, log scale, reciprocal degrees of freedom) the
half-t density equals twice the ordinary Student density on the feasible support.
The parameter-independent factor cancels from all likelihood comparisons.

## Deviations

The finite-sample necessary condition uses exact global maximization. The
projected limit and the asymptotic converse also need a local gradient
approximation and exclusion of the opposite shape boundary.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.HalfTMin
open Threshold HalfTNormalInformation Face.StudentT

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The fitted model closure includes the half-normal at reciprocal df zero. -/
def feasible (n : ℕ) (x : ℕ → ℝ) : Set V :=
  {p | p ∈ domain ∧ ∀ i < n, p 0 ≤ x i}

noncomputable def objective (n : ℕ) (x : ℕ → ℝ) (p : V) :=
  ∑ i ∈ Finset.range n, logDensity (x i) p

def wins (n : ℕ) (x : ℕ → ℝ) (p : V) : Prop :=
  p ∈ feasible n x ∧ IsMaxOn (objective n x) (feasible n x) p

noncomputable def gradSum (n : ℕ) (x : ℕ → ℝ) (p : V) (i : Fin 3) :=
  ∑ j ∈ Finset.range n, gradientCoord (x j) p i

omit [IsProbabilityMeasure P] in
theorem endpoint_wins (s : IIDSample P Q) {n : ℕ} (hn : 0 < n) {ω : Ω} {p : V}
    (hw : wins n (fun i ↦ s.obs i ω) p) : p 0 = sampleMin s n ω := by
  let m := sampleMin s n ω
  have hm (i) (hi : i < n) : m ≤ s.obs i ω := by
    by_contra! h
    exact lt_irrefl _ ((lt_sampleMin_iff s hn ω _).mp h i hi)
  have hle : p 0 ≤ m := by
    by_contra! h
    obtain ⟨a, ha, hb⟩ := exists_between h
    exact ha.not_ge ((lt_sampleMin_iff s hn ω a).mpr
      (fun i hi ↦ hb.trans_le (hw.1.2 i hi))).le
  apply le_antisymm hle
  by_contra! h
  let q : V := WithLp.toLp 2 ![m, p 1, p 2]
  have hq : q ∈ feasible n (fun i ↦ s.obs i ω) := ⟨hw.1.1, hm⟩
  apply (hw.2 hq).not_gt
  apply Finset.sum_lt_sum_of_nonempty (Finset.nonempty_range_iff.mpr hn.ne')
  intro i hi
  have h₁ := hm i (Finset.mem_range.mp hi)
  have h₂ : ((s.obs i ω - m) * exp (-p 1))^2 < ((s.obs i ω - p 0) * exp (-p 1))^2 := by
    exact pow_lt_pow_left₀ (mul_lt_mul_of_pos_right (sub_lt_sub_left h _) (exp_pos _))
      (mul_nonneg (sub_nonneg.mpr h₁) (exp_pos _).le) (by decide)
  simp only [logDensity, q, Matrix.cons_val_zero, Matrix.cons_val_one,
    Matrix.cons_val_two, Matrix.head_cons, Matrix.tail_cons]
  split
  · linarith
  · rename_i h0
    have hpos := lt_of_le_of_ne hw.1.1.1 (Ne.symm h0)
    gcongr

private theorem axis_single (i : Fin 3) : axis i = EuclideanSpace.single i 1 := by
  apply ext_inner_right ℝ
  intro v
  rw [axis_inner, EuclideanSpace.inner_single_left]
  simp

/-- The support restriction leaves both nuisance directions available.
For active reciprocal df zero only its inward direction is needed. -/
theorem optimal_signs {n : ℕ} {x : ℕ → ℝ} {p : V} (hw : wins n x p) (ht : p 2 < 1) :
    gradSum n x p 1 = 0 ∧ gradSum n x p 2 ≤ 0 ∧
      (0 < p 2 → gradSum n x p 2 = 0) := by
  let A : V →L[ℝ] ℝ := ∑ j ∈ Finset.range n, ∑ i : Fin 3,
    gradientCoord (x j) p i • coordCLM i
  have hd : HasFDerivWithinAt (objective n x) A (feasible n x) p :=
    (HasFDerivWithinAt.fun_sum fun j _ ↦ logDensity_gradient_within (x j) hw.1.1).mono
      (fun _ h ↦ h.1)
  have hc : Convex ℝ (feasible n x) := by
    intro a ha b hb u v hu hv huv
    refine ⟨domain_convex ha.1 hb.1 hu hv huv, fun i hi ↦ ?_⟩
    simp only [PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
    nlinarith [mul_le_mul_of_nonneg_left (ha.2 i hi) hu,
      mul_le_mul_of_nonneg_left (hb.2 i hi) hv, congrArg (fun z ↦ z * x i) huv]
  have hdir (d : V) (hd0 : d 0 = 0) (hdp : 0 ≤ p 2 + d 2 ∧ p 2 + d 2 ≤ 1) :
      A d ≤ 0 := by
    have hmem : p + d ∈ feasible n x := by
      refine ⟨hdp, fun i hi ↦ ?_⟩
      simpa only [PiLp.add_apply, hd0, add_zero] using hw.1.2 i hi
    have htan := sub_mem_posTangentConeAt_of_segment_subset (hc.segment_subset hw.1 hmem)
    rw [add_sub_cancel_left] at htan
    exact hw.2.isLocalMaxOn.hasFDerivWithinAt_nonpos hd htan
  have hA (i : Fin 3) : A (axis i) = gradSum n x p i := by
    unfold A gradSum
    rw [sum_apply]
    apply Finset.sum_congr rfl
    intro j _
    rw [sum_apply]
    fin_cases i <;> simp [axis_single, coordCLM, innerSL_apply_apply,
      EuclideanSpace.inner_single_left]
  have hn := hw.1.1.1
  have hs : A (axis 1) = 0 := by
    have h := hdir (axis 1) (by simp [axis_single]) (by simp [axis_single, hn, ht.le])
    have h' := hdir (-axis 1) (by simp [axis_single]) (by simp [axis_single, hn, ht.le])
    rw [map_neg] at h'
    linarith
  have ha : A (axis 2) ≤ 0 := by
    have h := hdir ((1 - p 2) • axis 2) (by simp [axis_single]) (by simp [axis_single])
    rw [map_smul, smul_eq_mul] at h
    exact nonpos_of_mul_nonpos_right h (sub_pos.mpr ht)
  simp only [← hA]
  refine ⟨hs, ha, fun hpos ↦ ?_⟩
  have h := hdir ((-p 2) • axis 2) (by simp [axis_single]) (by simp [axis_single])
  rw [map_smul, smul_eq_mul, neg_mul] at h
  exact le_antisymm ha (nonneg_of_mul_nonneg_right (neg_nonpos.mp h) hpos)

/-- Every exact half-normal global winner must pass the empirical quartic test. -/
theorem face_quartic {n : ℕ} {x : ℕ → ℝ} {p : V} (hw : wins n x p) (hf : p 2 = 0) :
    quartic n (fun i ↦ x i - p 0) ≤ 0 := by
  obtain ⟨hs, ha, _⟩ := optimal_signs hw (by rw [hf]; norm_num)
  let y := fun i ↦ x i - p 0
  let k := exp (-p 1)
  have he (i : ℕ) (j : Fin 3) (hj : j = 1 ∨ j = 2) :
      gradientCoord (x i) p j = score (y i * k) j := by
    rw [← gradientCoord_zero]
    rcases hj with rfl|rfl <;> simp [gradientCoord, studentResidual, studentArg, hf, y, k]
  have h1 (i : ℕ) := he i 1 (Or.inl rfl)
  have h2 (i : ℕ) := he i 2 (Or.inr rfl)
  simp only [gradSum, h1, h2, score, PiLp.toLp_apply, Matrix.cons_val_one,
    Matrix.cons_val_two, Matrix.cons_val_zero, Matrix.head_cons, Matrix.tail_cons, mul_pow,
    Finset.sum_sub_distrib, ← Finset.sum_div,
    ← Finset.mul_sum, ← Finset.sum_mul, Finset.sum_const, Finset.card_range,
    nsmul_eq_mul, mul_one] at hs ha
  by_cases hn : n = 0
  · simp [hn, quartic]
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hk : 0 < k := exp_pos _
  change quartic n y ≤ 0
  unfold quartic
  apply div_nonpos_of_nonpos_of_nonneg _ (by positivity)
  apply sub_nonpos.mpr
  apply (le_div_iff₀ hn').mpr
  have hsq := congrArg (fun t ↦ t^2) (sub_eq_zero.mp hs)
  apply le_of_mul_le_mul_right _ (show 0 < k^4 by positivity)
  nlinarith [mul_le_mul_of_nonneg_right ha hn'.le]

noncomputable def obsQuartic (s : IIDSample P Q) (n : ℕ) (ω : Ω) :=
  quartic n (fun i ↦ s.obs i ω - sampleMin s n ω)

omit [IsProbabilityMeasure P] in
/-- Unconditional necessary condition, including the fitted endpoint.
It excludes every normal winner when the empirical quartic is positive. -/
theorem normal_requires_nonpositive (s : IIDSample P Q) {n : ℕ} (hn : 0 < n)
    {ω : Ω} {p : V} (hw : wins n (fun i ↦ s.obs i ω) p) (hf : p 2 = 0) :
    obsQuartic s n ω ≤ 0 := by
  have h := face_quartic hw hf
  rw [endpoint_wins s hn hw] at h
  exact h

/-- Even before gradient control, the event that any normal member is a
global winner has asymptotic upper probability at most one half. -/
theorem upper_half (s : IIDSample P Q) {δ : ℝ≥0∞} (hδ : 1 / 2 < δ) :
    ∀ᶠ n in atTop, P {ω | ∃ p : V, wins n (fun i ↦ s.obs i ω) p ∧ p 2 = 0} < δ := by
  filter_upwards [(quartic_sign s).eventually (Iio_mem_nhds hδ),
    eventually_gt_atTop (0 : ℕ)] with n h hn
  refine (measure_mono ?_).trans_lt (show _ < δ from h)
  rintro ω ⟨p, hw, hf⟩
  exact normal_requires_nonpositive s hn hw hf

/-- The quadratic optimizer for a scale score and a residualized shape score. -/
noncomputable def projectedPair (z q : ℝ) : ℝ × ℝ :=
  let a := max 0 (2 * q / 3)
  (z / 2 - a, a)

/-- The exact KKT system gives a Lipschitz stability estimate even when
both fitted shape and efficient score are arbitrarily close to zero. -/
theorem projection_bound {a v z q g u ε : ℝ}
    (ha : 0 ≤ a) (hu : u = 0) (hg : g ≤ 0) (hint : 0 < a → g = 0)
    (he1 : |u - (z - 2 * v - 2 * a)| ≤ ε)
    (he2 : |g - u - (q - 3 * a / 2)| ≤ ε) :
    ‖(v, a) - projectedPair z q‖ ≤ 2 * ε ∧
      (ε < |q| → (a = 0 ↔ q ≤ 0)) := by
  obtain ⟨h1, h2⟩ := abs_le.mp he1
  obtain ⟨h3, h4⟩ := abs_le.mp he2
  have he : 0 ≤ ε := (abs_nonneg _).trans he1
  constructor
  · simp only [projectedPair, Prod.norm_def, Prod.fst_sub, Prod.snd_sub,
      Real.norm_eq_abs, max_le_iff, abs_le]
    rcases ha.eq_or_lt with h|h
    · rcases le_total (2 * q / 3) 0 with hq|hq
      · rw [max_eq_left hq]
        constructor <;> constructor <;> linarith
      · rw [max_eq_right hq]
        constructor <;> constructor <;> linarith
    · have hi := hint h
      rcases le_total (2 * q / 3) 0 with hq|hq
      · rw [max_eq_left hq]
        constructor <;> constructor <;> linarith
      · rw [max_eq_right hq]
        constructor <;> constructor <;> linarith
  · intro haway
    constructor
    · intro hz
      by_contra! hq
      rw [abs_of_pos hq] at haway
      linarith
    · intro hq
      by_contra hh
      rw [abs_of_nonpos hq] at haway
      linarith [hint (lt_of_le_of_ne ha (Ne.symm hh))]

noncomputable def minScore (s : IIDSample P Q) (n : ℕ) (ω : Ω) : E :=
  normalizedScore s (fun x ↦ standardScore (x - sampleMin s n ω)) n ω

noncomputable def proxy (s : IIDSample P Q) (n : ℕ) (ω : Ω) : ℝ × ℝ × ℝ :=
  ((n : ℝ) * sampleMin s n ω, projectedPair (minScore s n ω 0) (obsQuartic s n ω))

noncomputable def scaled (n : ℕ) (p : V) : ℝ × ℝ × ℝ :=
  ((n : ℝ) * p 0, sqrt n * p 1, sqrt n * p 2)

/-- Two scalar gradient remainder bounds. The first is for log scale,
the second for inverse df after subtracting the scale score. -/
def accurate (s : IIDSample P Q) (n : ℕ) (ω : Ω) (p : V) (ε : ℝ) : Prop :=
  let u := gradSum n (fun i ↦ s.obs i ω) p 1 / sqrt n
  let g := gradSum n (fun i ↦ s.obs i ω) p 2 / sqrt n
  let a := sqrt n * p 2
  let v := sqrt n * p 1
  |u - (minScore s n ω 0 - 2 * v - 2 * a)| ≤ ε ∧
    |g - u - (obsQuartic s n ω - 3 * a / 2)| ≤ ε

omit [IsProbabilityMeasure P] in
theorem win_bound (s : IIDSample P Q) {n : ℕ} (hn : 0 < n) {ω : Ω} {p : V}
    (hw : wins n (fun i ↦ s.obs i ω) p) (ht : p 2 < 1)
    {ε : ℝ} (hε : 0 < ε) (he : accurate s n ω p ε) :
    ‖scaled n p - proxy s n ω‖ ≤ 2 * ε ∧
      (ε < |obsQuartic s n ω| → (p 2 = 0 ↔ obsQuartic s n ω ≤ 0)) := by
  obtain ⟨hs, ha, hi⟩ := optimal_signs hw ht
  have hp := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hh := projection_bound (mul_nonneg hp.le hw.1.1.1)
    (show gradSum n (fun i ↦ s.obs i ω) p 1 / sqrt n = 0 by rw [hs, zero_div])
    (div_nonpos_of_nonpos_of_nonneg ha hp.le)
    (fun h ↦ by rw [hi (pos_of_mul_pos_right h hp.le), zero_div]) he.1 he.2
  constructor
  · simp only [scaled, proxy, Prod.norm_def, Prod.fst_sub, Prod.snd_sub,
      endpoint_wins s hn hw, sub_self, norm_zero, max_le_iff]
    exact ⟨by positivity, by simpa only [Prod.norm_def, Prod.fst_sub, Prod.snd_sub,
      max_le_iff] using hh.1⟩
  · simpa only [mul_eq_zero, hp.ne', false_or] using hh.2

/-- A high-probability global fit with a local gradient expansion.
The two remainders are evaluated only at the selected fit. -/
def localFit (s : IIDSample P Q) (m : EstimatorSequence Ω V) : Prop :=
  ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ P {ω | ¬(0 < n ∧
    wins n (fun i ↦ s.obs i ω) (m.estimate n ω) ∧ (m.estimate n ω) 2 < 1 ∧
    accurate s n ω (m.estimate n ω) ε)}) atTop (𝓝 0)

/-- Off a vanishing-probability strip, the exact face decision agrees
with the quartic sign computed using the fitted minimum and RMS. -/
theorem decision (s : IIDSample P Q) (m : EstimatorSequence Ω V) (hm : localFit s m) :
    Tendsto (fun n ↦ P {ω | ¬ ((m.estimate n ω) 2 = 0 ↔ obsQuartic s n ω ≤ 0)})
      atTop (𝓝 0) := by
  let := nullSingletonClass_gaussianReal (μ := 0) (show (3 / 2 : ℝ).toNNReal ≠ 0 by positivity)
  apply Face.ExactSelection.sign_bridge (B := fun n ↦ {ω | (m.estimate n ω) 2 = 0})
    (quartic_limit s) (measure_singleton _)
  intro ε hε
  refine ⟨fun n ↦ {ω | 0 < n ∧ wins n (fun i ↦ s.obs i ω) (m.estimate n ω) ∧
    (m.estimate n ω) 2 < 1 ∧ accurate s n ω (m.estimate n ω) ε}, hm ε hε, ?_⟩
  rintro n ω ⟨hn, hw, ht, he⟩
  exact (win_bound s hn hw ht hε he).2

theorem normal_probability (s : IIDSample P Q) (m : EstimatorSequence Ω V)
    (hm : localFit s m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 0}) atTop (𝓝 (1 / 2)) :=
  Face.ExactSelection.gaussian_probability (B := fun n ↦ {ω | (m.estimate n ω) 2 = 0})
    (by positivity) (quartic_limit s) (decision s m hm)

/-- The minimum, projected log-scale, and reciprocal-df decision on the
quadratic approximation. This limit needs no assumptions on the estimator. -/
theorem proxy_limit (s : IIDSample P Q) :
    let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
    TendstoInDistribution (proxy s) atTop
      (fun p : ℝ × E ↦ (p.1, projectedPair (p.2 0) (p.2 1 - p.2 0))) (fun _ ↦ P)
      ((expMeasure (sqrt (2 / Real.pi))).prod (multivariateGaussian 0 standardInfo)) := by
  let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
  let F := fun p : (ℝ × E) × ℝ ↦ (p.1.1, projectedPair (p.1.2 0)
    (p.1.2 1 - p.1.2 0 - 3 / 4 * p.2 * (p.1.2 0)^2))
  have hc : TendstoInMeasure P (fun (n : ℕ) _ ↦ (sqrt n)⁻¹) atTop (fun _ ↦ (0 : ℝ)) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦
        (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop)
  have hh := (standard_joint s).continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous F by unfold F projectedPair; fun_prop) hc (fun n ↦ aemeasurable_const)
  refine hh.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun p ↦ ?_)
  · unfold proxy obsQuartic
    rw [quartic_identity]
    rfl
  · simp [F]

/-- Joint convergence of the selected global fit in the minimum, log scale,
and reciprocal-df coordinates under the stated local gradient control. -/
theorem projected_limit (s : IIDSample P Q) (m : EstimatorSequence Ω V)
    (hm : localFit s m) :
    let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
    TendstoInDistribution (fun n ω ↦ scaled n (m.estimate n ω)) atTop
      (fun p : ℝ × E ↦ (p.1, projectedPair (p.2 0) (p.2 1 - p.2 0))) (fun _ ↦ P)
      ((expMeasure (sqrt (2 / Real.pi))).prod (multivariateGaussian 0 standardInfo)) := by
  let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
  apply limit_of_sub_tendstoInMeasure (proxy_limit s)
  · intro n
    exact (show Continuous (scaled n) by unfold scaled; fun_prop).measurable.comp_aemeasurable
      (m.measurable_estimate n).aemeasurable
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have he : 0 < ε / 3 := by positivity
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hm _ he)
    (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hbad hgood
  obtain ⟨hn, hw, ht, hacc⟩ := hgood
  have hb := (win_bound s hn hw ht he hacc).1
  change ε ≤ ‖scaled n (m.estimate n ω) - proxy s n ω - 0‖ at hbad
  rw [sub_zero] at hbad
  linarith

#print axioms upper_half
#print axioms normal_probability
#print axioms projected_limit

end Asymptotics.HalfTMin
