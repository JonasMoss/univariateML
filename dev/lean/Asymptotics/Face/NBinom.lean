module

public import Asymptotics.Face.Local
public import Asymptotics.Face.Halfspace
public import Mathlib.Probability.Distributions.Poisson.Basic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # The negative-binomial Poisson face -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

namespace NBinom

local notation "V" => EuclideanSpace ℝ (Fin 2)

@[expose] noncomputable def truth (μ : ℝ) : V := WithLp.toLp 2 ![μ, 0]

@[expose] def domain : Set V := {p | 0 < p 0 ∧ 0 ≤ p 1}

/-- Log of the rising-factorial PMF, including the Poisson face. -/
@[expose] noncomputable def logDensity (k : ℕ) (p : V) : ℝ :=
  let μ := p 0
  let τ := p 1
  let rest := (k : ℝ) * Real.log μ - Real.log (k.factorial : ℝ)
  if τ = 0 then rest - μ
  else rest + (∑ j ∈ Finset.range k, Real.log (1 + j * τ)) -
    ((k : ℝ) + τ⁻¹) * Real.log (1 + τ * μ)

@[expose] noncomputable def score (μ : ℝ) (k : ℕ) : V :=
  WithLp.toLp 2 ![((k : ℝ) - μ) / μ, (((k : ℝ) - μ) ^ 2 - k) / 2]

@[expose] noncomputable def normal : V := EuclideanSpace.single 1 1

@[expose] noncomputable def meanAxis : V := EuclideanSpace.single 0 1

/-- The face information operator in mean and inverse-size coordinates. -/
noncomputable def information (μ : ℝ) : V →L[ℝ] V :=
  μ⁻¹ • (innerSL ℝ meanAxis).smulRight meanAxis +
    (μ ^ 2 / 2) • (innerSL ℝ normal).smulRight normal

theorem normal_inner (h : V) : ⟪normal, h⟫ = h 1 := by
  simp [normal, EuclideanSpace.inner_single_left]

theorem meanAxis_inner (h : V) : ⟪meanAxis, h⟫ = h 0 := by
  simp [meanAxis, EuclideanSpace.inner_single_left]

theorem information_inner (μ : ℝ) (x y : V) :
    ⟪information μ x, y⟫ = μ⁻¹ * (x 0 * y 0) + (μ ^ 2 / 2) * (x 1 * y 1) := by
  simp only [information, add_apply, smul_apply,
    ContinuousLinearMap.smulRight_apply, innerSL_apply_apply, inner_add_left,
    real_inner_smul_left, meanAxis_inner, normal_inner]

noncomputable def positiveInformation {μ : ℝ} (hμ : 0 < μ) : Information (information μ) where
  symmetric x y := by simp only [information_inner]; ring
  curvature := min μ⁻¹ (μ ^ 2 / 2)
  positive := lt_min (inv_pos.mpr hμ) (div_pos (sq_pos_of_pos hμ) (by norm_num))
  lower x := by
    rw [information_inner, EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_two]
    rw [mul_add]
    simp only [sq]
    exact add_le_add
      (mul_le_mul_of_nonneg_right (min_le_left μ⁻¹ (μ * μ / 2)) (mul_self_nonneg (x 0)))
      (mul_le_mul_of_nonneg_right (min_le_right μ⁻¹ (μ * μ / 2)) (mul_self_nonneg (x 1)))

theorem domain_convex : Convex ℝ domain := by
  intro x hx y hy a b ha hb hab
  have hx' : 0 < x 0 ∧ 0 ≤ x 1 := hx
  have hy' : 0 < y 0 ∧ 0 ≤ y 1 := hy
  change 0 < a * x 0 + b * y 0 ∧ 0 ≤ a * x 1 + b * y 1
  refine ⟨?_, add_nonneg (mul_nonneg ha hx'.2) (mul_nonneg hb hy'.2)⟩
  rcases ha.eq_or_lt with h | h
  · have hb' : 0 < b := by linarith
    exact add_pos_of_nonneg_of_pos (mul_nonneg ha hx'.1.le) (mul_pos hb' hy'.1)
  · exact add_pos_of_pos_of_nonneg (mul_pos h hx'.1) (mul_nonneg hb hy'.1.le)

theorem truth_mem {μ : ℝ} (hμ : 0 < μ) : truth μ ∈ domain := by
  change 0 < μ ∧ 0 ≤ (0 : ℝ)
  exact ⟨hμ, le_rfl⟩

theorem tangent_eq {μ : ℝ} (hμ : 0 < μ) :
    tangent domain (truth μ) = {h : V | 0 ≤ ⟪normal, h⟫} := by
  have hloc (n : ℕ) (h : V) : h ∈ localDomain domain (truth μ) n ↔
      0 < μ + (scale n)⁻¹ * h 0 ∧ 0 ≤ (scale n)⁻¹ * h 1 := by
    change localMap (truth μ) n h ∈ domain ↔ _
    rw [localMap_apply]
    change (0 < μ + (scale n)⁻¹ * h 0 ∧ 0 ≤ 0 + (scale n)⁻¹ * h 1) ↔ _
    rw [zero_add]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const (continuous_const.inner continuous_id))
    intro h hh
    obtain ⟨n, hn⟩ := mem_iUnion.mp hh
    rw [mem_ofPred_eq, normal_inner]
    exact nonneg_of_mul_nonneg_right ((hloc n h).mp hn).2 (inv_pos.mpr (scale_pos n))
  · intro h hh
    rw [mem_ofPred_eq, normal_inner] at hh
    have ht : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    have hm : Tendsto (fun n : ℕ ↦ μ + (Real.sqrt (n : ℝ))⁻¹ * h 0) atTop (𝓝 μ) := by
      simpa using tendsto_const_nhds.add (ht.mul_const (h 0))
    obtain ⟨n, hn, hpos⟩ := ((eventually_gt_atTop (0 : ℕ)).and
      (hm.eventually (Ioi_mem_nhds hμ))).exists
    exact subset_closure (mem_iUnion.mpr ⟨n, (hloc n h).mpr
      ⟨by simpa only [scale_eq hn] using hpos, mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh⟩⟩)

noncomputable def inverseScore (μ : ℝ) (z : V) : V :=
  WithLp.toLp 2 ![μ * z 0, (2 / μ ^ 2) * z 1]

theorem information_inverseScore {μ : ℝ} (hμ : 0 < μ) (z : V) :
    information μ (inverseScore μ z) = z := by
  apply ext_inner_right ℝ
  intro y
  rw [information_inner]
  change μ⁻¹ * ((μ * z 0) * y 0) + (μ ^ 2 / 2) * (((2 / μ ^ 2) * z 1) * y 1) = _
  rw [PiLp.inner_apply, Fin.sum_univ_two]
  simp only [RCLike.inner_apply, conj_trivial]
  field_simp

/-- Conditional negative-binomial limit at a positive-mean Poisson truth.
The score CLT, consistency, and both remainder hypotheses are explicit. -/
theorem dispersion_limit {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) {Z : Ω' → V}
    (hCLT : TendstoInDistribution (normalizedScore sample (score μ)) atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain domain (truth μ)) (contrast sample logDensity (truth μ))
      (information μ) (normalizedScore sample (score μ)))
    (hrel : RelativeExpansion P (localDomain domain (truth μ))
      (contrast sample logDensity (truth μ)) (information μ)
      (normalizedScore sample (score μ)) (positiveInformation hμ).curvature)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (hcons : Consistent P m.estimate (truth μ))
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω (truth μ)) P) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n : ℝ) * m.estimate n ω 1) atTop
      (fun ω ↦ max 0 ((2 / μ ^ 2) * Z ω 1)) (fun _ ↦ P) Q := by
  let p := truth μ
  let H := positiveInformation hμ
  let hc := tangent_convex domain p domain_convex (truth_mem hμ)
  have h := (local_mle_limit domain_convex (truth_mem hμ) H hCLT hexp hrel m hmax hcons hℓm).1
  have hcont : Continuous (fun h : V ↦ ⟪normal, h⟫) := continuous_const.inner continuous_id
  refine (h.continuous_comp hcont).congr (fun n ↦ ae_of_all P fun ω ↦ ?_)
    (ae_of_all Q fun ω ↦ ?_)
  · rw [Function.comp_apply, normal_inner]
    change Real.sqrt (n : ℝ) * (m.estimate n ω 1 - 0) = _
    rw [sub_zero]
  · change ⟪normal, argmax isClosed_closure
      (zero_mem_tangent domain p (truth_mem hμ)) H (Z ω)⟫ = _
    have hV : inverseScore μ normal 1 = 2 / μ ^ 2 := by
      change (2 / μ ^ 2) * normal 1 = _
      simp [normal]
    have hd : 0 < ⟪normal, inverseScore μ normal⟫ := by
      rw [normal_inner, hV]
      positivity
    exact (argmax_halfspace_coordinate (C := tangent domain p) isClosed_closure hc
      (zero_mem_tangent domain p (truth_mem hμ)) H (information_inverseScore hμ (Z ω))
      (information_inverseScore hμ normal) hd (tangent_eq hμ)).trans (by rw [normal_inner]; rfl)

end NBinom

end Asymptotics.Face

end

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

namespace NBinom

local notation "V" => EuclideanSpace ℝ (Fin 2)

/-- Root-N scaled population-form sample variance minus the sample mean. -/
@[expose] noncomputable def dispersionStatistic {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r))
    (n : ℕ) (ω : Ω) : ℝ :=
  let mean := empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω
  Real.sqrt (n : ℝ) *
    (empiricalMean sample (fun k : ℕ ↦ ((k : ℝ) - mean) ^ 2) n ω - mean)

/-- The exact face probability follows from the finite-sample escape sign
criterion and a CLT for its (uncensored) statistic. The bridge may fail on
a set of outer probability tending to zero. -/
theorem escape_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r))
    (m : EstimatorSequence Ω V) {v : ℝ≥0} (hv : v ≠ 0)
    (hCLT : TendstoInDistribution (dispersionStatistic sample) atTop id
      (fun _ ↦ P) (gaussianReal 0 v))
    (hbridge : Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 1 = 0 ↔ dispersionStatistic sample n ω ≤ 0)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 1 = 0}) atTop (𝓝 (1 / 2)) := by
  let A (n : ℕ) := {ω | m.estimate n ω 1 = 0}
  let B (n : ℕ) := {ω | dispersionStatistic sample n ω ≤ 0}
  let C (n : ℕ) := {ω | ¬ (m.estimate n ω 1 = 0 ↔ dispersionStatistic sample n ω ≤ 0)}
  have hb := gaussian_sign_probability hv hCLT
  have ha (n : ℕ) : P (A n) ≤ P (B n) + P (C n) := by
    refine (measure_mono (t := B n ∪ C n) ?_).trans (measure_union_le _ _)
    intro ω hw
    by_cases h : ω ∈ B n
    · exact Or.inl h
    · exact Or.inr (fun he ↦ h (he.mp hw))
  have hb' (n : ℕ) : P (B n) ≤ P (A n) + P (C n) := by
    refine (measure_mono (t := A n ∪ C n) ?_).trans (measure_union_le _ _)
    intro ω hw
    by_cases h : ω ∈ A n
    · exact Or.inl h
    · exact Or.inr (fun he ↦ h (he.mpr hw))
  have hl (n : ℕ) : P (B n) - P (C n) ≤ P (A n) := by
    exact tsub_le_iff_right.mpr (hb' n)
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa using ENNReal.Tendsto.sub hb hbridge (Or.inr (by simp)))
    (by simpa using hb.add hbridge)
    (Eventually.of_forall hl) (Eventually.of_forall ha)

end NBinom

end Asymptotics.Face

end

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Face.NBinom

/-- All Poisson descending-factorial moments, by shifting the Poisson series. -/
theorem poisson_factorial_moment (r : ℝ≥0) (k : ℕ) :
    (∫ x : ℕ, (x.descFactorial k : ℝ) ∂poissonMeasure r) = (r : ℝ) ^ k := by
  let f (x : ℕ) := (Real.exp (-(r : ℝ)) * (r : ℝ) ^ x / (x.factorial : ℝ)) *
    (x.descFactorial k : ℝ)
  have hs : HasSum (fun n ↦ f (n + k)) ((r : ℝ) ^ k) := by
    convert (hasSum_one_poissonMeasure r).mul_left ((r : ℝ) ^ k) using 1
    · ext n
      have hf := Nat.factorial_mul_descFactorial (n := n + k) (k := k) (by omega)
      rw [Nat.add_sub_cancel] at hf
      have hf' : (n.factorial : ℝ) * ((n + k).descFactorial k : ℝ) =
          ((n + k).factorial : ℝ) := by exact_mod_cast hf
      have he : ((n + k).descFactorial k : ℝ) ≠ 0 := by
        exact_mod_cast (Nat.descFactorial_pos.mpr (by omega : k ≤ n + k)).ne'
      dsimp [f]
      rw [pow_add, ← hf']
      field_simp
    · rw [mul_one]
  have hz : ∑ i ∈ Finset.range k, f i = 0 := by
    apply Finset.sum_eq_zero
    intro i hi
    have hz := Nat.descFactorial_eq_zero_iff_lt.mpr (Finset.mem_range.mp hi)
    simp [f, hz]
  have hsum : HasSum f ((r : ℝ) ^ k) :=
    (hasSum_nat_add_iff' (f := f) k).mp (by simpa only [hz, sub_zero] using hs)
  rw [integral_poissonMeasure]
  exact hsum.tsum_eq

end Asymptotics.Face.NBinom

end
