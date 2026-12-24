module

public import Asymptotics.Intrinsic.Tangent
public import Asymptotics.Basic.Empirical
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Local.RootDensityRatio

set_option linter.style.header false

/-!
# Uniform quadratic variation of doubled root increments

## Deviations

The tangent frame is supplied by a score whose population second moment
operator is the identity. Sample probabilities are outer probabilities.
-/

@[expose] public section
open MeasureTheory RealInnerProductSpace InnerProductSpace Filter Topology
open Asymptotics.LocalRootExtended
namespace Asymptotics.Intrinsic

variable {X Ω E : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} {ν μ : Measure X}
    [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- The rank-one contribution to the empirical second moment operator. -/
noncomputable def gram (s : X → E) (x : X) : E →L[ℝ] E := rankOne ℝ (s x) (s x)

theorem gram_bound (S : IIDSample P ν) (s : X → E) (a : E) {n : ℕ} (hn : 0 < n)
    (ω : Ω) {t : ℝ}
    (hg : ‖empiricalMean S (gram s) n ω - ContinuousLinearMap.id ℝ E‖ ≤ t) :
    |(∑ i ∈ Finset.range n, ⟪s (S.obs i ω), a⟫ ^ 2) - n * ‖a‖ ^ 2| ≤
      t * (n * ‖a‖ ^ 2) := by
  let A := empiricalMean S (gram s) n ω - ContinuousLinearMap.id ℝ E
  have h := (abs_real_inner_le_norm (A a) a).trans
    (mul_le_mul_of_nonneg_right ((A.le_opNorm a).trans
      (mul_le_mul_of_nonneg_right hg (norm_nonneg a))) (norm_nonneg a))
  have he : ⟪A a, a⟫ =
      (n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, ⟪s (S.obs i ω), a⟫ ^ 2) - ‖a‖ ^ 2 := by
    simp only [A, empiricalMean, gram, _root_.sub_apply,
      ContinuousLinearMap.id_apply, _root_.smul_apply,
      _root_.sum_apply, rankOne_apply, inner_sub_left, real_inner_smul_left,
      sum_inner, real_inner_self_eq_norm_sq, sq]
  have hn' : 0 < (n : ℝ) := by positivity
  rw [he] at h
  have hb := mul_le_mul_of_nonneg_left h hn'.le
  rw [← abs_of_pos hn', ← abs_mul, abs_of_pos hn', mul_sub, ← mul_assoc,
    mul_inv_cancel₀ hn'.ne', one_mul] at hb
  linarith only [hb]

/-- One operator strong law controls all directions, including random ones. -/
theorem gram_small [IsProbabilityMeasure P] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E] (S : IIDSample P ν)
    {s : X → E} (hs : Measurable s) (hi : MemLp s 2 ν)
    (hmean : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ E)
    {t η : ℝ} (ht : 0 < t) (hη : 0 < η) :
    ∀ᶠ n : ℕ in atTop, P.real {ω |
      t ≤ ‖empiricalMean S (gram s) n ω - ContinuousLinearMap.id ℝ E‖} < η := by
  borelize (E →L[ℝ] E)
  have hm : Measurable (gram s) := by
    have hc : Continuous (fun u : E ↦ rankOne ℝ u u) :=
      ((rankOne ℝ (E := E) (F := E)).continuous.comp continuous_id).clm_apply continuous_id
    exact hc.measurable.comp hs
  have hint : Integrable (gram s) ν := by
    apply (integrable_norm_iff hm.aestronglyMeasurable).mp
    simpa only [gram, norm_rankOne, sq] using
      (memLp_two_iff_integrable_sq_norm hi.aestronglyMeasurable).mp hi
  have hlim := S.empiricalMean_tendsto_ae hm hint
  rw [hmean] at hlim
  have hprob := tendstoInMeasure_of_tendsto_ae
    (f := fun n ↦ empiricalMean S (gram s) n) (g := fun _ ↦ ContinuousLinearMap.id ℝ E)
    (fun n ↦ (Finset.aestronglyMeasurable_fun_sum (Finset.range n) (fun i _ ↦
      (hm.comp_aemeasurable (S.law i).aemeasurable).aestronglyMeasurable)).const_smul ((n : ℝ)⁻¹))
    hlim
  have hh := (tendstoInMeasure_iff_dist.mp hprob) t ht
  simp only [dist_eq_norm] at hh
  have hr := (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp hh
  rw [ENNReal.toReal_zero] at hr
  exact hr.eventually (gt_mem_nhds hη)

theorem squares_perturb (n : ℕ) (g f : ℕ → ℝ) {t : ℝ} (ht : 0 < t) (ht' : t ≤ 1)
    (he : (∑ i ∈ Finset.range n, (g i - f i) ^ 2) ≤ t ^ 2) :
    |(∑ i ∈ Finset.range n, g i ^ 2) - ∑ i ∈ Finset.range n, f i ^ 2| ≤
      t * (2 + ∑ i ∈ Finset.range n, f i ^ 2) := by
  have hh (i : ℕ) : t * |g i ^ 2 - f i ^ 2| ≤
      t ^ 2 * f i ^ 2 + 2 * (g i - f i) ^ 2 := by
    rw [← abs_of_pos ht, ← abs_mul, sq_abs, abs_le]
    have hu := mul_le_mul_of_nonneg_right ht' (sq_nonneg (g i - f i))
    have hl := mul_nonneg ht.le (sq_nonneg (g i - f i))
    constructor <;> nlinarith only [hu, hl, sq_nonneg (g i - f i + t * f i),
      sq_nonneg (g i - f i - t * f i), sq_nonneg (g i - f i)]
  have hsum := Finset.sum_le_sum (s := Finset.range n) fun i _ ↦ hh i
  rw [Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum, ← Finset.mul_sum] at hsum
  rw [← Finset.sum_sub_distrib]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  apply le_of_mul_le_mul_left _ ht
  linarith only [hsum, he]


/-- A common square envelope gives a bound even for an arbitrary union of
sample-dependent exceptions. Only the identical marginals are needed. -/
theorem envelope_tail [IsProbabilityMeasure P] (S : IIDSample P ν) {B : X → ℝ}
    (hi : Integrable (fun x ↦ B x ^ 2) ν) {n : ℕ} {b η : ℝ} (hb : 0 < b)
    (hsmall : n * (∫ x, B x ^ 2 ∂ν) ≤ b * η)
    {A : Set Ω} (ha : ∀ᵐ ω ∂P, ω ∈ A → b ≤ ∑ i ∈ Finset.range n, B (S.obs i ω) ^ 2) :
    P.real A ≤ η := by
  let f (i : ℕ) (ω : Ω) := B (S.obs i ω) ^ 2
  have hf (i : ℕ) : Integrable (f i) P := (S.law i).integrable_comp hi
  have he (i : ℕ) : (∫ ω, f i ω ∂P) = ∫ x, B x ^ 2 ∂ν :=
    (S.law i).integral_comp hi.aestronglyMeasurable
  have hs : Integrable (fun ω ↦ ∑ i ∈ Finset.range n, f i ω) P :=
    integrable_finsetSum _ fun i _ ↦ hf i
  have hm := mul_meas_ge_le_integral_of_nonneg (ae_of_all _ fun _ ↦
    Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) hs b
  rw [integral_finsetSum _ (fun i _ ↦ hf i)] at hm
  simp only [he, Finset.sum_const, Finset.card_range, nsmul_eq_mul] at hm
  apply le_of_mul_le_mul_left _ hb
  refine le_trans (mul_le_mul_of_nonneg_left ?_ hb.le) (hm.trans hsmall)
  exact ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae ha)

/-- An operator estimate, a small orthogonal defect and small empirical
residual energy suffice pointwise, with explicit constants. -/
theorem variation_bound (S : IIDSample P ν) (s : X → E) (a : E) (g : ℕ → ℝ)
    {n : ℕ} (hn : 0 < n) (ω : Ω) {t A K : ℝ} (ht : 0 < t) (ht' : t ≤ 1)
    (hg : ‖empiricalMean S (gram s) n ω - ContinuousLinearMap.id ℝ E‖ ≤ t)
    (ha : n * ‖a‖ ^ 2 ≤ A) (hk : A ≤ K) (hd : A - n * ‖a‖ ^ 2 ≤ t)
    (he : (∑ i ∈ Finset.range n, (g i - ⟪s (S.obs i ω), a⟫) ^ 2) ≤ t ^ 2) :
    |(∑ i ∈ Finset.range n, g i ^ 2) - A| ≤ t * (3 + 3 * K) := by
  have h1 := abs_le.mp (gram_bound S s a hn ω hg)
  have h2 := abs_le.mp (squares_perturb n g (fun i ↦ ⟪s (S.obs i ω), a⟫) ht ht' he)
  have hu : (∑ i ∈ Finset.range n, ⟪s (S.obs i ω), a⟫ ^ 2) ≤ 2 * K := by
    nlinarith only [ha, hk, h1.2, mul_le_mul_of_nonneg_right ht'
      (show 0 ≤ (n : ℝ) * ‖a‖ ^ 2 by positivity)]
  apply abs_le.mpr
  constructor <;> linarith only [ha, hd, ht, h1.1, h1.2, h2.1, h2.2,
    mul_le_mul_of_nonneg_left (ha.trans hk) ht.le, mul_le_mul_of_nonneg_left hu ht.le]

/-- Evaluate a tangent vector using a common system of score versions. -/
noncomputable def tangentValue (p : X → ℝ) (s : X → E) (a : (X → ℝ) → E)
    (q : X → ℝ) (x : X) : ℝ := Real.sqrt (p x) * ⟪s x, a q⟫

omit [MeasurableSpace X] in
theorem observed_residual (p q : X → ℝ) (s : X → E) (a : (X → ℝ) → E)
    {x : X} (hp : 0 < p x) (hq : 0 ≤ q x) :
    increment p q x - ⟪s x, a q⟫ =
      residual p q (tangentValue p s a q) x / Real.sqrt (p x) := by
  rw [increment, densityRatio, ite_eq_left hp, Real.sqrt_div hq, residual, tangentValue]
  have ht := (Real.sqrt_pos.mpr hp).ne'
  field_simp

/-- Transport a single simultaneous bound to every observation. This
preserves the order of the almost-everywhere and trial quantifiers. -/
theorem sample_envelope (S : IIDSample P ν)
    {p : X → ℝ} {Q : Set (X → ℝ)} {v : (X → ℝ) → X → ℝ} {B : X → ℝ} {b : ℝ}
    (hp : Measurable p) (hν : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hall : ∀ᵐ x ∂μ, ∀ q ∈ Q, hellingerSq μ p q ≤ b → |residual p q (v q) x| ≤ B x) :
    ∀ᵐ ω ∂P, ∀ i, 0 < p (S.obs i ω) ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ b →
      |residual p q (v q) (S.obs i ω)| ≤ B (S.obs i ω) := by
  have hpoint : ∀ᵐ x ∂ν, 0 < p x ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ b →
      |residual p q (v q) x| ≤ B x := by
    rw [hν]
    apply (ae_withDensity_iff hp.ennreal_ofReal).mpr
    filter_upwards [hall] with x hx using fun hx' ↦ ⟨ENNReal.ofReal_ne_zero_iff.mp hx', hx⟩
  apply ae_all_iff.mpr
  intro i
  rw [← (S.law i).map_eq] at hpoint
  exact ae_of_ae_map (S.law i).aemeasurable hpoint

/-- Uniform quadratic variation on any positive shrinking radii with bounded
n times radius squared. The trial law may be chosen after observing the sample.
Only the population second moment operator of the tangent scores is prescribed. -/
theorem UniformFlat.quadratic_variation [IsProbabilityMeasure P] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E] (S : IIDSample P ν)
    {p : X → ℝ} {Q : Set (X → ℝ)} {s : X → E} {a : (X → ℝ) → E}
    (T : Submodule ℝ (Lp ℝ 2 μ)) [T.HasOrthogonalProjection]
    (hp : Measurable p) (hn : ∀ x, 0 ≤ p x) (hi : Integrable p μ)
    (hν : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    (hs : Measurable s) (hs2 : MemLp s 2 ν)
    (hmean : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ E)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] tangentValue p s a q)
    (hnorm : ∀ q ∈ Q, ‖T.starProjection (chord μ p q)‖ = ‖a q‖)
    (h : UniformFlat μ p Q (tangentValue p s a))
    {r : ℕ → ℝ} {K : ℝ} (hk : 0 < K) (hr : Tendsto r atTop (𝓝 0))
    (hw : ∀ᶠ n : ℕ in atTop, 0 < r n ∧ n * r n ^ 2 ≤ K)
    {ε η : ℝ} (he : 0 < ε) (hη : 0 < η) :
    ∀ᶠ n : ℕ in atTop, P.real {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
      ε ≤ |(∑ i ∈ Finset.range n, increment p q (S.obs i ω) ^ 2) -
        4 * n * hellingerSq μ p q|} < η := by
  let t := min 1 (ε / (2 * (3 + 3 * (4 * K))))
  have ht : 0 < t := by unfold t; positivity
  have ht' : t ≤ 1 := min_le_left _ _
  have hte : t * (3 + 3 * (4 * K)) < ε := by
    have hh := (le_div_iff₀ (by positivity : 0 < 2 * (3 + 3 * (4 * K)))).mp
      (show t ≤ ε / (2 * (3 + 3 * (4 * K))) from min_le_right _ _)
    linarith
  let e := min t (t ^ 2 * (η / 2)) / K
  have he' : 0 < e := by unfold e; positivity
  have heK : e * K = min t (t ^ 2 * (η / 2)) := div_mul_cancel₀ _ hk.ne'
  obtain ⟨ρ, hρ, htan⟩ := h.tangent_error T hi hn hq hv he'
  obtain ⟨σ, hσ, hb⟩ := h e he'
  filter_upwards [hw, hr.eventually (gt_mem_nhds hρ), hr.eventually (gt_mem_nhds hσ),
    eventually_gt_atTop 0, gram_small S hs hs2 hmean ht (half_pos hη)]
    with n hw' hrρ hrσ hn' hg
  have hn0 : 0 ≤ (n : ℝ) := by positivity
  have budget : n * (e * r n ^ 2) ≤ min t (t ^ 2 * (η / 2)) := by
    rw [← heK]
    linarith only [mul_le_mul_of_nonneg_left hw'.2 he'.le]
  obtain ⟨B, hB, hsmall, hall⟩ := hb (r n) hw'.1 hrσ.le
  let F := fun x ↦ B x / Real.sqrt (p x)
  have hF : Integrable (fun x ↦ F x ^ 2) ν ∧ (∫ x, F x ^ 2 ∂ν) ≤ e * r n ^ 2 := by
    rw [hν]
    obtain ⟨h1, h2⟩ := observed_envelope hp hn hB
    exact ⟨h1, h2.trans hsmall⟩
  let A := {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
    t ^ 2 ≤ ∑ i ∈ Finset.range n, (increment p q (S.obs i ω) - ⟪s (S.obs i ω), a q⟫) ^ 2}
  have hA : P.real A ≤ η / 2 := by
    refine envelope_tail S hF.1 (n := n) (sq_pos_of_pos ht)
      ((mul_le_mul_of_nonneg_left hF.2 hn0).trans (budget.trans (min_le_right _ _))) ?_
    have hobs := sample_envelope S hp hν hall
    filter_upwards [hobs] with ω hω
    rintro ⟨q, hmem, hd, hbad⟩
    refine hbad.trans (Finset.sum_le_sum fun i _ ↦ ?_)
    rw [observed_residual p q s a (hω i).1 ((hq q hmem).2 _), div_pow]
    unfold F
    rw [div_pow]
    apply div_le_div_of_nonneg_right _ (sq_nonneg _)
    simpa only [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) ((hω i).2 q hmem hd) 2
  let G := {ω | t ≤ ‖empiricalMean S (gram s) n ω - ContinuousLinearMap.id ℝ E‖}
  refine lt_of_le_of_lt (le_trans (measureReal_mono ?_) (measureReal_union_le G A)) ?_
  · rintro ω ⟨q, hmem, hd, hbad⟩
    by_cases hω : ω ∈ G
    · exact Or.inl hω
    right
    have hd' := htan (r n) hw'.1 hrρ.le q hmem hd
    have hsplit := tangent_split T hi hn (hq q hmem).1 (hq q hmem).2
    rw [hnorm q hmem] at hsplit
    have hlow : n * ‖a q‖ ^ 2 ≤ 4 * n * hellingerSq μ p q := by
      linarith only [congrArg (fun y : ℝ ↦ (n : ℝ) * y) hsplit,
        mul_nonneg hn0 (sq_nonneg ‖chord μ p q - T.starProjection (chord μ p q)‖)]
    have hu : 4 * n * hellingerSq μ p q ≤ 4 * K := by
      linarith only [hw'.2, mul_le_mul_of_nonneg_left hd hn0]
    have hdif : 4 * n * hellingerSq μ p q - n * ‖a q‖ ^ 2 ≤ t := by
      linarith only [congrArg (fun y : ℝ ↦ (n : ℝ) * y) hsplit,
        mul_le_mul_of_nonneg_left hd' hn0, budget.trans (min_le_left _ _)]
    refine ⟨q, hmem, hd, le_of_not_gt fun hlt ↦ ?_⟩
    exact (not_lt_of_ge hbad) ((variation_bound S s (a q)
      (fun i ↦ increment p q (S.obs i ω)) hn' ω ht ht' (le_of_not_ge hω)
        hlow hu hdif hlt.le).trans_lt hte)
  · change P.real G < η / 2 at hg
    linarith only [hg, hA]

end Asymptotics.Intrinsic
end
