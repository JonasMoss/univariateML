module

public import UnivariateML.Family.TwoPieceGED
public import Asymptotics.Confine.Blocks
import Mathlib.Topology.Order.Compact
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false

/-! # GED: uniform escape bounds in kernel coordinates

The kernel scale is converted to the public standard deviation by
`UnivariateML.TwoPieceGED.kernelLogLik_eq`. These bounds apply also at
the fitted lower shape boundary. They are not a complete MLE limit theorem.
-/

@[expose] public section

open Real Set MeasureTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.Ged

abbrev Parameter := ℝ × ℝ × ℝ

/-- Location, positive kernel width, shape at least one. -/
def domain : Set Parameter := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}

noncomputable def logDensity (x : ℝ) (p : Parameter) : ℝ :=
  -log (2 * p.2.1 * Gamma (1 + 1/p.2.2)) -
    (|x-p.1| / p.2.1)^p.2.2

theorem finLogLikelihood_eq (x : Fin n → ℝ) (p : Parameter) :
    finLogLikelihood logDensity x p =
      UnivariateML.TwoPieceGED.kernelLogLik p.2.2 x p.1 p.2.1 := by
  simp [finLogLikelihood, logDensity, UnivariateML.TwoPieceGED.kernelLogLik,
    Finset.sum_sub_distrib, nsmul_eq_mul]

theorem exists_normalizer_lower : ∃ c > (0 : ℝ), ∀ v ≥ 1,
    c ≤ Gamma (1 + 1/v) := by
  have hc : ContinuousOn Gamma (Icc (1 : ℝ) 2) := by
    intro x hx
    exact (hasDerivAt_Gamma_of_pos (zero_lt_one.trans_le hx.1)).continuousAt.continuousWithinAt
  obtain ⟨a, ha, hm⟩ := isCompact_Icc.exists_isMinOn
    (show (Icc (1 : ℝ) 2).Nonempty from ⟨1, by norm_num, by norm_num⟩) hc
  refine ⟨Gamma a, Gamma_pos_of_pos (zero_lt_one.trans_le ha.1), ?_⟩
  intro v hv
  have hvp : 0 < v := zero_lt_one.trans_le hv
  apply hm
  constructor
  · linarith [div_nonneg zero_le_one hvp.le]
  · have h := (div_le_iff₀ hvp).2 (show (1 : ℝ) ≤ 1*v by simpa using hv)
    linarith

/-- Uniform linear lower bound on the kernel loss, all fitted shapes. -/
theorem linear_loss {r v : ℝ} (hr : 0 ≤ r) (hv : 1 ≤ v) :
    r - 1 ≤ r^v := by
  by_cases h : 1 ≤ r
  · have h' := rpow_le_rpow_of_exponent_le h hv
    rw [rpow_one] at h'
    linarith
  · linarith [rpow_nonneg hr v]

theorem logDensity_le {c : ℝ} (hc : 0 < c)
    (hG : ∀ v ≥ 1, c ≤ Gamma (1 + 1/v))
    {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    logDensity x p ≤ -log (2*c*p.2.1) := by
  have hs := hp.1
  have h := log_le_log (show 0 < 2*c*p.2.1 by positivity)
    (show 2*c*p.2.1 ≤ 2*p.2.1*Gamma (1+1/p.2.2) by
      linarith [mul_le_mul_of_nonneg_left (hG _ hp.2) (show 0 ≤ 2*p.2.1 by positivity)])
  unfold logDensity
  linarith [rpow_nonneg (div_nonneg (abs_nonneg (x-p.1)) hs.le) p.2.2]

/-- A pair bound for collapse, uniform over location and shape. -/
theorem pair_bound {c : ℝ} (hc : 0 < c)
    (hG : ∀ v ≥ 1, c ≤ Gamma (1+1/v))
    {p : Parameter} (hp : p ∈ domain) (x y : ℝ) :
    logDensity x p + logDensity y p ≤
      -2*log (2*c*p.2.1) + 2 - |x-y|/p.2.1 := by
  have hs := hp.1
  have hl := log_le_log (show 0 < 2*c*p.2.1 by positivity)
    (show 2*c*p.2.1 ≤ 2*p.2.1*Gamma (1+1/p.2.2) by
      linarith [mul_le_mul_of_nonneg_left (hG _ hp.2) (show 0 ≤ 2*p.2.1 by positivity)])
  have hx := linear_loss (div_nonneg (abs_nonneg (x-p.1)) hs.le) hp.2
  have hy := linear_loss (div_nonneg (abs_nonneg (y-p.1)) hs.le) hp.2
  have ht : |x-y| ≤ |x-p.1|+|y-p.1| := by
    simpa [abs_sub_comm p.1 y] using abs_sub_le x p.1 y
  have hd := div_le_div_of_nonneg_right ht hs.le
  rw [add_div] at hd
  unfold logDensity
  linarith

/-- The width-to-infinity region is excluded at any truth with an integrable
log density. This statement does not require compact shape or location. -/
theorem excludes_large_width {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν) :
    ∃ B > (0 : ℝ), ∃ δ > (0 : ℝ),
      Excludes P (meanGap sample logDensity truth)
        {p ∈ domain | B ≤ p.2.1} δ := by
  obtain ⟨c,hc,hG⟩ := exists_normalizer_lower
  let t := ∫ x, logDensity x truth ∂ν
  let B := exp (1-t)/(2*c)
  have hB : 0 < B := by dsimp [B]; positivity
  have he : 2*c*B = exp (1-t) := by dsimp [B]; field_simp
  refine ⟨B,hB,?_⟩
  apply excludes_of_envelope sample hm hi (g := fun _ ↦ t-1)
    measurable_const (integrable_const _)
  · filter_upwards [] with x
    intro p hp
    have hs := logDensity_le hc hG hp.1 x
    have h := log_le_log (show 0 < 2*c*B by positivity)
      (mul_le_mul_of_nonneg_left hp.2 (by positivity : 0 ≤ 2*c))
    rw [he,log_exp] at h
    linarith
  · simp [t]

/-- A decreasing family of pair envelopes for small width.
The only singularity is logarithmic in the data separation. -/
theorem small_width_pair_envelope {c B : ℝ} (hc : 0 < c)
    (hG : ∀ v ≥ 1, c ≤ Gamma (1+1/v)) (hB : 0 < B)
    {p : Parameter} (hp : p ∈ domain) (hsB : p.2.1 ≤ B)
    {x y : ℝ} (hxy : x ≠ y) :
    logDensity x p + logDensity y p ≤
      -2*log (c*|x-y|/2) - |x-y|/(2*B) := by
  have hs := hp.1
  have hd : 0 < |x-y| := abs_pos.mpr (sub_ne_zero.mpr hxy)
  have h := log_le_sub_one_of_pos (show 0 < |x-y|/(4*p.2.1) by positivity)
  have he : log (|x-y|/(4*p.2.1)) =
      log (c*|x-y|/2) - log (2*c*p.2.1) := by
    rw [log_div hd.ne' (by positivity : 4*p.2.1 ≠ 0),
      log_mul (by norm_num : (4:ℝ) ≠ 0) hs.ne',
      log_div (mul_pos hc hd).ne' (by norm_num : (2:ℝ) ≠ 0),
      log_mul hc.ne' hd.ne',
      log_mul (mul_pos (by norm_num) hc).ne' hs.ne',
      log_mul (by norm_num : (2:ℝ) ≠ 0) hc.ne',
      show (4:ℝ) = 2*2 by norm_num,
      log_mul (by norm_num : (2:ℝ) ≠ 0) (by norm_num : (2:ℝ) ≠ 0)]
    ring
  rw [he] at h
  have hfrac := div_le_div_of_nonneg_left hd.le
    (show 0 < 2*p.2.1 by positivity)
    (show 2*p.2.1 ≤ 2*B by linarith)
  have hh : |x-y|/p.2.1 = 4*(|x-y|/(4*p.2.1)) := by field_simp
  have hh' : |x-y|/(2*p.2.1) = 2*(|x-y|/(4*p.2.1)) := by field_simp; norm_num
  linarith [pair_bound hc hG hp x y]

/-- Uniform location envelope when the kernel scale is bounded on both sides. -/
theorem location_envelope {c a B M : ℝ} (hc : 0 < c)
    (hG : ∀ v ≥ 1, c ≤ Gamma (1+1/v)) (ha : 0 < a) (hB : 0 < B)
    {p : Parameter} (hp : p ∈ domain) (has : a ≤ p.2.1)
    (hsB : p.2.1 ≤ B) (hM : M ≤ |p.1|) (x : ℝ) :
    logDensity x p ≤ -log (2*c*a)+1-(M-|x|)/B := by
  have hs := hp.1
  have hl := log_le_log (show 0 < 2*c*a by positivity)
    (show 2*c*a ≤ 2*p.2.1*Gamma (1+1/p.2.2) by
      calc
        2*c*a ≤ 2*c*p.2.1 := mul_le_mul_of_nonneg_left has (by positivity)
        _ ≤ _ := by
          have h := mul_le_mul_of_nonneg_left (hG _ hp.2) (show 0 ≤ 2*p.2.1 by positivity)
          linarith)
  have ht : |p.1| ≤ |x-p.1|+|x| := by
    have := abs_sub_le p.1 x 0
    simpa [abs_sub_comm p.1 x, add_comm] using this
  have hf : (M-|x|)/B ≤ |x-p.1|/p.2.1 :=
    (div_le_div_of_nonneg_right (by linarith) hB.le).trans
      (div_le_div_of_nonneg_left (abs_nonneg _) hs hsB)
  have hx := linear_loss (div_nonneg (abs_nonneg (x-p.1)) hs.le) hp.2
  unfold logDensity
  linarith

/-- A common tail event on which a finite-width uniform limit loses
arbitrarily much log likelihood. No boundary density normalization is
needed for this bound. -/
theorem large_shape_tail_envelope {c a B M V : ℝ} (hc : 0 < c)
    (hG : ∀ v ≥ 1, c ≤ Gamma (1+1/v)) (ha : 0 < a) (hB : 0 < B)
    {p : Parameter} (hp : p ∈ domain) (has : a ≤ p.2.1)
    (hsB : p.2.1 ≤ B) (hM : |p.1| ≤ M) (hV : V ≤ p.2.2) (x : ℝ) :
    logDensity x p ≤ -log (2*c*a) -
      (if M+2*B ≤ |x| then (2:ℝ)^V else 0) := by
  have hs := hp.1
  have hl := log_le_log (show 0 < 2*c*a by positivity)
    (show 2*c*a ≤ 2*p.2.1*Gamma (1+1/p.2.2) by
      calc
        2*c*a ≤ 2*c*p.2.1 := mul_le_mul_of_nonneg_left has (by positivity)
        _ ≤ _ := by
          have h := mul_le_mul_of_nonneg_left (hG _ hp.2) (show 0 ≤ 2*p.2.1 by positivity)
          linarith)
  have hnon := rpow_nonneg (div_nonneg (abs_nonneg (x-p.1)) hs.le) p.2.2
  unfold logDensity
  split
  next ht =>
    have ht' : |x| ≤ |x-p.1|+|p.1| := by
      simpa using abs_sub_le x p.1 0
    have htwo : 2 ≤ |x-p.1|/p.2.1 := (le_div_iff₀ hs).2 (by linarith)
    have hpow := (rpow_le_rpow_of_exponent_le (by norm_num : (1:ℝ) ≤ 2) hV).trans
      (rpow_le_rpow (by norm_num) htwo (zero_le_one.trans hp.2))
    linarith
  next => linarith

/-- Escape of the location after excluding both scale escapes.
Only integrability of the absolute observation is additionally needed. -/
theorem excludes_large_location {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    (hx : Integrable (fun x : ℝ ↦ |x|) ν) {a B : ℝ} (ha : 0 < a) (hB : 0 < B) :
    ∃ M > (0 : ℝ), ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity truth)
      {p ∈ domain | a ≤ p.2.1 ∧ p.2.1 ≤ B ∧ M ≤ |p.1|} δ := by
  obtain ⟨c,hc,hG⟩ := exists_normalizer_lower
  let t := ∫ x, logDensity x truth ∂ν
  let e := ∫ x : ℝ, |x| ∂ν
  let K := -log (2*c*a)+1
  let M := max 1 (B*(K-t+1)+e)
  have hM : 0 < M := zero_lt_one.trans_le (le_max_left _ _)
  let g (x : ℝ) := K-M/B+|x|/B
  have hgi : Integrable g ν := (integrable_const _).add (hx.div_const B)
  refine ⟨M,hM,?_⟩
  apply excludes_of_envelope sample hm hi (g := g) (by dsimp [g]; fun_prop) hgi
  · filter_upwards [] with x
    intro p hp
    have h := location_envelope hc hG ha hB hp.1 hp.2.1 hp.2.2.1 hp.2.2.2 x
    dsimp [g,K]
    rw [sub_div] at h
    linarith
  · change (∫ x, K-M/B+|x|/B ∂ν) < t
    rw [integral_add (integrable_const _) (hx.div_const B), integral_const, integral_div]
    simp only [probReal_univ, one_smul]
    change K-M/B+e/B < t
    have h := le_max_right 1 (B*(K-t+1)+e)
    have h' : K-t+1 ≤ (M-e)/B := (le_div_iff₀ hB).2 (by dsimp [M]; linarith)
    rw [sub_div] at h'
    linarith

/-- Exclusion of the uniform face once width and location are bounded.
A positive tail probability is sufficient; no moments on that tail beyond
integrability of the true log likelihood are used. -/
theorem excludes_large_shape {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    {a B M : ℝ} (ha : 0 < a) (hB : 0 < B)
    (htail : 0 < ν.real {x : ℝ | M+2*B ≤ |x|}) :
    ∃ V ≥ (1 : ℝ), ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity truth)
      {p ∈ domain | a ≤ p.2.1 ∧ p.2.1 ≤ B ∧ |p.1| ≤ M ∧ V ≤ p.2.2} δ := by
  obtain ⟨c,hc,hG⟩ := exists_normalizer_lower
  let t := ∫ x, logDensity x truth ∂ν
  let A : Set ℝ := {x | M+2*B ≤ |x|}
  have hA : MeasurableSet A := measurableSet_le measurable_const continuous_abs.measurable
  let K := -log (2*c*a)
  obtain ⟨V,hV⟩ := (tendsto_atTop_atTop.mp
    (tendsto_rpow_atTop_of_base_gt_one 2 (by norm_num))) ((K-t+1)/ν.real A)
  let W := max 1 V
  have hW : (K-t+1)/ν.real A ≤ (2:ℝ)^W := hV W (le_max_right _ _)
  let g (x : ℝ) := K - A.indicator (fun _ ↦ (2:ℝ)^W) x
  have hgi : Integrable g ν := (integrable_const _).sub ((integrable_const _).indicator hA)
  refine ⟨W,le_max_left _ _,?_⟩
  apply excludes_of_envelope sample hm hi (g := g)
    (measurable_const.sub (measurable_const.indicator hA)) hgi
  · filter_upwards [] with x
    intro p hp
    have h := large_shape_tail_envelope hc hG ha hB hp.1 hp.2.1 hp.2.2.1
      hp.2.2.2.1 hp.2.2.2.2 x
    by_cases hx : x ∈ A
    · have hx' : M+2*B ≤ |x| := hx
      simpa [g,K,Set.indicator_of_mem hx,if_pos hx'] using h
    · have hx' : ¬ M+2*B ≤ |x| := hx
      simpa [g,K,Set.indicator_of_notMem hx,if_neg hx'] using h
  · change (∫ x, K-A.indicator (fun _ ↦ (2:ℝ)^W) x ∂ν) < t
    rw [integral_sub (integrable_const _) ((integrable_const _).indicator hA),
      integral_const, integral_indicator_const _ hA]
    simp only [probReal_univ, one_smul, smul_eq_mul]
    have hh := (div_le_iff₀ htail).1 hW
    linarith

/-- Scale collapse excluded via two-observation blocks. The required
integrability is exactly that of the distance and log distance; the theorem
makes these hypotheses explicit rather than assuming a family-specific
moment calculation. -/
theorem excludes_small_width {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    (hne : ∀ᵐ z ∂(Measure.pi fun _ : Fin 2 ↦ ν), z 0 ≠ z 1)
    (hd : Integrable (fun z : Fin 2 → ℝ ↦ |z 0-z 1|)
      (Measure.pi fun _ : Fin 2 ↦ ν))
    (hl : Integrable (fun z : Fin 2 → ℝ ↦ log |z 0-z 1|)
      (Measure.pi fun _ : Fin 2 ↦ ν))
    (hpos : 0 < ∫ z : Fin 2 → ℝ, |z 0-z 1| ∂(Measure.pi fun _ : Fin 2 ↦ ν)) :
    ∃ B > (0 : ℝ), ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity truth)
      {p ∈ domain | p.2.1 ≤ B} δ := by
  obtain ⟨c,hc,hG⟩ := exists_normalizer_lower
  let μ := Measure.pi fun _ : Fin 2 ↦ ν
  let d (z : Fin 2 → ℝ) := |z 0-z 1|
  let f (z : Fin 2 → ℝ) := -2*(log c + log (d z)-log 2)
  have hfi : Integrable f μ :=
    (((integrable_const _).add hl).sub (integrable_const _)).const_mul _
  let t := 2*∫ x, logDensity x truth ∂ν
  let A := ∫ z, f z ∂μ
  let D := ∫ z, d z ∂μ
  let B := D/(2*(|A-t|+1))
  have hB : 0 < B := by dsimp [B,D,d,μ]; positivity
  let g (z : Fin 2 → ℝ) := f z-d z/(2*B)
  have hgi : Integrable g μ := hfi.sub (hd.div_const _)
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope sample (k := 2) (by norm_num) hm hi (g := g)
    (by dsimp [g,f,d]; fun_prop) hgi
  · filter_upwards [hne] with z hz
    intro p hp
    have h := small_width_pair_envelope hc hG hB hp.1 hp.2 hz
    have hlog : log (c*|z 0-z 1|/2) = log c+log |z 0-z 1|-log 2 := by
      rw [log_div (mul_pos hc (abs_pos.mpr (sub_ne_zero.mpr hz))).ne'
        (by norm_num : (2:ℝ) ≠ 0),
        log_mul hc.ne' (abs_pos.mpr (sub_ne_zero.mpr hz)).ne']
    rw [hlog] at h
    simpa [finLogLikelihood,Fin.sum_univ_two,g,f,d] using h
  · change (∫ z, f z-d z/(2*B) ∂μ) < t
    rw [integral_sub hfi (hd.div_const _),integral_div]
    change A-D/(2*B) < t
    have hD : 0 < D := hpos
    have he : D/(2*B) = |A-t|+1 := by
      dsimp [B]
      field_simp [hD.ne']
    rw [he]
    linarith [le_abs_self (A-t)]

/-- The full fitted domain confines to a deterministic compact rectangle,
provided the indicated moment and full-tail properties of the truth law
hold. In particular no restriction on the escaping location or shape is
needed in the two width bounds. -/
theorem confines {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) (truth : Parameter)
    (hm : Measurable (fun x ↦ logDensity x truth))
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    (hx : Integrable (fun x : ℝ ↦ |x|) ν)
    (htail : ∀ M : ℝ, 0 < ν.real {x : ℝ | M ≤ |x|})
    (hne : ∀ᵐ z ∂(Measure.pi fun _ : Fin 2 ↦ ν), z 0 ≠ z 1)
    (hd : Integrable (fun z : Fin 2 → ℝ ↦ |z 0-z 1|)
      (Measure.pi fun _ : Fin 2 ↦ ν))
    (hl : Integrable (fun z : Fin 2 → ℝ ↦ log |z 0-z 1|)
      (Measure.pi fun _ : Fin 2 ↦ ν))
    (hpos : 0 < ∫ z : Fin 2 → ℝ, |z 0-z 1| ∂(Measure.pi fun _ : Fin 2 ↦ ν)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity truth) (domain \ K) δ := by
  obtain ⟨b,hb,d₁,hd₁,h₁⟩ := excludes_small_width sample truth hm hi hne hd hl hpos
  obtain ⟨B,hB,d₂,hd₂,h₂⟩ := excludes_large_width sample truth hm hi
  obtain ⟨M,hM,d₃,hd₃,h₃⟩ := excludes_large_location sample truth hm hi hx hb hB
  obtain ⟨V,hV,d₄,hd₄,h₄⟩ := excludes_large_shape sample truth hm hi hb hB
    (htail (M+2*B))
  let K : Set Parameter := Icc (-M) M ×ˢ (Icc b B ×ˢ Icc 1 V)
  refine ⟨K,isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc),?_,?_⟩
  · intro p hp
    exact ⟨hb.trans_le hp.2.1.1,hp.2.2.1⟩
  · refine ⟨min (min (min d₁ d₂) d₃) d₄,lt_min (lt_min (lt_min hd₁ hd₂) hd₃) hd₄,?_⟩
    apply (((h₁.union h₂).union h₃).union h₄).mono _ le_rfl
    intro p hp
    by_cases hs : p.2.1 ≤ b
    · exact Or.inl (Or.inl (Or.inl ⟨hp.1,hs⟩))
    by_cases hs' : B ≤ p.2.1
    · exact Or.inl (Or.inl (Or.inr ⟨hp.1,hs'⟩))
    have ha := (lt_of_not_ge hs).le
    have hB' := (lt_of_not_ge hs').le
    by_cases hm' : M ≤ |p.1|
    · exact Or.inl (Or.inr ⟨hp.1,ha,hB',hm'⟩)
    have hm'' := (lt_of_not_ge hm').le
    by_cases hv : V ≤ p.2.2
    · exact Or.inr ⟨hp.1,ha,hB',hm'',hv⟩
    exfalso
    apply hp.2
    exact ⟨abs_le.mp hm'',⟨ha,hB'⟩,hp.1.2,(lt_of_not_ge hv).le⟩

/-- All absolute kernel moments of order greater than minus one. -/
theorem integral_kernel_moment {v q : ℝ} (hv : 0 < v) (hq : -1 < q) :
    (∫ x : ℝ, |x|^q * exp (-|x|^v)) =
      2 * ((1/v) * Gamma ((q+1)/v)) := by
  let f (x : ℝ) := |x|^q * exp (-|x|^v)
  have hpos : 0 < (1/v)*Gamma ((q+1)/v) := by
    exact mul_pos (one_div_pos.mpr hv) (Gamma_pos_of_pos (div_pos (by linarith) hv))
  have hright : (∫ x in Ioi (0:ℝ), f x) = (1/v)*Gamma ((q+1)/v) := by
    rw [← integral_rpow_mul_exp_neg_rpow hv hq]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro x hx
    simp [f, abs_of_pos hx]
  have hir : IntegrableOn f (Ioi 0) :=
    Integrable.of_integral_ne_zero (hright.trans_ne hpos.ne')
  have hneg : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
    ⟨measurable_neg, Measure.map_neg_eq_self volume⟩
  have heven (x : ℝ) : f (-x) = f x := by simp [f]
  have hp : (fun x : ℝ ↦ -x) ⁻¹' Ioi (0:ℝ) = Iio 0 := by
    ext x
    simp
  have hl : (∫ x in Iio (0:ℝ), f x) = (1/v)*Gamma ((q+1)/v) := by
    rw [← hp, ← hright]
    have hh := hneg.setIntegral_preimage_emb (Homeomorph.neg ℝ).measurableEmbedding
      (s := Ioi (0:ℝ)) f
    simpa only [Function.comp_def,heven] using hh
  have hil : IntegrableOn f (Iio 0) :=
    Integrable.of_integral_ne_zero (hl.trans_ne hpos.ne')
  have hzero : volume ({0} : Set ℝ) = 0 := by simp
  have hleft : (∫ x in Iic (0:ℝ), f x) = (∫ x in Iio (0:ℝ), f x) :=
    by
      rw [show volume.restrict (Iic (0:ℝ)) = volume.restrict (Iio 0) from by
        apply Measure.restrict_congr_set
        filter_upwards [(volume : Measure ℝ).ae_ne 0] with x hx
        simp only [mem_Iic, mem_Iio]
        exact le_iff_lt_or_eq.trans (or_iff_left hx)]
  have hil' : IntegrableOn f (Iic 0) :=
    Integrable.of_integral_ne_zero ((hleft.trans hl).trans_ne hpos.ne')
  have hu := setIntegral_union (μ := (volume : Measure ℝ))
    (disjoint_left.mpr (fun x hx hy ↦ (not_lt_of_ge hx) hy)) measurableSet_Ioi hil' hir
  rw [Iic_union_Ioi,Measure.restrict_univ,hleft,hl,hright] at hu
  change (∫ x, f x) = _
  linarith

noncomputable def density (p : Parameter) (x : ℝ) := exp (logDensity x p)
noncomputable def law (p : Parameter) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density p x))

theorem measurable_logDensity (p : Parameter) : Measurable (fun x ↦ logDensity x p) := by
  unfold logDensity
  fun_prop

theorem measurable_density (p : Parameter) : Measurable (density p) :=
  continuous_exp.measurable.comp (measurable_logDensity p)

end Asymptotics.Ged

namespace Asymptotics.GedSubunit

open ProbabilityTheory

/-! Moments, identification and the strict entropy gap hold for every
positive shape; the `Ged` statements below are restrictions. -/

abbrev Parameter := Ged.Parameter
def domain : Set Parameter := {p | 0<p.2.1 ∧ 0<p.2.2}
noncomputable abbrev logDensity := Ged.logDensity
noncomputable abbrev density := Ged.density
noncomputable abbrev law := Ged.law
open Ged (integral_kernel_moment)

theorem integral_standardized_kernel_moment {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    (∫ x : ℝ, (|x-p.1|/p.2.1)^q * exp (- (|x-p.1|/p.2.1)^p.2.2)) =
      p.2.1 * (2 * ((1/p.2.2) * Gamma ((q+1)/p.2.2))) := by
  have hs := hp.1
  let f (z : ℝ) := |z|^q * exp (-|z|^p.2.2)
  let g (z : ℝ) := f (p.2.1⁻¹*z)
  have ht := (measurePreserving_add_right (volume : Measure ℝ) (-p.1)).integral_comp
    (Homeomorph.addRight (-p.1)).measurableEmbedding g
  have h : (∫ x : ℝ, (|x-p.1|/p.2.1)^q * exp (- (|x-p.1|/p.2.1)^p.2.2)) =
      ∫ x, g (x+ -p.1) := by
    apply integral_congr_ae
    filter_upwards [] with x
    simp [g,f,abs_mul,abs_of_pos (inv_pos.mpr hs),div_eq_mul_inv,sub_eq_add_neg,mul_comm]
  rw [h,ht]
  change (∫ x, f (p.2.1⁻¹*x)) = _
  rw [Measure.integral_comp_inv_mul_left,abs_of_pos hs,smul_eq_mul]
  rw [integral_kernel_moment (hp.2) hq]


theorem density_eq {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    density p x = (2*p.2.1*Gamma (1+1/p.2.2))⁻¹ *
      exp (-(|x-p.1|/p.2.1)^p.2.2) := by
  have hν : 0 < p.2.2 := hp.2
  have hs := hp.1
  have hG := Gamma_pos_of_pos (show 0 < 1+1/p.2.2 by positivity)
  unfold density Ged.density Ged.logDensity
  rw [show -log (2*p.2.1*Gamma (1+1/p.2.2)) - (|x-p.1|/p.2.1)^p.2.2 = -log (2*p.2.1*Gamma (1+1/p.2.2)) + - (|x-p.1|/p.2.1)^p.2.2 by ring, exp_add,exp_neg,exp_log (by positivity : 0 < 2*p.2.1*Gamma (1+1/p.2.2))]

theorem integral_density {p : Parameter} (hp : p ∈ domain) :
    (∫ x, density p x) = 1 := by
  have hv : 0 < p.2.2 := hp.2
  have hs := hp.1
  simp_rw [density_eq hp]
  rw [integral_const_mul]
  have hh := integral_standardized_kernel_moment hp (q := 0) (by norm_num)
  simp only [rpow_zero,one_mul,zero_add] at hh
  rw [hh,add_comm 1 _,Gamma_add_one (one_div_ne_zero hv.ne')]
  field_simp [(Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) := by
  constructor
  unfold law Ged.law
  rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal
      (Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero))
      (ae_of_all _ fun x ↦ (exp_pos _).le),integral_density hp,ENNReal.ofReal_one]

theorem measurable_logDensity (p : Parameter) : Measurable (fun x ↦ logDensity x p) := by
  exact Ged.measurable_logDensity p

theorem measurable_density (p : Parameter) : Measurable (density p) :=
  continuous_exp.measurable.comp (measurable_logDensity p)

theorem integral_abs_standardized_rpow {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    (∫ x, (|x-p.1|/p.2.1)^q ∂law p) =
      Gamma ((q+1)/p.2.2) / Gamma (1/p.2.2) := by
  have hs := hp.1
  have hv := hp.2
  have hG := Gamma_pos_of_pos (one_div_pos.mpr hv)
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul
    (measurable_density p).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [he,smul_eq_mul]
  simp_rw [density_eq hp, mul_assoc, mul_comm (exp _) (_ ^ q)]
  rw [integral_const_mul, integral_standardized_kernel_moment hp hq,
    add_comm 1 _, Gamma_add_one (one_div_ne_zero hv.ne')]
  field_simp [hG.ne']

theorem integrable_abs_standardized_rpow {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    Integrable (fun x ↦ (|x-p.1|/p.2.1)^q) (law p) := by
  apply Integrable.of_integral_ne_zero
  rw [integral_abs_standardized_rpow hp hq]
  exact (div_pos (Gamma_pos_of_pos (div_pos (by linarith) (hp.2)))
    (Gamma_pos_of_pos (one_div_pos.mpr (hp.2)))).ne'

theorem integrable_logDensity_truth {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  let := law_isProbabilityMeasure hp
  exact (integrable_const _).sub (integrable_abs_standardized_rpow hp (by linarith [hp.2]))

theorem logDensity_identifiable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x, logDensity x p = logDensity x w) : p = w := by
  have hvp : 0 < p.2.2 := hp.2
  have hvw : 0 < w.2.2 := hw.2
  have h_peak (a : Parameter) (ha : a ∈ domain) (x : ℝ) (hx : x ≠ a.1) :
      logDensity x a < logDensity a.1 a := by
    have hv := ha.2
    have hr := rpow_pos_of_pos (div_pos (abs_pos.mpr (sub_ne_zero.mpr hx)) ha.1) a.2.2
    simp only [logDensity,Ged.logDensity,sub_self,abs_zero,zero_div,zero_rpow hv.ne',sub_zero]
    linarith
  have hμ : p.1 = w.1 := by
    by_contra hn
    have h₁ := h_peak p hp w.1 (Ne.symm hn)
    have h₂ := h_peak w hw p.1 hn
    rw [h w.1,h p.1] at h₁
    linarith
  have hconst := h p.1
  simp only [logDensity,Ged.logDensity,sub_self,abs_zero,zero_div,zero_rpow hvp.ne',sub_zero,
    ← hμ,zero_rpow hvw.ne'] at hconst
  have hpow (x : ℝ) : (|x-p.1|/p.2.1)^p.2.2 = (|x-p.1|/w.2.1)^w.2.2 := by
    have hx := h x
    unfold logDensity Ged.logDensity at hx
    rw [← hμ] at hx
    linarith
  have hs : p.2.1 = w.2.1 := by
    have hh := hpow (p.1+p.2.1)
    rw [add_sub_cancel_left,abs_of_pos hp.1,div_self hp.1.ne',one_rpow] at hh
    have he := (rpow_left_inj (div_nonneg hp.1.le hw.1.le) zero_le_one hvw.ne').mp
      (hh.symm.trans (one_rpow w.2.2).symm)
    exact (div_eq_one_iff_eq hw.1.ne').mp he
  have hv : p.2.2 = w.2.2 := by
    have hh := hpow (p.1+2*p.2.1)
    rw [add_sub_cancel_left,abs_of_pos (mul_pos (by norm_num) hp.1),
      ← hs, mul_div_cancel_right₀ _ hp.1.ne'] at hh
    exact (rpow_right_inj (by norm_num : (0:ℝ) < 2) (by norm_num)).mp hh
  exact Prod.ext hμ (Prod.ext hs hv)

theorem continuous_logDensity_obs {p : Parameter} (hp : p ∈ domain) :
    Continuous (fun x ↦ logDensity x p) := by
  unfold logDensity Ged.logDensity
  exact continuous_const.sub ((Real.continuous_rpow_const (hp.2.le)).comp
    ((continuous_id.sub continuous_const).abs.div_const _))

theorem continuousOn_logDensity_param (x : ℝ) : ContinuousOn (logDensity x) domain := by
  intro p hp
  have hs := hp.1
  have hv := hp.2
  have h1 : ContinuousAt (fun p : Parameter ↦ p.2.1) p := by fun_prop
  have h2 : ContinuousAt (fun p : Parameter ↦ p.2.2) p := by fun_prop
  have h3 : ContinuousAt (fun p : Parameter ↦ 1+1/p.2.2) p :=
    (continuousAt_const (y := (1:ℝ))).add ((continuousAt_const (y := (1:ℝ))).div h2 hv.ne')
  have hG := Gamma_pos_of_pos (show 0 < 1+1/p.2.2 by positivity)
  have hGa : ContinuousAt Gamma (1+1/p.2.2) :=
    (hasDerivAt_Gamma_of_pos (show 0 < 1+1/p.2.2 by positivity)).continuousAt
  have h4 : ContinuousAt (fun p : Parameter ↦ Gamma (1+1/p.2.2)) p :=
    hGa.comp' (f := fun q : Parameter ↦ 1+1/q.2.2) h3
  have hN := (((continuousAt_const (y := (2:ℝ))).mul h1).mul h4).log
    (show 2*p.2.1*Gamma (1+1/p.2.2) ≠ 0 by positivity)
  have hA : ContinuousAt (fun p : Parameter ↦ |x-p.1|/p.2.1) p := by
    exact ((continuousAt_const.sub (continuous_fst.continuousAt)).abs.div h1 hs.ne')
  exact (hN.neg.sub (hA.rpow h2 (Or.inr hv))).continuousWithinAt

theorem integrable_logDensity {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  let := law_isProbabilityMeasure hp
  let v := w.2.2
  let A := p.2.1 + |p.1-w.1|
  have hA : 0 < A := by dsimp [A]; linarith [hp.1,abs_nonneg (p.1-w.1)]
  let r (x : ℝ) := |x-p.1|/p.2.1
  have hr (x : ℝ) : 0 ≤ r x := div_nonneg (abs_nonneg _) hp.1.le
  have hv : 0 < v := hw.2
  let K := (2*A/w.2.1)^v
  have hK : 0 ≤ K := rpow_nonneg (div_nonneg (by positivity) hw.1.le) _
  have hi : Integrable (fun x ↦ K*(1+(r x)^v)) (law p) :=
    ((integrable_const _).add (integrable_abs_standardized_rpow hp (by linarith))).const_mul _
  apply (integrable_const (-log (2*w.2.1*Gamma (1+1/v)))).sub
  apply hi.mono' (by
    apply Measurable.aestronglyMeasurable
    fun_prop)
  filter_upwards [] with x
  have ht := abs_sub_le x p.1 w.1
  have he : |x-p.1| = p.2.1*r x := by dsimp [r]; field_simp [hp.1.ne']
  have hL : |x-w.1| ≤ 2*A*max 1 (r x) := by
    rw [he] at ht
    have h₁ := mul_le_mul_of_nonneg_left (le_max_right 1 (r x)) hp.1.le
    have h₂ := mul_le_mul_of_nonneg_left (le_max_left 1 (r x)) (abs_nonneg (p.1-w.1))
    have h₃ : 0 ≤ A*max 1 (r x) := mul_nonneg hA.le (zero_le_one.trans (le_max_left _ _))
    dsimp [A] at *
    nlinarith
  have hR := rpow_le_rpow (div_nonneg (abs_nonneg _) hw.1.le)
    (div_le_div_of_nonneg_right hL hw.1.le) hv.le
  have he' : 2*A*max 1 (r x)/w.2.1 = max 1 (r x)*(2*A/w.2.1) := by ring
  rw [he',mul_rpow (zero_le_one.trans (le_max_left _ _))
    (div_nonneg (by positivity) hw.1.le)] at hR
  rw [Real.norm_of_nonneg (rpow_nonneg (div_nonneg (abs_nonneg _) hw.1.le) _)]
  change (|x-w.1|/w.2.1)^v ≤ _
  apply hR.trans
  by_cases hh : 1 ≤ r x
  · rw [max_eq_right hh]
    dsimp [K]
    nlinarith
  · rw [max_eq_left (le_of_not_ge hh),one_rpow,one_mul]
    dsimp [K]
    nlinarith [rpow_nonneg (hr x) v]

/-- Strict population separation by the log inequality and identifiability. -/
theorem integral_logDensity_lt {p w : Parameter} (hp : p ∈ domain)
    (hw : w ∈ domain) (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p := by
  let f := density p
  let r := density w
  let F := fun x ↦ r x - f x - f x*(logDensity x w-logDensity x p)
  have hf (x : ℝ) : 0 < f x := exp_pos _
  have hr (x : ℝ) : 0 < r x := exp_pos _
  have hF : Continuous F :=
    ((continuous_exp.comp (continuous_logDensity_obs hw)).sub
      (continuous_exp.comp (continuous_logDensity_obs hp))).sub
      ((continuous_exp.comp (continuous_logDensity_obs hp)).mul
        ((continuous_logDensity_obs hw).sub (continuous_logDensity_obs hp)))
  have hweight : Integrable (fun x ↦ f x*(logDensity x w-logDensity x p)) := by
    have h := (integrable_logDensity hp hw).sub (integrable_logDensity_truth hp)
    unfold law Ged.law at h
    rw [integrable_withDensity_iff_integrable_smul' (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (hf x).le
    simpa only [he,smul_eq_mul,Pi.sub_apply,f] using h
  have hfi : Integrable f :=
    Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero)
  have hri : Integrable r :=
    Integrable.of_integral_ne_zero ((integral_density hw).trans_ne one_ne_zero)
  have he (x : ℝ) : F x = f x*(r x/f x-1-log (r x/f x)) := by
    unfold F
    rw [log_div (hr x).ne' (hf x).ne']
    change r x-f x-f x*(logDensity x w-logDensity x p) =
      f x*(r x/f x-1-(log (exp (logDensity x w))-log (exp (logDensity x p))))
    rw [log_exp,log_exp]
    field_simp [(hf x).ne']
  have hn (x : ℝ) : 0 ≤ F x := by
    rw [he]
    exact mul_nonneg (hf x).le (sub_nonneg.mpr (log_le_sub_one_of_pos (div_pos (hr x) (hf x))))
  obtain ⟨y,hy⟩ : ∃ y, f y ≠ r y := by
    by_contra! h
    apply hne
    symm
    apply logDensity_identifiable hp hw
    intro x
    exact exp_injective (h x)
  have hstrict : 0 < F y := by
    rw [he]
    have hd : r y/f y ≠ 1 := by
      intro h
      exact hy ((div_eq_one_iff_eq (hf y).ne').mp h).symm
    exact mul_pos (hf y) (sub_pos.mpr (log_lt_sub_one_of_pos (div_pos (hr y) (hf y)) hd))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF ((hri.sub hfi).sub hweight)
    hn (x := y) hstrict.ne'
  have hLaw : (∫ x, logDensity x w-logDensity x p ∂law p) =
      ∫ x, f x*(logDensity x w-logDensity x p) := by
    unfold law Ged.law
    rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have he' (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (hf x).le
    simp only [he',smul_eq_mul]
    rfl
  rw [show (∫ x,F x) = (∫ x,r x-f x) - ∫ x,f x*(logDensity x w-logDensity x p) from
    integral_sub (hri.sub hfi) hweight,integral_sub hri hfi,
    show (∫ x,r x) = 1 from integral_density hw,
    show (∫ x,f x) = 1 from integral_density hp,← hLaw,
    integral_sub (integrable_logDensity hp hw) (integrable_logDensity_truth hp)] at hpos
  linarith

end Asymptotics.GedSubunit

namespace Asymptotics.Ged

theorem subunit_of_mem {p : Parameter} (hp : p ∈ domain) : p ∈ GedSubunit.domain :=
  ⟨hp.1,zero_lt_one.trans_le hp.2⟩

theorem integral_standardized_kernel_moment {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    (∫ x : ℝ, (|x-p.1|/p.2.1)^q * exp (- (|x-p.1|/p.2.1)^p.2.2)) =
      p.2.1 * (2 * ((1/p.2.2) * Gamma ((q+1)/p.2.2))) :=
  GedSubunit.integral_standardized_kernel_moment (subunit_of_mem hp) hq

theorem density_eq {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    density p x = (2*p.2.1*Gamma (1+1/p.2.2))⁻¹ *
      exp (-(|x-p.1|/p.2.1)^p.2.2) :=
  GedSubunit.density_eq (subunit_of_mem hp) x

theorem integral_density {p : Parameter} (hp : p ∈ domain) :
    (∫ x, density p x) = 1 :=
  GedSubunit.integral_density (subunit_of_mem hp)

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) :=
  GedSubunit.law_isProbabilityMeasure (subunit_of_mem hp)

theorem integral_abs_standardized_rpow {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    (∫ x, (|x-p.1|/p.2.1)^q ∂law p) =
      Gamma ((q+1)/p.2.2) / Gamma (1/p.2.2) :=
  GedSubunit.integral_abs_standardized_rpow (subunit_of_mem hp) hq

theorem integrable_abs_standardized_rpow {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    Integrable (fun x ↦ (|x-p.1|/p.2.1)^q) (law p) :=
  GedSubunit.integrable_abs_standardized_rpow (subunit_of_mem hp) hq

theorem integrable_logDensity_truth {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (law p) :=
  GedSubunit.integrable_logDensity_truth (subunit_of_mem hp)

theorem integrable_abs_observation {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x : ℝ ↦ |x|) (law p) := by
  letI := law_isProbabilityMeasure hp
  have hi := (integrable_abs_standardized_rpow hp (q := 1) (by norm_num)).const_mul p.2.1
  simp only [rpow_one] at hi
  have hi' : Integrable (fun x : ℝ ↦ |x-p.1|) (law p) := by
    apply hi.congr
    filter_upwards [] with x
    field_simp [hp.1.ne']
  apply (hi'.add (integrable_const |p.1|)).mono' continuous_abs.aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_eq_abs,abs_abs]
  simpa using abs_sub_le x p.1 0

theorem law_null_iff (p : Parameter) (A : Set ℝ) :
    law p A = 0 ↔ volume A = 0 := by
  rw [law,withDensity_apply_eq_zero (measurable_density p).ennreal_ofReal]
  have h : {x : ℝ | ENNReal.ofReal (density p x) ≠ 0} = univ := by
    ext x
    simp [density, exp_pos]
  rw [h,univ_inter]

theorem positive_tail {p : Parameter} (hp : p ∈ domain) (M : ℝ) :
    0 < (law p).real {x : ℝ | M ≤ |x|} := by
  letI := law_isProbabilityMeasure hp
  apply ENNReal.toReal_pos
  · intro h
    have hz := (law_null_iff p _).mp h
    have hsub : Ioo (max 0 M) (max 0 M+1) ⊆ {x : ℝ | M ≤ |x|} := by
      intro x hx
      have hxp := lt_of_le_of_lt (le_max_left 0 M) hx.1
      change M ≤ |x|
      rw [abs_of_pos hxp]
      exact (le_max_right 0 M).trans hx.1.le
    have hzero : volume (Ioo (max 0 M) (max 0 M+1)) = 0 :=
      by
        have hh := measure_mono (μ := (volume : Measure ℝ)) hsub
        rw [hz] at hh
        exact le_antisymm hh bot_le
    simp at hzero
  · exact measure_ne_top _ _

theorem pair_ae_ne {p : Parameter} (hp : p ∈ domain) :
    ∀ᵐ z ∂(Measure.pi fun _ : Fin 2 ↦ law p), z 0 ≠ z 1 := by
  letI := law_isProbabilityMeasure hp
  have hh : ∀ᵐ z ∂((law p).prod (law p)), z.1 ≠ z.2 := by
    rw [Measure.ae_prod_iff_ae_ae (by exact (measurableSet_eq_fun (measurable_fst : Measurable (Prod.fst : ℝ × ℝ → ℝ)) measurable_snd).compl)]
    filter_upwards [] with x
    have h : ∀ᵐ y ∂law p, y ≠ x := by
      rw [ae_iff]
      simpa [law_null_iff] using (measure_singleton x : volume {x} = 0)
    filter_upwards [h] with y hy
    exact hy.symm
  have he := measurePreserving_finTwoArrow (law p)
  apply ae_of_ae_map (p := fun z : ℝ × ℝ ↦ z.1 ≠ z.2) he.measurable.aemeasurable
  rwa [he.map_eq]

theorem pair_distance_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun z : Fin 2 → ℝ ↦ |z 0-z 1|) (Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_isProbabilityMeasure hp
  have hi := integrable_abs_observation hp
  have h₀ := (measurePreserving_eval (fun _ : Fin 2 ↦ law p) 0).integrable_comp_of_integrable hi
  have h₁ := (measurePreserving_eval (fun _ : Fin 2 ↦ law p) 1).integrable_comp_of_integrable hi
  apply (h₀.add h₁).mono' (by fun_prop)
  filter_upwards [] with z
  rw [Real.norm_eq_abs,abs_abs]
  simpa using abs_sub_le (z 0) 0 (z 1)

theorem pair_distance_integral_pos {p : Parameter} (hp : p ∈ domain) :
    0 < ∫ z : Fin 2 → ℝ, |z 0-z 1| ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_isProbabilityMeasure hp
  have h := pair_ae_ne hp
  have hi := pair_distance_integrable hp
  apply lt_of_le_of_ne (integral_nonneg fun _ ↦ abs_nonneg _) 
  intro he
  have hz := (integral_eq_zero_iff_of_nonneg (fun _ ↦ abs_nonneg _) hi).1 he.symm
  have hfalse : ∀ᵐ z ∂(Measure.pi fun _ : Fin 2 ↦ law p), False := by
    filter_upwards [h,hz] with z hn hz
    exact hn (sub_eq_zero.mp (abs_eq_zero.mp hz))
  rw [ae_iff] at hfalse
  simp at hfalse

private noncomputable def spike (t : ℝ) : ℝ := max 0 (-log t)

private theorem measurable_spike : Measurable spike := by
  unfold spike
  fun_prop

private theorem integrable_spike : Integrable spike volume := by
  have hi : IntegrableOn (fun t : ℝ ↦ log t) (Icc (-1) 1) volume :=
    (intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num)).mp
      intervalIntegral.intervalIntegrable_log'
  have h : IntegrableOn spike (Icc (-1) 1) volume := by
    refine hi.norm.mono' measurable_spike.aestronglyMeasurable (ae_of_all _ fun t ↦ ?_)
    rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_of_nonneg (le_max_left _ _)]
    exact max_le (abs_nonneg _) (neg_le_abs _)
  apply (integrable_indicator_iff measurableSet_Icc).mpr h |>.congr
  refine ae_of_all _ fun t ↦ ?_
  by_cases ht : t ∈ Icc (-1 : ℝ) 1
  · exact indicator_of_mem ht _
  rw [indicator_of_notMem ht]
  have ht' : 1 ≤ |t| := by
    by_contra! hh
    exact ht ⟨(abs_lt.mp hh).1.le, (abs_lt.mp hh).2.le⟩
  unfold spike
  rw [← Real.log_abs]
  exact (max_eq_left (neg_nonpos.mpr (Real.log_nonneg ht'))).symm

private theorem integrable_spike_prod {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x : ℝ × ℝ ↦ spike (x.1 - x.2)) ((law p).prod (law p)) := by
  letI := law_isProbabilityMeasure hp
  let f := density p
  let K := (2*p.2.1*Gamma (1+1/p.2.2))⁻¹
  have hKpos : 0 < K := by
    have hs := hp.1
    have hv := zero_lt_one.trans_le hp.2
    have hg := Gamma_pos_of_pos (show 0 < 1+1/p.2.2 by positivity)
    dsimp [K]
    positivity
  have hK (x : ℝ) : f x ≤ K := by
    rw [show f x = _ from density_eq hp x]
    exact mul_le_of_le_one_right hKpos.le
      (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg
        (div_nonneg (abs_nonneg _) hp.1.le) _)))
  have hsym (x y : ℝ) : spike (x-y) = spike (y-x) := by
    unfold spike
    rw [← log_abs (x-y), ← log_abs (y-x), abs_sub_comm x y]
  have htranslate (x : ℝ) : Integrable (fun y ↦ K * spike (x-y)) := by
    simp_rw [hsym x]
    exact (integrable_spike.comp_sub_right x).const_mul K
  have hsp (t : ℝ) : 0 ≤ spike t := le_max_left _ _
  have hdom (x y : ℝ) : ‖f y * spike (x-y)‖ ≤ K * spike (x-y) := by
    rw [Real.norm_of_nonneg (mul_nonneg (show 0 ≤ f y from (exp_pos _).le) (hsp _))]
    exact mul_le_mul_of_nonneg_right (hK y) (hsp _)
  have hwi (x : ℝ) : Integrable (fun y ↦ f y * spike (x-y)) :=
    (htranslate x).mono' ((measurable_density p).mul
      (measurable_spike.comp (measurable_const.sub measurable_id))).aestronglyMeasurable
      (ae_of_all _ (hdom x))
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  have hfi (x : ℝ) : Integrable (fun y ↦ spike (x-y)) (law p) := by
    rw [law, integrable_withDensity_iff_integrable_smul' (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa only [he,smul_eq_mul] using hwi x
  have hm : Measurable (fun x : ℝ × ℝ ↦ spike (x.1-x.2)) :=
    measurable_spike.comp (measurable_fst.sub measurable_snd)
  refine (integrable_prod_iff hm.aestronglyMeasurable).mpr ⟨ae_of_all _ hfi, ?_⟩
  refine (integrable_const (K * ∫ y, spike y)).mono'
    hm.aestronglyMeasurable.norm.integral_prod_right' (ae_of_all _ fun x ↦ ?_)
  have hen (y : ℝ) : ‖spike (x-y)‖ = spike (x-y) :=
    Real.norm_of_nonneg (hsp _)
  simp_rw [hen]
  rw [Real.norm_of_nonneg (integral_nonneg fun y ↦ hsp (x-y)), law,
    integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [he, smul_eq_mul]
  calc
    _ ≤ ∫ y, K * spike (x-y) := integral_mono (hwi x) (htranslate x) fun y ↦
      mul_le_mul_of_nonneg_right (hK y) (hsp _)
    _ = _ := by simp_rw [hsym x]; rw [integral_const_mul, integral_sub_right_eq_self]

theorem pair_log_distance_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun z : Fin 2 → ℝ ↦ log |z 0-z 1|)
      (Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := law_isProbabilityMeasure hp
  have hi := (measurePreserving_finTwoArrow (law p)).integrable_comp_of_integrable
    (integrable_spike_prod hp)
  have hm : Measurable (fun z : Fin 2 → ℝ ↦ |z 0-z 1|) := by fun_prop
  apply ((pair_distance_integrable hp).add hi).mono' (measurable_log.comp hm).aestronglyMeasurable
  filter_upwards [] with z
  change ‖log |z 0-z 1|‖ ≤ |z 0-z 1| + spike (z 0-z 1)
  rw [Real.norm_eq_abs,abs_le]
  constructor
  · unfold spike
    rw [log_abs]
    linarith [le_max_right 0 (-log (z 0-z 1)),abs_nonneg (z 0-z 1)]
  · linarith [log_le_self (abs_nonneg (z 0-z 1)),show 0 ≤ spike (z 0-z 1) from le_max_left _ _]

/-- Unconditional confinement at every fitted GED truth. -/
theorem confines_at_truth {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity p) (domain \ K) δ := by
  letI := law_isProbabilityMeasure hp
  exact confines sample p (measurable_logDensity p) (integrable_logDensity_truth hp)
    (integrable_abs_observation hp) (positive_tail hp) (pair_ae_ne hp)
    (pair_distance_integrable hp) (pair_log_distance_integrable hp)
    (pair_distance_integral_pos hp)

theorem logDensity_identifiable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x, logDensity x p = logDensity x w) : p = w :=
  GedSubunit.logDensity_identifiable (subunit_of_mem hp) (subunit_of_mem hw) h

theorem continuous_logDensity_obs {p : Parameter} (hp : p ∈ domain) :
    Continuous (fun x ↦ logDensity x p) :=
  GedSubunit.continuous_logDensity_obs (subunit_of_mem hp)

theorem continuousOn_logDensity_param (x : ℝ) : ContinuousOn (logDensity x) domain :=
  (GedSubunit.continuousOn_logDensity_param x).mono fun _ hp ↦ subunit_of_mem hp

theorem integrable_logDensity {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) :=
  GedSubunit.integrable_logDensity (subunit_of_mem hp) (subunit_of_mem hw)

theorem integral_logDensity_lt {p w : Parameter} (hp : p ∈ domain)
    (hw : w ∈ domain) (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p :=
  GedSubunit.integral_logDensity_lt (subunit_of_mem hp) (subunit_of_mem hw) hne

/-- Every asymptotically competitive measurable sequence with vanishing
mean-likelihood slack is consistent in the kernel chart, on the full
fitted domain (including shape one). -/
theorem consistent_near_maximizers {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  letI := law_isProbabilityMeasure hp
  obtain ⟨K,hK,hKD,hE⟩ := confines_at_truth hp sample
  apply consistent_of_positive_excludes m hE _ hs hfit
  intro ε hε
  let A := K ∩ {θ : Parameter | ε ≤ dist θ p}
  have hA : IsCompact A := hK.inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p ∉ A := by
    intro hh
    have he : ε ≤ dist p p := hh.2
    simp at he
    linarith
  apply compact_excludes_of_continuous sample hA inter_subset_left hpA
    (measurable_logDensity p) (integrable_logDensity_truth hp)
    (fun q _ ↦ measurable_logDensity q) (fun q hq ↦ integrable_logDensity hp (hKD hq))
    (fun x ↦ (continuousOn_logDensity_param x).mono hKD) _ 
    (fun q hq hn ↦ integral_logDensity_lt hp (hKD hq) hn)
  intro q hq
  obtain ⟨c,hc,hG⟩ := exists_normalizer_lower
  let a := q.2.1/2
  have ha : 0 < a := half_pos (hKD hq).1
  let W : Set Parameter := {u | a < u.2.1}
  have hW : IsOpen W := isOpen_lt continuous_const (continuous_fst.comp continuous_snd)
  refine ⟨W,fun _ ↦ -log (2*c*a),hW,?_,integrable_const _,?_⟩
  · change a < q.2.1
    dsimp [a]
    linarith [(hKD hq).1]
  · filter_upwards [] with x
    intro u hu
    have h := logDensity_le hc hG (hKD hu.1) x
    have hl := log_le_log (show 0 < 2*c*a by positivity)
      (mul_le_mul_of_nonneg_left (show a ≤ u.2.1 from hu.2.le) (by positivity : 0 ≤ 2*c))
    linarith

theorem consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_near_maximizers hp sample m (slack := fun _ _ ↦ 0) (by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [not_le.mpr hε, tendsto_const_nhds])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,?_⟩
  have h := hfit.2 hp
  change sampleLogLikelihood sample logDensity n ω p ≤
    sampleLogLikelihood sample logDensity n ω (m.estimate n ω) at h
  apply sub_nonpos.mpr
  exact mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)

/-- Linear independence modulo constants of the three standardized
score shapes. The location term is odd, while the scale and shape terms
are even; the latter differ by a logarithmic factor. -/
theorem score_shapes_independent {v a b c k : ℝ} (hv : 1 < v)
    (h : ∀ z : ℝ, a * ((if z < 0 then (-1:ℝ) else 1) * |z|^(v-1)) +
      b * |z|^v + c * (|z|^v*log |z|) = k) :
    a = 0 ∧ b = 0 ∧ c = 0 := by
  have h0 := h 0
  have hv0 : v ≠ 0 := by linarith
  have hv1 : v-1 ≠ 0 := by linarith
  simp [zero_rpow hv0,zero_rpow hv1] at h0
  have h1 := h 1
  have hm := h (-1)
  norm_num [show |(-1:ℝ)| = 1 by norm_num] at h1 hm
  have ha : a = 0 := by linarith
  have hb : b = 0 := by linarith
  have h2 := h 2
  have ht : 0 < (2:ℝ)^v * log 2 := mul_pos (rpow_pos_of_pos (by norm_num) _)
    (log_pos (by norm_num))
  have he : c*((2:ℝ)^v*log 2) = 0 := by
    simpa only [ha,hb,zero_mul,zero_add,abs_of_pos (by norm_num : (0:ℝ)<2),← h0] using h2
  have hc : c = 0 := (mul_eq_zero.mp he).resolve_right ht.ne'
  exact ⟨ha,hb,hc⟩

/-- Smooth positive factor on the feasible shape domain, extended
continuously off it by clamping the shape at one. -/
noncomputable def reportFactor (v : ℝ) :=
  UnivariateML.Ged.sdFactor (max 1 v)

theorem reportFactor_pos (v : ℝ) : 0 < reportFactor v := by
  have hv : 0 < max 1 v := zero_lt_one.trans_le (le_max_left _ _)
  unfold reportFactor UnivariateML.Ged.sdFactor
  exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (by positivity))
    (Gamma_pos_of_pos (by positivity)))

theorem continuous_reportFactor : Continuous reportFactor := by
  unfold reportFactor UnivariateML.Ged.sdFactor
  have hM : Continuous (fun v : ℝ ↦ max 1 v) := continuous_const.max continuous_id
  have hMp (v : ℝ) : 0 < max 1 v := zero_lt_one.trans_le (le_max_left _ _)
  have hg (k : ℝ) (hk : 0 < k) : Continuous (fun v : ℝ ↦ Gamma (k/max 1 v)) := by
    apply continuous_iff_continuousAt.mpr
    intro v
    have h₁ : ContinuousAt (fun v : ℝ ↦ k/max 1 v) v :=
      (continuousAt_const (y := k)).div hM.continuousAt (hMp v).ne'
    have h₂ : ContinuousAt Gamma (k/max 1 v) :=
      (hasDerivAt_Gamma_of_pos (div_pos hk (hMp v))).continuousAt
    exact h₂.comp' (f := fun v : ℝ ↦ k/max 1 v) h₁
  exact ((hg 3 (by norm_num)).div (hg 1 one_pos)
    (fun v ↦ (Gamma_pos_of_pos (one_div_pos.mpr (hMp v))).ne')).sqrt

noncomputable def report (p : Parameter) : Parameter :=
  (p.1,p.2.1*reportFactor p.2.2,p.2.2)

noncomputable def chart (p : Parameter) : Parameter :=
  (p.1,p.2.1/reportFactor p.2.2,p.2.2)

theorem continuous_report : Continuous report := by
  unfold report
  have h : Continuous (fun p : Parameter ↦ reportFactor p.2.2) :=
    continuous_reportFactor.comp (continuous_snd.comp continuous_snd)
  exact continuous_fst.prodMk (((continuous_fst.comp continuous_snd).mul h).prodMk
    (continuous_snd.comp continuous_snd))

theorem continuous_chart : Continuous chart := by
  unfold chart
  have h : Continuous (fun p : Parameter ↦ reportFactor p.2.2) :=
    continuous_reportFactor.comp (continuous_snd.comp continuous_snd)
  exact continuous_fst.prodMk
    ((continuous_fst.comp continuous_snd).div h (fun p ↦ (reportFactor_pos p.2.2).ne')
      |>.prodMk (continuous_snd.comp continuous_snd))

theorem report_chart (p : Parameter) : report (chart p) = p := by
  unfold report chart
  simp [(reportFactor_pos p.2.2).ne']

theorem chart_report (p : Parameter) : chart (report p) = p := by
  unfold report chart
  simp [(reportFactor_pos p.2.2).ne']

theorem chart_mem {p : Parameter} (hp : p ∈ domain) : chart p ∈ domain :=
  ⟨div_pos hp.1 (reportFactor_pos _),hp.2⟩

noncomputable def reportedLogDensity (x : ℝ) (p : Parameter) : ℝ :=
  logDensity x (chart p)

noncomputable def reportedLaw (p : Parameter) := law (chart p)

theorem reported_finLogLikelihood_eq {p : Parameter} (hp : p ∈ domain) (x : Fin n → ℝ) :
    finLogLikelihood reportedLogDensity x p =
      UnivariateML.Ged.logLik p.2.2 x (p.1,p.2.1) := by
  change finLogLikelihood logDensity x (chart p) = _
  rw [finLogLikelihood_eq,
    UnivariateML.TwoPieceGED.kernelLogLik_eq (zero_lt_one.trans_le (chart_mem hp).2) (chart_mem hp).1]
  have hF : reportFactor p.2.2 = UnivariateML.Ged.sdFactor p.2.2 := by
    unfold reportFactor
    rw [max_eq_right hp.2]
  simp [chart,← hF,(reportFactor_pos p.2.2).ne']

/-- Consistency in the reported mean, standard deviation, shape coordinates.
The mean slack may tend to zero arbitrarily slowly for consistency alone. -/
theorem consistent_reported_near_maximizers {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (reportedLaw p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample reportedLogDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  let u : EstimatorSequence Ω Parameter :=
    ⟨fun n ω ↦ chart (m.estimate n ω),
      fun n ↦ continuous_chart.measurable.comp (m.measurable_estimate n)⟩
  have hc : Consistent P u.estimate (chart p) := by
    apply consistent_near_maximizers (chart_mem hp) sample u hs
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hω h
    exact hω ⟨chart_mem h.1,h.2⟩
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  obtain ⟨δ,hδ,hδe⟩ := Metric.continuousAt_iff.mp
    (continuous_report.continuousAt (x := chart p)) ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hc δ hδ)
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hω
  by_contra h
  have hn : dist (u.estimate n ω) (chart p) < δ := lt_of_not_ge h
  have h' := hδe hn
  change dist (report (chart (m.estimate n ω))) (report (chart p)) < ε at h'
  rw [report_chart,report_chart] at h'
  exact not_lt_of_ge hω h'

/-- Confinement in reported coordinates, ready for restriction to closed
held slices. -/
theorem reported_confines {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (reportedLaw p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > (0 : ℝ), Excludes P (meanGap sample reportedLogDensity p) (domain \ K) δ := by
  obtain ⟨K,hK,hKD,d,hd,G,hG,hE⟩ := confines_at_truth (chart_mem hp) sample
  refine ⟨report '' K,hK.image continuous_report,?_,d,hd,G,hG,?_⟩
  · rintro q ⟨u,hu,rfl⟩
    exact ⟨mul_pos (hKD hu).1 (reportFactor_pos _),(hKD hu).2⟩
  · intro n ω hw q hq
    have hqc : chart q ∈ domain \ K := by
      refine ⟨chart_mem hq.1,?_⟩
      intro hh
      exact hq.2 ⟨chart q,hh,report_chart q⟩
    exact hE n ω hw (chart q) hqc

end Asymptotics.Ged
