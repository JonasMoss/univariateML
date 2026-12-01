module

public import Asymptotics.Threshold.Exponential
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-! # Joint maximum-likelihood limits for Pareto and power -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- Pareto law in dossier order `(a, b)`, obtained from an exponential log ratio. -/
noncomputable def paretoLaw (a b : ℝ) : Measure ℝ :=
  (expMeasure a).map (fun y ↦ b * Real.exp y)

/-- Power law in dossier order `(alpha, beta)`, obtained from an exponential log ratio. -/
noncomputable def powerLaw (alpha beta : ℝ) : Measure ℝ :=
  (expMeasure beta).map (fun y ↦ alpha * Real.exp (-y))

/-- The Pareto threshold error has exponential limit of rate `a / b`. -/
theorem pareto_endpoint_limit {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (sample : IIDSample P (paretoLaw a b)) :
    let := isProbabilityMeasure_expMeasure (div_pos ha hb)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * (sampleMin sample n ω - b))
      atTop id (fun _ ↦ P) (expMeasure (a / b)) := by
  let := isProbabilityMeasure_expMeasure ha
  let : IsProbabilityMeasure (paretoLaw a b) := by
    unfold paretoLaw
    infer_instance
  let g := fun s : ℝ ↦ Real.log ((b + s) / b)
  have hg : g 0 = 0 := by simp [g, hb.ne']
  have hd : HasDerivAt g b⁻¹ 0 := by
    have h := (((hasDerivAt_id (0 : ℝ)).const_add b).div_const b).log
      (by simp [hb.ne'])
    simpa [g, hb.ne', div_eq_mul_inv] using h
  have hpos : ∀ᶠ s in 𝓝[>] (0 : ℝ), 0 ≤ g s := by
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
    exact Real.log_nonneg ((le_div_iff₀ hb).mpr (by linarith [show 0 < s from hs]))
  apply lower_endpoint_limit sample (div_pos ha hb)
  have h := exp_cdf_slope ha hg hd hpos
  rw [← div_eq_mul_inv] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
  congr 1
  rw [cdf_eq_real, cdf_eq_real, paretoLaw, measureReal_def, measureReal_def,
    Measure.map_apply (by fun_prop) measurableSet_Iic]
  congr 2
  ext y
  change y ≤ Real.log ((b + s) / b) ↔ b * Real.exp y ≤ b + s
  rw [Real.le_log_iff_exp_le (div_pos (by linarith [show 0 < s from hs]) hb),
    le_div_iff₀ hb, mul_comm b]

/-- The power upper endpoint error has exponential limit of rate `beta / alpha`. -/
theorem power_endpoint_limit {alpha beta : ℝ} (ha : 0 < alpha) (hb : 0 < beta)
    (sample : IIDSample P (powerLaw alpha beta)) :
    let := isProbabilityMeasure_expMeasure (div_pos hb ha)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * (alpha - sampleMax sample n ω))
      atTop id (fun _ ↦ P) (expMeasure (beta / alpha)) := by
  let := isProbabilityMeasure_expMeasure hb
  let : IsProbabilityMeasure (powerLaw alpha beta) := by
    unfold powerLaw
    infer_instance
  let g := fun s : ℝ ↦ -Real.log ((alpha - s) / alpha)
  have hg : g 0 = 0 := by simp [g, ha.ne']
  have hd : HasDerivAt g alpha⁻¹ 0 := by
    have h := ((((hasDerivAt_id (0 : ℝ)).const_sub alpha).div_const alpha).log
      (by simp [ha.ne'])).neg
    simpa [g, Pi.neg_def, ha.ne', div_eq_mul_inv] using h
  have hneartop : ∀ᶠ s in 𝓝[>] (0 : ℝ), s < alpha :=
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds ha)
  have hpos : ∀ᶠ s in 𝓝[>] (0 : ℝ), 0 ≤ g s := by
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ)), hneartop] with s hs hsa
    apply neg_nonneg.mpr
    exact Real.log_nonpos (div_pos (sub_pos.mpr hsa) ha).le
      ((div_le_one₀ ha).mpr (sub_le_self _ (show 0 ≤ s from (show 0 < s from hs).le)))
  apply upper_endpoint_limit sample (div_pos hb ha)
  have h := exp_cdf_slope hb hg hd hpos
  rw [← div_eq_mul_inv] at h
  apply h.congr'
  filter_upwards [hneartop] with s hs
  congr 1
  rw [cdf_eq_real, powerLaw, measureReal_def, measureReal_def,
    Measure.map_apply (by fun_prop) measurableSet_Ici]
  congr 2
  ext y
  change y ≤ -Real.log ((alpha - s) / alpha) ↔ alpha - s ≤ alpha * Real.exp (-y)
  rw [le_neg, Real.log_le_iff_le_exp (div_pos (sub_pos.mpr hs) ha), div_le_iff₀ ha,
    mul_comm alpha]

private noncomputable def logSample {rate : ℝ} (sample : IIDSample P ν) (g : ℝ → ℝ)
    (hg : Measurable g) (h : ν.map g = expMeasure rate) : IIDSample P (expMeasure rate) where
  obs i := g ∘ sample.obs i
  independent := sample.independent.comp (fun _ ↦ g) (fun _ ↦ hg)
  law i := (show HasLaw g (expMeasure rate) ν from ⟨hg.aemeasurable, h⟩).comp (sample.law i)

private theorem paretoLog_law {a b : ℝ} (hb : 0 < b) :
    (paretoLaw a b).map (fun x ↦ Real.log (x / b)) = expMeasure a := by
  rw [paretoLaw, Measure.map_map (by fun_prop) (by fun_prop)]
  have he : (fun x : ℝ ↦ Real.log (x / b)) ∘ (fun y ↦ b * Real.exp y) = id := by
    ext y
    simp [hb.ne']
  rw [he, Measure.map_id]

private theorem powerLog_law {alpha beta : ℝ} (ha : 0 < alpha) :
    (powerLaw alpha beta).map (fun x ↦ -Real.log (x / alpha)) = expMeasure beta := by
  rw [powerLaw, Measure.map_map (by fun_prop) (by fun_prop)]
  have he : (fun x : ℝ ↦ -Real.log (x / alpha)) ∘ (fun y ↦ alpha * Real.exp (-y)) = id := by
    ext y
    simp [ha.ne']
  rw [he, Measure.map_id]

/-- The log ratios of Pareto data form an exponential sample of rate `a`. -/
noncomputable def paretoLogs {a b : ℝ} (hb : 0 < b)
    (sample : IIDSample P (paretoLaw a b)) : IIDSample P (expMeasure a) :=
  logSample sample (fun x ↦ Real.log (x / b)) (by fun_prop) (paretoLog_law hb)

/-- The log ratios of power data form an exponential sample of rate `beta`. -/
noncomputable def powerLogs {alpha beta : ℝ} (ha : 0 < alpha)
    (sample : IIDSample P (powerLaw alpha beta)) : IIDSample P (expMeasure beta) :=
  logSample sample (fun x ↦ -Real.log (x / alpha)) (by fun_prop) (powerLog_law ha)

omit [IsProbabilityMeasure P] in
private theorem sample_positive {a : ℝ} {g : ℝ → ℝ} (hg : Measurable g) (hpos : ∀ x, 0 < g x)
    (sample : IIDSample P ((expMeasure a).map g)) :
    ∀ᵐ ω ∂P, ∀ i, 0 < sample.obs i ω := by
  apply ae_all_iff.mpr
  intro i
  apply ((sample.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
  exact (ae_map_iff hg.aemeasurable measurableSet_Ioi).mpr (ae_of_all _ hpos)

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
private theorem mono_sampleMin {a : ℝ} (s : IIDSample P ν) (r : IIDSample P (expMeasure a))
    {n : ℕ} (hn : 0 < n) (ω : Ω) {g : ℝ → ℝ} (hg : StrictMono g)
    (he : ∀ i, s.obs i ω = g (r.obs i ω)) :
    sampleMin s n ω = g (sampleMin r n ω) := by
  have hn' := Finset.nonempty_range_iff.mpr hn.ne'
  have hspec : ∃ i < n, sampleMin r n ω = r.obs i ω := by
    obtain ⟨i, hi, hm⟩ := Finset.exists_mem_eq_inf' hn' (fun i ↦ r.obs i ω)
    exact ⟨i, Finset.mem_range.mp hi, by simpa [sampleMin, hn.ne'] using hm⟩
  obtain ⟨i, hi, hmin⟩ := hspec
  refine eq_of_forall_lt_iff fun t ↦ ?_
  rw [lt_sampleMin_iff _ hn]
  constructor
  · intro h
    simpa [he, hmin] using h i hi
  · intro h j hj
    have hle : sampleMin r n ω ≤ r.obs j ω := by
      unfold sampleMin
      rw [dite_eq_left hn']
      exact Finset.inf'_le (fun i ↦ r.obs i ω) (Finset.mem_range.mpr hj)
    rw [he]
    exact h.trans_le (hg.monotone hle)

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
private theorem antitone_sampleMax {a : ℝ} (s : IIDSample P ν) (r : IIDSample P (expMeasure a))
    {n : ℕ} (hn : 0 < n) (ω : Ω) {g : ℝ → ℝ} (hg : StrictAnti g)
    (he : ∀ i, s.obs i ω = g (r.obs i ω)) :
    sampleMax s n ω = g (sampleMin r n ω) := by
  have h := mono_sampleMin (reflectedSample s) r hn ω
    (g := fun x ↦ -g x) (fun _ _ h ↦ neg_lt_neg (hg h)) (fun i ↦ congrArg Neg.neg (he i))
  exact neg_eq_iff_eq_neg.mpr h


omit [IsProbabilityMeasure P] in
private theorem pareto_endpoint_log {a b : ℝ} (hb : 0 < b) (s : IIDSample P (paretoLaw a b))
    {n : ℕ} (hn : 0 < n) (ω : Ω) (hpos : ∀ i, 0 < s.obs i ω) :
    sampleMin s n ω = b * Real.exp (sampleMin (paretoLogs hb s) n ω) := by
  apply mono_sampleMin s (paretoLogs hb s) hn ω
    (hg := fun _ _ h ↦ mul_lt_mul_of_pos_left (Real.exp_lt_exp.mpr h) hb)
  intro i
  change s.obs i ω = b * Real.exp (Real.log (s.obs i ω / b))
  rw [Real.exp_log (div_pos (hpos i) hb)]
  field_simp

omit [IsProbabilityMeasure P] in
private theorem power_endpoint_log {alpha beta : ℝ} (ha : 0 < alpha)
    (s : IIDSample P (powerLaw alpha beta)) {n : ℕ} (hn : 0 < n) (ω : Ω)
    (hpos : ∀ i, 0 < s.obs i ω) :
    sampleMax s n ω = alpha * Real.exp (-sampleMin (powerLogs ha s) n ω) := by
  apply antitone_sampleMax s (powerLogs ha s) hn ω
    (hg := fun _ _ h ↦ mul_lt_mul_of_pos_left (Real.exp_lt_exp.mpr (neg_lt_neg h)) ha)
  intro i
  change s.obs i ω = alpha * Real.exp (-(-Real.log (s.obs i ω / alpha)))
  rw [neg_neg, Real.exp_log (div_pos (hpos i) ha)]
  field_simp

open UnivariateML.Endpoint

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
private theorem shape_eq_fit {rate : ℝ} (family : ParetoPower.Family) (s : IIDSample P ν)
    (r : IIDSample P (expMeasure rate)) {n : ℕ} (hn : 0 < n) (ω : Ω) (c : ℝ)
    (hobs : ∀ i, family.orient (Real.log (s.obs i ω)) = c + r.obs i ω)
    (he : family.orient (Real.log (family.extreme hn (fun i ↦ s.obs i ω))) =
      c + sampleMin r n ω) :
    exponentialShape r n ω =
      (ParetoPower.fit family hn (fun i ↦ s.obs i ω) none none).2 := by
  have hgap : ParetoPower.gap family (fun i : Fin n ↦ s.obs i ω)
      (family.extreme hn (fun i ↦ s.obs i ω)) =
      ∑ i : Fin n, (r.obs i ω - sampleMin r n ω) := by
    unfold ParetoPower.gap
    apply Finset.sum_congr rfl
    intro i _
    rw [hobs, he]
    ring
  change (exponentialGapMean r n ω)⁻¹ = (n : ℝ) /
    ParetoPower.gap family (fun i ↦ s.obs i ω) (family.extreme hn (fun i ↦ s.obs i ω))
  rw [hgap, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, Fin.sum_univ_eq_sum_range (fun i ↦ r.obs i ω)]
  simp only [exponentialGapMean, empiricalMean, id_eq, smul_eq_mul, div_eq_mul_inv]
  have hn' : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr hn.ne'
  have hh : (n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, r.obs i ω - (n : ℝ) * sampleMin r n ω) =
      (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, r.obs i ω - sampleMin r n ω := by
    rw [mul_sub, ← mul_assoc, inv_mul_cancel₀ hn', one_mul]
  rw [← hh, mul_inv_rev, inv_inv, mul_comm]

/-- Pareto closed-form fit in dossier order `(a, b)`. At sample size zero, both values are zero. -/
@[expose] noncomputable def paretoFit {a b : ℝ} (s : IIDSample P (paretoLaw a b))
    (n : ℕ) (ω : Ω) : ℝ × ℝ :=
  if h : 0 < n then
    (ParetoPower.fit .pareto h (fun i ↦ s.obs i ω) none none).swap
  else (0, 0)

/-- Power closed-form fit in dossier order `(alpha, beta)`.
At sample size zero, both values are zero. -/
@[expose] noncomputable def powerFit {alpha beta : ℝ} (s : IIDSample P (powerLaw alpha beta))
    (n : ℕ) (ω : Ω) : ℝ × ℝ :=
  if h : 0 < n then ParetoPower.fit .power h (fun i ↦ s.obs i ω) none none else (0, 0)

omit [IsProbabilityMeasure P] in
private theorem pareto_fit_shape {a b : ℝ} (hb : 0 < b) (s : IIDSample P (paretoLaw a b))
    {n : ℕ} (hn : 0 < n) (ω : Ω) (hpos : ∀ i, 0 < s.obs i ω) :
    exponentialShape (paretoLogs hb s) n ω = (paretoFit s n ω).1 := by
  rw [paretoFit, dite_eq_left hn]
  apply shape_eq_fit .pareto s (paretoLogs hb s) hn ω (Real.log b)
  · intro i
    change Real.log (s.obs i ω) = Real.log b + Real.log (s.obs i ω / b)
    rw [Real.log_div (hpos i).ne' hb.ne']
    ring
  · change Real.log (UnivariateML.Endpoint.sampleMin hn _) = _
    rw [← sampleMin_eq_fin s hn, pareto_endpoint_log hb s hn ω hpos,
      Real.log_mul hb.ne' (Real.exp_pos _).ne', Real.log_exp]

omit [IsProbabilityMeasure P] in
private theorem power_fit_shape {alpha beta : ℝ} (ha : 0 < alpha)
    (s : IIDSample P (powerLaw alpha beta)) {n : ℕ} (hn : 0 < n) (ω : Ω)
    (hpos : ∀ i, 0 < s.obs i ω) :
    exponentialShape (powerLogs ha s) n ω = (powerFit s n ω).2 := by
  rw [powerFit, dite_eq_left hn]
  apply shape_eq_fit .power s (powerLogs ha s) hn ω (-Real.log alpha)
  · intro i
    change -Real.log (s.obs i ω) = -Real.log alpha + -Real.log (s.obs i ω / alpha)
    rw [Real.log_div (hpos i).ne' ha.ne']
    ring
  · change -Real.log (UnivariateML.Endpoint.sampleMax hn _) = _
    rw [← sampleMax_eq_fin s hn, power_endpoint_log ha s hn ω hpos,
      Real.log_mul ha.ne' (Real.exp_pos _).ne', Real.log_exp]
    ring

/-- Joint Pareto limit in endpoint-then-shape error order, with independent limit coordinates. -/
theorem pareto_joint_limit {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (s : IIDSample P (paretoLaw a b)) :
    let := isProbabilityMeasure_expMeasure (div_pos ha hb)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * ((paretoFit s n ω).2 - b),
      Real.sqrt n * ((paretoFit s n ω).1 - a))) atTop id (fun _ ↦ P)
      ((expMeasure (a / b)).prod (gaussianReal 0 (a ^ 2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (div_pos ha hb)
  let : NullSingletonClass (expMeasure (a / b)) := exp_nullSingleton
  let : NullSingletonClass (gaussianReal 0 (a ^ 2).toNNReal) :=
    nullSingletonClass_gaussianReal (by exact ne_of_gt (Real.toNNReal_pos.mpr (sq_pos_of_pos ha)))
  let r := paretoLogs hb s
  have hpos := sample_positive (g := fun y ↦ b * Real.exp y) (by fun_prop)
    (fun _ ↦ mul_pos hb (Real.exp_pos _)) s
  have h := joint_of_independent (pareto_endpoint_limit ha hb s) (exponential_shape_limit ha r) (by
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hi := (exponential_indep_min_shape ha r hn).comp
      (φ := fun x ↦ (n : ℝ) * (b * Real.exp x - b)) (ψ := id) (by fun_prop) measurable_id
    apply hi.congr ?_ (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [hpos] with ω hw
    change (n : ℝ) * (b * Real.exp (sampleMin r n ω) - b) = _
    rw [pareto_endpoint_log hb s hn ω hw])
  refine h.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  by_cases hn : 0 < n
  · filter_upwards [hpos] with ω hw
    apply Prod.ext
    · simp [paretoFit, hn, ParetoPower.fit, ParetoPower.Family.extreme, sampleMin_eq_fin s hn]
    · simp only [rootNError, smul_eq_mul, r, pareto_fit_shape hb s hn ω hw]
  · have hz : n = 0 := Nat.eq_zero_of_not_pos hn
    exact ae_of_all _ fun ω ↦ by simp [hz, rootNError]

/-- Joint power limit in endpoint-then-shape error order, with independent limit coordinates. -/
theorem power_joint_limit {alpha beta : ℝ} (ha : 0 < alpha) (hb : 0 < beta)
    (s : IIDSample P (powerLaw alpha beta)) :
    let := isProbabilityMeasure_expMeasure (div_pos hb ha)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * (alpha - (powerFit s n ω).1),
      Real.sqrt n * ((powerFit s n ω).2 - beta))) atTop id (fun _ ↦ P)
      ((expMeasure (beta / alpha)).prod (gaussianReal 0 (beta ^ 2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (div_pos hb ha)
  let : NullSingletonClass (expMeasure (beta / alpha)) := exp_nullSingleton
  let : NullSingletonClass (gaussianReal 0 (beta ^ 2).toNNReal) :=
    nullSingletonClass_gaussianReal (by exact ne_of_gt (Real.toNNReal_pos.mpr (sq_pos_of_pos hb)))
  let r := powerLogs ha s
  have hpos := sample_positive (g := fun y ↦ alpha * Real.exp (-y)) (by fun_prop)
    (fun _ ↦ mul_pos ha (Real.exp_pos _)) s
  have h := joint_of_independent (power_endpoint_limit ha hb s) (exponential_shape_limit hb r) (by
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hi := (exponential_indep_min_shape hb r hn).comp
      (φ := fun x ↦ (n : ℝ) * (alpha - alpha * Real.exp (-x))) (ψ := id) (by fun_prop) measurable_id
    apply hi.congr ?_ (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [hpos] with ω hw
    change (n : ℝ) * (alpha - alpha * Real.exp (-sampleMin r n ω)) = _
    rw [power_endpoint_log ha s hn ω hw])
  refine h.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  by_cases hn : 0 < n
  · filter_upwards [hpos] with ω hw
    apply Prod.ext
    · simp [powerFit, hn, ParetoPower.fit, ParetoPower.Family.extreme, sampleMax_eq_fin s hn]
    · simp only [rootNError, smul_eq_mul, r, power_fit_shape ha s hn ω hw]
  · have hz : n = 0 := Nat.eq_zero_of_not_pos hn
    exact ae_of_all _ fun ω ↦ by simp [hz, rootNError]

omit [IsProbabilityMeasure ν] in
private theorem ae_nonconstant_of_logs {a : ℝ} (s : IIDSample P ν) {n : ℕ} (hn : 2 ≤ n)
    (g : ℝ → ℝ) (hg : Measurable g) (hlaw : ν.map g = expMeasure a) :
    ∀ᵐ ω ∂P, ∃ i j : Fin n, s.obs i ω ≠ s.obs j ω := by
  let : NullSingletonClass (expMeasure a) := exp_nullSingleton
  filter_upwards [ae_nonconstant (logSample s g hg hlaw) hn] with ω hω
  obtain ⟨i, j, hij⟩ := hω
  exact ⟨i, j, fun h ↦ hij (congrArg g h)⟩

private theorem paretoPower_max_iff {n : ℕ} (hn : 0 < n)
    (family : ParetoPower.Family) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) (p : ℝ × ℝ) :
    (p ∈ ParetoPower.domain none none ∧
      IsMaxOn (ParetoPower.likelihood family x) (ParetoPower.domain none none) p) ↔
      p = ParetoPower.fit family hn x none none := by
  let q := ParetoPower.fit family hn x none none
  have hs : q ∈ ParetoPower.support family x :=
    fun i ↦ ⟨hx i, (ParetoPower.extreme_spec family hn x).1 i⟩
  obtain ⟨i, hi⟩ := (ParetoPower.extreme_spec family hn x).2
  have he : 0 < q.1 := (hx i).trans_eq hi
  have hgap := (ParetoPower.gap_pos_iff family he hs).mpr (by
    by_contra! h
    obtain ⟨j, k, hjk⟩ := hne
    exact hjk ((h j).trans (h k).symm))
  obtain ⟨hq, ⟨r, hr, hu⟩⟩ := ParetoPower.mle family hn he hs hgap
  exact ⟨fun hp ↦ (hu p hp).trans (hu q hq).symm, fun hp ↦ hp.symm ▸ hq⟩

/-- The Pareto closed form is almost surely the unique maximizer for every fixed `n ≥ 2`.
The finite likelihood takes parameters in endpoint-then-shape order. -/
theorem pareto_fit_unique_ae {a b : ℝ} (hb : 0 < b) (s : IIDSample P (paretoLaw a b))
    {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∀ p : ℝ × ℝ,
      (p.swap ∈ ParetoPower.domain none none ∧ IsMaxOn
        (ParetoPower.likelihood .pareto (fun i : Fin n ↦ s.obs i ω))
        (ParetoPower.domain none none) p.swap) ↔ p = paretoFit s n ω := by
  have hpos := sample_positive (g := fun y ↦ b * Real.exp y) (by fun_prop)
    (fun _ ↦ mul_pos hb (Real.exp_pos _)) s
  have hne := ae_nonconstant_of_logs s hn _ (by fun_prop) (paretoLog_law hb)
  filter_upwards [hpos, hne] with ω hp hne
  intro p
  have hn' : 0 < n := by omega
  rw [paretoPower_max_iff hn' .pareto (fun i ↦ hp i) hne, paretoFit, dite_eq_left hn']
  exact ⟨congrArg Prod.swap, congrArg Prod.swap⟩

/-- The power closed form is almost surely the unique maximizer for every fixed `n ≥ 2`. -/
theorem power_fit_unique_ae {alpha beta : ℝ} (ha : 0 < alpha)
    (s : IIDSample P (powerLaw alpha beta)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∀ p : ℝ × ℝ,
      (p ∈ ParetoPower.domain none none ∧ IsMaxOn
        (ParetoPower.likelihood .power (fun i : Fin n ↦ s.obs i ω))
        (ParetoPower.domain none none) p) ↔ p = powerFit s n ω := by
  have hpos := sample_positive (g := fun y ↦ alpha * Real.exp (-y)) (by fun_prop)
    (fun _ ↦ mul_pos ha (Real.exp_pos _)) s
  filter_upwards [hpos, ae_nonconstant_of_logs s hn _ (by fun_prop) (powerLog_law ha)] with ω hp hne
  intro p
  have hn' : 0 < n := by omega
  rw [powerFit, dite_eq_left hn']
  exact paretoPower_max_iff hn' .power (fun i ↦ hp i) hne p

end Asymptotics.Threshold

end
