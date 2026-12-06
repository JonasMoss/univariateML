module

public import Asymptotics.Face.Comparison
public import Asymptotics.Basic.Model

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # Likelihood increments and limits on a tangent cone -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
variable {Ω Ω' X : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace X]
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  {ν : Measure X}

section Geometry

variable (D : Set E) (p : E)

/-- A positive scale even for the empty sample. -/
@[expose] noncomputable def scale (n : ℕ) : ℝ := Real.sqrt (max (n : ℝ) 1)

theorem scale_pos (n : ℕ) : 0 < scale n :=
  Real.sqrt_pos.mpr (zero_lt_one.trans_le (le_max_right _ _))

theorem scale_eq {n : ℕ} (hn : 0 < n) : scale n = Real.sqrt (n : ℝ) := by
  have h : (1 : ℝ) ≤ n := by exact_mod_cast hn
  simp [scale, max_eq_left h]

@[expose] noncomputable def localMap (p : E) (n : ℕ) : E →ᵃ[ℝ] E where
  toFun h := p + (scale n)⁻¹ • h
  linear := (scale n)⁻¹ • LinearMap.id
  map_vadd' := by intro x y; simp [smul_add, add_left_comm]

@[simp] theorem localMap_apply (p : E) (n : ℕ) (h : E) :
    localMap p n h = p + (scale n)⁻¹ • h := rfl

@[expose] noncomputable def localDomain (n : ℕ) : Set E := localMap p n ⁻¹' D

/-- The closed tangent cone, as the closure of feasible dilations. -/
@[expose] noncomputable def tangent : Set E := closure (⋃ n, localDomain D p n)

theorem localDomain_mono (hd : Convex ℝ D) (hp : p ∈ D) :
    Monotone (localDomain D p) := by
  intro n m hnm h hh
  have hs : scale n ≤ scale m :=
    Real.sqrt_le_sqrt (max_le_max_right 1 (Nat.cast_le.mpr hnm))
  let t := scale n / scale m
  have ht : 0 ≤ t := div_nonneg (scale_pos n).le (scale_pos m).le
  have ht1 : t ≤ 1 := (div_le_one (scale_pos m)).mpr hs
  have he : t * (scale n)⁻¹ = (scale m)⁻¹ := by
    dsimp [t]
    field_simp [(scale_pos n).ne', (scale_pos m).ne']
  have hh' : p + (scale n)⁻¹ • h ∈ D := hh
  have hx := hd hp hh' (sub_nonneg.mpr ht1) ht (sub_add_cancel 1 t)
  change p + (scale m)⁻¹ • h ∈ D
  convert hx using 1
  rw [smul_add, smul_smul, he]
  module

theorem tangent_convex (hd : Convex ℝ D) (hp : p ∈ D) : Convex ℝ (tangent D p) := by
  apply Convex.closure
  intro x hx y hy a b ha hb hab
  obtain ⟨i, hi⟩ := mem_iUnion.mp hx
  obtain ⟨j, hj⟩ := mem_iUnion.mp hy
  let k := max i j
  have hm := localDomain_mono D p hd hp
  exact mem_iUnion.mpr ⟨k, (hd.affine_preimage (localMap p k))
    (hm (le_max_left i j) hi) (hm (le_max_right i j) hj) ha hb hab⟩

theorem zero_mem_local (hp : p ∈ D) (n : ℕ) : 0 ∈ localDomain D p n := by
  simpa [localDomain] using hp

theorem local_subset_tangent (n : ℕ) : localDomain D p n ⊆ tangent D p :=
  (subset_iUnion (localDomain D p) n).trans subset_closure

theorem zero_mem_tangent (hp : p ∈ D) : 0 ∈ tangent D p :=
  local_subset_tangent D p 0 (zero_mem_local D p hp 0)

/-- Nonnegative dilation preserves the tangent cone. -/
theorem smul_mem_tangent (hd : Convex ℝ D) (hp : p ∈ D)
    {c : ℝ} (hc : 0 ≤ c) {x : E} (hx : x ∈ tangent D p) : c • x ∈ tangent D p := by
  have hmap : MapsTo (c • ·) (⋃ n, localDomain D p n) (⋃ n, localDomain D p n) := by
    intro y hy
    obtain ⟨n, hn⟩ := mem_iUnion.mp hy
    have hroot : Tendsto (fun m : ℕ ↦ Real.sqrt (m : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    obtain ⟨m, hm, hlarge⟩ := ((eventually_gt_atTop (0 : ℕ)).and
      (hroot.eventually (eventually_ge_atTop (c * scale n)))).exists
    let t := c * scale n / scale m
    have ht : 0 ≤ t := div_nonneg (mul_nonneg hc (scale_pos n).le) (scale_pos m).le
    have ht1 : t ≤ 1 := (div_le_one (scale_pos m)).mpr (by rwa [scale_eq hm])
    have hscale : t * (scale n)⁻¹ = (scale m)⁻¹ * c := by
      dsimp [t]
      field_simp [(scale_pos m).ne', (scale_pos n).ne']
    have hy' : p + (scale n)⁻¹ • y ∈ D := hn
    apply mem_iUnion.mpr
    refine ⟨m, ?_⟩
    change p + (scale m)⁻¹ • (c • y) ∈ D
    convert hd hp hy' (sub_nonneg.mpr ht1) ht (sub_add_cancel 1 t) using 1
    rw [smul_add, smul_smul, smul_smul, hscale]
    module
  exact hmap.closure (continuous_const.smul continuous_id) hx

end Geometry

/-- The negative log-likelihood increment at the feasible local parameter. -/
@[expose] noncomputable def contrast (sample : IIDSample P ν) (ℓ : X → E → ℝ) (p : E)
    (n : ℕ) (ω : Ω) (h : E) : ℝ :=
  sampleLogLikelihood sample ℓ n ω p - sampleLogLikelihood sample ℓ n ω (localMap p n h)

theorem contrast_convex {sample : IIDSample P ν} {ℓ : X → E → ℝ} {p : E} {D : Set E}
    (hℓ : ∀ x, ConcaveOn ℝ D (ℓ x)) (n : ℕ) (ω : Ω) :
    ConvexOn ℝ (localDomain D p n) (contrast sample ℓ p n ω) := by
  have hconc (s : Finset ℕ) : ConcaveOn ℝ (localDomain D p n)
      (fun h ↦ ∑ i ∈ s, ℓ (sample.obs i ω) (localMap p n h)) := by
    classical
    induction s using Finset.induction_on with
    | empty =>
      have hc := (hℓ (sample.obs 0 ω)).comp_affineMap (localMap p n)
      have hcv : Convex ℝ (localDomain D p n) := hc.1
      simpa only [Finset.sum_empty] using (concaveOn_const (c := (0 : ℝ)) hcv)
    | insert i s hi ih =>
      apply (((hℓ (sample.obs i ω)).comp_affineMap (localMap p n)).add ih).congr
      intro h _
      simp only [Pi.add_apply, Function.comp_apply, Finset.sum_insert hi]
  exact ((hconc (Finset.range n)).neg.add_const (sampleLogLikelihood sample ℓ n ω p)).congr
    (fun h _ ↦ by simp [contrast, sampleLogLikelihood, sub_eq_add_neg, add_comm])

theorem minimizes_local {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} {m : EstimatorSequence Ω E}
    (hmax : MaximizesInProbability sample ℓ D m) :
    Tendsto (fun n ↦ P {ω | ¬ (rootNError m.estimate p n ω ∈ localDomain D p n ∧
      IsMinOn (contrast sample ℓ p n ω) (localDomain D p n) (rootNError m.estimate p n ω))})
      atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono
  intro ω hw hopt
  apply hw
  have he : localMap p n (rootNError m.estimate p n ω) = m.estimate n ω := by
    rw [localMap_apply, rootNError, ← scale_eq hn, smul_smul, inv_mul_cancel₀ (scale_pos n).ne',
      one_smul, add_comm, sub_add_cancel]
  refine ⟨show localMap p n (rootNError m.estimate p n ω) ∈ D by rw [he]; exact hopt.1, ?_⟩
  intro h hh
  exact sub_le_sub_left (by rw [he]; exact hopt.2 hh) _

/-- The maximizer and twice the optimized likelihood increment have the
corresponding laws of the same quadratic experiment. -/
theorem mle_limit {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hd : Convex ℝ D) (hp : p ∈ D)
    {J : E →L[ℝ] E} (H : Information J)
    {U : ℕ → Ω → E} {Z : Ω' → E}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain D p) (contrast sample ℓ p) J U)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hloc : BoundedInProbability P (rootNError m.estimate p))
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p) P) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p))
      atTop (fun ω ↦ -2 * criterion J (Z ω) (b (Z ω))) (fun _ ↦ P) Q := by
  let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
  have hc := tangent_convex D p hd hp
  have hb : Continuous b :=
    (argmax_lipschitz isClosed_closure hc (zero_mem_tangent D p hp) H).continuous
  obtain ⟨herr, hval⟩ := compare isClosed_closure hc (zero_mem_tangent D p hp) H
    (local_subset_tangent D p) (recovers_closure_iUnion (localDomain_mono D p hd hp))
    (boundedInProbability_of_limit hCLT) hexp (minimizes_local hmax) hloc
  have hdist := limit_of_sub_tendstoInMeasure (hCLT.continuous_comp hb)
    (fun n ↦ ((m.measurable_estimate n).sub_const p).aemeasurable.const_smul _) herr
  refine ⟨consistent_of_rootN_limit hdist, hdist, ?_⟩
  have hv : Continuous (fun z ↦ -2 * criterion J z (b z)) :=
    continuous_const.mul ((continuous_criterion J).comp (continuous_id.prodMk hb))
  apply limit_of_sub_tendstoInMeasure (hCLT.continuous_comp hv)
    (fun n ↦ (hℓm n).const_mul _)
  rw [tendstoInMeasure_iff_norm] at hval ⊢
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (hval (ε / 2) (half_pos hε)) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono
  intro ω hw
  have he : localMap p n (rootNError m.estimate p n ω) = m.estimate n ω := by
    rw [localMap_apply, rootNError, ← scale_eq hn, smul_smul, inv_mul_cancel₀ (scale_pos n).ne',
      one_smul, add_comm, sub_add_cancel]
  simp only [sub_zero, Real.norm_eq_abs, Function.comp_apply] at hw ⊢
  change ε ≤ |2 * (_ - _) - -2 * criterion J (U n ω) (b (U n ω))| at hw
  change ε / 2 ≤ |contrast sample ℓ p n ω (rootNError m.estimate p n ω) -
    criterion J (U n ω) (b (U n ω))|
  unfold contrast
  rw [he]
  have heq : 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p) - -2 * criterion J (U n ω) (b (U n ω)) =
      -2 * (sampleLogLikelihood sample ℓ n ω p -
        sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        criterion J (U n ω) (b (U n ω))) := by ring
  rw [heq, abs_mul, show |(-2 : ℝ)| = 2 by norm_num] at hw
  linarith

/-- The concave route supplies localization from one-sided expansion alone. -/
theorem concave_mle_limit {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hd : Convex ℝ D) (hp : p ∈ D)
    {J : E →L[ℝ] E} (H : Information J)
    {U : ℕ → Ω → E} {Z : Ω' → E}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain D p) (contrast sample ℓ p) J U)
    (hconc : ∀ x, ConcaveOn ℝ D (ℓ x))
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p) P) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p))
      atTop (fun ω ↦ -2 * criterion J (Z ω) (b (Z ω))) (fun _ ↦ P) Q :=
  mle_limit hd hp H hCLT hexp m hmax
    (bounded_of_convex H (zero_mem_local D p hp)
      (fun n ω ↦ by simp [contrast]) (contrast_convex hconc)
      (boundedInProbability_of_limit hCLT) hexp (minimizes_local hmax)) hℓm

end Asymptotics.Face

end

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
variable {Ω Ω' X : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace X]
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  {ν : Measure X}

private theorem optimized_contrast_error {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hd : Convex ℝ D) (hp : p ∈ D)
    {J : E →L[ℝ] E} (H : Information J) {U : ℕ → Ω → E}
    (hU : BoundedInProbability P U)
    (hexp : UniformExpansion P (localDomain D p) (contrast sample ℓ p) J U)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hloc : BoundedInProbability P (rootNError m.estimate p)) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    TendstoInMeasure P (fun n ω ↦
      (sampleLogLikelihood sample ℓ n ω p - sampleLogLikelihood sample ℓ n ω (m.estimate n ω)) -
        criterion J (U n ω) (b (U n ω))) atTop (fun _ ↦ 0) := by
  obtain ⟨_, hv⟩ := compare isClosed_closure (tangent_convex D p hd hp)
    (zero_mem_tangent D p hp) H
    (local_subset_tangent D p) (recovers_closure_iUnion (localDomain_mono D p hd hp))
    hU hexp (minimizes_local hmax) hloc
  apply hv.congr' ?_ EventuallyEq.rfl
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  exact ae_of_all P fun ω ↦ by
    have he : localMap p n (rootNError m.estimate p n ω) = m.estimate n ω := by
      rw [localMap_apply, rootNError, ← scale_eq hn, smul_smul, inv_mul_cancel₀ (scale_pos n).ne',
        one_smul, add_comm, sub_add_cancel]
    simp [contrast, he]
    rfl

/-- Two fits to the same data have a likelihood-ratio limit driven by the
same score draw. The null and alternative may have different tangent cones. -/
theorem likelihood_ratio_limit {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D F : Set E} {p : E} (hd : Convex ℝ D) (hf : Convex ℝ F) (hp : p ∈ D) (hpF : p ∈ F)
    {J : E →L[ℝ] E} (H : Information J) {U : ℕ → Ω → E} {Z : Ω' → E}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (heD : UniformExpansion P (localDomain D p) (contrast sample ℓ p) J U)
    (heF : UniformExpansion P (localDomain F p) (contrast sample ℓ p) J U)
    (m f : EstimatorSequence Ω E)
    (hm : MaximizesInProbability sample ℓ D m) (hfm : MaximizesInProbability sample ℓ F f)
    (htD : BoundedInProbability P (rootNError m.estimate p))
    (htF : BoundedInProbability P (rootNError f.estimate p))
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω (f.estimate n ω)) P) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    let c := argmax (C := tangent F p) isClosed_closure (zero_mem_tangent F p hpF) H
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω (f.estimate n ω))) atTop
      (fun ω ↦ 2 * (criterion J (Z ω) (c (Z ω)) - criterion J (Z ω) (b (Z ω))))
      (fun _ ↦ P) Q := by
  let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
  let c := argmax (C := tangent F p) isClosed_closure (zero_mem_tangent F p hpF) H
  have hb : Continuous b :=
    (argmax_lipschitz isClosed_closure (tangent_convex D p hd hp)
      (zero_mem_tangent D p hp) H).continuous
  have hc : Continuous c :=
    (argmax_lipschitz isClosed_closure (tangent_convex F p hf hpF)
      (zero_mem_tangent F p hpF) H).continuous
  have hU := boundedInProbability_of_limit hCLT
  have hmerr := optimized_contrast_error hd hp H hU heD m hm htD
  have hferr := optimized_contrast_error hf hpF H hU heF f hfm htF
  have hcont : Continuous (fun z ↦ 2 * (criterion J z (c z) - criterion J z (b z))) :=
    continuous_const.mul (((continuous_criterion J).comp (continuous_id.prodMk hc)).sub
      ((continuous_criterion J).comp (continuous_id.prodMk hb)))
  apply limit_of_sub_tendstoInMeasure (hCLT.continuous_comp hcont) (fun n ↦ (hmeas n).const_mul _)
  rw [tendstoInMeasure_iff_norm] at hmerr hferr ⊢
  intro δ hδ
  let M (n : ℕ) (ω : Ω) := sampleLogLikelihood sample ℓ n ω (m.estimate n ω)
  let Fv (n : ℕ) (ω : Ω) := sampleLogLikelihood sample ℓ n ω (f.estimate n ω)
  let A (n : ℕ) (ω : Ω) := sampleLogLikelihood sample ℓ n ω p
  let B (n : ℕ) (ω : Ω) := criterion J (U n ω) (b (U n ω))
  let C (n : ℕ) (ω : Ω) := criterion J (U n ω) (c (U n ω))
  let S₁ (n : ℕ) := {ω | δ / 4 ≤ |A n ω - M n ω - B n ω|}
  let S₂ (n : ℕ) := {ω | δ / 4 ≤ |A n ω - Fv n ω - C n ω|}
  have ht₁ : Tendsto (fun n ↦ P (S₁ n)) atTop (𝓝 0) := by
    simpa only [S₁, sub_zero, Real.norm_eq_abs] using hmerr (δ / 4) (by positivity)
  have ht₂ : Tendsto (fun n ↦ P (S₂ n)) atTop (𝓝 0) := by
    simpa only [S₂, sub_zero, Real.norm_eq_abs] using hferr (δ / 4) (by positivity)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using ht₁.add ht₂) (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := S₁ n ∪ S₂ n) ?_).trans (measure_union_le _ _)
  intro ω hω
  by_contra hbad
  simp only [mem_union, not_or] at hbad
  have h₁ := abs_lt.mp (lt_of_not_ge (show ¬ δ / 4 ≤ |A n ω - M n ω - B n ω| from hbad.1))
  have h₂ := abs_lt.mp (lt_of_not_ge (show ¬ δ / 4 ≤ |A n ω - Fv n ω - C n ω| from hbad.2))
  change δ ≤ ‖2 * (M n ω - Fv n ω) - 2 * (C n ω - B n ω) - 0‖ at hω
  rw [sub_zero, Real.norm_eq_abs] at hω
  apply not_le_of_gt _ hω
  exact abs_lt.mpr ⟨by linarith [h₁.2, h₂.1], by linarith [h₁.1, h₂.2]⟩

end Asymptotics.Face

end
