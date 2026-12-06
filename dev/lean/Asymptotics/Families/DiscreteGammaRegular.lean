module

public import Asymptotics.Families.DiscreteGamma
public import Asymptotics.Families.Gamma
import all Asymptotics.Families.DiscreteGamma
import all UnivariateML.Family.Discrete3DGamma
import Mathlib.MeasureTheory.Integral.Bochner.Set
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.MeasureTheory.Function.L2Space
import all Asymptotics.Families.Gamma
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import Mathlib.Analysis.Calculus.DSlope
public import Asymptotics.Reparam.Delta

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.CellPartition

variable {X K : Type*} [MeasurableSpace X] [MeasurableSpace K]
  [Countable K] [MeasurableSingletonClass K] {μ : Measure X} [IsFiniteMeasure μ]
  {ν : Measure K} [IsFiniteMeasure ν]

/-- The latent cells form a measurable partition up to null sets, and the
count law has exactly their masses. -/
structure Partition (μ : Measure X) (ν : Measure K) where
  cell : K → Set X
  measurable_cell : ∀ k, MeasurableSet (cell k)
  disjoint_cell : Pairwise (fun i j ↦ Disjoint (cell i) (cell j))
  cover : μ.restrict (⋃ k, cell k) = μ
  mass : ∀ k, ν {k} = μ (cell k)
  mass_pos : ∀ k, 0 < μ (cell k)

noncomputable def Partition.average (C : Partition μ ν) (f : X → ℝ) (k : K) : ℝ :=
  (∫ x in C.cell k, f x ∂μ) / μ.real (C.cell k)

theorem Partition.mass_real_pos (C : Partition μ ν) (k : K) :
    0 < μ.real (C.cell k) :=
  ENNReal.toReal_pos (C.mass_pos k).ne' (measure_ne_top _ _)

theorem Partition.sum_restrict (C : Partition μ ν) :
    Measure.sum (fun k ↦ μ.restrict (C.cell k)) = μ := by
  calc
    _ = μ.restrict (⋃ k, C.cell k) := by
      apply Measure.ext
      intro s hs
      rw [Measure.sum_apply _ hs, Measure.restrict_iUnion_apply C.disjoint_cell C.measurable_cell hs]
    _ = μ := C.cover

theorem Partition.average_integrable (C : Partition μ ν) {f : X → ℝ}
    (hf : Integrable f μ) : Integrable (C.average f) ν := by
  let g := C.average f
  change Integrable g ν
  suffices h : Integrable g (Measure.sum (fun k ↦ ν {k} • Measure.dirac k)) by
    exact Measure.sum_smul_dirac ν ▸ h
  apply integrable_sum_dirac (fun k ↦ measure_ne_top ν {k})
  have hi : Integrable f (Measure.sum (fun k ↦ μ.restrict (C.cell k))) := C.sum_restrict.symm ▸ hf
  apply Summable.of_nonneg_of_le (fun k ↦ by positivity) _ hi.summable_integral
  intro k
  change (ν {k}).toReal * ‖C.average f k‖ ≤ _
  rw [C.mass k, ← measureReal_def, Partition.average, Real.norm_eq_abs, abs_div,
    abs_of_pos (C.mass_real_pos k), mul_div_cancel₀ _ (C.mass_real_pos k).ne']
  exact norm_integral_le_integral_norm f

theorem Partition.average_integral (C : Partition μ ν) {f : X → ℝ}
    (hf : Integrable f μ) :
    (∫ k, C.average f k ∂ν) = ∫ x, f x ∂μ := by
  rw [integral_countable (C.average_integrable hf)]
  conv_rhs => rw [← C.sum_restrict, integral_sum_measure (C.sum_restrict.symm ▸ hf)]
  congr 1
  funext k
  rw [Partition.average, smul_eq_mul, measureReal_def, C.mass k, ← measureReal_def,
    mul_div_cancel₀ _ (C.mass_real_pos k).ne']

theorem Partition.average_sq_le (C : Partition μ ν) {f : X → ℝ}
    (hf : MemLp f 2 μ) (k : K) :
    (C.average f k)^2 ≤ C.average (fun x ↦ f x ^ 2) k := by
  let m := C.average f k
  let ρ := μ.restrict (C.cell k)
  have hfi : Integrable f ρ := (hf.integrable (by norm_num)).integrableOn
  have hf2 : Integrable (fun x ↦ f x ^ 2) ρ := hf.integrable_sq.integrableOn
  have hm : (∫ x, f x ∂ρ) = m * μ.real (C.cell k) := by
    dsimp [m, Partition.average, ρ]
    exact (div_mul_cancel₀ _ (C.mass_real_pos k).ne').symm
  have hnn : 0 ≤ ∫ x, (f x - m)^2 ∂ρ := integral_nonneg fun _ ↦ sq_nonneg _
  have he : (fun x ↦ (f x-m)^2) = fun x ↦ (f x^2 - (2*m)*f x) + m^2 := by
    funext x
    ring
  rw [he] at hnn
  change 0 ≤ ∫ x, ((fun x ↦ f x^2) - fun x ↦ (2*m)*f x) x + m^2 ∂ρ at hnn
  rw [integral_add (hf2.sub (hfi.const_mul _)) (integrable_const _)] at hnn
  simp only [Pi.sub_apply] at hnn
  rw [integral_sub hf2 (hfi.const_mul _), integral_const_mul, integral_const, smul_eq_mul,
    hm] at hnn
  have hρ : ρ.real univ = μ.real (C.cell k) := by
    simp [ρ, measureReal_def]
  rw [hρ] at hnn
  change m^2 ≤ (∫ x, f x^2 ∂ρ) / μ.real (C.cell k)
  apply (le_div_iff₀ (C.mass_real_pos k)).mpr
  nlinarith

theorem Partition.average_memLp (C : Partition μ ν) {f : X → ℝ}
    (hf : MemLp f 2 μ) : MemLp (C.average f) 2 ν := by
  rw [memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable]
  apply (C.average_integrable hf.integrable_sq).mono'
    Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  rw [Real.norm_eq_abs, abs_of_nonneg (sq_nonneg _)]
  exact C.average_sq_le hf k

end Asymptotics.CellPartition

namespace Asymptotics.ScalarRegular

variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
  [Countable X] [MeasurableSingletonClass X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

noncomputable def summed (sample : IIDSample P ν) (g : X → ℝ → ℝ)
    (n : ℕ) (ω : Ω) (s : ℝ) : ℝ := ∑ i ∈ Finset.range n, g (sample.obs i ω) s

theorem summed_aemeasurable (sample : IIDSample P ν) (g : X → ℝ → ℝ) (n : ℕ) (s : ℝ) :
    AEMeasurable (fun ω ↦ summed sample g n ω s) P :=
  Finset.aemeasurable_fun_sum _ fun i _ ↦
    (Measurable.of_discrete : Measurable (fun x ↦ g x s)).comp_aemeasurable
      (sample.law i).aemeasurable

/-- A bounded derivative on a fixed interval controls the divided differences.
Continuity of the filled-in divided difference at the truth only requires
differentiability there, not continuity of the second derivative. -/
theorem dslope_bound {f : ℝ → ℝ} {t l u B : ℝ} (ht : t ∈ Icc l u)
    (hd : ∀ s ∈ Icc l u, DifferentiableAt ℝ f s)
    (hb : ∀ s ∈ Icc l u, ‖deriv f s‖ ≤ B) (s : ℝ) (hs : s ∈ Icc l u) :
    ‖dslope f t s‖ ≤ B := by
  rcases eq_or_ne s t with rfl | hne
  · rw [dslope_same]
    exact hb s ht
  · have h := Convex.norm_image_sub_le_of_norm_deriv_le hd hb (convex_Icc l u) ht hs
    have hpos : 0 < ‖s-t‖ := norm_pos_iff.mpr (sub_ne_zero.mpr hne)
    rw [dslope_of_ne _ hne, slope_def_field, norm_div]
    exact (div_le_iff₀ hpos).mpr h

theorem local_shift {g : X → ℝ → ℝ} {t l u κ : ℝ} (hlt : l < t) (htu : t < u)
    (sample : IIDSample P ν)
    (hd : ∀ x s, s ∈ Icc l u → DifferentiableAt ℝ (g x) s)
    (hmean : (∫ x, deriv (g x) t ∂ν) = -κ)
    {B : X → ℝ} (hB : Integrable B ν)
    (hb : ∀ x s, s ∈ Icc l u → ‖deriv (g x) s‖ ≤ B x) (v : ℝ) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n:ℝ))⁻¹ * summed sample g n ω (t+v/Real.sqrt n) -
      (Real.sqrt (n:ℝ))⁻¹ * summed sample g n ω t + κ*v) atTop (fun _ ↦ 0) := by
  let K := Icc l u
  let : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
  have ht : t ∈ K := ⟨hlt.le, htu.le⟩
  let t' : K := ⟨t, ht⟩
  let f (x : X) : C(K, ℝ) :=
    ⟨fun s ↦ dslope (g x) t s, ((continuousOn_dslope (Icc_mem_nhds hlt htu)).mpr
      ⟨fun s hs ↦ (hd x s hs).continuousAt.continuousWithinAt, hd x t ht⟩).domRestrict⟩
  have hf : Measurable f := Measurable.of_discrete
  have hfi : Integrable f ν := hB.mono' hf.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (ContinuousMap.norm_le (f x)
      ((norm_nonneg _).trans (hb x t ht))).mpr
      fun s ↦ dslope_bound ht (hd x) (hb x) s s.prop)
  let W : C(K, ℝ) := ∫ x, f x ∂ν
  have hWt : W t' = -κ := by
    have h := (ContinuousMap.evalCLM ℝ t' (M := ℝ)).integral_comp_comm hfi
    change (∫ x, f x t' ∂ν) = W t' at h
    rw [← h]
    change (∫ x, dslope (g x) t t ∂ν) = _
    simp_rw [dslope_same, hmean]
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  let s (n : ℕ) := t+v/Real.sqrt (n:ℝ)
  have hs : Tendsto s atTop (𝓝 t) := by
    simpa [s] using tendsto_const_nhds.add (tendsto_const_nhds.div_atTop hroot :
      Tendsto (fun n : ℕ ↦ v/Real.sqrt (n:ℝ)) atTop (𝓝 0))
  have hsK : ∀ᶠ n in atTop, s n ∈ K := hs.eventually (Icc_mem_nhds hlt htu)
  let s' (n : ℕ) : K := if h : s n ∈ K then ⟨s n, h⟩ else t'
  have hs' : Tendsto s' atTop (𝓝 t') := by
    apply tendsto_subtype_rng.mpr
    apply hs.congr'
    filter_upwards [hsK] with n hn
    simp [s', hn]
  have hW := W.continuous.continuousAt.tendsto.comp hs'
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((((summed_aemeasurable sample g n _).const_mul _).sub
      ((summed_aemeasurable sample g n t).const_mul _)).add_const _).aestronglyMeasurable
  filter_upwards [sample.empiricalMean_tendsto_ae hf hfi] with ω hω
  let M (n : ℕ) := empiricalMean sample f n ω
  have hE : Tendsto (fun n ↦ (M n) (s' n) - W (s' n)) atTop (𝓝 0) := by
    apply squeeze_zero_norm' (Eventually.of_forall fun n ↦ ?_)
      (tendsto_zero_iff_norm_tendsto_zero.mp (tendsto_sub_nhds_zero_iff.mpr hω))
    exact ContinuousMap.norm_coe_le_norm (M n - W) (s' n)
  have hL : Tendsto (fun n ↦ M n (s' n)) atTop (𝓝 (-κ)) := by
    rw [hWt] at hW
    have h := hE.add hW
    simpa using h
  have hlim : Tendsto (fun n ↦ v * M n (s' n) + κ*v) atTop (𝓝 0) := by
    have h := (hL.const_mul v).add_const (κ*v)
    simpa [mul_comm] using h
  apply hlim.congr'
  filter_upwards [hsK, eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hsq : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
  have hsq2 := Real.sq_sqrt (Nat.cast_nonneg n : (0:ℝ) ≤ n)
  have he : M n (s' n) = (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, dslope (g (sample.obs i ω)) t (s n) := by
    change (ContinuousMap.evalCLM ℝ (s' n) (M := ℝ)) (empiricalMean sample f n ω) = _
    rw [empiricalMean, map_smul, map_sum]
    simp [f, s', hn, smul_eq_mul]
    exact Or.inl (Finset.sum_congr rfl fun _ _ ↦ rfl)
  have hh : summed sample g n ω (s n) - summed sample g n ω t =
      (s n-t) * ∑ i ∈ Finset.range n, dslope (g (sample.obs i ω)) t (s n) := by
    unfold summed
    rw [Finset.mul_sum, ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    exact (sub_smul_dslope (g (sample.obs i ω)) t (s n)).symm
  rw [he]
  change _ = (Real.sqrt (n:ℝ))⁻¹ * summed sample g n ω (s n) -
    (Real.sqrt (n:ℝ))⁻¹ * summed sample g n ω t + κ*v
  rw [← mul_sub, hh]
  dsimp [s]
  rw [add_sub_cancel_left, ← hsq2]
  simp only [Real.sqrt_sq hsq.le]
  field_simp

/-- Scalar monotone route with a local derivative envelope. The score at
the truth is centered with variance equal to the negative mean derivative. -/
theorem mle_limit {D : Set ℝ} {t l u κ : ℝ} (hD : IsOpen D)
    (hlt : l < t) (htu : t < u) (hK : Icc l u ⊆ D) (hκ : 0 < κ)
    (sample : IIDSample P ν) (ℓ g : X → ℝ → ℝ)
    (hℓ : ∀ x s, s ∈ D → HasDerivAt (ℓ x) (g x s) s)
    (hanti : ∀ x, StrictAntiOn (g x) D)
    (hd : ∀ x s, s ∈ Icc l u → DifferentiableAt ℝ (g x) s)
    (h2 : MemLp (fun x ↦ g x t) 2 ν) (hm : (∫ x, g x t ∂ν) = 0)
    (hv : Var[fun x ↦ g x t; ν] = κ)
    (hmean : (∫ x, deriv (g x) t ∂ν) = -κ)
    {B : X → ℝ} (hB : Integrable B ν)
    (hb : ∀ x s, s ∈ Icc l u → ‖deriv (g x) s‖ ≤ B x)
    (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample ℓ D m) :
    Consistent P m.estimate t ∧
      TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
        (gaussianReal 0 (κ.toNNReal / ⟨κ^2, sq_nonneg _⟩)) := by
  let Z := fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ * summed sample g n ω t
  let S := fun (v : ℝ) (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ *
    summed sample g n ω (t+v/Real.sqrt n)
  let R := fun v n ω ↦ S v n ω - Z n ω + κ*v
  let bad := fun n ↦ {ω | ¬ (m.estimate n ω ∈ D ∧
    IsMaxOn (sampleLogLikelihood sample ℓ n ω) D (m.estimate n ω))}
  have hbad : Tendsto (fun n ↦ P.real (bad n)) atTop (𝓝 0) := by
    have hh := (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp hmax
    simpa [bad, measureReal_def, Function.comp_def] using hh
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have htD : D ∈ 𝓝 t := mem_of_superset (Icc_mem_nhds hlt htu) hK
  let f := fun x ↦ g x t
  have hf : Measurable f := Measurable.of_discrete
  let Y : ℕ → Ω → ℝ := fun i ω ↦ f (sample.obs i ω)
  have hmy : (∫ ω, Y 0 ω ∂P) = 0 :=
    ((sample.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hvy : Var[Y 0; P] = κ := by
    change Var[f ∘ sample.obs 0; P] = _
    rw [← variance_map hf.aemeasurable (sample.law 0).aemeasurable, (sample.law 0).map_eq]
    exact hv
  have hG : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[Y 0; P].toNNReal)
      (gaussianReal 0 κ.toNNReal) := ⟨measurable_id.aemeasurable, by simp [hvy]⟩
  have hclt := tendstoInDistribution_inv_sqrt_mul_sum_sub hG
    ((sample.law 0).memLp_comp h2)
    (sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf))
    (fun i ↦ (sample.identDistrib i 0).comp hf)
  change TendstoInDistribution
    (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ * (∑ k ∈ Finset.range n, Y k ω -
      (n : ℝ) * (∫ ω, Y 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hclt
  rw [hmy] at hclt
  have hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) (gaussianReal 0 κ.toNNReal) := by
    simpa [Z, summed, Y, f] using hclt
  have hdist : TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt n * (m.estimate n ω-t))
      atTop id (fun _ ↦ P) (gaussianReal 0 (κ.toNNReal / ⟨κ^2,sq_nonneg _⟩)) := by
    refine Monotone.limit_of_roots m.estimate t D htD _ hroot
      (fun n ↦ (m.measurable_estimate n).aemeasurable) (summed sample g)
      (fun _ _ ↦ D) bad hbad ?_ (({0} : Set ℝ)ᶜ) (dense_compl_singleton 0) ?_
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      intro ω hω
      have hg : m.estimate n ω ∈ D ∧
          IsMaxOn (sampleLogLikelihood sample ℓ n ω) D (m.estimate n ω) := not_not.mp hω
      have hd' : HasDerivAt (sampleLogLikelihood sample ℓ n ω)
          (summed sample g n ω (m.estimate n ω)) (m.estimate n ω) :=
        HasDerivAt.fun_sum (u := Finset.range n) fun i _ ↦ hℓ _ _ hg.1
      have hz := (hg.2.isLocalMax (hD.mem_nhds hg.1)).hasDerivAt_eq_zero hd'
      refine ⟨hg.1, hz, ?_, fun _ _ _ hy _ ↦ hy⟩
      intro a ha b hb hab
      exact Finset.sum_lt_sum (fun j _ ↦ (hanti (sample.obs j ω)).antitoneOn ha hb hab.le)
        ⟨0, Finset.mem_range.mpr hn, hanti (sample.obs 0 ω) ha hb hab⟩
    · intro v hv
      have hnull : (gaussianReal 0 κ.toNNReal) {κ*v} = 0 := by
        let := nullSingletonClass_gaussianReal (μ := 0) (v := κ.toNNReal)
          (Real.toNNReal_pos.mpr hκ).ne'
        exact measure_singleton _
      have hc := Monotone.gaussian_crossing (S v) Z (R v) v κ hκ κ.toNNReal hnull
        (fun _ ↦ ∅) hZ (local_shift hlt htu sample hd hmean hB hb v)
        (fun n ↦ (((summed_aemeasurable sample g n (t+v/Real.sqrt n)).const_mul _).sub
          ((summed_aemeasurable sample g n t).const_mul _)).add_const _)
        (fun n ω ↦ by dsimp [R]; ring) (by simp)
      have heq : (gaussianReal 0 (κ.toNNReal / ⟨κ^2,sq_nonneg _⟩)).real (Ioi v) =
          (gaussianReal 0 κ.toNNReal).real (Ioi (κ*v)) := by
        rw [← show (gaussianReal 0 κ.toNNReal).map (fun x ↦ x/κ) =
          gaussianReal 0 (κ.toNNReal / ⟨κ^2,sq_nonneg _⟩) from by
            rw [gaussianReal_map_div_const, zero_div]; congr 2,
          measureReal_def, Measure.map_apply (by fun_prop) measurableSet_Ioi, measureReal_def]
        congr 2
        ext x
        change v < x/κ ↔ κ*v < x
        rw [lt_div_iff₀ hκ, mul_comm]
      rw [heq]
      apply hc.congr'
      have hs : Tendsto (fun n : ℕ ↦ t+v/Real.sqrt (n:ℝ)) atTop (𝓝 t) := by
        simpa using tendsto_const_nhds.add (tendsto_const_nhds.div_atTop hroot :
          Tendsto (fun n : ℕ ↦ v/Real.sqrt (n:ℝ)) atTop (𝓝 0))
      filter_upwards [hs.eventually htD, eventually_gt_atTop (0:ℕ)] with n hs hn
      congr 2
      ext ω
      have hs' : t+v/Real.sqrt (n:ℝ) ∈ D := hs
      simp only [empty_union, mem_ofPred_eq, hs', not_true_eq_false, false_or, S]
      exact mul_pos_iff_of_pos_left (inv_pos.mpr (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)))
  have hd' : TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
      (gaussianReal 0 (κ.toNNReal / ⟨κ^2,sq_nonneg _⟩)) := hdist
  exact ⟨consistent_of_rootN_limit hd', hd'⟩

theorem delta_scalar {m : EstimatorSequence Ω ℝ} {t d : ℝ} {φ : ℝ → ℝ}
    {τ : NNReal} (hφ : HasDerivAt φ d t) (hmeas : Measurable φ)
    (h : TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
      (gaussianReal 0 τ)) :
    Consistent P (fun n ↦ φ ∘ m.estimate n) (φ t) ∧
      TendstoInDistribution (rootNError (fun n ↦ φ ∘ m.estimate n) (φ t))
        atTop id (fun _ ↦ P) (gaussianReal 0 (⟨d^2,sq_nonneg _⟩ * τ)) := by
  let Q := gaussianReal 0 τ
  let Q' := gaussianReal 0 (⟨d^2,sq_nonneg _⟩ * τ)
  have hd := Reparam.delta_method hφ.hasFDerivAt hmeas h
  have hmap : Q.map ((ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) d) ∘ id) = Q' := by
    have he : ((ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) d) ∘ id) =
        fun x : ℝ ↦ d*x := by ext x; simp [ContinuousLinearMap.smulRight_apply, mul_comm]
    rw [he]
    dsimp [Q,Q']
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
  have htarget : (⟨Q.map ((ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) d) ∘ id),
        inferInstance⟩ : ProbabilityMeasure ℝ) = ⟨Q'.map id, inferInstance⟩ :=
    Subtype.ext (hmap.trans Measure.map_id.symm)
  have hd' := hd.tendsto
  change Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ φ ∘ m.estimate n) (φ t) n),
    inferInstance⟩ : ProbabilityMeasure ℝ)) atTop
    (@nhds (ProbabilityMeasure ℝ) _ (⟨Q.map ((ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) d) ∘ id),
    inferInstance⟩ : ProbabilityMeasure ℝ)) at hd' 
  rw [htarget] at hd'
  have hh : TendstoInDistribution (rootNError (fun n ↦ φ ∘ m.estimate n) (φ t))
      atTop id (fun _ ↦ P) Q' := ⟨hd.forall_aemeasurable, measurable_id.aemeasurable, hd'⟩
  let m' : EstimatorSequence Ω ℝ := ⟨fun n ↦ φ ∘ m.estimate n, fun n ↦ hmeas.comp (m.measurable_estimate n)⟩
  exact ⟨consistent_of_rootN_limit (m := m') hh, hh⟩

end Asymptotics.ScalarRegular

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma

theorem law_probability {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    IsProbabilityMeasure (law a r) := by
  let S (k : ℕ) := Ioc ((k : ℝ)*r) (((k : ℝ)+1)*r)
  have hd : Pairwise (fun i j ↦ Disjoint (S i) (S j)) := by
    intro i j hij
    rw [Set.disjoint_left]
    intro z hi hj
    change _ < z ∧ z ≤ _ at hi hj
    rcases lt_or_gt_of_ne hij with h | h
    · have hh : (i : ℝ)+1 ≤ j := by exact_mod_cast h
      nlinarith [mul_le_mul_of_nonneg_right hh hr.le]
    · have hh : (j : ℝ)+1 ≤ i := by exact_mod_cast h
      nlinarith [mul_le_mul_of_nonneg_right hh hr.le]
  have hu : ⋃ k, S k = Ioi 0 := by
    ext z
    simp only [mem_iUnion, mem_Ioi]
    constructor
    · rintro ⟨k, hk⟩
      exact (mul_nonneg (Nat.cast_nonneg k) hr.le).trans_lt hk.1
    · intro hz
      let x := z/r
      have hx : 0 < x := div_pos hz hr
      have hc : 0 < ⌈x⌉₊ := Nat.ceil_pos.mpr hx
      refine ⟨⌈x⌉₊-1, ?_⟩
      have hh : ((⌈x⌉₊-1 : ℕ) : ℝ) = (⌈x⌉₊ : ℝ)-1 := by
        rw [Nat.cast_sub (by omega)]; norm_num
      have h1 := Nat.ceil_lt_add_one hx.le
      have h2 := Nat.le_ceil x
      have hxr : x*r = z := div_mul_cancel₀ _ hr.ne'
      change ((⌈x⌉₊-1 : ℕ) : ℝ)*r < z ∧ z ≤ (((⌈x⌉₊-1 : ℕ) : ℝ)+1)*r
      rw [hh]
      constructor <;> nlinarith [mul_lt_mul_of_pos_right h1 hr, mul_le_mul_of_nonneg_right h2 hr.le]
  have hs := hasSum_integral_iUnion (f := density a) (fun k : ℕ ↦
    measurableSet_Ioc (a := (k:ℝ)*r) (b := ((k:ℝ)+1)*r)) hd (density_integrable ha).integrableOn
  rw [hu] at hs
  have hz : (∫ y in Iic (0:ℝ), density a y) = 0 := by
    rw [integral_Iic_eq_integral_Iio]
    apply setIntegral_eq_zero_of_forall_eq_zero
    intro y hy
    simp [density, gammaPDFReal, not_le.mpr (mem_Iio.mp hy)]
  have hall := integral_add_compl (f := density a) (measurableSet_Iic (a := (0 : ℝ))) (density_integrable ha)
  rw [compl_Iic, hz, zero_add, integral_density_all ha] at hall
  rw [hall] at hs
  have hsum : HasSum (cellProb a r) 1 := by
    convert hs using 1
    ext k
    exact cell_integral ha hr k
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ, lintegral_count,
    ← ENNReal.ofReal_tsum_of_nonneg (fun k ↦ (cell_pos ha hr k).le) hsum.summable,
    hsum.tsum_eq, ENNReal.ofReal_one]

theorem cell_mass_eq {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    gammaMeasure a 1 (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) = ENNReal.ofReal (cellProb a r k) := by
  rw [cell_integral ha hr, gammaMeasure, withDensity_apply _ measurableSet_Ioc]
  exact (ofReal_integral_eq_lintegral_ofReal (density_integrable ha).integrableOn
    (ae_of_all _ fun y ↦ gammaPDFReal_nonneg ha one_pos y)).symm

noncomputable def gammaPartition {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    CellPartition.Partition (gammaMeasure a 1) (law a r) := by
  let S (k : ℕ) := Ioc ((k : ℝ)*r) (((k : ℝ)+1)*r)
  have hd : Pairwise (fun i j ↦ Disjoint (S i) (S j)) := by
    intro i j hij
    rw [Set.disjoint_left]
    intro z hi hj
    change _ < z ∧ z ≤ _ at hi hj
    rcases lt_or_gt_of_ne hij with h | h
    · have hh : (i : ℝ)+1 ≤ j := by exact_mod_cast h
      nlinarith [mul_le_mul_of_nonneg_right hh hr.le]
    · have hh : (j : ℝ)+1 ≤ i := by exact_mod_cast h
      nlinarith [mul_le_mul_of_nonneg_right hh hr.le]
  have hu : ⋃ k, S k = Ioi 0 := by
    ext z
    simp only [mem_iUnion, mem_Ioi]
    constructor
    · rintro ⟨k, hk⟩
      exact (mul_nonneg (Nat.cast_nonneg k) hr.le).trans_lt hk.1
    · intro hz
      let x := z/r
      have hx : 0 < x := div_pos hz hr
      have hc : 0 < ⌈x⌉₊ := Nat.ceil_pos.mpr hx
      refine ⟨⌈x⌉₊-1, ?_⟩
      have hh : ((⌈x⌉₊-1 : ℕ) : ℝ) = (⌈x⌉₊ : ℝ)-1 := by
        rw [Nat.cast_sub (by omega)]; norm_num
      have h1 := Nat.ceil_lt_add_one hx.le
      have h2 := Nat.le_ceil x
      have hxr : x*r = z := div_mul_cancel₀ _ hr.ne'
      change ((⌈x⌉₊-1 : ℕ) : ℝ)*r < z ∧ z ≤ (((⌈x⌉₊-1 : ℕ) : ℝ)+1)*r
      rw [hh]
      constructor <;> nlinarith [mul_lt_mul_of_pos_right h1 hr, mul_le_mul_of_nonneg_right h2 hr.le]
  refine { cell := S
           measurable_cell := fun _ ↦ measurableSet_Ioc
           disjoint_cell := hd
           cover := ?_
           mass := ?_
           mass_pos := ?_ }
  · rw [hu]
    exact Measure.restrict_eq_self_of_ae_mem (Asymptotics.Gamma.gamma_ae_pos a 1)
  · intro k
    rw [law, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton,
      Measure.count_singleton, mul_one]
    exact (cell_mass_eq ha hr k).symm
  · intro k
    rw [cell_mass_eq ha hr k]
    exact ENNReal.ofReal_pos.mpr (cell_pos ha hr k)

theorem gammaPartition_mass_real {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    (gammaMeasure a 1).real ((gammaPartition ha hr).cell k) = cellProb a r k := by
  change (gammaMeasure a 1 (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r))).toReal = _
  rw [cell_mass_eq ha hr, ENNReal.toReal_ofReal (cell_pos ha hr k).le]

theorem gammaPartition_average_eq {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ)
    (f : ℝ → ℝ) :
    (gammaPartition ha hr).average f k =
      (∫ y in Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r), f y * gammaPDFReal a 1 y) / cellProb a r k := by
  rw [CellPartition.Partition.average, gammaPartition_mass_real ha hr k]
  congr 1
  change (∫ y in Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r), f y ∂gammaMeasure a 1) = _
  change (∫ y in Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r), f y ∂(volume.withDensity (fun y ↦ ENNReal.ofReal (gammaPDFReal a 1 y)))) = _
  rw [setIntegral_withDensity_eq_setIntegral_toReal_smul
    ((measurable_gammaPDFReal a 1).ennreal_ofReal) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)
    f measurableSet_Ioc]
  apply setIntegral_congr_fun measurableSet_Ioc
  intro y hy
  change (ENNReal.ofReal (gammaPDFReal a 1 y)).toReal • f y = _
  rw [ENNReal.toReal_ofReal (gammaPDFReal_nonneg ha one_pos y), smul_eq_mul, mul_comm]

noncomputable def rateScore (a u : ℝ) (k : ℕ) : EuclideanSpace ℝ (Fin 1) :=
  WithLp.toLp 2 fun _ ↦ deriv (fun v ↦ Real.log (cellProb a (Real.exp v) k)) u

noncomputable def shapeScore (a r : ℝ) (k : ℕ) : EuclideanSpace ℝ (Fin 1) :=
  WithLp.toLp 2 fun _ ↦ deriv (fun v ↦ Real.log (cellProb v r k)) a

theorem rateScore_measurable (a u : ℝ) : Measurable (rateScore a u) := Measurable.of_discrete

theorem shapeScore_measurable (a r : ℝ) : Measurable (shapeScore a r) := Measurable.of_discrete

/-- The first cell detects a nonzero log-rate direction. -/
theorem rateScore_zero_pos {a : ℝ} (ha : 0 < a) (u : ℝ) :
    0 < rateScore a u 0 0 := by
  change 0 < deriv (logRate a 0) u
  rw [(logRate_derivative ha 0 u).deriv]
  have hflux : 0 < flux a (Real.exp u) := by
    unfold flux
    exact div_pos (mul_pos (Real.rpow_pos_of_pos (Real.exp_pos _) _) (Real.exp_pos _))
      (Real.Gamma_pos_of_pos ha)
  have hzero : flux a 0 = 0 := by simp [flux, Real.zero_rpow ha.ne']
  simp only [edge, Nat.cast_zero, zero_add, one_mul, zero_mul, hzero, sub_zero]
  exact div_pos hflux (cell_pos ha (Real.exp_pos _) 0)

theorem latent_memLp {a : ℝ} (ha : 0 < a) :
    MemLp Real.log 2 (gammaMeasure a 1) ∧ MemLp (fun y : ℝ ↦ y) 2 (gammaMeasure a 1) := by
  have hp : (a,1) ∈ UnivariateML.Gamma.domain := ⟨ha, one_pos⟩
  constructor
  · have h := (Asymptotics.Gamma.directional_partition_moments hp (1,0)).1
    have he : Asymptotics.Gamma.directionStatistic (1,0) = Real.log := by funext x; simp [Asymptotics.Gamma.directionStatistic]
    rwa [he] at h
  · have h := (Asymptotics.Gamma.directional_partition_moments hp (0,-1)).1
    have he : Asymptotics.Gamma.directionStatistic (0,-1) = (fun x : ℝ ↦ x) := by funext x; simp [Asymptotics.Gamma.directionStatistic]
    rwa [he] at h

theorem latent_mean {a : ℝ} (ha : 0 < a) :
    (∫ y, y ∂gammaMeasure a 1) = a := by
  have hp : (a,1) ∈ UnivariateML.Gamma.domain := ⟨ha, one_pos⟩
  have hm := (Asymptotics.Gamma.directional_partition_moments hp (0,-1)).2.1
  have h := Asymptotics.Gamma.hasDerivAt_partition_line (p := (a,1)) (h := (0,-1))
    (t := 0) (by simpa using hp)
  rw [h.deriv] at hm
  simpa [Asymptotics.Gamma.directionStatistic] using hm.symm

theorem latent_variance {a : ℝ} (ha : 0 < a) :
    Var[(fun y : ℝ ↦ y); gammaMeasure a 1] = a := by
  have hp : (a,1) ∈ UnivariateML.Gamma.domain := ⟨ha, one_pos⟩
  have he : Asymptotics.Gamma.directionStatistic (0,-1) = (fun x : ℝ ↦ x) := by funext x; simp [Asymptotics.Gamma.directionStatistic]
  have h := Asymptotics.Gamma.directional_variance_eq hp (0,-1)
  simpa [he] using h

theorem rateScore_average {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    rateScore a u k 0 = (gammaPartition ha (Real.exp_pos u)).average (fun y ↦ a-y) k := by
  change deriv (logRate a k) u = _
  rw [(logRate_derivative ha k u).deriv, gammaPartition_average_eq]
  have h := flux_difference ha (show 0 ≤ (k:ℝ)*Real.exp u by positivity)
    (show (k:ℝ)*Real.exp u ≤ ((k:ℝ)+1)*Real.exp u by nlinarith [Real.exp_pos u])
  change _ = (∫ y in Ioc ((k:ℝ)*Real.exp u) (((k:ℝ)+1)*Real.exp u), (a-y)*density a y) / _
  rw [h]
  rfl

theorem scalarRate_memLp {a : ℝ} (ha : 0 < a) (u : ℝ) :
    MemLp (fun k ↦ rateScore a u k 0) 2 (law a (Real.exp u)) := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha (Real.exp_pos u)
  simp_rw [rateScore_average ha u]
  exact (gammaPartition ha (Real.exp_pos u)).average_memLp
    ((memLp_const a).sub (latent_memLp ha).2)

theorem scalarRate_centered {a : ℝ} (ha : 0 < a) (u : ℝ) :
    (∫ k, rateScore a u k 0 ∂law a (Real.exp u)) = 0 := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha (Real.exp_pos u)
  simp_rw [rateScore_average ha u]
  have hi : Integrable (fun y : ℝ ↦ a-y) (gammaMeasure a 1) :=
    (integrable_const a).sub ((latent_memLp ha).2.integrable (by norm_num))
  rw [CellPartition.Partition.average_integral (gammaPartition ha (Real.exp_pos u)) hi]
  rw [integral_sub (integrable_const _) ((latent_memLp ha).2.integrable (by norm_num)),
    integral_const, probReal_univ, one_smul, latent_mean ha, sub_self]

noncomputable def rateCurvature (a u : ℝ) (k : ℕ) : ℝ :=
  -deriv (fun v ↦ rateScore a v k 0) u

theorem rateCurvature_eq {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    rateCurvature a u k =
      (rateScore a u k 0)^2 -
        (gammaPartition ha (Real.exp_pos u)).average (fun y ↦ (a-y)^2-y) k := by
  let l := (k:ℝ)*Real.exp u
  let h := ((k:ℝ)+1)*Real.exp u
  let p := cellProb a (Real.exp u) k
  let d := flux a h-flux a l
  let b := fun y : ℝ ↦ (a-y)*flux a y
  have hl : 0 ≤ l := by dsimp [l]; positivity
  have hlh : l < h := by dsimp [l,h]; nlinarith [Real.exp_pos u]
  have hp : 0 < p := cell_pos ha (Real.exp_pos u) k
  have hi : IntegrableOn (fun y ↦ ((a-y)^2-y)*density a y) (Ioc l h) := by
    obtain ⟨M,hM⟩ := isCompact_Icc.exists_bound_of_continuousOn
      (show ContinuousOn (fun y : ℝ ↦ (a-y)^2-y) (Icc l h) by fun_prop)
    apply Integrable.bdd_mul (c := M) (density_integrable ha).integrableOn
    · exact (show ContinuousOn (fun y : ℝ ↦ (a-y)^2-y) (Ioc l h) by fun_prop).aestronglyMeasurable measurableSet_Ioc
    · exact (ae_restrict_iff' measurableSet_Ioc).2 (ae_of_all _ fun y hy ↦ hM y (Ioc_subset_Icc_self hy))
  have hbd (y : ℝ) (hy : 0 < y) : HasDerivAt b (((a-y)^2-y)*density a y) y := by
    convert ((hasDerivAt_const y a).sub (hasDerivAt_id y)).mul (flux_derivative (a := a) hy) using 1
    · rfl
    rw [flux_id hy]
    simp
    ring
  have hb : (∫ y in Ioc l h, ((a-y)^2-y)*density a y) = b h-b l := by
    rw [← intervalIntegral.integral_of_le hlh.le]
    exact intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hlh.le
      (((continuous_const.sub continuous_id).continuousOn.mul (flux_continuousOn ha)).mono
        fun _ hy ↦ hl.trans hy.1)
      (fun _ hy ↦ hbd _ (hl.trans_lt hy.1))
      ((intervalIntegrable_iff_integrableOn_Ioc_of_le hlh.le).2 hi)
  have hdd := (flux_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (flux_edge_derivative (m := k) ha (by positivity) u)
  have hdp := (cdf_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (cdf_edge_derivative (m := k) ha (by positivity) u)
  have hder : HasDerivAt (fun v ↦ rateScore a v k 0)
      (((b h-b l)*p-d*d)/p^2) u := by
    apply (hdd.div hdp hp.ne').congr_of_eventuallyEq
    exact Eventually.of_forall fun v ↦ (logRate_derivative ha k v).deriv
  rw [rateCurvature, hder.deriv, gammaPartition_average_eq]
  change -(((b h-b l)*p-d*d)/p^2) =
    (rateScore a u k 0)^2 - (∫ y in Ioc l h, ((a-y)^2-y)*density a y)/p
  rw [hb]
  have he : rateScore a u k 0 = d/p := (logRate_derivative ha k u).deriv
  rw [he]
  field_simp
  ring

theorem rateCurvature_integral {a : ℝ} (ha : 0 < a) (u : ℝ) :
    Integrable (rateCurvature a u) (law a (Real.exp u)) ∧
      (∫ k, rateCurvature a u k ∂law a (Real.exp u)) =
        Var[fun k ↦ rateScore a u k 0; law a (Real.exp u)] := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha (Real.exp_pos u)
  let f := fun y : ℝ ↦ (a-y)^2-y
  have hfi : Integrable f (gammaMeasure a 1) := by
    have hf : MemLp (fun y : ℝ ↦ a-y) 2 (gammaMeasure a 1) :=
      (memLp_const a).sub (latent_memLp ha).2
    exact hf.integrable_sq.sub ((latent_memLp ha).2.integrable (by norm_num))
  have hf0 : (∫ y, f y ∂gammaMeasure a 1) = 0 := by
    have hv := latent_variance ha
    rw [variance_eq_integral (latent_memLp ha).2.aemeasurable, latent_mean ha] at hv
    have he : (fun y : ℝ ↦ (a-y)^2) = (fun y ↦ (y-a)^2) := by funext y; ring
    have hf : MemLp (fun y : ℝ ↦ a-y) 2 (gammaMeasure a 1) :=
      (memLp_const a).sub (latent_memLp ha).2
    unfold f
    rw [integral_sub hf.integrable_sq ((latent_memLp ha).2.integrable (by norm_num)),
      he, hv, latent_mean ha, sub_self]
  have hi := (scalarRate_memLp ha u).integrable_sq
  have hj := (gammaPartition ha (Real.exp_pos u)).average_integrable hfi
  have he : rateCurvature a u = fun k ↦
      (rateScore a u k 0)^2 - (gammaPartition ha (Real.exp_pos u)).average f k :=
    funext (rateCurvature_eq ha u)
  rw [he]
  refine ⟨hi.sub hj, ?_⟩
  rw [integral_sub hi hj, CellPartition.Partition.average_integral _ hfi, hf0, sub_zero,
    variance_eq_integral (scalarRate_memLp ha u).aemeasurable, scalarRate_centered ha u]
  simp

private theorem logMoment_measure_eq {a : ℝ} (ha : 0 < a) {S : Set ℝ}
    (hS : MeasurableSet S) (hs : S ⊆ Ioi 0) (j : ℕ) :
    (∫ y in S, (Real.log y)^j ∂gammaMeasure a 1) = logMoment S j a / Real.Gamma a := by
  change (∫ y in S, (Real.log y)^j ∂(volume.withDensity (fun y ↦ ENNReal.ofReal (gammaPDFReal a 1 y)))) = _
  rw [setIntegral_withDensity_eq_setIntegral_toReal_smul
    ((measurable_gammaPDFReal a 1).ennreal_ofReal) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)
    (fun y ↦ (Real.log y)^j) hS, logMoment, ← integral_div]
  apply setIntegral_congr_fun hS
  intro y hy
  change (ENNReal.ofReal (gammaPDFReal a 1 y)).toReal • (Real.log y)^j = _
  rw [ENNReal.toReal_ofReal (gammaPDFReal_nonneg ha one_pos y), smul_eq_mul]
  change density a y * (Real.log y)^j = _
  rw [density_formula a (hs hy)]
  unfold logMomentIntegrand shapeKernel
  ring

private theorem logMoment_full_measure_eq {a : ℝ} (ha : 0 < a) (j : ℕ) :
    (∫ y, (Real.log y)^j ∂gammaMeasure a 1) = logMoment (Ioi 0) j a / Real.Gamma a := by
  have h := logMoment_measure_eq ha measurableSet_Ioi Subset.rfl j
  rw [Measure.restrict_eq_self_of_ae_mem (Asymptotics.Gamma.gamma_ae_pos a 1)] at h
  exact h

private theorem shapeLog_deriv {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    HasDerivAt (fun b ↦ Real.log (cellProb b r k))
      (logMoment (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) 1 a /
        logMoment (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) 0 a -
        logMoment (Ioi 0) 1 a / logMoment (Ioi 0) 0 a) a := by
  let C := Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)
  have hl : 0 ≤ (k:ℝ)*r := by positivity
  have hlh : (k:ℝ)*r < ((k:ℝ)+1)*r := by nlinarith
  have hc : C ⊆ Ioi 0 := fun _ hy ↦ hl.trans_lt hy.1
  have hC : 0 < logMoment C 0 a := logMoment_cell_zero_pos hl hlh ha
  have hG : 0 < logMoment (Ioi 0) 0 a := by rw [logMoment_full_zero ha]; exact Real.Gamma_pos_of_pos ha
  have hd := (logMoment_log_deriv measurableSet_Ioc hc ha hC).sub
    (logMoment_log_deriv measurableSet_Ioi Subset.rfl ha hG)
  apply hd.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds ha] with t ht
  symm
  change Real.log (logMoment C 0 t) - Real.log (logMoment (Ioi 0) 0 t) =
    Real.log (cellProb t r k)
  rw [logMoment_full_zero ht, ← Real.log_div (logMoment_cell_zero_pos hl hlh ht).ne'
    (Real.Gamma_pos_of_pos ht).ne', logMoment_zero, cell_integral ht hr, ← integral_div]
  congr 1
  apply setIntegral_congr_fun measurableSet_Ioc
  intro y hy
  change shapeKernel t y / Real.Gamma t = density t y
  rw [density_formula t (hc hy), shapeKernel]
  ring

private theorem cellMoment_avg {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k j : ℕ) :
    (gammaPartition ha hr).average (fun y ↦ (Real.log y)^j) k =
      logMoment (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) j a /
        logMoment (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) 0 a := by
  let C := Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)
  have hl : 0 ≤ (k:ℝ)*r := by positivity
  have hlh : (k:ℝ)*r < ((k:ℝ)+1)*r := by nlinarith
  have hc : C ⊆ Ioi 0 := fun _ hy ↦ hl.trans_lt hy.1
  have h0 := logMoment_measure_eq ha measurableSet_Ioc hc 0
  simp only [pow_zero, integral_const, smul_eq_mul, mul_one] at h0
  rw [measureReal_def, Measure.restrict_apply MeasurableSet.univ, univ_inter, ← measureReal_def] at h0
  change (gammaMeasure a 1).real ((gammaPartition ha hr).cell k) =
    logMoment C 0 a / Real.Gamma a at h0
  unfold CellPartition.Partition.average
  rw [h0]
  change (∫ y in C, (Real.log y)^j ∂gammaMeasure a 1) / _ = _
  rw [logMoment_measure_eq ha measurableSet_Ioc hc j]
  field_simp [Real.Gamma_pos_of_pos ha |>.ne', (logMoment_cell_zero_pos hl hlh ha).ne']
  simp only [C, mul_comm r] 

theorem shapeScore_average {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    shapeScore a r k 0 =
      (gammaPartition ha hr).average Real.log k - ∫ y, Real.log y ∂gammaMeasure a 1 := by
  change deriv (fun b ↦ Real.log (cellProb b r k)) a = _
  rw [(shapeLog_deriv ha hr k).deriv, logMoment_full_zero ha]
  have h := cellMoment_avg ha hr k 1
  have h' := logMoment_full_measure_eq ha 1
  simp only [pow_one] at h h'
  rw [h, h']

theorem scalarShape_memLp {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    MemLp (fun k ↦ shapeScore a r k 0) 2 (law a r) := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha hr
  simp_rw [shapeScore_average ha hr]
  exact ((gammaPartition ha hr).average_memLp (latent_memLp ha).1).sub (memLp_const _)

theorem scalarShape_centered {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    (∫ k, shapeScore a r k 0 ∂law a r) = 0 := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha hr
  simp_rw [shapeScore_average ha hr]
  have hi := (latent_memLp ha).1.integrable (by norm_num)
  rw [integral_sub ((gammaPartition ha hr).average_integrable hi) (integrable_const _),
    CellPartition.Partition.average_integral _ hi, integral_const, probReal_univ, one_smul, sub_self]

noncomputable def shapeCurvature (a r : ℝ) (k : ℕ) : ℝ :=
  -deriv (fun b ↦ shapeScore b r k 0) a

private theorem shapeCurvature_variances {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    shapeCurvature a r k =
      logGammaVariance (Ioi 0) a - logGammaVariance (Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)) a := by
  let l := (k:ℝ)*r
  let h := ((k:ℝ)+1)*r
  have hl : 0 ≤ l := by dsimp [l]; positivity
  have hlh : l < h := by dsimp [l,h]; nlinarith
  have he : EqOn (fun b ↦ Real.log (cellProb b r k))
      (fun b ↦ Real.log ((∫ y in Ioc l h, shapeKernel b y) / Real.Gamma b)) (Ioi 0) := by
    intro b hb
    apply congrArg Real.log
    rw [cell_integral (mem_Ioi.mp hb) hr, ← integral_div]
    apply setIntegral_congr_fun measurableSet_Ioc
    intro y hy
    change density b y = shapeKernel b y / Real.Gamma b
    rw [density_formula b (hl.trans_lt hy.1), shapeKernel, mul_comm (Real.exp _)]
  have hEq : deriv (fun b ↦ Real.log (cellProb b r k)) =ᶠ[𝓝 a]
      deriv (fun b ↦ Real.log ((∫ y in Ioc l h, shapeKernel b y) / Real.Gamma b)) := by
    filter_upwards [Ioi_mem_nhds ha] with t ht
    apply Filter.EventuallyEq.deriv_eq
    filter_upwards [Ioi_mem_nhds (mem_Ioi.mp ht)] with b hb
    exact he hb
  change -deriv (deriv (fun b ↦ Real.log (cellProb b r k))) a = _
  rw [hEq.deriv_eq, interval_shape_curvature_eq_variances hl hlh ha, neg_sub]

theorem shapeCurvature_eq {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    shapeCurvature a r k =
      (∫ y, (Real.log y)^2 ∂gammaMeasure a 1) -
        (∫ y, Real.log y ∂gammaMeasure a 1)^2 -
        ((gammaPartition ha hr).average (fun y ↦ (Real.log y)^2) k -
          ((gammaPartition ha hr).average Real.log k)^2) := by
  rw [shapeCurvature_variances ha hr k]
  unfold logGammaVariance
  rw [logMoment_full_zero ha, ← logMoment_full_measure_eq ha 2,
    ← logMoment_full_measure_eq ha 1, ← cellMoment_avg ha hr k 2,
    ← cellMoment_avg ha hr k 1]
  simp

theorem shapeCurvature_integral {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    Integrable (shapeCurvature a r) (law a r) ∧
      (∫ k, shapeCurvature a r k ∂law a r) =
        Var[fun k ↦ shapeScore a r k 0; law a r] := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha hr
  let C := gammaPartition ha hr
  let M := ∫ y, Real.log y ∂gammaMeasure a 1
  let V := ∫ y, (Real.log y)^2 ∂gammaMeasure a 1
  let m := C.average Real.log
  let q := C.average (fun y ↦ (Real.log y)^2)
  have hm := C.average_memLp (latent_memLp ha).1
  have hq := C.average_integrable (latent_memLp ha).1.integrable_sq
  have he : shapeCurvature a r = fun k ↦ V-M^2-(q k-(m k)^2) :=
    funext (shapeCurvature_eq ha hr)
  have hs : (fun k ↦ shapeScore a r k 0) = fun k ↦ m k-M :=
    funext (shapeScore_average ha hr)
  have hmi := hm.integrable (by norm_num)
  have hmass : (∫ k, m k ∂law a r) = M :=
    C.average_integral ((latent_memLp ha).1.integrable (by norm_num))
  have hqmass : (∫ k, q k ∂law a r) = V :=
    C.average_integral (latent_memLp ha).1.integrable_sq
  rw [he]
  refine ⟨(integrable_const _).sub (hq.sub hm.integrable_sq), ?_⟩
  have hqi : Integrable q (law a r) := hq
  have hmsq : Integrable (fun k ↦ (m k)^2) (law a r) := hm.integrable_sq
  have hdiff : Integrable (fun k ↦ q k - (m k)^2) (law a r) := hqi.sub hmsq
  change (∫ k, (V-M^2) - (q k-(m k)^2) ∂law a r) = _
  rw [integral_sub (integrable_const _) hdiff, integral_sub hqi hmsq, hqmass,
    integral_const, probReal_univ, one_smul]
  rw [variance_eq_integral (scalarShape_memLp ha hr).aemeasurable, scalarShape_centered ha hr]
  simp only [sub_zero]
  simp_rw [shapeScore_average ha hr]
  change _ = ∫ k, (m k-M)^2 ∂law a r
  have he' : (fun k ↦ (m k-M)^2) = fun k ↦ (m k)^2 - (2*M)*m k + M^2 := by
    funext k
    ring
  have hmi' : Integrable m (law a r) := hmi
  have hsub : Integrable (fun k ↦ (m k)^2 - (2*M)*m k) (law a r) := hmsq.sub (hmi'.const_mul _)
  rw [he', integral_add hsub (integrable_const _),
    integral_sub hmsq (hmi'.const_mul _), integral_const_mul, hmass, integral_const,
    probReal_univ, one_smul]
  ring

theorem rateCurvature_pos {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    0 < rateCurvature a u k := by
  let l := (k:ℝ)*Real.exp u
  let h := ((k:ℝ)+1)*Real.exp u
  let p := cellProb a (Real.exp u) k
  let d := flux a h-flux a l
  let m := d/p
  have hp : 0 < p := cell_pos ha (Real.exp_pos u) k
  have hl : 0 ≤ l := by dsimp [l]; positivity
  have hlh : l < h := by dsimp [l,h]; nlinarith [Real.exp_pos u]
  have hmass : (∫ y in Ioc l h, density a y) = p := (cell_integral ha (Real.exp_pos u) k).symm
  have hflux : (∫ y in Ioc l h, (a-y)*density a y) = d := flux_difference ha hl hlh.le
  have bounds : a-h < m ∧ m < a-l := by
    have hi : IntegrableOn (fun y ↦ (a-y)*density a y) (Ioc l h) := by
      simpa [sub_eq_add_neg] using density_mul_integrable ha hlh.le a (-1)
    have hs (c : ℝ) : IntegrableOn (fun y ↦ c*density a y) (Ioc l h) :=
      (density_integrable ha).integrableOn.const_mul c
    have hdiff (y : ℝ) :
        (h-y)*density a y = (a-y)*density a y - (a-h)*density a y := by ring
    have hdiff' (y : ℝ) :
        (y-l)*density a y = (a-l)*density a y - (a-y)*density a y := by ring
    have hlo : 0 < ∫ y in Ioc l h, (h-y)*density a y := by
      simp_rw [hdiff]
      apply int_pos hlh (hi.sub (hs _))
      intro y hy
      simp only [Pi.sub_apply]
      rw [← hdiff]
      exact mul_pos (sub_pos.mpr hy.2) (gammaPDFReal_pos ha one_pos (hl.trans_lt hy.1))
    have hhi : 0 < ∫ y in Ioc l h, (y-l)*density a y := by
      simp_rw [hdiff']
      apply int_pos hlh ((hs _).sub hi)
      intro y hy
      simp only [Pi.sub_apply]
      rw [← hdiff']
      exact mul_pos (sub_pos.mpr hy.1) (gammaPDFReal_pos ha one_pos (hl.trans_lt hy.1))
    change 0 < ∫ y in Ioc l h, (h-y)*density a y at hlo
    simp_rw [hdiff, integral_sub hi (hs _), integral_const_mul, hmass, hflux] at hlo
    simp_rw [hdiff', integral_sub (hs _) hi, integral_const_mul, hmass, hflux] at hhi
    exact ⟨(lt_div_iff₀ hp).2 (by linarith), (div_lt_iff₀ hp).2 (by linarith)⟩
  have hdd := (flux_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (flux_edge_derivative (m := k) ha (by positivity) u)
  have hdp := (cdf_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (cdf_edge_derivative (m := k) ha (by positivity) u)
  have hder : HasDerivAt (fun v ↦ rateScore a v k 0)
      ((((a-h)*flux a h-(a-l)*flux a l)*p - d*d)/p^2) u := by
    apply (hdd.div hdp hp.ne').congr_of_eventuallyEq
    exact Eventually.of_forall fun v ↦ (logRate_derivative ha k v).deriv
  rw [rateCurvature, hder.deriv]
  apply neg_pos.mpr
  apply div_neg_of_neg_of_pos _ (sq_pos_of_pos hp)
  have hh : 0 < flux a h := by
    unfold flux
    exact div_pos (mul_pos (Real.rpow_pos_of_pos (hl.trans_lt hlh) _) (Real.exp_pos _)) (Real.Gamma_pos_of_pos ha)
  have hc : ((a-h-m)*flux a h - (a-l-m)*flux a l) < 0 :=
    sub_neg.mpr ((mul_neg_of_neg_of_pos (sub_neg.mpr bounds.1) hh).trans_le
      (mul_nonneg (sub_nonneg.mpr bounds.2.le) (flux_nonneg ha hl)))
  calc
    _ = ((a-h-m)*flux a h - (a-l-m)*flux a l)*p := by
      have hm : m*p = d := div_mul_cancel₀ _ hp.ne'
      calc
        _ = ((a-h)*flux a h-(a-l)*flux a l)*p-d*(m*p) := by rw [hm]
        _ = _ := by dsimp only [d]; ring
    _ < 0 := mul_neg_of_neg_of_pos hc hp

theorem shapeCurvature_pos {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    0 < shapeCurvature a r k := by
  rw [shapeCurvature_variances ha hr k]
  have hl : 0 ≤ (k:ℝ)*r := by positivity
  have hh : (k:ℝ)*r < ((k:ℝ)+1)*r := by nlinarith
  have h := gamma_interval_shape_curvature hl hh ha
  rw [interval_shape_curvature_eq_variances hl hh ha] at h
  linarith

theorem rateCurvature_le {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    rateCurvature a u k ≤ ((k:ℝ)+1)*Real.exp u := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha (Real.exp_pos u)
  let C := gammaPartition ha (Real.exp_pos u)
  have hf : MemLp (fun y : ℝ ↦ a-y) 2 (gammaMeasure a 1) :=
    (memLp_const a).sub (latent_memLp ha).2
  have hj := C.average_sq_le hf k
  rw [← rateScore_average ha u k] at hj
  have he : C.average (fun y ↦ (a-y)^2-y) k =
      C.average (fun y ↦ (a-y)^2) k - C.average (fun y ↦ y) k := by
    unfold CellPartition.Partition.average
    rw [integral_sub hf.integrable_sq.integrableOn
      ((latent_memLp ha).2.integrable (by norm_num)).integrableOn, sub_div]
  have hv : C.average (fun y ↦ y) k ≤ ((k:ℝ)+1)*Real.exp u := by
    unfold CellPartition.Partition.average
    apply (div_le_iff₀ (C.mass_real_pos k)).mpr
    have h := integral_mono_ae ((latent_memLp ha).2.integrable (by norm_num)).integrableOn
      (integrable_const (((k:ℝ)+1)*Real.exp u))
      ((ae_restrict_iff' (C.measurable_cell k)).mpr (ae_of_all _ fun y hy ↦ hy.2))
    rw [integral_const, smul_eq_mul] at h
    have hm : ((gammaMeasure a 1).restrict (C.cell k)).real univ =
        (gammaMeasure a 1).real (C.cell k) := by simp [measureReal_def]
    rw [hm, mul_comm] at h
    exact h
  rw [rateCurvature_eq ha u k, he]
  linarith

theorem shapeCurvature_le {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    shapeCurvature a r k ≤ Var[Real.log; gammaMeasure a 1] := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha hr
  have h := (gammaPartition ha hr).average_sq_le (latent_memLp ha).1 k
  rw [shapeCurvature_eq ha hr k, variance_eq_sub (latent_memLp ha).1]
  simp only [Pi.pow_apply]
  linarith

theorem count_integrable {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    Integrable (fun k : ℕ ↦ (k:ℝ)) (law a r) := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha hr
  let C := gammaPartition ha hr
  have hi := (latent_memLp ha).2.integrable (by norm_num)
  have h := C.average_integrable hi
  apply (h.div_const r).mono' Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  rw [Real.norm_eq_abs, abs_of_nonneg (Nat.cast_nonneg k)]
  apply (le_div_iff₀ hr).mpr
  unfold CellPartition.Partition.average
  apply (le_div_iff₀ (C.mass_real_pos k)).mpr
  have hh := integral_mono_ae (integrable_const ((k:ℝ)*r))
    hi.integrableOn ((ae_restrict_iff' (C.measurable_cell k)).mpr
      (ae_of_all _ fun y hy ↦ (show (k:ℝ)*r < y from hy.1).le))
  rw [integral_const, smul_eq_mul] at hh
  have hm : ((gammaMeasure a 1).restrict (C.cell k)).real univ =
      (gammaMeasure a 1).real (C.cell k) := by simp [measureReal_def]
  rw [hm, mul_comm] at hh
  exact hh

theorem rateScore_hasDerivAt {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    HasDerivAt (fun v ↦ rateScore a v k 0) (-rateCurvature a u k) u := by
  have hdd := (flux_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (flux_edge_derivative (m := k) ha (by positivity) u)
  have hdp := (cdf_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (cdf_edge_derivative (m := k) ha (by positivity) u)
  have h := (hdd.div hdp (cell_pos ha (Real.exp_pos u) k).ne').congr_of_eventuallyEq
    (Eventually.of_forall fun v ↦ (logRate_derivative ha k v).deriv)
  have hd : DifferentiableAt ℝ (fun v ↦ rateScore a v k 0) u := h.differentiableAt
  simpa [rateCurvature] using hd.hasDerivAt

theorem shapeScore_hasDerivAt {r a : ℝ} (hr : 0 < r) (ha : 0 < a) (k : ℕ) :
    HasDerivAt (fun b ↦ shapeScore b r k 0) (-shapeCurvature a r k) a := by
  let C := Ioc ((k:ℝ)*r) (((k:ℝ)+1)*r)
  have hl : 0 ≤ (k:ℝ)*r := by positivity
  have hh : (k:ℝ)*r < ((k:ℝ)+1)*r := by nlinarith
  have hc : C ⊆ Ioi 0 := fun _ hy ↦ hl.trans_lt hy.1
  have hz : 0 < logMoment C 0 a := logMoment_cell_zero_pos hl hh ha
  have hg : 0 < logMoment (Ioi 0) 0 a := by rw [logMoment_full_zero ha]; exact Real.Gamma_pos_of_pos ha
  have hd := ((logMoment_derivative measurableSet_Ioc hc 1 ha).div
    (logMoment_derivative measurableSet_Ioc hc 0 ha) hz.ne').sub
    ((logMoment_derivative measurableSet_Ioi Subset.rfl 1 ha).div
      (logMoment_derivative measurableSet_Ioi Subset.rfl 0 ha) hg.ne')
  have he : (fun b ↦ shapeScore b r k 0) =ᶠ[𝓝 a]
      (fun b ↦ logMoment C 1 b / logMoment C 0 b -
        logMoment (Ioi 0) 1 b / logMoment (Ioi 0) 0 b) := by
    filter_upwards [Ioi_mem_nhds ha] with b hb
    exact (shapeLog_deriv hb hr k).deriv
  have h := hd.congr_of_eventuallyEq he
  simpa [shapeCurvature] using h.differentiableAt.hasDerivAt

theorem latent_log_variance_eq {a : ℝ} (ha : 0 < a) :
    Var[Real.log; gammaMeasure a 1] = deriv UnivariateML.Gamma.digamma a := by
  have hp : (a,1) ∈ UnivariateML.Gamma.domain := ⟨ha, one_pos⟩
  have he : Asymptotics.Gamma.directionStatistic (1,0) = Real.log := by
    funext x
    simp [Asymptotics.Gamma.directionStatistic]
  simpa [he] using Asymptotics.Gamma.directional_variance_eq hp (1,0)

theorem latent_log_variance_continuousOn :
    ContinuousOn (fun a ↦ Var[Real.log; gammaMeasure a 1]) (Ioi 0) := by
  apply ContinuousOn.congr (f := deriv UnivariateML.Gamma.digamma)
  · intro a ha
    exact (Asymptotics.Gamma.analyticAt_logGamma ha).deriv.deriv.continuousAt.continuousWithinAt
  · exact fun a ha ↦ latent_log_variance_eq ha

noncomputable def rateInformation (a u : ℝ) : ℝ :=
  ∫ k, rateCurvature a u k ∂law a (Real.exp u)

noncomputable def shapeInformation (a r : ℝ) : ℝ :=
  ∫ k, shapeCurvature a r k ∂law a r

theorem rateInformation_pos {a : ℝ} (ha : 0 < a) (u : ℝ) :
    0 < rateInformation a u := by
  let := law_probability ha (Real.exp_pos u)
  rw [rateInformation, integral_pos_iff_support_of_nonneg (fun k ↦ (rateCurvature_pos ha u k).le)
    (rateCurvature_integral ha u).1]
  have he : Function.support (rateCurvature a u) = univ := by
    ext k
    simp [(rateCurvature_pos ha u k).ne']
  rw [he, measure_univ]
  exact zero_lt_one

theorem shapeInformation_pos {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    0 < shapeInformation a r := by
  let := law_probability ha hr
  rw [shapeInformation, integral_pos_iff_support_of_nonneg (fun k ↦ (shapeCurvature_pos ha hr k).le)
    (shapeCurvature_integral ha hr).1]
  have he : Function.support (shapeCurvature a r) = univ := by
    ext k
    simp [(shapeCurvature_pos ha hr k).ne']
  rw [he, measure_univ]
  exact zero_lt_one

/-- Positive information and centering detect a nonzero shape-score cell. -/
theorem shapeScore_rank {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    ∃ k : ℕ, shapeScore a r k 0 ≠ 0 := by
  by_contra! h
  have hi := shapeInformation_pos ha hr
  unfold shapeInformation at hi
  rw [(shapeCurvature_integral ha hr).2,
    variance_eq_integral (scalarShape_memLp ha hr).aemeasurable, scalarShape_centered ha hr] at hi
  simp [h] at hi

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem heldShape_logRate_limit {a : ℝ} (ha : 0 < a) (u : ℝ)
    (sample : IIDSample P (law a (Real.exp u))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k v ↦ Real.log (cellProb a (Real.exp v) k)) univ m) :
    Consistent P m.estimate u ∧
      TendstoInDistribution (rootNError m.estimate u) atTop id (fun _ ↦ P)
        (gaussianReal 0 ((rateInformation a u).toNNReal /
          ⟨(rateInformation a u)^2, sq_nonneg _⟩)) := by
  let := law_probability ha (Real.exp_pos u)
  let ℓ := fun k v ↦ Real.log (cellProb a (Real.exp v) k)
  let g := fun k v ↦ rateScore a v k 0
  let κ := rateInformation a u
  have hℓ (k : ℕ) (v : ℝ) : HasDerivAt (ℓ k) (g k v) v := by
    exact (logRate_derivative ha k v).differentiableAt.hasDerivAt
  refine ScalarRegular.mle_limit (D := univ) (l := u-1) (u := u+1)
    isOpen_univ (by linarith) (by linarith) (subset_univ _) (rateInformation_pos ha u)
    sample ℓ g (fun k v _ ↦ hℓ k v) ?_ ?_ (scalarRate_memLp ha u)
    (scalarRate_centered ha u) (rateCurvature_integral ha u).2.symm ?_
    (B := fun k ↦ ((k:ℝ)+1)*Real.exp (u+1)) ?_ ?_ m hmax
  · intro k
    exact (logRate_strictConcave ha k).strictAntiOn_deriv (fun v _ ↦ (hℓ k v).differentiableAt)
  · intro k v hv
    exact (rateScore_hasDerivAt ha k v).differentiableAt
  · have he : (fun k ↦ deriv (g k) u) = fun k ↦ -rateCurvature a u k :=
      funext fun k ↦ (rateScore_hasDerivAt ha k u).deriv
    rw [he, integral_neg]
    rfl
  · exact ((count_integrable ha (Real.exp_pos u)).add (integrable_const 1)).mul_const _
  · intro k v hv
    rw [(rateScore_hasDerivAt ha k v).deriv, norm_neg, Real.norm_eq_abs,
      abs_of_pos (rateCurvature_pos ha v k)]
    exact (rateCurvature_le ha v k).trans (mul_le_mul_of_nonneg_left
      (Real.exp_le_exp.mpr hv.2) (by positivity))

theorem heldRate_shape_limit {a r : ℝ} (ha : 0 < a) (hr : 0 < r)
    (sample : IIDSample P (law a r)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k b ↦ Real.log (cellProb b r k)) (Ioi 0) m) :
    Consistent P m.estimate a ∧
      TendstoInDistribution (rootNError m.estimate a) atTop id (fun _ ↦ P)
        (gaussianReal 0 ((shapeInformation a r).toNNReal /
          ⟨(shapeInformation a r)^2, sq_nonneg _⟩)) := by
  let := law_probability ha hr
  let ℓ := fun k b ↦ Real.log (cellProb b r k)
  let g := fun k b ↦ shapeScore b r k 0
  let K := Icc (a/2) (2*a)
  have hK : K ⊆ Ioi 0 := fun b hb ↦ lt_of_lt_of_le (by positivity : 0 < a/2) hb.1
  have hℓ (k : ℕ) (b : ℝ) (hb : 0 < b) : HasDerivAt (ℓ k) (g k b) b := by
    exact (shapeLog_deriv hb hr k).differentiableAt.hasDerivAt
  obtain ⟨B,hB⟩ := isCompact_Icc.exists_bound_of_continuousOn
    (latent_log_variance_continuousOn.mono hK)
  refine ScalarRegular.mle_limit (D := Ioi 0) (l := a/2) (u := 2*a)
    isOpen_Ioi (by linarith) (by linarith) hK (shapeInformation_pos ha hr)
    sample ℓ g (fun k b hb ↦ hℓ k b hb) ?_ ?_ (scalarShape_memLp ha hr)
    (scalarShape_centered ha hr) (shapeCurvature_integral ha hr).2.symm ?_
    (B := fun _ ↦ B) (integrable_const _) ?_ m hmax
  · intro k
    exact (log_cell_shape_strictConcave hr k).strictAntiOn_deriv (fun b hb ↦ (hℓ k b hb).differentiableAt)
  · intro k b hb
    exact (shapeScore_hasDerivAt hr (hK hb) k).differentiableAt
  · have he : (fun k ↦ deriv (g k) a) = fun k ↦ -shapeCurvature a r k :=
      funext fun k ↦ (shapeScore_hasDerivAt hr ha k).deriv
    rw [he, integral_neg]
    rfl
  · intro k b hb
    rw [(shapeScore_hasDerivAt hr (hK hb) k).deriv, norm_neg, Real.norm_eq_abs,
      abs_of_pos (shapeCurvature_pos (hK hb) hr k)]
    exact (shapeCurvature_le (hK hb) hr k).trans ((le_abs_self _).trans
      (by simpa [Real.norm_eq_abs] using hB b hb))

/-- Reported rate, obtained from the log-rate maximizing estimator. -/
theorem heldShape_rate_limit {a : ℝ} (ha : 0 < a) (u : ℝ)
    (sample : IIDSample P (law a (Real.exp u))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k v ↦ Real.log (cellProb a (Real.exp v) k)) univ m) :
    Consistent P (fun n ↦ Real.exp ∘ m.estimate n) (Real.exp u) ∧
      TendstoInDistribution (rootNError (fun n ↦ Real.exp ∘ m.estimate n) (Real.exp u))
        atTop id (fun _ ↦ P) (gaussianReal 0
          (⟨(Real.exp u)^2,sq_nonneg _⟩ * ((rateInformation a u).toNNReal /
            ⟨(rateInformation a u)^2,sq_nonneg _⟩))) :=
  ScalarRegular.delta_scalar (Real.hasDerivAt_exp u) Real.continuous_exp.measurable
    (heldShape_logRate_limit ha u sample m hmax).2

end Asymptotics.DiscreteGamma

end
