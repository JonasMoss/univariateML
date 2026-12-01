module

public import Asymptotics.Uniform.ExpFamily
public import Asymptotics.Uniform.Mapping
public import Asymptotics.Uniform.Coverage

set_option linter.style.header false

/-! # Uniform plug-in Wald coverage in one natural parameter -/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology RealInnerProductSpace
open scoped Matrix

namespace Asymptotics.ExpFamily.Model

variable {X : Type*} [MeasurableSpace X]
local notation "V" => EuclideanSpace ℝ (Fin 1)
variable (F : Model X 1)

private theorem information00_continuousAt {p : V} (hp : p ∈ F.domain) :
    ContinuousAt (fun u ↦ F.information u 0 0) p := by
  rw [ContinuousAt, tendsto_iff_seq_tendsto]
  intro q hq
  let t := EuclideanSpace.basisFun (Fin 1) ℝ 0
  have hinfo (u : V) (hu : u ∈ F.domain) :
      (∫ x, ⟪F.score u x, t⟫^2 ∂F.law u) = F.information u 0 0 := by
    simp_rw [F.score_projection hu]
    rw [← variance_eq_integral (F.directional_partition_moments hu t).1.aemeasurable,
      ← F.information_form hu, real_inner_comm, Matrix.inner_toEuclideanCLM]
    simp [t, Matrix.mulVec, dotProduct]
  have hs := F.score_second_moment_tendsto hp hq t
  rw [hinfo p hp] at hs
  exact hs.congr' ((hq.eventually (F.isOpen_domain.mem_nhds hp)).mono fun n hn ↦ hinfo (q n) hn)

/-- Plug-in inverse information, with a positive fallback outside the regular
interior so the interval is defined for every realized estimate. -/
@[expose] noncomputable def waldVariance (p : V) : ℝ := by
  classical
  exact if p ∈ F.domain ∧ 0 < F.information p 0 0 then (F.information p 0 0)⁻¹ else 1

theorem waldVariance_pos (p : V) : 0 < F.waldVariance p := by
  classical
  unfold waldVariance
  split_ifs with h
  · exact inv_pos.mpr h.2
  · exact zero_lt_one

theorem measurable_waldVariance : Measurable F.waldVariance := by
  classical
  let f := F.domain.piecewise (fun p ↦ F.information p 0 0) (fun _ ↦ 1)
  have hf : Measurable f :=
    ContinuousOn.measurable_piecewise
      (fun _ hp ↦ (F.information00_continuousAt hp).continuousWithinAt) continuousOn_const
      F.isOpen_domain.measurableSet
  have he : F.waldVariance = fun p ↦ if 0 < f p then (f p)⁻¹ else 1 := by
    funext p
    by_cases hp : p ∈ F.domain <;> simp [f, waldVariance, hp]
  rw [he]
  exact (hf.inv).ite (measurableSet_lt measurable_const hf) measurable_const

private theorem waldVariance_continuousAt {p : V} (hp : p ∈ F.domain) (hm : F.MinimalAt p) :
    ContinuousAt F.waldVariance p := by
  have hi : 0 < F.information p 0 0 := hm.diag_pos
  have hc := F.information00_continuousAt hp
  have hnear := hc.eventually (Ioi_mem_nhds hi)
  apply (hc.inv₀ hi.ne').congr
  filter_upwards [F.isOpen_domain.mem_nhds hp, hnear] with r hr hr'
  have hr' : 0 < F.information r 0 0 := hr'
  simp [waldVariance, hr, hr']

private theorem waldVariance_eq_inverse {p : V} (hp : p ∈ F.domain) (hm : F.MinimalAt p) :
    F.waldVariance p = (F.information p)⁻¹ 0 0 := by
  have hi : 0 < F.information p 0 0 := hm.diag_pos
  simp [waldVariance, hp, hi, Matrix.inv_subsingleton, Ring.inverse_eq_inv]

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]

/-- The two-sided Wald membership event using inverse information at the fitted parameter. -/
@[expose] def waldEvent (m : ∀ n, Ω n → V) (q : ℕ → V)
    (z : ℝ) (n : ℕ) : Set (Ω n) :=
  {x | |m n x 0 - q n 0| ≤ z * Real.sqrt (F.waldVariance (m n x) / n)}

/-- Plug-in Wald coverage along drifting truths of a one-parameter exponential family. -/
theorem wald_coverage_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) (z : ℝ) :
    Tendsto (fun n ↦ (P n).real (F.waldEvent m q z n)) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  let E (n : ℕ) (x : Ω n) := Real.sqrt (n : ℝ) • (m n x - q n)
  let Q := multivariateGaussian (0 : V) (F.information p)⁻¹
  have hE : TendstoInDistribution E atTop id P Q :=
    F.mle_limit_drifting hp hq hqD hmin sample m hm hmax
  let H (u : V × ℝ) (x : V) := x 0 / Real.sqrt (F.waldVariance (u.1 + u.2 • x))
  let g (n : ℕ) := H (q n, Uniform.scale n)
  let f (x : V) := x 0 / Real.sqrt (F.waldVariance p)
  have hf : Continuous f := (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.div_const _
  have hg (n : ℕ) : Measurable (g n) := by
    have ha : Continuous (fun x : V ↦ q n + Uniform.scale n • x) := by fun_prop
    exact (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.measurable.div
      (Real.continuous_sqrt.measurable.comp (F.measurable_waldVariance.comp ha.measurable))
  have hunif (K : Set V) (hK : IsCompact K) : TendstoUniformlyOn g f atTop K := by
    have hs : Tendsto Uniform.scale atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    have hpair : Tendsto (fun n ↦ (q n, Uniform.scale n)) atTop (𝓝 (p, 0)) := hq.prodMk_nhds hs
    have hcont (x : V) :
        ContinuousAt (fun u : (V × ℝ) × V ↦ H u.1 u.2) ((p, 0), x) := by
      have ha : Continuous (fun u : (V × ℝ) × V ↦ u.1.1 + u.1.2 • u.2) := by fun_prop
      have ha' : Tendsto (fun u : (V × ℝ) × V ↦ u.1.1 + u.1.2 • u.2)
          (𝓝 ((p, 0), x)) (𝓝 p) := by
        simpa only [zero_smul, add_zero] using ha.tendsto ((p, (0 : ℝ)), x)
      have hv := (F.waldVariance_continuousAt hp hmin).tendsto.comp ha'
      have hh := (Real.continuous_sqrt.tendsto (F.waldVariance p)).comp hv
      have hnum : Tendsto (fun u : (V × ℝ) × V ↦ u.2 0) (𝓝 ((p, 0), x)) (𝓝 (x 0)) :=
        ((EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.comp continuous_snd).tendsto _
      have hd := hnum.div hh (Real.sqrt_ne_zero'.mpr (F.waldVariance_pos p))
      change Tendsto _ (𝓝 ((p, 0), x)) (𝓝 (H (p, 0) x))
      rw [show H (p, 0) x = x 0 / Real.sqrt (F.waldVariance p) by simp [H]]
      exact hd.congr fun _ ↦ rfl
    have ht := Uniform.tendstoUniformlyOn_of_jointly_continuousAt hK hpair (H := H)
      (fun x _ ↦ hcont x)
    simpa only [g, H, zero_smul, add_zero, f] using ht
  have h := Uniform.continuous_comp_of_uniformOn_compacts hE hf hg hunif
  have hmp : Q.map f = gaussianReal 0 1 := by
    let v := ((F.information p)⁻¹ 0 0).toNNReal
    have hdiag : 0 < (F.information p)⁻¹ 0 0 := (Matrix.posDef_inv_iff.mpr hmin).diag_pos
    have hv : (v : ℝ) = F.waldVariance p := by
      rw [F.waldVariance_eq_inverse hp hmin, Real.coe_toNNReal _ hdiag.le]
    have he : Q.map (fun x : V ↦ x 0) = gaussianReal 0 v := by
      have := (measurePreserving_eval_multivariateGaussian
        (μ := (0 : V)) (Matrix.posDef_inv_iff.mpr hmin).posSemidef (i := (0 : Fin 1))).map_eq
      simpa only [PiLp.zero_apply] using this
    change Q.map ((· / Real.sqrt (F.waldVariance p)) ∘ (fun x : V ↦ x 0)) = _
    rw [← Measure.map_map (by fun_prop) (by fun_prop), he, gaussianReal_map_div_const, zero_div]
    congr 1
    apply NNReal.eq
    simp only [NNReal.coe_div, NNReal.coe_mk, NNReal.coe_one,
      Real.sq_sqrt (F.waldVariance_pos p).le, hv, div_self (F.waldVariance_pos p).ne']
  have hZ : TendstoInDistribution (fun n ↦ g n ∘ E n) atTop id P (gaussianReal 0 1) := by
    refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa only [Measure.map_id, hmp] using h.tendsto
  let := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
  have hQ : gaussianReal 0 1 (frontier (Icc (-z) z)) = 0 := by
    by_cases hz : 0 ≤ z
    · rw [frontier_Icc (by linarith)]
      exact Set.Countable.measure_zero (by simp) _
    · simp [Icc_eq_empty_of_lt (by linarith : z < -z)]
  refine (Uniform.coverage_tendsto hZ measurableSet_Icc hQ).congr'
    ((eventually_gt_atTop (0 : ℕ)).mono fun n hn ↦ ?_)
  congr 1
  ext x
  have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.2 (by exact_mod_cast hn)
  have he : q n + Uniform.scale n • E n x = m n x := by
    simp [E, smul_smul, Uniform.scale, inv_mul_cancel₀ hs.ne']
  change E n x 0 / Real.sqrt (F.waldVariance (q n + Uniform.scale n • E n x))
    ∈ Icc (-z) z ↔ _
  rw [he, mem_Icc, ← abs_le, abs_div, abs_of_pos (Real.sqrt_pos.2 (F.waldVariance_pos _))]
  simp only [E, PiLp.smul_apply, PiLp.sub_apply, smul_eq_mul, abs_mul, abs_of_pos hs]
  rw [div_le_iff₀ (Real.sqrt_pos.2 (F.waldVariance_pos _))]
  change _ ↔ |m n x 0 - q n 0| ≤ z * Real.sqrt (F.waldVariance (m n x) / n)
  rw [Real.sqrt_div (F.waldVariance_pos _).le, ← mul_div_assoc, le_div_iff₀ hs, mul_comm]

/-- Uniform Wald coverage on compact sets of regular interior natural parameters.
The failure probability of the supplied maximizing estimators must vanish along
convergent parameter sequences in the compact set. -/
theorem wald_coverage_uniform
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (F.law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ F.domain) (hmin : ∀ p ∈ K, F.MinimalAt p)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ F.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) F.logDensity n x) F.domain (m (q n) n x))})
        atTop (𝓝 0)) (z : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real (F.waldEvent (m r) (fun _ ↦ r) z n))
      (fun _ ↦ (gaussianReal 0 1).real (Icc (-z) z)) atTop K := by
  apply Uniform.uniformOn_of_drifting hK
  intro q p hqK hp hq
  exact F.wald_coverage_drifting (P := fun n ↦ laws (q n) n) (hKD hp) hq
    (fun n ↦ hKD (hqK n)) (hmin p hp) (fun n ↦ samples (q n) n) (fun n ↦ m (q n) n)
    (fun n ↦ hm (q n) n) (hmax q p hqK hp hq) z

end Asymptotics.ExpFamily.Model

end
