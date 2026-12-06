module

public import Asymptotics.Families.CuspChaining
public import Mathlib.MeasureTheory.Measure.Prokhorov
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.Probability.Process.FiniteDimensionalLaws
public import Mathlib.Topology.UniformSpace.Ascoli

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupFunctionalLimit

variable {T : Type*} [MetricSpace T] [CompactSpace T]


/-- Finite evaluations determine the law on continuous paths, even
though continuity itself need not be a measurable subset of the
uncountable product space. -/
theorem measure_ext_evaluations [DecidableEq T]
    (μ ν : Measure C(T,ℝ)) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (h : ∀ I : Finset T, μ.map (fun f : C(T,ℝ) ↦ I.restrict (f : T → ℝ)) =
      ν.map (fun f : C(T,ℝ) ↦ I.restrict (f : T → ℝ))) : μ=ν := by
  let f : C(T,ℝ) → T → ℝ := fun g ↦ g
  have hf : Measurable f := Measurable.of_eval fun t ↦ ContinuousMap.measurable_eval t
  have he : μ.map f=ν.map f := by
    have hμ := isProjectiveLimit_map (P:=μ) (X:=fun t (g : C(T,ℝ)) ↦ g t) hf.aemeasurable
    have hν := isProjectiveLimit_map (P:=ν) (X:=fun t (g : C(T,ℝ)) ↦ g t) hf.aemeasurable
    simp_rw [h] at hμ
    exact hμ.unique hν
  have hm : (inferInstance : MeasurableSpace C(T,ℝ)) =
      MeasurableSpace.comap f (inferInstance : MeasurableSpace (T→ℝ)) := by
    apply le_antisymm
    · rw [ContinuousMap.measurableSpace_eq_iSup_comap_eval]
      apply iSup_le
      intro t
      exact MeasurableSpace.comap_le_comap_of_eq_comp (fun g : T→ℝ ↦ g t) (measurable_pi_apply t) rfl
    · exact hf.comap_le
  ext A hA
  have hA' : MeasurableSet[MeasurableSpace.comap f inferInstance] A := hm ▸ hA
  rw [MeasurableSpace.measurableSet_comap] at hA'
  obtain ⟨B,hB,rfl⟩ := hA'
  rw [← Measure.map_apply hf hB,he,Measure.map_apply hf hB]

/-- Tightness and finite-dimensional convergence imply existence of a
continuous-path limiting law, and convergence to it. The proof is
Prokhorov compactness and identification of every cluster point. -/
theorem compact_functional_limit [DecidableEq T]
    (μ : ℕ → ProbabilityMeasure C(T,ℝ))
    (hT : IsTightMeasureSet (range (fun n ↦ (μ n : Measure C(T,ℝ)))))
    (ν : (I : Finset T) → ProbabilityMeasure (I → ℝ))
    (hν : ∀ I : Finset T, Tendsto (fun n ↦ (μ n).map
      (fun f : C(T,ℝ) ↦ I.restrict (f : T → ℝ)))
      atTop (𝓝 (ν I))) :
    ∃ Q : ProbabilityMeasure C(T,ℝ), Tendsto μ atTop (𝓝 Q) ∧
      ∀ I : Finset T, (Q : Measure C(T,ℝ)).map (fun f : C(T,ℝ) ↦ I.restrict (f : T → ℝ)) = ν I := by
  let K := closure (range μ)
  have hK : IsCompact K := by
    apply isCompact_closure_of_isTightMeasureSet
    convert hT using 1
    ext x; constructor
    · rintro ⟨u,⟨n,rfl⟩,rfl⟩; exact ⟨n,rfl⟩
    · rintro ⟨n,rfl⟩; exact ⟨μ n,⟨n,rfl⟩,rfl⟩
  have hmem : ∀ᶠ n in atTop, μ n∈K := Eventually.of_forall fun n ↦ subset_closure (mem_range_self n)
  obtain ⟨Q,hQ,hcluster⟩ := hK.exists_mapClusterPt_of_frequently hmem.frequently
  have identify (R : ProbabilityMeasure C(T,ℝ)) (hR : MapClusterPt R atTop μ) (I : Finset T) :
      (R : Measure C(T,ℝ)).map (fun f : C(T,ℝ) ↦ I.restrict (f : T → ℝ)) = ν I := by
    let g : C(T,ℝ) → (I → ℝ) := fun f : C(T,ℝ) ↦ I.restrict (f : T→ℝ)
    have hg : Continuous g := continuous_pi fun t : I ↦ continuous_eval_const (t:T)
    let F : ProbabilityMeasure C(T,ℝ) → ProbabilityMeasure (I→ℝ) :=
      fun m ↦ m.map g
    have hF : Continuous F := ProbabilityMeasure.continuous_map hg
    have hc := hR.continuousAt_comp hF.continuousAt
    have he : F R=ν I := by
      let l := 𝓝 (F R) ⊓ Filter.map (F ∘ μ) atTop
      let : NeBot l := hc
      exact tendsto_nhds_unique (f:=id) (show Tendsto id l (𝓝 (F R)) from tendsto_id'.2 inf_le_left)
        (show Tendsto id l (𝓝 (ν I)) from tendsto_id'.2 (inf_le_right.trans (hν I)))
    exact congrArg (fun m : ProbabilityMeasure (I→ℝ) ↦ (m : Measure (I→ℝ))) he
  refine ⟨Q, hK.tendsto_nhds_of_unique_mapClusterPt hmem ?_,identify Q hcluster⟩
  intro R _ hR
  apply Subtype.ext
  exact measure_ext_evaluations (R : Measure C(T,ℝ)) (Q : Measure C(T,ℝ))
    (fun I ↦ (identify R hR I).trans (identify Q hcluster I).symm)

/-- Anchored Hölder balls are compact in the uniform topology. -/
theorem holder_ball_compact (t₀ : T) {β : ℝ} (hβ : 0<β) (L : ℝ) :
    IsCompact {f : C(T,ℝ) | f t₀=0 ∧ ∀ s t : T,
      dist (f s) (f t) ≤ L*(dist s t)^β} := by
  let A : Set (T→ℝ) := {f | f t₀=0 ∧ ∀ s t : T,
      dist (f s) (f t) ≤ L*(dist s t)^β}
  have hclosed : IsClosed A := by
    have he : A = {f : T→ℝ | f t₀=0} ∩ ⋂ s : T, ⋂ t : T,
        {f : T→ℝ | dist (f s) (f t)≤L*(dist s t)^β} := by ext f; simp [A]
    rw [he]
    exact (isClosed_eq (continuous_apply t₀) continuous_const).inter
      (isClosed_iInter fun s ↦ isClosed_iInter fun t ↦
        isClosed_le ((continuous_apply s).dist (continuous_apply t)) continuous_const)
  have hcompact : IsCompact A := by
    apply IsCompact.of_isClosed_subset
      (isCompact_univ_pi (s:=fun t : T ↦ closedBall (0:ℝ) (L*(dist t t₀)^β))
        (fun _ ↦ isCompact_closedBall _ _)) hclosed
    intro f hf t _
    rw [mem_closedBall, ← hf.1]
    exact hf.2 t t₀
  have hmod (t : T) (ε : ℝ) (hε : 0<ε) :
      ∃ δ>0, ∀ s, dist s t<δ → L*(dist s t)^β<ε := by
    have hc : Continuous (fun s : T ↦ L*(dist s t)^β) :=
      ((Real.continuous_rpow_const hβ.le).comp (continuous_id.dist continuous_const)).const_mul _
    have ht : (fun s : T ↦ L*(dist s t)^β) t=0 := by simp [Real.zero_rpow hβ.ne']
    obtain ⟨δ,hδ,h⟩ := Metric.mem_nhds_iff.mp (hc.continuousAt
      (show Iio ε∈𝓝 ((fun s : T ↦ L*(dist s t)^β) t) by rw [ht]; exact Iio_mem_nhds hε))
    exact ⟨δ,hδ,fun s hs ↦ h hs⟩
  have hcont (f : T→ℝ) (hf : f∈A) : Continuous f := by
    apply continuous_iff_continuousAt.mpr
    intro t
    apply Metric.continuousAt_iff.mpr
    intro ε hε
    obtain ⟨δ,hδ,h⟩ := hmod t ε hε
    exact ⟨δ,hδ,fun s hs ↦ (hf.2 s t).trans_lt (h s hs)⟩
  let B : Set C(T,ℝ) := {f | f t₀=0 ∧ ∀ s t : T, dist (f s) (f t) ≤ L*(dist s t)^β}
  have he : ContinuousMap.toFun '' B=A := by
    ext f
    constructor
    · rintro ⟨g,hg,rfl⟩; exact hg
    · intro hf
      exact ⟨⟨f,hcont f hf⟩,hf,rfl⟩
  apply ArzelaAscoli.isCompact_of_equicontinuous B (he.symm ▸ hcompact)
  intro t
  apply Metric.equicontinuousAt_iff.mpr
  intro ε hε
  obtain ⟨δ,hδ,h⟩ := hmod t ε hε
  exact ⟨δ,hδ,fun s hs f ↦ by rw [dist_comm]; exact (f.property.2 s t).trans_lt (h s hs)⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform second-moment increments with power exceeding the covering
dimension imply tight laws of continuous, anchored processes. -/
theorem anchored_kolmogorov_tight (t₀ : T) (G : ℕ → Ω → C(T,ℝ))
    (hm : ∀ n, AEMeasurable (G n) P) (hzero : ∀ n w, G n w t₀=0)
    {c : ℝ≥0∞} (hc : c<∞) {d q : ℝ}
    (hcov : HasCoveringExponent (univ : Set T) c d)
    (hd : 0<d) (hq : d<q) (M : ℝ≥0)
    (hG : ∀ n, IsAEKolmogorovProcess (fun t w ↦ G n w t) P 2 q M) :
    IsTightMeasureSet (range (fun n ↦ P.map (G n))) := by
  let β : ℝ≥0 := ⟨(q-d)/4,by linarith⟩
  have hβ : 0<β := by exact_mod_cast (show 0<(q-d)/4 by linarith)
  have hβ' : (β:ℝ)<(q-d)/2 := by change (q-d)/4<(q-d)/2; linarith
  let C := (M:ℝ≥0∞)*constL c d 2 q β
  have hC : C<∞ := ENNReal.mul_lt_top ENNReal.coe_lt_top
    (constL_lt_top hc.ne hd (by norm_num) hq hβ')
  rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
  intro ε hε
  let e := min 1 ε
  have he : 0<e := lt_min one_pos hε
  have het : e≠∞ := ((min_le_left (1:ℝ≥0∞) ε).trans_lt (by norm_num)).ne
  let R := max 1 (C.toReal/e.toReal)
  have hR : 0<R := zero_lt_one.trans_le (le_max_left _ _)
  let K : Set C(T,ℝ) := {f | f t₀=0 ∧ ∀ s t : T, dist (f s) (f t)≤Real.sqrt R*(dist s t)^(β:ℝ)}
  have hK := holder_ball_compact t₀ (by exact_mod_cast hβ : (0:ℝ)<β) (Real.sqrt R)
  refine ⟨K,hK,?_⟩
  rintro μ ⟨n,rfl⟩
  obtain ⟨H,hH,hbound,hpair⟩ := Chaining.continuous_process_holder_power hcov hd hq hβ (hG n)
    (fun w ↦ (G n w).continuous)
  have hsub : (G n) ⁻¹' Kᶜ ⊆ {w | ENNReal.ofReal R≤H w} := by
    intro w hw
    by_contra hh
    have hlt : H w<ENNReal.ofReal R := not_le.mp hh
    have hfin : H w≠∞ := (hlt.trans ENNReal.ofReal_lt_top).ne
    apply hw
    refine ⟨hzero n w,fun s t ↦ ?_⟩
    have hp := (hpair w hfin s t).trans (mul_le_mul' hlt.le le_rfl)
    rw [edist_dist,edist_dist,ENNReal.rpow_ofNat,← ENNReal.ofReal_pow (dist_nonneg),
      ENNReal.ofReal_rpow_of_nonneg dist_nonneg (by positivity : 0≤(β:ℝ)*2),
      ← ENNReal.ofReal_mul hR.le] at hp
    have hs := (ENNReal.ofReal_le_ofReal_iff (by positivity)).mp hp
    have hp' : (dist (G n w s) (G n w t))^2≤(Real.sqrt R*(dist s t)^(β:ℝ))^2 := by
      rw [mul_pow,Real.sq_sqrt hR.le,← Real.rpow_mul_natCast (dist_nonneg)]
      norm_num
      exact hs
    exact le_of_sq_le_sq hp' (by positivity)
  rw [Measure.map_apply_of_aemeasurable (hm n) hK.isClosed.measurableSet.compl]
  refine (measure_mono hsub).trans ((meas_ge_le_lintegral_div hH (by positivity) ENNReal.ofReal_ne_top).trans ?_)
  refine (ENNReal.div_le_div hbound le_rfl).trans ?_
  have he' : 0<e.toReal := ENNReal.toReal_pos he.ne' het
  have hR' : C.toReal/e.toReal≤R := le_max_right _ _
  have hle : C≤e*ENNReal.ofReal R := by
    rw [← ENNReal.ofReal_toReal hC.ne,← ENNReal.ofReal_toReal het,
      ← ENNReal.ofReal_mul ENNReal.toReal_nonneg]
    apply ENNReal.ofReal_le_ofReal
    have hh := (div_le_iff₀ he').mp hR'
    linarith
  exact ((ENNReal.div_le_iff (by positivity) ENNReal.ofReal_ne_top).mpr hle).trans (min_le_right _ _)

end Asymptotics.RateupFunctionalLimit
end
