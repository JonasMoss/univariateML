module

public import Asymptotics.Inference.PoissonShapeContinuity
public import Asymptotics.Inference.PoissonSupport
public import Asymptotics.Inference.MixedPivotRate

set_option linter.style.header false
public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint

/-- Continuous strictly increasing CDF: the Poisson root has no atoms and
every open interval has positive mass. -/
theorem poissonRootLaw_strict_cdf {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    StrictMono (cdf (poissonRootLaw α : Measure ℝ)) := by
  intro x y hxy
  let Q := (poissonRootLaw α : Measure ℝ)
  have hpos : 0 < Q.real (Ioc x y) := by
    have h := poissonRootLaw_full_support hα hα2 hxy
    exact ENNReal.toReal_pos_iff.mpr ⟨h.trans_le (measure_mono Ioo_subset_Ioc_self),measure_lt_top _ _⟩
  have he := measureReal_union (μ := Q) (s₁ := Iic x) (s₂ := Ioc x y)
    (Set.disjoint_left.mpr fun z hz hz' ↦ not_lt_of_ge hz hz'.1) measurableSet_Ioc
  rw [Iic_union_Ioc_eq_Iic hxy.le] at he
  rw [cdf_eq_real,cdf_eq_real]
  change Q.real (Iic x) < Q.real (Iic y)
  linarith

/-- CDF evaluations are continuous in fractional shape, hence measurable. -/
theorem poissonRootLaw_cdf_shape_continuous (x : ℝ) :
    Continuous (fun t : FractionalShape ↦ cdf (poissonRootLaw (t:ℝ) : Measure ℝ) x) := by
  apply continuous_iff_continuousAt.mpr
  intro t
  have h := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto'
    (poissonRootLaw_continuous.continuousAt (x := t)).tendsto (E := Iic x)
    (by rw [frontier_Iic]; exact poissonRootLaw_atomless t.property.1 t.property.2 x)
  simpa only [ContinuousAt,cdf_eq_real,Measure.real,Function.comp_def] using
    (ENNReal.continuousAt_toReal (measure_ne_top (poissonRootLaw (t:ℝ) : Measure ℝ) (Iic x))).tendsto.comp h

/-- Total measurable extension for rare fits outside the fractional regime.
No assertion is made about inference at those other truths. -/
@[expose] noncomputable def shapeForPivot (a : ℝ) : FractionalShape :=
  if h : a ∈ Ioo (1:ℝ) 2 then ⟨a,h⟩ else ⟨3/2,by norm_num⟩

theorem shapeForPivot_eq {a : ℝ} (h1 : 1 < a) (h2 : a < 2) :
    shapeForPivot a = ⟨a,h1,h2⟩ := by simp [shapeForPivot,show a ∈ Ioo (1:ℝ) 2 from ⟨h1,h2⟩]

theorem measurable_shapeForPivot : Measurable shapeForPivot := by
  apply Measurable.subtype_mk (f := fun a : ℝ ↦ (shapeForPivot a : ℝ))
  have he : (fun a : ℝ ↦ (shapeForPivot a : ℝ)) = fun a ↦ if a ∈ Ioo (1:ℝ) 2 then a else 3/2 := by
    funext a
    unfold shapeForPivot
    split <;> simp_all
  rw [he]
  exact measurable_id.piecewise measurableSet_Ioo measurable_const

theorem continuousAt_shapeForPivot {a : ℝ} (h1 : 1 < a) (h2 : a < 2) :
    ContinuousAt shapeForPivot a := by
  rw [ContinuousAt,Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [Ioo_mem_nhds h1 h2,Metric.ball_mem_nhds a hε] with b hb hbe
  rw [shapeForPivot_eq h1 h2,shapeForPivot_eq hb.1 hb.2]
  exact hbe

/-- Positive extension of the physical scale. It agrees with the ordinary
formula whenever the fitted scale is positive. -/
@[expose] noncomputable def scaleForPivot (s : ℝ) : ℝ := if 0 < s then s else 1

theorem scaleForPivot_pos (s : ℝ) : 0 < scaleForPivot s := by unfold scaleForPivot; split <;> positivity

theorem measurable_scaleForPivot : Measurable scaleForPivot :=
  measurable_id.piecewise measurableSet_Ioi measurable_const

theorem continuousAt_scaleForPivot {s : ℝ} (hs : 0 < s) : ContinuousAt scaleForPivot s := by
  apply continuous_id.continuousAt.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hs] with t ht
  simp [scaleForPivot,show 0<t from ht]

@[expose] noncomputable def fractionalCritical (a p : ℝ) : ℝ :=
  Inference.quantile (poissonRootLaw (shapeForPivot a : ℝ)) p

@[expose] noncomputable def fractionalRate (n : ℕ) (a s : ℝ) : ℝ :=
  endpointScale a n / scaleForPivot s

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Generic fractional endpoint interval with estimated shape and physical
scale; all Poisson-root law regularity is discharged. -/
theorem fractional_plugin_coverage {A S G : ℕ → Ω → ℝ} {α c g : ℝ}
    (h1 : 1 < α) (h2 : α < 2) (hc : 0 < c)
    (hA : BoundedInProbability P (fun n ω ↦ Real.sqrt (n:ℝ)*(A n ω-α)))
    (hS : Consistent P S c)
    (hAm : ∀ n, Measurable (A n)) (hSm : ∀ n, Measurable (S n))
    (hGm : ∀ n, AEMeasurable (G n) P)
    (hG : TendstoInDistribution (fun n ω ↦ (endpointScale α n/c)*(G n ω-g))
      atTop id (fun _ ↦ P) (poissonRootLaw α : Measure ℝ))
    {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (S n ω) ≤ g ∧
      g ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (S n ω)}) atTop (𝓝 (1-2*β)) ∧
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (S n ω) ≤ g})
      atTop (𝓝 (1-β)) ∧
    Tendsto (fun n ↦ P.real {ω | g ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (S n ω)})
      atTop (𝓝 (1-β)) := by
  let L (p : ℝ × ℝ) := poissonRootLaw (shapeForPivot p.1 : ℝ)
  let r (n : ℕ) (p : ℝ × ℝ) := fractionalRate n p.1 p.2
  have he : L (α,c) = poissonRootLaw α := by simp [L,shapeForPivot_eq h1 h2]
  have hr : ∀ n, r n (α,c) = endpointScale α n/c := by simp [r,fractionalRate,scaleForPivot,hc]
  have hAc := Inference.consistent_of_tight_rate
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop) hA
  have hT := Inference.pair_consistent hAc hS
  have hSc := consistent_map hS (continuousAt_scaleForPivot hc)
  have hs : scaleForPivot c = c := by simp [scaleForPivot,hc]
  rw [hs] at hSc
  have hratio := Inference.scaled_exponent_rate_plugin (by linarith : 0 < α) hc hA hSc
  have hshape : ContinuousAt (fun p : ℝ × ℝ ↦ shapeForPivot p.1) (α,c) := by
    change ContinuousAt (shapeForPivot ∘ Prod.fst) (α,c)
    exact (continuousAt_shapeForPivot h1 h2).comp (continuous_fst.continuousAt (x := (α,c)))
  have hLp : ContinuousAt L (α,c) :=
    poissonRootLaw_continuous.continuousAt.comp hshape
  have hLm (x : ℝ) : Measurable (fun p : ℝ × ℝ ↦ cdf (L p : Measure ℝ) x) :=
    (poissonRootLaw_cdf_shape_continuous x).measurable.comp (measurable_shapeForPivot.comp measurable_fst)
  have hAtom : ∀ x : ℝ, (L (α,c) : Measure ℝ) {x} = 0 := by rw [he]; exact poissonRootLaw_atomless h1 h2
  have hCDF : Continuous (cdf (L (α,c) : Measure ℝ)) := by rw [he]; exact poissonRootLaw_continuous_cdf h1 h2
  have hstrict : StrictMono (cdf (L (α,c) : Measure ℝ)) := by rw [he]; exact poissonRootLaw_strict_cdf h1 h2
  have hq (p : ℝ) (hp : 0<p) (hp1 : p<1) (x : ℝ) (hx : Inference.quantile (L (α,c)) p < x) :
      p < cdf (L (α,c) : Measure ℝ) x := by
    rw [← Inference.cdf_quantile _ hp hp1 hCDF]
    exact hstrict hx
  apply Inference.plugin_pivot_coverage (T := fun n ω ↦ (A n ω,S n ω)) (t := (α,c))
    (L := L) (r := r) hT (fun n ↦ (hAm n).prodMk (hSm n)) hGm
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn p
    exact div_pos (Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _) (scaleForPivot_pos _)
  · intro n
    exact (measurable_const.pow measurable_fst.inv).div (measurable_scaleForPivot.comp measurable_snd)
  · simpa only [hr,r,fractionalRate,endpointScale,hs] using hratio
  · simpa only [hr,he] using hG
  · exact hLp
  · exact hLm
  · exact hCDF
  · exact hAtom
  · exact hβ
  · exact hβ2
  · exact hq β hβ (by linarith)
  · exact hq (1-β) (by linarith) (by linarith)


/-- Identify the marginal of a joint Poisson/bulk limit with the canonical
root law, so that the generic coverage theorem uses that law directly. -/
theorem poisson_marginal_limit {E : Type*} [MeasurableSpace E]
    {Q : Measure E} [IsProbabilityMeasure Q] {α : ℝ} {X : ℕ → Ω → ℝ}
    (h : let := poissonLaw_probability α
      TendstoInDistribution X atTop (fun z : PoissonSpace × E ↦ poissonRoot α z.1)
        (fun _ ↦ P) ((poissonLaw α).prod Q)) :
    TendstoInDistribution X atTop id (fun _ ↦ P) (poissonRootLaw α : Measure ℝ) := by
  let := poissonLaw_probability α
  have he : ((poissonLaw α).prod Q).map (fun z : PoissonSpace × E ↦ poissonRoot α z.1) =
      (poissonRootLaw α : Measure ℝ) := by
    change ((poissonLaw α).prod Q).map (poissonRoot α ∘ Prod.fst) = _
    rw [← Measure.map_map (measurable_poissonRoot α) measurable_fst,Measure.map_fst_prod,
      measure_univ,one_smul]
    rfl
  refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
  have hh := h.tendsto
  have eq : (⟨(poissonRootLaw α : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨((poissonLaw α).prod Q).map (fun z : PoissonSpace × E ↦ poissonRoot α z.1),
        (Measure.isProbabilityMeasure_map_iff h.aemeasurable_limit).mpr inferInstance⟩ :=
    Subtype.ext (by
      change (poissonRootLaw α : Measure ℝ).map id = _
      exact Measure.map_id.trans he.symm)
  rw [eq]
  exact hh

end Asymptotics.Endpoint

namespace Asymptotics.Endpoint.GPDJoint
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {α : ℝ}

/-- All-free GPD endpoint: central and one-sided fractional pivot coverage,
using the fitted endpoint distance and fitted shape in the rate. -/
theorem global_plugin_coverage {c : ℝ} (hc : 0 < c) (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    let G := endpointEstimate m
    let A := shapeEstimate m
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (G n ω) ≤ c ∧
      c ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (G n ω)}) atTop (𝓝 (1-2*β)) ∧
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (G n ω) ≤ c})
      atTop (𝓝 (1-β)) ∧
    Tendsto (fun n ↦ P.real {ω | c ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (G n ω)})
      atTop (𝓝 (1-β)) := by
  let := poissonLaw_probability α
  have h := global_joint_limit_scaled hc hα hα2 s m hm
  have hAt := boundedInProbability_of_limit (h.continuous_comp (g := Prod.snd) continuous_snd)
  have hCt := boundedInProbability_of_limit (h.continuous_comp (g := Prod.fst) continuous_fst)
  have hAc : BoundedInProbability P
      (fun n ω ↦ Real.sqrt (n:ℝ)*(shapeEstimate m n ω-α)) := by
    simpa only [Function.comp_def,Prod.snd,rootNError,smul_eq_mul] using hAt
  have hCc : Consistent P (endpointEstimate m) c := by
    apply Inference.consistent_of_tight_rate (endpointScale_tendsto_atTop (by linarith : 0 < α))
    exact hCt
  have hX := h.continuous_comp (g := fun z : ℝ × ℝ ↦ z.1/c) (continuous_fst.div_const _)
  have hl : TendstoInDistribution
      (fun n ω ↦ (endpointScale α n/c)*(endpointEstimate m n ω-c)) atTop
      (fun z : PoissonSpace × ℝ ↦ poissonRoot α z.1) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal)) := by
    apply hX.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun z ↦ ?_)
    · dsimp
      ring
    · change c*poissonRoot α z.1/c = _
      field_simp
  exact fractional_plugin_coverage hα hα2 hc hAc hCc
    (shapeEstimate_measurable m) (endpointEstimate_measurable m)
    (fun n ↦ (endpointEstimate_measurable m n).aemeasurable)
    (poisson_marginal_limit hl) hβ hβ2

end Asymptotics.Endpoint.GPDJoint

namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- All-free GEV endpoint: central and one-sided fractional pivot coverage
in the physical endpoint chart, with both rate factors estimated. -/
theorem global_plugin_coverage {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    let G n ω := (chart (m.estimate n ω)).1
    let S n ω := (chart (m.estimate n ω)).2.1
    let A n ω := (chart (m.estimate n ω)).2.2
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (S n ω) ≤ e0 ∧
      e0 ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (S n ω)}) atTop (𝓝 (1-2*β)) ∧
    Tendsto (fun n ↦ P.real {ω | G n ω-fractionalCritical (A n ω) (1-β)/fractionalRate n (A n ω) (S n ω) ≤ e0})
      atTop (𝓝 (1-β)) ∧
    Tendsto (fun n ↦ P.real {ω | e0 ≤ G n ω-fractionalCritical (A n ω) β/fractionalRate n (A n ω) (S n ω)})
      atTop (𝓝 (1-β)) := by
  let := poissonLaw_probability α
  let A n ω := (chart (m.estimate n ω)).2.2
  let S n ω := (chart (m.estimate n ω)).2.1
  let G n ω := (chart (m.estimate n ω)).1
  have h := rootN_chart_limit_at ha h1 h2 s m hm
  have hAt := boundedInProbability_of_limit (h.continuous_comp (g := fun q : Param ↦ q.2.2) (by fun_prop))
  have hSt := boundedInProbability_of_limit (h.continuous_comp (g := fun q : Param ↦ q.2.1) (by fun_prop))
  have hAc : BoundedInProbability P (fun n ω ↦ Real.sqrt (n:ℝ)*(A n ω-α)) := by
    convert hAt using 1
    funext n ω
    unfold Function.comp rootNError A
    dsimp only
    rcases chart (m.estimate n ω) with ⟨e,b,d⟩
    rfl
  have hSc : Consistent P S a := by
    apply Inference.consistent_of_tight_rate (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    convert hSt using 1
    funext n ω
    unfold Function.comp rootNError S
    dsimp only
    rcases chart (m.estimate n ω) with ⟨e,b,d⟩
    rfl
  have hX := (global_joint_limit_at ha h1 h2 s m hm).continuous_comp (g := Prod.fst) continuous_fst
  have hl : TendstoInDistribution (fun n ω ↦ (endpointScale α n/a)*(G n ω-e0)) atTop
      (fun z : PoissonSpace × Nuisance ↦ poissonRoot α z.1) (fun _ ↦ P)
      ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
    apply hX.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun z ↦ rfl)
    change Edge.scale (coefficient a α) α n * _ = _
    rw [scale_eq ha (by linarith : 0 < α)]
    rfl
  have hAm n : Measurable (A n) := by
    have hm' := m.measurable_estimate n
    unfold A chart
    fun_prop
  have hSm n : Measurable (S n) := by
    have hm' := m.measurable_estimate n
    unfold S chart
    fun_prop
  have hGm n : AEMeasurable (G n) P := by
    have hm' := m.measurable_estimate n
    unfold G chart
    exact (by fun_prop : Measurable _).aemeasurable
  exact fractional_plugin_coverage h1 h2 ha hAc hSc hAm hSm hGm (poisson_marginal_limit hl) hβ hβ2

end Asymptotics.Endpoint.GEV
end
