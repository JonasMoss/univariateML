module

public import Asymptotics.Inference.Variance
public import Asymptotics.Uniform.Coverage
public import Mathlib.Probability.CDF
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
public import Mathlib.Probability.Distributions.Gaussian.Real

set_option linter.style.header false

public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Inference
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Coverage of a continuous scalar inequality with an estimated auxiliary
quantity. The boundary must have zero limiting mass. -/
theorem inequality_coverage {E : Type*} [NormedAddCommGroup E]
    [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E]
    {X : ℕ → Ω → ℝ} {Y : ℕ → Ω → E} {c : E}
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hY : TendstoInMeasure P Y atTop (fun _ ↦ c))
    (hm : ∀ n, AEMeasurable (Y n) P)
    {f : ℝ × E → ℝ} (hf : Continuous f)
    (hzero : Q {x | f (x,c) = 0} = 0) :
    Tendsto (fun n ↦ P.real {ω | f (X n ω,Y n ω) ≤ 0}) atTop
      (𝓝 (Q.real {x | f (x,c) ≤ 0})) := by
  let g : ℝ → ℝ := fun x ↦ f (x,c)
  have hg : Measurable g := (hf.comp (by fun_prop)).measurable
  let R := Q.map g
  let : IsProbabilityMeasure R :=
    (Measure.isProbabilityMeasure_map_iff hg.aemeasurable).mpr inferInstance
  have hl := hX.continuous_comp_prodMk_of_tendstoInMeasure_const hf hY hm
  have hlim : TendstoInDistribution (fun n ω ↦ f (X n ω,Y n ω)) atTop id
      (fun _ ↦ P) R := by
    refine ⟨hl.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa only [Measure.map_id, R, g, id_eq] using hl.tendsto
  have hr : R (frontier (Iic (0:ℝ))) = 0 := by
    rw [frontier_Iic, Measure.map_apply hg (measurableSet_singleton _)]
    exact hzero
  have hc := Uniform.coverage_tendsto hlim measurableSet_Iic hr
  change Tendsto _ _ (𝓝 (R.real (Iic 0))) at hc
  change Tendsto _ _ (𝓝 ((Q.map g) (Iic 0)).toReal) at hc
  rw [Measure.map_apply hg measurableSet_Iic] at hc
  exact hc

/-- Moving two-sided interval in pivot coordinates. -/
theorem moving_interval {X l u : ℕ → Ω → ℝ} {a b : ℝ}
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hl : TendstoInMeasure P l atTop (fun _ ↦ a))
    (hu : TendstoInMeasure P u atTop (fun _ ↦ b))
    (hlm : ∀ n, AEMeasurable (l n) P) (hum : ∀ n, AEMeasurable (u n) P)
    (ha : Q {a} = 0) (hb : Q {b} = 0) :
    Tendsto (fun n ↦ P.real {ω | l n ω ≤ X n ω ∧ X n ω ≤ u n ω}) atTop
      (𝓝 (Q.real (Icc a b))) := by
  have hp : TendstoInMeasure P (fun n ω ↦ (l n ω,u n ω)) atTop (fun _ ↦ (a,b)) := by
    rw [tendstoInMeasure_iff_dist] at hl hu ⊢
    intro ε hε
    have ht := (hl ε hε).add (hu ε hε)
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using ht) (Eventually.of_forall fun _ ↦ bot_le) ?_
    refine Eventually.of_forall fun n ↦ (measure_mono (t := {ω | ε ≤ dist (l n ω) a} ∪
      {ω | ε ≤ dist (u n ω) b}) ?_).trans (measure_union_le _ _)
    intro ω hw
    simpa [Prod.dist_eq, le_max_iff] using hw
  let f : ℝ × (ℝ × ℝ) → ℝ := fun x ↦ max (x.2.1-x.1) (x.1-x.2.2)
  have hf : Continuous f := by unfold f; fun_prop
  have hz : Q {x | f (x,(a,b)) = 0} = 0 := by
    apply measure_mono_null (t := {a} ∪ {b}) _ (measure_union_null ha hb)
    intro x hx
    change max (a-x) (x-b) = 0 at hx
    rcases le_total (a-x) (x-b) with h|h
    · rw [max_eq_right h] at hx
      have : x = b := by linarith
      simp [this]
    · rw [max_eq_left h] at hx
      have : x = a := by linarith
      simp [this]
  have hh := inequality_coverage hX hp (fun n ↦ (hlm n).prodMk (hum n)) hf hz
  simpa [f, max_le_iff, sub_nonpos, Icc] using hh

/-- Upper moving cutoff. -/
theorem moving_upper {X u : ℕ → Ω → ℝ} {b : ℝ}
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hu : TendstoInMeasure P u atTop (fun _ ↦ b))
    (hum : ∀ n, AEMeasurable (u n) P) (hb : Q {b} = 0) :
    Tendsto (fun n ↦ P.real {ω | X n ω ≤ u n ω}) atTop
      (𝓝 (Q.real (Iic b))) := by
  have hh := inequality_coverage hX hu hum
    (f := fun x : ℝ × ℝ ↦ x.1-x.2) (by fun_prop)
    (by simpa [sub_eq_zero] using hb)
  simpa [sub_nonpos, Iic, Ici] using hh

/-- Lower moving cutoff. -/
theorem moving_lower {X l : ℕ → Ω → ℝ} {a : ℝ}
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hl : TendstoInMeasure P l atTop (fun _ ↦ a))
    (hlm : ∀ n, AEMeasurable (l n) P) (ha : Q {a} = 0) :
    Tendsto (fun n ↦ P.real {ω | l n ω ≤ X n ω}) atTop
      (𝓝 (Q.real (Ici a))) := by
  have hh := inequality_coverage hX hl hlm
    (f := fun x : ℝ × ℝ ↦ x.2-x.1) (by fun_prop)
    (by simpa [sub_eq_zero, eq_comm] using ha)
  simpa [sub_nonpos, Iic, Ici] using hh


/-- Standard-normal calibrated Wald interval, allowing arbitrary positive
deterministic rates (eventual positivity suffices). -/
theorem scalar_wald {G V : ℕ → Ω → ℝ} {g v : ℝ} {r : ℕ → ℝ}
    (hv : 0 < v) (hr : ∀ᶠ n in atTop, 0 < r n)
    (hG : TendstoInDistribution (fun n ω ↦ r n * (G n ω-g)) atTop id
      (fun _ ↦ P) (gaussianReal 0 v.toNNReal))
    (hV : TendstoInMeasure P V atTop (fun _ ↦ v))
    (hm : ∀ n, AEMeasurable (V n) P) {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |G n ω-g| ≤ z * Real.sqrt (V n ω) / r n}) atTop
      (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) := by
  let Q := gaussianReal 0 v.toNNReal
  let f : ℝ × ℝ → ℝ := fun x ↦ |x.1| - z * Real.sqrt x.2
  have hf : Continuous f := by unfold f; fun_prop
  have hs := Real.sqrt_pos.mpr hv
  let a : ℝ → ℝ := fun x ↦ x / Real.sqrt v
  have ha : Measurable a := by unfold a; fun_prop
  have hamap : Q.map a = gaussianReal 0 1 := by
    unfold Q a
    rw [gaussianReal_map_div_const, zero_div]
    congr 1
    apply NNReal.eq
    simp [NNReal.coe_div, Real.coe_toNNReal _ hv.le, Real.sq_sqrt hv.le, hv.ne']
  have hnull : Q {x | f (x,v) = 0} = 0 := by
    refine measure_mono_null (t := a ⁻¹' {-z,z}) ?_ ?_
    · intro x hx
      change |x| - z * Real.sqrt v = 0 at hx
      have hh : |a x| = z := by
        change |x / Real.sqrt v| = z
        rw [abs_div, abs_of_pos hs]
        exact (div_eq_iff hs.ne').mpr (by linarith)
      have hp := abs_eq_abs.mp (hh.trans (abs_of_nonneg hz).symm)
      simp [hp, or_comm]
    · rw [← Measure.map_apply ha (by simp), hamap]
      let := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
      exact Set.Countable.measure_zero (by simp) _
  have he : {x | f (x,v) ≤ 0} = a ⁻¹' Icc (-z) z := by
    ext x
    change |x| - z * Real.sqrt v ≤ 0 ↔ x / Real.sqrt v ∈ Icc (-z) z
    rw [mem_Icc, ← abs_le, abs_div, abs_of_pos hs, div_le_iff₀ hs]
    constructor <;> intro h <;> linarith
  have hh := inequality_coverage hG hV hm hf hnull
  rw [he, Measure.real, ← Measure.map_apply ha measurableSet_Icc, hamap] at hh
  refine hh.congr' (hr.mono fun n hn ↦ ?_)
  congr 1
  ext ω
  change |r n * (G n ω-g)| - z * Real.sqrt (V n ω) ≤ 0 ↔ |G n ω-g| ≤ z * Real.sqrt (V n ω) / r n
  rw [abs_mul, abs_of_pos hn, le_div_iff₀ hn]
  constructor <;> intro h <;> linarith


/-- Lower generalized inverse; levels used below are strictly between 0 and 1. -/
@[expose] noncomputable def quantile (Q : ProbabilityMeasure ℝ) (p : ℝ) : ℝ :=
  sInf {x : ℝ | p ≤ cdf (Q : Measure ℝ) x}

private theorem quantile_set (Q : ProbabilityMeasure ℝ) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) :
    Set.Nonempty {x : ℝ | p ≤ cdf (Q : Measure ℝ) x} ∧
      BddBelow {x : ℝ | p ≤ cdf (Q : Measure ℝ) x} := by
  obtain ⟨x,hx⟩ := ((tendsto_cdf_atTop (Q : Measure ℝ)).eventually
    (Ioi_mem_nhds hp1)).exists
  obtain ⟨y,hy⟩ := ((tendsto_cdf_atBot (Q : Measure ℝ)).eventually
    (Iio_mem_nhds hp)).exists
  refine ⟨⟨x,hx.le⟩, ⟨y,?_⟩⟩
  intro z hz
  by_contra! hh
  exact (not_le_of_gt hy) (hz.trans (monotone_cdf _ hh.le))

theorem quantile_le_iff (Q : ProbabilityMeasure ℝ) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) (x : ℝ) :
    quantile Q p ≤ x ↔ p ≤ cdf (Q : Measure ℝ) x := by
  obtain ⟨hne,hbd⟩ := quantile_set Q hp hp1
  constructor
  · intro h
    by_contra! hx
    have hright := ((cdf (Q : Measure ℝ)).right_continuous x).tendsto.eventually
      (Iio_mem_nhds hx)
    have hh : ∀ᶠ y in 𝓝[>] x, cdf (Q : Measure ℝ) y < p :=
      hright.filter_mono (nhdsWithin_mono _ Ioi_subset_Ici_self)
    obtain ⟨y,hy,hxy⟩ := (hh.and self_mem_nhdsWithin).exists
    have hy' : y ≤ quantile Q p := by
      apply le_csInf hne
      intro z hz
      by_contra! hzy
      exact (not_le_of_gt hy) (hz.trans (monotone_cdf _ hzy.le))
    exact (not_lt_of_ge (hy'.trans h)) hxy
  · exact csInf_le hbd

/-- Measurability only asks for measurable CDF evaluations, as for a
probability kernel. It does not assume continuity away from the truth. -/
theorem measurable_quantile {Θ : Type*} [MeasurableSpace Θ]
    {L : Θ → ProbabilityMeasure ℝ} (hL : ∀ x : ℝ,
      Measurable (fun t ↦ cdf (L t : Measure ℝ) x)) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) :
    Measurable (fun t ↦ quantile (L t) p) := by
  apply measurable_of_Iic
  intro x
  have he : (fun t ↦ quantile (L t) p) ⁻¹' Iic x =
      (fun t ↦ cdf (L t : Measure ℝ) x) ⁻¹' Ici p := by
    ext t
    exact quantile_le_iff (L t) hp hp1 x
  rw [he]
  exact (hL x) measurableSet_Ici

/-- Weak continuity at an atomless truth implies quantile continuity when
the CDF crosses the requested level strictly to the right of its inverse. -/
theorem quantile_continuousAt {Θ : Type*} [MetricSpace Θ]
    {L : Θ → ProbabilityMeasure ℝ} {t : Θ}
    (hL : ContinuousAt L t) (ha : ∀ x : ℝ, (L t : Measure ℝ) {x} = 0)
    {p : ℝ} (hp : 0 < p) (hp1 : p < 1)
    (hs : ∀ x > quantile (L t) p, p < cdf (L t : Measure ℝ) x) :
    ContinuousAt (fun u ↦ quantile (L u) p) t := by
  let q := quantile (L t) p
  have hc (x : ℝ) : Tendsto (fun u ↦ cdf (L u : Measure ℝ) x) (𝓝 t)
      (𝓝 (cdf (L t : Measure ℝ) x)) := by
    have h := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto'
      hL.tendsto (E := Iic x) (by rw [frontier_Iic]; exact ha x)
    simpa only [cdf_eq_real, Measure.real, Function.comp_def] using
      (ENNReal.continuousAt_toReal (measure_ne_top (L t : Measure ℝ) (Iic x))).tendsto.comp h
  rw [ContinuousAt, Metric.tendsto_nhds]
  intro ε hε
  have hleft : cdf (L t : Measure ℝ) (q-ε/2) < p := by
    by_contra! h
    have hh := (quantile_le_iff (L t) hp hp1 _).mpr h
    change q ≤ q-ε/2 at hh
    linarith
  have hright := hs (q+ε/2) (by change q < q+ε/2; linarith)
  filter_upwards [(hc _).eventually (Iio_mem_nhds hleft),
    (hc _).eventually (Ioi_mem_nhds hright)] with u hu hv
  have h1 : q-ε/2 < quantile (L u) p := by
    by_contra! h
    exact (not_le_of_gt hu) ((quantile_le_iff (L u) hp hp1 _).mp h)
  have h2 := (quantile_le_iff (L u) hp hp1 _).mpr hv.le
  change dist (quantile (L u) p) q < ε
  rw [Real.dist_eq, abs_lt]
  constructor <;> linarith

theorem cdf_quantile (Q : ProbabilityMeasure ℝ) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) (hc : Continuous (cdf (Q : Measure ℝ))) :
    cdf (Q : Measure ℝ) (quantile Q p) = p := by
  let q := quantile Q p
  have hge := (quantile_le_iff Q hp hp1 q).mp le_rfl
  apply le_antisymm _ hge
  by_contra! h
  have he : ∀ᶠ x in 𝓝[<] q, p < cdf (Q : Measure ℝ) x :=
    (hc.continuousAt.tendsto.eventually (Ioi_mem_nhds h)).filter_mono nhdsWithin_le_nhds
  obtain ⟨x,hx,hxq⟩ := (he.and self_mem_nhdsWithin).exists
  exact (not_le_of_gt hxq) ((quantile_le_iff Q hp hp1 x).mpr hx.le)


theorem quantile_masses (Q : ProbabilityMeasure ℝ) {p : ℝ}
    (hp : 0 < p) (hp1 : p < 1) (hc : Continuous (cdf (Q : Measure ℝ)))
    (ha : ∀ x : ℝ, (Q : Measure ℝ) {x} = 0) :
    (Q : Measure ℝ).real (Iic (quantile Q p)) = p ∧
    (Q : Measure ℝ).real (Ici (quantile Q p)) = 1-p := by
  let μ : Measure ℝ := Q
  let q := quantile Q p
  have h1 : μ.real (Iic q) = p := by
    rw [← cdf_eq_real, cdf_quantile Q hp hp1 hc]
  have h2 : μ.real (Iio q) = p := by
    have he := measureReal_union (μ := μ) (s₁ := Iio q) (s₂ := {q})
      (by rw [Set.disjoint_singleton_right]; simp) (measurableSet_singleton _)
    rw [Iio_union_right, h1] at he
    have hz : μ.real {q} = 0 := by simp [Measure.real, μ, ha q]
    rw [hz, add_zero] at he
    simpa only [Measure.real] using he.symm
  have he := measureReal_union (μ := μ) (s₁ := Iio q) (s₂ := Ici q)
    (by rw [← compl_Iio]; exact disjoint_compl_right) measurableSet_Ici
  rw [Iio_union_Ici, h2] at he
  simp [Measure.real] at he
  exact ⟨h1, by change (μ (Ici q)).toReal = 1-p; linarith⟩

/-- Pointwise central and one-sided plug-in coverage. The law map is a
measurable family (measurable CDF evaluations), weakly continuous at truth.
Strict crossing is needed at the two requested probabilities only. -/
theorem plugin_pivot_coverage {Θ : Type*} [MetricSpace Θ] [MeasurableSpace Θ]
    {t : Θ} {T : ℕ → Ω → Θ} {G : ℕ → Ω → ℝ} {g : ℝ}
    {r : ℕ → Θ → ℝ} {L : Θ → ProbabilityMeasure ℝ}
    (hT : TendstoInMeasure P T atTop (fun _ ↦ t))
    (hTm : ∀ n, Measurable (T n))
    (hGm : ∀ n, AEMeasurable (G n) P)
    (hr : ∀ᶠ n in atTop, ∀ u, 0 < r n u)
    (hrm : ∀ n, Measurable (r n))
    (hRatio : TendstoInMeasure P (fun n ω ↦ r n (T n ω) / r n t)
      atTop (fun _ ↦ 1))
    (hG : TendstoInDistribution (fun n ω ↦ r n t * (G n ω-g)) atTop id
      (fun _ ↦ P) (L t : Measure ℝ))
    (hL : ContinuousAt L t)
    (hLm : ∀ x : ℝ, Measurable (fun u ↦ cdf (L u : Measure ℝ) x))
    (hc : Continuous (cdf (L t : Measure ℝ)))
    (ha : ∀ x : ℝ, (L t : Measure ℝ) {x} = 0)
    {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2)
    (hs : ∀ x > quantile (L t) β, β < cdf (L t : Measure ℝ) x)
    (hs' : ∀ x > quantile (L t) (1-β), 1-β < cdf (L t : Measure ℝ) x) :
    Tendsto (fun n ↦ P.real {ω | G n ω - quantile (L (T n ω)) (1-β) / r n (T n ω) ≤ g ∧
      g ≤ G n ω - quantile (L (T n ω)) β / r n (T n ω)}) atTop (𝓝 (1-2*β)) ∧
    Tendsto (fun n ↦ P.real {ω | G n ω - quantile (L (T n ω)) (1-β) / r n (T n ω) ≤ g})
      atTop (𝓝 (1-β)) ∧
    Tendsto (fun n ↦ P.real {ω | g ≤ G n ω - quantile (L (T n ω)) β / r n (T n ω)})
      atTop (𝓝 (1-β)) := by
  let Q := L t
  let a := quantile Q β
  let b := quantile Q (1-β)
  let l n ω := quantile (L (T n ω)) β
  let u n ω := quantile (L (T n ω)) (1-β)
  have hβ1 : β < 1 := by linarith
  have hp : 0 < 1-β := by linarith
  have hp1 : 1-β < 1 := by linarith
  have hl := consistent_map hT (quantile_continuousAt hL ha hβ hβ1 hs)
  have hu := consistent_map hT (quantile_continuousAt hL ha hp hp1 hs')
  have hlm n : AEMeasurable (l n) P :=
    ((measurable_quantile hLm hβ hβ1).comp (hTm n)).aemeasurable
  have hum n : AEMeasurable (u n) P :=
    ((measurable_quantile hLm hp hp1).comp (hTm n)).aemeasurable
  have hX := hG.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := fun x : ℝ × ℝ ↦ x.1*x.2) (by fun_prop) hRatio
    (fun n ↦ (((hrm n).comp (hTm n)).div_const _).aemeasurable)
  have hZ : TendstoInDistribution (fun n ω ↦ r n (T n ω)*(G n ω-g)) atTop id
      (fun _ ↦ P) (Q : Measure ℝ) := by
    -- Only eventual positivity is necessary; use the ratio product as the pivot
    refine ⟨?_, aemeasurable_id, ?_⟩
    · intro n
      exact (((hrm n).comp (hTm n)).aemeasurable).mul ((hGm n).sub_const g)
    · have hh := hX.tendsto
      rw [show (fun ω : ℝ ↦ (id ω, (1:ℝ)).1*(id ω, (1:ℝ)).2) = id by funext x; simp] at hh
      refine hh.congr' (hr.mono fun n hn ↦ ?_)
      congr 1
      congr 1
      funext ω
      dsimp
      field_simp [(hn t).ne']
  have hMa := quantile_masses Q hβ hβ1 hc ha
  have hMb := quantile_masses Q hp hp1 hc ha
  have hab : a ≤ b := by
    apply (quantile_le_iff Q hβ hβ1 b).mpr
    rw [cdf_quantile Q hp hp1 hc]
    linarith
  have hI : (Q : Measure ℝ).real (Icc a b) = 1-2*β := by
    have hIo : (Q : Measure ℝ).real (Iio a) = β := by
      have he := measureReal_union (μ := (Q : Measure ℝ)) (s₁ := Iio a) (s₂ := Ici a)
        (by rw [← compl_Iio]; exact disjoint_compl_right) measurableSet_Ici
      rw [Iio_union_Ici, hMa.2] at he
      simp [Measure.real] at he
      change ((Q : Measure ℝ) (Iio a)).toReal = β
      linarith
    have he := measureReal_union (μ := (Q : Measure ℝ)) (s₁ := Iio a) (s₂ := Icc a b)
      (Set.disjoint_left.mpr fun x hx hy ↦ (not_lt_of_ge hy.1) hx) measurableSet_Icc
    rw [Iio_union_Icc_eq_Iic hab, hMb.1, hIo] at he
    linarith
  have ht := moving_interval hZ hl hu hlm hum (ha a) (ha b)
  have htU := moving_upper hZ hu hum (ha b)
  have htL := moving_lower hZ hl hlm (ha a)
  rw [hI] at ht
  rw [hMb.1] at htU
  rw [hMa.2] at htL
  refine ⟨ht.congr' ?_, htU.congr' ?_, htL.congr' ?_⟩
  · filter_upwards [hr] with n hn
    congr 1
    ext ω
    have hpos := hn (T n ω)
    change (l n ω ≤ r n (T n ω)*(G n ω-g) ∧ r n (T n ω)*(G n ω-g) ≤ u n ω) ↔
      (G n ω-u n ω/r n (T n ω) ≤ g ∧ g ≤ G n ω-l n ω/r n (T n ω))
    rw [mul_comm (r n (T n ω)) _, ← div_le_iff₀ hpos, ← le_div_iff₀ hpos]
    constructor <;> intro h <;> constructor <;> linarith [h.1,h.2]
  · filter_upwards [hr] with n hn
    congr 1
    ext ω
    change r n (T n ω)*(G n ω-g) ≤ u n ω ↔ G n ω-u n ω/r n (T n ω) ≤ g
    rw [mul_comm (r n (T n ω)) _, ← le_div_iff₀ (hn _)]
    constructor <;> intro h <;> linarith
  · filter_upwards [hr] with n hn
    congr 1
    ext ω
    change l n ω ≤ r n (T n ω)*(G n ω-g) ↔ g ≤ G n ω-l n ω/r n (T n ω)
    rw [mul_comm (r n (T n ω)) _, ← div_le_iff₀ (hn _)]
    constructor <;> intro h <;> linarith


/-- Tight random variables multiplied by deterministic o(1). -/
theorem tight_mul_small {X : ℕ → Ω → ℝ} {d : ℕ → ℝ}
    (hX : BoundedInProbability P X) (hd : Tendsto d atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ d n * X n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R,hR,hR'⟩ := hX η hη
  have hh : Tendsto (fun n ↦ ‖d n‖ * R) atTop (𝓝 0) := by
    simpa using hd.norm.mul_const R
  filter_upwards [hR',hh.eventually (Iio_mem_nhds hε)] with n hn hsmall
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ε ≤ ‖d n * X n ω - 0‖ at hw
  rw [sub_zero,norm_mul] at hw
  change R < ‖X n ω‖
  by_contra! h
  exact (not_lt_of_ge hw) ((mul_le_mul_of_nonneg_left h (norm_nonneg _)).trans_lt hsmall)

/-- Estimated exponent rates: root-n tightness suffices, including without
any asymptotic normality assumption on the shape estimator. -/
theorem exponent_rate_plugin {A : ℕ → Ω → ℝ} {α : ℝ}
    (hα : 0 < α)
    (hA : BoundedInProbability P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) * (A n ω-α))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ) ^ (A n ω)⁻¹ / (n:ℝ) ^ α⁻¹)
      atTop (fun _ ↦ 1) := by
  let X (n : ℕ) ω := Real.sqrt (n:ℝ) * (A n ω-α)
  have hs : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hlog : Tendsto (fun n : ℕ ↦ Real.log n / Real.sqrt (n:ℝ)) atTop (𝓝 0) := by
    have h := (isLittleO_log_rpow_atTop (r := 1/2) (by norm_num)).tendsto_div_nhds_zero
    simpa [Real.sqrt_eq_rpow, Function.comp_def] using h.comp tendsto_natCast_atTop_atTop
  have hcons : TendstoInMeasure P A atTop (fun _ ↦ α) := by
    have h := tight_mul_small hA (tendsto_inv_atTop_zero.comp hs)
    rw [tendstoInMeasure_iff_norm] at h ⊢
    intro ε hε
    apply (h ε hε).congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    congr 1
    ext ω
    have hn' : Real.sqrt (n:ℝ) ≠ 0 := (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)).ne'
    simp [hn']
  have hweighted : TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.log n*(A n ω-α)) atTop (fun _ ↦ 0) := by
    have h := tight_mul_small hA hlog
    rw [tendstoInMeasure_iff_norm] at h ⊢
    intro ε hε
    apply (h ε hε).congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    congr 1
    ext ω
    have hn' : Real.sqrt (n:ℝ) ≠ 0 := (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)).ne'
    simp [← mul_assoc, div_mul_cancel₀ _ hn']
  have hp : TendstoInMeasure P (fun (n : ℕ) ω ↦ (Real.log n*(A n ω-α), A n ω)) atTop
      (fun _ ↦ ((0:ℝ),α)) := by
    rw [tendstoInMeasure_iff_dist] at hweighted hcons ⊢
    intro ε hε
    have ht := (hweighted ε hε).add (hcons ε hε)
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using ht) (Eventually.of_forall fun _ ↦ bot_le) ?_
    refine Eventually.of_forall fun n ↦ (measure_mono (t := {ω | ε ≤ dist (Real.log n*(A n ω-α)) 0} ∪
      {ω | ε ≤ dist (A n ω) α}) ?_).trans (measure_union_le _ _)
    intro ω hw
    simpa [Prod.dist_eq, le_max_iff] using hw
  let f : ℝ × ℝ → ℝ := fun x ↦ Real.exp (-x.1 / (x.2*α))
  have hf : ContinuousAt f (0,α) := by
    unfold f
    apply Real.continuous_exp.continuousAt.comp
    apply ContinuousAt.div (by fun_prop) (by fun_prop)
    exact mul_ne_zero hα.ne' hα.ne'
  have h := consistent_map hp hf
  have hf0 : f (0,α) = 1 := by simp [f]
  rw [hf0, tendstoInMeasure_iff_dist] at h
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  rw [tendsto_order]
  refine ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le, ?_⟩
  intro η hη
  have ha := (tendstoInMeasure_iff_dist.mp hcons (α/2) (by positivity))
  have hsum := (h ε hε).add ha
  have hsum' : Tendsto (fun (n : ℕ) ↦ P {ω | ε ≤ dist (f (Real.log n*(A n ω-α),A n ω)) 1} +
      P {ω | α/2 ≤ dist (A n ω) α}) atTop (𝓝 0) := by simpa only [add_zero] using hsum
  filter_upwards [hsum'.eventually (Iio_mem_nhds hη),eventually_gt_atTop (0:ℕ)] with n hn hn0
  refine lt_of_le_of_lt ((measure_mono (t := {ω | ε ≤ dist (f (Real.log n*(A n ω-α),A n ω)) 1} ∪
      {ω | α/2 ≤ dist (A n ω) α}) ?_).trans (measure_union_le _ _)) hn
  intro ω hw
  by_cases hnear : α/2 ≤ dist (A n ω) α
  · exact Or.inr hnear
  · apply Or.inl
    have hpos : 0 < A n ω := by
      rw [Real.dist_eq, not_le, abs_lt] at hnear
      linarith [hnear.1]
    have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn0
    have he : (n:ℝ) ^ (A n ω)⁻¹ / (n:ℝ) ^ α⁻¹ =
        f (Real.log n*(A n ω-α),A n ω) := by
      rw [Real.rpow_def_of_pos hn',Real.rpow_def_of_pos hn', ← Real.exp_sub]
      unfold f
      congr 1
      field_simp
      ring
    simpa only [mem_ofPred_eq, he] using hw


/-- Continuous CDF follows from absence of singleton atoms. -/
theorem continuous_cdf_of_atomless (Q : ProbabilityMeasure ℝ)
    (ha : ∀ x : ℝ, (Q : Measure ℝ) {x} = 0) :
    Continuous (cdf (Q : Measure ℝ)) := by
  apply continuous_iff_continuousAt.mpr
  intro x
  let F := cdf (Q : Measure ℝ)
  have h : F.measure {x} = 0 := by rw [measure_cdf]; exact ha x
  rw [StieltjesFunction.measure_singleton, ENNReal.ofReal_eq_zero] at h
  have hle := F.mono.leftLim_le (x := x) (y := x) le_rfl
  apply (F.mono.continuousAt_iff_leftLim_eq_rightLim).mpr
  rw [F.rightLim_eq]
  linarith

/-- Conversely, a continuous CDF has no singleton mass. Thus the two
truth-law hypotheses in the coverage theorem are equivalent, not additional
analytic obligations. -/
theorem atomless_of_continuous_cdf (Q : ProbabilityMeasure ℝ)
    (hc : Continuous (cdf (Q : Measure ℝ))) (x : ℝ) :
    (Q : Measure ℝ) {x} = 0 := by
  let F := cdf (Q : Measure ℝ)
  have hleft : Function.leftLim F x = F x :=
    F.mono.continuousWithinAt_Iio_iff_leftLim_eq.mp hc.continuousAt.continuousWithinAt
  have h : F.measure {x} = 0 := by
    rw [StieltjesFunction.measure_singleton,hleft,sub_self,ENNReal.ofReal_zero]
  rw [measure_cdf] at h
  exact h

/-- The central normal interval has the nominal mass for a nonnegative
cutoff selected by its upper normal quantile. -/
theorem normal_cutoff {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    ∃ z : ℝ, 0 ≤ z ∧ (gaussianReal 0 1).real (Icc (-z) z) = 1-2*β := by
  let Q : ProbabilityMeasure ℝ := ⟨gaussianReal 0 1,inferInstance⟩
  let z := quantile Q (1-β)
  let := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
  have ha : ∀ x : ℝ, (Q : Measure ℝ) {x} = 0 := fun x ↦ by
    change (gaussianReal 0 1) {x} = 0
    exact measure_singleton x
  have h1 := quantile_masses Q (p := 1-β) (by linarith) (by linarith)
    (continuous_cdf_of_atomless Q ha) ha
  have hsym (x : ℝ) : (Q : Measure ℝ).real (Iic (-x)) = (Q : Measure ℝ).real (Ici x) := by
    have hmap : (Q : Measure ℝ).map (fun y : ℝ ↦ -y) = Q := by
      change (gaussianReal 0 1).map (fun y : ℝ ↦ -y) = gaussianReal 0 1
      rw [gaussianReal_map_neg,neg_zero]
    have he : (fun y : ℝ ↦ -y) ⁻¹' Iic (-x) = Ici x := by
      ext y
      simp
    calc
      (Q : Measure ℝ).real (Iic (-x)) = ((Q : Measure ℝ).map (fun y : ℝ ↦ -y)).real (Iic (-x)) := by rw [hmap]
      _ = _ := by rw [Measure.real,Measure.map_apply (by fun_prop) measurableSet_Iic,he]; rfl
  have h2 : (Q : Measure ℝ).real (Iic (-z)) = β := by
    rw [hsym,h1.2]
    ring
  have hz : 0 ≤ z := by
    by_contra! h
    have hh := measureReal_mono (μ := (Q : Measure ℝ)) (Iic_subset_Iic.mpr (show z ≤ -z by linarith))
    change (Q : Measure ℝ).real (Iic z) ≤ (Q : Measure ℝ).real (Iic (-z)) at hh
    rw [h1.1,h2] at hh
    linarith
  have hneg : (Q : Measure ℝ).real (Iio (-z)) = β := by
    have he := measureReal_union (μ := (Q : Measure ℝ)) (s₁ := Iio (-z)) (s₂ := {-z})
      (by rw [Set.disjoint_singleton_right]; simp) (measurableSet_singleton _)
    have hzero : (Q : Measure ℝ).real {-z} = 0 := by simp [Measure.real,ha]
    rw [Iio_union_right,h2,hzero,add_zero] at he
    exact he.symm
  refine ⟨z,hz,?_⟩
  have he := measureReal_union (μ := (Q : Measure ℝ)) (s₁ := Iio (-z)) (s₂ := Icc (-z) z)
    (Set.disjoint_left.mpr fun x hx hy ↦ (not_lt_of_ge hy.1) hx) measurableSet_Icc
  rw [Iio_union_Icc_eq_Iic (by linarith),h1.1,hneg] at he
  change (Q : Measure ℝ).real (Icc (-z) z) = _
  linarith


/-- Deterministic rates, including the ordinary and critical rates,
have no plug-in error once nonzero. -/
theorem deterministic_rate_ratio {r : ℕ → ℝ} (hr : ∀ᶠ n in atTop, r n ≠ 0) :
    TendstoInMeasure P (fun n _ ↦ r n / r n) atTop (fun _ ↦ 1) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  apply tendsto_const_nhds.congr'
  filter_upwards [hr] with n hn
  simp [div_self hn,hε.not_ge]

/-- Plug-in variance for a continuous positive variance map at the truth. -/
theorem scalar_plugin_wald {Θ : Type*} [MetricSpace Θ] [MeasurableSpace Θ]
    {T : ℕ → Ω → Θ} {t : Θ} {G : ℕ → Ω → ℝ} {g : ℝ}
    {r : ℕ → ℝ} {v : Θ → ℝ}
    (hT : TendstoInMeasure P T atTop (fun _ ↦ t)) (hTm : ∀ n, Measurable (T n))
    (hv : ContinuousAt v t) (hvm : Measurable v) (hvpos : 0 < v t)
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (hG : TendstoInDistribution (fun n ω ↦ r n*(G n ω-g)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (v t).toNNReal)) {z : ℝ} (hz : 0 ≤ z) :
    Tendsto (fun n ↦ P.real {ω | |G n ω-g| ≤ z*Real.sqrt (v (T n ω))/r n})
      atTop (𝓝 ((gaussianReal 0 1).real (Icc (-z) z))) :=
  scalar_wald hvpos hr hG (consistent_map hT hv)
    (fun n ↦ (hvm.comp (hTm n)).aemeasurable) hz


/-- Consistency from tightness under any diverging positive deterministic rate. -/
theorem consistent_of_tight_rate {X : ℕ → Ω → ℝ} {x : ℝ} {r : ℕ → ℝ}
    (hr : Tendsto r atTop atTop)
    (hX : BoundedInProbability P (fun n ω ↦ r n*(X n ω-x))) :
    Consistent P X x := by
  have h := tight_mul_small hX (tendsto_inv_atTop_zero.comp hr)
  rw [Consistent,tendstoInMeasure_iff_norm] at *
  intro ε hε
  refine (h ε hε).congr' ?_
  filter_upwards [hr.eventually (eventually_gt_atTop (0:ℝ))] with n hn
  congr 1
  ext ω
  simp [hn.ne']

theorem pair_consistent {X Y : ℕ → Ω → ℝ} {x y : ℝ}
    (hx : TendstoInMeasure P X atTop (fun _ ↦ x))
    (hy : TendstoInMeasure P Y atTop (fun _ ↦ y)) :
    TendstoInMeasure P (fun n ω ↦ (X n ω,Y n ω)) atTop (fun _ ↦ (x,y)) := by
  rw [tendstoInMeasure_iff_dist] at hx hy ⊢
  intro ε hε
  have ht := (hx ε hε).add (hy ε hε)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using ht) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t := {ω | ε ≤ dist (X n ω) x} ∪
    {ω | ε ≤ dist (Y n ω) y}) ?_).trans (measure_union_le _ _)
  intro ω hw
  simpa [Prod.dist_eq, le_max_iff] using hw

/-- Plug-in exponent and positive physical scale. -/
theorem scaled_exponent_rate_plugin {A S : ℕ → Ω → ℝ} {α c : ℝ}
    (hα : 0 < α) (hc : 0 < c)
    (hA : BoundedInProbability P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*(A n ω-α)))
    (hS : Consistent P S c) :
    TendstoInMeasure P
      (fun (n : ℕ) ω ↦ ((n:ℝ)^(A n ω)⁻¹ / S n ω) / ((n:ℝ)^α⁻¹ / c))
      atTop (fun _ ↦ 1) := by
  have h := pair_consistent (exponent_rate_plugin hα hA) hS
  let f : ℝ × ℝ → ℝ := fun p ↦ p.1 * (c/p.2)
  have hf : ContinuousAt f (1,c) := by
    unfold f
    exact continuous_fst.continuousAt.mul
      (continuousAt_const.div continuous_snd.continuousAt hc.ne')
  have h' := consistent_map h hf
  have he : f (1,c) = 1 := by simp [f,hc.ne']
  rw [he,tendstoInMeasure_iff_norm] at h'
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine (h' ε hε).congr (fun n ↦ ?_)
  congr 1
  ext ω
  simp only [mem_ofPred_eq, f, div_eq_mul_inv, mul_inv_rev, inv_inv]
  simp only [mul_assoc,mul_left_comm,mul_comm]


/-- Slutsky transfer for an estimated rate. No continuity of the limit law
as a function of parameters is needed for this step. -/
theorem estimated_rate_limit {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'}
    [IsProbabilityMeasure Q] {Z : Ω' → ℝ} {G R : ℕ → Ω → ℝ} {r : ℕ → ℝ} {g : ℝ}
    (hG : TendstoInDistribution (fun n ω ↦ r n*(G n ω-g)) atTop Z (fun _ ↦ P) Q)
    (hRatio : TendstoInMeasure P (fun n ω ↦ R n ω/r n) atTop (fun _ ↦ 1))
    (hr : ∀ᶠ n in atTop, r n ≠ 0)
    (hRm : ∀ n, AEMeasurable (R n) P) (hGm : ∀ n, AEMeasurable (G n) P) :
    TendstoInDistribution (fun n ω ↦ R n ω*(G n ω-g)) atTop Z (fun _ ↦ P) Q := by
  have hX := hG.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := fun x : ℝ × ℝ ↦ x.1*x.2) (by fun_prop) hRatio
    (fun n ↦ (hRm n).div_const _)
  refine ⟨fun n ↦ (hRm n).mul ((hGm n).sub_const g),hG.aemeasurable_limit,?_⟩
  have hh := hX.tendsto
  rw [show (fun ω : Ω' ↦ (Z ω,(1:ℝ)).1*(Z ω,(1:ℝ)).2) = Z by funext ω; simp] at hh
  refine hh.congr' (hr.mono fun n hn ↦ ?_)
  congr 1
  congr 1
  funext ω
  dsimp
  field_simp [hn]

end Asymptotics.Inference
end
