module

public import Asymptotics.Families.GenBetaEndpointGlobal
public import Asymptotics.Families.GenBetaEdge
public import Asymptotics.Edge.EndpointCurvature

set_option linter.style.header false

/-!
# Exact beta scale fit and its nonregular laws

Compute the scale by exponentiating the negative fitted threshold in
negative log data. The rule uses the observations and held shapes alone.
A deterministic likelihood identity gives strict global optimality and
scale equivariance. This lifts the unit-scale Poisson and critical
limits to arbitrary true scales.

## Deviations

The finite-sample result assumes a nonempty strictly positive sample and
a second shape greater than one. Limits are for the relative scale error.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.GenBetaEndpointGlobal

open GenBetaPowerLocal GenBetaMoving GenBetaEdge
local notation "V" => GenBetaPowerLocal.V
local notation "ll" => UnivariateML.Endpoint2GeneralizedBeta.logLik
/-- The physical experiment is the ordinary beta-power construction
with lower shape p₁, upper shape p₂ and power p₀. -/
theorem scaleLaw_beta {p : V} (hp : p ∈ positiveDomain) (t : ℝ) :
    scaleLaw t p =
      (betaMeasure (p 1) (p 2)).map (fun u ↦ exp (-t) * u ^ (p 0)⁻¹) := by
  rw [scaleLaw, ← NSBetaOneEdge.beta_pushforward hp, Measure.map_map (by fun_prop) (by fun_prop)]
  congr 1
  ext y
  simp only [Function.comp_apply, Real.rpow_def_of_pos (exp_pos _), log_exp, ← exp_add]
  congr 1
  field_simp [hp.1.ne']
  ring

noncomputable def fit {n : ℕ} (p : V) (x : Fin n → ℝ) :=
  exp (-thresholdFit p (fun i ↦ -log (x i)))

theorem fit_measurable {n : ℕ} (p : V) : Measurable (fit (n := n) p) := by
  have h : Measurable (NSBetaEdge.widthFit (n := n) (p 2) (p 1)) :=
    NSBetaEdge.widthFit_measurable _ _
  unfold fit thresholdFit
  fun_prop

theorem logLik_eq {n : ℕ} (p : V) (x : Fin n → ℝ) {b : ℝ} (hb : 0 < b)
    (hx : ∀ i, x i ∈ Ioo 0 b) :
    ll x b (p 1) (p 2) (p 0) =
      (∑ i, log (density (-log b) p (-log (x i)))) - ∑ i, log (x i) := by
  rw [EndpointCurvature.beta_eq x hb hx]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  have hi := hx i
  have hl := neg_lt_neg (log_lt_log hi.1 hi.2)
  rw [density_eq_kernel hl, log_exp, EndpointCurvature.beta, logKernel,
    show -log (x i) - -log b = log b - log (x i) by ring]
  ring

theorem fit_strict_max {n : ℕ} (hn : 0 < n) {p : V} (hp : p ∈ positiveDomain)
    (ha : 1 < p 2) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    (∀ i, x i < fit p x) ∧
      ∀ b, (∀ i, x i < b) → b ≠ fit p x →
        ll x b (p 1) (p 2) (p 0) < ll x (fit p x) (p 1) (p 2) (p 0) := by
  let z (i : Fin n) := -log (x i)
  obtain ⟨hs,hm⟩ := thresholdFit_max hn hp ha z
  have hfit : ∀ i, x i < fit p x := by
    intro i
    have h : thresholdFit p z < -log (x i) := hs i
    exact (log_lt_iff_lt_exp (hx i)).mp (by change log (x i) < -thresholdFit p z; linarith)
  refine ⟨hfit, ?_⟩
  intro b hb hne
  have hb' : 0 < b := (hx ⟨0,hn⟩).trans (hb _)
  have hfit' : 0 < fit p x := exp_pos _
  have ht : -log b ≠ thresholdFit p z := by
    intro h
    apply hne
    change b = exp (-thresholdFit p z)
    rw [← h, neg_neg, exp_log hb']
  rw [logLik_eq p x hb' (fun i ↦ ⟨hx i,hb i⟩),
    logLik_eq p x hfit' (fun i ↦ ⟨hx i,hfit i⟩),
    show -log (fit p x) = thresholdFit p z by simp [fit, z]]
  exact sub_lt_sub_right (hm _ (fun i ↦ neg_lt_neg (log_lt_log (hx i) (hb i))) ht) _

theorem threshold_translate {n : ℕ} (hn : 0 < n) {p : V} (hp : p ∈ positiveDomain)
    (ha : 1 < p 2) (t : ℝ) (z : Fin n → ℝ) :
    thresholdFit p (fun i ↦ t + z i) = t + thresholdFit p z := by
  let w (i : Fin n) := t + z i
  let a := thresholdFit p w
  let b := thresholdFit p z
  obtain ⟨h₁,h₂⟩ := thresholdFit_max hn hp ha w
  obtain ⟨h₃,h₄⟩ := thresholdFit_max hn hp ha z
  have he (u : ℝ) : (∑ i, log (density (t + u) p (w i))) =
      ∑ i, log (density u p (z i)) := by
    simp only [density, w, add_lt_add_iff_left, add_sub_add_left_eq_sub]
  change a = t + b
  by_contra hne
  have h5 := h₂ (t + b) (fun i ↦ add_lt_add_right (h₃ i) t) (Ne.symm hne)
  have h6 := h₄ (a - t) (fun i ↦ by
    have h : a < t + z i := h₁ i
    linarith) (by change a - t ≠ b; intro; apply hne; linarith)
  have hd := he (a - t)
  rw [add_sub_cancel] at hd
  rw [he b] at h5
  exact h5.not_ge (hd.le.trans h6.le)

theorem fit_ratio {n : ℕ} (hn : 0 < n) {p : V} (hp : p ∈ positiveDomain)
    (ha : 1 < p 2) (t : ℝ) (z : Fin n → ℝ) :
    fit p (fun i ↦ exp (-(t + z i))) / exp (-t) = exp (-thresholdFit p z) := by
  simp only [fit, log_exp, neg_neg]
  rw [threshold_translate hn hp ha, ← exp_sub]
  congr 1
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem relative_agreement {p : V} (hp : p ∈ positiveDomain) (ha : 1 < p 2)
    (t : ℝ) (s : IIDSample P (scaleLaw t p)) :
    ∃ v : IIDSample P (physicalLaw 0 p), ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n →
      fit p (fun i : Fin n ↦ s.obs i ω) / exp (-t) = scaleRatio hp v n ω := by
  have hf : Measurable (fun z : ℝ ↦ exp (-(t + z))) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ -log x - t) := by fun_prop
  have he : scaleLaw t p = (physicalLaw 0 p).map (fun z ↦ exp (-(t + z))) := by
    rw [scaleLaw, physicalLaw_map, Measure.map_map hf (by fun_prop)]
    simp only [Function.comp_def, zero_add]
  obtain ⟨v,hv⟩ := IIDSample.lift_map hf hg (by intro z; simp) he s
  refine ⟨v, ?_⟩
  filter_upwards [hv] with ω hw
  intro n hn
  rw [scaleRatio_eq_thresholdFit hp ha v hn]
  simpa only [hw] using fit_ratio hn hp ha t (fun i : Fin n ↦ v.obs i ω)

variable [IsProbabilityMeasure P]

theorem relative_limit {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'}
    [IsProbabilityMeasure Q] {Z : Ω' → ℝ} {r : ℕ → ℝ}
    {p : V} (hp : p ∈ positiveDomain) (ha : 1 < p 2)
    (t : ℝ) (s : IIDSample P (scaleLaw t p))
    (h : ∀ v : IIDSample P (physicalLaw 0 p), TendstoInDistribution
      (fun n ω ↦ r n * (scaleRatio hp v n ω - 1)) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution
      (fun n ω ↦ r n * (fit p (fun i : Fin n ↦ s.obs i ω) / exp (-t) - 1))
      atTop Z (fun _ ↦ P) Q := by
  obtain ⟨v,hv⟩ := relative_agreement hp ha t s
  have hm (n : ℕ) : AEMeasurable
      (fun ω ↦ r n * (fit p (fun i : Fin n ↦ s.obs i ω) / exp (-t) - 1)) P := by
    have hf := (fit_measurable (n := n) p).comp_aemeasurable
      (AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable)
    exact (((hf.div_const _).sub_const _).const_mul _)
  refine ⟨hm, (h v).aemeasurable_limit, (h v).tendsto.congr' ?_⟩
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine Subtype.ext (Measure.map_congr ?_)
  filter_upwards [hv] with ω hw
  simp only [hw n hn]

theorem fractional_global {p : V} (hp : p ∈ positiveDomain)
    (ha : 1 < p 2) (hb : p 2 < 2) (t : ℝ) (s : IIDSample P (scaleLaw t p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    TendstoInDistribution (fun n ω ↦
      Edge.scale (NSBetaEdge.coefficient (p 2) (p 1) / p 2) (p 2) n *
        (fit p (fun i : Fin n ↦ s.obs i ω) / exp (-t) - 1)) atTop
      (fun ω ↦ (p 0)⁻¹ * Endpoint.poissonRoot (p 2) ω) (fun _ ↦ P)
      (Endpoint.poissonLaw (p 2)) := by
  let := Endpoint.poissonLaw_probability (p 2)
  exact relative_limit hp ha t s (r := Edge.scale
    (NSBetaEdge.coefficient (p 2) (p 1) / p 2) (p 2)) (reported_fractional hp ha hb)

theorem critical_global {p : V} (hp : p ∈ positiveDomain)
    (ha : p 2 = 2) (t : ℝ) (s : IIDSample P (scaleLaw t p)) :
    TendstoInDistribution (fun n ω ↦ Endpoint.criticalRate n *
        (fit p (fun i : Fin n ↦ s.obs i ω) / exp (-t) - 1)) atTop
      (fun z ↦ (p 0)⁻¹ * z) (fun _ ↦ P)
      (gaussianReal 0 ((NSBetaEdge.coefficient 2 (p 1) / 2)⁻¹).toNNReal) :=
  relative_limit hp (by linarith) t s (r := Endpoint.criticalRate) (reported_critical hp ha)

/-- A physical estimate may fail to maximize on an exceptional event
of probability tending to zero. The feasible scales exceed every datum. -/
def Wins {t : ℝ} {p : V} (s : IIDSample P (scaleLaw t p))
    (m : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, s.obs i ω < m.estimate n ω) ∧
    IsMaxOn (fun b ↦ ll (fun i : Fin n ↦ s.obs i ω) b (p 1) (p 2) (p 0))
      {b | ∀ i : Fin n, s.obs i ω < b} (m.estimate n ω))}) atTop (𝓝 0)

/-- Transfer either nonregular law to every global scale estimator. -/
theorem transfer {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'}
    [IsProbabilityMeasure Q] {Z : Ω' → ℝ} {r : ℕ → ℝ}
    {p : V} (hp : p ∈ positiveDomain) (ha : 1 < p 2)
    (t : ℝ) (s : IIDSample P (scaleLaw t p)) (m : EstimatorSequence Ω ℝ)
    (hm : Wins s m)
    (hl : TendstoInDistribution
      (fun n ω ↦ r n * (fit p (fun i : Fin n ↦ s.obs i ω) / exp (-t) - 1))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n ω ↦ r n * (m.estimate n ω / exp (-t) - 1))
      atTop Z (fun _ ↦ P) Q := by
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply ae_of_ae_map (s.law i).aemeasurable
    rw [(s.law i).map_eq, scaleLaw]
    rw [ae_map_iff (by fun_prop) (show MeasurableSet {x : ℝ | 0 < x} from measurableSet_Ioi)]
    exact ae_of_all _ fun _ ↦ exp_pos _
  have he : Tendsto (fun n ↦ P {ω |
      fit p (fun i : Fin n ↦ s.obs i ω) ≠ m.estimate n ω}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop 0] with n hn
    apply measure_mono_ae
    filter_upwards [hpos] with ω hw
    have hf := fit_strict_max hn hp ha (fun i : Fin n ↦ s.obs i ω) (fun i ↦ hw i)
    exact fun h hmax ↦ (hf.2 _ hmax.1 (Ne.symm h)).not_ge (hmax.2 hf.1)
  apply OneSidedCurvature.transfer he (fun n _ b ↦ r n * (b / exp (-t) - 1)) hl
  intro n
  exact ((((m.measurable_estimate n).div_const _).sub_const _).const_mul _).aemeasurable

end Asymptotics.GenBetaEndpointGlobal
end
