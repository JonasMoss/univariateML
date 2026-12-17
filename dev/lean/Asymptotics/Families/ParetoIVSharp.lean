module

public import Asymptotics.Families.InverseBurrPowerSupport
public import UnivariateML.Family.ShapeFacesParetoIV
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.Analytic.IsolatedZeros
import all Asymptotics.Threshold.ParetoPower
import Mathlib.Probability.Moments.ComplexMGF

set_option linter.style.header false

/-! # Pareto IV at the sharp face with held threshold and scale

Both held-scale sharp traces share the shifted Pareto law. The average
log likelihood has its sharp supremum at the reciprocal mean log ratio,
strictly above every finite fit. The same log ratios give an exact
gamma pivot and an asymptotically normal relative exponent.

## Deviations

These statements use exact observations at known threshold and scale.
They concern the surviving exponent on the sharp face. The problem
with a fitted scale has additional competing likelihoods.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.ParetoIVSharp
open UnivariateML Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {μ s a : ℝ}

noncomputable def law (μ s a : ℝ) : Measure ℝ :=
  (paretoLaw a s).map (fun x ↦ μ + x)

noncomputable def excess (sample : IIDSample P (law μ s a)) :
    IIDSample P (paretoLaw a s) where
  obs i ω := sample.obs i ω - μ
  independent := sample.independent.comp (fun _ x ↦ x - μ) (by intro; fun_prop)
  law i := by
    have h : HasLaw (fun x ↦ x - μ) (paretoLaw a s) (law μ s a) := by
      refine ⟨by fun_prop, ?_⟩
      rw [law, Measure.map_map (by fun_prop) (by fun_prop)]
      simp [Function.comp_def]
    exact h.comp (sample.law i)

noncomputable def logs (hs : 0 < s) (sample : IIDSample P (law μ s a)) :
    IIDSample P (expMeasure a) :=
  paretoLogs hs (excess sample)

theorem logs_obs (hs : 0 < s) (sample : IIDSample P (law μ s a)) (i : ℕ) (ω : Ω) :
    (logs hs sample).obs i ω = log ((sample.obs i ω - μ) / s) := by rfl

noncomputable def rate (hs : 0 < s) (sample : IIDSample P (law μ s a)) (n : ℕ) (ω : Ω) :=
  (empiricalMean (logs hs sample) id n ω)⁻¹

theorem strict_support (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a)) :
    ∀ᵐ ω ∂P, ∀ i, s < sample.obs i ω - μ := by
  let := isProbabilityMeasure_expMeasure ha
  have hzero : (expMeasure a) (Iic (0 : ℝ)) = 0 := by
    rw [← ofReal_cdf]
    simp [cdf_expMeasure_eq ha]
  have hy : ∀ᵐ y ∂expMeasure a, 0 < y := by
    rw [ae_iff]
    simpa only [not_lt, ← Set.Iic_def] using hzero
  rw [ae_all_iff]
  intro i
  change ∀ᵐ ω ∂P, s < (excess sample).obs i ω
  apply (((excess sample).law i).ae_iff (by fun_prop)).mpr
  unfold paretoLaw
  rw [ae_map_iff (by fun_prop) measurableSet_Ioi]
  filter_upwards [hy] with y hy
  simpa using mul_lt_mul_of_pos_left (Real.one_lt_exp_iff.mpr hy) hs

/-- The shape pair is ordered as (power, tail shape). The sharp face
wins strictly for every positive sample size, with no endpoint ties. -/
theorem pareto_face_exact (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n →
      let x : Fin n → ℝ := fun i ↦ sample.obs i ω
      let z := BurrHeld.logRatios (ShapeFacesParetoIV.excess x μ) s
      let value := log (rate hs sample n ω) - 1 - BurrHeld.avg (fun i ↦ log (x i - μ))
      let L := fun q : ℝ × ℝ ↦ ShapeFacesParetoIV.logLik x μ q.2 q.1 s / n
      IsLUB (L '' BurrHeld.shapeDomain) value ∧
      (∀ q ∈ BurrHeld.shapeDomain, L q < value) ∧
      BurrHeld.avg z = empiricalMean (logs hs sample) id n ω ∧
      0 < rate hs sample n ω ∧ BurrHeld.zeroCount z = 0 := by
  filter_upwards [strict_support hs ha sample,
    BurrParetoSupport.pareto_face_exact hs ha (excess sample)] with ω hw he
  intro n hn
  let x : Fin n → ℝ := fun i ↦ sample.obs i ω
  let z := BurrHeld.logRatios (ShapeFacesParetoIV.excess x μ) s
  have hz (i : Fin n) : 0 < z i := log_pos ((one_lt_div hs).mpr (hw i))
  have hzero : BurrHeld.zeroCount z = 0 := by
    simp [BurrHeld.zeroCount, fun i ↦ (hz i).ne']
  have hmean : BurrHeld.avg z = empiricalMean (logs hs sample) id n ω := (he n hn).2.2
  have hpos : 0 < BurrHeld.avg z :=
    div_pos (Finset.sum_pos (fun i _ ↦ hz i) ⟨⟨0, hn⟩, Finset.mem_univ _⟩) (by positivity)
  have hwin := ShapeFacesParetoIV.held_scale_face hn (x := x) (μ := μ)
    (fun i ↦ sub_pos.mp (hs.trans (hw i))) hs (fun i ↦ (hw i).le) ⟨⟨0, hn⟩, hw _⟩
  have hv : BurrHeld.paretoValue z + (-BurrHeld.avg (fun i ↦ log (x i - μ))) =
      log (rate hs sample n ω) - 1 - BurrHeld.avg (fun i ↦ log (x i - μ)) := by
    rw [BurrHeld.paretoValue, hzero, rate, ← hmean, log_inv]
    push_cast
    ring
  refine ⟨?_, ?_, hmean, inv_pos.mpr (hmean ▸ hpos), hzero⟩
  · rw [← hv]
    exact hwin.1
  · rw [← hv]
    exact hwin.2

variable [IsProbabilityMeasure P]

theorem pareto_face_exponent_limit (hs : 0 < s) (ha : 0 < a)
    (sample : IIDSample P (law μ s a)) :
    TendstoInDistribution (rootNError (rate hs sample) a) atTop id
      (fun _ ↦ P) (gaussianReal 0 (a ^ 2).toNNReal) :=
  BurrParetoSupport.pareto_face_exponent_limit hs ha (excess sample)

/-- The unit-rate gamma MGF suffices on the open half-plane of convergence. -/
private theorem gamma_mgf {n : ℕ} (hn : 0 < n) {t : ℝ} (ht : t < 1) :
    mgf id (gammaMeasure n 1) t = Real.exp (-(n : ℝ) * log (1 - t)) := by
  have h : (n : ℝ) > 0 := by positivity
  have he := (Asymptotics.Gamma.gamma_exponential_tilt (p := (n, 1)) (h := (0, -1))
    (t := t) ⟨h, one_pos⟩ (by
      constructor <;> simp <;> linarith)).2
  simp only [Asymptotics.Gamma.directionStatistic, zero_mul, neg_one_mul,
    sub_neg_eq_add, zero_add, Asymptotics.Gamma.logPartition, Prod.fst_add, Prod.snd_add,
    Prod.smul_fst, Prod.smul_snd, smul_eq_mul, mul_zero, add_zero, log_one, sub_zero,
    mul_neg, mul_one, ← sub_eq_add_neg] at he
  refine he.trans ?_
  congr 1
  ring

/-- Local equality of MGFs determines a real law. Positivity near zero
ensures that the reference MGF represents a finite integral there. -/
theorem hasLaw_of_mgf_eq {X : Ω → ℝ} {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hm : AEMeasurable X P) (he : mgf X P =ᶠ[𝓝 0] mgf id Q)
    (hp : ∀ᶠ t in 𝓝 0, 0 < mgf id Q t) : HasLaw X Q P := by
  obtain ⟨l, r, ⟨hl, hr⟩, hi⟩ := mem_nhds_iff_exists_Ioo_subset.mp (he.and hp)
  let D := {z : ℂ | z.re ∈ Ioo l r}
  have hX : AnalyticOnNhd ℂ (complexMGF X P) D := by
    refine analyticOnNhd_complexMGF.mono fun z hz ↦ mem_interior_iff_mem_nhds.mpr ?_
    exact mem_of_superset (isOpen_Ioo.mem_nhds (show z.re ∈ Ioo l r from hz)) fun t ht ↦
      mgf_pos_iff.mp (((hi ht).1).symm ▸ (hi ht).2)
  have hY : AnalyticOnNhd ℂ (complexMGF id Q) D := by
    refine analyticOnNhd_complexMGF.mono fun z hz ↦ mem_interior_iff_mem_nhds.mpr ?_
    exact mem_of_superset (isOpen_Ioo.mem_nhds (show z.re ∈ Ioo l r from hz)) fun t ht ↦
      mgf_pos_iff.mp (hi ht).2
  have hf : ∃ᶠ z in 𝓝[≠] (0 : ℂ), complexMGF X P z = complexMGF id Q z := by
    have hr : ∃ᶠ (t : ℝ) in 𝓝[≠] (0 : ℝ), complexMGF X P t = complexMGF id Q t := by
      apply Eventually.frequently
      filter_upwards [mem_nhdsWithin_of_mem_nhds he] with t ht
      rw [complexMGF_ofReal, complexMGF_ofReal, ht]
    rw [frequently_iff_seq_forall] at hr ⊢
    obtain ⟨xs, hxs, hx⟩ := hr
    refine ⟨fun j ↦ xs j, ?_, hx⟩
    rw [tendsto_nhdsWithin_iff] at hxs ⊢
    exact ⟨by simpa [Function.comp_def] using
      Complex.continuous_ofReal.continuousAt.tendsto.comp hxs.1,
      by simpa using hxs.2⟩
  have hc := AnalyticOnNhd.eqOn_of_preconnected_of_frequently_eq hX hY
    ((convex_Ioo (𝕜 := ℝ) l r).linear_preimage Complex.reLm).isPreconnected
    (by simp [D, hl, hr] : (0 : ℂ) ∈ D) hf
  refine ⟨hm, Measure.ext_of_charFun (funext fun t ↦ ?_)⟩
  rw [← complexMGF_mul_I hm, ← complexMGF_id_mul_I]
  exact hc (by simp [D, hl, hr])

private noncomputable def standardized (ha : 0 < a) (y : IIDSample P (expMeasure a)) :
    IIDSample P (expMeasure 1) where
  obs i ω := a * y.obs i ω
  independent := y.independent.comp (fun _ x ↦ a * x) (by intro; fun_prop)
  law i := by
    have h : HasLaw (fun x ↦ a * x) (expMeasure 1) (expMeasure a) := by
      let := isProbabilityMeasure_expMeasure ha
      let := isProbabilityMeasure_expMeasure (one_pos : 0 < (1 : ℝ))
      refine ⟨by fun_prop, Measure.ext_of_Iic _ _ fun t ↦ ?_⟩
      rw [Measure.map_apply (by fun_prop) measurableSet_Iic,
        show (fun x ↦ a * x) ⁻¹' Iic t = Iic (t / a) by ext; simp [le_div_iff₀ ha, mul_comm],
        ← ofReal_cdf, ← ofReal_cdf, cdf_expMeasure_eq ha, cdf_expMeasure_eq one_pos]
      simp [le_div_iff₀ ha, show a * (t / a) = t by field_simp]
    exact h.comp (y.law i)

/-- Exact Erlang law for a sum of independent standard exponential observations. -/
theorem standard_sum (sample : IIDSample P (expMeasure 1)) {n : ℕ} (hn : 0 < n) :
    HasLaw (∑ i ∈ Finset.range n, sample.obs i) (gammaMeasure n 1) P := by
  let := isProbabilityMeasure_gammaMeasure (by positivity : (0 : ℝ) < n) one_pos
  have hm (i) := (sample.law i).aemeasurable
  refine hasLaw_of_mgf_eq (Finset.aemeasurable_sum _ fun i _ ↦ hm i) ?_ ?_
  · filter_upwards [gt_mem_nhds (zero_lt_one : (0 : ℝ) < 1)] with t ht
    have h (i : ℕ) : mgf (sample.obs i) P t = Real.exp (-log (1 - t)) := by
      rw [← mgf_id_map (hm i), (sample.law i).map_eq]
      simpa [expMeasure] using gamma_mgf (n := 1) one_pos ht
    rw [sample.independent.mgf_sum₀ hm, gamma_mgf hn ht]
    simp [h, ← Real.exp_nat_mul]
  · filter_upwards [gt_mem_nhds (zero_lt_one : (0 : ℝ) < 1)] with t ht
    rw [gamma_mgf hn ht]
    exact Real.exp_pos _

/-- The exact gamma pivot for the sharp Pareto exponent. -/
theorem gamma_pivot (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a))
    {n : ℕ} (hn : 0 < n) :
    HasLaw (fun ω ↦ n * a / rate hs sample n ω) (gammaMeasure n 1) P := by
  have h : (fun ω ↦ n * a / rate hs sample n ω) =
      ∑ i ∈ Finset.range n, (standardized ha (logs hs sample)).obs i := by
    ext ω
    simp only [rate, empiricalMean, smul_eq_mul, id_eq, div_inv_eq_mul, Finset.sum_apply,
      standardized, ← Finset.mul_sum]
    field_simp
  rw [h]
  exact standard_sum _ hn

/-- Standard normal limit for the relative error in the surviving exponent. -/
theorem relative_limit (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ √(n : ℝ) * (rate hs sample n ω / a - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  have h := fixed_exponential_rate_limit one_pos (standardized ha (logs hs sample))
  simp only [one_pow, Real.toNNReal_one] at h
  refine h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [rootNError, rate, empiricalMean, standardized, smul_eq_mul, id_eq,
    ← Finset.mul_sum, mul_inv_rev, div_eq_mul_inv]
  ring

end Asymptotics.ParetoIVSharp
