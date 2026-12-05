module
public import Asymptotics.Families.ExpWeibullInverseTrace
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.WeibullClan
open GenGamma (spike spike_measurable)
variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
local notation "μ" n => (Measure.pi fun _ : Fin n ↦ ν)
theorem expected_small_shape_envelope {Θ : Type*} [TopologicalSpace Θ]
    [SecondCountableTopology Θ] {domain : Set Θ} {b : Θ → ℝ} {L : ℝ → Θ → ℝ}
    (hb : ∀ q∈domain,0<b q)
    (hconc : ∀ q∈domain, ConcaveOn ℝ univ (fun x ↦ L x q))
    (hcont : ∀ q∈domain, Continuous (fun x ↦ L x q))
    (hint : ∀ q∈domain, Integrable (fun x ↦ exp (L x q)))
    (hnorm : ∀ q∈domain, (∫ x, exp (L x q))=1)
    (hc : ∀ x, ContinuousOn (L x) domain)
    (hν : ∀ x : ℝ,ν {x}=0)
    (hsp : Integrable (fun x : ℝ × ℝ ↦ spike (x.2-x.1)) (ν.prod ν))
    (trace : (n : ℕ) → (Fin n → ℝ) → ℝ) (htrace : ∀ n, Measurable (trace n))
    (T m : ℝ) (hm : 0<m) (hbad : Tendsto (fun n ↦ (μ n).real {y | T-m<trace n y}) atTop (𝓝 0))
    (hlimit : ∀ n≥2, ∀ y : Fin n → ℝ, Function.Injective y → ∀ ε>0,
      ∃ B>0, ∀ q∈domain, b q<B → (∑ i,L (y i) q)/n≤trace n y+ε) :
    ∃ n≥2, ∃ B>0, ∃ g : (Fin n → ℝ) → ℝ, Measurable g ∧ Integrable g (μ n) ∧
      (∀ᵐ y ∂(μ n),∀ q∈domain, b q<B → (∑ i,L (y i) q)/n≤g y) ∧
      (∫ y,g y ∂(μ n))<T := by
  let f (x : ℝ × ℝ) := spike (x.2-x.1)
  have hf : Measurable f := spike_measurable.comp (measurable_snd.sub measurable_fst)
  have hfn (x : ℝ × ℝ) : 0≤f x := le_max_left _ _
  obtain ⟨n,hn,floor,hfm,hfi,hfloor,hgap⟩ :=
    expected_trace_floor_margin hf hsp hfn trace htrace T m hm hbad
  let ℓ (y : Fin n → ℝ) (q : Θ) := (∑ i,L (y i) q)/n
  have hglobal (y : Fin n → ℝ) (hy : Function.Injective y) (q : Θ) (hq : q∈domain) :
      ℓ y q≤pairAverage f y := by
    have H := concave_log_block_bound (hconc q hq) (hcont q hq) (hint q hq) (hnorm q hq) hn y hy
    have hn' : (0:ℝ)<n := by exact_mod_cast (show 0<n by omega)
    apply (div_le_div_of_nonneg_right H hn'.le).trans
    unfold pairAverage f
    rw [Nat.cast_sub (by omega : 1≤n),Nat.cast_one,div_div,mul_comm]
  have hme (q : Θ) (hq : q∈domain) : Measurable (fun y ↦ ℓ y q) :=
    (Finset.measurable_fun_sum _ fun i _ ↦ (hcont q hq).measurable.comp (measurable_pi_apply i)).div_const _
  have hce (y : Fin n → ℝ) : ContinuousOn (ℓ y) domain :=
    (continuousOn_finsetSum _ fun i _ ↦ hc (y i)).div_const _
  have hbound : ∀ᵐ y ∂(μ n), ∀ q∈domain, ℓ y q≤pairAverage f y :=
    (block_ae_injective hν).mono hglobal
  have hlim : ∀ᵐ y ∂(μ n),∀ ε>0, ∃ W∈𝓝 (0:ℝ),
      ∀ q∈domain ∩ b ⁻¹' W, ℓ y q≤floor y+ε := by
    filter_upwards [block_ae_injective (n:=n) hν] with y hy
    intro ε hε
    obtain ⟨B,hB,H⟩ := hlimit n hn y hy ε hε
    refine ⟨Iio B,Iio_mem_nhds hB,?_⟩
    intro q hq
    have hBq : b q<B := hq.2
    have h1 := H q hq.1 hBq
    have h2 := hglobal y hy q hq.1
    have h3 := hfloor y
    dsimp [ℓ] at *
    by_cases h : trace n y≤pairAverage f y
    · rw [min_eq_left h] at h3
      linarith
    · rw [min_eq_right (le_of_not_ge h)] at h3
      linarith
  obtain ⟨U,g,hU,hU0,hmg,hig,hbg,hg⟩ :=
    exists_integrable_neighborhood_envelope (embed:=b)
      hme hce hfm hfi (pairAverage_integrable hf hsp) hbound hlim hgap
  obtain ⟨r,hr,hrU⟩ := Metric.isOpen_iff.mp hU 0 hU0
  refine ⟨n,hn,r,hr,g,hmg,hig,?_,hg⟩
  filter_upwards [hbg] with y hy
  intro q hq hqB
  apply hy q
  refine ⟨hq,hrU ?_⟩
  rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (hb q hq)]
  exact hqB

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
theorem expweibull_small_shape_expected {p : ExpWeibull.Param} (hp : p∈chartDomain)
    (s : IIDSample P (ExpWeibull.logChartLaw p)) :
    ∃ n≥2, ∃ B>0, ∃ g : (Fin n → ℝ) → ℝ, Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p) ∧
      (∀ᵐ y ∂(Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p),
        ∀ q∈chartDomain, q.1<B → (∑ i,ExpWeibull.logChartDensity (y i) q)/n≤g y) ∧
      (∫ y,g y ∂(Measure.pi fun _ : Fin n ↦ ExpWeibull.logChartLaw p))< (∫ y,ExpWeibull.logChartDensity y p ∂ExpWeibull.logChartLaw p) := by
  let ν := ExpWeibull.logChartLaw p
  letI : IsProbabilityMeasure ν := ExpWeibull.logChartLaw_probability hp.1 hp.2
  have hν (x : ℝ) : ν {x}=0 := by
    unfold ν ExpWeibull.logChartLaw
    exact withDensity_absolutelyContinuous volume _ (measure_singleton x)
  have hsp : Integrable (fun x : ℝ × ℝ ↦ spike (x.2-x.1)) (ν.prod ν) :=
    NIGDistinctEscape.pair_spike_integrable (ExpWeibull.logChartDensity_continuous p).measurable.exp
      (fun x ↦ (exp_pos _).le) (ExpWeibull.logChartDensity_exp_upper hp.1 hp.2) rfl
  obtain ⟨m,hm,hbad⟩ := ExpWeibull.inverseTrace_bad_tendsto hp s
  let T := ∫ y,ExpWeibull.logChartDensity y p ∂ExpWeibull.logChartLaw p
  exact expected_small_shape_envelope (domain:=chartDomain) (b:=fun q ↦ q.1)
    (L:=ExpWeibull.logChartDensity) (fun q hq ↦ hq.1)
    (fun q hq ↦ ExpWeibull.logChartDensity_concave hq.2.le)
    (fun q _ ↦ ExpWeibull.logChartDensity_continuous q)
    (fun q hq ↦ ExpWeibull.logChartDensity_integrable hq.1 hq.2)
    (fun q hq ↦ ExpWeibull.logChartDensity_integral hq.1 hq.2)
    expweibull_chart_continuousOn hν hsp ExpWeibull.inverseTrace ExpWeibull.inverseTrace_measurable T m hm hbad
    ExpWeibull.expweibull_small_shape_trace

theorem expweibull_small_shape_excludes {p : ExpWeibull.Param} (hp : p∈chartDomain)
    (s : IIDSample P (ExpWeibull.logChartLaw p)) :
    ∃ B>0, ∃ δ>0, Excludes P (meanGap s ExpWeibull.logChartDensity p)
      (chartDomain ∩ {q | q.1<B}) δ := by
  obtain ⟨n,hn,B,hB,g,hg,hgi,hbound,hgap⟩ :=
    expweibull_small_shape_expected hp s
  have hnR : (0:ℝ)<n := by exact_mod_cast (show 0<n by omega)
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope s (show 0<n by omega)
    (ExpWeibull.logChartDensity_continuous p).measurable (expweibull_truth_log_integrable hp)
    (hg.const_mul (n:ℝ)) (hgi.const_mul (n:ℝ)) ?_ ?_
  · filter_upwards [hbound] with y hy q hq
    unfold finLogLikelihood
    have H := (div_le_iff₀ hnR).mp (hy q hq.1 hq.2)
    linarith
  · rw [integral_const_mul]
    exact mul_lt_mul_of_pos_left hgap hnR

end Asymptotics.WeibullClan
end
