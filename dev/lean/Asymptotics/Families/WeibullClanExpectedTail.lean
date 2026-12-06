module

public import Asymptotics.Families.WeibullClanThresholdExpectation
public import Asymptotics.Families.ExpWeibullLogConcave
public import Asymptotics.Families.PGWLogConcave

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.WeibullClan
open GenGamma (spike spike_measurable)

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
local notation "μ" n => (Measure.pi fun _ : Fin n ↦ ν)

theorem density_interval_pos {L : ℝ → ℝ} (hL : Measurable L) {a b : ℝ} (hab : a<b) :
    0< (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (L x)))) (Ioo a b) := by
  rw [withDensity_apply _ measurableSet_Ioo,
    lintegral_pos_iff_support (f:=fun x ↦ ENNReal.ofReal (exp (L x))) (Real.measurable_exp.comp hL).ennreal_ofReal]
  rw [show Function.support (fun x ↦ ENNReal.ofReal (exp (L x)))=univ by ext x; simp [exp_pos],
    Measure.restrict_apply MeasurableSet.univ,univ_inter,Real.volume_Ioo]
  exact ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)

theorem block_ae_injective {n : ℕ} (hn : ∀ x : ℝ,ν {x}=0) :
    ∀ᵐ y : Fin n → ℝ ∂(μ n), Function.Injective y := by
  have hp : ∀ᵐ x : ℝ × ℝ ∂ν.prod ν,x.1≠x.2 := by
    apply (Measure.ae_prod_iff_ae_ae (p:=fun x : ℝ × ℝ ↦ x.1≠x.2) (measurableSet_eq_fun measurable_fst measurable_snd).compl).mpr
    exact ae_of_all _ fun x ↦ by
      apply mem_ae_iff.mpr
      simpa [Set.compl_setOf,eq_comm] using hn x
  have hpair (i j : Fin n) : ∀ᵐ y : Fin n → ℝ ∂(μ n), i≠j → y i≠y j := by
    by_cases h : i=j
    · exact ae_of_all _ fun _ h' ↦ False.elim (h' h)
    · have H : ∀ᵐ y : Fin n → ℝ ∂(μ n), y i≠y j := by
        apply ae_of_ae_map (p:=fun x : ℝ × ℝ ↦ x.1≠x.2) (pair_map (ν:=ν) h).measurable.aemeasurable
        rwa [(pair_map (ν:=ν) h).map_eq]
      exact H.mono fun _ hy _ ↦ hy
  filter_upwards [ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (hpair i)] with y hy
  intro i j h
  by_contra! h'
  exact hy i j h' h

/-- Convert a block-dependent finite shape cutoff into one deterministic
cutoff with an integrable block envelope of strictly smaller expectation.
The log-concave pair bound supplies uniform domination across all shapes
and nuisance parameters. -/
theorem expected_large_shape_envelope {Θ : Type*} [TopologicalSpace Θ]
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
    (T : ℝ) (hbad : Tendsto (fun n ↦ (μ n).real {y | T-2<trace n y}) atTop (𝓝 0))
    (hlimit : ∀ n≥2, ∀ y : Fin n → ℝ, Function.Injective y → ∀ ε>0,
      ∃ B>0, ∀ q∈domain, B<b q → (∑ i,L (y i) q)/n≤trace n y+ε) :
    ∃ n≥2, ∃ B>0, ∃ g : (Fin n → ℝ) → ℝ, Measurable g ∧ Integrable g (μ n) ∧
      (∀ᵐ y ∂(μ n),∀ q∈domain, B<b q → (∑ i,L (y i) q)/n≤g y) ∧
      (∫ y,g y ∂(μ n))<T := by
  let f (x : ℝ × ℝ) := spike (x.2-x.1)
  have hf : Measurable f := spike_measurable.comp (measurable_snd.sub measurable_fst)
  have hfn (x : ℝ × ℝ) : 0≤f x := le_max_left _ _
  obtain ⟨n,hn,floor,hfm,hfi,hfloor,hgap⟩ :=
    expected_trace_floor hf hsp hfn trace htrace T hbad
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
      ∀ q∈domain ∩ (fun q ↦ (b q)⁻¹) ⁻¹' W, ℓ y q≤floor y+ε := by
    filter_upwards [block_ae_injective (n:=n) hν] with y hy
    intro ε hε
    obtain ⟨B,hB,H⟩ := hlimit n hn y hy ε hε
    refine ⟨Iio B⁻¹,Iio_mem_nhds (inv_pos.mpr hB),?_⟩
    intro q hq
    have h' : (b q)⁻¹<B⁻¹ := hq.2
    have hBq := (inv_lt_inv₀ (hb q hq.1) hB).mp h'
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
    exists_integrable_neighborhood_envelope (embed:=fun q ↦ (b q)⁻¹)
      hme hce hfm hfi (pairAverage_integrable hf hsp) hbound hlim hgap
  obtain ⟨r,hr,hrU⟩ := Metric.isOpen_iff.mp hU 0 hU0
  refine ⟨n,hn,r⁻¹,inv_pos.mpr hr,g,hmg,hig,?_,hg⟩
  filter_upwards [hbg] with y hy
  intro q hq hqB
  apply hy q
  refine ⟨hq,hrU ?_⟩
  rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (inv_pos.mpr (hb q hq))]
  have h := (inv_lt_inv₀ (hb q hq) (inv_pos.mpr hr)).mpr hqB
  simpa using h

end Asymptotics.WeibullClan
end
