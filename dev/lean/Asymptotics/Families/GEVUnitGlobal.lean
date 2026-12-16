module

public import Asymptotics.Families.GEVUnitGain
import all Asymptotics.Endpoint.GEVGlobalLimit
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVEdge
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChordLAN
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Global GEV selection with scale held at shape minus one

The gain comparisons hold on high probability sets. Localization uses
ordinary consistency and tightness of the maximum gap and score only.

## Deviations

Observations are the true endpoint minus the supplied distances.
The likelihood uses closed contact at shape minus one. The result is
pointwise for every measurable exact selector from sample size two.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitScale

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {a b d e : ℝ}

private theorem tolerance (ha : 0 < a) {C δ : ℝ} (hδ : 0 < δ) :
    ∃ ε > (0 : ℝ), ε ≤ 1/2 ∧ 2*ε + a*ε^2 ≤ δ * info a ∧
      2*ε*C^2 + 2*C*ε + 2*a⁻¹*(2*ε + ε*C) ≤ δ * info a := by
  have h := mul_pos hδ (info_pos ha)
  have h₁ : ContinuousAt (fun x : ℝ ↦ 2*x + a*x^2) 0 := by fun_prop
  have h₂ : ContinuousAt (fun x : ℝ ↦ 2*x*C^2 + 2*C*x + 2*a⁻¹*(2*x + x*C)) 0 := by fun_prop
  have he : ∀ᶠ x : ℝ in 𝓝 0, x < 1/2 ∧ 2*x + a*x^2 < δ * info a ∧
      2*x*C^2 + 2*C*x + 2*a⁻¹*(2*x + x*C) < δ * info a :=
    by
      filter_upwards [Iio_mem_nhds (show (0 : ℝ) < 1/2 by norm_num),
        h₁.eventually (Iio_mem_nhds (show 2*0 + a*0^2 < δ * info a by simpa using h)),
        h₂.eventually (Iio_mem_nhds (show 2*0*C^2 + 2*C*0 + 2*a⁻¹*(2*0 + 0*C) < δ * info a by
          simpa using h))] with x hx h1 h2
      exact ⟨hx,h1,h2⟩
  obtain ⟨ε,hε,h1,h2,h3⟩ := (eventually_mem_nhdsWithin.and
    (he.filter_mono (nhdsWithin_le_nhds (s := Ioi 0)))).exists
  exact ⟨ε,hε,h1.le,h2.le,h3.le⟩

private theorem close_winner (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : FitsAt e (heldChordDomain a 1 true) s M)
    {η : ℝ} (hη : 0 < η) :
    ∀ᶠ nw in highProbability P,
      let u := (chart (M.estimate nw.1 nw.2)).1 - e
      let b := exponent M nw.1 nw.2
      let m := Threshold.sampleMin s nw.1 nw.2
      1 ≤ b ∧ b < 1 + η ∧ |u| < η ∧ ((m + u = 0 ∧ b = 1) ∨ 0 < m + u) ∧
        IsMaxOn (fitLikelihood (fun i : Fin nw.1 ↦ s.obs i nw.2)) (heldScaleDomain a 1)
          (candidate a u b) := by
  let T := shiftedEstimator e M
  have hfit := centered_fits s M hf
  have hc := highProbability_tendsto (consistent ha s T (held ha).domain (held ha).mem hfit)
  have hchart : ContinuousAt chart (truth a) := by
    have hh : (truth a).2.2 ≠ 0 := by norm_num
    unfold chart
    fun_prop
  have ht := hchart.tendsto.comp hc
  rw [show chart (truth a) = (0,a,1) by simp [chart,div_neg_eq_neg_div]] at ht
  have hh : ∀ᶠ nw in highProbability P, T.estimate nw.1 nw.2 ∈ heldScaleDomain a 1 ∧
      IsMaxOn (fitLikelihood (fun i : Fin nw.1 ↦ s.obs i nw.2)) (heldScaleDomain a 1)
        (T.estimate nw.1 nw.2) :=
    highProbability_of_ae (by
      filter_upwards [eventually_gt_atTop (1 : ℕ)] with n hn
      exact hfit n hn)
  filter_upwards [hh, score ha (held ha) s M hf one_pos,
    ht.fst_nhds.eventually (Metric.ball_mem_nhds _ hη),
    ht.snd_nhds.snd_nhds.eventually (Iio_mem_nhds (show (1 : ℝ) < 1+η by linarith))]
    with nw H hs hu hb
  let p := T.estimate nw.1 nw.2
  have he := candidate_chart (p := p) hs.1
  have ha' : p.2.1 = a := H.1.2.trans (div_one _)
  rw [ha'] at he
  change (chart p).1 ∈ Metric.ball (0 : ℝ) η at hu
  rw [Metric.mem_ball, Real.dist_eq, sub_zero] at hu
  change (chart p).2.2 < 1+η at hb
  simp only [p,T,shiftedEstimator,chart_shift] at hu he
  refine ⟨hs.2.elim (fun q ↦ q.2.ge) (fun q ↦ q.2.1.le), hb, hu,
    hs.2.imp_right (fun q ↦ q.1), ?_⟩
  unfold exponent
  rw [he]
  exact H.2

theorem gain_bounds (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : FitsAt e (heldChordDomain a 1 true) s M) :
    GainBounds s M := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  let := distanceLaw_probability (α := 1) ha
  intro δ hδ
  refine highProbability_of_bounded (boundedInProbability_of_limit (joint_score ha s)) ?_
  intro C hC
  obtain ⟨ε,hε,hhalf,he1,he2⟩ := tolerance (C := C) ha hδ
  obtain ⟨K,hK,hD⟩ := uniform_drift ha s
  obtain ⟨r,hr,hd⟩ := hD ε hε
  obtain ⟨R,hR,hc⟩ := uniform_curvature ha s hε
  have ht : ContinuousAt (fun x : ℝ ↦ 2 * x ^ (1/4 : ℝ) * K) 0 := by fun_prop
  obtain ⟨ρ,hρ,hρ'⟩ := Metric.mem_nhds_iff.mp
    (ht (Iio_mem_nhds (show 2 * (0 : ℝ) ^ (1/4 : ℝ) * K < ε by
      rw [zero_rpow (by norm_num : (1/4 : ℝ) ≠ 0)]; simpa using hε)))
  let η := min (min r R) (ρ/2)
  have hη : 0 < η := by unfold η; positivity
  have hηr : η ≤ r := (min_le_left _ _).trans (min_le_left _ _)
  have hηR : η ≤ R := (min_le_left _ _).trans (min_le_right _ _)
  have hηρ : η ≤ ρ/2 := min_le_right _ _
  have hJ := mul_pos hδ (info_pos ha)
  have hN := tendsto_natCast_atTop_atTop (R := ℝ)
  have hN' := Real.tendsto_sqrt_atTop.comp hN
  filter_upwards [hd, hc, close_winner ha s M hf hη,
    log_trials (edgeLaw ha one_pos) (edgeDensity_one_le ha le_rfl) s hC hε,
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_atTop P (hN.eventually (eventually_gt_atTop ((C+ε)/η))),
    highProbability_atTop P (hN'.eventually (eventually_gt_atTop (C/η))),
    highProbability_atTop P (hN'.eventually (eventually_ge_atTop (2*a⁻¹*K*C / (δ*info a))))]
    with nw hD' hcur hwin hlog hn hlarge hroot herror
  intro hbound
  rcases nw with ⟨n,w⟩
  dsimp only [Function.comp_apply] at *
  let D := fun i : Fin n ↦ s.obs i w
  let m := Threshold.sampleMin s n w
  let u := (chart (M.estimate n w)).1 - e
  have hn' : 0 < (n : ℝ) := by positivity
  have hg : n * m ≤ C := (le_abs_self _).trans ((norm_fst_le _).trans hbound)
  have hz : max (step s n w) 0 ≤ C :=
    max_le ((le_abs_self _).trans ((norm_snd_le _).trans hbound)) hC.le
  obtain ⟨hmin,j,hj⟩ := UnivariateML.Endpoint.min_spec hn D
  have hme : m = UnivariateML.Endpoint.sampleMin hn D := Threshold.sampleMin_eq_fin s hn _
  rw [← hme] at hmin hj
  have hm : 0 < m := hj ▸ hD'.1 j
  have hscale : (C+ε) / n < η := (div_lt_iff₀ hn').mpr
    (by linarith only [(div_lt_iff₀ hη).mp hlarge])
  have hsize : C / sqrt n < η := (div_lt_iff₀ (by positivity : 0 < sqrt (n : ℝ))).mpr
    (by linarith only [(div_lt_iff₀ hη).mp hroot])
  have H : Control D a m (step s n w) K C ε δ η := by
    refine ⟨hn, ha, hm, hmin, hg, hη, hK, hD'.2.1, hε, hhalf, he1, he2,
      ?_, ?_, ?_⟩
    · linarith only [(div_le_iff₀ hJ).mp herror]
    · intro b hb hb'
      exact fixed_expansion ha s hn w hD'.1 hb hε
        (fun x hx ↦ hcur x hx.1 (by linarith only [hx.2,hb',hηR]))
    intro b x hb hb' hx hs
    exact hD'.2.2 a x b (by linarith) (by linarith) (hx.trans_le hηr) hb
      (by linarith only [hb',hηr]) hs
  obtain ⟨hb,hb',hu,hs,hfit⟩ := hwin
  have hsmall : 2 * (m+u) ^ (1/4 : ℝ) * K < ε := by
    have hm' : m < η := by
      apply lt_of_le_of_lt _ hscale
      exact (le_div_iff₀ hn').mpr (by linarith only [hg,hε])
    apply hρ'
    rw [Metric.mem_ball, Real.dist_eq, sub_zero]
    exact (abs_add_le _ _).trans_lt (by
      rw [abs_of_pos hm]
      change |u| < η at hu
      linarith only [hu,hm',hηρ])
  exact H.winner hz hb hb' hu hs hsmall.le hsize hscale (hlog.2 hg) hfit

/-- Joint gap, projected exponent, clearance and exact contact. The zero
slot in the shared report corresponds to the held coordinate. -/
theorem global_limit (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : FitsAt e (heldChordDomain a 1 true) s M) :
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    TendstoInDistribution (fun (n : ℕ) w ↦ report ((n : ℝ) * Threshold.sampleMin s n w)
      (depth M n w) 0 (offset e s M n w)) atTop
        (fun q : ℝ × ℝ ↦ limit 0 (q.1,q.2,0)) (fun _ ↦ P)
        ((expMeasure a⁻¹).prod (gaussianReal 0 (1 / info a).toNNReal)) ∧
    Tendsto (fun n ↦ P {w | (M.estimate n w).2.2 = -1}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | (chart (M.estimate n w)).1 = e - Threshold.sampleMin s n w})
      atTop (𝓝 (1 / 2)) :=
  limit_of_gain ha s M hf (gain_bounds ha s M hf)

end Asymptotics.Endpoint.GEV.UnitScale

end
