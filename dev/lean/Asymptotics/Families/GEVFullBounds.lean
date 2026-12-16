module

public import Asymptotics.Families.GEVFullGain
public import Asymptotics.Families.GEVFullClose
public import Asymptotics.Families.GEVFullDrift
public import Asymptotics.Families.GEVFullSmooth
public import Asymptotics.Families.GEVFullMoment
import all Asymptotics.Endpoint.UnitLimit
import all Asymptotics.Endpoint.GEVGlobalLimit
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVEdge
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChordLAN
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Profiled GEV comparisons at the lower shape bound

The comparisons give tightness of exponent and clearance before
recovering the regular distance scale from the empirical power mean.

## Deviations

Observations are the true endpoint minus the supplied distances.
The likelihood uses closed contact at shape minus one. The result is
pointwise for every measurable exact selector from sample size two.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face UnitProfile
open UnitScale (exponent depth offset truth)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {a b d e : ℝ}

theorem reference_bounded (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) :
    BoundedInProbability P (fun n w ↦
      ((n : ℝ) * Threshold.sampleMin s n w, step s n w, base s n w / a)) := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  let f : ℝ × Nuisance → ℝ × ℝ × ℝ :=
    fun q ↦ (q.1, q.2 1, (q.2 0 - a * cross a * q.2 1) / a)
  have hf : Continuous f := by unfold f; fun_prop
  exact boundedInProbability_of_limit ((unit_gap_score ha s).continuous_comp hf)

private theorem tolerance (ha : 0 < a) {C δ : ℝ} (hδ : 0 < δ) :
    ∃ ε > (0 : ℝ), ε ≤ 1/2 ∧ 2*ε + a*ε^2 ≤ δ/2 * info a ∧
      ε*C + 2*ε*C^2 + 2*C*ε + 2*a⁻¹*(2*ε + ε*C) ≤ δ/2 * info a := by
  have h := mul_pos (half_pos hδ) (info_pos ha)
  have h₁ : ContinuousAt (fun x : ℝ ↦ 2*x + a*x^2) 0 := by fun_prop
  have h₂ : ContinuousAt (fun x : ℝ ↦ x*C + 2*x*C^2 + 2*C*x + 2*a⁻¹*(2*x + x*C)) 0 := by fun_prop
  have he : ∀ᶠ x : ℝ in 𝓝 0, x < 1/2 ∧ 2*x + a*x^2 < δ/2 * info a ∧
      x*C + 2*x*C^2 + 2*C*x + 2*a⁻¹*(2*x + x*C) < δ/2 * info a :=
    by
      filter_upwards [Iio_mem_nhds (show (0 : ℝ) < 1/2 by norm_num),
        h₁.eventually (Iio_mem_nhds (show 2*0 + a*0^2 < δ/2 * info a by simpa using h)),
        h₂.eventually (Iio_mem_nhds (show
          0*C + 2*0*C^2 + 2*C*0 + 2*a⁻¹*(2*0 + 0*C) < δ/2 * info a by
          simpa using h))] with x hx h1 h2
      exact ⟨hx,h1,h2⟩
  obtain ⟨ε,hε,h1,h2,h3⟩ := (eventually_mem_nhdsWithin.and
    (he.filter_mono (nhdsWithin_le_nhds (s := Ioi 0)))).exists
  exact ⟨ε,hε,h1.le,h2.le,h3.le⟩

theorem comparisons (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : FitsAt e fitDomain s M) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ nw in highProbability P,
      let D := fun i : Fin nw.1 ↦ s.obs i nw.2
      let p := chart (M.estimate nw.1 nw.2)
      let u := p.1 - e
      let b := exponent M nw.1 nw.2
      Comparison (step s nw.1 nw.2) 0 0 (depth M nw.1 nw.2) (offset e s M nw.1 nw.2) 0 δ ∧
      (p.2.1/a)^b = moment D a u b ∧
      |moment D a u b - moment D a 0 b| ≤ (4/a)*|u| := by
  let := distanceLaw_probability (α := 1) ha
  refine highProbability_of_bounded (reference_bounded ha s) ?_
  intro C hC
  obtain ⟨ε,hε,hhalf,he1,he2⟩ := tolerance (C := C) ha hδ
  obtain ⟨K,hK,hD⟩ := regular ha s
  obtain ⟨r,hr,hd⟩ := hD C hC ε hε
  obtain ⟨R,hR,hc⟩ := uniform_expansion ha s hC hε
  have ht : ContinuousAt (fun x : ℝ ↦ 2 * x ^ (1/4 : ℝ) * K) 0 := by fun_prop
  obtain ⟨ρ,hρ,hρ'⟩ := Metric.mem_nhds_iff.mp
    (ht (Iio_mem_nhds (show 2 * (0 : ℝ) ^ (1/4 : ℝ) * K < ε by
      rw [zero_rpow (by norm_num : (1/4 : ℝ) ≠ 0)]; simpa using hε)))
  let η := min (min (min r R) (ρ/2)) 1
  have hη : 0 < η := by unfold η; positivity
  have hηa : η ≤ 1 := min_le_right _ _
  have hη₀ : η ≤ min (min r R) (ρ/2) := min_le_left _ _
  have hηr : η ≤ r := (hη₀.trans (min_le_left _ _)).trans (min_le_left _ _)
  have hηR : η ≤ R := (hη₀.trans (min_le_left _ _)).trans (min_le_right _ _)
  have hηρ : η ≤ ρ/2 := hη₀.trans (min_le_right _ _)
  have hJ := mul_pos (half_pos hδ) (info_pos ha)
  have hN := tendsto_natCast_atTop_atTop (R := ℝ)
  have hN' := Real.tendsto_sqrt_atTop.comp hN
  filter_upwards [UnitScale.balance ha (UnitScale.full ha) s M hf hδ, hd, hc,
    close_winner ha s M hf hη,
    log_trials (edgeLaw ha one_pos) (edgeDensity_one_le ha le_rfl) s hC hε,
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_atTop P (hN.eventually (eventually_gt_atTop ((C+ε)/η))),
    highProbability_atTop P (hN'.eventually (eventually_gt_atTop (C/η))),
    highProbability_atTop P (hN'.eventually (eventually_ge_atTop
      (2*a⁻¹*(6+4*K)*C / (δ/2*info a))))]
    with nw hbal hdr hcur hwin hlog hn hlarge hroot herror
  intro hbound
  rcases nw with ⟨n,w⟩
  dsimp only [Function.comp_apply] at *
  let D := fun i : Fin n ↦ s.obs i w
  let m := Threshold.sampleMin s n w
  let u := (chart (M.estimate n w)).1 - e
  have hn' : 0 < (n : ℝ) := by positivity
  have hg : n * m ≤ C := (le_abs_self _).trans ((norm_fst_le _).trans hbound)
  have hz : max (step s n w) 0 ≤ C :=
    max_le ((le_abs_self _).trans ((norm_fst_le _).trans ((norm_snd_le _).trans hbound)))
      hC.le
  have hbase : |base s n w / a| ≤ C :=
    (norm_snd_le _).trans ((norm_snd_le _).trans hbound)
  have hD' := hdr hbase
  obtain ⟨hmin,j,hj⟩ := UnivariateML.Endpoint.min_spec hn D
  have hme : m = UnivariateML.Endpoint.sampleMin hn D := Threshold.sampleMin_eq_fin s hn _
  rw [← hme] at hmin hj
  have hm : 0 < m := hj ▸ hD'.1 j
  have hscale : (C+ε) / n < η := (div_lt_iff₀ hn').mpr
    (by linarith only [(div_lt_iff₀ hη).mp hlarge])
  have hsize : C / sqrt n < η := (div_lt_iff₀ (by positivity : 0 < sqrt (n : ℝ))).mpr
    (by linarith only [(div_lt_iff₀ hη).mp hroot])
  have hm' : m < η := by
    apply lt_of_le_of_lt _ hscale
    exact (le_div_iff₀ hn').mpr (by linarith only [hg,hε])
  have H : Control D a m (step s n w) K C ε δ η := by
    refine ⟨hn, ha, hm, hmin, hg, hη, hηa, hm', hK, hD'.2.1, hε, hhalf, he1, he2,
      ?_, ?_, ?_⟩
    · linarith only [(div_le_iff₀ hJ).mp herror]
    · intro b hb hb'
      exact hcur hbase b hb (by linarith only [hb',hηR])
    intro b x hb hb' hx hs
    have reg := hD'.2.2 b x hb (by linarith only [hb',hηr]) (hx.trans_le hηr) hs
    exact ⟨reg.1,reg.2.1,reg.2.2.1⟩
  obtain ⟨hb,hb',hu,_,hs,hfit⟩ := hwin
  have hsu (i) : 0 ≤ D i + u := by
    have hmu : 0 ≤ m+u := hs.elim (fun h ↦ h.1.ge) le_of_lt
    linarith only [hmu,hmin i]
  have hreg := hD'.2.2 _ _ hb (by linarith only [hb',hηr]) (hu.trans_le hηr) hsu
  obtain ⟨hpow,hopt⟩ := hfit (lt_of_lt_of_le (by norm_num) hreg.1)
  have hsmall : 2 * (m+u) ^ (1/4 : ℝ) * K < ε := by
    apply hρ'
    rw [Metric.mem_ball, Real.dist_eq, sub_zero]
    exact (abs_add_le _ _).trans_lt (by
      rw [abs_of_pos hm]
      change |u| < η at hu
      linarith only [hu,hm',hηρ])
  have hU := H.winner hz hb hb' hu hs hsmall.le hsize hscale (hlog.2 hg) hopt
  refine ⟨⟨hbal.1,hbal.2.1,⟨_,hU.1,hU.2,le_rfl⟩,hbal.2.2,?_⟩,hpow,hreg.2.2.2⟩
  simp only [zero_mul, add_zero, sub_zero, abs_zero]
  exact mul_nonneg hδ.le (add_nonneg zero_le_one hbal.1)

end Asymptotics.Endpoint.GEV.UnitFull

end
