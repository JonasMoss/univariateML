module

public import Asymptotics.Families.SupportEmpiricalIntervals
public import Asymptotics.Face.BoundProbability
import all TauCeti.Probability.Process.EmpiricalMeasure

set_option linter.style.header false

/-! # A common sample event for log-concave likelihood comparisons

Two fixed separated windows with positive limiting mass keep the sample's
mean absolute deviation bounded below, simultaneously at every center.

## Deviations

The hypotheses require an atomless law giving positive mass to each open
interval and an integrable measurable reference criterion. The empirical
measure at index `n` uses the first `n+1` observations.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LogConcaveFit
open SupportEmpiricalIntervals TauCeti.Probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} [IsProbabilityMeasure ν]

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem mean_eq_fin (s : IIDSample P ν) (g : ℝ → ℝ) (n : ℕ) (w : Ω) :
    empiricalMean s g n w = (∑ i : Fin n, g (s.obs i w)) / n := by
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ g (s.obs i w)) n]
  simp [empiricalMean, smul_eq_mul, div_eq_mul_inv, mul_comm]

theorem typical [NullSingletonClass ν] (s : IIDSample P ν)
    (hw : ∀ a b : ℝ, a < b → 0 < ν (Ioo a b))
    {f : ℝ → ℝ} (hf : Measurable f) (hi : Integrable f ν) :
    ∃ d > (0:ℝ), ∀ ε : ℝ, 0 < ε → ∀ᶠ i in Face.highProbability P,
      ∃ n : ℕ, i.1 = n+1 ∧
      kolmogorovSmirnovDist (empiricalMeasure (fun j ↦ s.obs j i.2) n) ν < ε ∧
      (∫ z, f z ∂ν) - ε < empiricalMean s f (n+1) i.2 ∧
      ∀ m : ℝ, d ≤ (∑ j : Fin (n+1), |s.obs j i.2 - m|) / ((n+1:ℕ):ℝ) := by
  let A := BurrSeamConfine.window 1 2
  let D := BurrSeamConfine.window 4 5
  have hA : Measurable A := BurrSeamConfine.window_measurable _ _
  have hD : Measurable D := BurrSeamConfine.window_measurable _ _
  have hiA : Integrable A ν := (integrable_const _).indicator measurableSet_Ioo
  have hiD : Integrable D ν := (integrable_const _).indicator measurableSet_Ioo
  have hp (a b : ℝ) (hab : a < b) : 0 < ∫ x, BurrSeamConfine.window a b x ∂ν := by
    change 0 < ∫ x, (Ioo a b).indicator (1:ℝ→ℝ) x ∂ν
    rw [integral_indicator_one measurableSet_Ioo, Measure.real]
    exact ENNReal.toReal_pos (hw a b hab).ne' (measure_ne_top _ _)
  let η := min (∫ x, A x ∂ν) (∫ x, D x ∂ν)
  have hη : 0 < η := lt_min (hp 1 2 (by norm_num)) (hp 4 5 (by norm_num))
  have hA' : η/2 < ∫ x, A x ∂ν := (half_lt_self hη).trans_le (min_le_left _ _)
  have hD' : η/2 < ∫ x, D x ∂ν := (half_lt_self hη).trans_le (min_le_right _ _)
  refine ⟨η/2/4, by positivity, ?_⟩
  intro ε hε
  let ks (n : ℕ) (w : Ω) := kolmogorovSmirnovDist (empiricalMeasure (fun j ↦ s.obs j w) n) ν
  let c := (∫ z, f z ∂ν) - ε
  let G : ℕ → Set Ω := fun
    | 0 => ∅
    | n+1 => {w | ks n w < ε ∧ c < empiricalMean s f (n+1) w ∧
        η/2 < empiricalMean s A (n+1) w ∧ η/2 < empiricalMean s D (n+1) w}
  have hG : ∀ᶠ i in Face.highProbability P, i.2 ∈ G i.1 := by
    rw [Face.highProbability_iff]
    apply (tendsto_add_atTop_iff_nat 1).mp
    apply nullEvent_failure (G := fun n ↦ G (n+1))
    · intro n
      have hm : AEMeasurable (fun w ↦ fun i : Fin (n+1) ↦ s.obs i w) P :=
        AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
      have hkm : AEMeasurable (ks n) P := by
        unfold ks empiricalMeasure
        exact (measurable_kolmogorovSmirnovDist_empiricalMeasureOfFintype
          (κ := Fin (n+1)) ν).comp_aemeasurable hm
      have hm' (t : ℝ) {g : ℝ → ℝ} (hg : Measurable g) :
          NullMeasurableSet {w | t < empiricalMean s g (n+1) w} P := by
        apply nullMeasurableSet_lt aemeasurable_const
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          hg.comp_aemeasurable (s.law i).aemeasurable).const_smul (((n+1:ℕ):ℝ)⁻¹)
      change NullMeasurableSet ({w | ks n w < ε} ∩ ({w | c < empiricalMean s f (n+1) w} ∩
        ({w | η/2 < empiricalMean s A (n+1) w} ∩ {w | η/2 < empiricalMean s D (n+1) w}))) P
      exact (nullMeasurableSet_lt hkm aemeasurable_const).inter
        ((hm' c hf).inter ((hm' (η/2) hA).inter (hm' (η/2) hD)))
    · filter_upwards [gc_ae s, s.empiricalMean_tendsto_ae hf hi,
        s.empiricalMean_tendsto_ae hA hiA, s.empiricalMean_tendsto_ae hD hiD] with w hc hl ha hd
      filter_upwards [hc.eventually (Iio_mem_nhds hε),
        (hl.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds (sub_lt_self _ hε)),
        (ha.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hA'),
        (hd.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hD')] with n h1 h2 h3 h4
      exact ⟨h1, h2, h3, h4⟩
  refine hG.mono ?_
  rintro ⟨_ | n, w⟩ hw'
  · exact False.elim hw'
  obtain ⟨h1,h2,h3,h4⟩ := (show ks n w < ε ∧ c < empiricalMean s f (n+1) w ∧
    η/2 < empiricalMean s A (n+1) w ∧ η/2 < empiricalMean s D (n+1) w from hw')
  refine ⟨n,rfl,h1,h2,fun m ↦ ?_⟩
  have h := positive_deviation (fun i : Fin (n+1) ↦ s.obs i w) (half_pos hη)
    (by rw [← mean_eq_fin]; exact h3.le) (by rw [← mean_eq_fin]; exact h4.le) m
  exact le_trans (le_mul_of_one_le_right (by positivity)
    (le_add_of_nonneg_right (abs_nonneg m))) h

end Asymptotics.LogConcaveFit
