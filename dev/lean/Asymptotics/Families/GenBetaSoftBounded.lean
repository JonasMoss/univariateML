module

public import Asymptotics.Families.BetaEmpirical
public import Asymptotics.Face.BoundProbability
import all Asymptotics.Families.BetaEmpirical
import all TauCeti.Probability.Process.EmpiricalMeasure

set_option linter.style.header false

/-! # Empirical exclusion for uniformly bounded subdensities

On an observation half-line, a common peak bound lets the clipped
empirical comparison work for subdensities as well as densities.
This applies when the unobserved part of the density lies to the left
of the lower endpoint of the true law.

## Deviations

The observations have a nonatomic law. Candidate log densities have
interval superlevel sets on the positive half-line.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.BetaEmpirical

open SupportEmpiricalIntervals TauCeti.Probability
variable {ν : Measure ℝ} [IsProbabilityMeasure ν] [NullSingletonClass ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem excludes_bounded (s : IIDSample P ν) {f : ℝ → ℝ}
    (hfm : Measurable f) (hfi : Integrable f ν) (B : ℝ) {η : ℝ} (hη : 0 < η) :
    ∀ᶠ i in Face.highProbability P, ∀ g : ℝ → ℝ,
      (∀ j : Fin i.1, 0 < s.obs j i.2) → Measurable g →
      (∀ a, Convex ℝ {x | x ∈ Ioi (0 : ℝ) ∧ a < g x}) → (∀ x > 0, exp (g x) ≤ B) →
      IntegrableOn (fun x ↦ exp (g x)) (Ioi 0) volume →
      (∫ x in Ioi 0, exp (g x)) ≤ 1 →
      IntegrableOn (fun x ↦ exp ((g x - f x) / 2)) (Ioi 0) ν →
      (∫ x in Ioi 0, exp ((g x - f x) / 2) ∂ν) ≤ 1 - η →
      (∑ j : Fin i.1, g (s.obs j i.2)) ≤ (∑ j : Fin i.1, f (s.obs j i.2)) - i.1 * (η / 2) := by
  let c := (∫ x, f x ∂ν) - η / 2
  have hc : c < ∫ x, f x ∂ν := sub_lt_self _ (half_pos hη)
  obtain ⟨M, k, hk, hcompare⟩ := comparison (B := B) hfm hfi hη
  let ks (n : ℕ) (ω : Ω) := kolmogorovSmirnovDist (empiricalMeasure (fun i ↦ s.obs i ω) n) ν
  let G : ℕ → Set Ω := fun
    | 0 => ∅
    | n+1 => {ω | c < empiricalMean s f (n+1) ω ∧ ks n ω < k}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply (tendsto_add_atTop_iff_nat 1).mp
    apply nullEvent_failure (G := fun n ↦ G (n+1))
    · intro n
      have hm : AEMeasurable (fun ω ↦ fun i : Fin (n+1) ↦ s.obs i ω) P :=
        AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
      have hkm : AEMeasurable (ks n) P := by
        unfold ks empiricalMeasure
        exact (measurable_kolmogorovSmirnovDist_empiricalMeasureOfFintype
          (κ := Fin (n+1)) ν).comp_aemeasurable hm
      exact (nullMeasurableSet_lt aemeasurable_const (mean_meas s hfm (n+1))).inter
        (nullMeasurableSet_lt hkm aemeasurable_const)
    · filter_upwards [s.empiricalMean_tendsto_ae hfm hfi, gc_ae s] with ω hf hks
      filter_upwards [(hf.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hc),
        hks.eventually (Iio_mem_nhds hk)] with n hn1 hn2
      exact ⟨hn1, hn2⟩
  have hG' : ∀ᶠ i in Face.highProbability P, i.2 ∈ G i.1 := hG
  refine hG'.mono ?_
  rintro ⟨_ | n, ω⟩ hw g hy hg hconv henv hi hn hri hr
  · exact False.elim hw
  obtain ⟨hF,hks⟩ := (show c < empiricalMean s f (n+1) ω ∧ ks n ω < k from hw)
  have hcmp := hcompare (empiricalMeasure (fun i ↦ s.obs i ω) n) hks 0 g hg hconv hi hn
    henv hri hr
  have hm : Measurable (clip 0 M g) :=
    (measurable_const.max (hg.add_const M)).indicator measurableSet_Ioi
  rw [integral_empirical_eq s ω n hm, mean_eq] at hcmp
  have hpt (x : ℝ) (hx : 0 < x) : g x + M ≤ clip 0 M g x := by
    rw [clip, indicator_of_mem (mem_Ioi.mpr hx)]
    exact le_max_right _ _
  have hsum := Finset.sum_le_sum (s := Finset.univ) (fun (j : Fin (n+1)) _ ↦
    hpt (s.obs j ω) (hy j))
  rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul] at hsum
  rw [mean_eq] at hF
  unfold c at hF
  have hpos : 0 < (↑(n+1 : ℕ) : ℝ) := by positivity
  dsimp only
  linarith only [hsum, (div_le_iff₀ hpos).mp hcmp, (lt_div_iff₀ hpos).mp hF]

end Asymptotics.BetaEmpirical
end
