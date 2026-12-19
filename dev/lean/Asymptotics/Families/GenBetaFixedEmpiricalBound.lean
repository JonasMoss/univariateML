module

public import Asymptotics.Families.BetaEmpirical
import all Asymptotics.Families.BetaEmpirical
import all TauCeti.Probability.Process.EmpiricalMeasure

set_option linter.style.header false

/-!
# Uniform empirical exclusion with an integrable upper envelope

Candidates whose log densities have interval superlevel sets need not
have a common finite peak. Cap them at a common constant and absorb the
excess in an integrable error of arbitrarily small mean. Capping decreases
the affinity, so the same clipped comparison still applies.

## Deviations

The sampling law is nonatomic. We compare strictly feasible samples on
the positive half-line. The envelope and the reference log density must
be integrable under the sampling law.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.BetaEmpirical

open SupportEmpiricalIntervals TauCeti.Probability
variable {ν : Measure ℝ} [IsProbabilityMeasure ν] [NullSingletonClass ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem cap {g : ℝ → ℝ} (hm : Measurable g)
    (hc : ∀ a, Convex ℝ {x | x ∈ Ioi (0:ℝ) ∧ a < g x})
    (hi : IntegrableOn (fun x ↦ exp (g x)) (Ioi 0) volume)
    (hn : (∫ x in Ioi 0, exp (g x)) = 1) (B : ℝ) :
    let h := fun x ↦ min (g x) B
    Measurable h ∧ (∀ a, Convex ℝ {x | x ∈ Ioi (0:ℝ) ∧ a < h x}) ∧
    IntegrableOn (fun x ↦ exp (h x)) (Ioi 0) volume ∧
    (∫ x in Ioi 0, exp (h x)) ≤ 1 := by
  intro h
  have hm' : Measurable h := hm.min measurable_const
  have he (x : ℝ) : exp (h x) ≤ exp (g x) := exp_le_exp.mpr (min_le_left _ _)
  have hi' : IntegrableOn (fun x ↦ exp (h x)) (Ioi 0) volume := by
    apply hi.mono' hm'.exp.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs, abs_of_pos (exp_pos _)]; exact he x
  refine ⟨hm',?_,hi',(integral_mono hi' hi he).trans_eq hn⟩
  intro a
  by_cases ha : a < B
  · simpa [h, lt_min_iff, ha] using hc a
  · simp [h, lt_min_iff, ha, convex_empty]

theorem excludes_envelope (s : IIDSample P ν) {f A : ℝ → ℝ}
    (hfm : Measurable f) (hfi : Integrable f ν)
    (hAm : Measurable A) (hAi : Integrable A ν) {η : ℝ} (hη : 0 < η) :
    ∃ δ > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ g : ℝ → ℝ,
        (∀ i : Fin n, 0 < s.obs i ω) → Measurable g →
        (∀ a, Convex ℝ {x | x ∈ Ioi (0:ℝ) ∧ a < g x}) → (∀ x > 0, g x ≤ A x) →
        IntegrableOn (fun x ↦ exp (g x)) (Ioi 0) volume →
        (∫ x in Ioi 0, exp (g x)) = 1 →
        IntegrableOn (fun x ↦ exp ((g x - f x) / 2)) (Ioi 0) ν →
        (∫ x in Ioi 0, exp ((g x - f x) / 2) ∂ν) ≤ 1 - η →
        (∑ i : Fin n, g (s.obs i ω)) ≤ (∑ i : Fin n, f (s.obs i ω)) - n * δ := by
  obtain ⟨B,_,W,hiW,hW,hWb⟩ := LogConcaveFit.small_tail (measurable_const.sub hAm)
    ((integrable_const (2 : ℝ)).sub hAi) (show 0 < η / 2 by positivity)
  let R (x : ℝ) := max 0 (A x - B)
  have hmR : Measurable R := measurable_const.max (hAm.sub_const B)
  have hleR (x : ℝ) : R x ≤ W x := by
    have he : 2 - B - (2 - A x) ≤ W x := (hWb x).2
    exact max_le (hWb x).1 (by linarith)
  have hiR : Integrable R ν := hiW.mono' hmR.aestronglyMeasurable
    (ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs, abs_of_nonneg (show 0 ≤ R x from le_max_left _ _)]
      exact hleR x)
  let F (x : ℝ) := f x - R x
  have hmF : Measurable F := hfm.sub hmR
  have hiF : Integrable F ν := hfi.sub hiR
  let c := (∫ x, f x ∂ν) - η / 2
  have hc : c < ∫ x, F x ∂ν := by
    unfold F c
    rw [integral_sub hfi hiR]
    exact sub_lt_sub_left ((integral_mono hiR hiW hleR).trans_lt hW) _
  obtain ⟨M,k,hk,hcompare⟩ := comparison (B := exp B) hfm hfi hη
  let ks (n : ℕ) (ω : Ω) := kolmogorovSmirnovDist (empiricalMeasure (fun i ↦ s.obs i ω) n) ν
  let G : ℕ → Set Ω := fun
    | 0 => ∅
    | n+1 => {ω | c < empiricalMean s F (n+1) ω ∧ ks n ω < k}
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
      exact (nullMeasurableSet_lt aemeasurable_const (mean_meas s hmF (n+1))).inter
        (nullMeasurableSet_lt hkm aemeasurable_const)
    · filter_upwards [s.empiricalMean_tendsto_ae hmF hiF, gc_ae s] with ω hf hks
      filter_upwards [(hf.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hc),
        hks.eventually (Iio_mem_nhds hk)] with n hn1 hn2
      exact ⟨hn1, hn2⟩
  refine ⟨η / 2, half_pos hη, G, hG, ?_⟩
  rintro (_ | n) ω hw g hy hg hconv henv hi hn hri hr
  · exact False.elim hw
  obtain ⟨hF,hks⟩ := (show c < empiricalMean s F (n+1) ω ∧ ks n ω < k from hw)
  let h x := min (g x) B
  obtain ⟨hm',hc',hi',hn'⟩ := cap hg hconv hi hn B
  have hle (x : ℝ) : exp ((h x - f x)/2) ≤ exp ((g x - f x)/2) :=
    exp_le_exp.mpr (by gcongr; exact min_le_left _ _)
  have hiR' : IntegrableOn (fun x ↦ exp ((h x - f x)/2)) (Ioi 0) ν := by
    apply hri.mono' (((hm'.sub hfm).div_const 2).exp.aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs, abs_of_pos (exp_pos _)]; exact hle x
  have hcmp := hcompare (empiricalMeasure (fun i ↦ s.obs i ω) n) hks 0 h hm' hc' hi' hn'
    (fun _ _ ↦ exp_le_exp.mpr (min_le_right _ _)) hiR' ((integral_mono hiR' hri hle).trans hr)
  have hm : Measurable (clip 0 M h) :=
    (measurable_const.max (hm'.add_const M)).indicator measurableSet_Ioi
  rw [integral_empirical_eq s ω n hm, mean_eq] at hcmp
  have hpt (x : ℝ) (hx : 0 < x) : g x + M ≤ clip 0 M h x + R x := by
    rw [clip, indicator_of_mem (mem_Ioi.mpr hx)]
    have h1 : h x + M ≤ max 0 (h x + M) := le_max_right _ _
    have h2 : g x ≤ h x + R x := by
      rw [← sub_le_iff_le_add]
      exact le_min (sub_le_self _ (le_max_left _ _))
        (by unfold R; linarith [henv x hx, le_max_right 0 (A x - B)])
    linarith
  have hsum := Finset.sum_le_sum (s := Finset.univ) (fun (i : Fin (n+1)) _ ↦
    hpt (s.obs i ω) (hy i))
  rw [Finset.sum_add_distrib, Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul] at hsum
  rw [mean_eq] at hF
  unfold F c at hF
  rw [Finset.sum_sub_distrib] at hF
  have hpos : 0 < (↑(n+1 : ℕ) : ℝ) := by positivity
  linarith only [hsum, (div_le_iff₀ hpos).mp hcmp, (lt_div_iff₀ hpos).mp hF]

end Asymptotics.BetaEmpirical
end
