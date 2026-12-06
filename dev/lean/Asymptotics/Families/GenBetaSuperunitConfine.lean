module

public import Asymptotics.Families.GenBetaSuperunitShape
public import Asymptotics.Families.SupportEmpiricalIntervals
public import Asymptotics.Families.GenBetaConditionalAllFreeConfine

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaSuperunitConfine
open GenBetaPowerLocal GenBetaMoving GenBetaSuperunitShape
open SupportEmpiricalIntervals TauCeti.Probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform positive gap over the entire superunit candidate region.
The proof uses normalized log-concavity in physical distance, not
compactness of the three shape parameters. -/
theorem excludes_superunit {p : V} (hp : p∈positiveDomain) (ha : p 2<1)
    (s : IIDSample P (law p)) :
    ∃ δ>0,Excludes P (meanGap s logDensity p) {q | q∈positiveDomain ∧ 1≤q 2} δ := by
  let ν := physicalLaw 0 p
  let : IsProbabilityMeasure ν := physicalLaw_probability hp 0
  let : IsProbabilityMeasure (law p) := law_isProbabilityMeasure hp
  let : NullSingletonClass ν := by unfold ν physicalLaw; infer_instance
  let hmap : (law p).map exp=ν := by
    unfold ν
    rw [physicalLaw_map]
    simp
  let t : IIDSample P ν := hmap ▸ Threshold.mapSample s exp measurable_exp
  have hobs (i : ℕ) (w : Ω) : t.obs i w=exp (s.obs i w) := SupportEdge.transport_obs hmap _ i w
  let f := physicalLog p
  have hfm : Measurable f := physicalLog_measurable p
  have hfi : Integrable f ν := physicalLog_integrable hp hp
  let c := (∫ x,f x ∂ν)-1
  let A := BurrSeamConfine.window 1 2
  let D := BurrSeamConfine.window 4 5
  have hAm : Measurable A := BurrSeamConfine.window_measurable _ _
  have hDm : Measurable D := BurrSeamConfine.window_measurable _ _
  have hAi : Integrable A ν := (integrable_const _).indicator measurableSet_Ioo
  have hDi : Integrable D ν := (integrable_const _).indicator measurableSet_Ioo
  have hA : 0<∫ x,A x ∂ν := by
    change 0<∫ x,(Ioo (1:ℝ) 2).indicator (1:ℝ→ℝ) x ∂ν
    rw [integral_indicator_one measurableSet_Ioo,Measure.real]
    exact ENNReal.toReal_pos (physical_windows hp (by norm_num) (by norm_num)).ne' (measure_ne_top _ _)
  have hD : 0<∫ x,D x ∂ν := by
    change 0<∫ x,(Ioo (4:ℝ) 5).indicator (1:ℝ→ℝ) x ∂ν
    rw [integral_indicator_one measurableSet_Ioo,Measure.real]
    exact ENNReal.toReal_pos (physical_windows hp (by norm_num) (by norm_num)).ne' (measure_ne_top _ _)
  let d := min (∫ x,A x ∂ν) (∫ x,D x ∂ν)/2
  have hd : 0<d := half_pos (lt_min hA hD)
  have hdA : d<∫ x,A x ∂ν := (half_lt_self (lt_min hA hD)).trans_le (min_le_left _ _)
  have hdD : d<∫ x,D x ∂ν := (half_lt_self (lt_min hA hD)).trans_le (min_le_right _ _)
  obtain ⟨B,hB,hpeak⟩ := SupportLogConcavePeak.uniform_peak (c:=c) (show 0<d/4 by positivity)
  obtain ⟨η,hη,hgap⟩ := affinity_gap hp ha
  obtain ⟨W,hWm,hWi,hW,k,hk,hcompare⟩ := SupportLogConcaveExclusion.uniform_comparison ν
    (physical_ae_positive hp) hfm hfi (physicalLog_continuousOn p)
    (strictConvex_subunit hp ha).convexOn hB hη
  let δ := min (1/2) η
  have hδ : 0<δ := lt_min (by norm_num) hη
  have hfin (s' : IIDSample P ν) (n : ℕ) (w : Ω) (g : ℝ→ℝ) :
      empiricalMean s' g n w=(∑ i : Fin n,g (s'.obs i w))/n := by
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ g (s'.obs i w)) n]
    simp [empiricalMean,smul_eq_mul,div_eq_mul_inv,mul_comm]
  have hdiff (n : ℕ) (w : Ω) (q : V) :
      meanGap s logDensity p n w q=empiricalMean t f n w-empiricalMean t (physicalLog q) n w := by
    unfold meanGap empiricalMean
    simp only [hobs,f,physicalLog,log_exp,smul_eq_mul,Finset.sum_sub_distrib]
    change _ = _
    ring
  have hgood : ∀ᵐ w ∂P,∀ᶠ n in atTop,∀ q∈positiveDomain,1≤q 2 →
      δ≤meanGap s logDensity p (n+1) w q := by
    filter_upwards [t.empiricalMean_tendsto_ae hAm hAi,t.empiricalMean_tendsto_ae hDm hDi,
      t.empiricalMean_tendsto_ae hfm hfi,t.empiricalMean_tendsto_ae hWm hWi,gc_ae t] with w h1 h2 hfL hWL hGC
    have hL : c+1/2<∫ x,f x ∂ν := by dsimp [c]; linarith
    have hW' : (∫ x,W x ∂ν)<η/2 := hW.trans (by linarith)
    filter_upwards [(h1.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hdA),
      (h2.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hdD),
      (hfL.comp (tendsto_add_atTop_nat 1)).eventually (Ioi_mem_nhds hL),
      (hWL.comp (tendsto_add_atTop_nat 1)).eventually (Iio_mem_nhds hW'),
      hGC.eventually (Iio_mem_nhds hk)] with n hn1 hn2 hn3 hn4 hn5
    intro q hq hq2
    let μ : Measure ℝ := empiricalMeasure (fun i ↦ t.obs i w) n
    let : IsProbabilityMeasure μ := inferInstanceAs (IsProbabilityMeasure (empiricalMeasure (fun i ↦ t.obs i w) n : Measure ℝ))
    let g := physicalLog q
    have hgm : Measurable g := physicalLog_measurable q
    have hF := integral_empirical_eq t w n hfm
    have hG := integral_empirical_eq t w n hgm
    have hWμ := integral_empirical_eq t w n hWm
    have hpos (i : ℕ) : 0<t.obs i w := by rw [hobs]; positivity
    have hdev := positive_deviation (fun i : Fin (n+1) ↦ t.obs i w) hd
      (by rw [← hfin]; exact hn1.le) (by rw [← hfin]; exact hn2.le)
    by_cases hc : c≤empiricalMean t g (n+1) w
    · have hP := hpeak (fun i : Fin (n+1) ↦ t.obs i w) (Nat.succ_pos n) g
        (fun i ↦ hpos i) (concave_superunit hq hq2) (physical_integrable hq).1
        (physical_integrable hq).2 hdev (by rw [← hfin]; exact hc)
      have hComp := hcompare μ (positive_empirical _ _ hpos)
        (integrable_empirical _ _ hfm) (integrable_empirical _ _ hWm)
        (by rw [hWμ]; exact hn4) hn5 g hgm (integrable_empirical _ _ hgm)
        (concave_superunit hq hq2) hP (ratio_integrals hp hq).1 (hgap q hq hq2)
      rw [hF,hG] at hComp
      rw [hdiff]
      exact (min_le_right _ _).trans (by linarith)
    · rw [hdiff]
      have H : c+1/2<empiricalMean t f (n+1) w := hn3
      exact (min_le_left _ _).trans (by linarith [lt_of_not_ge hc])
  let G (n : ℕ) : Set Ω := {w | ∀ q∈positiveDomain,1≤q 2 → δ≤meanGap s logDensity p n w q}
  have hGm (n : ℕ) : NullMeasurableSet (G n) P := by
    let U : Set (Fin n→ℝ) := {y | ∃ q∈positiveDomain,1≤q 2 ∧
      GenBetaConditionalHeldLower.meanLL y p-GenBetaConditionalHeldLower.meanLL y q<δ}
    have hU : IsOpen U := by
      have he : U=⋃ q∈{q : V | q∈positiveDomain ∧ 1≤q 2},
        {y : Fin n→ℝ | GenBetaConditionalHeldLower.meanLL y p-GenBetaConditionalHeldLower.meanLL y q<δ} := by
        ext y
        simp only [U,mem_setOf_eq,mem_iUnion,exists_prop]
        constructor
        · rintro ⟨q,hq,hq2,h⟩; exact ⟨q,⟨hq,hq2⟩,h⟩
        · rintro ⟨q,⟨hq,hq2⟩,h⟩; exact ⟨q,hq,hq2,h⟩
      rw [he]
      exact isOpen_iUnion fun q ↦ isOpen_iUnion fun _ ↦ isOpen_lt
        ((GenBetaConditionalHeldLower.meanLL_continuous p).sub (GenBetaConditionalHeldLower.meanLL_continuous q)) continuous_const
    have he : (G n)ᶜ=(fun w ↦ fun i : Fin n ↦ s.obs i w) ⁻¹' U := by
      ext w
      simp only [G,U,mem_compl_iff,mem_setOf_eq,mem_preimage,not_forall,not_le]
      simp only [GenBetaConditionalHeldLower.meanLL_eq,meanGap,exists_prop]
    have H : NullMeasurableSet (G n)ᶜ P := by
      rw [he]
      exact (AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).nullMeasurableSet_preimage hU.measurableSet
    simpa using H.compl
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply (tendsto_add_atTop_iff_nat 1).mp
    exact nullEvent_failure (fun n ↦ hGm (n+1)) hgood
  exact ⟨δ/2,half_pos hδ,G,hG,fun n w hw q hq ↦
    (half_lt_self hδ).trans_le (hw q hq.1 hq.2)⟩

end Asymptotics.GenBetaSuperunitConfine
