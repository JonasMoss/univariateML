module

public import PaperLib.Statistics.Nonparametric.EmpiricalCdf
import Mathlib.MeasureTheory.Integral.Layercake
import Mathlib.Analysis.Convex.Topology

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.SupportIntervalUniform

theorem interval_upper (μ ν : Measure ℝ) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    [NullSingletonClass ν] {A : Set ℝ} (hc : Convex ℝ A) (hl : BddBelow A) (hu : BddAbove A) :
    μ.real A ≤ ν.real A+2*kolmogorovSmirnovDist μ ν := by
  by_cases hA : A.Nonempty
  · let a := sInf A
    let b := sSup A
    have hab : a≤b := le_trans (csInf_le hl hA.choose_spec) (le_csSup hu hA.choose_spec)
    have hsub : A⊆Icc a b := subset_Icc_csInf_csSup hl hu
    have hsub' : Ioo a b⊆A := (hc.isConnected hA).Ioo_csInf_csSup_subset hl hu
    have hν : ν.real (Ioc a b) ≤ ν.real A := by
      have he : ν (Ioc a b)=ν (Ioo a b) := by
        have h : Ioc a b \ Ioo a b ⊆ {b} := by
          intro x hx
          simp only [mem_diff,mem_Ioc,mem_Ioo,mem_singleton_iff] at hx ⊢
          linarith [hx.1.1,hx.1.2,show ¬x<b by exact fun h ↦ hx.2 ⟨hx.1.1,h⟩]
        apply le_antisymm
        · calc
            _ ≤ ν (Ioo a b ∪ {b}) := measure_mono (fun x hx ↦ by
              by_cases hh : x∈Ioo a b
              · exact Or.inl hh
              · exact Or.inr (h ⟨hx,hh⟩))
            _ ≤ ν (Ioo a b)+ν {b} := measure_union_le _ _
            _ = _ := by simp
        · exact measure_mono Ioo_subset_Ioc_self
      unfold Measure.real
      rw [he]
      exact ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono hsub')
    have hlim : Tendsto (fun c ↦ cdf ν b-cdf ν c+2*kolmogorovSmirnovDist μ ν)
        (𝓝[<] a) (𝓝 (cdf ν b-cdf ν a+2*kolmogorovSmirnovDist μ ν)) :=
      ((tendsto_const_nhds.sub ((ν.continuous_cdf_of_noAtoms.continuousAt (x:=a)).tendsto.mono_left
        nhdsWithin_le_nhds)).add_const _)
    have hle : μ.real A≤cdf ν b-cdf ν a+2*kolmogorovSmirnovDist μ ν := by
      apply ge_of_tendsto hlim
      filter_upwards [self_mem_nhdsWithin (s:=Iio a)] with c hc'
      have hc' : c<a := hc'
      have hAB : A⊆Ioc c b := fun x hx ↦ ⟨hc'.trans_le (hsub hx).1,(hsub hx).2⟩
      have h := abs_measureReal_Ioc_sub_le_two_mul_kolmogorovSmirnovDist μ ν (hc'.le.trans hab)
      rw [ν.measureReal_Ioc_eq_cdf_sub (hc'.le.trans hab)] at h
      have hM : μ.real A≤μ.real (Ioc c b) := ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono hAB)
      linarith [le_abs_self (μ.real (Ioc c b)-(cdf ν b-cdf ν c))]
    rw [← ν.measureReal_Ioc_eq_cdf_sub hab] at hle
    linarith
  · rw [Set.not_nonempty_iff_eq_empty.mp hA]
    simp [kolmogorovSmirnovDist_nonneg]

/-- Uniform upper discrepancy for bounded nonnegative functions with convex,
bounded superlevel sets. Layer cake needs no smoothness of the candidates. -/
theorem bounded_upper (μ ν : Measure ℝ) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    [NullSingletonClass ν] {f : ℝ→ℝ} (hf : Measurable f) {B : ℝ} (hB : 0<B)
    (h0 : ∀ x,0≤f x) (hb : ∀ x,f x≤B)
    (hconv : ∀ t>0,Convex ℝ {x | t<f x} ∧ BddBelow {x | t<f x} ∧ BddAbove {x | t<f x}) :
    (∫ x,f x ∂μ)≤(∫ x,f x ∂ν)+B*(2*kolmogorovSmirnovDist μ ν) := by
  have hi (ρ : Measure ℝ) [IsProbabilityMeasure ρ] : Integrable f ρ :=
    (integrable_const B).mono' hf.aestronglyMeasurable (ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs,abs_of_nonneg (h0 x)]; exact hb x)
  let L (ρ : Measure ℝ) (t : ℝ) := ρ.real {x | t<f x}
  have hL (ρ : Measure ℝ) [IsProbabilityMeasure ρ] :
      (∫ x,f x ∂ρ)=∫ t in Ioc 0 B,L ρ t := by
    rw [(hi ρ).integral_eq_integral_meas_lt (ae_of_all _ h0)]
    apply setIntegral_eq_of_subset_of_ae_sdiff_eq_zero measurableSet_Ioi.nullMeasurableSet Ioc_subset_Ioi_self
    filter_upwards with t ht
    have htz : B<t := by
      have ht1 := ht.1
      exact lt_of_not_ge (fun h ↦ ht.2 ⟨ht1,h⟩)
    have he : {x | t<f x}=∅ := eq_empty_iff_forall_notMem.mpr fun x hx ↦
      (not_lt_of_ge ((hb x).trans htz.le)) hx
    simp [L,he]
  have hLi (ρ : Measure ℝ) [IsProbabilityMeasure ρ] : IntegrableOn (L ρ) (Ioc 0 B) volume := by
    apply (integrableOn_const (by simp : volume (Ioc 0 B)≠⊤) (C:= (1:ℝ))).mono'
    · exact (Measurable.ennreal_toReal (Antitone.measurable fun _ _ h ↦
        measure_mono fun _ hx ↦ h.trans_lt hx)).aestronglyMeasurable
    · apply ae_of_all
      intro t
      rw [Real.norm_eq_abs,abs_of_nonneg (by positivity)]
      exact measureReal_le_one
  rw [hL μ,hL ν]
  have H := setIntegral_mono_on (hLi μ) ((hLi ν).add
    (integrableOn_const (by simp : volume (Ioc 0 B)≠⊤))) measurableSet_Ioc
    (fun t ht ↦ interval_upper μ ν (hconv t ht.1).1 (hconv t ht.1).2.1 (hconv t ht.1).2.2)
  change (∫ x in Ioc 0 B,L μ x)≤∫ x in Ioc 0 B,L ν x+2*kolmogorovSmirnovDist μ ν at H
  rw [integral_add (hLi ν) (integrableOn_const (by simp : volume (Ioc 0 B)≠⊤))] at H
  simpa [L,setIntegral_const,Real.volume_Ioc,Measure.real,ENNReal.toReal_ofReal hB.le,smul_eq_mul,mul_comm] using H

end Asymptotics.SupportIntervalUniform
