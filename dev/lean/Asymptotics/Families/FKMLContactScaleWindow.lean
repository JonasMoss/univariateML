module

public import Asymptotics.Families.FKMLContactScaleCore
public import Asymptotics.Families.FKMLContactScaleTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Averaging the intermediate FKML scale scores

The empirical score has the same first-order mean at probabilities
obtained by contracting the scale through any part of a small step.
Different observations may use different intermediate scales.

## Deviations
Held location and shapes, left contact, opposite shape below one.
The complementary probabilities must be at least half their initial
values. The conclusion holds with high probability at fixed truth.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t ε : ℝ}

private theorem sample_average {f : ℝ → ℝ} (hi : Integrable f unitLaw) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, |(∑ j ∈ Finset.range i.1, f (s.obs j i.2)) -
      i.1 * ∫ p, f p ∂unitLaw| ≤ i.1 * ε := by
  let g := hi.aemeasurable.mk f
  have hfg : f =ᵐ[unitLaw] g := hi.aemeasurable.ae_eq_mk
  have ho : ∀ᶠ i in highProbability P, ∀ j, f (s.obs j i.2) = g (s.obs j i.2) := by
    apply highProbability_of_ae
    filter_upwards with n
    refine ae_all_iff.mpr fun j ↦ ae_of_ae_map (s.law j).aemeasurable
      (p:=fun u ↦ f u = g u) ?_
    rwa [(s.law j).map_eq]
  filter_upwards [ho,s.empiricalMean_highProbability hi.aemeasurable.measurable_mk
    (hi.congr hfg) he,highProbability_atTop P (eventually_gt_atTop 0)] with i hi' h hn
  have hn' : 0 < (i.1 : ℝ) := by positivity
  simp_rw [hi', integral_congr_ae hfg]
  rw [empiricalMean,smul_eq_mul] at h
  have hh := mul_le_mul_of_nonneg_left h.le hn'.le
  rwa [← abs_of_pos hn',← abs_mul,abs_of_pos hn',mul_sub,mul_inv_cancel_left₀ hn'.ne'] at hh

theorem scale_mean_window (ht : t ∈ Ico (-1 : ℝ) 1) (he : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ u : ℕ → ℝ,
      (∀ j < i.1, let p := s.obs j i.2;
                   p ∈ Ioo (0 : ℝ) 1 ∧ u j ∈ Ioo (0 : ℝ) 1 ∧
                   1 / 2 * (1 - p) ≤ 1 - u j ∧
                   ∃ σ ∈ Icc (1 - δ) 1, physical ((1,σ),1,t) (u j) = gap 1 t p) →
      |(∑ j ∈ Finset.range i.1, scaleScore 1 t (u j)) + i.1 / 2| ≤ i.1 * ε := by
  have he' : 0 < ε/4 := by positivity
  obtain ⟨H,hH,hb⟩ := scale_envelope ht.2 (by norm_num : (0:ℝ)<1/2)
  have hs := scale_integrable ht
  let B := fun p ↦ H p + |scaleScore 1 t p|
  have hi : Integrable B unitLaw := hH.add hs.abs
  obtain ⟨d,hd,_,htail⟩ := outside_small hi he'
  have ho : Integrable (outside d B) unitLaw := hi.indicator measurableSet_Icc.compl
  have hcore := fitted_score_core_at ht he' hd (fun _ ↦ scaleScore 1 t)
    (fun p hu ↦ (scale_continuous (r:=t) hu).comp (x:=(t,p)) (f:=Prod.snd) continuousAt_snd)
  have hq : Tendsto (fun σ : ℝ ↦ ((1,σ),1,t)) (𝓝 1) (𝓝 (trueParam 1 t)) :=
    (show Continuous (fun σ : ℝ ↦ (((1,σ),1,t) : Chart)) by fun_prop).tendsto 1
  obtain ⟨b,hb',hclose⟩ := Metric.eventually_nhds_iff.mp (hq.eventually hcore)
  refine ⟨min (b/2) (1/2),by positivity,?_⟩
  filter_upwards [sample_average s hs he',sample_average s ho he'] with i h₁ h₂ u hu
  have hlocal (j : ℕ) (hj : j ∈ Finset.range i.1) :
      |scaleScore 1 t (u j) - scaleScore 1 t (s.obs j i.2)| ≤
        ε/4 + outside d B (s.obs j i.2) := by
    obtain ⟨hp,hv,hs',σ,hσ,hx⟩ := hu j (Finset.mem_range.mp hj)
    by_cases hc : s.obs j i.2 ∈ core d
    · have hσ₀ : 0 < σ := by linarith [hσ.1,min_le_right (b/2) (1/2:ℝ)]
      have hσ₁ : dist σ 1 < b := by
        rw [Real.dist_eq,abs_lt]
        constructor <;> linarith [hσ.1,hσ.2,min_le_left (b/2) (1/2:ℝ)]
      rw [outside,indicator_of_notMem (notMem_compl_iff.mpr hc),add_zero]
      exact (hclose hσ₁ _ hc _ hv ⟨hσ₀,⟨by norm_num,le_rfl⟩,ht.1,ht.2.le⟩
        (by rw [true_gap one_pos]; exact hx)).le
    rw [outside,indicator_of_mem (mem_compl hc)]
    apply (abs_sub _ _).trans
    unfold B
    linarith only [he,hb _ hp _ hv t ⟨ht.1,le_rfl⟩ hs']
  have hsum := (Finset.abs_sum_le_sum_abs _ (Finset.range i.1)).trans (Finset.sum_le_sum hlocal)
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul] at hsum
  rw [scale_mean ht] at h₁
  have ht' := mul_le_mul_of_nonneg_left htail.le (Nat.cast_nonneg (α:=ℝ) i.1)
  rw [abs_le] at h₁ h₂ hsum ⊢
  constructor <;> linarith only [h₁,h₂,hsum,ht']

end Asymptotics.FKMLContact
