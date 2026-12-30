module

public import Asymptotics.Families.FKMLContactClearanceScore
public import Asymptotics.Families.FKMLContactScaleWindow
public import Asymptotics.Families.FKMLContactLocationMean
import all Asymptotics.Families.FKMLContactScaleWindow
import all Asymptotics.Families.FKMLContactLocationMean
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Averaging smooth FKML spatial scores at moving fits

At the true chart the smooth spatial score has mean one half in both
directions. Compact continuity and an integrable envelope on the true
uniform probabilities give a uniform empirical comparison.

## Deviations
The opposite shape is below one. This comparison takes a bound on
the observed smooth terms as input.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

private theorem smooth_mean (ht : t ∈ Ico (-1 : ℝ) 1) (l : Bool) :
    Integrable (smooth l 1 t) unitLaw ∧ (∫ u, smooth l 1 t u ∂unitLaw) = 1/2 := by
  cases l
  · have he : smooth false 1 t = fun p ↦ -scaleScore 1 t p := by
      funext p
      simp [smooth,multiplier,scaleScore,locationScore,contribution]
      ring
    rw [he,integral_neg,scale_mean ht,neg_neg]
    exact ⟨(scale_integrable ht).neg,rfl⟩
  have he : smooth true 1 t = locationScore 1 t := by
    funext p
    simp [smooth,multiplier,locationScore,contribution]
  rw [he]
  obtain ⟨H,_,hi,hb⟩ := location_bound ht.2
  have hloc : Integrable (locationScore 1 t) unitLaw := by
    have hm : Measurable (locationScore 1 t) := by unfold locationScore contribution; fun_prop
    apply hi.mono' hm.aestronglyMeasurable
    unfold unitLaw
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    exact hb p hp p ⟨hp.1.le,hp.2⟩ le_rfl
  exact ⟨hloc,location_mean ht.2 hloc⟩

private theorem smooth_cont (l : Bool) {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : Chart × ℝ ↦ smooth l z.1.2.1 z.1.2.2 z.2) (trueParam 1 t,p) := by
  have hp' := sub_pos.mpr hp.2
  have h₀ := hp.1
  have hi : ContinuousAt (fun z : Chart × ℝ ↦ quantile z.1.2.1 z.1.2.2 z.2)
      (trueParam 1 t,p) := by
    unfold quantile
    exact ((tail_continuousAt (a:=t) (.inl hp')).comp (x:=(trueParam 1 t,p))
      (f:=fun z : Chart × ℝ ↦ (z.1.2.2,1-z.2))
      (by fun_prop)).sub ((tail_continuousAt (a:=1) (.inl hp.1)).comp (x:=(trueParam 1 t,p))
      (f:=fun z : Chart × ℝ ↦ (z.1.2.1,z.2)) (by fun_prop))
  have hh : ContinuousAt (fun z : Chart × ℝ ↦ contribution z.1.2.2 z.1.2.1 (1-z.2))
      (trueParam 1 t,p) := by
    simp only [contribution,sub_sub_cancel]
    have h₁ : ContinuousAt (fun z : Chart × ℝ ↦ 1-z.2) (trueParam 1 t,p) := by fun_prop
    have h₂ : ContinuousAt (fun z : Chart × ℝ ↦ z.1.2.2) (trueParam 1 t,p) := by fun_prop
    have h₃ : ContinuousAt (fun z : Chart × ℝ ↦ z.1.2.1) (trueParam 1 t,p) := by fun_prop
    have h₄ : ContinuousAt (fun z : Chart × ℝ ↦ z.2) (trueParam 1 t,p) := continuousAt_snd
    refine ((h₂.const_sub 1).mul (h₁.rpow (h₂.sub_const 2) (.inl hp'.ne'))).div
      (((h₁.rpow (h₂.sub_const 1) (.inl hp'.ne')).add
        (h₄.rpow (h₃.sub_const 1) (.inl hp.1.ne'))).pow 2) ?_
    simp only
    positivity
  cases l
  · exact continuousAt_const.add (hi.neg.mul hh)
  simpa [smooth,multiplier] using hh

private theorem smooth_core (ht : t ∈ Ico (-1 : ℝ) 1) (l : Bool) {d ε : ℝ}
    (hd : 0 < d) (he : 0 < ε) :
    ∀ᶠ q in 𝓝 (trueParam 1 t), ∀ p ∈ core d, ∀ v ∈ Ioo (0 : ℝ) 1, q ∈ domain →
      physical q v = gap 1 t p → |smooth l q.2.1 q.2.2 v - smooth l 1 t p| < ε := by
  have hU := ((isCompact_singleton (x:=trueParam 1 t)).prod
    (isCompact_Icc (a:=d) (b:=1-d))).uniformContinuousAt_of_continuousAt
    (fun z : Chart × ℝ ↦ smooth l z.1.2.1 z.1.2.2 z.2) (fun ⟨q,p⟩ h ↦ by
      obtain rfl := mem_singleton_iff.mp h.1
      exact smooth_cont l ⟨hd.trans_le h.2.1,h.2.2.trans_lt (sub_lt_self _ hd)⟩)
    (Metric.dist_mem_uniformity he)
  obtain ⟨δ,hδ,hclose⟩ := Metric.mem_uniformity_dist.mp hU
  filter_upwards [fitted_score_core_at ht hδ hd (fun _ v ↦ v)
    (fun _ _ ↦ continuousAt_snd),Metric.ball_mem_nhds _ hδ] with q hh hq p hp v hv hq' hx
  have h := hh p hp v hv hq' (by rwa [true_gap one_pos])
  have hm : dist (trueParam 1 t,p) (q,v) < δ := by
    rw [dist_comm,Prod.dist_eq,max_lt_iff,Real.dist_eq]
    exact ⟨hq,h⟩
  have h₁ : dist (smooth l 1 t p) (smooth l q.2.1 q.2.2 v) < ε := hclose hm ⟨mem_singleton _,hp⟩
  rwa [dist_comm,Real.dist_eq] at h₁

theorem smooth_window (ht : t ∈ Ico (-1 : ℝ) 1) (l : Bool)
    {H : ℝ → ℝ} (hH : Integrable H unitLaw) {ε : ℝ} (he : 0 < ε) :
    ∃ r > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ q ∈ domain,
      dist q (trueParam 1 t) < r → ∀ v : ℕ → ℝ,
      (∀ j < i.1, let p := s.obs j i.2;
                  v j ∈ Ioo (0 : ℝ) 1 ∧ physical q (v j) = gap 1 t p ∧
                  |smooth l q.2.1 q.2.2 (v j)| ≤ H p) →
      |(∑ j ∈ Finset.range i.1, smooth l q.2.1 q.2.2 (v j)) / i.1 - 1/2| ≤ ε := by
  have he' : 0 < ε/4 := by positivity
  obtain ⟨hs,hmean⟩ := smooth_mean ht l
  let B := fun p ↦ H p + |smooth l 1 t p|
  have hi : Integrable B unitLaw := hH.add hs.abs
  obtain ⟨d,hd,_,htail⟩ := outside_small hi he'
  have ho : Integrable (outside d B) unitLaw := hi.indicator measurableSet_Icc.compl
  obtain ⟨r,hr,hclose⟩ := Metric.eventually_nhds_iff.mp (smooth_core ht l hd he')
  refine ⟨r,hr,?_⟩
  filter_upwards [sample_average s hs he',sample_average s ho he',
    highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i h₁ h₂ hn q hq hnear v hv
  have hlocal (j : ℕ) (hj : j ∈ Finset.range i.1) :
      |smooth l q.2.1 q.2.2 (v j) - smooth l 1 t (s.obs j i.2)| ≤
        ε/4 + outside d B (s.obs j i.2) := by
    obtain ⟨hp,hx,hb⟩ := hv j (Finset.mem_range.mp hj)
    by_cases hc : s.obs j i.2 ∈ core d
    · rw [outside,indicator_of_notMem (notMem_compl_iff.mpr hc),add_zero]
      exact (hclose hnear _ hc _ hp hq hx).le
    rw [outside,indicator_of_mem (mem_compl hc)]
    apply (abs_sub _ _).trans
    unfold B
    linarith only [he,hb]
  have hsum := (Finset.abs_sum_le_sum_abs _ (Finset.range i.1)).trans (Finset.sum_le_sum hlocal)
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul] at hsum
  rw [hmean] at h₁
  have ht' := mul_le_mul_of_nonneg_left htail.le (Nat.cast_nonneg (α:=ℝ) i.1)
  have hn₀ : 0 < (i.1:ℝ) := Nat.cast_pos.mpr hn
  rw [abs_le] at h₁ h₂ hsum ⊢
  rw [le_sub_iff_add_le,le_div_iff₀ hn₀,sub_le_iff_le_add,div_le_iff₀ hn₀]
  constructor <;> linarith only [h₁,h₂,hsum,ht']

end Clearance
end Asymptotics.FKMLContact
