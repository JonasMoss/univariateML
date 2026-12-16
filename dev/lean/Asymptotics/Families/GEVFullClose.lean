module

public import Asymptotics.Families.GEVFullOpt
public import Asymptotics.Families.GEVUnitBalance
import all Asymptotics.Endpoint.GEVGlobalLimit
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Families.GEVHeldChord
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Localization of the fully free GEV profile

Consistency puts the exact winner in the negative shape chart. The
free-location contact alternative supplies the support condition for
profiling its distance scale.

## Deviations

The exponent, scale and endpoint are confined to a fixed neighborhood
with high probability. Profiling requires a positive power moment.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a e : ℝ}

theorem close_winner (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : FitsAt e fitDomain s M) {η : ℝ} (hη : 0 < η) :
    ∀ᶠ nw in highProbability P,
      let u := (chart (M.estimate nw.1 nw.2)).1 - e
      let b := UnitScale.exponent M nw.1 nw.2
      let r := (chart (M.estimate nw.1 nw.2)).2.1
      let m := Threshold.sampleMin s nw.1 nw.2
      let D := fun i : Fin nw.1 ↦ s.obs i nw.2
      1 ≤ b ∧ b < 1 + η ∧ |u| < η ∧ |r-a| < η ∧
        ((m + u = 0 ∧ b = 1) ∨ 0 < m + u) ∧
        (0 < moment D a u b → (r/a)^b = moment D a u b ∧
          ∀ x y : ℝ, 1 ≤ y → (∀ i, 0 < D i + x ∨ (D i + x = 0 ∧ y = 1)) →
            0 < moment D a x y → objective D a x y ≤ objective D a u b) := by
  let T := shiftedEstimator e M
  have hfit := centered_fits s M hf
  have hc := highProbability_tendsto
    (UnitScale.consistent ha s T Subset.rfl (UnitScale.truth_domain ha) hfit)
  have hchart : ContinuousAt chart (UnitScale.truth a) := by
    have hh : (UnitScale.truth a).2.2 ≠ 0 := by norm_num
    unfold chart
    fun_prop
  have ht := hchart.tendsto.comp hc
  rw [show chart (UnitScale.truth a) = (0,a,1) by simp [chart,div_neg_eq_neg_div]] at ht
  have hh : ∀ᶠ nw in highProbability P, T.estimate nw.1 nw.2 ∈ fitDomain ∧
      IsMaxOn (fitLikelihood (fun i : Fin nw.1 ↦ s.obs i nw.2)) fitDomain
        (T.estimate nw.1 nw.2) :=
    highProbability_of_ae (by
      filter_upwards [eventually_gt_atTop (1 : ℕ)] with n hn
      exact hfit n hn)
  filter_upwards [hh, UnitScale.score ha (UnitScale.full ha) s M hf one_pos,
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    ht.fst_nhds.eventually (Metric.ball_mem_nhds _ hη),
    ht.snd_nhds.fst_nhds.eventually (Metric.ball_mem_nhds _ hη),
    ht.snd_nhds.snd_nhds.eventually (Iio_mem_nhds (show (1 : ℝ) < 1+η by linarith))]
    with nw H hs hn hu hr hb'
  let p := T.estimate nw.1 nw.2
  let u := (chart (M.estimate nw.1 nw.2)).1 - e
  let b := UnitScale.exponent M nw.1 nw.2
  let r := (chart (M.estimate nw.1 nw.2)).2.1
  let m := Threshold.sampleMin s nw.1 nw.2
  let D := fun i : Fin nw.1 ↦ s.obs i nw.2
  change (chart p).1 ∈ Metric.ball (0 : ℝ) η at hu
  change (chart p).2.1 ∈ Metric.ball a η at hr
  rw [Metric.mem_ball, Real.dist_eq, sub_zero] at hu
  rw [Metric.mem_ball, Real.dist_eq] at hr
  have hξ : p.2.2 < 0 := hs.1
  have hb : 1 ≤ b := hs.2.elim (fun q ↦ q.2.ge) (fun q ↦ q.2.1.le)
  have hh' : (m + u = 0 ∧ b = 1) ∨ 0 < m + u := hs.2.imp_right (fun q ↦ q.1)
  simp only [p,T,shiftedEstimator,chart_shift] at hu
  refine ⟨hb, hb', hu, hr, hh', ?_⟩
  have hσ : 0 < p.2.1 := H.1.1
  have hrb : r = p.2.1 * b := by
    change -p.2.1 / p.2.2 = p.2.1 * (-1 / p.2.2)
    ring
  have hr0 : 0 < r := hrb.symm ▸ mul_pos hσ (one_pos.trans_le hb)
  apply winner D hn ha hr0 hb
  · have he := UnitScale.candidate_chart hξ
    rw [hrb, mul_div_cancel_right₀ _ (one_pos.trans_le hb).ne']
    simp only [p,T,shiftedEstimator,chart_shift] at he
    rw [show UnitScale.candidate p.2.1 u b = p from he]
    exact H.2
  obtain ⟨hl,_⟩ := UnivariateML.Endpoint.min_spec hn D
  have hme : m = UnivariateML.Endpoint.sampleMin hn D := Threshold.sampleMin_eq_fin s hn _
  rw [← hme] at hl
  intro i
  rcases hh' with ⟨h,hb₁⟩ | h
  · rcases (hl i).eq_or_lt with he | he
    · exact Or.inr ⟨by linarith, hb₁⟩
    exact Or.inl (by linarith)
  exact Or.inl (by linarith [hl i])

end Asymptotics.Endpoint.GEV.UnitFull

end
