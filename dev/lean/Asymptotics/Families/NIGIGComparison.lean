module

public import Asymptotics.Families.NIGIGLocal
public import Asymptotics.Families.NIGIGNear
public import Asymptotics.Families.NIGIGCompetitor
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global comparison to the projected score at IG truth

A finite near maximizer is first confined to the oriented chart. Compare
its upper expansion to a bounded trial at the projected score. The latter
may have zero noise, in which case the translated inverse Gaussian is
approached in the finite parameter space.

## Deviations

The chart is centered and positively oriented. All four parameters are
free. We ask for 1/n accuracy in the total sample log likelihood.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGApprox
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion
open NIGDistinctEscape NIGSecondIGTrace NIGIGCompetitor Face

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def shift (h t : ℝ) (q : ℝ × ℝ × ℝ × ℝ) : V :=
  WithLp.toLp 2 ![q.1-h,q.2.1-t,q.2.2.1,q.2.2.2]

noncomputable def scaled (h t : ℝ) (m : EstimatorSequence Ω Param) (n : ℕ) (ω : Ω) :=
  √(n:ℝ) • shift h t (chart (m.estimate n ω))

noncomputable def projected (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  NIGNoiseDecision.fit (information h t) 3 (normalizedScore s (score h t) n ω)

theorem shift_continuous (h t : ℝ) : Continuous (shift h t) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

theorem scaled_measurable (h t : ℝ) (m : EstimatorSequence Ω Param) (n : ℕ) :
    Measurable (scaled h t m n) := by
  have hm : Measurable chart := by unfold chart; fun_prop
  exact ((shift_continuous h t).measurable.comp
    (hm.comp (m.measurable_estimate n))).const_smul (√(n:ℝ))

omit [IsProbabilityMeasure P] in
theorem reexpress (s : IIDSample P (law h t)) {p : Param}
    (hp : p ∈ feasible) (hb : 0 ≤ p.2.1) (n : ℕ) (ω : Ω) :
    ll s n ω (shift h t (chart p)) = sampleLogLikelihood s nigLog n ω p := by
  unfold ll sampleLogLikelihood
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  change logModel (h + ((chart p).1-h)) (t + ((chart p).2.1-t)) (chart p).2.2.1
    (chart p).2.2.2 (s.obs i ω) = _
  rw [add_sub_cancel,add_sub_cancel,logModel_chart hp hb]

private theorem trial_window (hh : 0 < h) (ht : 0 < t) {R : ℝ} (hR : 0 < R) :
    ∀ᶠ n : ℕ in atTop, ∀ v : V, ‖v‖ ≤ R → 0 ≤ v 3 →
      let u := (√(n:ℝ))⁻¹ • v
      0 < h+u 0 ∧ 0 < t+u 1 ∧ 0 ≤ u 3 ∧ u 3*(t+u 1) < 1 ∧
        u 2 ≤ R * (√(n:ℝ))⁻¹ := by
  have hs : Tendsto (fun n : ℕ ↦ (√(n:ℝ))⁻¹) atTop (𝓝 0) :=
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hr := hs.const_mul R
  rw [mul_zero] at hr
  have hrt := hr.mul (hr.const_add t)
  rw [zero_mul] at hrt
  filter_upwards [hr.eventually (gt_mem_nhds hh),hr.eventually (gt_mem_nhds ht),
    hrt.eventually (gt_mem_nhds zero_lt_one)] with n hn hn' hk v hv hd
  let u := (√(n:ℝ))⁻¹ • v
  have hu (i : Fin 4) : |u i| ≤ R * (√(n:ℝ))⁻¹ := by
    have hb : |v i| ≤ R := (PiLp.norm_apply_le v i).trans hv
    simp only [u,PiLp.smul_apply,smul_eq_mul,abs_mul,abs_of_nonneg
      (by positivity : 0 ≤ (√(n:ℝ))⁻¹)]
    rw [mul_comm]
    exact mul_le_mul_of_nonneg_right hb (by positivity)
  have ha : 0 ≤ u 3 := mul_nonneg (by positivity : 0 ≤ (√(n:ℝ))⁻¹) hd
  have hu' : 0 < t+u 1 := by linarith only [hn',(abs_le.mp (hu 1)).1]
  exact ⟨by change 0 < h+u 0; linarith only [hn,(abs_le.mp (hu 0)).1],hu',ha,
    lt_of_le_of_lt (mul_le_mul (abs_le.mp (hu 3)).2 (add_le_add_right (abs_le.mp (hu 1)).2 _)
      hu'.le (by positivity)) hk,(abs_le.mp (hu 2)).2⟩

variable (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t)) (m : EstimatorSequence Ω Param)
  (hm : Near s m)
include hh ht hm

local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

theorem comparison (R : ℝ) (hR : 0 < R) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ‖projected s i.1 i.2‖ ≤ R →
      0 ≤ scaled h t m i.1 i.2 3 ∧
      loss s i.1 i.2 (scaled h t m i.1 i.2) ≤ loss s i.1 i.2 (projected s i.1 i.2) +
        ε*(1+‖scaled h t m i.1 i.2‖^2) := by
  obtain ⟨δ,hδ,hup⟩ := upper hh ht s hε
  have hc : Tendsto (fun i ↦ shift h t (chart (m.estimate i.1 i.2))) (highProbability P)
      (𝓝 0) := by
    have hu := (shift_continuous h t).continuousAt.tendsto.comp (NIGIGNear.consistent hh ht s m hm)
    have he : shift h t (h,t,0,0) = 0 := by ext i; fin_cases i <;> simp [shift]
    rwa [he] at hu
  have hnear : ∀ᶠ z in highProbability P, m.estimate z.1 z.2 ∈ feasible ∧ ∀ p ∈ feasible,
      sampleLogLikelihood s nigLog z.1 z.2 p ≤
      sampleLogLikelihood s nigLog z.1 z.2 (m.estimate z.1 z.2) + (z.1:ℝ)⁻¹ := hm
  have hD := (hnear.and (NIGIGNear.localization hh ht s m hm one_pos)).and
    (hc.eventually (Metric.closedBall_mem_nhds (0 : V) hδ))
  refine highProbability_of_ae_imp hD ?_ ?_
  · intro n
    let J := information h t
    let F := NIGNoiseDecision.fit J 3
    have hc := NIGNoiseDecision.continuous_fit J 3
    let A := {w : V × V | ‖F w.1‖ ≤ R → 0 ≤ w.2 3 ∧
      criterion (op J) w.1 w.2 ≤ criterion (op J) w.1 (F w.1) + ε*(1+‖w.2‖^2)}
    have hA : MeasurableSet A := by
      simp only [A,imp_iff_not_or,not_le,Set.ofPred_or,Set.ofPred_and]
      have hF : Measurable F := hc.measurable
      unfold criterion
      apply MeasurableSet.union
      · apply measurableSet_lt <;> fun_prop
      apply MeasurableSet.inter <;> apply measurableSet_le <;> fun_prop
    exact (((scoreMoments hh ht).clt s).forall_aemeasurable n |>.prodMk
      (scaled_measurable h t m n).aemeasurable).nullMeasurable hA
  have hsmall : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  filter_upwards [hup,lan hh ht s hR,support_window hh ht s] with ω hu hl hw
  filter_upwards [hu,hl _ (half_pos hε),hw R hR,trial_window hh ht hR,
    hsmall.eventually (gt_mem_nhds (half_pos hε))] with n hu hl hw htr hsmall hd hv
  obtain ⟨⟨⟨hp,hfit⟩,_,hβ⟩,hd⟩ := hd
  let v := projected s n ω
  let u := shift h t (chart (m.estimate n ω))
  have hz : 0 ≤ u 3 := inv_nonneg.mpr ((abs_nonneg _).trans hp.2.le)
  have hu' := hu u (by simpa only [Metric.mem_closedBall,dist_zero_right] using hd) hz
  have hv3 : 0 ≤ v 3 := (NIGNoiseDecision.solution (information_posDef hh ht) 3 _).1
  have hl' := (abs_le.mp (hl v hv hv3)).1
  obtain ⟨hH,hT,hr,htr,hY⟩ := htr v hv hv3
  have hll : ll s n ω ((√(n:ℝ))⁻¹ • v) ≤ ll s n ω u + (n:ℝ)⁻¹ := by
    rw [show ll s n ω u = _ from reexpress s hp hβ n ω]
    exact likelihood_le hH hT hr htr (fun i ↦ s.obs i ω)
      (fun i hi ↦ hY.trans_lt (hw i hi)) hfit
  change 0 ≤ (√(n:ℝ) • u) 3 ∧ loss s n ω (√(n:ℝ) • u) ≤
    loss s n ω v + ε*(1+‖√(n:ℝ) • u‖^2)
  exact ⟨mul_nonneg (sqrt_nonneg _) hz,by linarith only [hu',hl',hll,hsmall]⟩

end Asymptotics.NIGIGApprox
