module

public import Asymptotics.Families.HuberTailLikelihood
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # Cutoff selection and log gain at normal truth

## Deviations

The standardized location and Gaussian scale are held fixed. The
search covers shifts at or above a fixed lower bound and the exact
normal face. Finitely many initial rows may be set to zero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

open LeftHuberNormalNoise LeftHuberNormalExperiment
open GB2Cubic (Window Paths width lo hi width_bounds width_lo width_hi width_strict
  width_continuous radius radius_pos radius_limit near width_near best best_max outcome)

variable {b : ℕ → ℝ} {T u v : ℝ}
local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Every finite cutoff on this half-line occurs in the compact window. -/
theorem cutoff_range {a c : ℝ} (ha : 0 < a) (hT : 0 < T) :
    cutoff a (shift T) ≤ c ↔
      ∃ s : Window, 0 < width T s ∧ cutoff a (shift (width T s)) = c := by
  constructor
  · intro h
    have ht : shift T ≤ (c-a)*a := by
      rw [cutoff,← le_sub_iff_add_le',div_le_iff₀ ha] at h
      exact h
    let u := exp (-((c-a)*a)/3)
    have hu : 0 < u := exp_pos _
    have ht' : u ≤ T := by
      rw [← log_le_log_iff hu hT]
      unfold u
      rw [log_exp]
      unfold shift at ht
      linarith
    let s : Window := ⟨2*u/T-1,by
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_le]
      constructor
      · linarith [show 0 < 2*u/T by positivity]
      · linarith [(div_le_iff₀ hT).mpr (by linarith : 2*u ≤ 2*T)]⟩
    have he : width T s = u := by unfold width s; dsimp; field_simp; ring
    refine ⟨s,he.symm ▸ hu,?_⟩
    rw [he,cutoff,shift,show log u = -((c-a)*a)/3 from log_exp _]
    field_simp
    ring
  rintro ⟨s,hs,rfl⟩
  exact cut_mono ha hs (width_bounds hT s).2

theorem fit_limit (hb : Base b) (hT : 0 < T) (sample : IIDSample P N) :
    let L := likelihood hb hT sample
    ∃ Q : ProbabilityMeasure Paths, CubicGaussian.Marginals (covariance T) Q ∧
      (∀ᵐ f ∂(Q : Measure Paths), 0 < (CubicGaussian.solution T 12 f).1 ∧
        0 < (CubicGaussian.solution T 12 f).2) ∧
      (∀ n, AEMeasurable (fun ω ↦ best (L n ω)) P) ∧
      ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
        Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
        TendstoInDistribution (fun n ω ↦ outcome T (L n ω) (a n ω)) atTop
          (CubicGaussian.solution T 12) (fun _ ↦ P) (Q : Measure Paths) := by
  intro L
  obtain ⟨Q,hm,hL⟩ := likelihood_limit hb hT sample
  exact ⟨Q,hm,CubicGaussian.positive (conditions hb hT) hm hT (by norm_num),
    CubicGaussian.report_of_path_limit (conditions hb hT) (by norm_num) hT hm hL⟩

/-- Shift and gain for any measurable maximizer. The reported shift is
zero on the exact normal face by the convention log 0 = 0. -/
theorem shift_limit (hb : Base b) (hT : 0 < T) (sample : IIDSample P N) :
    let L := likelihood hb hT sample
    ∃ Q : ProbabilityMeasure Paths, CubicGaussian.Marginals (covariance T) Q ∧
      ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
        Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
        TendstoInDistribution (fun n ω ↦ (shift (width T (a n ω)),L n ω (a n ω))) atTop
          (Prod.map shift id ∘ CubicGaussian.solution T 12) (fun _ ↦ P) (Q : Measure Paths) := by
  intro L
  obtain ⟨Q,hm,hpos,_,h⟩ := fit_limit hb hT sample
  refine ⟨Q,hm,fun a ha hmax ↦ ?_⟩
  apply (h a ha hmax).comp_of_ae_continuousAt_eval
    (by unfold shift; fun_prop : Measurable (Prod.map shift (id : ℝ → ℝ)))
  filter_upwards [hpos] with f hf
  change ContinuousAt (fun x : ℝ × ℝ ↦ (-3 * log x.1,x.2)) _
  exact (continuousAt_const.mul (continuousAt_fst.log hf.1.ne')).prodMk_nhds continuousAt_snd

theorem beat_truth (hb : Base b) (hT : 0 < T) (sample : IIDSample P N) :
    Tendsto (fun n ↦ P {ω | ∀ c : ℝ, cutoff (b n) (shift T) ≤ c →
      (∑ i ∈ Finset.range n,gain c (sample.obs i ω)) ≤ 0}) atTop (𝓝 0) := by
  obtain ⟨M,hm,hL⟩ := likelihood_limit hb hT sample
  let F := {f : Paths | ∀ s, f s ≤ 0}
  have hf : IsClosed F := by
    simp only [F,ofPred_forall]
    exact isClosed_iInter fun s ↦ isClosed_le (continuous_eval_const s) continuous_const
  have h0 : (M : Measure Paths).map (fun f ↦ f + CubicGaussian.penalty T 12) F = 0 := by
    rw [Measure.map_apply_of_aemeasurable hL.aemeasurable_limit hf.measurableSet]
    apply measure_eq_zero_iff_ae_notMem.mpr
    filter_upwards [CubicGaussian.positive (conditions hb hT) hm hT (by norm_num)] with f hg
    exact fun h ↦ hg.2.not_ge (h _)
  have hl := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hL.tendsto hf
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro ε hε
  have he := eventually_lt_of_limsup_lt (hl.trans_lt (h0.trans_lt hε))
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (likelihood hb hT sample n)) F)
      from ⟨⊤,.of_forall fun _ ↦ le_top⟩)
  filter_upwards [he,likelihood_eq hb hT sample,hb.1.eventually (eventually_gt_atTop 0)]
    with n hn heq hn'
  change (P.map (likelihood hb hT sample n)) F < ε at hn
  rw [Measure.map_apply_of_aemeasurable (hL.forall_aemeasurable n) hf.measurableSet] at hn
  refine lt_of_le_of_lt (measure_mono ?_) hn
  intro ω hw s
  rcases (width_bounds hT s).1.eq_or_lt with hz|hp
  · exact (likelihood_zero hb hT sample n ω hz.symm).le
  rw [heq ω s hp]
  exact hw _ (cut_mono hn' hp (width_bounds hT s).2)

end
end Asymptotics.HuberTail
end
