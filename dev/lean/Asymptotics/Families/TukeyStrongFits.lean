module

public import Asymptotics.Local.ScoreMonotone
public import Asymptotics.Families.TukeyUniformHessian
public import Asymptotics.Families.TukeyStrongWindow

set_option linter.style.header false

/-! # Unique global fits below Tukey shape one half

With high probability the score decreases strongly throughout the same
ambient ball that contains all maxima. The variational condition then
rules out distinct global maximizers on any convex fitting slice.

## Deviations

This is a high probability assertion at each compatible truth. It does
not give uniqueness for every sample or eventual uniqueness almost surely.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {D : Set V} {k : ℕ}

omit [IsProbabilityMeasure P] in
theorem SmoothWindow.score_derivative {n : ℕ} {ω : Ω} {r : ℝ} (s : IIDSample P (law p))
    (hw : SmoothWindow p D r (fun i : Fin n ↦ s.obs i ω)) {q : V} (hq : ‖q - p‖ ≤ r) :
    HasFDerivAt (averageScore (fun i : Fin n ↦ s.obs i ω)) (meanHessian s n ω q) q := by
  have hd (i : ℕ) (hi : i ∈ Finset.range n) :
      DifferentiableAt ℝ (fun z ↦ gradient z (s.obs i ω)) q := by
    obtain ⟨hs,hl⟩ := hw.regular q hq
    obtain ⟨u,hu,he⟩ := hw.interior hq ⟨i,Finset.mem_range.mp hi⟩
    change physical q u = s.obs i ω at he
    rw [← he]
    exact gradient_differentiable hs (by linarith) hu
  have he : averageScore (fun i : Fin n ↦ s.obs i ω) =
      fun z ↦ empiricalMean s (gradient z) n ω := by
    funext z
    rw [averageScore,empiricalMean,Fin.sum_univ_eq_sum_range (fun i ↦ gradient z (s.obs i ω))]
  rw [he]
  exact (HasFDerivAt.fun_sum (u := Finset.range n) fun i hi ↦
    (hd i hi).hasFDerivAt).const_smul (n : ℝ)⁻¹

theorem strong_window_fits (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p))
    (hp : p ∈ D) (hc : Convex ℝ D) {K : ℝ} (hK : 0 < K)
    (hw : Tendsto (fun n ↦ P {ω | ¬ (SmoothWindow p D (K * logWindow n)
      (fun i : Fin n ↦ s.obs i ω) ∧ ∃ q, Maximizer D (fun i : Fin n ↦ s.obs i ω) q)})
      atTop (𝓝 0)) :
    ∃ c > 0, Tendsto (fun n ↦ P {ω | ¬ (StrongWindow p D (K * logWindow n) c
      (fun i : Fin n ↦ s.obs i ω) ∧ ∃! q, Maximizer D (fun i : Fin n ↦ s.obs i ω) q)})
      atTop (𝓝 0) := by
  obtain ⟨c,hc0,hc'⟩ := score_monotone (information_posDef hs hl)
  have hall := hw.add (uniform_hessian hs hl s K hK c hc0)
  rw [zero_add] at hall
  refine ⟨c,hc0,tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hall
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards with n
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hfail
  by_contra h
  obtain ⟨hw',hbad⟩ := not_or.mp h
  obtain ⟨ha,q,hq⟩ := not_not.mp hw'
  let B := Metric.closedBall p (K * logWindow n)
  have he (z : V) : z ∈ B ↔ ‖z - p‖ ≤ K * logWindow n := by
    unfold B
    rw [Metric.mem_closedBall,dist_eq_norm]
  have hm := hc' B (averageScore (fun i : Fin n ↦ s.obs i ω)) (meanHessian s n ω)
    (convex_closedBall _ _) (fun z hz ↦ ha.score_derivative s ((he z).mp hz))
    (fun z hz ↦ le_of_not_ge fun hh ↦ hbad ⟨z,(he z).mp hz,hh⟩)
  have hw'' : StrongWindow p D (K * logWindow n) c (fun i : Fin n ↦ s.obs i ω) :=
    ⟨ha,hc0,fun z hz t ht ↦ hm z ((he z).mpr hz) t ((he t).mpr ht)⟩
  exact hfail ⟨hw'',q,hq,fun _ hz ↦ hw''.unique hp hc hz hq⟩

theorem full_strong_fits (hp : p ∈ fitDomain) (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    ∃ K > 0, ∃ c > 0, Tendsto (fun n ↦ P {ω | ¬ (StrongWindow p fitDomain (K * logWindow n) c
      (fun i : Fin n ↦ s.obs i ω) ∧ ∃! q, Maximizer fitDomain (fun i : Fin n ↦ s.obs i ω) q)})
      atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := full_window_fits hp hl s
  exact ⟨K,hK,strong_window_fits hp.1 hl s hp fitDomain_convex hK hw⟩

theorem slice_strong_fits (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e)
    (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    let D := trialDomain e ∩ range (slice e p)
    ∃ K > 0, ∃ c > 0, Tendsto (fun n ↦ P {ω | ¬ (StrongWindow p D (K * logWindow n) c
      (fun i : Fin n ↦ s.obs i ω) ∧ ∃! q, Maximizer D (fun i : Fin n ↦ s.obs i ω) q)})
      atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := slice_window_fits e hp hl s
  have hp' : p ∈ trialDomain e ∩ range (slice e p) :=
    ⟨hp,Held.freeTruth e p,by simp [slice,Held.chart]⟩
  exact ⟨K,hK,strong_window_fits (trialDomain_wide e hp).1 hl s hp'
    (trialSlice_convex e p) hK hw⟩

end Asymptotics.TukeyLambdaRegular.Seam
