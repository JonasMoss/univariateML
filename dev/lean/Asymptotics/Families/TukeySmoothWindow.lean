module

public import Asymptotics.Families.TukeyLocalization
public import Asymptotics.Families.TukeySupportWindow

set_option linter.style.header false

/-! # One smooth region for all competitive Tukey fits

On the same event, a deterministic shrinking ball contains all trials
within one total log unit of truth, and even its boundary lies inside
the open support of every observation. The ball is ambient, so derivatives
there also describe the objective at a binding shape constraint.

## Deviations

The conclusions are pointwise in the true parameter. Analyticity for
each observation does not imply a uniform empirical Hessian limit.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k n : ℕ} {D : Set V} {r : ℝ}

/-- Deterministic event stated on the actual data vector. -/
structure SmoothWindow (p : V) (D : Set V) (r : ℝ) (x : Fin n → ℝ) : Prop where
  inside : ∀ q ∈ D, (∑ i, logE (x i) p) ≤ (∑ i, logE (x i) q) + 1 → ‖q - p‖ < r
  regular : ∀ q : V, ‖q - p‖ ≤ r → 0 < q 1 ∧ q 2 < 1 / 2
  tails : ∀ i, ∃ u ∈ Ioo (0 : ℝ) 1, physical p u = x i ∧
    ∀ q : V, ‖q - p‖ ≤ r →
      ∃ v ∈ Ioo (0 : ℝ) 1, physical q v = x i ∧ |v - u| < min u (1-u) / 2

variable {x : Fin n → ℝ} {q : V}

theorem SmoothWindow.interior (hw : SmoothWindow p D r x) (hq : ‖q - p‖ ≤ r) (i : Fin n) :
    ∃ v ∈ Ioo (0 : ℝ) 1, physical q v = x i := by
  obtain ⟨_,_,_,h⟩ := hw.tails i
  obtain ⟨v,hv,he,_⟩ := h q hq
  exact ⟨v,hv,he⟩

theorem SmoothWindow.analytic (hw : SmoothWindow p D r x) (hq : ‖q - p‖ ≤ r) (i : Fin n) :
    0 < density (x i) q ∧
      AnalyticAt ℝ (fun z : V × ℝ ↦ log (density z.2 z.1)) (q,x i) := by
  obtain ⟨hs,hl⟩ := hw.regular q hq
  obtain ⟨v,hv,he⟩ := hw.interior hq i
  have h : q 2 < 1 := by linarith
  rw [← he]
  exact ⟨(eventually_log_eq hs h hv).self_of_nhds.1,log_joint_analytic hs h hv⟩

omit [IsProbabilityMeasure P] in
theorem smooth_window_of_localization (hs : 0 < p 1) (hl : p 2 < 1 / 2)
    (s : IIDSample P (law p)) {K : ℝ} (hK : 0 < K)
    (hw : Tendsto (fun n ↦ P (AffinityWindow.Outside s density p D (K * logWindow n) n))
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬ SmoothWindow p D (K * logWindow n)
      (fun i : Fin n ↦ s.obs i w)}) atTop (𝓝 0) := by
  have hlim := hw.add (support_window hs hl s K hK)
  rw [zero_add] at hlim
  have he : ∀ᶠ q : V in 𝓝 p, 0 < q 1 ∧ q 2 < 1 / 2 :=
    ((PiLp.continuous_apply 2 _ 1).continuousAt.eventually (lt_mem_nhds hs)).and
      ((PiLp.continuous_apply 2 _ 2).continuousAt.eventually (gt_mem_nhds hl))
  obtain ⟨δ,hδ,hball⟩ := Metric.eventually_nhds_iff.mp he
  have ht : Tendsto (fun n ↦ K * logWindow n) atTop (𝓝 0) := by
    simpa using logWindow_tendsto.const_mul K
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [ht.eventually (gt_mem_nhds hδ)] with n hn
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro w hw'
  by_contra h
  obtain ⟨h1,h2⟩ := not_or.mp h
  refine hw' ⟨?_,?_,fun i ↦ (not_not.mp h2) i (Finset.mem_range.mpr i.isLt)⟩
  · intro q hq hfit
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) p),
      Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) q)] at hfit
    exact lt_of_not_ge fun hge ↦ h1 ⟨q,hq,hge,hfit⟩
  · intro q hq
    exact hball (by rw [dist_eq_norm]; exact hq.trans_lt hn)

theorem full_smooth_window (hp : p ∈ fitDomain) (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    ∃ K > 0, Tendsto (fun n ↦ P {w | ¬ SmoothWindow p fitDomain (K * logWindow n)
      (fun i : Fin n ↦ s.obs i w)}) atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := full_window hp hl s
  exact ⟨K,hK,smooth_window_of_localization hp.1 hl s hK hw⟩

theorem slice_smooth_window (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e)
    (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    ∃ K > 0, Tendsto (fun n ↦ P {w | ¬ SmoothWindow p (trialDomain e ∩ range (slice e p))
      (K * logWindow n) (fun i : Fin n ↦ s.obs i w)}) atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := slice_window e hp hl s
  exact ⟨K,hK,smooth_window_of_localization (trialDomain_wide e hp).1 hl s hK hw⟩

end Asymptotics.TukeyLambdaRegular.Seam
