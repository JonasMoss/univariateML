module

public import Asymptotics.Families.GenBetaSoftFit
public import Asymptotics.Basic.RelativeArgmax
public import Asymptotics.Families.GenBetaSoftExclude

set_option linter.style.header false

/-! # Tightness and simultaneous localization at shifted exponential truth

A comparison with truth controls every finite candidate that can win.
At the sample scale a comparison with the sharp fit at the same rate
separates positive widths from zero and bounds their upper tail.

## Deviations

The preliminary localization premise concerns all finite competitors.
The estimator is a measurable maximizing choice on events of probability
tending to one.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open ProbabilityTheory Face LeftGammaRace
open scoped ENNReal
variable {n : ℕ} {r c : ℝ} {x : Fin n → ℝ} {v : ℝ × ℝ} {q : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (expMeasure r)} {m : EstimatorSequence Ω (ℝ × ℝ)}
  {Q : EstimatorSequence Ω ℝ}

def Preliminary (s : IIDSample P (expMeasure r)) (c : ℝ) : Prop :=
  ∀ A : ℝ, ∀ ε > 0, ∀ᶠ i in highProbability P,
    ∀ a p q : ℝ, 0 < a → 0 < p → 0 < q →
      (∑ j : Fin i.1, (log r - r * s.obs j i.2)) ≤
        sample (fun j : Fin i.1 ↦ c + s.obs j i.2) a p q →
        A ≤ a ∧ |p * a - r| < ε

theorem sharp_close (hr : 0 < r) (s : IIDSample P (expMeasure r)) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, |Threshold.exponentialShape s i.1 i.2 - r| < ε := by
  simpa only [highProbability_iff, not_lt, Real.dist_eq] using
    tendstoInMeasure_iff_dist.mp (sharp_consistent hr s) ε he

omit [IsProbabilityMeasure P] in
theorem Global.feasible (hw : Global s c m Q) (hr : 0 < r) :
    ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ profileDomain := by
  filter_upwards [hw, highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with i hi hn
  exact (hi hn).domain hr

theorem Global.close (hw : Global s c m Q) (hr : 0 < r) (hl : Preliminary s c)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, |(m.estimate i.1 i.2).1 - r| < ε := by
  filter_upwards [hw, hl 0 ε he, sharp_close hr s he, positive_data s,
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with i hi hf hs hx hn
  rcases hi hn with ⟨hp, hz, hb⟩ | ⟨a, p, ha, hp, hq, hv, hb⟩
  · have h := sharp_rate_sample_of hn hr s i.2 hp (fun A hA ↦ by
      simpa only [← hz, Prod.mk.eta] using hb.1 A hA)
    rw [h]
    exact hs
  · rw [hv]
    exact (hf a p _ ha hp hq ((sharp_truth hn hr hx).trans (hb.1 _ hr))).2

theorem Global.consistent (hw : Global s c m Q) (hr : 0 < r) (hl : Preliminary s c) :
    Consistent P (fun n ω ↦ (m.estimate n ω).1) r := by
  apply tendstoInMeasure_iff_dist.mpr
  intro ε he
  simpa only [not_lt, Real.dist_eq] using highProbability_iff.mp (hw.close hr hl he)

omit [IsProbabilityMeasure P] in
theorem Global.collar (hw : Global s c m Q) (hr : 0 < r) (hl : Preliminary s c) (A : ℝ) :
    ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1, (m.estimate i.1 i.2).2 = 0 ∨
      ∃ a ≥ A, ∃ p q, Competitive hn r c (fun j ↦ s.obs j i.2) a p q ∧
        (m.estimate i.1 i.2).2 = i.1 * r / a := by
  filter_upwards [hw, hl A (r/100) (by positivity), positive_data s] with i hi hf hx hn
  rcases hi hn with ⟨_, hz, _⟩ | ⟨a, p, ha, hp, hq, hv, hb⟩
  · exact .inl hz
  have h := hf a p _ ha hp hq ((sharp_truth hn hr hx).trans (hb.1 _ hr))
  have h' := abs_lt.mp h.2
  exact .inr ⟨a, h.1, p, _, ⟨hx, hp, hq, by linarith, by linarith, hb.1 _ (mul_pos hp ha)⟩,
    congrArg Prod.snd hv⟩

omit [IsProbabilityMeasure P] in
theorem Global.gap (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c)
    (hl : Preliminary s c) :
    ∀ᶠ i in highProbability P, (m.estimate i.1 i.2).2 = 0 ∨ 1/2 ≤ (m.estimate i.1 i.2).2 := by
  obtain ⟨A, hA⟩ := eventually_atTop.mp (width_condition hr hc)
  filter_upwards [hw.collar hr hl A, highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
    with i hi hn
  rcases hi hn with hz | ⟨a, ha, p, q, hb, he⟩
  · exact Or.inl hz
  exact Or.inr (le_trans (by norm_num : (1:ℝ)/2 ≤ 1) (((hA a ha).2.2 hn hb).1.le.trans he.ge))

theorem Global.tight (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c)
    (hl : Preliminary s c) :
    BoundedInProbability P (fun n ω ↦ (m.estimate n ω).2) := by
  obtain ⟨A, _, hA⟩ := width_tail (P := P) hr hc
  intro η hη
  have ht : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (8400 / (r * M))) atTop (𝓝 0) := by
    simpa using (ENNReal.tendsto_ofReal (tendsto_const_nhds (x := (8400 : ℝ)) |>.div_atTop
      (tendsto_id.const_mul_atTop hr)))
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨M, hM, hm⟩ := ((eventually_gt_atTop (0 : ℝ)).and (ht.eventually (gt_mem_nhds hη'))).exists
  refine ⟨r * M, by positivity, ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℕ),
    (highProbability_iff.mp (hw.collar hr hl A)).eventually (gt_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add he ((hA s hn hM).trans_lt hm)).trans_le (ENNReal.add_halves η).le)
  intro ω ho
  change r * M < ‖(m.estimate n ω).2‖ at ho
  apply or_iff_not_imp_left.mpr
  intro hf
  rcases (not_not.mp hf) hn with hz | ⟨a, ha, p, q, hb, hv⟩
  · rw [hz, norm_zero] at ho
    exact False.elim ((by positivity : 0 < r * M).not_ge ho.le)
  refine ⟨a, ha, p, q, hb, fun hx ↦ ho.not_ge ?_⟩
  rw [hv, Real.norm_eq_abs, abs_of_pos (lt_trans zero_lt_one hx.1)]
  exact hx.2

theorem preliminary (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    Preliminary s c := by
  intro A ε he
  filter_upwards [finite_localize hr hc s A he] with i hi a p q ha hp hq h
  let v : EuclideanSpace ℝ (Fin 3) := WithLp.toLp 2 ![a, p, q]
  refine hi v ⟨ha, hp, hq⟩ ?_
  rw [← Fin.sum_univ_eq_sum_range (f := fun j ↦ log r - r * s.obs j i.2),
    ← Fin.sum_univ_eq_sum_range
      (f := fun j ↦ GenBetaSuperunitShape.physicalLog v (c + s.obs j i.2))]
  exact h

theorem Global.window (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c)
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1, (m.estimate i.1 i.2).2 ≤ R →
      ∀ A ∈ Ioc (0 : ℝ) R, ∀ t ∈ Icc (0 : ℝ) R,
        profiled hn r (fun j ↦ s.obs j i.2) (A, t) ≤
          profiled hn r (fun j ↦ s.obs j i.2) (m.estimate i.1 i.2) + ε := by
  filter_upwards [hw, positive_data s, hw.close hr (preliminary hr hc s) hr,
    highProbability_atTop P (window_comparison hr hc (show 0 < R + 2*r by positivity) he)]
    with i hi hx h hi' hn ht A hA t hτ
  exact hi' hn _ hx _ _ (hi hn) (by linarith [(abs_lt.mp h).2]) (by linarith)
    A ⟨hA.1, by linarith [hA.2]⟩ t ⟨hτ.1, by linarith [hτ.2]⟩

end
end Asymptotics.GenBetaSoft
end
