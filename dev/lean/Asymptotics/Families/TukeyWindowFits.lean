module

public import Asymptotics.Families.TukeySmoothWindow
public import Asymptotics.Families.TukeyScoreCondition
public import Asymptotics.Families.TukeyTrialConvex

set_option linter.style.header false

/-! # Global maximizers and their score conditions in the smooth Tukey window

All maximizers satisfy the same variational inequality on a common
event of probability tending to one. For a coordinate slice this forces
the free scores to vanish except possibly the shape score at the fitted
lower bound, where it is nonpositive.

## Deviations

These are necessary score conditions, without a sufficiency claim,
root-n approximation or limit for the bound selection probability.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory
open scoped InnerProductSpace

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p q : V} {k n : ℕ} {D : Set V} {r : ℝ} {x : Fin n → ℝ}

def Maximizer (D : Set V) (x : Fin n → ℝ) (q : V) : Prop :=
  q ∈ D ∧ IsMaxOn (fun z ↦ ∑ i, logE (x i) z) D q

theorem SmoothWindow.max_inside (hw : SmoothWindow p D r x)
    (hp : p ∈ D) (hm : Maximizer D x q) : ‖q - p‖ < r :=
  hw.inside q hm.1 ((hm.2 hp).trans (le_add_of_nonneg_right zero_le_one))

theorem SmoothWindow.variational (hw : SmoothWindow p D r x)
    (hp : p ∈ D) (hc : Convex ℝ D) (hm : Maximizer D x q) :
    ∀ z ∈ D, ⟪∑ i, gradient q (x i), z - q⟫_ℝ ≤ 0 := by
  have hq := (hw.max_inside hp hm).le
  obtain ⟨hs,hl⟩ := hw.regular q hq
  exact score_condition x hc hm.1 hs (by linarith) (hw.interior hq) hm.2

theorem SmoothWindow.slice_sign {e : Fin k ↪ Fin 3}
    (hw : SmoothWindow p (trialDomain e ∩ range (slice e p)) r x)
    (hp : p ∈ trialDomain e) (hm : Maximizer (trialDomain e ∩ range (slice e p)) x q) :
    ∀ i ∈ range e, (∑ j, gradient q (x j)) i = 0 ∨
      (i = 2 ∧ 0 ∈ range e ∧ q 2 = -1 ∧ (∑ j, gradient q (x j)) i ≤ 0) := by
  have hp' : p ∈ trialDomain e ∩ range (slice e p) :=
    ⟨hp, Held.freeTruth e p, by simp [slice,Held.chart]⟩
  have hl := (hw.regular q (hw.max_inside hp' hm).le).2
  exact trialSlice_score_sign e hm.1 (by linarith)
    (hw.variational hp' (trialSlice_convex e p) hm)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem attained_window {F : Type*} [MeasurableSpace F]
    (s : IIDSample P (law p)) (g : F → V) {S : Set V} (hD : D = S ∩ range g)
    {K : ℝ} (hw : Tendsto (fun n ↦ P {w | ¬ SmoothWindow p D (K * logWindow n)
      (fun i : Fin n ↦ s.obs i w)}) atTop (𝓝 0))
    (hm : ∃ m, Frechet.ExtendedMaximizes s (fun x z ↦ logE x (g z)) (g ⁻¹' S) m) :
    Tendsto (fun n ↦ P {w | ¬ (SmoothWindow p D (K * logWindow n)
      (fun i : Fin n ↦ s.obs i w) ∧ ∃ q, Maximizer D (fun i : Fin n ↦ s.obs i w) q)})
      atTop (𝓝 0) := by
  obtain ⟨m,hm⟩ := hm
  have hlim := hw.add hm
  rw [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards with n
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro w h
  by_contra h'
  obtain ⟨ha,hb⟩ := not_or.mp h'
  obtain ⟨hm',hmax⟩ := not_not.mp hb
  apply h
  refine ⟨not_not.mp ha,g (m.estimate n w),?_,?_⟩
  · rw [hD]
    exact ⟨hm',mem_range_self _⟩
  · intro q hq
    rw [hD] at hq
    obtain ⟨hq,z,rfl⟩ := hq
    change (∑ i : Fin n, logE (s.obs i w) (g z)) ≤
      ∑ i : Fin n, logE (s.obs i w) (g (m.estimate n w))
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) (g z)),
      Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) (g (m.estimate n w)))]
    exact hmax (show z ∈ g ⁻¹' S from hq)

theorem full_window_fits (hp : p ∈ fitDomain) (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    ∃ K > 0, Tendsto (fun n ↦ P {w | ¬ (SmoothWindow p fitDomain (K * logWindow n)
      (fun i : Fin n ↦ s.obs i w) ∧ ∃ q, Maximizer fitDomain (fun i : Fin n ↦ s.obs i w) q)})
      atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := full_smooth_window hp hl s
  exact ⟨K,hK,attained_window s id (S := fitDomain) (by simp) hw
    (full_global hp (by linarith) s).1⟩

theorem slice_window_fits (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e)
    (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    let D := trialDomain e ∩ range (slice e p)
    ∃ K > 0, Tendsto (fun n ↦ P {w | ¬ (SmoothWindow p D (K * logWindow n)
      (fun i : Fin n ↦ s.obs i w) ∧ ∃ q, Maximizer D (fun i : Fin n ↦ s.obs i w) q)})
      atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := slice_smooth_window e hp hl s
  exact ⟨K,hK,attained_window s (slice e p) rfl hw
    (slice_global e hp (by linarith) s).1⟩

end Asymptotics.TukeyLambdaRegular.Seam
