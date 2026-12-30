module

public import Asymptotics.Families.GKTailSkewLimits

set_option linter.style.header false

/-!
# Attainment with skew as the only free parameter of g-and-k

At either end of the real skew axis every observation has an explicit
limiting log density. A finite maximum exists if and only if some finite
trial reaches both limiting values. Equality with the larger limit
is sufficient.

## Deviations

This equivalence isolates the two escape values. It does not give a
numerical test proving strict domination of all finite trials by a limit.
Scale, median and tail are fixed.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GKTail

noncomputable section


variable {p q : Param} {g z : ℝ}

variable {n : ℕ}

theorem continuous_skew (hp : p ∈ D) (x : ℝ) : Continuous (fun g ↦ L g x p) := by
  have hc (y : ℝ) : Continuous (fun g ↦ Q g p y) := by
    unfold Q forward
    dsimp only [GK.shape]
    fun_prop (disch := intros; positivity)
  have hi : Continuous (fun g ↦ inv g x p) := by
    apply continuous_iff_continuousAt.mpr
    intro g
    apply tendsto_order.2
    constructor
    · intro y hy
      have h : Q g p y < x := ((mono hp g) hy).trans_eq (eval_inv hp g x)
      filter_upwards [((hc y).tendsto g).eventually (Iio_mem_nhds h)] with a ha
      exact (mono hp a).lt_iff_lt.mp (lt_of_lt_of_eq ha (eval_inv hp a x).symm)
    · intro y hy
      have h : x < Q g p y := (eval_inv hp g x).symm.trans_lt ((mono hp g) hy)
      filter_upwards [((hc y).tendsto g).eventually (Ioi_mem_nhds h)] with a ha
      exact (mono hp a).lt_iff_lt.mp ((eval_inv hp a x).trans_lt ha)
  simp_rw [L_inv hp, score]
  apply Continuous.sub (by fun_prop)
  apply Continuous.log
  · unfold jac
    dsimp only [GK.shape]
    fun_prop (disch := intros; positivity)
  · exact fun a ↦ ((GK.regular a).positive hp.1 hp.2 _).ne'

private theorem attained_iff {f : ℝ → ℝ} {l r : ℝ} (hc : Continuous f)
    (hl : Tendsto (fun t ↦ f (-t)) atTop (𝓝 l))
    (hr : Tendsto f atTop (𝓝 r)) :
    (∃ v, IsGreatest (range f) v) ↔ ∃ g, max l r ≤ f g := by
  constructor
  · rintro ⟨_, ⟨g, rfl⟩, hm⟩
    exact ⟨g, max_le (le_of_tendsto hl (Eventually.of_forall fun t ↦ hm ⟨-t, rfl⟩))
      (le_of_tendsto hr (Eventually.of_forall fun t ↦ hm ⟨t, rfl⟩))⟩
  · rintro ⟨g, hg⟩
    by_cases h : ∀ y, f y ≤ f g
    · exact ⟨f g, ⟨g, rfl⟩, by rintro _ ⟨y, rfl⟩; exact h y⟩
    push Not at h
    obtain ⟨y, hy⟩ := h
    obtain ⟨hl', hr'⟩ := max_lt_iff.mp (hg.trans_lt hy)
    obtain ⟨M, hM⟩ := eventually_atTop.1
      (((hl.eventually (Iio_mem_nhds hl')).and
        (hr.eventually (Iio_mem_nhds hr'))).and (eventually_ge_atTop |y|))
    have hym : y ∈ Icc (-M) M := abs_le.mp (hM M le_rfl).2
    obtain ⟨z, _, hz⟩ := isCompact_Icc.exists_isMaxOn ⟨_, hym⟩ hc.continuousOn
    refine ⟨f z, ⟨z, rfl⟩, ?_⟩
    rintro _ ⟨w, rfl⟩
    by_cases hw : w ∈ Icc (-M) M
    · exact hz hw
    have hw' : f w < f y := by
      simp only [mem_Icc, not_and_or, not_le] at hw
      rcases hw with hw|hw
      · have hn : f (- -w) < f y := (hM (-w) (by linarith)).1.1
        simpa using hn
      · exact (hM w hw.le).1.2
    exact hw'.le.trans (hz hym)

def skewEnd (a : ℝ) (x : Fin n → ℝ) (p : Param) := ∑ i, endScore a (x i) p

theorem skew_only (hp : p ∈ D) (x : Fin n → ℝ) :
    (∃ v, IsGreatest (values GK.shape x
      fun m s _ k ↦ m = p.1.1 ∧ s = p.1.2 ∧ k = p.2) v) ↔
      ∃ g, max (skewEnd (-1) x p) (skewEnd 1 x p) ≤ total g x p := by
  let f (g : ℝ) := total g x p
  have he : values GK.shape x (fun m s _ k ↦ m = p.1.1 ∧ s = p.1.2 ∧ k = p.2) =
      range f := by
    ext v
    constructor
    · rintro ⟨m, s, g, k, w, ⟨hm, hs, hk⟩, _, _, hw, _, rfl⟩
      subst m s k
      refine ⟨g, Finset.sum_congr rfl (fun i _ ↦ ?_)⟩
      rw [← hw i]
      exact L_eval hp g (w i)
    · rintro ⟨g, rfl⟩
      refine ⟨p.1.1, p.1.2, g, p.2, fun i ↦ inv g (x i) p, ⟨rfl, rfl, rfl⟩, hp.1, hp.2,
        fun _ ↦ eval_inv hp g _, fun i ↦ (GK.regular g).positive hp.1 hp.2 _, ?_⟩
      exact Finset.sum_congr rfl (fun _ _ ↦ (L_inv hp g _).symm)
  have hc : Continuous f := continuous_finsetSum _ (fun _ _ ↦ continuous_skew hp _)
  have ht (a : ℝ) (ha : a ≠ 0) : Tendsto (fun t ↦ f (a * t)) atTop (𝓝 (skewEnd a x p)) :=
    tendsto_finsetSum _ (fun _ _ ↦ skew_limit hp ha _)
  rw [he]
  exact attained_iff hc (by simpa using ht (-1) (by norm_num)) (by simpa using ht 1 one_ne_zero)

end
end Asymptotics.GKTail
end
