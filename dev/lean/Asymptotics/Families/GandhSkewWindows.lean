module

public import Asymptotics.Families.GandhSkewShapes
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform control of sample fractions near an arbitrary center

A finite cover of the bounded centers and a single tail event give a
common almost sure bound for every center, including data-dependent ones.

## Deviations

The proof uses only the absence of atoms and the scalar strong law.
It does not assume a moment of the observation.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory UnivariateML GQuantile
open Asymptotics.GandhTail
open scoped ENNReal Matrix

namespace Asymptotics.GandhSkew

noncomputable section

variable {n : ℕ} {x : ℝ}

variable {p : P4} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a : ℝ}

theorem rare (hp : p ∈ domain) (s : IIDSample P (ν p)) (ha : 0 < a)
    {l : Filter ℝ} [l.IsCountablyGenerated] [l.NeBot]
    (E : ℝ → Set ℝ) (hm : ∀ d, MeasurableSet (E d))
    (he : ∀ᵐ x ∂ν p, ∀ᶠ d in l, x ∉ E d) :
    ∀ᶠ d in l, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, empiricalMean s (mark (E d)) n ω < a := by
  let _ : IsProbabilityMeasure (ν p) := prob (p := p.1) hp p.2
  have hm' (d) : Measurable (mark (E d)) := measurable_const.indicator (hm d)
  have ht : Tendsto (fun d ↦ ∫ x, mark (E d) x ∂ν p) l (𝓝 0) := by
    have hz : (∫ _ : ℝ, (0:ℝ) ∂ν p) = 0 := integral_zero _ _
    rw [← hz]
    refine tendsto_integral_filter_of_dominated_convergence (fun _ ↦ (1:ℝ))
      (.of_forall fun d ↦ (hm' d).aestronglyMeasurable)
      (.of_forall fun d ↦ ae_of_all _ fun x ↦ ?_) (integrable_const _) ?_
    · by_cases h : x ∈ E d <;> simp [mark,h]
    filter_upwards [he] with x hx
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [hx] with d hd
    simp [mark,hd]
  filter_upwards [ht.eventually (gt_mem_nhds ha)] with d hd
  filter_upwards [s.empiricalMean_tendsto_ae (hm' d) ((integrable_const (1:ℝ)).indicator
    (hm d))] with ω hω
  exact hω.eventually (gt_mem_nhds hd)

def tailsAt (r : ℝ) := {x : ℝ | r < |x|}

theorem tails (hp : p ∈ domain) (s : IIDSample P (ν p)) (ha : 0 < a) :
    ∃ r : ℝ, 0 < r ∧ ∀ᵐ ω ∂P, ∀ᶠ n in atTop, empiricalMean s (mark (tailsAt r)) n ω < a := by
  have ht := rare hp s ha (l := atTop) tailsAt
    (fun _ ↦ isOpen_lt continuous_const continuous_id.abs |>.measurableSet)
    (ae_of_all _ (fun x ↦ (eventually_ge_atTop |x|).mono fun _ h ↦ not_lt.mpr h))
  exact ((eventually_gt_atTop 0).and ht).exists

theorem windows (hp : p ∈ domain) (s : IIDSample P (ν p)) (ha : 0 < a) :
    ∃ d : ℝ, 0 < d ∧ ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ m : ℝ, ∃ E : Set ℝ,
      empiricalMean s (mark E) n ω < a ∧ ∀ x, x ∉ E → d ≤ |x - m| := by
  classical
  obtain ⟨r,hr,ht⟩ := tails hp s ha
  have hu (y : ℝ) : ∃ b : ℝ, 0 < b ∧ ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      empiricalMean s (mark (Metric.ball y (2*b))) n ω < a := by
    have he : ∀ᵐ x ∂ν p, x ≠ y := by simpa [ae_iff,ν] using atomless (p := p.1) hp p.2 y
    have hv := rare hp s ha (l := 𝓝[>] (0:ℝ)) (fun b ↦ Metric.ball y (2*b))
      (fun _ ↦ Metric.isOpen_ball.measurableSet) (by
        filter_upwards [he] with x hx
        filter_upwards [mem_nhdsWithin_of_mem_nhds (gt_mem_nhds
          (half_pos (dist_pos.mpr hx)))] with b hb
        rw [Metric.mem_ball]
        change b < dist x y / 2 at hb
        linarith)
    have h' : ∀ᶠ b in 𝓝[>] (0:ℝ), 0 < b := self_mem_nhdsWithin
    exact (h'.and hv).exists
  choose b hb hu using hu
  obtain ⟨F,hF⟩ := (isCompact_Icc (a := -r-1) (b := r+1)).elim_finite_subcover
    (fun y ↦ Metric.ball y (b y)) (fun _ ↦ Metric.isOpen_ball)
    (fun y _ ↦ mem_iUnion.mpr ⟨y,Metric.mem_ball_self (hb y)⟩)
  have h₀ : (0:ℝ) ∈ Icc (-r-1) (r+1) := ⟨by linarith,by linarith⟩
  obtain ⟨y,hy⟩ := mem_iUnion.mp (hF h₀)
  obtain ⟨hy,_⟩ := mem_iUnion.mp hy
  obtain ⟨z,_,hz⟩ := Finset.exists_min_image F b ⟨y,hy⟩
  have ha : ∀ᵐ ω ∂P, ∀ i : F, ∀ᶠ n in atTop,
      empiricalMean s (mark (Metric.ball i.val (2*b i.val))) n ω < a :=
    ae_all_iff.mpr fun i ↦ hu i.val
  refine ⟨min 1 (b z),lt_min one_pos (hb z),?_⟩
  filter_upwards [ht,ha] with ω h₁ h₂
  filter_upwards [h₁,eventually_all.mpr h₂] with n hn he m
  by_cases hm : m ∈ Icc (-r-1) (r+1)
  · obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hm)
    obtain ⟨hf,hi⟩ := mem_iUnion.mp hi
    refine ⟨_,he ⟨i,hf⟩,?_⟩
    intro x hx
    have ht : 2*b i ≤ dist x i := not_lt.mp (mt Metric.mem_ball.mpr hx)
    have hu := Metric.mem_ball.mp hi
    rw [← Real.dist_eq]
    exact (min_le_right _ _).trans ((hz i hf).trans
      (by linarith [dist_triangle x m i]))
  refine ⟨_,hn,?_⟩
  intro x hx
  have hu : |x| ≤ r := not_lt.mp hx
  apply (min_le_left _ _).trans
  by_contra! he
  exact hm ⟨by linarith [le_abs_self (x-m),neg_le_abs x],
    by linarith [neg_le_abs (x-m),le_abs_self x]⟩

end
end Asymptotics.GandhSkew
end
