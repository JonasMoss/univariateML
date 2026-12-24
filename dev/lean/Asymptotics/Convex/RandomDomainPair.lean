module

public import Asymptotics.Convex.RandomDomain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two concave objectives and an auxiliary statistic

Pack both likelihood ratios and the auxiliary statistic into each test.
Each maximizer and its height are sequentially determined by the ratios
for its own domain, while the extra statistic is read off a single test.

## Deviations
Joint finite-dimensional laws are required. No independence is assumed.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.RandomDomain

private theorem maximize_ratios {p : ℕ → ℝ} (hp : Surrounds p)
    {D : ℕ → Set ℝ} {S : Set ℝ} {f : ℕ → ℝ → ℝ} {F : ℝ → ℝ}
    {a : ℕ → ℝ} {b : ℝ}
    (hg : ∀ n, ConcaveOn ℝ (D n) (f n) ∧ a n ∈ D n ∧ IsMaxOn (f n) (D n) (a n))
    (hz : IsOpen S ∧ ContinuousOn F S ∧ b ∈ S ∧ ∀ x ∈ S, x ≠ b → F x < F b)
    (hv : ∀ i, Tendsto (fun n ↦ ratio (D n) (f n) (p i)) atTop (𝓝 (ratio S F (p i)))) :
    Tendsto (fun n ↦ (a n, f n (a n))) atTop (𝓝 (b, F b)) := by
  refine maximize hp (fun n ↦ (hg n).1) hz.1 hz.2.1 ?_
    (fun n ↦ (hg n).2) hz.2.2.1 hz.2.2.2
  intro i hi
  have h := hv i
  rw [ratio, ite_eq_left hi] at h
  have hmem : ∀ᶠ n in atTop, p i ∈ D n := by
    filter_upwards [h.eventually (lt_mem_nhds (Real.exp_pos _))] with n hn
    by_contra hn'
    simp [ratio, hn'] at hn
  refine ⟨hmem, ?_⟩
  have ht := (Real.continuousAt_log (Real.exp_pos _).ne').tendsto.comp h
  rw [Real.log_exp] at ht
  exact ht.congr' (hmem.mono fun n hn ↦ by simp [ratio, hn])

/-- Joint limit of two maximizers, both optimized values and a statistic. -/
theorem pair_law
    {Ω Ξ V : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
    [MetricSpace V] [MeasurableSpace V] [BorelSpace V] [SecondCountableTopology V]
    {P : Measure Ω} {Q : Measure Ξ} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {D D' : ℕ → Ω → Set ℝ} {S S' : Ξ → Set ℝ}
    {f f' : ℕ → Ω → ℝ → ℝ} {F F' : Ξ → ℝ → ℝ}
    {a a' : ℕ → Ω → ℝ} {b b' : Ξ → ℝ} {Z : ℕ → Ω → V} {Y : Ξ → V}
    (hfinite : ∀ (m : ℕ) (v u : Fin m → ℝ), TendstoInDistribution
      (fun n w ↦ (fun i ↦ ratio (D n w) (f n w) (v i),
        fun i ↦ ratio (D' n w) (f' n w) (u i), Z n w)) atTop
      (fun z ↦ (fun i ↦ ratio (S z) (F z) (v i),
        fun i ↦ ratio (S' z) (F' z) (u i), Y z)) (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (fun ω ↦ (a n ω, f n ω (a n ω))) P)
    (hb : AEMeasurable (fun z ↦ (b z, F z (b z))) Q)
    (hs : Tendsto (fun n ↦ P {ω | ¬ (ConcaveOn ℝ (D n ω) (f n ω) ∧
      a n ω ∈ D n ω ∧ IsMaxOn (f n ω) (D n ω) (a n ω))}) atTop (𝓝 0))
    (hl : ∀ᵐ z ∂Q, IsOpen (S z) ∧ ContinuousOn (F z) (S z) ∧ b z ∈ S z ∧
      ∀ x ∈ S z, x ≠ b z → F z x < F z (b z))
    (ha' : ∀ n, AEMeasurable (fun ω ↦ (a' n ω, f' n ω (a' n ω))) P)
    (hb' : AEMeasurable (fun z ↦ (b' z, F' z (b' z))) Q)
    (hs' : Tendsto (fun n ↦ P {ω | ¬ (ConcaveOn ℝ (D' n ω) (f' n ω) ∧
      a' n ω ∈ D' n ω ∧ IsMaxOn (f' n ω) (D' n ω) (a' n ω))}) atTop (𝓝 0))
    (hl' : ∀ᵐ z ∂Q, IsOpen (S' z) ∧ ContinuousOn (F' z) (S' z) ∧ b' z ∈ S' z ∧
      ∀ x ∈ S' z, x ≠ b' z → F' z x < F' z (b' z)) :
    TendstoInDistribution
      (fun n w ↦ ((a n w, f n w (a n w)), (a' n w, f' n w (a' n w)), Z n w))
      atTop (fun z ↦ ((b z, F z (b z)), (b' z, F' z (b' z)), Y z)) (fun _ ↦ P) Q := by
  obtain ⟨p,hp⟩ := exists_surrounds ℝ
  have h0 := hfinite 0 0 0
  refine limit_of_finite_tests
    (X := fun n w i ↦ (ratio (D n w) (f n w) (p i), ratio (D' n w) (f' n w) (p i), Z n w))
    (Z := fun z i ↦ (ratio (S z) (F z) (p i), ratio (S' z) (F' z) (p i), Y z))
    (D := fun n w ↦ (ConcaveOn ℝ (D n w) (f n w) ∧ a n w ∈ D n w ∧
      IsMaxOn (f n w) (D n w) (a n w)) ∧ (ConcaveOn ℝ (D' n w) (f' n w) ∧
      a' n w ∈ D' n w ∧ IsMaxOn (f' n w) (D' n w) (a' n w))) ?_
    (fun n ↦ (ha n).prodMk ((ha' n).prodMk (h0.forall_aemeasurable n).snd.snd))
    (hb.prodMk (hb'.prodMk h0.aemeasurable_limit.snd.snd)) ?_ ?_
  · intro m
    exact (hfinite m (fun i ↦ p i) (fun i ↦ p i)).continuous_comp
      (g := fun x (i : Fin m) ↦ (x.1 i, x.2.1 i, x.2.2)) (by fun_prop)
  · have hsum := hs.add hs'
    rw [add_zero] at hsum
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hsum
      (fun n ↦ bot_le) (fun n ↦ ?_)
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro w hw
    by_cases h : ConcaveOn ℝ (D n w) (f n w) ∧ a n w ∈ D n w ∧
        IsMaxOn (f n w) (D n w) (a n w)
    · exact Or.inr fun h' ↦ hw ⟨h,h'⟩
    exact Or.inl h
  filter_upwards [hl,hl'] with z hz hz' u w _ hg hv
  have h₁ := maximize_ratios hp (D := fun n ↦ D (u n) (w n))
    (f := fun n ↦ f (u n) (w n)) (a := fun n ↦ a (u n) (w n))
    (fun n ↦ (hg n).1) hz (fun i ↦ (hv i).fst_nhds)
  have h₂ := maximize_ratios hp (D := fun n ↦ D' (u n) (w n))
    (f := fun n ↦ f' (u n) (w n)) (a := fun n ↦ a' (u n) (w n))
    (fun n ↦ (hg n).2) hz' (fun i ↦ (hv i).snd_nhds.fst_nhds)
  exact h₁.prodMk_nhds (h₂.prodMk_nhds (hv 0).snd_nhds.snd_nhds)

end Asymptotics.RandomDomain
