module

public import Asymptotics.Convex.RandomDomainPair
import all Asymptotics.Convex.RandomDomainPair
import Asymptotics.Face.BoundProbability
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Three concave objectives and an auxiliary statistic

Pack all three likelihood ratios and the auxiliary statistic into each test.
Each maximizer and its height are sequentially determined by the ratios
for its own domain, while the extra statistic is read off a single test.

## Deviations
Joint finite-dimensional laws are required. No independence is assumed.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.RandomDomain

/-- Joint limit of three maximizers, their optimized values and a statistic. -/
theorem triple_law
    {Ω Ξ V : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
    [MetricSpace V] [MeasurableSpace V] [BorelSpace V] [SecondCountableTopology V]
    {P : Measure Ω} {Q : Measure Ξ} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {D D' D'' : ℕ → Ω → Set ℝ} {S S' S'' : Ξ → Set ℝ}
    {f f' f'' : ℕ → Ω → ℝ → ℝ} {F F' F'' : Ξ → ℝ → ℝ}
    {a a' a'' : ℕ → Ω → ℝ} {b b' b'' : Ξ → ℝ} {Z : ℕ → Ω → V} {Y : Ξ → V}
    (hfinite : ∀ (m : ℕ) (v u d : Fin m → ℝ), TendstoInDistribution
      (fun n w ↦ (fun i ↦ ratio (D n w) (f n w) (v i),
        fun i ↦ ratio (D' n w) (f' n w) (u i),
        fun i ↦ ratio (D'' n w) (f'' n w) (d i), Z n w)) atTop
      (fun z ↦ (fun i ↦ ratio (S z) (F z) (v i),
        fun i ↦ ratio (S' z) (F' z) (u i),
        fun i ↦ ratio (S'' z) (F'' z) (d i), Y z)) (fun _ ↦ P) Q)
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
      ∀ x ∈ S' z, x ≠ b' z → F' z x < F' z (b' z))
    (ha'' : ∀ n, AEMeasurable (fun ω ↦ (a'' n ω, f'' n ω (a'' n ω))) P)
    (hb'' : AEMeasurable (fun z ↦ (b'' z, F'' z (b'' z))) Q)
    (hs'' : Tendsto (fun n ↦ P {ω | ¬ (ConcaveOn ℝ (D'' n ω) (f'' n ω) ∧
      a'' n ω ∈ D'' n ω ∧ IsMaxOn (f'' n ω) (D'' n ω) (a'' n ω))}) atTop (𝓝 0))
    (hl'' : ∀ᵐ z ∂Q, IsOpen (S'' z) ∧ ContinuousOn (F'' z) (S'' z) ∧ b'' z ∈ S'' z ∧
      ∀ x ∈ S'' z, x ≠ b'' z → F'' z x < F'' z (b'' z)) :
    TendstoInDistribution
      (fun n w ↦ ((a n w, f n w (a n w)), (a' n w, f' n w (a' n w)),
        (a'' n w, f'' n w (a'' n w)), Z n w))
      atTop (fun z ↦ ((b z, F z (b z)), (b' z, F' z (b' z)),
        (b'' z, F'' z (b'' z)), Y z)) (fun _ ↦ P) Q := by
  obtain ⟨p,hp⟩ := exists_surrounds ℝ
  have h0 := hfinite 0 0 0 0
  refine limit_of_finite_tests
    (X := fun n w i ↦ (ratio (D n w) (f n w) (p i), ratio (D' n w) (f' n w) (p i),
      ratio (D'' n w) (f'' n w) (p i), Z n w))
    (Z := fun z i ↦ (ratio (S z) (F z) (p i), ratio (S' z) (F' z) (p i),
      ratio (S'' z) (F'' z) (p i), Y z))
    (D := fun n w ↦ (ConcaveOn ℝ (D n w) (f n w) ∧ a n w ∈ D n w ∧
      IsMaxOn (f n w) (D n w) (a n w)) ∧ (ConcaveOn ℝ (D' n w) (f' n w) ∧
      a' n w ∈ D' n w ∧ IsMaxOn (f' n w) (D' n w) (a' n w)) ∧
      (ConcaveOn ℝ (D'' n w) (f'' n w) ∧ a'' n w ∈ D'' n w ∧
      IsMaxOn (f'' n w) (D'' n w) (a'' n w))) ?_
    (fun n ↦ (ha n).prodMk ((ha' n).prodMk
      ((ha'' n).prodMk (h0.forall_aemeasurable n).snd.snd.snd)))
    (hb.prodMk (hb'.prodMk (hb''.prodMk h0.aemeasurable_limit.snd.snd.snd))) ?_ ?_
  · intro m
    exact (hfinite m (fun i ↦ p i) (fun i ↦ p i) (fun i ↦ p i)).continuous_comp
      (g := fun x (i : Fin m) ↦ (x.1 i, x.2.1 i, x.2.2.1 i, x.2.2.2)) (by fun_prop)
  · have lift (A : ℕ → Ω → Prop)
        (h : Tendsto (fun n ↦ P {w | ¬ A n w}) atTop (𝓝 0)) :
        ∀ᶠ i in Face.highProbability P, A i.1 i.2 := h
    exact ((lift _ hs).and ((lift _ hs').and (lift _ hs'')))
  filter_upwards [hl, hl', hl''] with z hz hz' hz'' u w _ hg hv
  have h₁ := maximize_ratios hp (D := fun n ↦ D (u n) (w n))
    (f := fun n ↦ f (u n) (w n)) (a := fun n ↦ a (u n) (w n))
    (fun n ↦ (hg n).1) hz (fun i ↦ (hv i).fst_nhds)
  have h₂ := maximize_ratios hp (D := fun n ↦ D' (u n) (w n))
    (f := fun n ↦ f' (u n) (w n)) (a := fun n ↦ a' (u n) (w n))
    (fun n ↦ (hg n).2.1) hz' (fun i ↦ (hv i).snd_nhds.fst_nhds)
  have h₃ := maximize_ratios hp (D := fun n ↦ D'' (u n) (w n))
    (f := fun n ↦ f'' (u n) (w n)) (a := fun n ↦ a'' (u n) (w n))
    (fun n ↦ (hg n).2.2) hz'' (fun i ↦ (hv i).snd_nhds.snd_nhds.fst_nhds)
  exact h₁.prodMk_nhds (h₂.prodMk_nhds (h₃.prodMk_nhds (hv 0).snd_nhds.snd_nhds.snd_nhds))

end Asymptotics.RandomDomain
