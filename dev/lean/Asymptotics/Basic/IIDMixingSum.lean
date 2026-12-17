module

public import Asymptotics.Basic.IIDMixing
public import TauCeti.Probability.StrongLaw
public import TauCeti.Probability.Independence.InfinitePi
import Mathlib.Analysis.Real.Sqrt

set_option linter.style.header false

/-!
# Mixing convergence of normalized iid sums

The ordinary weak limit of a normalized sum of iid integrable Banach
space observations is independent of every fixed measurable observable
of the infinite input. Replace the first `Nat.sqrt n` coordinates of
one sequence by coordinates of an independent copy. The two averages
over the replaced block have the same almost sure limit.

## Deviations

The marginal weak limit is a hypothesis. The result uses square-root
normalization and the canonical product space of a Polish marginal.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.IIDMixing

/-- Upgrade a weak limit of a normalized sum to an independent joint
limit, without any continuity or finite-prefix condition on `Y`. -/
theorem joint_sum {X E F : Type*}
    [TopologicalSpace X] [PolishSpace X] [MeasurableSpace X] [BorelSpace X]
    [NormedAddCommGroup E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
    [NormedAddCommGroup F] [NormedSpace ℝ F] [CompleteSpace F]
    [SecondCountableTopology F] [MeasurableSpace F] [BorelSpace F]
    {μ : Measure X} [IsProbabilityMeasure μ] {Q : Measure F} [IsProbabilityMeasure Q]
    {f : X → F} (hf : Measurable f) (hi : Integrable f μ)
    (hl : TendstoInDistribution
      (fun (n : ℕ) (w : ℕ → X) ↦ (Real.sqrt n)⁻¹ • ∑ i ∈ Finset.range n, f (w i))
      atTop id (fun _ ↦ Measure.infinitePi (fun _ : ℕ ↦ μ)) Q)
    {Y : (ℕ → X) → E} (hY : Measurable Y) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (Y w, (Real.sqrt n)⁻¹ • ∑ i ∈ Finset.range n, f (w i)))
      atTop (fun z : (ℕ → X) × F ↦ (Y z.1, z.2))
      (fun _ ↦ Measure.infinitePi (fun _ : ℕ ↦ μ)) ((Measure.infinitePi fun _ : ℕ ↦ μ).prod Q) := by
  let P := Measure.infinitePi fun _ : ℕ ↦ μ
  let V := fun w : ℕ → X ↦ fun i ↦ w (2 * i)
  let W := fun w : ℕ → X ↦ fun i ↦ w (2 * i + 1)
  let U := fun (n : ℕ) (w : ℕ → X) i ↦ w (if i < Nat.sqrt n then 2 * i else 2 * i + 1)
  have hpres (e : ℕ → ℕ) (he : Function.Injective e) :
      MeasurePreserving (fun w : ℕ → X ↦ fun i ↦ w (e i)) P P :=
    ⟨Measurable.of_eval (fun _ ↦ measurable_pi_apply _),
      Measure.map_infinitePi_infinitePi_of_inj he⟩
  have hV : MeasurePreserving V P P := hpres _ (by intro i j h; omega)
  have hW : MeasurePreserving W P P := hpres _ (by intro i j h; dsimp at h; omega)
  have hU (n : ℕ) : MeasurePreserving (U n) P P := by
    apply hpres (fun i ↦ if i < Nat.sqrt n then 2 * i else 2 * i + 1)
    intro i j h
    dsimp at h
    split at h <;> split at h <;> omega
  have hind : P.map (fun w ↦ (V w, W w)) = P.prod P := by
    have h := TauCeti.Probability.infinitePi_map_pair_comp (fun _ : ℕ ↦ μ)
      (e := fun i : ℕ ↦ 2 * i) (g := fun i : ℕ ↦ 2 * i + 1)
      (by intro i j h; dsimp at h; omega)
      (by rw [Set.disjoint_left]; rintro z ⟨i, rfl⟩ ⟨j, h⟩; dsimp at h; omega)
    exact h.trans (congrArg (fun m ↦ m.prod P) hV.map_eq)
  have hK : Tendsto Nat.sqrt atTop atTop := by
    refine tendsto_atTop.mpr fun k ↦ ?_
    filter_upwards [eventually_ge_atTop (k * k)] with n hn
    exact Nat.le_sqrt.mpr hn
  refine joint_of_splice hU hV hW.measurable hind ?_ ?_ hl ?_ hY
  · refine ae_of_all _ fun w ↦ tendsto_pi_nhds.mpr fun i ↦ ?_
    apply tendsto_const_nhds.congr'
    filter_upwards [hK.eventually (eventually_gt_atTop i)] with n hn
    simp [U, V, hn]
  · exact fun n ↦ (Finset.measurable_fun_sum _ fun i _ ↦
      hf.comp (measurable_pi_apply i)).const_smul _
  let mean (w : ℕ → X) (n : ℕ) := (n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, f (w i)
  have hslln {T : (ℕ → X) → ℕ → X} (hT : MeasurePreserving T P P) :
      ∀ᵐ w ∂P, Tendsto (mean (T w)) atTop (𝓝 (∫ x, f x ∂μ)) :=
    ae_of_ae_map (p := fun u ↦ Tendsto (mean u) atTop (𝓝 (∫ x, f x ∂μ)))
      hT.measurable.aemeasurable (by
        rw [hT.map_eq]
        exact TauCeti.Probability.strong_law_ae_infinitePi μ hi)
  filter_upwards [hslln hV, hslln hW] with w hv hw
  have hav := (hv.sub hw).comp hK
  rw [sub_self] at hav
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto _ _ (𝓝 (0 : ℝ)) from by simpa only [norm_zero] using hav.norm)
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [hK.eventually (eventually_gt_atTop 0)] with n hn
  have hk : 0 < (Nat.sqrt n : ℝ) := Nat.cast_pos.mpr hn
  have hs : (Nat.sqrt n : ℝ) ≤ Real.sqrt (n : ℝ) := by
    apply (Real.le_sqrt hk.le (by positivity)).mpr
    exact_mod_cast Nat.sqrt_le' n
  have he : (∑ i ∈ Finset.range n, f (U n w i)) - (∑ i ∈ Finset.range n, f (W w i)) =
      ∑ i ∈ Finset.range (Nat.sqrt n), (f (V w i) - f (W w i)) := by
    rw [← Finset.sum_sub_distrib]
    rw [← Finset.sum_subset (Finset.range_subset_range.mpr (Nat.sqrt_le_self n))]
    · apply Finset.sum_congr rfl
      intro i h
      simp [U, V, Finset.mem_range.mp h]
    · intro i _ hi'
      simp [U, W, show ¬i < Nat.sqrt n from fun h ↦ hi' (Finset.mem_range.mpr h)]
  simp only [Function.comp_apply, mean, ← smul_sub, he, Finset.sum_sub_distrib]
  rw [norm_smul, norm_smul, Real.norm_eq_abs, Real.norm_eq_abs,
    abs_of_nonneg (by positivity), abs_of_nonneg (by positivity)]
  exact mul_le_mul_of_nonneg_right (inv_anti₀ hk hs)
    (norm_nonneg _)

end Asymptotics.IIDMixing

end
