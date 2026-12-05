module

public import UnivariateML.Family.Base8PIG

set_option linter.style.header false

/-! # PIG at shape zero: an atom, not a regular half-space -/

public section

open Set Filter Topology

namespace Asymptotics.PIGZeroFace

open UnivariateML.HeldSweepPIG

/-- At a shape-zero truth every positive mean yields an equally good
fit to the deterministic sample. In particular, maximization does not
imply even ordinary parameter consistency. -/
theorem incompatible_mean_maximizers {μ ν : ℝ} (hμ : 0 < μ) (hν : 0 < ν)
    (hne : μ ≠ ν) :
    (∀ n : ℕ, 0 < n →
      IsMaxOn (fun q : ℝ × ℝ ↦ zeroLikelihood n q.1 q.2)
        (Ioi 0 ×ˢ Ici 0) (ν,0)) ∧
    ¬ Tendsto (fun _ : ℕ ↦ (ν, (0:ℝ))) atTop (𝓝 (μ,0)) := by
  refine ⟨fun n hn ↦ (all_zero_argmax hn (p := (ν, 0)) ⟨hν, le_rfl⟩).2 rfl, ?_⟩
  intro h
  have he : (ν, (0:ℝ)) = (μ,0) := tendsto_nhds_unique tendsto_const_nhds h
  exact hne (congrArg Prod.fst he).symm

/-- Holding the positive mean instead leaves a deterministic zero-shape
maximizer. Its log likelihood increment against the true atom is zero,
not a nondegenerate chi-bar-square law. -/
theorem held_mean_zero_exact {μ : ℝ} (hμ : 0 < μ) {n : ℕ} (hn : 0 < n)
    {s : ℝ} (hs : s ∈ Ici 0)
    (hm : IsMaxOn (zeroLikelihood n μ) (Ici 0) s) :
    s = 0 ∧ 2 * (Real.log (zeroLikelihood n μ s) -
      Real.log (zeroLikelihood n μ 0)) = 0 := by
  have he := (UnivariateML.Discrete4PIG.held_mean_all_zero hn hμ hs).mp hm
  simp [he]

end Asymptotics.PIGZeroFace

end
