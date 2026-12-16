module

public import Asymptotics.Families.EdgeProfile

set_option linter.style.header false

/-! # Lower semicontinuity of the finite edge profile

Each fixed trial has a continuous payoff as the marks vary. A single
trial witnesses any strict lower bound on the profile, even if the
supremum is not attained.

## Deviations

No ordering or positivity of the marks is needed for these statements
about the extended profile.
-/

@[expose] public section

open Set Filter Topology
namespace Asymptotics.ThinEdge

variable {loss d : ℝ → ℝ}

private theorem mark_continuous {X : Type*} [TopologicalSpace X]
    (h : IdentifyingLoss loss d) (x : Trial) {u : X → ℝ} (hu : Continuous u) :
    Continuous (fun z ↦ loss (max ((x.join - u z) / x.width) 0)) :=
  h.continuous.comp_continuous (((continuous_const.sub hu).div_const x.width).max
    continuous_const) (fun _ ↦ le_max_right _ _)

theorem value_lsc {X : Type*} [TopologicalSpace X] (h : IdentifyingLoss loss d)
    (C : X → Trial → ℝ) (hC : ∀ z x, 0 ≤ C z x) (hc : ∀ x, Continuous fun z ↦ C z x) :
    LowerSemicontinuous (fun z : (X × ℝ) × ℝ ↦ value loss (C z.1.1) z.1.2 z.2) := by
  have hp (i : Option Trial) : Continuous (fun z : (X × ℝ) × ℝ ↦
      payoff loss (C z.1.1) z.1.2 z.2 i) := by
    cases i with
    | none => simp only [payoff]; fun_prop
    | some x =>
      exact (((continuous_snd.comp continuous_fst).max continuous_const).mul
        continuous_const |>.sub (mark_continuous h x continuous_snd)).sub
          ((hc x).comp (continuous_fst.comp continuous_fst))
  intro z a ha
  obtain ⟨i,hi⟩ : ∃ i, a < payoff loss (C z.1.1) z.1.2 z.2 i := by
    by_contra! hle
    exact ha.not_ge (ciSup_le hle)
  filter_upwards [(hp i).continuousAt.eventually (lt_mem_nhds hi)] with y hy
  exact lt_of_lt_of_le hy (payoff_le h (hC _) _ _ i)

noncomputable def costs {k : ℕ} (loss : ℝ → ℝ) (z : Fin k → ℝ) (x : Trial) :=
  ∑ i, loss (max ((x.join - z i) / x.width) 0)

theorem costs_nonneg {k : ℕ} (h : IdentifyingLoss loss d) (z : Fin k → ℝ) (x : Trial) :
    0 ≤ costs loss z x :=
  Finset.sum_nonneg fun _ _ ↦ h.nonneg _ (le_max_right _ _)

theorem costs_continuous {k : ℕ} (h : IdentifyingLoss loss d) (x : Trial) :
    Continuous fun z : Fin k → ℝ ↦ costs loss z x :=
  continuous_finsetSum _ fun i _ ↦ mark_continuous h x (continuous_apply i)

end Asymptotics.ThinEdge
