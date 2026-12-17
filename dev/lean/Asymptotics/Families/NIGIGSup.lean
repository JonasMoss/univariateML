module

public import Asymptotics.Families.NIGIGApproxExist
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable NIG log likelihood supremum on raw observations

The total log likelihood has the same upper bounds on a dense sequence
of ordinary parameters as on the full feasible set. This gives a
measurable supremum even without a maximizing finite trial.

## Deviations

The real supremum is totalized to zero on samples with unbounded
likelihood. The sandwich bound requires a finite approximate maximizer,
which implies boundedness on that sample.
-/

@[expose] public section
open Real Set MeasureTheory TopologicalSpace
open UnivariateML.NIG2Escape
namespace Asymptotics

/-- Taking the real supremum over a nonempty separable parameter
set preserves measurability for continuous criteria. -/
theorem ApproxSelector.measurable_sup {X Θ : Type*} [MeasurableSpace X]
    [TopologicalSpace Θ] {D : Set Θ} [SeparableSpace D] (hd : D.Nonempty)
    (F : X → Θ → ℝ) (hm : ∀ p ∈ D, Measurable fun x ↦ F x p)
    (hc : ∀ x, ContinuousOn (F x) D) :
    Measurable (fun x ↦ sSup (F x '' D)) := by
  let _ : Nonempty D := hd.to_subtype
  let a := denseSeq D
  have he : (fun x ↦ sSup (F x '' D)) = fun x ↦ ⨆ i, F x (a i) := by
    funext x
    let S := range fun i ↦ F x (a i)
    have hs : S ⊆ F x '' D := by
      rintro _ ⟨i, rfl⟩
      exact ⟨_, (a i).2, rfl⟩
    have hu {z : ℝ} (hz : z ∈ upperBounds S) : z ∈ upperBounds (F x '' D) := by
      rintro _ ⟨p, hp, rfl⟩
      exact (denseRange_denseSeq D).induction_on (p := fun q ↦ F x q.val ≤ z) ⟨p, hp⟩
        (isClosed_le (hc x).domRestrict continuous_const) (fun i ↦ hz (mem_range_self i))
    change sSup (F x '' D) = sSup S
    by_cases hb : BddAbove (F x '' D)
    · exact le_antisymm (csSup_le (hd.image _) (fun _ hx ↦ hu
        (fun _ hy ↦ le_csSup (hb.mono hs) hy) hx))
        (csSup_le (range_nonempty _) (fun _ hy ↦ le_csSup hb (hs hy)))
    · have hn : ¬ BddAbove S := fun ⟨z, hz⟩ ↦ hb ⟨z, hu hz⟩
      rw [csSup_of_not_bddAbove hb, csSup_of_not_bddAbove hn]
  rw [he]
  exact Measurable.iSup (fun i ↦ hm _ (a i).2)

namespace NIGIGApprox
open NIGDistinctEscape

variable {n : ℕ}

noncomputable def supLog (y : Fin n → ℝ) :=
  sSup (finLogLikelihood nigLog y '' feasible)

theorem supLog_measurable (n : ℕ) : Measurable (supLog (n := n)) := by
  have hd : feasible.Nonempty := ⟨(1,0,1,0), by norm_num [feasible]⟩
  apply ApproxSelector.measurable_sup hd (finLogLikelihood nigLog)
  · intro p hp
    unfold finLogLikelihood nigLog
    exact Finset.measurable_fun_sum _ fun i _ ↦
      ((observationDensity_continuous hp).measurable.comp (measurable_pi_apply i)).log
  · intro x
    unfold finLogLikelihood nigLog
    exact continuousOn_finsetSum _ fun i _ ↦ log_continuousOn_param (x i)

theorem supLog_bounds {y : Fin n → ℝ} {p : Param} (hp : p ∈ feasible)
    (hb : ∀ q ∈ feasible, finLogLikelihood nigLog y q ≤
      finLogLikelihood nigLog y p + (n : ℝ)⁻¹) :
    finLogLikelihood nigLog y p ≤ supLog y ∧
      supLog y ≤ finLogLikelihood nigLog y p + (n : ℝ)⁻¹ := by
  have hu : finLogLikelihood nigLog y p + (n : ℝ)⁻¹ ∈
      upperBounds (finLogLikelihood nigLog y '' feasible) := by
    rintro _ ⟨q, hq, rfl⟩
    exact hb q hq
  exact ⟨le_csSup ⟨_, hu⟩ (mem_image_of_mem _ hp),
    csSup_le ⟨_, mem_image_of_mem _ hp⟩ (fun _ hx ↦ hu hx)⟩

end NIGIGApprox
end Asymptotics
