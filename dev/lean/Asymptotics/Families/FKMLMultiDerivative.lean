module

public import Asymptotics.Families.FKMLMultiScoreDeriv
public import Asymptotics.Families.FKMLMultiEdge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Identifying the lifted mixed derivative with the central FKML score

## Deviations
Issue #114. The local log-density identity is required near the
origin of the lifted chart. At a held location only directions tangent
to the constraint are used.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed.MultiEdge

theorem mainLog_deriv {q : Chart} {g u : ℝ} {Z : E → ℝ} (k : Bool)
    (hs : 0 < q.1.2) (ht : 0 < q.2.1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (h : DifferentiableAt ℝ (mainLog k q.2.1 q.2.2 g Z) 0)
    (he : ∀ᶠ v in 𝓝 (0 : V), logAt q u (multiStep k q.2.1 0 (v 0) (v 1) (v 2)) =
      mainLog k q.2.1 q.2.2 g Z v - log q.1.2)
    (v : V) (hk : k = true → q.2.1 * v 0 = v 1) :
    fderiv ℝ (mainLog k q.2.1 q.2.2 g Z) 0 v = ⟪score q.2.1 q.2.2 u, v⟫ := by
  have hl : HasDerivAt (fun z : ℝ ↦ z • v) v 0 :=
    ((hasDerivAt_id' _).smul_const v).congr_deriv (one_smul ℝ v)
  have hd := (h.hasFDerivAt.comp_hasDerivAt_of_eq 0 hl (zero_smul ℝ v).symm).sub_const
    (log q.1.2)
  have hc : Tendsto (fun z : ℝ ↦ z • v) (𝓝 0) (𝓝 0) := by
    simpa using hl.continuousAt.tendsto
  exact hd.unique ((multi_log_deriv k hs ht hu v hk).congr_of_eventuallyEq
    ((hc.eventually he).mono fun _ hz ↦ hz.symm))

end Asymptotics.FKMLMixed.MultiEdge
