module

public import Asymptotics.Families.TwoPieceNormalLocal
public import Asymptotics.Chaining.DominatedC1

set_option linter.style.header false

/-! # Two-piece normal local likelihood from normalization

## Deviations

No additional assumptions on the fitted parameter. The shared proof uses
the existing exponential tails and polynomial score bounds.
-/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceNormalRegular

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- A common density and score envelope controls the mean expansion
even where the score is not differentiable. -/
theorem normalizedLikelihood {p : V} (hp : p∈domain) (J : V ≃L[ℝ] V)
    (hJ : (J : V →L[ℝ] V) = op (information p)) :
    Nonempty (Chaining.C1LocalLikelihood (law p) ⟨domain,domain_open,p,hp⟩
      logDensity (fun x ↦ gradient x p) J) := by
  let := probability hp
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp
  obtain ⟨C,a,hC,ha,hD⟩ := compact_density_envelope (isCompact_closedBall p r) hsub
  obtain ⟨hLp,hi⟩ := Chaining.quadraticScoreEnvelope hB C (weight_integrable hp 8)
    (Asymptotics.Burr.integrable_tail_pow 4 ha)
  exact Chaining.dominatedC1 (μ:=volume) ⟨domain,domain_open,p,hp⟩ logDensity gradient
    (scoreMoments hp) J hJ rfl hr hsub (fun q ↦ (logDensity_continuous q).measurable)
    (fun _ hq ↦ density_integral hq) (fun x _ hq ↦ log_deriv x hq)
    (fun x ↦ B*(1+|x|)^2) (fun x ↦ C*exp (-a*|x|)) (fun x ↦ by positivity) hLp hi hD hE
    (fun x q hq ↦ hL x q p hq (Metric.mem_closedBall_self hr.le))

end Asymptotics.TwoPieceNormalRegular
