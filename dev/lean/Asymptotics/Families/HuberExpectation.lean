module

public import Asymptotics.Families.HuberLocal
public import Asymptotics.Chaining.DominatedC1
import all UnivariateML.Family.LocScaleHuber
import all UnivariateML.Family.Huber

set_option linter.style.header false

/-! # Huber local likelihood from normalization

## Deviations

No additional assumptions on the fitted parameter. The shared proof uses
the existing exponential tails and polynomial score bounds.
-/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.HuberRegular

open UnivariateML.Huber (rho)
open UnivariateML.LocScaleHuber (normalizer rho_laplace_bounds)

theorem cross_log_integrable {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun x ↦ logDensity x q) (law p) := by
  let := probability hp
  have hi : Integrable (fun x : ℝ ↦ |x|) (law p) := by simpa using power_integrable hp 1
  have hZ : Integrable (fun x ↦ |z x q|) (law p) := by
    unfold z
    apply ((hi.add (integrable_const |q 0|)).div_const (q 1)).mono'
      (((continuous_id.sub continuous_const).div_const _).abs).aestronglyMeasurable
    filter_upwards [] with x
    rw [Real.norm_of_nonneg (abs_nonneg _),abs_div,abs_of_pos hq.1]
    exact div_le_div_of_nonneg_right (abs_sub _ _) hq.1.le
  apply ((integrable_const |log (q 1*normalizer (q 2))|).add (hZ.const_mul (q 2))).mono'
    (logDensity_continuous q).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_eq_abs]
  unfold logDensity
  have hn : 0≤rho (q 2) (z x q) := UnivariateML.LocScaleHuber.rho_nonneg hq.2.le
  exact (abs_sub _ _).trans (by rw [abs_neg,abs_of_nonneg hn]; exact add_le_add le_rfl (rho_laplace_bounds hq.2.le).2)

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

end Asymptotics.HuberRegular
