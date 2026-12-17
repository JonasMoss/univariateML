module

public import Asymptotics.Families.NIGSideMass
public import Asymptotics.Families.NIGSideEnvelope
public import Asymptotics.Families.NIGSideBounds
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular likelihood on the NIG skew-Cauchy side

The score and its derivative are bounded by a linear function of the
negative part of the observation. Its square is integrable against both
the true law and the reference density from the compact ratio bound.

## Deviations

These regularity assertions concern motion along the side. The gap into
the interior has a separate scaling.
-/

@[expose] public section
open Set Real MeasureTheory
namespace Asymptotics.NIGSide

theorem profile_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ 1 + neg x) (law p) := by
  simpa using neg_exp_integrable hp (mul_pos two_pos hp.1) 1

theorem profile_sq_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ (1 + neg x) ^ 2) (law p) := by
  simpa using neg_exp_integrable hp (mul_pos two_pos hp.1) 2

theorem regularDensity : LocalDensity.RegularDensity domain logDensity score hessian := by
  refine ⟨domain_open, fun _ hp ↦ probability hp, log_continuous_data, score_continuous_data,
    hessian_continuous_data, hessian_continuous_param, fun _ hp x ↦ logDensity_deriv hp x,
    fun _ hp x ↦ score_deriv hp x, ?_, ?_⟩
  · intro p hp v h
    apply reportedScore_independent hp v
    simpa only [score, ite_eq_left hp] using h
  · intro p hp
    obtain ⟨ρ, hρ, hsub⟩ := Metric.isOpen_iff.mp domain_open p hp
    let R := ρ / 2
    have hR : 0 < R := half_pos hρ
    let S := Metric.closedBall p R
    have hSD : S ⊆ domain := (Metric.closedBall_subset_ball (half_lt_self hρ)).trans hsub
    have hn : S.Nonempty := ⟨p, Metric.mem_closedBall_self hR.le⟩
    obtain ⟨r, hr, C, hC, hRatio⟩ := ratio_bound (isCompact_closedBall p R) hn hSD
    obtain ⟨D, -, hGrowth⟩ := score_hessian_growth (isCompact_closedBall p R) hn hSD
    let B := fun x ↦ D * (1 + neg x)
    have hBi (q : V) (hq : q ∈ domain) : Integrable B (law q) :=
      (profile_integrable hq).const_mul D
    have hB2i (q : V) (hq : q ∈ domain) : Integrable (fun x ↦ B x ^ 2) (law q) := by
      simpa only [B, mul_pow] using (profile_sq_integrable hq).const_mul (D ^ 2)
    exact ⟨R, hR, hSD, r, hr, C, hC, B, hBi p hp, hB2i p hp, hBi r hr, hB2i r hr,
      fun x q hq ↦ ⟨hRatio x q hq, hGrowth x q hq⟩⟩

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  LocalDensity.information logDensity score p

noncomputable def localLikelihood {p : V} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (LocalDensity.interior regularDensity p hp)
      logDensity score hessian :=
  LocalDensity.localLikelihood regularDensity hp

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) :=
  LocalDensity.scoreMoments regularDensity hp

theorem mean_hessian {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) :=
  LocalDensity.mean_hessian regularDensity hp

end Asymptotics.NIGSide
