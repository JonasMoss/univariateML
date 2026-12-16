module

public import Asymptotics.Families.GEVHeldAt
public import Asymptotics.Families.GPDHeldNonnegativeJoint
import all Asymptotics.Families.GPDHeldNonnegativeJoint
import all Asymptotics.Families.GEVHeldShapeOracle
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# The held GEV shape −1 at any true endpoint

Distance to the upper endpoint is exponential. The fitted endpoint is
the sample maximum and the fitted physical scale is the mean gap below it.
Exact exponential independence gives a joint limit.

## Deviations

The observations are e minus the supplied exponential distances of
rate r, so the true scale is 1/r. The scale error is in original units.
This uses the closed support convention and shape held exactly at −1.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV

open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {r : ℝ}

/-- Physical location, scale and held shape. -/
noncomputable def reverseFit (e : ℝ) (s : IIDSample P (expMeasure r)) (n : ℕ) (w : Ω) : Param :=
  (e - empiricalMean s id n w, exponentialGapMean s n w, -1)

omit [IsProbabilityMeasure P] in
theorem reverse_contact (e : ℝ) (s : IIDSample P (expMeasure r)) (n : ℕ) (w : Ω) :
    (chart (reverseFit e s n w)).1 = e - sampleMin s n w := by
  simp [reverseFit, chart, exponentialGapMean]
  ring

theorem reverse_unique (e : ℝ) (s : IIDSample P (expMeasure r)) :
    ∀ᵐ w ∂P, ∀ n > 1, ∀ p : Param,
      (p ∈ heldShapeDomain 1 ∧
        IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i w - e)) (heldShapeDomain 1) p) ↔
      p = reverseFit e s n w := by
  let := exp_nullSingleton (a := r)
  apply ae_all_iff.mpr
  intro n
  by_cases hn : 1 < n
  · have hn' : 0 < n := by omega
    filter_upwards [ae_nonconstant s hn] with w hw
    let x := fun i : Fin n ↦ e - s.obs i w
    have hx : UnivariateML.LocationScale.Nonconstant x := by
      obtain ⟨i, j, hij⟩ := hw
      exact ⟨i, j, fun h ↦ hij (sub_right_injective h)⟩
    obtain ⟨hl, j, hj⟩ := UnivariateML.Endpoint.min_spec hn'
      (fun k : Fin n ↦ s.obs k w)
    rw [← sampleMin_eq_fin s hn'] at hl hj
    have hm := UnivariateML.GEV.reverse_exponential_unique hx
      (fun k ↦ sub_le_sub_left (hl k) e) ⟨j, congrArg (e - ·) hj⟩
    have he : (∑ i, x i) / n = e - empiricalMean s id n w := by
      simp only [x, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
        Fintype.card_fin, nsmul_eq_mul, empiricalMean, smul_eq_mul, id_eq,
        ← Fin.sum_univ_eq_sum_range]
      have hp : (n : ℝ) ≠ 0 := by positivity
      field_simp
    rw [he, show e - sampleMin s n w - (e - empiricalMean s id n w) =
      exponentialGapMean s n w by unfold exponentialGapMean; ring] at hm
    intro _ p
    rw [show (fun i : Fin n ↦ s.obs i w - e) = (fun i ↦ -x i) by funext i; simp [x],
      held_product_iff le_rfl x hx, div_one]
    constructor
    · rintro ⟨hξ, h⟩
      have hh := hm.2 _ h
      obtain ⟨h₁, h₂⟩ := Prod.mk.inj hh
      exact Prod.ext h₁ (Prod.ext h₂ hξ)
    · rintro rfl
      exact ⟨rfl, hm.1⟩
  · exact ae_of_all _ fun _ h ↦ (hn h).elim

/-- Independent inward endpoint and physical scale limits. -/
theorem reverse_joint (hr : 0 < r) (e : ℝ) (s : IIDSample P (expMeasure r)) :
    let := isProbabilityMeasure_expMeasure hr
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) * (e - (chart (reverseFit e s n w)).1),
        Real.sqrt n * ((reverseFit e s n w).2.1 - r⁻¹)))
      atTop id (fun _ ↦ P)
      ((expMeasure r).prod (gaussianReal 0 ((r ^ 2)⁻¹ : ℝ).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure hr
  have h := GPDJoint.independent_real_joint (exponential_min_limit hr s)
    (exponential_gap_mean_limit hr s)
    (by filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
        exact GPDJoint.exp_gap_independent hr s hn)
  refine h.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  dsimp only
  rw [reverse_contact, sub_sub_cancel]
  rfl

end Asymptotics.Endpoint.GEV

end
