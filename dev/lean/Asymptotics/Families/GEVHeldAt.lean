module

public import Asymptotics.Families.GEVNegativeFit
public import Asymptotics.Endpoint.GEVGlobalLimit
import all Asymptotics.Families.GEVHeldShapeOracle
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChordTransfer
import all Asymptotics.Families.GEVHeldChordLAN

set_option linter.style.header false

/-!
# Held GEV fits at any true upper endpoint

Physical data are e minus the distance observations. Translation acts
only on location. Holding location means holding it at e − a.

## Deviations

A fixed negative shape gives actual measurable global fits from n = 2.
Both free-shape limits use measurable exact fits from that sample
size. GEVUnitFit and GEVLocationFit supply these for held scale and
held location. The fractional laws require 1 < α < 2 and the critical
laws use α = 2.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a α : ℝ}

/-- The restriction S is stated in coordinates with true endpoint zero. -/
def FitsAt {ν : Measure ℝ} (e : ℝ) (S : Set Param) (s : IIDSample P ν)
    (m : EstimatorSequence Ω Param) : Prop :=
  ∀ n > 1, ∀ᵐ w ∂P, shiftLocation e (m.estimate n w) ∈ S ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i w - e))
      {p | shiftLocation e p ∈ S} (m.estimate n w)

theorem centered_fits {e : ℝ} {S : Set Param} (s : IIDSample P (distanceLaw a α))
    (m : EstimatorSequence Ω Param) (hm : FitsAt e S s m) :
    HeldChordFits S s (shiftedEstimator e m) := by
  intro n hn
  filter_upwards [hm n hn] with w hw
  refine ⟨hw.1, ?_⟩
  intro p hp
  let q := shiftLocation (-e) p
  have he : shiftLocation e q = p := Prod.ext (by simp [q, shiftLocation]) rfl
  have h (p : Param) :
      fitLikelihood (fun i : Fin n ↦ s.obs i w) (shiftLocation e p) =
        fitLikelihood (fun i : Fin n ↦ s.obs i w - e) p :=
    Finset.prod_congr rfl fun i _ ↦ density_shift e (s.obs i w) p
  change fitLikelihood (fun i : Fin n ↦ s.obs i w) p ≤
    fitLikelihood (fun i : Fin n ↦ s.obs i w) (shiftLocation e (m.estimate n w))
  rw [← he, h, h]
  exact hw.2 (show shiftLocation e q ∈ S by rwa [he])

theorem unit_distance (ha : 0 < a) : distanceLaw a 1 = expMeasure a⁻¹ := by
  simpa [coefficient, show (fun d : ℝ ↦ d ^ (1 : ℝ)) = id by ext; simp] using
    power_distance_law ha one_pos

theorem negative_fits_at [IsProbabilityMeasure P] (ha : 0 < a) (hα : 1 ≤ α)
    (e : ℝ) (s : IIDSample P (distanceLaw a α)) :
    (∃ m, FitsAt e (heldShapeDomain α) s m) ∧
    ∀ n > 1, ∀ᵐ w ∂P, ∃! p, p ∈ heldShapeDomain α ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i w - e)) (heldShapeDomain α) p := by
  have hnul : NullSingletonClass (distanceLaw a α) := by
    rcases hα.eq_or_lt with rfl | h
    · rw [unit_distance ha]
      exact Threshold.exp_nullSingleton
    · rw [distance_density ha h]
      infer_instance
  have hu : ∀ n > 1, ∀ᵐ w ∂P, ∃! p, p ∈ heldShapeDomain α ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i w - e)) (heldShapeDomain α) p := by
    intro n hn
    filter_upwards [Threshold.ae_nonconstant s hn] with w hw
    obtain ⟨i, j, hij⟩ := hw
    simpa only [neg_sub] using negative_unique hα (fun k : Fin n ↦ e - s.obs k w)
      ⟨i, j, fun h ↦ hij (sub_right_injective h)⟩
  refine ⟨?_, hu⟩
  have hlo : -1 ≤ -1 / α := (le_div_iff₀ (zero_lt_one.trans_le hα)).mpr (by linarith)
  have hhi : -1 / α ≤ 1 := le_trans
    (div_nonpos_of_nonpos_of_nonneg (by norm_num) (zero_le_one.trans hα)) zero_le_one
  have hc : IsLocallyClosed (heldShapeDomain α) :=
    domain_locallyClosed.inter (isClosed_eq
      (show Continuous (fun p : Param ↦ p.2.2) by fun_prop) continuous_const).isLocallyClosed
  exact fits_of_attainment s (S := heldShapeDomain α) (fun _ hp ↦ hp.1) hc
    ⟨(0, 1, -1 / α), ⟨one_pos, hlo, hhi⟩, rfl⟩ e
    (fun n hn ↦ (hu n hn).mono fun _ hw ↦ hw.exists)

variable [IsProbabilityMeasure P] {e : ℝ}

theorem heldShape_fractional_at (ha : 0 < a) (hα : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : FitsAt e (heldShapeDomain α) s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun (n : ℕ) w ↦
        (Edge.scale (coefficient a α) α n * ((logChart (m.estimate n w)).1 - e),
          Real.sqrt n * ((logChart (m.estimate n w)).2.1 - Real.log a)))
      atTop id (fun _ ↦ P)
      (((poissonLaw α).map (poissonRoot α)).prod (gaussianReal 0 (1 / α ^ 2).toNNReal)) := by
  let := poissonLaw_probability α
  refine (heldShape_fractional_joint_limit ha hα h2 s (shiftedEstimator e m)
    (centered_fits s m hm)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  refine Prod.ext ?_ rfl
  dsimp [heldShapeError, shiftedEstimator, logChart, chart, shiftLocation]
  ring

theorem heldShape_critical_at (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : FitsAt e (heldShapeDomain 2) s m) :
    TendstoInDistribution (fun (n : ℕ) w ↦
        (criticalRate n * ((logChart (m.estimate n w)).1 - e),
          Real.sqrt n * ((logChart (m.estimate n w)).2.1 - Real.log a)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (gaussianReal 0 (1 / 2 ^ 2 : ℝ).toNNReal)) := by
  refine (heldShape_critical_joint_limit ha s (shiftedEstimator e m)
    (centered_fits s m hm)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  refine Prod.ext ?_ rfl
  dsimp [heldShapeError, shiftedEstimator, logChart, chart, shiftLocation]
  ring

theorem heldChord_fractional_at (ha : 0 < a) (hα : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param) (hold : Bool)
    (hm : FitsAt e (heldChordDomain a α hold) s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun (n : ℕ) w ↦
        (Edge.scale (coefficient a α) α n * ((logChart (m.estimate n w)).1 - e),
          Real.sqrt n * ((logChart (m.estimate n w)).2.2 - α)))
      atTop id (fun _ ↦ P)
      (((poissonLaw α).map (poissonRoot α)).prod
        (gaussianReal 0 (1 / heldChordInformation a α (heldChordV a α hold)).toNNReal)) := by
  let := poissonLaw_probability α
  refine (heldChord_fractional_joint_limit ha hα h2 s (shiftedEstimator e m) hold
    (centered_fits s m hm)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  refine Prod.ext ?_ rfl
  dsimp [heldChordError, shiftedEstimator, logChart, chart, shiftLocation]
  ring

/-- The critical endpoint law after translating the physical observations. -/
theorem heldChord_critical_at (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param) (hold : Bool)
    (hm : FitsAt e (heldChordDomain a 2 hold) s m) :
    TendstoInDistribution (fun (n : ℕ) w ↦
        (criticalRate n * ((logChart (m.estimate n w)).1 - e),
          Real.sqrt n * ((logChart (m.estimate n w)).2.2 - 2)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a ^ 2).toNNReal).prod
        (gaussianReal 0 (1 / heldChordInformation a 2 (heldChordV a 2 hold)).toNNReal)) := by
  refine (heldChord_critical_joint_limit ha s (shiftedEstimator e m) hold
    (centered_fits s m hm)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  refine Prod.ext ?_ rfl
  dsimp [heldChordError, shiftedEstimator, logChart, chart, shiftLocation]
  ring

end Asymptotics.Endpoint.GEV

end
