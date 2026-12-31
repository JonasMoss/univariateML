module

public import Asymptotics.Families.FKMLContactFreeFullCompare
public import Asymptotics.Families.FKMLContactLeftGradientUniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Projected shape fluctuations in the unrestricted FKML fit, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem projected_tight (ht : t ∈ Ico (1/2:ℝ) 1) :
    BoundedInProbability P
      (fun n w ↦ Both.projectShape t (normalizedScore s (FKMLJoint.score 1 t) n w)) := by
  simp_rw [both_raw_eq]
  exact boundedInProbability_of_limit ((both_clt s ht).continuous_comp
    ((Both.projectShape_continuous t).comp
      (show Continuous (fun z : FKMLJoint.V ↦ (z 0,z 1)) by fun_prop)))

theorem full_close (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t fullMask Q) :
    Tendsto (fun i ↦ (√(i.1:ℝ)*(spanShape s t Q i.1 i.2-1),√(i.1:ℝ)*((Q i.1 i.2).2.2-t)) -
      Both.projectShape t (normalizedScore s (FKMLJoint.score 1 t) i.1 i.2))
      (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (projected_tight s ht)
  intro R hR
  obtain ⟨η,hη,harg⟩ := full_comparison s ht hR hε
  obtain ⟨d,hd,hg⟩ := Both.gradient_uniform s ht hm h rfl rfl (.inl rfl) hη
  obtain ⟨B,hB,hfit⟩ := full_fit s ht hm h
  let D := min d ((1-t)/2)
  have hD : 0 < D := lt_min hd.1 (half_pos (sub_pos.mpr ht.2))
  have hDd : D ≤ d := min_le_left _ _
  have hlim := logWindow_tendsto.const_mul B
  rw [mul_zero] at hlim
  have htop := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (.of_forall fun _ ↦ sample_interior s)
  filter_upwards [hfit,hg,hp,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (htop.eventually (eventually_ge_atTop (R/D))),
    highProbability_atTop P (hlim.eventually (ge_mem_nhds hD)),
    highProbability_atTop P (margin_cost_small.eventually (ge_mem_nhds hη))]
    with i hi hi' hp' hn hr hb hc hz
  obtain ⟨ha,_,ha',hb',_,ho,hmax⟩ := hi
  rw [dist_zero_right]
  refine harg hn hp' ho (sqrt_pos.mpr (Nat.cast_pos.mpr hn)) (hDd.trans hd.2)
    (min_le_right _ _) ((div_le_iff₀' hD).mp hr) hz hc ha.2 (ha'.trans hb) (hb'.trans hb)
    hmax ?_
  exact fun x y hx hy ↦ hi' x y (hx.trans hDd) (hy.trans hDd)

end Asymptotics.FKMLContact
