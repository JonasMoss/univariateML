module

public import Asymptotics.Families.FKMLJointMLE
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tightness of the optimized fractional FKML likelihood gain

Separate marginal limits suffice to bound the two optimized power gains.
The quadratic term is controlled by the tight shape fluctuation.

## Deviations
This result assumes the empirical score expansion and does not identify
the joint law of the three gains.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLJoint

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

private theorem side_tight (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (s : IIDSample P (gapLaw t r)) :
    let ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
    BoundedInProbability P (fun n w ↦ Window.sampleLog 1 (1/t) s (poleFit ht' hr s n w) n w) := by
  intro ht'
  let f := fun i ↦ (s.law i).aemeasurable.mk (s.obs i)
  have he (i) : s.obs i =ᵐ[P] f i := (s.law i).aemeasurable.ae_eq_mk
  let y : IIDSample P (gapLaw t r) := {
    obs := f
    independent := (iIndepFun_congr he).mp s.independent
    law := fun i ↦ (s.law i).congr (he i).symm }
  let := poissonLaw_probability (1 / t)
  have hy := boundedInProbability_of_limit (poleFit_gain ht hr y
    (fun i ↦ (s.law i).aemeasurable.measurable_mk))
  intro η hη
  obtain ⟨R,hR,hb⟩ := hy η hη
  refine ⟨R,hR,?_⟩
  filter_upwards [hb] with n hn
  refine lt_of_le_of_lt (measure_mono_ae ?_) hn
  filter_upwards [ae_all_iff.mpr he] with w hw
  intro hz
  simp only [Prod.norm_def, lt_max_iff] at hz ⊢
  exact Or.inr (by simpa only [poleFit, Window.sampleLog, Window.sampleDistance, hw, y] using hz)

omit [IsProbabilityMeasure P] in
private theorem add_tight {X Y : ℕ → Ω → ℝ}
    (hx : BoundedInProbability P X) (hy : BoundedInProbability P Y) :
    BoundedInProbability P (fun n w ↦ X n w + Y n w) := by
  intro η hη
  have hh := ENNReal.half_pos hη.ne'
  obtain ⟨A,hA,ha⟩ := hx _ hh
  obtain ⟨B,hB,hb⟩ := hy _ hh
  refine ⟨A+B,add_nonneg hA hB,?_⟩
  filter_upwards [ha,hb] with n hn hm
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn hm).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases he : A < ‖X n w‖
  · exact Or.inl he
  exact Or.inr (lt_of_not_ge fun hf ↦ not_lt_of_ge
    ((norm_add_le _ _).trans (add_le_add (not_lt.mp he) hf)) hw)

theorem gain_tight (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) (he : ScoreExpansion s t r Q) :
    BoundedInProbability P (fun n w ↦ totalGain s t r n w (toChart t r (Q n w))) := by
  have ho : BoundedInProbability P (oracleGain s ht hr) :=
    add_tight (side_tight ht ⟨by linarith [hr.1],hr.2.le⟩ (leftGaps s t r))
      (side_tight hr ⟨by linarith [ht.1],ht.2.le⟩ (rightGaps s t r))
  have hq : BoundedInProbability P (fun n w ↦ quadratic t r (fluctuation t r Q n w)) := by
    intro η hη
    obtain ⟨R,hR,hr'⟩ := shape_tight ht hr hm h he η hη
    refine ⟨‖op (info t r)‖ * R * R / 2, by positivity, ?_⟩
    filter_upwards [hr'] with n hn
    refine lt_of_le_of_lt (measure_mono ?_) hn
    intro w hw
    change R < ‖fluctuation t r Q n w‖
    apply lt_of_not_ge
    intro hv
    change ‖op (info t r)‖ * R * R / 2 < ‖quadratic t r (fluctuation t r Q n w)‖ at hw
    refine not_lt_of_ge ?_ hw
    rw [Real.norm_eq_abs,quadratic,abs_div,abs_of_pos (by norm_num : (0:ℝ) < 2)]
    refine div_le_div_of_nonneg_right ((abs_real_inner_le_norm _ _).trans ?_) (by norm_num)
    exact mul_le_mul (((op (info t r)).le_opNorm _).trans
      (mul_le_mul_of_nonneg_left hv (norm_nonneg _))) hv (norm_nonneg _) (by positivity)
  intro η hη
  have hh := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr'⟩ := add_tight hq ho _ hh
  have hl := highProbability_iff.mp ((global_gain ht hr hm h he).eventually
    (Metric.ball_mem_nhds _ zero_lt_one))
  refine ⟨1 + R, by positivity, ?_⟩
  filter_upwards [hr',hl.eventually (Iio_mem_nhds hh)] with n hn hn'
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn hn').trans_le (ENNReal.add_halves η).le)
  intro w hw
  let B := quadratic t r (fluctuation t r Q n w) + oracleGain s ht hr n w
  let G := totalGain s t r n w (toChart t r (Q n w))
  by_cases hb : R < ‖B‖
  · exact Or.inl hb
  refine Or.inr fun hl' ↦ ?_
  change dist (G - B) 0 < 1 at hl'
  rw [dist_zero_right] at hl'
  have hu := (norm_add_le (G - B) B).trans (add_le_add hl'.le (not_lt.mp hb))
  rw [sub_add_cancel] at hu
  exact not_lt_of_ge hu hw

end Asymptotics.FKMLJoint
