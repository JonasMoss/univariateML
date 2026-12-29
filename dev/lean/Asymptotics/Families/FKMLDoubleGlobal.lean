module

public import Asymptotics.Families.FKMLDoublePath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global double-critical FKML laws for all holds

## Deviations
Issue #142. The truth is in left gap units. For every free subset,
the measurable maximizer needs no preliminary rate or clearance bound.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free) (Q : ℕ → Ω → Chart)

omit [IsProbabilityMeasure P] in
private theorem support_loss {n : ℕ} {w : Ω} {q : Chart} (hg : CompetitiveFit s n w q) :
    OnSupport s n w q ∧ 0 ≤ pairPenalty s n w q := by
  constructor
  · intro j hj
    let p := inside (s.obs j w)
    have H := Gain.span_eq half_mem.1 half_mem.1 p 0 0
    norm_num [Gain.span] at H
    have hu : 0 < gap c c (1-p) + q.1.2 := hg.2.1 j hj
    refine ⟨hg.1 j hj,?_⟩
    change gap c c p + q.1.1 < 1+c/c+q.1.1+c/c*q.1.2
    linarith
  have aux {p h : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) (hh : 0 < gap c c p+h) :
      0 ≤ loss (gap c c p) h := by
    have hd := (gap_inside half_mem.1 half_mem.1 hp).1
    exact nonneg_of_mul_nonneg_right ((sq_nonneg _).trans (loss_lower hd hh)) (by norm_num)
  apply add_nonneg
  · exact Finset.sum_nonneg fun j hj ↦ aux (inside_mem _) (hg.1 j (Finset.mem_range.mp hj))
  exact Finset.sum_nonneg fun j hj ↦ aux
    ⟨sub_pos.mpr (inside_mem (s.obs j w)).2,sub_lt_self _ (inside_mem (s.obs j w)).1⟩
    (hg.2.1 j (Finset.mem_range.mp hj))

private theorem complete_square {A R d g b : ℝ} {n : ℕ} {v z : V}
    (hz : ‖z‖ ≤ R) (hb : 0 ≤ b) (hv : (√(n:ℝ))⁻¹ * ‖v‖ ≤ 1/252)
    (hg : |g - (⟪z,v⟫ - ⟪J v,v⟫/2)| ≤
      (A * √(n:ℝ) * d + 126*(√(n:ℝ))⁻¹ * b + shapeInfo.curvature/4*‖v‖)*‖v‖) :
    let K := 2*(R^2+A^2)/shapeInfo.curvature
    g ≤ K + K*n*d^2 + b/2 := by
  let k := shapeInfo.curvature
  have hk : 0 < k := shapeInfo.positive
  have hi := (real_inner_le_norm z v).trans (mul_le_mul_of_nonneg_right hz (norm_nonneg _))
  have hc : g ≤ R*‖v‖ + A*√(n:ℝ)*d*‖v‖ - k/4*‖v‖^2 + b/2 := by
    unfold k
    linarith only [hi,(abs_le.mp hg).2,shapeInfo.lower v,mul_le_mul_of_nonneg_right hv hb]
  apply hc.trans
  change _ ≤ 2*(R^2+A^2)/k + 2*(R^2+A^2)/k*n*d^2 + b/2
  have hs := sq_nonneg (k*‖v‖-4*(A*√(n:ℝ)*d))
  rw [sub_sq,mul_pow (4:ℝ),mul_pow (A*√(n:ℝ)),mul_pow A,sq_sqrt (by positivity)] at hs
  field_simp
  nlinarith only [hs,sq_nonneg (k*‖v‖-4*R),sq_nonneg A,
    mul_nonneg (mul_nonneg (sq_nonneg R) (Nat.cast_nonneg (α:=ℝ) n)) (sq_nonneg d)]

theorem shape_bound (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q) :
    ShapeBound s Q := by
  intro R hR
  have hk := shapeInfo.positive
  obtain ⟨A,hA,δ,hd,hw⟩ := path_gain s (show 0 < shapeInfo.curvature/4 by positivity)
  refine ⟨2*(R^2+A^2)/shapeInfo.curvature,by positivity,?_⟩
  have hc := highProbability_tendsto (fit_consistent s f Q hm hf)
  have ht := (continuousAt_toChart half_mem.1 half_mem.1).tendsto.comp hc
  rw [toChart_true half_mem.1 half_mem.1] at ht
  have hl : IsOpen (localSet c c) := (isOpen_Ioo.preimage continuous_snd.fst).inter
    ((isOpen_Ioo.preimage continuous_snd.snd).inter
      (isOpen_lt continuous_const (show Continuous (spanUnits c c) by unfold spanUnits; fun_prop)))
  have hu : truth c c ∈ localSet c c := ⟨half_mem,half_mem,by norm_num [spanUnits,truth]⟩
  have hv : Continuous (fun q : Chart ↦ ‖vec (q.2-(c,c))‖) := by unfold vec; fun_prop
  have hz : ‖vec ((truth c c).2-(c,c))‖ < 1/252 := by
    have he : vec 0 = 0 := by ext i; fin_cases i <;> rfl
    simp [truth,he]
  filter_upwards [hw,competitive_fit s f Q hm hf one_pos,ht.eventually (hl.mem_nhds hu),
    Metric.tendsto_nhds.mp ht δ hd,((hv.tendsto _).comp ht).eventually (gt_mem_nhds hz),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hpath hg hq hδ hsmall hn hZ
  let q := toChart c c (Q i.1 i.2)
  obtain ⟨hs,hb⟩ := support_loss s hg.2
  have hv' : (√(i.1:ℝ))⁻¹ * ‖shapeShift c c i.1 q‖ ≤ 1/252 := by
    rw [shapeShift,norm_smul,norm_eq_abs,abs_of_nonneg (sqrt_nonneg _),
      inv_mul_cancel_left₀ (by positivity)]
    exact le_of_lt hsmall
  exact complete_square (A:=A) (d:=distanceSum q)
    ((norm_snd_le _).trans ((norm_snd_le _).trans hZ)) hb hv' (hpath q hδ hq hs hg.2)

theorem endpoint_tight (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q) :
    BoundedInProbability P (fun n w ↦ scaled n (Q n w)) :=
  endpoint_tight_of_shape_bound s f Q hm hf (shape_bound s f Q hm hf)

/-- Joint outward endpoint errors, ordinary shape errors and log likelihood gain. -/
theorem global_mle (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q) :
    TendstoInDistribution (statistic s Q) atTop (report f) (fun _ ↦ P) law :=
  limit_of_endpoint_tight s f Q hm hf (endpoint_tight s f Q hm hf)

/-- A strongly consistent measurable selection attaining the global law. -/
theorem exists_global_mle :
    ∃ m : EstimatorSequence Ω Chart, GlobalFit s f m.estimate ∧
      (∀ᵐ w ∂P, Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 (trueParam c c))) ∧
      TendstoInDistribution (statistic s m.estimate) atTop (report f) (fun _ ↦ P) law := by
  obtain ⟨m,hf,hc⟩ := exists_fit s f
  exact ⟨m,hf,hc,global_mle s f m.estimate (fun n ↦ (m.measurable_estimate n).aemeasurable) hf⟩

end Asymptotics.FKMLDouble
