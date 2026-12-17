module

public import Asymptotics.Families.BhattNormalJointAffine
public import Asymptotics.Families.NormalFaceLimitPhysical
import all Asymptotics.Families.Supp3BhattVarianceChart

set_option linter.style.header false

/-! # Physical Bhattacharjee observations and parameters

The report reads the fitted half-width, mean and Gaussian SD directly.
The last component removes the leading contribution of the half-width
to the Gaussian SD. The gain compares the fitted likelihood with the
normal fitted on the same mean mask.

## Deviations

The observations and fitted parameters are expressed in units of the
true normal scale and centred at the true mean. The log likelihood uses
the positive Gaussian SD formula on events of probability tending to one.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.BhattNormalJoint
open NormalFaceFit
open Bhatt (Param fitDomain fitLog)
open BhattNormalChart (criterion)
open BhattNormalDecision (center)
open BhattMatchedEight (empirical gain)
open Supp3BhattVarianceChart (width scale_pos)

variable {n : ℕ} {q : Param} {held : Bool} {m s δ : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

noncomputable def actual (held : Bool) (x : Fin n → ℝ) (q : Param) : Physical :=
  let a := q.1
  let σ := q.2.2
  let s := √(σ^2 + a^2/3)
  let μ := q.2.1
  let z : Report := (√(n : ℝ)*μ, √(n : ℝ)*(s-1), √(n : ℝ)*(a/σ)^4, if a = 0 then 1 else 0,
    2*n*(criterion x q - best x (center held x)))
  (z,rate 4 n*a,√(n : ℝ)*μ,(rate 4 n)^2*(σ-1),√(n : ℝ)*(σ-1+a^2/6))

theorem actual_eq {x : Fin n → ℝ} (hn : 0 < n) (hq : q ∈ fitDomain)
    (ho : Optimal x (center held x) (empirical x) (gain x) δ (point q)) :
    actual held x q =
      bhattOutput (report x (center held x) (gain x) 4 (point q)) (point q) n := by
  let t := q.1 / q.2.2
  have hs : 0 < (point q).2.1 := div_pos hq.2 (scale_pos t)
  have ha : (point q).2.1 * width (point q).2.2 = q.1 := by
    change q.2.2 / Supp3BhattVarianceChart.scale t * width t = q.1
    rw [width,← mul_assoc,mul_right_comm,div_mul_cancel₀ _ (scale_pos t).ne']
    exact mul_div_cancel₀ _ hq.2.ne'
  have hσ : (point q).2.1 * Supp3BhattVarianceChart.scale (point q).2.2 = q.2.2 :=
    div_mul_cancel₀ _ (scale_pos t).ne'
  unfold actual bhattOutput
  dsimp only
  rw [report_eq hn hq ho, ← total_sq hq, sqrt_sq hs.le,ha,hσ]
  rfl

theorem actual_measurable (held : Bool) (n : ℕ) :
    Measurable (Function.uncurry (actual held (n := n))) := by
  have hc : Measurable (fun z : (Fin n → ℝ) × Param ↦ criterion z.1 z.2) := by
    unfold criterion EMGNormalSample.avg
    apply Measurable.add_const
    apply Measurable.div_const
    apply Finset.measurable_sum
    intro i _
    exact fitLog_measurable.comp (show Measurable
      (fun z : (Fin n → ℝ) × Param ↦ (z.1 i,z.2)) by fun_prop)
  have hb : Measurable (fun z : (Fin n → ℝ) × Param ↦ best z.1 (center held z.1)) := by
    unfold best normal scale first second
    cases held <;> simp only [center,first,Bool.false_eq_true,↓reduceIte] <;> fun_prop
  have hz : Measurable (fun z : (Fin n → ℝ) × Param ↦ if z.2.1 = 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
      measurable_const measurable_const
  unfold Function.uncurry actual
  dsimp only
  fun_prop

variable [IsProbabilityMeasure P]

theorem fits (sample : IIDSample P N) (held : Bool) (e : EstimatorSequence Ω Param)
    (he : Successful sample held e) :
    ∀ᶠ w in Face.highProbability P, e.estimate w.1 w.2 ∈ fitDomain := by
  obtain ⟨G,hG,h⟩ := BhattNormalChart.all_maxima sample held
  have hg : ∀ᶠ w in Face.highProbability P, w.2 ∈ G w.1 := hG
  have hw : ∀ᶠ w in Face.highProbability P,
      BhattClosed.win held 0 (data sample w.1 w.2) (e.estimate w.1 w.2) := he
  filter_upwards [hg,hw] with w hw₁ hw₂
  exact (h _ _ hw₁ _ hw₂).1.1

theorem actual_transfer (sample : IIDSample P N) (held : Bool) (e : EstimatorSequence Ω Param)
    (he : Successful sample held e) :
    TendstoInMeasure P (fun n ω ↦ actual held (data sample n ω) (e.estimate n ω) -
      bhattOutput (output sample held e n ω) (point (e.estimate n ω)) n) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have h : ∀ᶠ w in Face.highProbability P,
      actual held (data sample w.1 w.2) (e.estimate w.1 w.2) =
      bhattOutput (output sample held e w.1 w.2) (point (e.estimate w.1 w.2)) w.1 := by
    filter_upwards [fits sample held e he, optimal sample held e he
      (by norm_num : (0 : ℝ) < 1 / 16) le_rfl,Face.highProbability_atTop P (eventually_gt_atTop 0)]
      with w hq ho hn
    exact actual_eq hn hq ho
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (Face.highProbability_iff.mp h)
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hw heq
  simp only [Set.mem_ofPred_eq,heq,sub_self,norm_zero] at hw
  exact hε.not_ge hw

theorem physical (sample : IIDSample P N) (held : Bool) (e : EstimatorSequence Ω Param)
    (he : Successful sample held e) :
    TendstoInDistribution (fun n ω ↦ actual held (data sample n ω) (e.estimate n ω))
      atTop (bhattResult ∘ result held 3 (1 / 2700)) (fun _ ↦ P) EMGNormalMoments.law := by
  have hm : ∀ n, AEMeasurable (fun ω ↦ point (e.estimate n ω)) P := by
    intro n
    have hp : Measurable point := by unfold point Supp3BhattVarianceChart.scale; fun_prop
    apply hp.comp_aemeasurable
    exact (e.measurable_estimate n).aemeasurable
  have ht : ∀ᶠ w in Face.highProbability P, 0 ≤ (point (e.estimate w.1 w.2)).2.2 := by
    filter_upwards [fits sample held e he] with w hw
    exact div_nonneg hw.1 hw.2.le
  have hy := bhatt_physical held _ _ (joint sample held e he) (fun _ _ ↦ ⟨rfl,rfl,rfl⟩) hm ht
  refine limit_of_sub_tendstoInMeasure hy ?_ (actual_transfer sample held e he)
  intro n
  have hx : AEMeasurable (data sample n) P :=
    AEMeasurable.of_eval (fun i ↦ (sample.law i).aemeasurable)
  exact (actual_measurable held n).comp_aemeasurable
    (hx.prodMk (e.measurable_estimate n).aemeasurable)

noncomputable def physicalReport (hs : 0 < s) (sample : IIDSample P (Bhatt.law (0, m, s)))
    (held : Bool) (e : EstimatorSequence Ω Param) (n : ℕ) (ω : Ω) : Physical :=
  actual held (data (sampleStd hs sample) n ω) (normalize m s (e.estimate n ω))

/-- Joint limit in the reported half-width, mean and Gaussian SD together
with the variance-matched coordinates, exact decision and likelihood gain.
The two mean masks and all positive true normal scales are included. -/
theorem physical_affine (hs : 0 < s) (sample : IIDSample P (Bhatt.law (0, m, s)))
    (held : Bool) (e : EstimatorSequence Ω Param) (he : WinsGlobally sample held e) :
    TendstoInDistribution (physicalReport hs sample held e)
      atTop (bhattResult ∘ result held 3 (1 / 2700)) (fun _ ↦ P) EMGNormalMoments.law :=
  physical _ _ _ (standard_success hs sample held e he)

theorem affine_selection (hs : 0 < s) (sample : IIDSample P (Bhatt.law (0, m, s)))
    (held : Bool) (e : EstimatorSequence Ω Param) (he : WinsGlobally sample held e) :
    Tendsto (fun n ↦ P {ω | (e.estimate n ω).1 = 0}) atTop (𝓝 (1 / 2)) := by
  have h := BhattNormalChart.selected _ _ _ (standard_success hs sample held e he)
  simpa [estimatorStd,normalize,hs.ne'] using h

/-- Closed maximization is attainable almost surely from sample size two.
The same measurable choice has the full joint law and exact selection limit. -/
theorem exists_physical (hs : 0 < s) (sample : IIDSample P (Bhatt.law (0, m, s)))
    (held : Bool) :
    ∃ e : EstimatorSequence Ω Param,
      (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, BhattClosed.win held m (fun i : Fin n ↦ sample.obs i ω)
        (e.estimate n ω)) ∧
      Tendsto (fun n ↦ P {ω | (e.estimate n ω).1 = 0}) atTop (𝓝 (1 / 2)) ∧
      TendstoInDistribution (physicalReport hs sample held e)
        atTop (bhattResult ∘ result held 3 (1 / 2700)) (fun _ ↦ P) EMGNormalMoments.law := by
  obtain ⟨e,he,h⟩ := exists_estimator hs sample held
  exact ⟨e,he,affine_selection hs sample held e h,physical_affine hs sample held e h⟩

end Asymptotics.BhattNormalJoint
