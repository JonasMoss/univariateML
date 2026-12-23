module

public import Asymptotics.Families.FKMLJointPeaks
public import Asymptotics.Families.FKMLJointAssociation
public import Asymptotics.Families.FKMLJointMarks
public import Asymptotics.Families.FKMLJointRecords
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood-ratio law for a global fractional FKML fit

Both optimized power gains converge jointly with the shape influence sum.
The global maximized log likelihood gain has the sum of the two independent
Poisson gains and the independent Gaussian quadratic as its weak limit.

## Deviations
The comparison is against the true parameter. Both true shapes are strictly
between one half and one. We use the real log sums in the endpoint chart,
which agree with the ordinary likelihood comparison on strict support.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLJoint

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private instance cutProbability (α : ℝ) {m : ℕ} (v : Fin m → ℝ) (k : ℕ) :
    IsProbabilityMeasure ((poissonLaw α).map (Window.cutLimit α v k)) :=
  (Measure.isProbabilityMeasure_map_iff (Window.cut_measurable α v k).aemeasurable).mpr
    inferInstance

omit [IsProbabilityMeasure P] in
private theorem sample_ratio (t r : ℝ) (s : IIDSample P (gapLaw t r))
    {m : ℕ} (v : Fin m → ℝ) (n : ℕ) (w : Ω) (i : Fin m) :
    Window.ratio (Window.sampleRecord 1 (1 / t) s v n w i) =
      RandomDomain.ratio (region t r s n w) (objective t r s n w) (v i) := by
  rw [Window.sample_eq]
  simp only [RandomDomain.ratio, region, objective, mem_ofPred_eq, Window.ratio]
  split <;> simp_all

theorem finite_law (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac) :
    FiniteLaw s t r := by
  intro m v u
  have h := ratio_joint s ht hr v u (fun k ↦
    associate (Window.cut_measurable (1 / t) v k) (Window.cut_measurable (1 / r) u k)
      (cut_joint s ht hr v u k))
  simp only [sample_ratio, Window.ratio_limit] at h
  exact h

theorem power_joint (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac) :
    TendstoInDistribution
      (fun n w ↦ (oracleGain s ht hr n w, normalizedScore s (influence t r) n w)) atTop
      (fun z : Experiment ↦ (powerGain t r z, z.2.2)) (fun _ ↦ P) (experimentLaw t r) := by
  have hc : Continuous (fun x : Pair × Pair × V ↦ (x.1.2 + x.2.1.2,x.2.2)) := by fun_prop
  exact (optimized_joint s ht hr (finite_law s ht hr)).continuous_comp hc

theorem mle_gain (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    TendstoInDistribution (gain s t r Q) atTop (gainLimit t r) (fun _ ↦ P)
      (experimentLaw t r) :=
  transfer_gain s ht hr hm h (power_joint s ht hr)

/-- Twice the maximized log likelihood gain against the true parameter. -/
theorem likelihood_ratio (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    TendstoInDistribution (fun n w ↦ 2 * gain s t r Q n w) atTop
      (fun z ↦ 2 * gainLimit t r z) (fun _ ↦ P) (experimentLaw t r) :=
  (mle_gain s ht hr hm h).continuous_comp
    (show Continuous (fun x : ℝ ↦ 2 * x) by fun_prop)

omit [IsProbabilityMeasure P] in
private theorem chart_sum (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    {n : ℕ} {w : Ω} {q : Chart} (hq : toChart t r q ∈ localSet t r)
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w (toChart t r q)) :
    extendedTotal (leftGaps s t r) logE n w q =
      ↑(∑ i ∈ Finset.range n, Real.log (densityAt t r (s.obs i w) (toChart t r q))) := by
  have he := likelihood_fromChart s hq n w
  rw [fromChart_toChart ht hr (show 0 < q.2.1 from hq.1.1)
    (show 0 < q.2.2 from hq.2.1.1)] at he
  rw [he]
  unfold likelihood extendedTotal
  refine Eq.trans ?_ (map_sum Real.toERealAddHom _ _).symm
  refine Finset.sum_congr rfl fun i hi ↦ ite_eq_right ?_
  have hh := supported ht hr s hc i (Finset.mem_range.mp hi)
  unfold densityAt
  exact (ite_eq_left hh).trans_ne (Real.exp_pos _).ne'

/-- The chart statistic agrees with the global extended likelihood comparison
on a sequence of events whose probabilities tend to one. -/
theorem gain_eq_global (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (h : Maximizes (leftGaps s t r) Q) :
    ∀ᶠ i in highProbability P,
      extendedTotal (leftGaps s t r) logE i.1 i.2 (Q i.1 i.2) =
        extendedTotal (leftGaps s t r) logE i.1 i.2 (trueParam t r) +
        (gain s t r Q i.1 i.2 : EReal) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have htq := toChart_true ht0 hr0
  have hmem := mem_of_mem_nhds (localSet_mem ht hr)
  have hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P)
      (𝓝 (truth t r)) := by
    rw [← htq]
    exact (continuousAt_toChart ht0 hr0).tendsto.comp
      (highProbability_tendsto (consistent_of_maximizes ht hr _ h))
  filter_upwards [h,hlim.eventually (localSet_mem ht hr)] with i hi hq
  have hc := isMaxOn_toChart s ht0 hr0 hq hi.2 hmem
  rw [chart_sum s ht0 hr0 hq hc, chart_sum s ht0 hr0 (htq.symm ▸ hmem)
    (by rw [htq]), htq, ← EReal.coe_add]
  unfold gain totalGain
  rw [add_sub_cancel]

end Asymptotics.FKMLJoint
