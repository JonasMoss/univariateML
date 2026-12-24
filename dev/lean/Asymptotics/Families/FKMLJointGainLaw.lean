module

public import Asymptotics.Families.FKMLJointTheorem
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Transferring joint power gains to the global fractional FKML likelihood

Measurability in all fitted coordinates follows from integration in the
uniform quantile variable. Slutsky's theorem replaces the influence sum
by the fitted shape fluctuation before evaluating its quadratic form.

## Deviations
The transfer assumes convergence of the two optimized power criteria
jointly with the influence sum. The gain uses real log sums in the chart.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLJoint

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem measurable_cdf_joint :
    Measurable (fun z : Pair × ℝ ↦ cdfGap z.1.1 z.1.2 z.2) := by
  let A := {z : (Pair × ℝ) × ℝ | gap z.1.1.1 z.1.1.2 z.2 ≤ z.1.2}
  have hA : MeasurableSet A := by
    apply measurableSet_le _ (by fun_prop)
    unfold gap FKMLWindows.opposite
    apply Measurable.add (by fun_prop)
    apply Measurable.mul (by fun_prop)
    apply Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const) <;> fun_prop
  have h := (measurable_measure_prodMk_left (ν := unitLaw) hA).ennreal_toReal
  convert h using 1
  funext z
  unfold cdfGap Measure.real gapLaw
  rw [Measure.map_apply (measurable_gap _ _) measurableSet_Iic]
  rfl

theorem density_joint (t r : ℝ) :
    Measurable (fun z : ℝ × Chart ↦ densityAt t r z.1 z.2) := by
  let d (z : ℝ × Chart) := gap t r (inside z.1) + z.2.1.1
  let L (z : ℝ × Chart) := spanUnits t r z.2
  have hd : Measurable d :=
    ((measurable_gap t r).comp (measurable_inside.comp measurable_fst)).add (by fun_prop)
  have hl : Measurable L := by unfold L spanUnits; fun_prop
  have hab : Measurable (fun z : ℝ × Chart ↦ z.2.2) := measurable_snd.snd
  have ha := hab.fst
  have hb := hab.snd
  have h1 : Measurable (fun _ : ℝ × Chart ↦ (1 : ℝ)) := measurable_const
  have h0 : Measurable (fun _ : ℝ × Chart ↦ (0 : ℝ)) := measurable_const
  have hx := ((h1.add (ha.div hb)).mul (hd.add h0)).div (hl.add h0)
  have hc := measurable_cdf_joint.comp (hab.prodMk hx)
  have hE : Measurable (fun z : ℝ × Chart ↦ Real.exp
      (endpointLog z.2.2.1 z.2.2.2 (L z) (d z) 0)) := by
    unfold endpointLog FKMLFractionalDensity.logDensity
    exact ((((hc.pow (ha.sub h1)).add
      ((h1.sub hc).pow (hb.sub h1))).log.neg).sub
        (((hl.add h0).div ((h1.div ha).add (h1.div hb))).log)).exp
  have hU : MeasurableSet {z | 0 < d z ∧ d z < L z} :=
    (measurableSet_lt h0 hd).inter (measurableSet_lt hd hl)
  exact Measurable.ite hU hE h0

omit [IsProbabilityMeasure P] in
theorem gain_measurable (s : IIDSample P unitLaw) (t r : ℝ)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (fun w ↦ totalGain s t r n w (toChart t r (Q n w))) P := by
  have hd (j : ℕ) (f : Ω → Chart) (hf : AEMeasurable f P) :
      AEMeasurable (fun w ↦ densityAt t r (s.obs j w) (f w)) P := by
    have h := (density_joint t r).comp_aemeasurable ((s.law j).aemeasurable.prodMk hf)
    exact h
  have hsum (f : Ω → Chart) (hf : AEMeasurable f P) :
      AEMeasurable (fun w ↦ ∑ i ∈ Finset.range n, Real.log
        (densityAt t r (s.obs i w) (f w))) P :=
    Finset.aemeasurable_fun_sum (Finset.range n) fun j _ ↦ (hd j f hf).log
  have hq := hsum (fun w ↦ toChart t r (Q n w))
    ((measurable_toChart t r).comp_aemeasurable (hm n))
  exact hq.sub (hsum (fun _ ↦ truth t r) aemeasurable_const)

abbrev Experiment := PoissonSpace × PoissonSpace × V

def experimentLaw (t r : ℝ) : Measure Experiment :=
  (poissonLaw (1 / t)).prod ((poissonLaw (1 / r)).prod (multivariateGaussian 0 (info t r)⁻¹))

instance experiment_probability (t r : ℝ) : IsProbabilityMeasure (experimentLaw t r) := by
  unfold experimentLaw
  infer_instance

def peak (α : ℝ) (w : PoissonSpace) :=
  (poissonRoot α w, poissonLogLimit α w (poissonRoot α w))

def powerGain (t r : ℝ) (z : Experiment) :=
  (peak (1 / t) z.1).2 + (peak (1 / r) z.2.1).2

def gainLimit (t r : ℝ) (z : Experiment) :=
  quadratic t r z.2.2 + powerGain t r z

def gain (s : IIDSample P unitLaw) (t r : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  totalGain s t r n w (toChart t r (Q n w))

theorem transfer_gain (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q)
    (hp : TendstoInDistribution
      (fun n w ↦ (oracleGain s ht hr n w, normalizedScore s (influence t r) n w)) atTop
      (fun z : Experiment ↦ (powerGain t r z, z.2.2)) (fun _ ↦ P) (experimentLaw t r)) :
    TendstoInDistribution (gain s t r Q) atTop (gainLimit t r) (fun _ ↦ P)
      (experimentLaw t r) := by
  have hz : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  have hf : TendstoInDistribution
      (fun n w ↦ (oracleGain s ht hr n w, fluctuation t r Q n w)) atTop
      (fun z : Experiment ↦ (powerGain t r z, z.2.2)) (fun _ ↦ P) (experimentLaw t r) := by
    refine limit_of_sub_tendstoInMeasure hp
      (fun n ↦ (hp.forall_aemeasurable n).fst.prodMk (fluctuation_measurable hm n)) ?_
    simpa only [Prod.mk_sub_mk, sub_self] using
      pair_small hz (asymptotic_linearity s ht hr hm h)
  have hc : Continuous (fun x : ℝ × V ↦ quadratic t r x.2 + x.1) := by
    unfold quadratic
    fun_prop
  refine limit_of_sub_tendstoInMeasure (hf.continuous_comp hc) (gain_measurable s t r hm) ?_
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  have he := (mle s ht hr hm h).2
  unfold GainExpansion at he
  simpa only [Function.comp_apply, gain, Metric.mem_ball, dist_zero_right, sub_zero, not_lt]
    using highProbability_iff.mp (he.eventually (Metric.ball_mem_nhds _ hδ))

end Asymptotics.FKMLJoint
