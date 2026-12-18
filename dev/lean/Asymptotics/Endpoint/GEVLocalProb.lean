module

public import Asymptotics.Endpoint.GEVLocalUniform
public import Asymptotics.Endpoint.GEVConcavity

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Strict failure of a quantitative curvature bound is an open condition
on the finite data vector, even though the feasible parameter set depends
on that vector. -/
@[expose] def badCurvature (n : ℕ) (t : Param) (δ c : ℝ) : Set (Fin n → ℝ) :=
  {d | ∃ q ∈ Metric.ball t δ, ∃ p : Param,
    (∀ i : Fin n, 0 < q.1+d i) ∧
    (∑ i : Fin n,lineCurvature (d i) q p) < c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2)}

theorem isOpen_badCurvature (n : ℕ) (t : Param) (δ c : ℝ) :
    IsOpen (badCurvature n t δ c) := by
  rw [isOpen_iff_mem_nhds]
  intro d hd
  obtain ⟨q,hq,p,hfeas,hbad⟩ := hd
  have hfeas' : ∀ᶠ x in 𝓝 d, ∀ i : Fin n, 0 < q.1+x i :=
    eventually_all.mpr fun i ↦
      (continuous_const.add (continuous_apply i)).continuousAt.eventually (Ioi_mem_nhds (hfeas i))
  have hcont (i : Fin n) : ContinuousAt (fun x : Fin n → ℝ ↦ lineCurvature (x i) q p) d := by
    let D (x : Fin n → ℝ) := q.1+x i
    let A (x : Fin n → ℝ) := Real.log (D x)-q.2.1
    let T (x : Fin n → ℝ) := Real.exp (q.2.2*A x)
    let R (x : Fin n → ℝ) := p.1/D x
    have hD : ContinuousAt D d := (continuous_const.add (continuous_apply i)).continuousAt
    have hh : D d ≠ 0 := (hfeas i).ne'
    have hA : ContinuousAt A d := (hD.log hh).sub_const _
    have hT : ContinuousAt T d := Real.continuous_exp.continuousAt.comp (hA.const_mul _)
    have hR : ContinuousAt R d := continuousAt_const.div hD hh
    change ContinuousAt (fun x ↦ p.2.2^2/q.2.2^2+
      ((q.2.2-1)+q.2.2*(q.2.2-1)*T x)*(R x)^2+
      T x*(-q.2.2*p.2.1+p.2.2*A x)^2+
      2*R x*(T x*q.2.2*(-q.2.2*p.2.1+p.2.2*A x)-(1-T x)*p.2.2)+
      2*(1-T x)*p.2.2*p.2.1) d
    fun_prop
  have hsum : ContinuousAt (fun x : Fin n → ℝ ↦ ∑ i : Fin n,lineCurvature (x i) q p) d :=
    by fun_prop
  have hbad' := hsum.eventually (Iio_mem_nhds hbad)
  filter_upwards [hfeas',hbad'] with x hx hxb
  exact ⟨q,hq,p,hx,hxb⟩

/-- The feasible endpoint chart is convex. -/
theorem feasibleBox_convex (d : ℕ → ℝ) (n : ℕ) (t : Param) (δ : ℝ) :
    Convex ℝ (Metric.ball t δ ∩ {q : Param | ∀ i < n, 0 < q.1+d i}) := by
  apply (convex_ball _ _).inter
  intro q hq p hp a b ha hb hab i hi
  change 0 < a*q.1+b*p.1+d i
  have hh : a*(q.1+d i)+b*(p.1+d i) = a*q.1+b*p.1+d i := by
    linear_combination d i * hab
  rw [← hh]
  have hqa := mul_nonneg ha (hq i hi).le
  have hpb := mul_nonneg hb (hp i hi).le
  by_cases ha' : 0 < a
  · exact add_pos_of_pos_of_nonneg (mul_pos ha' (hq i hi)) hpb
  · have hb' : 0 < b := by linarith
    exact add_pos_of_nonneg_of_pos hqa (mul_pos hb' (hp i hi))

/-- High-probability strict concavity in the feasible logscale chart.
Measurability uses a strictly violated curvature bound, not an
unjustified measurability assertion about arbitrary argmax events. -/
theorem local_concavity {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ δ > 0, Tendsto (fun n ↦ P {ω |
      ¬ StrictConcaveOn ℝ
        (Metric.ball (0,Real.log a,α) δ ∩ {q : Param | ∀ i < n, 0 < q.1+s.obs i ω})
        (sampleLogLikelihood s localLog n ω)}) atTop (𝓝 0) := by
  obtain ⟨δ,hδ,hδ',c,hc,h⟩ := uniform_lineCurvature_lower ha h1 h2 s
  let t : Param := (0,Real.log a,α)
  let D (n : ℕ) (ω : Ω) : Fin n → ℝ := fun i ↦ s.obs i ω
  have hD (n : ℕ) : AEMeasurable (D n) P := aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
  let X (n : ℕ) := (hD n).mk (D n)
  have hX (n : ℕ) : Measurable (X n) := (hD n).measurable_mk
  have hEq : ∀ᵐ ω ∂P, ∀ n, X n ω = D n ω := ae_all_iff.mpr fun n ↦ (hD n).ae_eq_mk.symm
  let G (n : ℕ) : Set Ω := (X n) ⁻¹' (badCurvature n t δ c)ᶜ
  have hG (n : ℕ) : MeasurableSet (G n) := hX n ((isOpen_badCurvature n t δ c).measurableSet.compl)
  have hgood : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [h,hEq] with ω hw he
    filter_upwards [hw] with n hn
    change X n ω ∉ badCurvature n t δ c
    rw [he n]
    rintro ⟨q,hq,p,hf,hbad⟩
    change (∑ i : Fin n,lineCurvature (s.obs (i:ℕ) ω) q p) < _ at hbad
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ lineCurvature (s.obs i ω) q p)] at hbad
    exact (not_lt_of_ge (hn.2 q p hq.le (fun i hi ↦ hf ⟨i,hi⟩))) hbad
  have hprob := tendsto_measure_compl_of_ae_eventually hG hgood
  refine ⟨δ,hδ,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hprob
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [hEq] with ω he hbad
  by_contra! hg
  apply hbad
  unfold sampleLogLikelihood
  apply strictConcave_of_lineCurvature (fun i ↦ s.obs i ω) _
    (feasibleBox_convex _ _ _ _)
  · intro q hq
    have hdist : dist q t < δ := hq.1
    rw [Prod.dist_eq,Prod.dist_eq] at hdist
    have hshape := (le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt hdist)
    change dist q.2.2 α < δ at hshape
    rw [Real.dist_eq] at hshape
    exact ⟨by linarith [(abs_lt.mp hshape).1],hq.2⟩
  · intro q hq p hp
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hp2 : 0 < p.1^2+p.2.1^2+p.2.2^2 := by
      by_contra! h
      have h0 : p.1 = 0 := by nlinarith [sq_nonneg p.2.1,sq_nonneg p.2.2]
      have hy : p.2.1 = 0 := by nlinarith [sq_nonneg p.1,sq_nonneg p.2.2]
      have hz : p.2.2 = 0 := by nlinarith [sq_nonneg p.1,sq_nonneg p.2.1]
      exact hp (Prod.ext h0 (Prod.ext hy hz))
    refine (mul_pos (mul_pos hc hn') hp2).trans_le ?_
    have hmem : ω ∈ G n := not_not.mp hg
    change X n ω ∉ badCurvature n t δ c at hmem
    rw [he n] at hmem
    by_contra! hlt
    apply hmem
    refine ⟨q,hq.1,p,fun i ↦ hq.2 i i.isLt,?_⟩
    change (∑ i : Fin n,lineCurvature (s.obs (i:ℕ) ω) q p) < _
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ lineCurvature (s.obs i ω) q p)]
    exact hlt


end Asymptotics.Endpoint.GEV

end
