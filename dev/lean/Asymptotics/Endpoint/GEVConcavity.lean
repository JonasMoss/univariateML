module

public import Asymptotics.Endpoint.GEVLocal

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

/-- A convex feasible set with a strictly negative directional Hessian has
a strictly concave summed log likelihood. -/
theorem strictConcave_of_lineCurvature {n : ℕ} (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K)
    (hfeas : ∀ q ∈ K, (0 < q.2.2) ∧ ∀ i < n, 0 < q.1+d i)
    (hcurv : ∀ q ∈ K, ∀ p : Param, p ≠ 0 →
      0 < ∑ i ∈ Finset.range n,lineCurvature (d i) q p) :
    StrictConcaveOn ℝ K (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) := by
  refine ⟨hK,?_⟩
  intro x hx y hy hxy a b ha hb hab
  let p := y-x
  have hp : p ≠ 0 := sub_ne_zero.mpr hxy.symm
  let q (t : ℝ) : Param := x+t • p
  let F (t : ℝ) := ∑ i ∈ Finset.range n,localLog (d i) (q t)
  let G (t : ℝ) := ∑ i ∈ Finset.range n,lineScore (d i) x p t
  have hq (t : ℝ) : q t = (1-t) • x+t • y := by
    dsimp [q,p]
    module
  have hqK (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : q t ∈ K := by
    rw [hq]
    exact hK hx hy (by linarith [ht.2]) ht.1 (by ring)
  have hqcoords (t : ℝ) : q t = (x.1+t*p.1,x.2.1+t*p.2.1,x.2.2+t*p.2.2) := rfl
  have hf (t : ℝ) (hα : 0 < (q t).2.2) (hd : ∀ i < n, 0 < (q t).1+d i) :
      HasDerivAt F (G t) t := by
    dsimp [F,G]
    exact HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦
      lineScore_deriv (hd i (Finset.mem_range.mp hi)) hα
  have hg (t : ℝ) (hα : 0 < (q t).2.2) (hd : ∀ i < n, 0 < (q t).1+d i) :
      HasDerivAt G (-(∑ i ∈ Finset.range n,lineCurvature (d i) (q t) p)) t := by
    dsimp [G]
    rw [← Finset.sum_neg_distrib]
    exact HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦
      lineCurvature_deriv (hd i (Finset.mem_range.mp hi)) hα
  have hcont : Continuous q := by unfold q; fun_prop
  have hF : StrictConcaveOn ℝ (Icc (0:ℝ) 1) F := by
    apply strictConcaveOn_of_deriv2_neg' (convex_Icc _ _)
    · intro t ht
      exact (hf t (hfeas _ (hqK t ht)).1 (hfeas _ (hqK t ht)).2).continuousAt.continuousWithinAt
    · intro t ht
      have hqt := hfeas _ (hqK t ht)
      have htα : ∀ᶠ u in 𝓝 t, 0 < (q u).2.2 :=
        (hcont.snd.snd.continuousAt.eventually (Ioi_mem_nhds hqt.1))
      have htd : ∀ᶠ u in 𝓝 t, ∀ i : Fin n, 0 < (q u).1+d i :=
        eventually_all.mpr fun i ↦
          (hcont.fst.add_const (d i)).continuousAt.eventually (Ioi_mem_nhds (hqt.2 i i.isLt))
      have he : deriv F =ᶠ[𝓝 t] G := by
        filter_upwards [htα,htd] with u huα hud
        exact (hf u huα fun i hi ↦ hud ⟨i,hi⟩).deriv
      change deriv (deriv F) t < 0
      rw [he.deriv_eq,(hg t hqt.1 hqt.2).deriv]
      exact neg_neg_of_pos (hcurv _ (hqK t ht) p hp)
  have hh := hF.2 (show (0:ℝ) ∈ Icc 0 1 by norm_num) (show (1:ℝ) ∈ Icc 0 1 by norm_num)
    (by norm_num : (0:ℝ) ≠ 1) ha hb hab
  simp only [smul_eq_mul,mul_zero,zero_add,mul_one] at hh ⊢
  have h0 : q 0 = x := by simp [q]
  have h1 : q 1 = y := by simp [q,p]
  have hbt : q b = a • x+b • y := by rw [hq,show 1-b=a by linarith]
  simpa only [F,h0,h1,hbt] using hh


end Asymptotics.Endpoint.GEV

end
