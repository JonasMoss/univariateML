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

/-- Two feasible endpoints in a small neighborhood have a uniformly
diverging inverse cross-gap average. This is the GEV counterpart of the
GPD cross-gap lemma. -/
theorem uniform_cross_gap {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (B : ℝ) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e b : ℝ,
      |e| ≤ δ → |b| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      (∀ i < n, 0 < b+s.obs i ω) →
      B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,((e+s.obs i ω)*(b+s.obs i ω))⁻¹ := by
  obtain ⟨δ,hδ,h⟩ := uniform_inverse_square ha h1 h2 s B
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun d : ℝ ↦ 0 < d) (by fun_prop)).mpr
    exact (edgeLaw ha (by linarith : 0 < α)).distance_pos
  refine ⟨δ,hδ,?_⟩
  filter_upwards [h,hsupp] with ω hω hpos
  filter_upwards [hω] with n hn
  intro e b he hb hfe hfb
  refine (hn δ (by simpa [abs_of_pos hδ]) (fun i _ ↦ add_pos hδ (hpos i))).trans ?_
  apply Finset.sum_le_sum
  intro i hi
  have hi' := Finset.mem_range.mp hi
  rw [inv_pow]
  have hd : 0 < δ+s.obs i ω := add_pos hδ (hpos i)
  apply (inv_le_inv₀ (sq_pos_of_pos hd) (mul_pos (hfe i hi') (hfb i hi'))).mpr
  rw [sq]
  exact mul_le_mul (by linarith [(abs_le.mp he).2]) (by linarith [(abs_le.mp hb).2])
    (hfb i hi').le hd.le

/-- At a bounded normalized oracle distance, a cross-gap score difference
forces the scaled endpoint difference to be small. The inequality is
deterministic; it does not presume a root-n endpoint rate. -/
theorem endpoint_scaled_difference_of_cross {r K x d E : ℝ}
    (hr : 0 < r) (hK : 0 < K) (hx : 0 ≤ x) (hd : 0 < d)
    (hdK : d ≤ K/r) (hE : 0 ≤ E)
    (hcross : x/(d*(d+x)) ≤ E) :
    r*x ≤ (E/r)*K*(K+r*x) := by
  have hd' : d+x ≤ K/r+x := by linarith only [hdK]
  have hm := mul_le_mul hdK hd' (by positivity : 0 ≤ d+x) (by positivity : 0 ≤ K/r)
  have h := (div_le_iff₀ (mul_pos hd (by positivity))).mp hcross
  have h' := h.trans (mul_le_mul_of_nonneg_left hm hE)
  have hh := mul_le_mul_of_nonneg_left h' hr.le
  field_simp [hr.ne'] at hh ⊢
  nlinarith

/-- Absorption after a cross-score comparison. This separates the
deterministic mixed-rate algebra from probability and empirical bounds. -/
theorem scaled_difference_absorb {u t K : ℝ}
    (hu : 0 ≤ u) (ht : 0 ≤ t) (hK : 0 < K)
    (hsmall : t*K ≤ 1/2) (h : u ≤ t*K*(K+u)) :
    u ≤ 2*t*K^2 := by
  have h' := mul_le_mul_of_nonneg_right hsmall hu
  nlinarith


end Asymptotics.Endpoint.GEV

end
