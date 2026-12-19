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

/-- Endpoint score in the log-scale chart. -/
@[expose] noncomputable def endpointScoreLog (d : ℝ) (q : Param) : ℝ :=
  let D := q.1+d
  let A := Real.log D-q.2.1
  let T := Real.exp (q.2.2*A)
  (q.2.2-1)/D-q.2.2*T/D

/-- Nuisance directional score in the log-scale chart. -/
@[expose] noncomputable def nuisanceScoreLog (d : ℝ) (q : Param) (y z : ℝ) : ℝ :=
  let D := q.1+d
  let A := Real.log D-q.2.1
  let T := Real.exp (q.2.2*A)
  z/q.2.2+(1-T)*(-q.2.2*y+z*A)

/-- Mixed derivative, with the singularity isolated in the inverse distance. -/
@[expose] noncomputable def crossScoreLog (d : ℝ) (q : Param) (y z : ℝ) : ℝ :=
  let D := q.1+d
  let A := Real.log D-q.2.1
  let T := Real.exp (q.2.2*A)
  (z*(1-T)-q.2.2*T*(-q.2.2*y+z*A))/D

theorem lineScore_zero (d : ℝ) (q p : Param) :
    lineScore d q p 0 = p.1*endpointScoreLog d q+nuisanceScoreLog d q p.2.1 p.2.2 := by
  unfold lineScore endpointScoreLog nuisanceScoreLog
  simp only [zero_mul,add_zero]
  ring

theorem endpointScoreLog_deriv_nuisance {d : ℝ} {q : Param} {y z t : ℝ}
    (hd : 0 < q.1+d) :
    HasDerivAt (fun t ↦ endpointScoreLog d (q.1,q.2.1+t*y,q.2.2+t*z))
      (crossScoreLog d (q.1,q.2.1+t*y,q.2.2+t*z) y z) t := by
  let D := q.1+d
  let w (t : ℝ) := q.2.1+t*y
  let β (t : ℝ) := q.2.2+t*z
  let A (t : ℝ) := Real.log D-w t
  let T (t : ℝ) := Real.exp (β t*A t)
  have hw : HasDerivAt w y t := by
    convert ((hasDerivAt_id t).mul_const y).const_add q.2.1 using 1
    · funext u; simp [w,add_comm]
    · simp
  have hb : HasDerivAt β z t := by
    convert ((hasDerivAt_id t).mul_const z).const_add q.2.2 using 1
    · funext u; simp [β,add_comm]
    · simp
  have hA : HasDerivAt A (-y) t := hw.const_sub _
  have hT := (hb.mul hA).exp
  have h := ((hb.sub_const 1).div_const D).sub ((hb.mul hT).div_const D)
  convert h using 1
  · funext u
    rfl
  · change (z*(1-T t)-β t*T t*(-β t*y+z*A t))/D =
      z/D-(z*T t+β t*(T t*(z*A t+β t*(-y))))/D
    ring

theorem nuisanceScoreLog_deriv_endpoint {d : ℝ} {q : Param} {y z t : ℝ}
    (hd : 0 < q.1+t+d) :
    HasDerivAt (fun t ↦ nuisanceScoreLog d (q.1+t,q.2.1,q.2.2) y z)
      (crossScoreLog d (q.1+t,q.2.1,q.2.2) y z) t := by
  let D (t : ℝ) := q.1+t+d
  let A (t : ℝ) := Real.log (D t)-q.2.1
  let T (t : ℝ) := Real.exp (q.2.2*A t)
  have hD : HasDerivAt D 1 t := by
    convert ((hasDerivAt_id t).const_add q.1).add_const d using 1
    funext u; simp [D]
  have hA := (hD.log hd.ne').sub_const q.2.1
  have hT := (hA.const_mul q.2.2).exp
  have h := ((hT.const_sub 1).mul ((hA.const_mul z).const_add (-q.2.2*y))).const_add (z/q.2.2)
  convert h using 1
  · funext u
    unfold nuisanceScoreLog D
    simp [add_comm]
  ·
    unfold crossScoreLog
    dsimp only [D,A,T]
    ring

/-- Uniform cross-score bound once the two smooth sums and reciprocal sum
are bounded. This is the finite-data estimate needed for the hybrid
oracle comparison. -/
theorem crossScore_sum_bound {n : ℕ} (d : ℕ → ℝ) (q : Param)
    (hβ : 0 ≤ q.2.2) (hβ2 : q.2.2 ≤ 3)
    (hf : ∀ i < n, 0 < q.1+d i) (y z : ℝ) :
    let S := ∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)
    let R := ∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)*
      |Real.log (q.1+d i)-q.2.1|
    let V := ∑ i ∈ Finset.range n,(q.1+d i)⁻¹
    |∑ i ∈ Finset.range n,crossScoreLog (d i) q y z| ≤ (V+10*S+3*R)*(|y|+|z|) := by
  let β := q.2.2
  let D (i : ℕ) := q.1+d i
  let A (i : ℕ) := Real.log (D i)-q.2.1
  let T (i : ℕ) := Real.exp (β*A i)
  have hpoint (i : ℕ) (hi : i < n) :
      |crossScoreLog (d i) q y z| ≤ ((D i)⁻¹+10*(T i/D i)+3*(T i/D i*|A i|))*(|y|+|z|) := by
    have hD : 0 < D i := hf i hi
    have hT : 0 ≤ T i := (Real.exp_pos _).le
    have hS : 0 ≤ T i/D i := div_nonneg hT hD.le
    have hV : 0 ≤ (D i)⁻¹ := inv_nonneg.mpr hD.le
    have hR : 0 ≤ T i/D i*|A i| := by positivity
    have heq : crossScoreLog (d i) q y z =
        (β^2*(T i/D i))*y+((D i)⁻¹-T i/D i-β*(T i/D i)*A i)*z := by
      change (z*(1-T i)-β*T i*(-β*y+z*A i))/D i = _
      ring
    rw [heq]
    have hB : |β^2*(T i/D i)| ≤ 9*(T i/D i) := by
      rw [abs_of_nonneg (mul_nonneg (sq_nonneg _) hS)]
      exact mul_le_mul_of_nonneg_right (show β^2 ≤ 9 by nlinarith only [hβ,hβ2]) hS
    have hC : |(D i)⁻¹-T i/D i-β*(T i/D i)*A i| ≤ (D i)⁻¹+T i/D i+3*(T i/D i*|A i|) := by
      calc
        _ ≤ |(D i)⁻¹-T i/D i|+|β*(T i/D i)*A i| := abs_sub _ _
        _ ≤ (D i)⁻¹+T i/D i+3*(T i/D i*|A i|) := by
          have hh := abs_sub ((D i)⁻¹) (T i/D i)
          rw [abs_of_nonneg hV,abs_of_nonneg hS] at hh
          have hh' : |β*(T i/D i)*A i| ≤ 3*(T i/D i*|A i|) := by
            rw [abs_mul,abs_of_nonneg (mul_nonneg hβ hS)]
            have h := mul_le_mul_of_nonneg_right hβ2 hR
            nlinarith only [h]
          linarith only [hh,hh']
    calc
      _ ≤ |β^2*(T i/D i)*y|+|((D i)⁻¹-T i/D i-β*(T i/D i)*A i)*z| := abs_add_le _ _
      _ ≤ 9*(T i/D i)*|y|+((D i)⁻¹+T i/D i+3*(T i/D i*|A i|))*|z| := by
        simpa only [abs_mul] using add_le_add (mul_le_mul_of_nonneg_right hB (abs_nonneg y))
          (mul_le_mul_of_nonneg_right hC (abs_nonneg z))
      _ ≤ _ := by
        let C := (D i)⁻¹+10*(T i/D i)+3*(T i/D i*|A i|)
        have h1 : 9*(T i/D i) ≤ C := by dsimp [C]; linarith only [hS,hV,hR]
        have h2 : (D i)⁻¹+T i/D i+3*(T i/D i*|A i|) ≤ C := by dsimp [C]; linarith only [hS]
        calc
          _ ≤ C*|y|+C*|z| := add_le_add (mul_le_mul_of_nonneg_right h1 (abs_nonneg _))
            (mul_le_mul_of_nonneg_right h2 (abs_nonneg _))
          _ = _ := by unfold C; ring
  dsimp only
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  calc
    _ ≤ ∑ i ∈ Finset.range n,((D i)⁻¹+10*(T i/D i)+3*(T i/D i*|A i|))*(|y|+|z|) :=
      Finset.sum_le_sum fun i hi ↦ hpoint i (Finset.mem_range.mp hi)
    _ = _ := by
      rw [← Finset.sum_mul,Finset.sum_add_distrib,Finset.sum_add_distrib,
        ← Finset.mul_sum,← Finset.mul_sum]

/-- The two smooth cross sums are uniformly O(n) on a fixed feasible box. -/
theorem uniform_smooth_cross {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 3)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ δ > 0, ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : Param,
      dist q (0,Real.log a,α) ≤ δ → (∀ i < n, 0 < q.1+s.obs i ω) →
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)*
        |Real.log (q.1+s.obs i ω)-q.2.1|) ≤ C*(n:ℝ) := by
  let := distanceLaw_probability (α := α) ha
  let ν := distanceLaw a α
  let γ := (α-1)/2
  have hγ : 0 < γ := by dsimp [γ]; linarith
  let W := |Real.log a|+1
  have hW : 0 ≤ W := by dsimp [W]; positivity
  let δ := min 1 (min γ ((3-α)/2))
  have hδ : 0 < δ := lt_min one_pos (lt_min hγ (by linarith))
  let E (d : ℝ) := Real.exp (3*W)*(1/γ+(|d|+1)^3+(W+1)*(|d|+1)^2)
  have hEm : Measurable E := by unfold E; fun_prop
  have hEi : Integrable E ν := by
    have hi1 := distance_power_integrable (β := 1) ha h1 (by linarith)
    have hi2 := distance_power_integrable (β := 2) ha h1 (by linarith)
    rw [show (fun d : ℝ ↦ d^(1:ℝ)) = id by funext d; simp] at hi1
    have hi2' : Integrable (fun d : ℝ ↦ d^2) ν := by simpa only [Real.rpow_two] using hi2
    have hi3 := distance_power_integrable (β := 3) ha h1 (by linarith)
    have hi3' : Integrable (fun d : ℝ ↦ d^3) ν := by
      simpa only [show (3:ℝ)=(3:ℕ) by norm_num,Real.rpow_natCast] using hi3
    have hh := (((integrable_const (1/γ+W+2)).add (hi1.abs.const_mul (2*W+5))).add
      (hi2'.const_mul (W+4))).add hi3'.abs
    apply (hh.const_mul (Real.exp (3*W))).congr
    exact ae_of_all _ fun d ↦ by
      unfold E
      simp only [Pi.add_apply,id_eq,abs_pow]
      congr 1
      nlinarith only [sq_abs d,congrArg (fun z : ℝ ↦ z*W) (sq_abs d)]
  let C := (∫ d,E d ∂ν)+1
  have hC : 0 < C := by
    have hh : 0 ≤ ∫ d,E d ∂ν := integral_nonneg fun d ↦ by unfold E; positivity
    dsimp [C]; linarith
  refine ⟨δ,hδ,C,hC,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hEm hEi] with ω he
  filter_upwards [he.eventually (Iio_mem_nhds (show (∫ d,E d ∂ν)<C by dsimp [C]; linarith)),
    eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro q hq hf
  rw [Prod.dist_eq,Prod.dist_eq] at hq
  have h0 := (le_max_left _ _).trans hq
  have hw0 := (le_max_left _ _).trans ((le_max_right _ _).trans hq)
  have hb0 := (le_max_right _ _).trans ((le_max_right _ _).trans hq)
  change dist q.1 0 ≤ δ at h0
  change dist q.2.1 (Real.log a) ≤ δ at hw0
  change dist q.2.2 α ≤ δ at hb0
  rw [Real.dist_eq,sub_zero] at h0
  rw [Real.dist_eq] at hw0 hb0
  have hδ1 : δ≤1 := min_le_left _ _
  have hδ2 : δ≤γ := (min_le_right _ _).trans (min_le_left _ _)
  have hδ3 : δ≤(3-α)/2 := (min_le_right _ _).trans (min_le_right _ _)
  have hw : |q.2.1| ≤ W := by
    have hh := abs_add_le (q.2.1-Real.log a) (Real.log a)
    rw [sub_add_cancel] at hh
    dsimp [W]; linarith only [hh,hw0,hδ1]
  have hb : 1+γ ≤ q.2.2 := by
    have hg : γ = (α-1)/2 := rfl
    linarith only [hg,hδ2,(abs_le.mp hb0).1]
  have hb2 : q.2.2 ≤ 3 := by linarith only [hδ3,h2,(abs_le.mp hb0).2]
  have henv (i : ℕ) (hi : i < n) :
      Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω) ≤ E (s.obs i ω) ∧
      Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)*
        |Real.log (q.1+s.obs i ω)-q.2.1| ≤ E (s.obs i ω) := by
    have hL : 1 ≤ |s.obs i ω|+1 := by linarith only [abs_nonneg (s.obs i ω)]
    have hDL : q.1+s.obs i ω ≤ |s.obs i ω|+1 := by
      linarith only [le_abs_self (s.obs i ω),le_abs_self q.1,h0,hδ1]
    obtain ⟨hh1,hh2⟩ := smooth_cross_envelope (hf i hi) hγ hb hb2 hw hL hDL
    have hp : 0 ≤ Real.exp (3*W) := (Real.exp_pos _).le
    have hg : 0 ≤ 1/γ := by positivity
    refine ⟨hh1.trans ?_,hh2.trans ?_⟩ <;> unfold E <;>
      apply mul_le_mul_of_nonneg_left _ hp <;>
      nlinarith only [hg,hL,sq_nonneg (|s.obs i ω|+1),
          show 0≤(|s.obs i ω|+1)^3 by positivity, mul_nonneg hW (sq_nonneg (|s.obs i ω|+1))]
  have hsum : ∑ i ∈ Finset.range n,E (s.obs i ω) ≤ C*(n:ℝ) := by
    change empiricalMean s E n ω < C at hn
    unfold empiricalMean at hn
    rw [smul_eq_mul,← div_eq_inv_mul] at hn
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp hn).le
  exact ⟨(Finset.sum_le_sum (fun i hi ↦ (henv i (Finset.mem_range.mp hi)).1)).trans hsum,
    (Finset.sum_le_sum (fun i hi ↦ (henv i (Finset.mem_range.mp hi)).2)).trans hsum⟩

/-- At a stationary endpoint the empirical reciprocal distances are O(n)
whenever the smooth sum is O(n); no uniform inverse moment at random
near-support distances is assumed. -/
theorem reciprocal_sum_at_stationary {n : ℕ} (d : ℕ → ℝ) (q : Param)
    {γ C : ℝ} (hγ : 0 < γ) (hb : 1+γ ≤ q.2.2) (hb2 : q.2.2 ≤ 3) (hC : 0 ≤ C)
    (hf : ∀ i < n, 0 < q.1+d i)
    (hS : (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ))
    (hzero : ∑ i ∈ Finset.range n,endpointScoreLog (d i) q = 0) :
    (∑ i ∈ Finset.range n,(q.1+d i)⁻¹) ≤ (3*C/γ)*(n:ℝ) := by
  let V := ∑ i ∈ Finset.range n,(q.1+d i)⁻¹
  let S := ∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)
  have hV : 0 ≤ V := Finset.sum_nonneg fun i hi ↦ inv_nonneg.mpr (hf i (Finset.mem_range.mp hi)).le
  have hS0 : 0 ≤ S := Finset.sum_nonneg fun i hi ↦ div_nonneg (Real.exp_pos _).le (hf i (Finset.mem_range.mp hi)).le
  have heq : ∑ i ∈ Finset.range n,endpointScoreLog (d i) q = (q.2.2-1)*V-q.2.2*S := by
    unfold endpointScoreLog V S
    simp only [div_eq_mul_inv,Finset.sum_sub_distrib,mul_assoc,← Finset.mul_sum]
  rw [heq] at hzero
  have hh := mul_le_mul_of_nonneg_right (show γ≤q.2.2-1 by linarith only [hb]) hV
  have hh' := mul_le_mul hb2 hS hS0 (by norm_num : 0≤(3:ℝ))
  have hle : V*γ ≤ 3*C*(n:ℝ) := by nlinarith only [hh,hh',hzero]
  calc
    V ≤ (3*C*(n:ℝ))/γ := (le_div_iff₀ hγ).mpr hle
    _ = _ := by ring


end Asymptotics.Endpoint.GEV

end
