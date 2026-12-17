module

public import Asymptotics.Face.Exponential
public import Asymptotics.Families.NIGNormalClosed
public import Asymptotics.Families.NIGNormalBounds
public import Asymptotics.Families.NIGNormalCubic
public import Asymptotics.Families.NIGNormalPoleBound
import Mathlib.Tactic

set_option linter.style.header false

/-! # Quadratic approximation in straightened coordinates

The approximation is uniform over bounded tangent vectors and scores.
The same information lower bound controls the ordinary physical fit
before its rate is known.

## Deviations

The local two-sided comparison here uses positive shape. Extending it
to the closed half ball also requires support and continuity.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation
open Face (matrixInformation)

noncomputable def curvature := (matrixInformation information_posDef).curvature

theorem curvature_pos : 0 < curvature := (matrixInformation information_posDef).positive

theorem curved (u : V) : curvature * ‖u‖^2 ≤ bil u u := by
  rw [bil_eq,real_inner_comm]
  exact (matrixInformation information_posDef).lower u

theorem direction_last (m : Mask) : direction m 3 = 1 := by cases m <;> rfl

theorem along {m : Mask} {u : V} (hu : tangent m u) (t : ℝ) :
    tangent m (u + t • direction m) := by
  cases m with
  | free => trivial
  | location k =>
    change u 2 = k * u 3 at hu
    change u 2 + t*k = k*(u 3 + t*1)
    rw [hu]; ring
  | both k =>
    have hp : 0 < 1+2*k^2 := by positivity
    simp only [tangent] at hu
    change u 2 + t*k = k*(u 3 + t*1) ∧ u 0 + t*(-k^3/(1+2*k^2)) =
      k*(u 1 + t*(2*k^4/(1+2*k^2))) - k^3*(u 3 + t*1)
    rw [hu.1,hu.2]
    constructor
    · ring
    field_simp
    ring

noncomputable def scaled (m : Mask) (n : ℕ) (v : V) :=
  √(n:ℝ) • chart m ((√(n:ℝ))⁻¹ • v)

theorem scaled_near (m : Mask) {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ v : V, tangent m v → ‖v‖ ≤ R → ‖scaled m n v - v‖ < ε := by
  have h := ((chart_smooth m).differentiableAt (by norm_num)).hasFDerivAt.isLittleO.bound
    (show 0 < ε/(2*R) by positivity)
  obtain ⟨δ,hd,hb⟩ := Metric.mem_nhds_iff.mp h
  have ht : Tendsto (fun n : ℕ ↦ (√(n:ℝ))⁻¹*R) atTop (𝓝 0) := by
    simpa using ((Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.mul_const R)
  filter_upwards [ht.eventually (gt_mem_nhds hd),eventually_gt_atTop 0] with n hn hn0 v hv hr
  have hp : 0 < √(n:ℝ) := by positivity
  have hδ : (√(n:ℝ))⁻¹ • v ∈ Metric.ball (0:V) δ := by
    rw [Metric.mem_ball,dist_zero_right,norm_smul,Real.norm_eq_abs,abs_of_pos (by positivity)]
    exact (mul_le_mul_of_nonneg_left hr (by positivity)).trans_lt hn
  have hh := hb hδ
  simp only [mem_ofPred_eq,chart_zero,sub_zero,map_smul,chart_deriv hv] at hh
  have h1 := mul_le_mul_of_nonneg_left hh hp.le
  rw [← show ‖√(n:ℝ) • (chart m ((√(n:ℝ))⁻¹ • v) - (√(n:ℝ))⁻¹ • v)‖ = _ from
    (norm_smul _ _).trans (congrArg (· * _) (Real.norm_of_nonneg hp.le)),
    smul_sub,smul_inv_smul₀ hp.ne',
    norm_smul,Real.norm_eq_abs,abs_of_pos (by positivity)] at h1
  apply h1.trans_lt
  calc
    _ = ε/2 * (‖v‖/R) := by field_simp
    _ ≤ ε/2 := mul_le_of_le_one_right (by positivity) ((div_le_one hR).mpr hr)
    _ < ε := half_lt_self he

theorem objective_cont : Continuous (fun x : V × V ↦ objective x.1 x.2) := by
  simp only [objective,bil_eq]
  fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem straight_lan (m : Mask) (s : IIDSample P (gaussianReal 0 1))
    {R : ℝ} (hR : 0 < R) (M : ℝ) :
    ∀ᵐ ω ∂P, ∀ ε > (0:ℝ), ∀ᶠ n : ℕ in atTop, ‖normalizedScore s score n ω‖ ≤ M →
      ∀ v : V, tangent m v → 0 < v 3 → ‖v‖ ≤ R →
      |value m s n ω v - objective (normalizedScore s score n ω) v| ≤ ε := by
  filter_upwards [lan cubic s (show 0 < R+1 by positivity)] with ω hl ε he
  have hc := ((isCompact_closedBall (0 : V) M).prod
    (isCompact_closedBall (0 : V) (R+1))).uniformContinuousOn_of_continuous
      objective_cont.continuousOn
  obtain ⟨δ,hd,hu⟩ := Metric.uniformContinuousOn_iff.mp hc _ (half_pos he)
  filter_upwards [hl _ (half_pos he),scaled_near m hR (lt_min hd one_pos),
    eventually_gt_atTop 0] with n hn hs hn0 hz v hv hv3 hr
  let z := normalizedScore s score n ω
  let u := chart m ((√(n:ℝ))⁻¹ • v)
  have hb : 0 < u 3 := by
    unfold u
    rw [chart_shape,PiLp.smul_apply,smul_eq_mul]
    positivity
  have hh := hs v hv hr
  have ha : ‖scaled m n v‖ ≤ R+1 := by
    linarith only [norm_sub_norm_le (scaled m n v) v,hr,hh.trans_le (min_le_right _ _)]
  have hx := hn u hb ha
  have hy : |objective z (scaled m n v) - objective z v| < ε/2 := by
    rw [← Real.dist_eq]
    apply hu (x := (z,scaled m n v)) (y := (z,v))
    · simp only [mem_prod,Metric.mem_closedBall,dist_zero_right]; exact ⟨hz,ha⟩
    · simp only [mem_prod,Metric.mem_closedBall,dist_zero_right]; exact ⟨hz,by linarith⟩
    · rw [Prod.dist_eq,dist_self,dist_eq_norm,max_lt_iff]
      exact ⟨hd,hh.trans_le (min_le_left _ _)⟩
  have hv' : value m s n ω v = ll s n ω u := by
    simp only [value,ll,closedLog,show chart m ((√(n:ℝ))⁻¹ • v) = u from rfl,
      ite_eq_right hb.ne']
  rw [hv']
  exact (abs_sub_le _ (objective z (scaled m n v)) _).trans
    ((add_le_add hx hy.le).trans (add_halves ε).le)

end Asymptotics.NIGNormalFit
