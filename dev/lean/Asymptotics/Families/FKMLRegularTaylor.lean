module

public import Asymptotics.Families.FKMLRegularTail
import all Asymptotics.Families.FKMLRegularShape
import Mathlib.Analysis.InnerProductSpace.Rayleigh
import Mathlib.Analysis.Calculus.FDeriv.Symmetric
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Single-observation Taylor estimates and FKML curvature

## Deviations
Issue #114. The local Taylor estimate and Hessian symmetry hold at every
interior probability. Global integrability is deduced from a scalar
remainder envelope. Its endpoint growth is a separate estimate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace InnerProductSpace
open Asymptotics.FKMLFractional

namespace Asymptotics.FKMLRegular

variable {q : Chart} {p : ℝ} {h : ScoreSpace}

theorem hessian_symmetric (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    (jointHessian q (0, p)).toLinearMap.IsSymmetric := by
  have ha := jointLog_analytic hs hp
  have hd : HasFDerivAt (fderiv ℝ (logAt q p))
      ((innerSL ℝ).comp (jointHessian q (0, p))) 0 := by
    apply ((innerSL ℝ).hasFDerivAt.comp 0 (partial_gradient ha)).congr_of_eventuallyEq
    have hc : ContinuousAt (fun v : ScoreSpace ↦ (v, p)) 0 :=
      continuousAt_id.prodMk continuousAt_const
    filter_upwards [hc.eventually ((isOpen_analyticAt ℝ (jointLog q)).mem_nhds ha)] with v hv
    exact (partial_log hv).fderiv
  intro x y
  have he := (logAt_analytic hs hp).contDiffAt.isSymmSndFDerivAt_of_omega x y
  rw [hd.fderiv] at he
  rw [real_inner_comm _ x]
  exact he

/-- Integrate a gradient estimate along the segment. J can be zero or
the Hessian at the origin. -/
theorem residual_segment (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    (J : Curvature) {B : ℝ} (hb : 0 ≤ B)
    (ha : ∀ v : ScoreSpace, ‖v‖ ≤ ‖h‖ → AnalyticAt ℝ (jointLog q) (v, p))
    (hg : ∀ v : ScoreSpace, ‖v‖ ≤ ‖h‖ →
      ‖jointGradient q (v, p) - jointGradient q (0, p) - J v‖ ≤ B * ‖v‖) :
    |residual q h p - ⟪J h, h⟫ / 2| ≤ ‖h‖ ^ 2 * B := by
  let A := jointGradient q (0, p)
  let l (t : ℝ) := logAt q p (t • h) - t * ⟪A, h⟫ - t ^ 2 * ⟪J h, h⟫ / 2
  have hn (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : ‖t • h‖ ≤ ‖h‖ := by
    rw [norm_smul, Real.norm_of_nonneg ht.1]
    exact mul_le_of_le_one_left (norm_nonneg _) ht.2
  have hd (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      HasDerivWithinAt l (⟪jointGradient q (t • h, p) - A - J (t • h), h⟫) (Icc 0 1) t := by
    have hl : HasDerivAt (fun u : ℝ ↦ u • h) h t :=
      ((hasDerivAt_id t).smul_const h).congr_deriv (by simp)
    have hd' := (partial_log (ha _ (hn t ht))).comp_hasDerivAt t hl
    apply ((hd'.sub ((hasDerivAt_id t).mul_const ⟪A, h⟫)).sub
      ((((hasDerivAt_id t).pow 2).mul_const ⟪J h, h⟫).div_const 2)).hasDerivWithinAt.congr_deriv
    simp only [map_smul, inner_sub_left, real_inner_smul_left, one_mul, id_eq,
      Nat.cast_ofNat, innerSL_apply_apply]
    ring
  have he (t : ℝ) (ht : t ∈ Ico (0 : ℝ) 1) :
      ‖⟪jointGradient q (t • h, p) - A - J (t • h), h⟫‖ ≤ ‖h‖ ^ 2 * B := by
    have hu := hn t ⟨ht.1, ht.2.le⟩
    refine (norm_inner_le_norm _ _).trans ?_
    exact (mul_le_mul_of_nonneg_right ((hg _ hu).trans
      (mul_le_mul_of_nonneg_left hu hb)) (norm_nonneg h)).trans_eq (by ring)
  have H := norm_image_sub_le_of_norm_deriv_le_segment_01' hd he
  simpa [l, A, gradient_zero hs hp, residual, sub_eq_add_neg, add_assoc, add_comm,
    add_left_comm] using H

/-- A one-observation Peano estimate with the actual FKML Hessian. -/
theorem observation_taylor (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ v : ScoreSpace in 𝓝 0,
      |residual q v p - ⟪jointHessian q (0, p) v, v⟫ / 2| ≤ ‖v‖ ^ 2 * ε := by
  have ha := jointLog_analytic hs hp
  have hc : ContinuousAt (fun v : ScoreSpace ↦ (v, p)) 0 :=
    continuousAt_id.prodMk continuousAt_const
  obtain ⟨r, hr, hu⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    ((hc.eventually ((isOpen_analyticAt ℝ (jointLog q)).mem_nhds ha)).and
      ((partial_gradient ha).isLittleO.bound he))
  filter_upwards [Metric.closedBall_mem_nhds (0 : ScoreSpace) hr] with v hv
  have hm (u : ScoreSpace) (h : ‖u‖ ≤ ‖v‖) : u ∈ Metric.closedBall (0 : ScoreSpace) r := by
    simpa using h.trans (show ‖v‖ ≤ r by simpa using hv)
  exact residual_segment hs hp _ he.le (fun u h ↦ (hu (hm u h)).1)
    (fun u h ↦ by simpa using (hu (hm u h)).2)

/-- A scalar bound in any neighborhood already controls the entire
operator. No uniform lower bound on the neighborhood radius is needed. -/
theorem hessian_norm_of_residual (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    {B : ℝ} (hb : 0 ≤ B)
    (hr : ∀ᶠ v : ScoreSpace in 𝓝 0, |residual q v p| ≤ ‖v‖ ^ 2 * B) :
    ‖jointHessian q (0, p)‖ ≤ 2 * B := by
  let J := jointHessian q (0, p)
  rw [ContinuousLinearMap.norm_eq_iSup_rayleighQuotient _ (hessian_symmetric hs hp)]
  apply ciSup_le
  intro x
  by_cases hx : x = 0
  · simp [hx, ContinuousLinearMap.rayleighQuotient, hb]
  apply le_of_forall_pos_le_add
  intro ε he
  have hc : Tendsto (fun t : ℝ ↦ t • x) (𝓝[>] 0) (𝓝 0) := by
    have hu : Tendsto (fun t : ℝ ↦ t • x) (𝓝 0) (𝓝 ((0 : ℝ) • x)) :=
      tendsto_id.smul tendsto_const_nhds
    simpa using hu.mono_left (nhdsWithin_le_nhds (s := Ioi 0))
  obtain ⟨t, ht, h₁, h₂⟩ := ((eventually_mem_nhdsWithin).and
    (hc.eventually (hr.and (observation_taylor hs hp (half_pos he))))).exists
  have ht' : 0 < t := ht
  have h : |⟪J (t • x), t • x⟫| ≤ ‖t • x‖ ^ 2 * (2 * B + ε) := by
    change |residual q (t • x) p - ⟪J (t • x), t • x⟫ / 2| ≤ _ at h₂
    rw [abs_le] at h₁ h₂ ⊢
    constructor <;> linarith
  rw [map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc, ← sq,
    abs_mul, abs_of_pos (sq_pos_of_pos ht'), norm_smul, Real.norm_of_nonneg ht'.le, mul_pow,
    mul_assoc] at h
  have h' := le_of_mul_le_mul_left h (sq_pos_of_pos ht')
  rw [ContinuousLinearMap.rayleighQuotient, abs_div, abs_sq,
    div_le_iff₀ (sq_pos_of_pos (norm_pos_iff.mpr hx)), mul_comm]
  exact h'

theorem hessian_integrable (hs : 0 < q.1.2) {B : ℝ → ℝ} (hi : Integrable B unitLaw)
    (hn : ∀ p, 0 ≤ B p)
    (hr : ∀ p ∈ Ioo (0 : ℝ) 1, ∀ᶠ v in 𝓝 0, |residual q v p| ≤ ‖v‖ ^ 2 * B p) :
    Integrable (fun p ↦ jointHessian q (0, p)) unitLaw := by
  have hc : ContinuousOn (fun p ↦ jointHessian q (0, p)) (Ioo (0 : ℝ) 1) := by
    intro p hp
    exact ((analytic_hessian (jointLog_analytic hs hp)).continuousAt.comp
      (x := p) (f := fun t : ℝ ↦ ((0 : ScoreSpace), t))
      (continuousAt_const.prodMk continuousAt_id)).continuousWithinAt
  apply (hi.const_mul 2).mono' (hc.aestronglyMeasurable measurableSet_Ioo)
  filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
    ae_restrict_mem measurableSet_Ioo] with p hp
  exact hessian_norm_of_residual hs hp (hn p) (hr p hp)

theorem TailBound.integrable {w B : ℝ → ℝ} (bound : TailBound q w B)
    (hs : 0 < q.1.2) (hi : Integrable B unitLaw) (hn : ∀ p, 0 ≤ B p) :
    Integrable (fun p ↦ jointHessian q (0, p)) unitLaw := by
  apply hessian_integrable hs hi hn
  intro p hp
  have hc : ContinuousAt (fun v : ScoreSpace ↦ ‖v‖ * |w p|) 0 :=
    continuousAt_id.norm.mul continuousAt_const
  filter_upwards [hc.eventually (gt_mem_nhds (by simp : ‖(0 : ScoreSpace)‖ * |w p| < 1))]
    with v hv
  exact bound p hp v hv

/-- A bound on the change of the gradient suffices. There is no need
to estimate mixed second derivatives separately. -/
theorem residual_of_gradient (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    {B : ℝ} (hb : 0 ≤ B)
    (hg : ∀ v : ScoreSpace, ‖v‖ ≤ ‖h‖ → AnalyticAt ℝ (jointLog q) (v, p) ∧
      ‖jointGradient q (v, p) - jointGradient q (0, p)‖ ≤ B * ‖v‖) :
    |residual q h p| ≤ ‖h‖ ^ 2 * B := by
  simpa using residual_segment (h := h) hs hp 0 hb (fun v hv ↦ (hg v hv).1)
    (fun v hv ↦ by simpa using (hg v hv).2)

/-- A common radius and constant for all observations in a compact core. -/
theorem core_taylor (hs : 0 < q.1.2) {K : Set ℝ} (hk : IsCompact K)
    (hi : K ⊆ Ioo (0 : ℝ) 1) :
    ∃ r > (0 : ℝ), ∃ C ≥ (0 : ℝ), ∀ p ∈ K, ∀ h : ScoreSpace,
      ‖h‖ ≤ r → |residual q h p| ≤ ‖h‖ ^ 2 * C := by
  obtain ⟨r, hr, ha⟩ := central_radius hs hk hi zero_lt_one
  have hc : ContinuousOn (fun p ↦ jointHessian q (0, p)) K := by
    intro p hp
    exact ((analytic_hessian (jointLog_analytic hs (hi hp))).continuousAt.comp
      (x := p) (f := fun t : ℝ ↦ ((0 : ScoreSpace), t))
      (continuousAt_const.prodMk continuousAt_id)).continuousWithinAt
  obtain ⟨M, hm⟩ := hk.exists_bound_of_continuousOn hc
  refine ⟨r, hr, 1 + |M|, by positivity, ?_⟩
  intro p hp h hh
  have hd (v : ScoreSpace) (hv : v ∈ Metric.closedBall (0 : ScoreSpace) r) :=
    (partial_gradient (ha p hp v hv).1).hasFDerivWithinAt
      (s := Metric.closedBall (0 : ScoreSpace) r)
  have hb (v : ScoreSpace) (hv : v ∈ Metric.closedBall (0 : ScoreSpace) r) :
      ‖jointHessian q (v, p)‖ ≤ 1 + |M| :=
    (norm_le_norm_sub_add _ _).trans (add_le_add (ha p hp v hv).2.le
      ((hm p hp).trans (le_abs_self _)))
  apply residual_of_gradient hs (hi hp) (by positivity)
  intro v hv
  have hv' : v ∈ Metric.closedBall (0 : ScoreSpace) r := by simpa using hv.trans hh
  refine ⟨(ha p hp v hv').1, ?_⟩
  simpa using Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hd hb
    (convex_closedBall _ _) (Metric.mem_closedBall_self hr.le) hv'

/-- Supply only the two tails. Compactness handles the middle and the
added constant preserves square integrability of the radius weight. -/
theorem patch_tails (hs : 0 < q.1.2) {d : ℝ} (hd : 0 < d) {w B : ℝ → ℝ}
    (hn : ∀ p, 0 ≤ B p)
    (ht : ∀ p ∈ Ioo (0 : ℝ) 1, p ∉ core d → ∀ h : ScoreSpace,
      ‖h‖ * |w p| < 1 → |residual q h p| ≤ ‖h‖ ^ 2 * B p) :
    ∃ A ≥ (0 : ℝ), ∃ C ≥ (0 : ℝ),
      TailBound q (fun p ↦ |w p| + A) (fun p ↦ B p + C) := by
  obtain ⟨r, hr, C, hC, hc⟩ := core_taylor hs (K := core d) isCompact_Icc
    (fun _ h ↦ ⟨hd.trans_le h.1, h.2.trans_lt (sub_lt_self _ hd)⟩)
  refine ⟨r⁻¹, by positivity, C, hC, ?_⟩
  intro p hp h hh
  rw [abs_of_nonneg (by positivity : 0 ≤ |w p| + r⁻¹), mul_add] at hh
  by_cases hm : p ∈ core d
  · have hsmall : ‖h‖ * r⁻¹ < 1 := lt_of_le_of_lt
      (le_add_of_nonneg_left (by positivity)) hh
    rw [← div_eq_mul_inv, div_lt_one hr] at hsmall
    exact (hc p hm h hsmall.le).trans (mul_le_mul_of_nonneg_left
      (le_add_of_nonneg_left (hn p)) (sq_nonneg _))
  exact (ht p hp hm h (lt_of_le_of_lt (le_add_of_nonneg_right (by positivity)) hh)).trans
    (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right hC) (sq_nonneg _))

/-- Slack exponents may be chosen strictly above the true shapes, so
logarithmic factors can be absorbed without reaching the half boundary. -/
def powerWeight (a b c p : ℝ) := c * (p ^ (-a) + (1 - p) ^ (-b))

theorem powerWeight_L2 {a b : ℝ} (ha : a < 1 / 2) (hb : b < 1 / 2) (c : ℝ) :
    MemLp (powerWeight a b c) 2 unitLaw :=
  ((power_memLp ha).add ((power_memLp hb).comp_measurePreserving reflection)).const_mul c

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- A single scalar estimate near the ends implies both integrability
of the operator and the full stochastic expansion. -/
theorem power_tail_windows (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    {a b c d : ℝ} (ha : a < 1 / 2) (hb : b < 1 / 2) (hd : 0 < d)
    (ht : ∀ p ∈ Ioo (0 : ℝ) 1, p ∉ core d → ∀ h : ScoreSpace,
      ‖h‖ * |powerWeight a b c p| < 1 →
      |residual q h p| ≤ ‖h‖ ^ 2 * powerWeight a b c p ^ 2) :
    Integrable (fun p ↦ jointHessian q (0, p)) unitLaw ∧
    ∀ R ε : ℝ, 0 < R → 0 < ε →
      ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ h : ScoreSpace, ‖h‖ ≤ R / √(n : ℝ) →
        |(∑ i ∈ Finset.range n, residual q h (s.obs i ω)) -
          n * ⟪meanHessian q h, h⟫ / 2| ≤ ε := by
  obtain ⟨A, _, C, hC, bound⟩ := patch_tails hs hd
    (B := fun p ↦ powerWeight a b c p ^ 2) (fun _ ↦ sq_nonneg _) ht
  have hw := powerWeight_L2 ha hb c
  have hm : Measurable (powerWeight a b c) := by unfold powerWeight; fun_prop
  have hi := hw.integrable_sq.add (integrable_const C)
  have hn (p : ℝ) := add_nonneg (sq_nonneg (powerWeight a b c p)) hC
  have hJ := bound.integrable hs hi hn
  exact ⟨hJ, fun _ _ hR he ↦ full_windows s hs (hm.norm.add measurable_const)
    (hw.norm.add (memLp_const A)) ((hm.pow_const 2).add measurable_const)
    hi hn bound hJ hR he⟩

open Asymptotics.FKMLGlobal

/-- Shape acceleration of the negative tail, including at shape zero. -/
def acceleration (a p : ℝ) := ∫ u in (1 : ℝ)..p, u ^ (a - 1) * log u ^ 2

private theorem intLogSq (hp : p ∈ Ioc (0 : ℝ) 1) (a : ℝ) :
    IntervalIntegrable (fun u : ℝ ↦ u ^ (a - 1) * log u ^ 2) volume 1 p := by
  apply ContinuousOn.intervalIntegrable
  intro u hu
  have hx := (inside hp hu).1.ne'
  exact (continuousWithinAt_id.rpow_const (.inl hx)).mul ((continuousWithinAt_id.log hx).pow 2)

theorem velocity_shape_deriv (hp : p ∈ Ioc (0 : ℝ) 1) (a : ℝ) :
    HasDerivAt (fun t ↦ velocity t p) (acceleration a p) a := by
  refine (intervalIntegral.hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F := fun t u ↦ u ^ (t - 1) * log u) (F' := fun t u ↦ u ^ (t - 1) * log u ^ 2)
    (bound := fun u ↦ ‖u ^ ((a - 1) - 1) * log u ^ 2‖)
    (Ioi_mem_nhds (sub_lt_self a one_pos))
    (Eventually.of_forall fun t ↦ (show Measurable (fun u : ℝ ↦ u ^ (t - 1) * log u)
      by fun_prop).aestronglyMeasurable)
    (intLog hp a) (by fun_prop) ?_ (intLogSq hp (a - 1)).norm ?_).2
  · filter_upwards with u hu t ht
    have hx := inside hp (uIoc_subset_uIcc hu)
    simp only [norm_mul, Real.norm_eq_abs, abs_of_pos (rpow_pos_of_pos hx.1 _)]
    exact mul_le_mul_of_nonneg_right (rpow_le_rpow_of_exponent_ge hx.1 hx.2
      (sub_le_sub_right (show a - 1 ≤ t from le_of_lt ht) 1)) (abs_nonneg _)
  filter_upwards with u hu t _
  have hx := (inside hp (uIoc_subset_uIcc hu)).1
  convert (((hasDerivAt_id' t).sub_const 1).const_rpow hx).mul_const (log u) using 1
  ring

theorem acceleration_bound (hp : p ∈ Ioo (0 : ℝ) 1) (a : ℝ) :
    |acceleration a p| ≤ |log p| ^ 2 * tail a p := by
  have h : p ∈ Ioc (0 : ℝ) 1 := ⟨hp.1, hp.2.le⟩
  have he : (∫ u in p..1, u ^ (a - 1)) = tail a p := by
    rw [intervalIntegral.integral_symm, tail_int h, neg_neg]
  rw [acceleration, intervalIntegral.integral_symm, abs_neg, ← Real.norm_eq_abs,
    ← he, ← intervalIntegral.integral_const_mul]
  refine (intervalIntegral.norm_integral_le_integral_norm hp.2.le).trans ?_
  apply intervalIntegral.integral_mono_on hp.2.le (intLogSq h a).symm.norm
    ((intPower h a).symm.const_mul _)
  intro u hu
  have hx := hp.1.trans_le hu.1
  rw [norm_mul, Real.norm_of_nonneg (rpow_nonneg hx.le _), Real.norm_eq_abs,
    abs_pow, abs_of_nonpos (log_nonpos hx.le hu.2), abs_of_nonpos (log_nonpos hp.1.le hp.2.le),
    mul_comm]
  exact mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (neg_nonneg.mpr (log_nonpos hx.le hu.2))
    (neg_le_neg (log_le_log hp.1 hu.1)) 2) (rpow_nonneg hx.le _)

theorem tail_log_bound (hp : p ∈ Ioo (0 : ℝ) 1) (a : ℝ) :
    tail a p ≤ (1 + p ^ a) * |log p| := by
  have h : p ∈ Ioc (0 : ℝ) 1 := ⟨hp.1, hp.2.le⟩
  have he (b : ℝ) : (∫ u in p..1, u ^ (b - 1)) = tail b p := by
    rw [intervalIntegral.integral_symm, tail_int h, neg_neg]
  have hz : |log p| = tail 0 p := by
    simp [tail, abs_of_nonpos (log_nonpos hp.1.le hp.2.le)]
  rw [hz, ← he, ← he, ← intervalIntegral.integral_const_mul]
  apply intervalIntegral.integral_mono_on hp.2.le (intPower h a).symm
    ((intPower h 0).symm.const_mul _)
  intro u hu
  have hx := hp.1.trans_le hu.1
  rw [zero_sub, rpow_neg_one, rpow_sub_one hx.ne', div_eq_mul_inv]
  apply mul_le_mul_of_nonneg_right _ (inv_nonneg.mpr hx.le)
  rcases le_total 0 a with ha | ha
  · exact (rpow_le_one hx.le hu.2 ha).trans (le_add_of_nonneg_right (rpow_nonneg hp.1.le _))
  exact (rpow_le_rpow_of_nonpos hp.1 hu.1 ha).trans (le_add_of_nonneg_left zero_le_one)

/-- In a moving shape neighborhood the exponential factor is uniformly
bounded. This controls the second shape derivative even across zero. -/
theorem moving_acceleration (hp : p ∈ Ioo (0 : ℝ) 1) (a : ℝ) {x : ℝ}
    (hx : |log p * x| ≤ 1) :
    |acceleration (a + x) p| ≤ |log p| ^ 3 * (1 + p ^ a * exp 1) := by
  have hl : p ^ x ≤ exp 1 := by
    rw [rpow_def_of_pos hp.1]
    exact exp_le_exp.mpr ((le_abs_self _).trans hx)
  refine (acceleration_bound hp _).trans ?_
  refine (mul_le_mul_of_nonneg_left (tail_log_bound hp _) (sq_nonneg _)).trans ?_
  rw [rpow_add hp.1]
  calc
    _ = |log p| ^ 3 * (1 + p ^ a * p ^ x) := by ring
    _ ≤ _ := by have := hp.1; gcongr

end Asymptotics.FKMLRegular
