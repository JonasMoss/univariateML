module

public import Asymptotics.Families.NIGIGCurvature
public import Asymptotics.Families.NIGIGExpansionCrossing
public import Asymptotics.Families.NIGNoiseDecision
import Mathlib.Tactic

set_option linter.style.header false

/-! # Local quadratic likelihood at positive-rate inverse Gaussian truth

In a bounded root-n window the likelihood has a uniform two-sided
expansion. In a fixed small neighborhood an upper bound holds with
an arbitrarily small relative error on the quadratic scale, including
trials that cross the threshold.

## Deviations

The observations are oriented distances at true threshold zero.
Real logarithms are used. On the zero-noise face only supported trials
represent genuine log likelihoods. The upper bound also holds under
the totalized logarithm at zero.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGIGExpansion
open NIGContinuationIGLaw NIGContinuationIGScoreMoments

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

noncomputable def loss (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  Face.criterion (op (information h t)) (normalizedScore s (score h t) n ω)

noncomputable def ll (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (u : V) :=
  ∑ i ∈ Finset.range n, logModel (h+u 0) (t+u 1) (u 2) (u 3) (s.obs i ω)

noncomputable def base (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  ∑ i ∈ Finset.range n, log (UnivariateML.NIGFaces.igDensity h t (s.obs i ω))

omit [IsProbabilityMeasure P] in
private theorem decompose (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {n : ℕ} (hn : 0 < n) {ω : Ω} (hx : ∀ i, 0 < s.obs i ω) (v : V) (r : ℝ) :
    ll s n ω (r • v) - base s n ω + loss s n ω (√(n:ℝ) • (r • v)) =
      (∑ i ∈ Finset.range n, (logModel (h+v 0*r) (t+v 1*r) (v 2*r) (v 3*r) (s.obs i ω) -
        approxLog h t (v 0) (v 1) (v 2) (v 3) r (s.obs i ω))) +
      (n:ℝ)*r^2/2 * (empiricalMean s (fun x ↦ curvature h t x v) n ω + info h t v) := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hn2 := sq_sqrt hn'.le
  have hnn : √(n:ℝ) ≠ 0 := by positivity
  have hl : loss s n ω (√(n:ℝ) • (r • v)) =
      (n:ℝ)*r^2/2 * info h t v -
      (∑ i ∈ Finset.range n, linear h t (v 0) (v 1) (v 2) (v 3) (s.obs i ω))*r := by
    simp only [loss,Face.criterion,normalizedScore,map_smul,real_inner_smul_left,
      real_inner_smul_right,sum_inner,projection_eq,info]
    unfold linear NIGContinuationIGConfinement.projection
    field_simp
    linear_combination (r^2 * ⟪op (information h t) v,v⟫) * hn2
  rw [hl]
  have he : ll s n ω (r • v) =
      ∑ i ∈ Finset.range n, logModel (h+v 0*r) (t+v 1*r) (v 2*r) (v 3*r) (s.obs i ω) := by
    simp only [ll,PiLp.smul_apply,smul_eq_mul,mul_comm r]
  rw [he]
  simp only [base,approxLog,empiricalMean,smul_eq_mul,curvature_eq hh ht (hx _),
    Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.sum_mul,← Finset.sum_div]
  field_simp
  ring

omit [IsProbabilityMeasure P] in
private theorem inputs (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {R : ℝ} (hR : 0 < R) :
    ∀ᵐ ω ∂P, (∀ i, 0 < s.obs i ω) ∧ ∀ ε > (0:ℝ), ∀ᶠ n : ℕ in atTop, ∀ v : V, ‖v‖ ≤ R →
      |empiricalMean s (fun x ↦ curvature h t x v) n ω + info h t v| < ε := by
  have hp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr (positive_side hh ht)
  exact hp.and (by simpa only [Metric.mem_closedBall,dist_zero_right] using
    (curvature_uniform hh ht s (isCompact_closedBall (0 : V) R)
      ⟨0,Metric.mem_closedBall_self hR.le⟩))

private theorem coords {v : V} {R : ℝ} (hv : ‖v‖ ≤ R) (i : Fin 4) : |v i| ≤ R :=
  (PiLp.norm_apply_le v i).trans hv

theorem lan (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {R : ℝ} (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ v : V, ‖v‖ ≤ R → 0 ≤ v 3 →
      |ll s n ω ((√(n:ℝ))⁻¹ • v) - base s n ω + loss s n ω v| ≤ ε := by
  obtain ⟨C,_,hc⟩ := sample_cubic hh ht hR s
  have hlim : Tendsto (fun n : ℕ ↦ C * (√(n:ℝ))⁻¹) atTop (𝓝 0) := by
    simpa using ((Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.const_mul C)
  filter_upwards [hc,inputs hh ht s hR] with ω he hi ε hε
  filter_upwards [he,hi.2 ε hε,hlim.eventually (gt_mem_nhds (half_pos hε)),
    eventually_gt_atTop 0] with n hn hu hC hn0 v hv hd
  have hp : 0 < (n:ℝ) := by exact_mod_cast hn0
  have h := decompose hh ht s hn0 hi.1 v (√(n:ℝ))⁻¹
  rw [smul_inv_smul₀ (by positivity : √(n:ℝ) ≠ 0), inv_pow,sq_sqrt hp.le,
    mul_inv_cancel₀ hp.ne'] at h
  rw [h]
  have he' := hn _ _ _ _ (coords hv 0) (coords hv 1) (coords hv 2)
    ⟨hd,(abs_le.mp (coords hv 3)).2⟩
  refine (abs_add_le _ _).trans (le_trans (add_le_add
    ((Finset.abs_sum_le_sum_abs _ _).trans he') le_rfl) ?_)
  rw [abs_mul,abs_of_pos (by norm_num : (0:ℝ)<1/2)]
  linarith only [hC,hu v hv]

theorem upper (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ u : V, ‖u‖ ≤ δ → 0 ≤ u 3 →
      ll s n ω u - base s n ω + loss s n ω (√(n:ℝ) • u) ≤ ε * ‖√(n:ℝ) • u‖^2 := by
  obtain ⟨δ,hδ,C,hC,hc⟩ := sample_upper hh ht zero_lt_one s
  refine ⟨min δ (ε/2/C),by positivity,?_⟩
  filter_upwards [hc,inputs hh ht s zero_lt_one] with ω he hi
  filter_upwards [he,hi.2 ε hε,eventually_gt_atTop 0] with n hn hu hn0 u huv hd
  let v := ‖u‖⁻¹ • u
  have hv : ‖v‖ ≤ 1 := by
    by_cases h : u = 0
    · simp [v,h]
    unfold v
    rw [norm_smul,norm_inv,norm_norm,inv_mul_cancel₀ (norm_ne_zero_iff.mpr h)]
  have hd' : 0 ≤ v 3 := mul_nonneg (by positivity : 0 ≤ ‖u‖⁻¹) hd
  have heq : ‖u‖ • v = u := by
    by_cases hz : u = 0
    · simp [v,hz]
    exact smul_inv_smul₀ (norm_ne_zero_iff.mpr hz) u
  have h := decompose hh ht s hn0 hi.1 v ‖u‖
  rw [heq] at h
  rw [h,norm_smul,norm_of_nonneg (sqrt_nonneg _),mul_pow,sq_sqrt (Nat.cast_nonneg _)]
  have hU := hn _ _ _ _ ‖u‖ (coords hv 0) (coords hv 1) (coords hv 2)
    ⟨hd',(abs_le.mp (coords hv 3)).2⟩ ⟨norm_nonneg _,(le_min_iff.mp huv).1⟩
  have hx := (le_div_iff₀ hC).mp (le_min_iff.mp huv).2
  have hp : 0 ≤ (n:ℝ)*‖u‖^2 := by positivity
  have hy := (abs_le.mp (hu v hv).le).2
  linarith only [hU,mul_le_mul_of_nonneg_left hx hp,mul_le_mul_of_nonneg_left hy hp]

end Asymptotics.NIGIGExpansion
