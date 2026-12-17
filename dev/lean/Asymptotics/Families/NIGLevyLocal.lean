module

public import Asymptotics.Families.NIGLevyLoss
public import Asymptotics.Families.NIGLevyCurvature
public import Asymptotics.Families.NIGLevyExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-! # Local likelihood at Lévy truth

On bounded root-n windows the log likelihood at zero tempering rate
has a uniform quadratic approximation. A relative upper bound holds
on a fixed neighborhood, including trials crossing observations.

## Deviations

The true orientation is positive and the threshold is zero. At zero
noise a genuine log likelihood requires all observations to lie above
the trial threshold. The rate must be profiled separately.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw
open NIGIGExpansion (base)

variable {h : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem window (hh : 0 < h) (s : IIDSample P (law h 0))
    {R : ℝ} (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ ε > (0:ℝ), ∀ᶠ n : ℕ in atTop, ∀ v : V, ‖v‖ ≤ R →
      |empiricalMean s (fun x ↦ curvature h x v) n ω + info h v| < ε := by
  simpa only [Metric.mem_closedBall,dist_zero_right] using
    (curvature_uniform hh s (isCompact_closedBall (0 : V) R)
      ⟨0,Metric.mem_closedBall_self hR.le⟩)

private theorem coords {v : V} {R : ℝ} (hv : ‖v‖ ≤ R) (i : Fin 3) : |v i| ≤ R :=
  (PiLp.norm_apply_le v i).trans hv

theorem lan (hh : 0 < h) (s : IIDSample P (law h 0))
    {R : ℝ} (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ v : V, ‖v‖ ≤ R → 0 ≤ v 2 →
      |ll s n ω ((√(n:ℝ))⁻¹ • v) - base s n ω + loss s n ω v| ≤ ε := by
  obtain ⟨C,_,hc⟩ := sample_cubic hh hR s
  have hlim : Tendsto (fun n : ℕ ↦ C * (√(n:ℝ))⁻¹) atTop (𝓝 0) := by
    simpa using ((Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.const_mul C)
  filter_upwards [hc,window hh s hR] with ω he hi ε hε
  filter_upwards [he,hi ε hε,hlim.eventually (gt_mem_nhds (half_pos hε)),
    eventually_gt_atTop 0] with n hn hu hC hn0 v hv hd
  have hp : 0 < (n:ℝ) := by exact_mod_cast hn0
  have h := decompose s hn0 (ω := ω) v (√(n:ℝ))⁻¹
  rw [smul_inv_smul₀ (by positivity : √(n:ℝ) ≠ 0), inv_pow,sq_sqrt hp.le,
    mul_inv_cancel₀ hp.ne'] at h
  rw [h]
  have he' := hn _ _ _ (coords hv 0) (coords hv 1)
    ⟨hd,(abs_le.mp (coords hv 2)).2⟩
  refine (abs_add_le _ _).trans (le_trans (add_le_add
    ((Finset.abs_sum_le_sum_abs _ _).trans he') le_rfl) ?_)
  rw [abs_mul,abs_of_pos (by norm_num : (0:ℝ)<1/2)]
  simp only [curvature,info] at hu
  linarith only [hC,hu v hv]

theorem upper (hh : 0 < h) (s : IIDSample P (law h 0))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ u : V, ‖u‖ ≤ δ → 0 ≤ u 2 →
      ll s n ω u - base s n ω + loss s n ω (√(n:ℝ) • u) ≤ ε * ‖√(n:ℝ) • u‖^2 := by
  obtain ⟨δ,hδ,C,hC,hc⟩ := sample_upper hh zero_lt_one s
  refine ⟨min δ (ε/2/C),by positivity,?_⟩
  filter_upwards [hc,window hh s zero_lt_one] with ω he hi
  filter_upwards [he,hi ε hε,eventually_gt_atTop 0] with n hn hu hn0 u huv hd
  let v := ‖u‖⁻¹ • u
  have hv : ‖v‖ ≤ 1 := by
    by_cases h : u = 0
    · simp [v,h]
    unfold v
    rw [norm_smul,norm_inv,norm_norm,inv_mul_cancel₀ (norm_ne_zero_iff.mpr h)]
  have hd' : 0 ≤ v 2 := mul_nonneg (by positivity : 0 ≤ ‖u‖⁻¹) hd
  have heq : ‖u‖ • v = u := by
    by_cases hz : u = 0
    · simp [v,hz]
    exact smul_inv_smul₀ (norm_ne_zero_iff.mpr hz) u
  have h := decompose s hn0 (ω := ω) v ‖u‖
  rw [heq] at h
  rw [h,norm_smul,norm_of_nonneg (sqrt_nonneg _),mul_pow,sq_sqrt (Nat.cast_nonneg _)]
  have hU := hn _ _ _ ‖u‖ (coords hv 0) (coords hv 1)
    ⟨hd',(abs_le.mp (coords hv 2)).2⟩ ⟨norm_nonneg _,(le_min_iff.mp huv).1⟩
  have hx := (le_div_iff₀ hC).mp (le_min_iff.mp huv).2
  have hp : 0 ≤ (n:ℝ)*‖u‖^2 := by positivity
  simp only [curvature,info] at hu
  have hy := (abs_le.mp (hu v hv).le).2
  linarith only [hU,mul_le_mul_of_nonneg_left hx hp,mul_le_mul_of_nonneg_left hy hp]

end Asymptotics.NIGLevyExpansion
