module

public import Asymptotics.Families.GB2NormalMoments
import Mathlib.Analysis.Calculus.ContDiff.Comp
import Mathlib.Analysis.Calculus.MeanValue
import all Asymptotics.Face.StudentT

set_option linter.style.header false

/-! # Uniform smallness of the moment remainder and its increments

Joint smoothness controls every pair of directions in a compact convex
set. Taking differences before bounding preserves arbitrarily small
distances, as needed for comparisons to a face.

## Deviations

The empirical moments are for standardized normal log observations.
Convergence is in outer probability.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics

/-- If one slice of a smooth family vanishes identically, the nearby
slices have arbitrarily small Lipschitz constants on convex compact sets. -/
theorem small_increments_of_zero_slice {E D : Type*}
    [NormedAddCommGroup E] [NormedSpace ℝ E]
    [NormedAddCommGroup D] [NormedSpace ℝ D]
    {F : E → D → ℝ} {c : E} (hf : ContDiff ℝ 1 (Function.uncurry F))
    (hz : ∀ y, F c y = 0) {K : Set D} (hk : IsCompact K) (hv : Convex ℝ K)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ x in 𝓝 c, ∀ p ∈ K, |F x p| ≤ ε ∧ ∀ q ∈ K, |F x p - F x q| ≤ ε * ‖p-q‖ := by
  have hfull : ContDiff ℝ 1 (Function.uncurry (fun w : E × D ↦ F w.1)) :=
    hf.comp (show ContDiff ℝ 1 (fun u : (E × D) × D ↦ (u.1.1,u.2)) by fun_prop)
  have hd : Continuous (fun w : E × D ↦ fderiv ℝ (F w.1) w.2) :=
    (hfull.fderiv (contDiff_snd (n := 0)) (by simp)).continuous
  have H : ∀ᶠ x in 𝓝 c, ∀ y ∈ K, |F x y| < ε ∧ ‖fderiv ℝ (F x) y‖ < ε := by
    apply hk.eventually_forall_of_forall_eventually
    intro y _
    have h₁ := hf.continuous.abs.continuousAt (x := (c,y))
    have h₂ := hd.norm.continuousAt (x := (c,y))
    exact (h₁.eventually (gt_mem_nhds (by simpa [Function.uncurry,hz] using he))).and
      (h₂.eventually (gt_mem_nhds (by simp [show F c = fun _ ↦ 0 from funext hz,he])))
  filter_upwards [H] with x hx
  have h : ContDiff ℝ 1 (F x) :=
    hf.comp (show ContDiff ℝ 1 (fun p : D ↦ (x,p)) by fun_prop)
  exact fun p hp ↦ ⟨(hx p hp).1.le,fun q hq ↦
    hv.norm_image_sub_le_of_norm_fderiv_le (fun t _ ↦ h.differentiable one_ne_zero t)
      (fun t ht ↦ (hx t ht).2.le) hq hp⟩

namespace GB2Normal
open Face GB2NormalQuadratic
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

def moments (s : IIDSample P N) (n : ℕ) (w : Ω) : Moments :=
  empiricalMean s powers n w

theorem gaussian_integral (k : Fin 7) : (∫ y, powers y k ∂N) = gaussian k := by
  simp only [powers,StudentT.gaussian_moment]
  fin_cases k <;> norm_num [StudentT.normalMgfFactor,gaussian]

theorem moments_limit [IsProbabilityMeasure P] (s : IIDSample P N) :
    Tendsto (fun i : ℕ × Ω ↦ moments s i.1 i.2) (highProbability P) (𝓝 gaussian) := by
  apply tendsto_pi_nhds.mpr
  intro k
  let f := fun y ↦ powers y k
  have hm : Measurable f := by unfold f powers; fun_prop
  have hi : Integrable f N := StudentT.gaussian_power_integrable k.val
  have hc : TendstoInMeasure P (empiricalMean s f) atTop (fun _ ↦ gaussian k) := by
    rw [← gaussian_integral]
    apply tendstoInMeasure_of_tendsto_ae _ (s.empiricalMean_tendsto_ae hm hi)
    intro n
    exact ((Finset.aemeasurable_fun_sum _ fun j _ ↦ hm.comp_aemeasurable
      (s.law j).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable
  rw [Metric.tendsto_nhds]
  intro ε he
  rw [highProbability_iff]
  simpa only [not_lt,moments,f,empiricalMean,Pi.smul_apply,Finset.sum_apply] using
    tendstoInMeasure_iff_dist.mp hc ε he

theorem uniform_moments [IsProbabilityMeasure P] (s : IIDSample P N) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ t : ℝ, |t| < δ →
      let R := remainder t (moments s i.1 i.2)
      ∀ p : Chart, ‖p‖ ≤ 2 → |R p| ≤ ε ∧ ∀ q : Chart, ‖q‖ ≤ 2 →
        |R p - R q| ≤ ε * ‖p-q‖ := by
  have H := small_increments_of_zero_slice
    (F := fun a : ℝ × Moments ↦ remainder a.1 a.2) (c := (0,gaussian))
    remainder_smooth remainder_zero (isCompact_closedBall (0 : Chart) 2)
    (convex_closedBall _ _) he
  obtain ⟨δ,hd,hδ⟩ := Metric.eventually_nhds_iff.mp H
  refine ⟨δ,hd,?_⟩
  filter_upwards [Metric.tendsto_nhds.mp (moments_limit s) δ hd] with i hi
  intro t ht
  have h := hδ (y := (t,moments s i.1 i.2)) (by
    rw [Prod.dist_eq,max_lt_iff,Real.dist_eq,sub_zero]; exact ⟨ht,hi⟩)
  simpa only [Metric.mem_closedBall,dist_zero_right] using h

end
end GB2Normal
end Asymptotics
end
