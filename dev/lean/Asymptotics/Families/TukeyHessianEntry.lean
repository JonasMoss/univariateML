module

public import Asymptotics.Basic.InteriorLaw
public import Asymptotics.Families.TukeyHessianMean
public import Asymptotics.Families.TukeyCurvatureControl
public import Asymptotics.Families.TukeySupportWindow

set_option linter.style.header false

/-! # Uniform law for mixed Tukey curvature on the localization ball

The observed likelihood is evaluated at the trial parameter while the
empirical law is applied to the ranks at truth. The support comparison
ensures that the same integrable function of these ranks bounds every
trial on the entire ball.

## Deviations

The center and the two directions are fixed. The result gives convergence
in outer probability, so no measurability of a supremum is required.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {p : V}

theorem curvature_law (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p))
    (K : ℝ) (hK : 0 < K) (v w : V) (ε : ℝ) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ∃ q : V, ‖q - p‖ ≤ K * logWindow n ∧
      ε ≤ |empiricalMean s (fun x ↦ observedHessian v w x q) n ω -
        ∫ u in Ioo (0 : ℝ) 1, curvature p v w u|}) atTop (𝓝 0) := by
  have hl' : p 2 < 1 := by linarith
  have hp : p ∈ wideDomain := ⟨hs,hl'.le⟩
  let t : IIDSample P (volume.restrict (Ioo (0 : ℝ) 1)) :=
    ⟨fun i ↦ rankCoord p ∘ s.obs i,
      s.independent.comp (fun _ ↦ rankCoord p) (fun _ ↦ measurable_rankCoord p),
      fun i ↦ HasLaw.comp ⟨(measurable_rankCoord p).aemeasurable, rankCoord_law hp hl'⟩
        (s.law i)⟩
  let f := fun u q ↦ observedHessian v w (physical p u) q
  obtain ⟨h,hh,hi,hb⟩ := (curvature_control hs hl v w).envelope
  have he (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) : f u p = curvature p v w u := by
    simp only [f,observedHessian,probCoord_physical hs hu]
  have hf (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) : |f u p| ≤ h u := by
    rw [he u hu]
    apply hb.self_of_nhds u hu u hu
    rw [sub_self,abs_zero]
    exact half_pos (lt_min hu.1 (sub_pos.mpr hu.2))
  have hr : Tendsto (fun n ↦ K * logWindow n) atTop (𝓝 0) := by
    simpa using logWindow_tendsto.const_mul K
  have hlim := interior_law t (p := p) (f := f) hr hi hh hf
    (fun _ hu ↦ observedHessian_continuous hs v w hu) ε hε
  have hmean : (∫ u in Ioo (0 : ℝ) 1, f u p) = ∫ u in Ioo (0 : ℝ) 1, curvature p v w u :=
    setIntegral_congr_fun measurableSet_Ioo he
  rw [hmean] at hlim
  have hall := (support_window hs hl s K hK).add hlim
  rw [zero_add] at hall
  obtain ⟨δ,hδ,hball⟩ := Metric.eventually_nhds_iff.mp (hb.and
    ((PiLp.continuous_apply 2 _ 1).continuousAt.eventually (lt_mem_nhds hs)))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hall
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hr.eventually (gt_mem_nhds hδ)] with n hn
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  rintro ω ⟨q,hq,hfail⟩
  apply or_iff_not_imp_left.mpr
  intro hgood
  have hgood' := not_not.mp hgood
  obtain ⟨hbq,hsq⟩ := hball (show dist q p < δ by rw [dist_eq_norm]; exact hq.trans_lt hn)
  have hdata (i : ℕ) (hi : i ∈ Finset.range n) :
      f (t.obs i ω) q = observedHessian v w (s.obs i ω) q ∧
      |f (t.obs i ω) q| ≤ h (t.obs i ω) := by
    obtain ⟨u,hu,heq,hallq⟩ := hgood' i hi
    obtain ⟨z,hz,hzq,hzu⟩ := hallq q hq
    have hrank : t.obs i ω = u := by
      change rankCoord p (s.obs i ω) = u
      rw [← heq,rankCoord_physical hp hl' hu]
    rw [hrank]
    unfold f
    rw [heq,← hzq]
    exact ⟨rfl,by rw [observedHessian,probCoord_physical hsq hz]; exact hbq u hu z hz hzu⟩
  refine ⟨q,hq,fun i ↦ (hdata i (Finset.mem_range.mpr i.isLt)).2,?_⟩
  have heq : empiricalMean t (fun u ↦ f u q) n ω =
      empiricalMean s (fun x ↦ observedHessian v w x q) n ω := by
    unfold empiricalMean
    exact congrArg ((n : ℝ)⁻¹ • ·) (Finset.sum_congr rfl fun i hi ↦ (hdata i hi).1)
  rwa [heq]

end Asymptotics.TukeyLambdaRegular.Seam
