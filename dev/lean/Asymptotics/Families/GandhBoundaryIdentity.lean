module

public import Asymptotics.Families.GandhBoundaryGrowth
public import Asymptotics.Families.GandhZeroMoments

/-!
# The score identities at h=0

Evaluate the score and Hessian on the normal scale before taking limits.
The common Gaussian reference measure and exponential bounds permit
passage to the boundary in the centered score and information identities.

## Deviations

The argument takes a positive-tail limit of identities in normal
coordinates. It does not differentiate across a changing endpoint.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhTail

namespace Asymptotics.GandhBoundary

noncomputable section

variable {p q u v : E} {g x z : ℝ}

abbrev N := gaussianReal 0 1

theorem integrable_W (c : ℝ) : Integrable (W c) N := by
  have hi (t : ℝ) : Integrable (fun z ↦ exp (t*z)) N := by
    simpa using GandhZeroMoments.finite t 0
  refine (((hi c).add (hi (-c))).const_mul (exp c)).mono'
    (show Continuous (W c) by unfold W; fun_prop).aestronglyMeasurable ?_
  refine ae_of_all _ fun z ↦ ?_
  rw [W,Real.norm_of_nonneg (exp_pos _).le,mul_add,mul_one,exp_add]
  apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
  rcases le_total 0 z with h|h
  · rw [abs_of_nonneg h]
    exact le_add_of_nonneg_right (exp_pos _).le
  · rw [abs_of_nonpos h,mul_neg,← neg_mul]
    exact le_add_of_nonneg_left (exp_pos _).le

theorem W_sq (c z : ℝ) : W c z ^ 2 = W (2*c) z := by
  rw [W,W,pow_two,← exp_add]
  congr 1
  ring

theorem S_cont (hp : pack p ∈ D) (g : ℝ) : Continuous (fun z ↦ S g (p,z)) :=
  continuous_iff_continuousAt.mpr fun z ↦ (S_smooth hp g z).continuousAt.comp
    (continuousAt_const.prodMk continuousAt_id)

theorem H_cont (hp : pack p ∈ D) (g : ℝ) : Continuous (fun z ↦ T g (p,z)) :=
  continuous_iff_continuousAt.mpr fun z ↦ (T_cont hp g z).comp
    (continuousAt_const.prodMk continuousAt_id)

theorem outer_cont : Continuous (scoreOuter (d := 3)) :=
  ((ContinuousLinearMap.smulRightL ℝ E E).continuous.comp
    (innerSL ℝ).continuous).clm_apply continuous_id

theorem interior_id (hp : p ∈ O) (g : ℝ) :
    (∫ z, S g (p,z) ∂N) = 0 ∧
    (∫ z, T g (p,z) ∂N) = -(∫ z, scoreOuter (S g (p,z)) ∂N) := by
  let _ := prob (pack_mem hp) g
  obtain ⟨ρ,hρ,hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (open_O.mem_nhds hp)
  have hc := isCompact_closedBall p ρ
  have h0 := Metric.mem_closedBall_self (x := p) hρ.le
  have hs := smooth_gradient hc hsub g
  obtain ⟨W,hW,hw⟩ := domination hc hsub h0 g
  have hm (q) (hq : q ∈ Metric.closedBall p ρ) : Measurable (fun x ↦ ell g x q) :=
    (cont_x (pack_mem (hsub hq)) g).measurable.log
  have hid : ScoreIdentities (μ g (pack p)) (fun x ↦ grad g x p) (fun x ↦ H g x p) := by
    refine dominatedScore (fun x q ↦ exp (ell g x q - ell g x p)) (grad g) (H g)
      (Metric.closedBall_mem_nhds p hρ) ?_ ?_ (fun _ h ↦ (hs.toMild.cont_x h).measurable)
      (hs.der.cont_x h0).measurable (fun _ h ↦ normalized hp (hsub h) g)
      (fun _ _ _ ↦ (exp_pos _).le) ?_ (fun x q h ↦ (hs.diff x q h).hasFDerivAt) hW ?_
    · simp
    · exact fun q h ↦ ((hm q h).sub (hm p h0)).exp
    · exact fun x _ h ↦ ((deriv_ell (hsub h) g x).sub_const (ell g x p)).exp
    · exact fun x q h ↦ (le_add_of_nonneg_left (norm_nonneg _)).trans (hw x q h)
  have h₁ := hid.centered
  have h₂ := hid.mean
  have hq := (Q_cont (pack p) g).measurable.aemeasurable (μ := N)
  have hg := hs.toMild.cont_x h0
  have hh : Continuous (fun x ↦ H g x p) := hs.der.cont_x h0
  change (∫ x, grad g x p ∂N.map (Q g (pack p))) = 0 at h₁
  change (∫ x, H g x p ∂N.map (Q g (pack p))) =
    -(∫ x, scoreOuter (grad g x p) ∂N.map (Q g (pack p))) at h₂
  have ho : Continuous (fun x ↦ scoreOuter (grad g x p)) := outer_cont.comp hg
  rw [integral_map hq hg.aestronglyMeasurable] at h₁
  rw [integral_map hq hh.aestronglyMeasurable,
    integral_map hq ho.aestronglyMeasurable] at h₂
  simpa only [S_at (pack_mem hp),T_at hp] using And.intro h₁ h₂

theorem identities (hp : pack p ∈ D) (g : ℝ) :
    ScoreIdentities N (fun z ↦ S g (p,z)) (fun z ↦ T g (p,z)) := by
  obtain ⟨r,hr,_,C,_,h⟩ := growth hp g
  have h0 := h p (Metric.mem_ball_self hr) hp
  have ht := raiseTail_tends p
  have hnear : ∀ᶠ t in 𝓝[>] (0:ℝ), raiseTail p t ∈ Metric.ball p r ∩ O := by
    filter_upwards [ht.eventually (Metric.ball_mem_nhds _ hr),self_mem_nhdsWithin] with t hv hw
    exact ⟨hv,raiseTail_mem hp hw⟩
  have hs (z) := (S_smooth hp g z).continuousAt.tendsto.comp
    (ht.prodMk_nhds (tendsto_const_nhds (x := z)))
  have hc (z) := (T_cont hp g z).tendsto.comp
    (ht.prodMk_nhds (tendsto_const_nhds (x := z)))
  have h₁ : Tendsto (fun t ↦ ∫ z, S g (raiseTail p t,z) ∂N) (𝓝[>] 0) (𝓝 (∫ z, S g (p,z) ∂N)) :=
    tendsto_integral_filter_of_dominated_convergence (W C)
      (hnear.mono fun _ ht ↦ (S_cont (pack_mem ht.2) g).aestronglyMeasurable)
      (hnear.mono fun _ ht ↦ ae_of_all _ fun z ↦ (h _ ht.1 (pack_mem ht.2) z).1)
      (integrable_W C) (ae_of_all _ hs)
  have h₂ : Tendsto (fun t ↦ ∫ z, T g (raiseTail p t,z) ∂N) (𝓝[>] 0) (𝓝 (∫ z, T g (p,z) ∂N)) :=
    tendsto_integral_filter_of_dominated_convergence (W C)
      (hnear.mono fun _ ht ↦ (H_cont (pack_mem ht.2) g).aestronglyMeasurable)
      (hnear.mono fun _ ht ↦ ae_of_all _ fun z ↦ (h _ ht.1 (pack_mem ht.2) z).2.1)
      (integrable_W C) (ae_of_all _ hc)
  have bound (w) (hw : w ∈ Metric.ball p r) (hp' : pack w ∈ D) (z) :
      ‖scoreOuter (S g (w,z))‖ ≤ W (2*C) z := by
    rw [norm_scoreOuter,← W_sq]
    exact pow_le_pow_left₀ (norm_nonneg _) (h _ hw hp' z).1 _
  have h₃ : Tendsto (fun t ↦ ∫ z, scoreOuter (S g (raiseTail p t,z)) ∂N) (𝓝[>] 0)
      (𝓝 (∫ z, scoreOuter (S g (p,z)) ∂N)) :=
    tendsto_integral_filter_of_dominated_convergence (W (2*C))
      (hnear.mono fun _ ht ↦ (outer_cont.comp (S_cont (pack_mem ht.2) g)).aestronglyMeasurable)
      (hnear.mono fun _ ht ↦ ae_of_all _ (bound _ ht.1 (pack_mem ht.2)))
      (integrable_W _) (ae_of_all _ fun z ↦ outer_cont.continuousAt.tendsto.comp (hs z))
  refine ⟨(integrable_W C).mono' (S_cont hp g).aestronglyMeasurable
    (ae_of_all _ fun z ↦ (h0 z).1),
    (integrable_W (2*C)).mono' (outer_cont.comp (S_cont hp g)).aestronglyMeasurable
      (ae_of_all _ (bound _ (Metric.mem_ball_self hr) hp)),
    (integrable_W C).mono' (H_cont hp g).aestronglyMeasurable (ae_of_all _ fun z ↦ (h0 z).2.1),
    tendsto_nhds_unique_of_eventuallyEq h₁ tendsto_const_nhds ?_,
    tendsto_nhds_unique_of_eventuallyEq h₂ h₃.neg ?_⟩
  · exact hnear.mono fun _ ht ↦ (interior_id ht.2 g).1
  · exact hnear.mono fun _ ht ↦ (interior_id ht.2 g).2

end
end Asymptotics.GandhBoundary
end
