module

public import Asymptotics.Families.FKMLRegularWindow
public import Asymptotics.Local.EmpiricalTaylor
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform empirical expansion on a compact probability interval

Only observations whose true quantile probabilities belong to a fixed
compact subset of (0,1) enter the sums. We keep the original sample size
in the denominator. The expected Hessian uses the same restriction.

## Deviations
Issue #114. This is a contribution to the original likelihood, without
any renormalization as a conditional density. It does not identify the
mean Hessian with minus the full information or control the omitted tails.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace InnerProductSpace
open Asymptotics.FKMLFractional

namespace Asymptotics.FKMLRegular

abbrev Input := ScoreSpace × ℝ
abbrev Curvature := ScoreSpace →L[ℝ] ScoreSpace

def partialMap (F : Type) [NormedAddCommGroup F] [NormedSpace ℝ F] :
    (Input →L[ℝ] F) →L[ℝ] (ScoreSpace →L[ℝ] F) :=
  (ContinuousLinearMap.compL ℝ ScoreSpace Input F).flip
    (ContinuousLinearMap.inl ℝ ScoreSpace ℝ)

def jointGradient (q : Chart) (z : Input) : ScoreSpace :=
  (toDual ℝ ScoreSpace).symm (partialMap ℝ (fderiv ℝ (jointLog q) z))

def jointHessian (q : Chart) (z : Input) : Curvature :=
  partialMap ScoreSpace (fderiv ℝ (jointGradient q) z)

variable {q : Chart} {z : Input} {h : ScoreSpace} {p : ℝ}

theorem analytic_gradient (hz : AnalyticAt ℝ (jointLog q) z) :
    AnalyticAt ℝ (jointGradient q) z := by
  let B := (toDual ℝ ScoreSpace).symm.toContinuousLinearEquiv.toContinuousLinearMap
  exact (B.analyticAt _).comp (x := z) (((partialMap ℝ).analyticAt _).comp (x := z) hz.fderiv)

theorem analytic_hessian (hz : AnalyticAt ℝ (jointLog q) z) :
    AnalyticAt ℝ (jointHessian q) z :=
  ((partialMap ScoreSpace).analyticAt _).comp (x := z) (analytic_gradient hz).fderiv

theorem partial_log (hz : AnalyticAt ℝ (jointLog q) (h, p)) :
    HasFDerivAt (logAt q p) (innerSL ℝ (jointGradient q (h, p))) h := by
  have hi : HasFDerivAt (fun v : ScoreSpace ↦ (v,p)) (ContinuousLinearMap.inl ℝ ScoreSpace ℝ) h :=
    (hasFDerivAt_id h).prodMk (hasFDerivAt_const p h)
  change HasFDerivAt _ (toDual ℝ ScoreSpace ((toDual ℝ ScoreSpace).symm _)) _
  rw [LinearIsometryEquiv.apply_symm_apply]
  exact hz.differentiableAt.hasFDerivAt.comp h hi

theorem partial_gradient (hz : AnalyticAt ℝ (jointLog q) (h, p)) :
    HasFDerivAt (fun v ↦ jointGradient q (v,p)) (jointHessian q (h, p)) h := by
  have hi : HasFDerivAt (fun v : ScoreSpace ↦ (v,p)) (ContinuousLinearMap.inl ℝ ScoreSpace ℝ) h :=
    (hasFDerivAt_id h).prodMk (hasFDerivAt_const p h)
  exact (analytic_gradient hz).differentiableAt.hasFDerivAt.comp h hi

theorem gradient_zero (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    jointGradient q (0,p) = scoreVector q.2.1 q.2.2 p := by
  apply (toDual ℝ ScoreSpace).injective
  have hf := (partial_log (jointLog_analytic hs hp)).fderiv
  ext v
  exact (congrArg (fun L : ScoreSpace →L[ℝ] ℝ ↦ L v) hf.symm).trans (logAt_fderiv hs hp v)

variable {K : Set ℝ}

/-- All central observations share one parameter neighborhood for a prescribed
tolerance on Hessian variation. -/
theorem central_radius (hs : 0 < q.1.2) (hk : IsCompact K) (hi : K ⊆ Ioo (0 : ℝ) 1)
    {ε : ℝ} (he : 0 < ε) :
    ∃ r > (0 : ℝ), ∀ p ∈ K, ∀ h ∈ Metric.closedBall (0 : ScoreSpace) r,
      AnalyticAt ℝ (jointLog q) (h, p) ∧
      ‖jointHessian q (h, p) - jointHessian q (0,p)‖ < ε := by
  let U := {z : Input | AnalyticAt ℝ (jointLog q) z ∧
    ‖jointHessian q z - jointHessian q (0,z.2)‖ < ε}
  have hsub : ({0} : Set ScoreSpace) ×ˢ K ⊆ interior U := by
    rintro ⟨v,p⟩ ⟨hv,hp⟩
    change v = 0 at hv
    subst v
    have ha := jointLog_analytic hs (hi hp)
    have hc := (analytic_hessian ha).continuousAt
    have hd : ContinuousAt (fun z : Input ↦ jointHessian q (0,z.2)) (0,p) :=
      hc.comp (x := (0,p)) (f := fun z : Input ↦ ((0 : ScoreSpace),z.2))
        (continuousAt_const.prodMk continuousAt_snd)
    rw [mem_interior_iff_mem_nhds]
    have ht : ∀ᶠ z in 𝓝 ((0 : ScoreSpace),p), ‖jointHessian q z - jointHessian q (0,z.2)‖ < ε :=
      (hc.sub hd).norm.eventually (gt_mem_nhds (by simpa using he))
    filter_upwards [(isOpen_analyticAt ℝ (jointLog q)).mem_nhds ha, ht] with z hz ht
    exact ⟨hz,ht⟩
  obtain ⟨u,v,hu,_,h0,hv,huv⟩ := generalized_tube_lemma isCompact_singleton hk
    isOpen_interior hsub
  obtain ⟨r,hr,hr'⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (hu.mem_nhds (h0 rfl))
  refine ⟨r,hr,?_⟩
  intro p hp h hh
  have hmem : (h, p) ∈ u ×ˢ v := ⟨hr' hh, hv hp⟩
  exact interior_subset (huv hmem)

def centralLog (q : Chart) (K : Set ℝ) (p : ℝ) (h : ScoreSpace) :=
  K.indicator (fun u ↦ logAt q u h) p

def centralGradient (q : Chart) (K : Set ℝ) (p : ℝ) (h : ScoreSpace) :=
  K.indicator (fun u ↦ jointGradient q (h,u)) p

def centralHessian (q : Chart) (K : Set ℝ) (p : ℝ) (h : ScoreSpace) :=
  K.indicator (fun u ↦ jointHessian q (h,u)) p

def centerMean (q : Chart) (K : Set ℝ) :=
  ∫ p, centralHessian q K p 0 ∂unitLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem central_hessian_law (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (hk : IsCompact K) (hi : K ⊆ Ioo (0 : ℝ) 1) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean s (fun p ↦ centralHessian q K p 0) n ω)
      atTop (𝓝 (centerMean q K)) := by
  classical
  have hc : ContinuousOn (fun p ↦ jointHessian q (0,p)) K := by
    intro p hp
    exact ((analytic_hessian (jointLog_analytic hs (hi hp))).continuousAt.comp
      (x := p) (f := fun t : ℝ ↦ ((0 : ScoreSpace), t))
      (continuousAt_const.prodMk continuousAt_id)).continuousWithinAt
  apply s.empiricalMean_tendsto_ae
  · exact hc.measurable_piecewise (continuousOn_const (c := (0 : Curvature))) hk.measurableSet
  · have hv : Integrable (K.indicator (fun p ↦ jointHessian q (0,p))) volume :=
      (hc.integrableOn_compact hk).integrable_indicator hk.measurableSet
    exact hv.restrict

private theorem mean_diff_bound (s : IIDSample P unitLaw) {n : ℕ} (hn : 0 < n)
    (ω : Ω) {f g : ℝ → Curvature} {ε : ℝ} (h : ∀ p, ‖f p - g p‖ ≤ ε) :
    ‖empiricalMean s f n ω - empiricalMean s g n ω‖ ≤ ε := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  unfold empiricalMean
  erw [← smul_sub, ← Finset.sum_sub_distrib, norm_smul, Real.norm_of_nonneg (by positivity),
    inv_mul_le_iff₀ hn']
  refine (norm_sum_le _ _).trans ?_
  simpa using (Finset.sum_le_sum (s := Finset.range n)
    (fun i _ ↦ h (s.obs i ω)))

/-- Likelihood error per observation after subtracting its score term and
the quadratic determined by the central population Hessian. -/
def centralError (s : IIDSample P unitLaw) (q : Chart) (K : Set ℝ)
    (n : ℕ) (ω : Ω) (h : ScoreSpace) : ℝ :=
  empiricalMean s (fun p ↦ centralLog q K p h) n ω -
  empiricalMean s (fun p ↦ centralLog q K p 0) n ω -
  ⟪empiricalMean s (K.indicator (scoreVector q.2.1 q.2.2)) n ω, h⟫ -
  ⟪centerMean q K h, h⟫ / 2

theorem central_uniform (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (hk : IsCompact K) (hi : K ⊆ Ioo (0 : ℝ) 1) {ε : ℝ} (he : 0 < ε) :
    ∃ r > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∀ h : ScoreSpace, ‖h‖ ≤ r → |centralError s q K n ω h| ≤ ε * ‖h‖ ^ 2 := by
  obtain ⟨r,hr,hlocal⟩ := central_radius hs hk hi (half_pos he)
  have hL (p : ℝ) (v : ScoreSpace) (hv : v ∈ Metric.closedBall (0 : ScoreSpace) r) :
      HasFDerivAt (centralLog q K p) (innerSL ℝ (centralGradient q K p v)) v := by
    by_cases hp : p ∈ K
    · simpa [centralLog, centralGradient, hp, Set.indicator_of_mem, show centralLog q K p =
        logAt q p by ext; simp [centralLog,hp]] using partial_log (hlocal p hp v hv).1
    have hz : centralLog q K p = fun _ ↦ 0 := by ext; simp [centralLog,hp]
    rw [hz]
    simpa [centralGradient,hp] using hasFDerivAt_const (0 : ℝ) v (𝕜 := ℝ)
  have hG (p : ℝ) (v : ScoreSpace) (hv : v ∈ Metric.closedBall (0 : ScoreSpace) r) :
      HasFDerivAt (centralGradient q K p) (centralHessian q K p v) v := by
    by_cases hp : p ∈ K
    · have heq : centralGradient q K p = fun w ↦ jointGradient q (w,p) := by
        ext; simp [centralGradient,hp]
      rw [heq, centralHessian, indicator_of_mem hp]
      exact partial_gradient (hlocal p hp v hv).1
    have hz : centralGradient q K p = fun _ ↦ 0 := by ext; simp [centralGradient,hp]
    rw [hz]
    simpa [centralHessian,hp] using hasFDerivAt_const (0 : ScoreSpace) v (𝕜 := ℝ)
  have heq : (fun p ↦ centralGradient q K p 0) = K.indicator (scoreVector q.2.1 q.2.2) := by
    funext p
    by_cases hp : p ∈ K
    · simp [centralGradient, hp, gradient_zero hs (hi hp)]
    simp [centralGradient,hp]
  refine ⟨r,hr,?_⟩
  filter_upwards [central_hessian_law s hs hk hi] with ω hω
  filter_upwards [hω.eventually (Metric.ball_mem_nhds _ (half_pos he)),
    eventually_gt_atTop (0 : ℕ)] with n hn hn'
  have hB (v : ScoreSpace) (hv : v ∈ Metric.closedBall (0 : ScoreSpace) r) :
      ‖empiricalMean s (fun p ↦ centralHessian q K p v) n ω - centerMean q K‖ ≤ ε := by
    have hdiff : ∀ p, ‖centralHessian q K p v - centralHessian q K p 0‖ ≤ ε / 2 := by
      intro p
      by_cases hp : p ∈ K
      · simpa [centralHessian,hp] using (hlocal p hp v hv).2.le
      simpa [centralHessian,hp] using (half_pos he).le
    rw [dist_eq_norm] at hn
    refine (norm_sub_le_norm_sub_add_norm_sub _
      (empiricalMean s (fun p ↦ centralHessian q K p 0) n ω) _).trans ?_
    exact (add_le_add (mean_diff_bound s hn' ω hdiff) hn.le).trans_eq (add_halves ε)
  intro h hh
  have ht := EmpiricalTaylor.mean_second_order s hr.le he.le
    (show h ∈ Metric.closedBall (0 : ScoreSpace) r by simpa using hh)
    hL hG n ω (centerMean q K) hB
  rw [heq, sub_zero] at ht
  exact ht

/-- On one probability-one event, the central contribution to the total
log likelihood has uniformly vanishing quadratic error on every fixed
root-n window. The cutoff K is fixed before drawing the sample. -/
theorem central_windows (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (hk : IsCompact K) (hi : K ⊆ Ioo (0 : ℝ) 1) :
    ∀ᵐ ω ∂P, ∀ R : ℝ, 0 < R → ∀ ε : ℝ, 0 < ε → ∀ᶠ n : ℕ in atTop,
      ∀ h : ScoreSpace, ‖h‖ ≤ R / √(n : ℝ) →
        |(n : ℝ) * centralError s q K n ω h| ≤ ε := by
  obtain ⟨δ,_,hp,hlim⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  choose r hr hb using fun k ↦ central_uniform s hs hk hi (hp k)
  filter_upwards [ae_all_iff.mpr hb] with ω hω
  intro R hR ε he
  obtain ⟨k,hk'⟩ := (hlim.eventually (gt_mem_nhds (show 0 < ε / R ^ 2 by positivity))).exists
  have ht : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [hω k, ht.eventually (gt_mem_nhds (hr k)), eventually_gt_atTop (0 : ℕ)]
    with n hn hnR hn'
  intro h hh
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  rw [abs_mul, abs_of_nonneg hn0.le]
  calc
    _ ≤ (n : ℝ) * (δ k * (R / √(n : ℝ)) ^ 2) :=
      mul_le_mul_of_nonneg_left ((hn h (hh.trans hnR.le)).trans
        (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hh 2) (hp k).le)) hn0.le
    _ = δ k * R ^ 2 := by rw [div_pow, Real.sq_sqrt hn0.le]; field_simp
    _ ≤ ε := (le_div_iff₀ (by positivity : 0 < R ^ 2)).mp hk'.le

end Asymptotics.FKMLRegular
