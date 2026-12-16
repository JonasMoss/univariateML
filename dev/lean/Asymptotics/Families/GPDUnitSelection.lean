module

public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Basic.ExtendedArgmax
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.GPDJointLimit
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-!
# Measurable joint GPD fitting over the entire scale and shape domain

Rescaling each positive excess to one transfers upper semicontinuity
in the parameters to joint upper semicontinuity. The finite-sample
attainment theorem applies including the inclusive uniform endpoint.

## Deviations

The threshold is fixed. Exact maximization requires strictly positive
excesses, which hold almost surely for the continuous sampling laws here.
No uniqueness or tie-breaking convention is required.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open UnivariateML.GPD

namespace Asymptotics.Endpoint.GPDJoint

variable {n : ℕ} {x : Fin n → ℝ} {σ ξ : ℝ}

theorem product_on_domain (hξ : -1 ≤ ξ) (hs : σ ∈ scaleDomain x ξ) :
    fitLikelihood x (σ, ξ) = exp (UnivariateML.GPD.logLik x σ ξ) := by
  rw [fitLikelihood, UnivariateML.GPD.logLik, exp_sum]
  refine Finset.prod_congr rfl fun i _ ↦ ?_
  obtain ⟨hx,h⟩ := hs.2 i
  change density (x i) σ ξ = exp (logDensity σ ξ (x i))
  by_cases he : ξ = -1
  · subst ξ
    rw [ite_eq_left rfl] at h
    simp [density_uniform hs.1 hx, h, logDensity, exp_neg, exp_log hs.1, one_div]
  rw [ite_eq_right he] at h
  have hp : 0 < 1 + ξ * x i / σ := by
    rw [← div_self hs.1.ne', ← add_div]
    exact div_pos h hs.1
  rw [density_interior hs.1 hx hξ hp, logDensity, sub_eq_add_neg, exp_add, exp_neg (log σ),
    exp_log hs.1, div_eq_inv_mul]

private theorem outside_domain (hx : ∀ i, 0 < x i) (hs : 0 < σ)
    (h : σ ∉ scaleDomain x ξ) : fitLikelihood x (σ, ξ) = 0 := by
  have hb : ¬ ∀ i, if ξ = -1 then x i ≤ σ else 0 < σ + ξ * x i :=
    fun hh ↦ h ⟨hs, fun i ↦ ⟨(hx i).le, hh i⟩⟩
  obtain ⟨i, hi⟩ := not_forall.mp hb
  refine Finset.prod_eq_zero (Finset.mem_univ i) ?_
  change density (x i) σ ξ = 0
  by_cases he : ξ = -1
  · subst ξ
    rw [ite_eq_left rfl] at hi
    rw [density_uniform hs (hx i).le, ite_eq_right hi]
  rw [ite_eq_right he] at hi
  have hn : ξ ≠ 0 := by rintro rfl; simp [hs] at hi
  have hn' : ¬ 0 < 1 + ξ * x i / σ := by
    rw [← div_self hs.ne', ← add_div]
    exact not_lt.mpr (div_nonpos_of_nonpos_of_nonneg (not_lt.mp hi) hs.le)
  simp [density, hn, hn', he]

theorem product_attained (hn : 0 < n) (hx : ∀ i, 0 < x i) :
    ∃ p ∈ fitDomain, IsMaxOn (fitLikelihood x) fitDomain p := by
  obtain ⟨σ, ξ, hξ, hs, hm⟩ := joint_exists hn hx
  refine ⟨(σ, ξ), ⟨hs.1, hξ⟩, ?_⟩
  rintro ⟨s, k⟩ hp
  change fitLikelihood x (s, k) ≤ fitLikelihood x (σ, ξ)
  rw [product_on_domain hξ hs]
  by_cases h : s ∈ scaleDomain x k
  · rw [product_on_domain hp.2 h, exp_le_exp]
    exact hm k hp.2 s h
  rw [outside_domain hx hp.1 h]
  exact (exp_pos _).le

private theorem rescale (u σ ξ : ℝ) :
    density (exp u) σ ξ = density 1 (σ / exp u) ξ / exp u := by
  simpa only [mul_one, mul_div_cancel₀ _ (exp_pos u).ne'] using
    (density_scale_equiv (x := 1) (σ := σ / exp u) (ξ := ξ) (exp_pos u))

private theorem product_usc {K : Set (ℝ × ℝ)} (hK : K ⊆ fitDomain) :
    UpperSemicontinuousOn (fun w : (Fin n → ℝ) × ℝ × ℝ ↦
      (fitLikelihood (fun i ↦ exp (w.1 i)) w.2 : EReal)) (univ ×ˢ K) := by
  intro w hw b hb
  have hp := hK hw.2
  let f (t : ℝ) := ∏ i, (density (exp (w.1 i)) w.2.1 w.2.2 + t)
  have hc : Continuous f := by unfold f; fun_prop
  have he : ∀ᶠ t in 𝓝[>] (0 : ℝ), (f t : EReal) < b :=
    (continuous_coe_real_ereal.comp hc).continuousWithinAt.tendsto.eventually
      (gt_mem_nhds (by simpa [f, fitLikelihood] using hb))
  obtain ⟨t, ht, ht'⟩ := (he.and self_mem_nhdsWithin).exists
  change 0 < t at ht'
  have hu : ∀ᶠ v in 𝓝[univ ×ˢ K] w, ∀ i,
      density (exp (v.1 i)) v.2.1 v.2.2 ≤ density (exp (w.1 i)) w.2.1 w.2.2 + t := by
    refine eventually_all.mpr fun i ↦ ?_
    let r (v : (Fin n → ℝ) × ℝ × ℝ) := (v.2.1 / exp (v.1 i), v.2.2)
    have hr : Continuous r := by unfold r; fun_prop (disch := exact fun _ ↦ (exp_pos _).ne')
    let ε := t * exp (w.1 i) / 2
    have hε : 0 < ε := by unfold ε; positivity
    have hu := hr.continuousAt.continuousWithinAt (s := univ ×ˢ K) (x := w)
    have hh := hu.eventually (density_eventually_upper one_pos (div_pos hp.1 (exp_pos (w.1 i)))
      hp.2 hε)
    let A := density 1 (r w).1 (r w).2
    have hv : Continuous (fun v : (Fin n → ℝ) × ℝ × ℝ ↦ (A + ε) / exp (v.1 i)) := by
      fun_prop (disch := exact fun _ ↦ (exp_pos _).ne')
    have hlt : (A + ε) / exp (w.1 i) < A / exp (w.1 i) + t := by
      unfold ε
      rw [add_div, add_lt_add_iff_left, div_lt_iff₀ (exp_pos _)]
      linarith [mul_pos ht' (exp_pos (w.1 i))]
    filter_upwards [hh, hv.continuousAt.continuousWithinAt.eventually (gt_mem_nhds hlt),
      self_mem_nhdsWithin] with v hv' hl hm
    have hp' := hK hm.2
    rw [rescale, rescale]
    exact (div_le_div_of_nonneg_right (hv' ⟨div_pos hp'.1 (exp_pos _), hp'.2⟩)
      (exp_pos _).le).trans hl.le
  filter_upwards [hu] with v hv
  exact lt_of_le_of_lt (EReal.coe_le_coe_iff.mpr
    (Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg _ _ _) (fun i _ ↦ hv i))) ht

theorem positive_rule (hn : 0 < n) :
    ∃ a : (Fin n → ℝ) → ℝ × ℝ, Measurable a ∧ ∀ x, (∀ i, 0 < x i) →
      a x ∈ fitDomain ∧ IsMaxOn (fitLikelihood x) fitDomain (a x) := by
  have hc : IsLocallyClosed fitDomain :=
    (isOpen_lt (continuous_const (y := (0 : ℝ))) continuous_fst).isLocallyClosed.inter
      (isClosed_le (continuous_const (y := (-1 : ℝ))) continuous_snd).isLocallyClosed
  let := hc.locallyCompactSpace
  have hσ : IsSigmaCompact fitDomain := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  obtain ⟨a,ha,hm⟩ := exists_measurable_argmax_when_attained
    (F := fun u : Fin n → ℝ ↦ fun p ↦ (fitLikelihood (fun i ↦ exp (u i)) p : EReal))
    hσ ⟨(1, 0), one_pos, by norm_num⟩ (fun _ h _ _ ↦ product_usc h)
  refine ⟨fun x ↦ a (fun i ↦ log (x i)), ha.comp
    (Measurable.of_eval fun _ ↦ Real.measurable_log.comp (measurable_pi_apply _)), ?_⟩
  intro x hx
  have H := hm (fun i ↦ log (x i))
  simp only [exp_log (hx _), IsMaxOn, IsMaxFilter, eventually_principal, EReal.coe_le_coe_iff] at H
  exact ⟨H.1, H.2 (product_attained hn hx)⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {c α : ℝ}

/-- A measurable exact fit exists at every width and positive distance exponent. -/
theorem scaled_fits_exist (hc : 0 < c) (hα : 0 < α) (s : IIDSample P (scaledTruthLaw c α)) :
    ∃ M : EstimatorSequence Ω (ℝ × ℝ), ScaledGlobalFits s M := by
  have hr (n : ℕ) : ∃ a : (Fin n → ℝ) → ℝ × ℝ, Measurable a ∧
      ∀ x, 0 < n → (∀ i, 0 < x i) → a x ∈ fitDomain ∧
        IsMaxOn (fitLikelihood x) fitDomain (a x) := by
    by_cases hn : 0 < n
    · obtain ⟨a, ha, hm⟩ := positive_rule hn
      exact ⟨a, ha, fun x _ ↦ hm x⟩
    exact ⟨fun _ ↦ (1, 0), measurable_const, fun _ hp ↦ (hn hp).elim⟩
  choose a ha hm using hr
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun k w ↦ a k (fun i ↦ obs i w),
    fun k ↦ (ha k).comp (Measurable.of_eval fun i : Fin k ↦ ho i)⟩, ?_⟩
  intro k hk
  have he : ∀ᵐ w ∂P, ∀ i, s.obs i w = obs i w :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  have hp : ∀ᵐ x ∂scaledTruthLaw c α, 0 < x := by
    rw [scaledTruthLaw, ae_map_iff (by fun_prop) measurableSet_Ioi]
    exact (powerBetaLaw_support hα).mono fun _ h ↦ mul_pos hc h.1
  have hx : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr hp
  filter_upwards [he, hx] with w hw h
  simp only [hw] at h ⊢
  exact hm k _ hk (fun i ↦ h i)

end Asymptotics.Endpoint.GPDJoint

end
