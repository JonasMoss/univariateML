module

public import Asymptotics.Families.GenBetaSoftAffinity
public import Asymptotics.Families.GenBetaSoftBounded
public import Asymptotics.Families.GenBetaFixedEmpirical
import all Asymptotics.Families.GenBetaFixedEmpirical
import Asymptotics.Families.LeftInvBurrCollar
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-! # Uniform localization of finite fits at the power face

In the coordinates of the true exponential sample, finite competitors
have support starting at the negative shift. Above upper shape one use
the log-concave comparison on that whole support. Below one the kernels
decrease, so the positive shift supplies a uniform peak bound on the
observed half-line. The bounded subdensity comparison applies there.

## Deviations

The true shift and rate are strictly positive. These inequalities
control every finite candidate meeting the log likelihood at truth.
-/

public section
open MeasureTheory ProbabilityTheory Filter Topology Set Real
namespace Asymptotics.GenBetaSoft

open GenBetaPowerLocal (V positiveDomain)
open GenBetaSuperunitShape (physicalLog physicalLog_measurable physical_integrable)
open Face (highProbability highProbability_iff highProbability_atTop)
variable {r c : ℝ} {v : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [IsProbabilityMeasure P]

private theorem shifted_mass (hv : v ∈ positiveDomain) (c : ℝ) :
    IntegrableOn (fun x ↦ exp (physicalLog v (c + x))) (Ioi (-c)) volume ∧
    (∫ x in Ioi (-c), exp (physicalLog v (c + x))) = 1 := by
  have ht := (measurePreserving_add_left volume c).setIntegral_preimage_emb
    (Homeomorph.addLeft c).measurableEmbedding (fun y ↦ exp (physicalLog v y)) (Ioi 0)
  have hs : (fun x ↦ c + x) ⁻¹' Ioi 0 = Ioi (-c) := by
    ext x
    simp only [mem_preimage, mem_Ioi]
    constructor <;> intro h <;> linarith
  rw [hs, (physical_integrable hv).2] at ht
  exact ⟨Integrable.of_integral_ne_zero (by rw [ht]; norm_num), ht⟩

private theorem shifted_concave (hv : v ∈ positiveDomain) (hv' : 1 ≤ v 2) (c : ℝ) :
    ConcaveOn ℝ (Ioi (-c)) (fun x ↦ physicalLog v (c + x)) := by
  refine ⟨convex_Ioi _, ?_⟩
  intro x hx y hy a b ha hb hab
  have h (z : ℝ) (hz : z ∈ Ioi (-c)) : c + z ∈ Ioi (0 : ℝ) :=
    show 0 < c + z by linarith only [show -c < z from hz]
  have he : c + (a • x + b • y) = a • (c + x) + b • (c + y) := by
    simp only [smul_eq_mul]
    linear_combination -c * hab
  dsimp only
  rw [he]
  exact (GenBetaSuperunitShape.concave_superunit hv hv').2 (h _ hx) (h _ hy) ha hb hab

private theorem shifted_bounded (hv : v ∈ positiveDomain) (hv' : v 2 ≤ 1) (hc : 0 < c) :
    AntitoneOn (fun x ↦ physicalLog v (c + x)) (Ioi 0) ∧
    ∀ x > (0 : ℝ), exp (physicalLog v (c + x)) ≤ exp (-log c) := by
  have he (x : ℝ) (hx : 0 < x) : physicalLog v x = GenBetaMoving.logKernel v x := by
    rw [GenBetaSuperunitShape.physicalLog_eq v hx]
    rfl
  have hm : AntitoneOn (physicalLog v) (Ioi 0) := by
    intro x hx y hy hxy
    rw [he x hx, he y hy]
    exact GenBetaFixed.decreasing hv hv' hx hy hxy
  refine ⟨fun x hx y hy hxy ↦ hm (add_pos hc hx) (add_pos hc hy)
    (add_le_add_right hxy c), ?_⟩
  intro x hx
  obtain ⟨hi, hn⟩ := physical_integrable hv
  exact exp_le_exp.mpr ((hm hc (add_pos hc hx) (le_add_of_nonneg_right hx.le)).trans
    (GenBetaFixed.envelope hm hi hn c hc))

theorem finite_gap_of_affinity (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r))
    {D : Set V} (hD : D ⊆ positiveDomain) {η : ℝ} (hη : 0 < η)
    (hgap : ∀ v ∈ D, (∫ x, ratio c r v x ∂expMeasure r) ≤ 1 - η) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ v ∈ D,
      (∑ j ∈ Finset.range i.1, physicalLog v (c + s.obs j i.2)) ≤
        (∑ j ∈ Finset.range i.1, (log r - r * s.obs j i.2)) - i.1 * δ := by
  let _ := isProbabilityMeasure_expMeasure hr
  let f (x : ℝ) := log r - r * x
  have hm : Measurable f := by unfold f; fun_prop
  have hi : Integrable f (expMeasure r) :=
    (integrable_const _).sub (((TauCeti.Probability.memLp_id_expMeasure hr).integrable
      (by norm_num)).const_mul _)
  obtain ⟨δ, hδ, G, hG, hcon⟩ := BetaEmpirical.excludes_event s hm hi
    (LeftInvBurrCollar.exp_window_pos hr (by norm_num) (by norm_num))
    (LeftInvBurrCollar.exp_window_pos hr (by norm_num) (by norm_num)) hη
  have hbd := BetaEmpirical.excludes_bounded s hm hi (exp (-log c)) hη
  have hG' : ∀ᶠ i in highProbability P, i.2 ∈ G i.1 := hG
  have hpos : ∀ᶠ i in highProbability P, ∀ j : ℕ, 0 < s.obs j i.2 := by
    have hp : ∀ᵐ ω ∂P, ∀ j : ℕ, 0 < s.obs j ω := ae_all_iff.mpr fun j ↦
      TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (s.law j)
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr (fun _ ↦ (ae_iff.mp hp).symm)
  refine ⟨min δ (η / 2), lt_min hδ (half_pos hη), ?_⟩
  filter_upwards [hG', hbd, hpos] with i h₁ h₂ hp v hv
  let g (x : ℝ) := physicalLog v (c + x)
  have hg : Measurable g := (physicalLog_measurable v).comp (measurable_const.add measurable_id)
  have hri := ratio_integrable hc hr (hD hv)
  have hrg (u : ℝ) : (∫ x in Ioi u, exp ((g x - f x) / 2) ∂expMeasure r) ≤ 1 - η :=
    (setIntegral_le_integral hri (ae_of_all _ fun _ ↦ (exp_pos _).le)).trans (hgap v hv)
  obtain ⟨hgi, hgn⟩ := shifted_mass (hD hv) c
  rw [← Fin.sum_univ_eq_sum_range (fun j ↦ physicalLog v (c + s.obs j i.2)) i.1,
    ← Fin.sum_univ_eq_sum_range (fun j ↦ log r - r * s.obs j i.2) i.1]
  rcases le_total 1 (v 2) with h | h
  · exact (hcon i.1 i.2 h₁ (-c) g (fun j ↦ (neg_neg_of_pos hc).trans (hp j)) hg
      (shifted_concave (hD hv) h c) hgi hgn hri.integrableOn (hrg _)).trans
      (sub_le_sub_left (mul_le_mul_of_nonneg_left (min_le_left _ _) (Nat.cast_nonneg _)) _)
  obtain ⟨hd, hB⟩ := shifted_bounded (hD hv) h hc
  have hsub : Ioi (0 : ℝ) ⊆ Ioi (-c) := Ioi_subset_Ioi (neg_nonpos.mpr hc.le)
  have hmass : (∫ x in Ioi (0 : ℝ), exp (g x)) ≤ 1 :=
    (setIntegral_mono_set hgi (ae_of_all _ fun _ ↦ (exp_pos _).le)
      (Eventually.of_forall hsub)).trans_eq hgn
  exact (h₂ g (fun j ↦ hp j) hg (GenBetaFixed.levels hd) hB
    (hgi.mono_set hsub) hmass hri.integrableOn (hrg _)).trans
    (sub_le_sub_left (mul_le_mul_of_nonneg_left (min_le_right _ _) (Nat.cast_nonneg _)) _)

theorem finite_gap (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r))
    (A : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ v ∈ positiveDomain,
      ¬ (A < v 0 ∧ |v 0 * v 1 - r| < ε) →
        (∑ j ∈ Finset.range i.1, physicalLog v (c + s.obs j i.2)) ≤
          (∑ j ∈ Finset.range i.1, (log r - r * s.obs j i.2)) - i.1 * δ := by
  obtain ⟨η, hη, hg⟩ := affinity_gap hc hr A he
  let D := {v : V | v ∈ positiveDomain ∧ ¬ (A < v 0 ∧ |v 0 * v 1 - r| < ε)}
  obtain ⟨δ, hδ, h⟩ := finite_gap_of_affinity hr hc s (D := D) (fun _ hv ↦ hv.1)
    hη (fun v hv ↦ hg v hv.1 hv.2)
  exact ⟨δ, hδ, h.mono fun _ hi v hv hn ↦ hi v ⟨hv, hn⟩⟩

theorem finite_localize (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r))
    (A : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ v ∈ positiveDomain,
      (∑ j ∈ Finset.range i.1, (log r - r * s.obs j i.2)) ≤
        (∑ j ∈ Finset.range i.1, physicalLog v (c + s.obs j i.2)) →
        A ≤ v 0 ∧ |v 1 * v 0 - r| < ε := by
  obtain ⟨δ, hδ, hg⟩ := finite_gap hr hc s A he
  filter_upwards [hg, highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
    with i hi hn v hv hwin
  have h : A < v 0 ∧ |v 0 * v 1 - r| < ε := by
    by_contra hbad
    exact not_le_of_gt (sub_lt_self _ (mul_pos (Nat.cast_pos.mpr hn) hδ))
      (hwin.trans (hi v hv hbad))
  exact ⟨h.1.le, by rw [mul_comm]; exact h.2⟩

end Asymptotics.GenBetaSoft
end
