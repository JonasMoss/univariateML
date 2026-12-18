module

public import Asymptotics.Face.BoundComparison
import Mathlib.Analysis.Convex.Extrema

set_option linter.style.header false

/-!
# From a smooth upper bound to the exact optimizer

Maximize the upper bound on a fixed ball twice, with and without the
constraint. A relative expansion puts both maximizers in the smaller
ball of agreement. Exterior exclusion then transfers the constrained
maximum to the original extended likelihood. The unrestricted optimum
on the smaller ball determines exact contact: a constrained maximizer of a
strictly concave function lands on the bound exactly when the ambient
maximizer is on or beyond it.

## Deviations

This deterministic comparison assumes strict concavity of the upper
bound on the larger ball. The normal may be zero for an interior truth.
No differentiability of the extended likelihood is required.
-/

@[expose] public section

open Set RealInnerProductSpace

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]

section Contact
variable {K D : Set E} {t v a b : E} {F : E → ℝ}

/-- Restriction to the feasible half of a convex region preserves strict concavity. -/
theorem strictConcaveOn_bound (hd : ∀ z ∈ K, z ∈ D ↔ 0 ≤ ⟪v, z - t⟫)
    (hf : StrictConcaveOn ℝ K F) : StrictConcaveOn ℝ (K ∩ D) F := by
  apply hf.subset inter_subset_left
  have he : K ∩ D = K ∩ {z | ⟪v, t⟫ ≤ ⟪v, z⟫} := by
    ext z
    simp only [mem_inter_iff, mem_ofPred_eq]
    exact and_congr_right fun hz ↦ by rw [hd z hz, inner_sub_right, sub_nonneg]
  rw [he]
  exact hf.1.inter (convex_halfSpace_ge (innerSL ℝ v).toLinearMap.isLinear _)

/-- Two constrained maximizers in the region must coincide. -/
theorem bound_unique (hd : ∀ z ∈ K, z ∈ D ↔ 0 ≤ ⟪v, z - t⟫)
    (hf : StrictConcaveOn ℝ K F)
    (ha : a ∈ K ∩ D) (hma : IsMaxOn F (K ∩ D) a)
    (hb : b ∈ K ∩ D) (hmb : IsMaxOn F (K ∩ D) b) : a = b :=
  (strictConcaveOn_bound hd hf).eq_of_isMaxOn hma hmb ha hb

/-- The constrained fit lands on the bound exactly when the ambient
maximizer is on or beyond it. This includes a tie at zero depth. -/
theorem bound_contact (hd : ∀ z ∈ K, z ∈ D ↔ 0 ≤ ⟪v, z - t⟫)
    (hf : StrictConcaveOn ℝ K F)
    (ha : a ∈ K ∩ D) (hma : IsMaxOn F (K ∩ D) a)
    (hb : b ∈ K) (hmb : IsMaxOn F K b) :
    ⟪v, a - t⟫ = 0 ↔ ⟪v, b - t⟫ ≤ 0 := by
  constructor
  · intro h
    by_contra! hpos
    have he := bound_unique hd hf ha hma ⟨hb, (hd b hb).mpr hpos.le⟩
      (hmb.of_subset inter_subset_left)
    exact hpos.ne' (he ▸ h)
  · intro h
    refine le_antisymm ?_ ((hd a ha.1).mp ha.2)
    by_contra! hpos
    have hc : Continuous (fun z : E ↦ ⟪v, z - t⟫) :=
      continuous_const.inner (continuous_id.sub continuous_const)
    have hl : IsLocalMaxOn F K a := by
      filter_upwards [self_mem_nhdsWithin,
        mem_nhdsWithin_of_mem_nhds (hc.continuousAt.eventually (lt_mem_nhds hpos))]
        with z hz hz'
      exact hma ⟨hz, (hd z hz).mpr (le_of_lt hz')⟩
    have he := hf.eq_of_isMaxOn
      (IsMaxOn.of_isLocalMaxOn_of_concaveOn ha.1 hl hf.concaveOn) hmb ha.1 hb
    exact hpos.not_ge (he.symm ▸ h)

end Contact

variable [FiniteDimensional ℝ E]

/-- An auxiliary optimum, used only on events where it is unique. -/
noncomputable def windowFit (F : E → ℝ) (t : E) (ρ : ℝ) : E :=
  Classical.epsilon fun x ↦ x ∈ Metric.closedBall t ρ ∧ IsMaxOn F (Metric.closedBall t ρ) x

omit [FiniteDimensional ℝ E] in
private theorem in_window {x t c : E} {s δ ρ : ℝ} (hs : 0 < s) (hδ : δ ≤ 1)
    (hc : ‖c‖ < s * ρ / 2) (hx : ‖s • (x - t) - c‖ ≤ δ * ‖c‖) :
    x ∈ Metric.closedBall t ρ := by
  rw [Metric.mem_closedBall, dist_eq_norm, ← mul_le_mul_iff_right₀ hs]
  have ht := norm_add_le (s • (x - t) - c) c
  rw [sub_add_cancel, norm_smul, Real.norm_of_nonneg hs.le] at ht
  linarith [mul_le_of_le_one_left (norm_nonneg c) hδ]

/-- Move an exact maximizer back from the upper bound without changing
its location or its selection decision. -/
theorem majorant_bound {J : E →L[ℝ] E} (H : Information J)
    {t v w z b : E} {s r ρ ε δ : ℝ} {D : Set E} {F : E → ℝ} {L : E → EReal}
    (hb : J b = z) (hw : J w = v) (hd : v = 0 ∨ 0 < ⟪v, w⟫)
    (hs : 0 < s) (hr : 0 < r) (hrw : ρ ≤ r) (hδ : δ ≤ 1)
    (hcomp : ∀ a c : E, H.curvature / 2 * ‖a - c‖ ^ 2 ≤ ε * ‖a‖ ^ 2 + ε * ‖c‖ ^ 2 →
      ‖a - c‖ ≤ δ * ‖c‖)
    (hbw : ‖b‖ < s * ρ / 2) (hcw : ‖project v w b‖ < s * ρ / 2)
    (hD : ∀ x ∈ Metric.closedBall t r, x ∈ D ↔ 0 ≤ ⟪v, x - t⟫)
    (hf : ContinuousOn F (Metric.closedBall t r))
    (hstrict : StrictConcaveOn ℝ (Metric.closedBall t r) F)
    (hexp : ∀ x ∈ Metric.closedBall t r,
      |F t - F x - criterion J z (s • (x - t))| ≤ ε * ‖s • (x - t)‖ ^ 2)
    (hupper : ∀ x ∈ Metric.closedBall t r ∩ D, L x ≤ (F x : EReal))
    (heq : ∀ x ∈ Metric.closedBall t ρ, L x = (F x : EReal))
    (hgap : ∀ x ∈ D, L t ≤ L x → x ∈ Metric.closedBall t r) :
    let u := s • (windowFit F t ρ - t)
    (∃! a, a ∈ D ∧ IsMaxOn L D a) ∧ ‖u - b‖ ≤ δ * ‖b‖ ∧
    ∀ a ∈ D, IsMaxOn L D a →
      ‖s • (a - t) - project v w b‖ ≤ δ * ‖project v w b‖ ∧
        (⟪v, s • (a - t)⟫ = 0 ↔ ⟪v, u⟫ ≤ 0) := by
  let K := Metric.closedBall t r
  let S := Metric.closedBall t ρ
  let c := project v w b
  have hsub : S ⊆ K := Metric.closedBall_subset_closedBall hrw
  have ht : t ∈ K := Metric.mem_closedBall_self hr.le
  have htd : t ∈ D := (hD _ ht).mpr (by simp)
  have hK : IsCompact K := isCompact_closedBall _ _
  have hKD : IsCompact (K ∩ D) := by
    have he : K ∩ D = K ∩ {x | 0 ≤ ⟪v, x - t⟫} := by
      ext x
      exact and_congr_right (hD x)
    rw [he]
    exact hK.inter_right (isClosed_le continuous_const (by fun_prop))
  obtain ⟨a, ha, hma⟩ := hKD.exists_isMaxOn ⟨t, ht, htd⟩ (hf.mono inter_subset_left)
  obtain ⟨y, hy, hmy⟩ := hK.exists_isMaxOn ⟨t, ht⟩ hf
  have hmem (q : E) (hq : ‖q‖ < s * ρ / 2) : t + s⁻¹ • q ∈ K := by
    apply hsub
    rw [Metric.mem_closedBall, dist_eq_norm, add_sub_cancel_left, norm_smul,
      Real.norm_of_nonneg (inv_nonneg.mpr hs.le), ← div_eq_inv_mul, div_le_iff₀ hs]
    nlinarith [norm_nonneg q]
  have hcf : 0 ≤ ⟪v, c⟫ := by
    rcases hd with hv | hv
    · rw [hv, inner_zero_left]
    · unfold c
      rw [project_depth hv]
      exact le_max_left _ _
  have hck := hmem c hcw
  have hcd : t + s⁻¹ • c ∈ D := by
    rw [hD _ hck, add_sub_cancel_left, real_inner_smul_right]
    exact mul_nonneg (inv_nonneg.mpr hs.le) hcf
  have hx : 0 ≤ ⟪v, s • (a - t)⟫ := by
    rw [real_inner_smul_right]
    exact mul_nonneg hs.le ((hD _ ha.1).mp ha.2)
  have haerr : ‖s • (a - t) - c‖ ≤ δ * ‖c‖ := by
    apply optimal_relative (K := K ∩ D) hs hcomp (fun x hx ↦ hexp x hx.1) ha hma ⟨hck, hcd⟩
    rcases hd with hv | hv
    · have he : c = b := by simp [c, project, hv]
      rw [he]
      exact ambient_growth H hb _
    · exact project_growth H hb hw hv hx
  have hyerr := optimal_relative hs hcomp hexp hy hmy (hmem b hbw) (ambient_growth H hb _)
  have has : a ∈ S := in_window hs hδ hcw haerr
  have hys : y ∈ S := in_window hs hδ hbw hyerr
  have hyt : windowFit F t ρ = y := by
    have hh : windowFit F t ρ ∈ S ∧ IsMaxOn F S (windowFit F t ρ) :=
      Classical.epsilon_spec (show ∃ x ∈ S, IsMaxOn F S x from ⟨y, hys, hmy.of_subset hsub⟩)
    exact (hstrict.subset hsub (convex_closedBall _ _)).eq_of_isMaxOn
      hh.2 (hmy.of_subset hsub) hh.1 hys
  have hta : L t ≤ L a :=
    (hupper _ ⟨ht, htd⟩).trans
      ((EReal.coe_le_coe_iff.mpr (hma ⟨ht, htd⟩)).trans_eq (heq _ has).symm)
  have hmax : IsMaxOn L D a := by
    intro x hx
    change L x ≤ L a
    by_cases h : L t ≤ L x
    · have hxd : x ∈ K ∩ D := ⟨hgap x hx h, hx⟩
      exact (hupper _ hxd).trans ((EReal.coe_le_coe_iff.mpr (hma hxd)).trans_eq (heq _ has).symm)
    · exact (le_of_not_ge h).trans hta
  have hu (x : E) (hx : x ∈ D) (hm : IsMaxOn L D x) : x = a := by
    have hxd : x ∈ K ∩ D := ⟨hgap x hx (hm htd), hx⟩
    have hle : F a ≤ F x := EReal.coe_le_coe_iff.mp
      ((heq _ has).symm.trans_le ((hm ha.2).trans (hupper _ hxd)))
    exact bound_unique hD hstrict hxd (fun _ h ↦ (hma h).trans hle) ha hma
  dsimp only
  rw [hyt]
  refine ⟨⟨a, ⟨ha.2, hmax⟩, fun x hx ↦ hu x hx.1 hx.2⟩, hyerr, ?_⟩
  intro x hx hm
  rw [hu x hx hm]
  refine ⟨haerr, ?_⟩
  have hle : s * ⟪v, y - t⟫ ≤ 0 ↔ ⟪v, y - t⟫ ≤ 0 := by
    nth_rw 1 [← mul_zero s]
    exact mul_le_mul_iff_right₀ hs
  rw [real_inner_smul_right, real_inner_smul_right, mul_eq_zero, or_iff_right hs.ne', hle]
  exact bound_contact hD hstrict ha hma hy hmy

end Asymptotics.Face

end
