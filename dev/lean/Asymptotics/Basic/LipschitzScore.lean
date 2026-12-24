module

public import Asymptotics.Basic.DominatedScore
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Score identities with a moving join

## Deviations

Only the density derivative is required throughout the ball. The score
derivative at the truth may fail on a reference-null set. Its radial
Lipschitz bound and a density envelope replace uniform Hessian domination.
-/
@[expose] public section
open Set Filter Topology MeasureTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics
variable {d : ℕ} {X : Type*} [MeasurableSpace X] {μ ν : Measure X}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Differentiate the density-weighted score at the truth only.
No rank, dimension bound, or fourth moment is needed. -/
theorem lipschitzScore (f : X → V → ℝ) (s : X → V → V) (H : X → V →L[ℝ] V)
    {p : V} {K : Set V} (hk : K ∈ 𝓝 p) (hc : Convex ℝ K)
    (hlaw : ν = μ.withDensity fun x ↦ ENNReal.ofReal (f x p))
    (hf : ∀ q ∈ K, Measurable (fun x ↦ f x q))
    (hs : ∀ q ∈ K, Measurable (fun x ↦ s x q))
    (hH : Measurable H)
    (hn : ∀ q ∈ K, (∫ x, f x q ∂μ) = 1)
    (hp : ∀ x q, q ∈ K → 0 ≤ f x q)
    (hd : ∀ x q, q ∈ K → HasFDerivAt (f x) (f x q • innerSL ℝ (s x q)) q)
    (hg : ∀ᵐ x ∂μ, HasFDerivAt (s x) (H x) p)
    (M L : X → ℝ) (hw : Integrable (fun x ↦ M x * (L x + L x^2)) μ)
    (hb : ∀ x q, q ∈ K → f x q ≤ M x)
    (he : ∀ x q, q ∈ K → ‖s x q‖ ≤ L x)
    (hl : ∀ x q, q ∈ K → ‖s x q - s x p‖ ≤ L x * ‖q-p‖) :
    ScoreIdentities ν (fun x ↦ s x p) H := by
  let F (q : V) (x : X) := f x q • s x q
  let G (x : X) := f x p • (H x + scoreOuter (s x p))
  have hpk := mem_of_mem_nhds hk
  have hM (x) := (hp x p hpk).trans (hb x p hpk)
  have hL (x) := (norm_nonneg _).trans (he x p hpk)
  have hm (q) (hq : q ∈ K) : Measurable (F q) := (hf q hq).smul (hs q hq)
  have ho : Measurable (fun x ↦ scoreOuter (s x p)) := by
    have ht : Continuous (scoreOuter (d:=d)) :=
      ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
        (innerSL ℝ).continuous).clm_apply continuous_id
    exact ht.measurable.comp (hs p hpk)
  have hbound (x q) (hq : q ∈ K) : ‖f x q • s x q‖ ≤ M x * L x := by
    rw [norm_smul,Real.norm_of_nonneg (hp x q hq)]
    exact mul_le_mul (hb x q hq) (he x q hq) (norm_nonneg _) (hM x)
  have hb' (x q) (hq : q ∈ K) : ‖f x q • s x q‖ ≤ M x * (L x + L x^2) :=
    (hbound x q hq).trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (sq_nonneg _)) (hM x))
  have hi : Integrable (F p) μ :=
    hw.mono' (hm p hpk).aestronglyMeasurable (ae_of_all _ fun x ↦ hb' x p hpk)
  have hz (q) (hq : K ∈ 𝓝 q) : (∫ x, F q x ∂μ) = 0 :=
    centeredWeightedScore f s hq hf hs hn hd hw hb'
  have hdiff (x q) (hq : q ∈ K) : ‖F q x - F p x‖ ≤ M x * (L x + L x^2) * ‖q-p‖ := by
    have hdf : ‖f x q - f x p‖ ≤ M x * L x * ‖q-p‖ :=
      Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
        (fun t ht ↦ (hd x t ht).hasFDerivWithinAt)
        (fun t ht ↦ by simpa only [norm_smul,innerSL_apply_norm] using hbound x t ht)
        hc hpk hq
    rw [show F q x - F p x = (f x q - f x p) • s x q + f x p • (s x q - s x p) by
      unfold F; rw [sub_smul,smul_sub]; abel]
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,norm_smul,Real.norm_of_nonneg (hp x p hpk)]
    refine (add_le_add (mul_le_mul hdf (he x q hq) (norm_nonneg _) ((norm_nonneg _).trans hdf))
      (mul_le_mul (hb x p hpk) (hl x q hq) (norm_nonneg _) (hM x))).trans ?_
    exact le_of_eq (by ring)
  obtain ⟨hgi,hder⟩ := hasFDerivAt_integral_of_dominated_loc_of_lip'
    (F:=F) (F':=G) (μ:=μ) hk (fun q hq ↦ (hm q hq).aestronglyMeasurable)
    hi ((hf p hpk).smul (hH.add ho)).aestronglyMeasurable (ae_of_all _ hdiff) hw
    (hg.mono fun x hx ↦ by
      refine ((hd x p hpk).smul hx).congr_fderiv ?_
      ext v
      simp [G,scoreOuter,ContinuousLinearMap.smulRight_apply,smul_add,smul_smul,add_comm])
  have hzero : (∫ x, G x ∂μ) = 0 := by
    have heq : (fun t ↦ ∫ x, F t x ∂μ) =ᶠ[𝓝 p] fun _ ↦ (0:V) :=
      (eventually_eventually_nhds.mpr hk).mono hz
    exact (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 0 p)
  have hf' := (hf p hpk).ennreal_ofReal
  have ht := ae_of_all μ fun x ↦ ENNReal.ofReal_lt_top (r:=f x p)
  have hr (x) := ENNReal.toReal_ofReal (hp x p hpk)
  have io : Integrable (fun x ↦ scoreOuter (s x p)) ν := by
    rw [hlaw,integrable_withDensity_iff_integrable_smul' hf' ht]
    apply hw.mono' (hf'.ennreal_toReal.smul ho).aestronglyMeasurable
    filter_upwards [] with x
    change ‖(ENNReal.ofReal (f x p)).toReal • scoreOuter (s x p)‖ ≤ M x * (L x + L x^2)
    rw [norm_smul,hr,Real.norm_of_nonneg (hp x p hpk),norm_scoreOuter]
    exact mul_le_mul (hb x p hpk) ((pow_le_pow_left₀ (norm_nonneg _) (he x p hpk) 2).trans
      (le_add_of_nonneg_left (hL x))) (sq_nonneg _) (hM x)
  have ih : Integrable H ν := by
    have isum : Integrable (fun x ↦ H x + scoreOuter (s x p)) ν := by
      rw [hlaw,integrable_withDensity_iff_integrable_smul' hf' ht]
      simpa only [hr,G] using hgi
    simpa only [Pi.sub_def,add_sub_cancel_right] using isum.sub io
  refine ⟨?_,io,ih,?_,?_⟩
  · rw [hlaw,integrable_withDensity_iff_integrable_smul' hf' ht]
    simpa only [hr,F] using hi
  · rw [hlaw,integral_withDensity_eq_integral_toReal_smul hf' ht]
    simpa only [hr,F] using hz p hk
  · apply eq_neg_of_add_eq_zero_left
    rw [← integral_add ih io,hlaw,integral_withDensity_eq_integral_toReal_smul hf' ht]
    simpa only [hr,G] using hzero

end Asymptotics
end
