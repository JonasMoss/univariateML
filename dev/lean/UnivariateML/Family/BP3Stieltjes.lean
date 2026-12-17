module

public import UnivariateML.Family.BP2Stieltjes
public import Mathlib.Analysis.Analytic.Order
import all UnivariateML.Family.BP2Stieltjes
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Counting Stieltjes zeros with multiplicity

Eliminating a separator at a root u transfers the transform T to a
transform G satisfying (c-u)G(c) = (p-c)T(c). The divided difference
is analytic at the removed root by continuity, so at most one order
is lost there. The initial zero-mass step preserves all orders.
-/

@[expose] public section

open Set MeasureTheory Filter Topology

namespace UnivariateML.BP2.Stieltjes

noncomputable section

variable {a b c u p : ℝ} {f : ℝ → ℝ} {s : List ℝ}

private lemma continuousAt_transform (hf : IntegrableOn f (Icc a b)) (hc : b < c) :
    ContinuousAt (transform f a b) c := by
  obtain ⟨d, hbd, hdc⟩ := exists_between hc
  apply continuousAt_of_dominated (F := fun t y ↦ f y / (t - y))
    (bound := fun y ↦ ‖f y‖ / (d - b)) _ _ (hf.norm.div_const _) _
  · filter_upwards [lt_mem_nhds hc] with t ht using
      (integrable_div_sub hf ht).aestronglyMeasurable
  · filter_upwards [lt_mem_nhds hdc] with t ht
    filter_upwards [ae_restrict_mem measurableSet_Icc] with y hy
    have hdy : d - b ≤ t - y := sub_le_sub (le_of_lt ht) hy.2
    rw [norm_div, Real.norm_of_nonneg ((sub_pos.mpr hbd).trans_le hdy).le]
    exact div_le_div_of_nonneg_left (norm_nonneg _) (sub_pos.mpr hbd) hdy
  · filter_upwards [ae_restrict_mem measurableSet_Icc] with y hy
    exact continuousAt_const.div (continuousAt_id.sub continuousAt_const)
      (sub_ne_zero.mpr (hy.2.trans_lt hc).ne')

private lemma analytic_divided {G T : ℝ → ℝ} (ht : AnalyticAt ℝ T c)
    (hg : ContinuousAt G c) (hu : T u = 0)
    (he : ∀ᶠ t in 𝓝 c, (t - u) * G t = T t) : AnalyticAt ℝ G c := by
  have ha := ht.dslope u
  have heq : dslope T u =ᶠ[𝓝[≠] c] G := by
    have hn : ∀ᶠ t in 𝓝[≠] c, t ≠ u := by
      by_cases h : c = u
      · subst u
        exact self_mem_nhdsWithin
      exact (eventually_ne_nhds h).filter_mono nhdsWithin_le_nhds
    filter_upwards [he.filter_mono nhdsWithin_le_nhds, hn] with t ht hne
    rw [dslope_of_ne T hne, slope_def_field, hu, sub_zero, ← ht,
      mul_div_cancel_left₀ _ (sub_ne_zero.mpr hne)]
  exact ha.congr (eventuallyEq_nhds_of_eventuallyEq_nhdsNE heq
    (tendsto_nhds_unique_of_eventuallyEq ha.continuousAt.continuousWithinAt
      hg.continuousWithinAt heq))

private lemma transfer (hf : IntegrableOn f (Icc a b)) (hu : u ∈ zeros f a b)
    (hg : IntegrableOn (fun y ↦ (y - p) * (u - y)⁻¹ * f y) (Icc a b)) (hc : b < c) :
    analyticOrderAt (transform f a b) c ≤ (if c = u then 1 else 0) +
      analyticOrderAt (transform (fun y ↦ (y - p) * (u - y)⁻¹ * f y) a b) c := by
  by_cases ha : AnalyticAt ℝ (transform f a b) c
  case neg => simp [analyticOrderAt_of_not_analyticAt ha]
  let g := fun y ↦ (y - p) * (u - y)⁻¹ * f y
  have he : ∀ᶠ t in 𝓝 c, (t - u) * transform g a b t = (p - t) * transform f a b t := by
    filter_upwards [lt_mem_nhds hc] with t ht
    have hu' : b < u := hu.1
    have ht' : b < t := ht
    have eq : (t - u) * transform g a b t =
        (p - t) * transform f a b t - (p - u) * transform f a b u := by
      unfold transform
      rw [← integral_const_mul, ← integral_const_mul, ← integral_const_mul,
        ← integral_sub ((integrable_div_sub hf ht').const_mul _)
          ((integrable_div_sub hf hu').const_mul _)]
      apply setIntegral_congr_fun measurableSet_Icc
      intro y hy
      dsimp only [g]
      field_simp [(sub_pos.mpr (hy.2.trans_lt ht')).ne',
        (sub_pos.mpr (hy.2.trans_lt hu')).ne']
      ring
    rwa [hu.2, mul_zero, sub_zero] at eq
  have hp : AnalyticAt ℝ (fun t ↦ p - t) c := analyticAt_const.sub analyticAt_id
  have han := analytic_divided (hp.fun_mul ha) (continuousAt_transform hg hc)
    (u := u) (by simp [hu.2]) he
  have he' := analyticOrderAt_congr (show (fun t ↦ (t - u) * transform g a b t) =ᶠ[𝓝 c]
    (fun t ↦ (p - t) * transform f a b t) from he)
  have hlin : AnalyticAt ℝ (· - u) c := analyticAt_id.sub analyticAt_const
  rw [analyticOrderAt_fun_mul hlin han, analyticOrderAt_fun_mul hp ha] at he'
  have hl : analyticOrderAt (· - u) c = if c = u then 1 else 0 := by
    split
    · subst c; simp
    · exact analyticOrderAt_id_sub_const_of_ne ‹c ≠ u›
  rw [← hl, he']
  exact le_add_self

private lemma sum_order_of_empty {S : Finset ℝ} (hS : ∀ c ∈ S, b < c)
    (he : zeros f a b = ∅) :
    ∑ c ∈ S, analyticOrderAt (transform f a b) c = 0 := by
  apply Finset.sum_eq_zero
  intro c hc
  by_contra h
  exact (eq_empty_iff_forall_notMem.mp he c)
    ⟨hS c hc, apply_eq_zero_of_analyticOrderAt_ne_zero h⟩

/-- Every finite selection of transform zeros to the right of the support
costs at least as many separators as the sum of the orders of the zeros. -/
theorem sum_order_le (hf : IntegrableOn f (Icc a b)) (h0 : ¬ f =ᵐ[volume.restrict (Icc a b)] 0)
    (hs : SignSeparated f a b s) (S : Finset ℝ) (hS : ∀ c ∈ S, b < c) :
    ∑ c ∈ S, analyticOrderAt (transform f a b) c ≤ (s.length : ℕ∞) := by
  classical
  induction s generalizing f with
  | nil =>
    have he := Set.encard_eq_zero.mp (le_antisymm (encard_zeros_le hf h0 hs) (by simp))
    rw [sum_order_of_empty hS he]
    exact zero_le
  | cons p s ih =>
    rcases (zeros f a b).eq_empty_or_nonempty with he | ⟨u, hu⟩
    · rw [sum_order_of_empty hS he]
      exact zero_le
    have hu' : b < u := hu.1
    have hq : ContinuousOn (fun y : ℝ ↦ (u - y)⁻¹) (Icc a b) :=
      (continuousOn_const.sub continuousOn_id).inv₀
        fun _ hy ↦ sub_ne_zero.mpr (hy.2.trans_lt hu').ne'
    obtain ⟨hg, hg0, hgs⟩ := remove_separator hf h0 hs hq
      ((ae_restrict_mem measurableSet_Icc).mono fun y hy ↦
        inv_pos.mpr (sub_pos.mpr (hy.2.trans_lt hu')))
    refine (Finset.sum_le_sum fun c hc ↦ transfer hf hu hg (hS c hc)).trans ?_
    rw [Finset.sum_add_distrib, Finset.sum_ite_eq', List.length_cons, Nat.cast_add,
      Nat.cast_one, add_comm (s.length : ℕ∞)]
    exact add_le_add (by split <;> simp) (ih hg hg0 hgs)

/-- When the density has zero total mass, multiplication by one separator
preserves all root orders without division. -/
theorem sum_order_le_of_integral_eq_zero (hf : IntegrableOn f (Icc a b))
    (h0 : ¬ f =ᵐ[volume.restrict (Icc a b)] 0) (hs : SignSeparated f a b s)
    (hm : (∫ y in Icc a b, f y) = 0) (S : Finset ℝ) (hS : ∀ c ∈ S, b < c) :
    ∑ c ∈ S, analyticOrderAt (transform f a b) c ≤ ((s.length - 1 : ℕ) : ℕ∞) := by
  cases s with
  | nil => exact (integral_ne_zero_of_sign_nil hf h0 hs hm).elim
  | cons p s =>
    let g := fun y ↦ (y - p) * f y
    have h : IntegrableOn g (Icc a b) ∧ (¬ g =ᵐ[volume.restrict (Icc a b)] 0) ∧
        SignSeparated g a b s := by
      simpa only [mul_one, g] using
        remove_separator hf h0 hs (q := fun _ ↦ 1) continuousOn_const
          (Eventually.of_forall fun _ ↦ zero_lt_one)
    obtain ⟨hg, hg0, hgs⟩ := h
    refine le_trans (Finset.sum_le_sum ?_) (sum_order_le hg hg0 hgs S hS)
    intro c hc
    by_cases ha : AnalyticAt ℝ (transform f a b) c
    case neg => simp [analyticOrderAt_of_not_analyticAt ha]
    have he : transform g a b =ᶠ[𝓝 c] (fun t ↦ (t - p) * transform f a b t) := by
      filter_upwards [lt_mem_nhds (hS c hc)] with t ht
      have ht' : b < t := ht
      have eq : transform g a b t =
          (t - p) * transform f a b t - (∫ y in Icc a b, f y) := by
        unfold transform
        rw [← integral_const_mul, ← integral_sub ((integrable_div_sub hf ht').const_mul _) hf]
        apply setIntegral_congr_fun measurableSet_Icc
        intro y hy
        dsimp only [g]
        field_simp [(sub_pos.mpr (hy.2.trans_lt ht')).ne']
        ring
      rwa [hm, sub_zero] at eq
    rw [analyticOrderAt_congr he, analyticOrderAt_fun_mul
      (show AnalyticAt ℝ (· - p) c from analyticAt_id.sub analyticAt_const) ha]
    exact le_add_self

end
end UnivariateML.BP2.Stieltjes
