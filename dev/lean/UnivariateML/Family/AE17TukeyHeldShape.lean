module

public import UnivariateML.Family.AE10TukeyLambda
public import UnivariateML.Family.TL3HeldLambda
public import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tukey lambda with shape held at any real value

Weighted samples on a fixed-count stratum have almost surely at most one
global maximizer when the shape is held at a constant:

* shape and scale held, any real shape other than one and two: three levels
  (`held_shape_scale_ae_unique`, `held_shape_scale_attains_iff`);
* shape held with location and scale free, every real shape: five levels
  (`held_shape_ae_unique`, `held_shape_attains_iff`).

At shapes one and two with the scale held the maximizers fill an interval on
an open set of samples. `AE10TukeyLambda.held_shape_scale` gives that set.
With the scale free the uniform fit is unique for every nonempty sample
(`held_uniform_shape_unique`).

Above shape one the support is closed and the density is positive at its ends,
so a winner can touch one or two levels. `ae_feasible_winners_line_deriv_eq`
needs continuity of the likelihood on the closed feasible set only. It shows
that two winners almost surely have equal scores at each level that neither of
them touches. `ae_unique_of_contact_germs` then counts dimensions: a contact is
an equation between the level and the parameters, just like an equality of
scores, and either one has a simple zero in the level after differentiation.
More levels than the `2 k` parameters of a pair leave a null set.

## Deviations

The written proof fixes the contact levels, applies Fubini and differentiates
the composed likelihood on moving-contact charts. No such charts are used here.
Scores at one shape are separated by their sign on each side of the center and,
at a common center, by scaling them towards it, in place of a curvature argument.

`HeldShapeWinner` compares over the same quantile graph as
`TL3HeldLambda.HeldShapeAttains`. Positive likelihood of a winner is proved, not
assumed. Uniqueness concerns attained maximizers. It says nothing on the
collapse at negative shape, for which attainment is decided by
`TL3HeldLambda.held_lambda_criterion`. The level counts are sufficient and are
not claimed to be necessary.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology Pointwise

namespace UnivariateML.AE17TukeyHeldShape

noncomputable section

/-! ### Maximizers of a likelihood on a closed feasible set -/

/-- `(p, x)` is feasible and `p` beats every strictly feasible competitor. -/
private def Beats {P E : Type*} (F O : Set (P × E)) (L : P × E → ℝ) : Set (P × E) :=
  {z | z ∈ F ∧ ∀ r, (r, z.2) ∈ O → L (r, z.2) ≤ L z}

private theorem beats_closed {P E : Type*} [TopologicalSpace P] [TopologicalSpace E]
    {F O : Set (P × E)} (hF : IsClosed F) (hO : IsOpen O) (hOF : O ⊆ F)
    {L : P × E → ℝ} (hL : ContinuousOn L F) : IsClosed (Beats F O L) := by
  have he : Beats F O L = F ∩ ⋂ r, ({z | (r, z.2) ∈ O}ᶜ ∪
      {z ∈ F ∩ {z | (r, z.2) ∈ F} | L (r, z.2) ≤ L z}) := by
    ext z
    simp only [Beats, mem_ofPred_eq, mem_inter_iff, mem_iInter, mem_union, mem_compl_iff]
    constructor
    · rintro ⟨hz, h⟩
      refine ⟨hz, fun r ↦ ?_⟩
      by_cases hr : (r, z.2) ∈ O
      · exact Or.inr ⟨⟨hz, hOF hr⟩, h r hr⟩
      · exact Or.inl hr
    · rintro ⟨hz, h⟩
      exact ⟨hz, fun r hr ↦ ((h r).resolve_left (not_not_intro hr)).2⟩
  rw [he]
  refine hF.inter (isClosed_iInter fun r ↦ ?_)
  have hc : Continuous fun z : P × E ↦ (r, z.2) := by fun_prop
  refine (hO.preimage hc).isClosed_compl.union ?_
  exact (hF.inter (hF.preimage hc)).isClosed_le
    (hL.comp hc.continuousOn fun z hz ↦ hz.2) (hL.mono inter_subset_left)

private theorem beats_all {P E : Type*} [TopologicalSpace P] [TopologicalSpace E]
    {F O : Set (P × E)} (hOF : O ⊆ F) {L : P × E → ℝ} (hL : ContinuousOn L F) {p : P} {x : E}
    (hp : (p, x) ∈ Beats F O L) {r : P} (hr : (r, x) ∈ F)
    (hd : r ∈ closure {r | (r, x) ∈ O}) : L (r, x) ≤ L (p, x) := by
  have hc : ContinuousWithinAt (fun r ↦ L (r, x)) {r | (r, x) ∈ O} r :=
    (hL (r, x) hr).comp (f := fun r ↦ (r, x)) (by fun_prop) fun r hr ↦ hOF hr
  exact hc.closure_le hd continuousWithinAt_const fun r hr ↦ hp.2 r hr

private theorem pinched_null {P E : Type*} [TopologicalSpace P] [SigmaCompactSpace P]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E] (μ : Measure E) [μ.IsAddHaarMeasure]
    {F O : Set (P × E)} (hF : IsClosed F) (hO : IsOpen O) (hOF : O ⊆ F)
    {L : P × E → ℝ} (hL : ContinuousOn L F) {G : Set E} (hG : MeasurableSet G)
    (hdense : ∀ x ∈ G, ∀ p, (p, x) ∈ F → p ∈ closure {r | (r, x) ∈ O}) (v : E)
    {a b d : ℝ} (hab : b < a) (hd : 0 < d) :
    μ ({x | ∃ p q, (p, x) ∈ Beats F O L ∧ (q, x) ∈ Beats F O L ∧
      ∀ h ∈ Icc 0 d, ((p, x + h • v) ∈ F ∧ L (p, x) + a * h ≤ L (p, x + h • v)) ∧
        ((q, x - h • v) ∈ F ∧ L (q, x) - b * h ≤ L (q, x - h • v))} ∩ G) = 0 := by
  have : ProperSpace E := FiniteDimensional.proper ℝ E
  set B := {x | ∃ p q, (p, x) ∈ Beats F O L ∧ (q, x) ∈ Beats F O L ∧
      ∀ h ∈ Icc 0 d, ((p, x + h • v) ∈ F ∧ L (p, x) + a * h ≤ L (p, x + h • v)) ∧
        ((q, x - h • v) ∈ F ∧ L (q, x) - b * h ≤ L (q, x - h • v))} with hB
  let W := Beats F O L
  have hW : IsClosed W := beats_closed hF hO hOF hL
  have hWF : W ⊆ F := fun z hz ↦ hz.1
  let u₀ (z : (P × P) × E) : P × E := (z.1.1, z.2)
  let v₀ (z : (P × P) × E) : P × E := (z.1.2, z.2)
  let u (h : ℝ) (z : (P × P) × E) : P × E := (z.1.1, z.2 + h • v)
  let w (h : ℝ) (z : (P × P) × E) : P × E := (z.1.2, z.2 - h • v)
  have hu₀ : Continuous u₀ := by unfold u₀; fun_prop
  have hv₀ : Continuous v₀ := by unfold v₀; fun_prop
  have hu (h : ℝ) : Continuous (u h) := by unfold u; fun_prop
  have hw (h : ℝ) : Continuous (w h) := by unfold w; fun_prop
  let S : Set ((P × P) × E) := u₀ ⁻¹' W ∩ v₀ ⁻¹' W
  have hS : IsClosed S := (hW.preimage hu₀).inter (hW.preimage hv₀)
  let C : Set ((P × P) × E) := S ∩ ⋂ h : ℝ, ⋂ _ : h ∈ Icc 0 d,
    ({z ∈ S ∩ u h ⁻¹' F | L (u₀ z) + a * h ≤ L (u h z)} ∩
      {z ∈ S ∩ w h ⁻¹' F | L (v₀ z) - b * h ≤ L (w h z)})
  have hC : IsClosed C := by
    refine hS.inter (isClosed_iInter fun h ↦ isClosed_iInter fun _ ↦ IsClosed.inter ?_ ?_)
    · exact (hS.inter (hF.preimage (hu h))).isClosed_le
        ((hL.comp hu₀.continuousOn
          fun z (hz : z ∈ S ∩ u h ⁻¹' F) ↦ hWF hz.1.1).add continuousOn_const)
        (hL.comp (hu h).continuousOn fun z (hz : z ∈ S ∩ u h ⁻¹' F) ↦ hz.2)
    · exact (hS.inter (hF.preimage (hw h))).isClosed_le
        ((hL.comp hv₀.continuousOn
          fun z (hz : z ∈ S ∩ w h ⁻¹' F) ↦ hWF hz.1.2).sub continuousOn_const)
        (hL.comp (hw h).continuousOn fun z (hz : z ∈ S ∩ w h ⁻¹' F) ↦ hz.2)
  have hm : MeasurableSet B := by
    have himage : B = Prod.snd '' C := by
      ext x
      constructor
      · rintro ⟨p, q, hp, hq, h⟩
        refine ⟨((p, q), x), ⟨⟨hp, hq⟩, mem_iInter₂.mpr fun k hk ↦ ?_⟩, rfl⟩
        exact ⟨⟨⟨⟨hp, hq⟩, (h k hk).1.1⟩, (h k hk).1.2⟩, ⟨⟨hp, hq⟩, (h k hk).2.1⟩, (h k hk).2.2⟩
      · rintro ⟨⟨⟨p, q⟩, y⟩, ⟨h₀, h⟩, rfl⟩
        refine ⟨p, q, h₀.1, h₀.2, fun k hk ↦ ?_⟩
        have h' := mem_iInter₂.mp h k hk
        exact ⟨⟨h'.1.1.2, h'.1.2⟩, h'.2.1.2, h'.2.2⟩
    have hcover : Prod.snd '' C = ⋃ k, Prod.snd '' (compactCovering ((P × P) × E) k ∩ C) := by
      rw [← image_iUnion, ← iUnion_inter, iUnion_compactCovering, univ_inter]
    rw [himage, hcover]
    exact MeasurableSet.iUnion fun k ↦
      (((isCompact_compactCovering _ k).inter_right hC).image continuous_snd).measurableSet
  -- Two points of the pinched set on one line are at least `d` apart.
  have hgap (x : E) (h : ℝ) (hh : 0 < h) (hhd : h ≤ d) (hx : x ∈ B ∩ G)
      (hy : x + h • v ∈ B ∩ G) : False := by
    obtain ⟨⟨p, _, hp, _, h₁⟩, hxG⟩ := hx
    obtain ⟨⟨_, q, _, hq, h₂⟩, hyG⟩ := hy
    obtain ⟨f₁, e₁⟩ := (h₁ h ⟨hh.le, hhd⟩).1
    obtain ⟨f₂, e₂⟩ := (h₂ h ⟨hh.le, hhd⟩).2
    rw [add_sub_cancel_right] at e₂ f₂
    have := beats_all hOF hL hq f₁ (hdense _ hyG p f₁)
    have := beats_all hOF hL hp f₂ (hdense _ hxG q f₂)
    nlinarith [mul_pos (sub_pos.mpr hab) hh]
  let t (k : ℕ) : ℝ := d / (k + 1)
  have ht (k : ℕ) : 0 < t k ∧ t k ≤ d :=
    ⟨by positivity, div_le_self hd.le (by linarith [(Nat.cast_nonneg k : (0 : ℝ) ≤ k)])⟩
  have hanti {k l : ℕ} (hkl : k < l) : t l < t k := by
    have : (k : ℝ) < l := by exact_mod_cast hkl
    exact div_lt_div_of_pos_left hd (by positivity) (by linarith)
  apply Measure.addHaar_eq_zero_of_disjoint_translates μ (fun k ↦ t k • v) _ _ (hm.inter hG)
  · refine (isBounded_iff_forall_norm_le.mpr ⟨d * ‖v‖, ?_⟩)
    rintro _ ⟨k, rfl⟩
    rw [norm_smul, norm_of_nonneg (ht k).1.le]
    exact mul_le_mul_of_nonneg_right (ht k).2 (norm_nonneg _)
  · have key {k l : ℕ} (hkl : k < l) :
        Disjoint ({t k • v} + B ∩ G) ({t l • v} + B ∩ G) := by
      rw [disjoint_left]
      rintro y hy hz
      simp only [singleton_add, image_add_left, mem_preimage] at hy hz
      refine hgap _ (t k - t l) (sub_pos.mpr (hanti hkl)) (by linarith [(ht k).2, (ht l).1]) hy ?_
      convert hz using 1
      module
    intro k l hkl
    rcases hkl.lt_or_gt with h | h
    · exact key h
    · exact (key h).symm

/-- For almost every sample, all global maximizers over a closed feasible set
have equal derivatives along a fixed direction in which both stay feasible.
The objective only needs to be continuous on the feasible set, provided each
feasible parameter is a limit of strictly feasible ones. -/
theorem ae_feasible_winners_line_deriv_eq {P E : Type*} [TopologicalSpace P]
    [SigmaCompactSpace P] [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E] (μ : Measure E) [μ.IsAddHaarMeasure]
    {F O : Set (P × E)} (hF : IsClosed F) (hO : IsOpen O) (hOF : O ⊆ F)
    {L : P × E → ℝ} (hL : ContinuousOn L F) {G : Set E} (hG : MeasurableSet G)
    (hdense : ∀ x ∈ G, ∀ p, (p, x) ∈ F → p ∈ closure {r | (r, x) ∈ O}) (v : E) :
    ∀ᵐ x ∂μ, x ∈ G → ∀ p q, (p, x) ∈ F → (q, x) ∈ F →
      (∀ r, (r, x) ∈ F → L (r, x) ≤ L (p, x)) → (∀ r, (r, x) ∈ F → L (r, x) ≤ L (q, x)) →
      (∀ᶠ h : ℝ in 𝓝 0, (p, x + h • v) ∈ F ∧ (q, x + h • v) ∈ F) →
      ∀ s t : ℝ, HasDerivAt (fun h : ℝ ↦ L (p, x + h • v)) s 0 →
        HasDerivAt (fun h : ℝ ↦ L (q, x + h • v)) t 0 → s = t := by
  have hall : ∀ᵐ x ∂μ, ∀ a b : ℚ, (b : ℝ) < a → ∀ N : ℕ,
      ¬ ((∃ p q, (p, x) ∈ Beats F O L ∧ (q, x) ∈ Beats F O L ∧
        ∀ h ∈ Icc 0 (1 / ((N : ℝ) + 1)),
          ((p, x + h • v) ∈ F ∧ L (p, x) + a * h ≤ L (p, x + h • v)) ∧
          ((q, x - h • v) ∈ F ∧ L (q, x) - b * h ≤ L (q, x - h • v))) ∧ x ∈ G) := by
    refine ae_all_iff.mpr fun a ↦ ae_all_iff.mpr fun b ↦ ?_
    by_cases hab : (b : ℝ) < a
    · filter_upwards [ae_all_iff.mpr fun N : ℕ ↦ measure_eq_zero_iff_ae_notMem.mp
        (pinched_null μ hF hO hOF hL hG hdense v hab (d := 1 / ((N : ℝ) + 1))
          (by positivity))] with x hx _ N
      exact hx N
    · exact ae_of_all _ fun x h ↦ absurd h hab
  filter_upwards [hall] with x hx hxG
  have key (p q : P) (hp : (p, x) ∈ Beats F O L) (hq : (q, x) ∈ Beats F O L)
      (hf : ∀ᶠ h : ℝ in 𝓝 0, (p, x + h • v) ∈ F ∧ (q, x + h • v) ∈ F) (s t : ℝ)
      (hs : HasDerivAt (fun h : ℝ ↦ L (p, x + h • v)) s 0)
      (ht : HasDerivAt (fun h : ℝ ↦ L (q, x + h • v)) t 0) : s ≤ t := by
    by_contra! hts
    obtain ⟨b, hb, hbs⟩ := exists_rat_btwn hts
    obtain ⟨a, hba, ha⟩ := exists_rat_btwn hbs
    have e₁ := hs.isLittleO.def (sub_pos.mpr ha)
    have e₂ := ht.isLittleO.def (sub_pos.mpr hb)
    obtain ⟨d, hd, hball⟩ := Metric.eventually_nhds_iff.mp ((e₁.and e₂).and hf)
    obtain ⟨N, hN⟩ := exists_nat_one_div_lt hd
    refine hx a b hba N ⟨⟨p, q, hp, hq, fun h hh ↦ ⟨⟨?_, ?_⟩, ?_, ?_⟩⟩, hxG⟩
    · exact (hball (y := h) (by
        rw [dist_zero_right, norm_of_nonneg hh.1]; exact hh.2.trans_lt hN)).2.1
    · have := (hball (y := h) (by
        rw [dist_zero_right, norm_of_nonneg hh.1]; exact hh.2.trans_lt hN)).1.1
      simp only [zero_smul, add_zero, sub_zero, smul_eq_mul, norm_of_nonneg hh.1,
        Real.norm_eq_abs] at this
      have := (abs_le.mp this).1
      nlinarith
    · have := (hball (y := -h) (by
        rw [dist_zero_right, norm_neg, norm_of_nonneg hh.1]; exact hh.2.trans_lt hN)).2.2
      simpa only [neg_smul, ← sub_eq_add_neg] using this
    · have := (hball (y := -h) (by
        rw [dist_zero_right, norm_neg, norm_of_nonneg hh.1]; exact hh.2.trans_lt hN)).1.2
      simp only [zero_smul, add_zero, sub_zero, smul_eq_mul, norm_neg, norm_of_nonneg hh.1,
        Real.norm_eq_abs, neg_smul, ← sub_eq_add_neg] at this
      have := (abs_le.mp this).1
      nlinarith
  intro p q hpF hqF hp hq hf s t hs ht
  have hp' : (p, x) ∈ Beats F O L := ⟨hpF, fun r hr ↦ hp r (hOF hr)⟩
  have hq' : (q, x) ∈ Beats F O L := ⟨hqF, fun r hr ↦ hq r (hOF hr)⟩
  exact le_antisymm (key p q hp' hq' hf s t hs ht)
    (key q p hq' hp' (hf.mono fun _ h ↦ h.symm) t s ht hs)

/-! ### Incidence with a separate equation at each level -/

private theorem partial_analytic {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] [CompleteSpace E] {f : E × ℝ → ℝ} {z : E × ℝ}
    (hf : AnalyticAt ℝ f z) :
    AnalyticAt ℝ (fun y : E × ℝ ↦ deriv (fun t ↦ f (y.1, t)) y.2) z := by
  have he : (fun y : E × ℝ ↦ deriv (fun t ↦ f (y.1, t)) y.2) =ᶠ[𝓝 z]
      (fun y ↦ fderiv ℝ f y (0, 1)) := by
    filter_upwards [hf.eventually_analyticAt] with y hy
    have hh : HasDerivAt (fun t : ℝ ↦ (y.1, t)) (0, 1) y.2 :=
      (hasDerivAt_const y.2 y.1).prodMk (hasDerivAt_id y.2)
    exact (hy.differentiableAt.hasFDerivAt.comp_hasDerivAt y.2 hh).deriv
  exact (((ContinuousLinearMap.apply ℝ ℝ ((0, 1) : E × ℝ)).analyticAt
    (x := fderiv ℝ f z)).comp hf.fderiv).congr he.symm

private theorem iterated_partial_analytic {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] [CompleteSpace E] {f : E × ℝ → ℝ} {z : E × ℝ}
    (hf : AnalyticAt ℝ f z) (k : ℕ) :
    AnalyticAt ℝ (fun y : E × ℝ ↦ iteratedDeriv k (fun t ↦ f (y.1, t)) y.2) z := by
  induction k with
  | zero => simpa only [iteratedDeriv_zero, Prod.mk.eta] using hf
  | succ k ih => simpa only [iteratedDeriv_succ] using partial_analytic ih

/-- If each level is a zero of finite order of one of countably many analytic
functions of a parameter and the level, the projection to samples is null as
soon as there are more levels than parameters. The function may change from
level to level. -/
theorem ae_no_mixed_incidence {d n : ℕ} (hdn : d < n) {ι : Type*} [Countable ι]
    (f : ι → (Fin d → ℝ) × ℝ → ℝ) (S : Set ((Fin d → ℝ) × (Fin n → ℝ)))
    (hS : ∀ z ∈ S, ∀ i, ∃ c, AnalyticAt ℝ (f c) (z.1, z.2 i) ∧ ∃ k : ℕ,
      iteratedDeriv k (fun t ↦ f c (z.1, t)) (z.2 i) = 0 ∧
      iteratedDeriv (k + 1) (fun t ↦ f c (z.1, t)) (z.2 i) ≠ 0) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p, (p, x) ∉ S := by
  let F (k : Fin n → ι × ℕ) (z : (Fin d → ℝ) × (Fin n → ℝ)) (i : Fin n) :=
    iteratedDeriv (k i).2 (fun t ↦ f (k i).1 (z.1, t)) (z.2 i)
  let D (k : Fin n → ι × ℕ) (z : (Fin d → ℝ) × (Fin n → ℝ)) (i : Fin n) :=
    iteratedDeriv ((k i).2 + 1) (fun t ↦ f (k i).1 (z.1, t)) (z.2 i)
  let strata (k : Fin n → ι × ℕ) := {z : (Fin d → ℝ) × (Fin n → ℝ) |
    (∀ i, AnalyticAt ℝ (f (k i).1) (z.1, z.2 i)) ∧ (∀ i, F k z i = 0) ∧ ∀ i, D k z i ≠ 0}
  have hF (k : Fin n → ι × ℕ) (z) (hz : z ∈ strata k) : ContDiffAt ℝ 1 (F k) z := by
    apply contDiffAt_pi.mpr
    intro i
    exact (iterated_partial_analytic (hz.1 i) (k i).2).contDiffAt.comp z
      (f := fun y : (Fin d → ℝ) × (Fin n → ℝ) ↦ (y.1, y.2 i)) (by fun_prop)
  have hae := AE1Incidence.ae_no_implicit_incidence hdn strata F
    (fun _ _ hz ↦ funext hz.2.1) hF ?_
  · filter_upwards [hae] with x hx p hp
    choose c hc k hk using hS (p, x) hp
    exact hx (fun i ↦ (c i, k i)) p ⟨hc, fun i ↦ (hk i).1, fun i ↦ (hk i).2⟩
  · intro k z hz
    have hh (i : Fin n) : HasDerivAt
        (iteratedDeriv (k i).2 (fun t ↦ f (k i).1 (z.1, t))) (D k z i) (z.2 i) := by
      have h := (iterated_partial_analytic (hz.1 i) (k i).2).comp
        (f := fun t : ℝ ↦ (z.1, t)) (by fun_prop :
          AnalyticAt ℝ (fun t : ℝ ↦ (z.1, t)) (z.2 i))
      have hdiff : DifferentiableAt ℝ
          (iteratedDeriv (k i).2 (fun t ↦ f (k i).1 (z.1, t))) (z.2 i) := h.differentiableAt
      simp only [D, iteratedDeriv_succ]
      exact hdiff.hasDerivAt
    let A := ContinuousLinearMap.pi (fun i ↦ D k z i •
      (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ))
    have hder : HasFDerivAt (fun x ↦ F k (z.1, x)) A z.2 := by
      apply hasFDerivAt_pi.mpr
      intro i
      exact (hh i).comp_hasFDerivAt z.2
        (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ).hasFDerivAt
    have hinc : HasFDerivAt (fun x : Fin n → ℝ ↦ (z.1, x))
        (ContinuousLinearMap.inr ℝ (Fin d → ℝ) (Fin n → ℝ)) z.2 :=
      ((hasFDerivAt_const z.1 z.2).prodMk (hasFDerivAt_id z.2))
    rw [← ((hF k z hz).differentiableAt_one.hasFDerivAt.comp z.2 hinc).fderiv]
    change (fderiv ℝ (fun x ↦ F k (z.1, x)) z.2).IsInvertible
    rw [hder.fderiv]
    refine ⟨ContinuousLinearEquiv.ofBijective A ?_ ?_, ContinuousLinearEquiv.coe_ofBijective ..⟩
    · apply LinearMap.ker_eq_bot.mpr
      intro x y h
      funext i
      exact mul_left_cancel₀ (hz.2.2 i) (congrFun h i)
    · apply LinearMap.range_eq_top.mpr
      intro y
      refine ⟨fun i ↦ y i / D k z i, ?_⟩
      funext i
      change D k z i * (y i / D k z i) = y i
      field_simp [hz.2.2 i]

open AE5Weighted (score)

/-- Uniqueness for a density on a closed moving interval `[lo p, hi p]` that is
analytic inside and continuous up to the ends. Winners may touch the ends: a
level in contact costs one parameter dimension, as does a level with equal
scores, so more than `2 k` levels leave only a null set of ties. -/
theorem ae_unique_of_contact_germs {k n : ℕ} (hn : k + k < n)
    {lo hi : (Fin k → ℝ) → ℝ} (hlo : AnalyticOnNhd ℝ lo univ) (hhi : AnalyticOnNhd ℝ hi univ)
    {f : (Fin k → ℝ) × ℝ → ℝ}
    (hf : AnalyticOnNhd ℝ f {z | z.2 ∈ Ioo (lo z.1) (hi z.1)})
    (hfc : ContinuousOn f {z | z.2 ∈ Icc (lo z.1) (hi z.1)})
    (hident : ∀ p q, p ≠ q → (∃ t, t ∈ Ioo (lo p) (hi p) ∧ t ∈ Ioo (lo q) (hi q)) →
      ∃ t, t ∈ Ioo (lo p) (hi p) ∧ t ∈ Ioo (lo q) (hi q) ∧ score f p t ≠ score f q t)
    {G : Set (Fin n → ℝ)} (hG : MeasurableSet G)
    (hdense : ∀ x ∈ G, ∀ p, (∀ i, x i ∈ Icc (lo p) (hi p)) →
      p ∈ closure {r | ∀ i, x i ∈ Ioo (lo r) (hi r)})
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, x ∈ G → ∀ p q,
      (∀ i, x i ∈ Icc (lo p) (hi p)) → (∀ i, x i ∈ Icc (lo q) (hi q)) →
      (∀ r, (∀ i, x i ∈ Icc (lo r) (hi r)) →
        ∑ i, (w i : ℝ) * f (r, x i) ≤ ∑ i, (w i : ℝ) * f (p, x i)) →
      (∀ r, (∀ i, x i ∈ Icc (lo r) (hi r)) →
        ∑ i, (w i : ℝ) * f (r, x i) ≤ ∑ i, (w i : ℝ) * f (q, x i)) → p = q := by
  classical
  have clo : Continuous lo := continuousOn_univ.mp hlo.continuousOn
  have chi : Continuous hi := continuousOn_univ.mp hhi.continuousOn
  let F : Set ((Fin k → ℝ) × (Fin n → ℝ)) := {z | ∀ i, z.2 i ∈ Icc (lo z.1) (hi z.1)}
  let O : Set ((Fin k → ℝ) × (Fin n → ℝ)) := {z | ∀ i, z.2 i ∈ Ioo (lo z.1) (hi z.1)}
  let L (z : (Fin k → ℝ) × (Fin n → ℝ)) : ℝ := ∑ i, (w i : ℝ) * f (z.1, z.2 i)
  have hF : IsClosed F := by
    simp only [F, ofPred_forall]
    exact isClosed_iInter fun i ↦ (isClosed_le (by fun_prop) (by fun_prop)).inter
      (isClosed_le (by fun_prop) (by fun_prop))
  have hO : IsOpen O := by
    simp only [O, ofPred_forall]
    exact isOpen_iInter_of_finite fun i ↦ (isOpen_lt (by fun_prop) (by fun_prop)).inter
      (isOpen_lt (by fun_prop) (by fun_prop))
  have hOF : O ⊆ F := fun z hz i ↦ Ioo_subset_Icc_self (hz i)
  have hL : ContinuousOn L F := by
    refine continuousOn_finsetSum _ fun i _ ↦ continuousOn_const.mul ?_
    exact hfc.comp (f := fun z : (Fin k → ℝ) × (Fin n → ℝ) ↦ (z.1, z.2 i))
      (by fun_prop) fun z hz ↦ hz i
  have hscore (p : Fin k → ℝ) (t : ℝ) (ht : t ∈ Ioo (lo p) (hi p)) :
      HasDerivAt (fun s ↦ f (p, s)) (score f p t) t :=
    (hf (p, t) ht).differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
  have hline (x : Fin n → ℝ) (p : Fin k → ℝ) (i : Fin n) (hi' : x i ∈ Ioo (lo p) (hi p)) :
      HasDerivAt (fun h : ℝ ↦ L (p, x + h • Pi.single i 1)) (w i * score f p (x i)) 0 := by
    have h (j : Fin n) : HasDerivAt
        (fun h : ℝ ↦ (w j : ℝ) * f (p, (x + h • (Pi.single i 1 : Fin n → ℝ)) j))
        (if j = i then w i * score f p (x i) else 0) 0 := by
      by_cases hj : j = i
      · subst hj
        rw [ite_eq_left rfl]
        have ha : HasDerivAt (fun h : ℝ ↦ x j + h) 1 0 := (hasDerivAt_id 0).const_add _
        have hs : HasDerivAt (fun s ↦ f (p, s)) (score f p (x j)) (x j + 0) := by
          rw [add_zero]; exact hscore p _ hi'
        simpa using (hs.comp 0 ha).const_mul (w j : ℝ)
      · rw [ite_eq_right hj]
        simpa [Pi.single_eq_of_ne hj] using hasDerivAt_const (0 : ℝ) ((w j : ℝ) * f (p, x j))
    simpa [L] using HasDerivAt.fun_sum (u := Finset.univ) fun j _ ↦ h j
  have hstay (x : Fin n → ℝ) (p : Fin k → ℝ) (i : Fin n) (hx : (p, x) ∈ F)
      (hi' : x i ∈ Ioo (lo p) (hi p)) :
      ∀ᶠ h : ℝ in 𝓝 0, (p, x + h • (Pi.single i 1 : Fin n → ℝ)) ∈ F := by
    have hc : Tendsto (fun h : ℝ ↦ x i + h) (𝓝 0) (𝓝 (x i)) := by
      have : Continuous fun h : ℝ ↦ x i + h := by fun_prop
      simpa using this.tendsto 0
    filter_upwards [hc (Ioo_mem_nhds hi'.1 hi'.2)] with h hh j
    by_cases hj : j = i
    · subst hj
      simpa using Ioo_subset_Icc_self hh
    · simpa [Pi.single_eq_of_ne hj] using hx j
  have hder := ae_all_iff.mpr fun i : Fin n ↦ ae_feasible_winners_line_deriv_eq volume
    hF hO hOF hL hG hdense (Pi.single i 1 : Fin n → ℝ)
  -- The five kinds of equation satisfied by a level of a tied sample.
  let left : (Fin (k + k) → ℝ) →L[ℝ] (Fin k → ℝ) :=
    ContinuousLinearMap.pi (fun i ↦ ContinuousLinearMap.proj (Fin.castAdd k i))
  let right : (Fin (k + k) → ℝ) →L[ℝ] (Fin k → ℝ) :=
    ContinuousLinearMap.pi (fun i ↦ ContinuousLinearMap.proj (Fin.natAdd k i))
  let g : Option (Bool × Bool) → (Fin (k + k) → ℝ) × ℝ → ℝ
    | none => fun z ↦ score f (left z.1) z.2 - score f (right z.1) z.2
    | some (a, b) => fun z ↦ z.2 - (if b then lo else hi) (if a then left z.1 else right z.1)
  let S : Set ((Fin (k + k) → ℝ) × (Fin n → ℝ)) :=
    {z | left z.1 ≠ right z.1 ∧ ∀ i, (∃ c : Bool × Bool,
        z.2 i = (if c.2 then lo else hi) (if c.1 then left z.1 else right z.1)) ∨
      (z.2 i ∈ Ioo (lo (left z.1)) (hi (left z.1)) ∧
        z.2 i ∈ Ioo (lo (right z.1)) (hi (right z.1)) ∧
        score f (left z.1) (z.2 i) = score f (right z.1) (z.2 i))}
  have hUo : IsOpen {z : (Fin k → ℝ) × ℝ | z.2 ∈ Ioo (lo z.1) (hi z.1)} :=
    (isOpen_lt (by fun_prop) (by fun_prop)).inter (isOpen_lt (by fun_prop) (by fun_prop))
  have hsa : AnalyticOnNhd ℝ (fun z : (Fin k → ℝ) × ℝ ↦ score f z.1 z.2)
      {z | z.2 ∈ Ioo (lo z.1) (hi z.1)} :=
    fun z hz ↦ ((ContinuousLinearMap.apply ℝ ℝ ((0, 1) : (Fin k → ℝ) × ℝ)).analyticAt _).comp
      (hf.fderiv_of_isOpen hUo z hz)
  have hinc := ae_no_mixed_incidence hn g S ?_
  · filter_upwards [hder, hinc] with x hx hS hxG p q hp hq hmp hmq
    by_contra hne
    let r := Fin.append p q
    have hl : left r = p := funext (Fin.append_left p q)
    have hr : right r = q := funext (Fin.append_right p q)
    refine hS r ⟨by simpa only [hl, hr] using hne, fun i ↦ ?_⟩
    simp only [hl, hr]
    by_cases h₁ : x i = lo p
    · exact Or.inl ⟨(true, true), by simpa using h₁⟩
    by_cases h₂ : x i = hi p
    · exact Or.inl ⟨(true, false), by simpa using h₂⟩
    by_cases h₃ : x i = lo q
    · exact Or.inl ⟨(false, true), by simpa using h₃⟩
    by_cases h₄ : x i = hi q
    · exact Or.inl ⟨(false, false), by simpa using h₄⟩
    have hip : x i ∈ Ioo (lo p) (hi p) :=
      ⟨(hp i).1.lt_of_ne (Ne.symm h₁), (hp i).2.lt_of_ne h₂⟩
    have hiq : x i ∈ Ioo (lo q) (hi q) :=
      ⟨(hq i).1.lt_of_ne (Ne.symm h₃), (hq i).2.lt_of_ne h₄⟩
    refine Or.inr ⟨hip, hiq, ?_⟩
    exact mul_left_cancel₀ (Nat.cast_ne_zero.mpr (hw i).ne')
      (hx i hxG p q hp hq hmp hmq ((hstay x p i hp hip).and (hstay x q i hq hiq)) _ _
        (hline x p i hip) (hline x q i hiq))
  · rintro ⟨r, x⟩ ⟨hne, hx⟩ i
    rcases hx i with ⟨⟨a, b⟩, hc⟩ | ⟨h₁, h₂, he⟩
    · refine ⟨some (a, b), ?_, 0, ?_, ?_⟩
      · have ha : AnalyticAt ℝ (fun z : (Fin (k + k) → ℝ) × ℝ ↦
            (if b then lo else hi) ((if a then left else right) z.1)) (r, x i) := by
          have h₀ : AnalyticAt ℝ (if b then lo else hi) ((if a then left else right) r) := by
            split_ifs
            all_goals first | exact hlo _ (mem_univ _) | exact hhi _ (mem_univ _)
          exact h₀.comp (x := (r, x i)) (((if a then left else right).analyticAt r).comp
            (x := (r, x i)) analyticAt_fst)
        have := analyticAt_snd.sub ha
        cases a <;> exact this
      · simpa [g, sub_eq_zero] using hc
      · simp only [zero_add, iteratedDeriv_one, g]
        have h := ((hasDerivAt_id (x i)).sub_const
          ((if b then lo else hi) (if a then left r else right r))).deriv
        exact h.trans_ne one_ne_zero
    · refine ⟨none, ?_, ?_⟩
      · let A := left.prodMap (ContinuousLinearMap.id ℝ ℝ)
        let B := right.prodMap (ContinuousLinearMap.id ℝ ℝ)
        exact ((hsa (left r, x i) h₁).comp (x := (r, x i)) (A.analyticAt (r, x i))).sub
          ((hsa (right r, x i) h₂).comp (x := (r, x i)) (B.analyticAt (r, x i)))
      · obtain ⟨t, ht₁, ht₂, ht⟩ := hident _ _ hne ⟨x i, h₁, h₂⟩
        have hpath (p : Fin k → ℝ) (t : ℝ) (ht : t ∈ Ioo (lo p) (hi p)) :
            AnalyticAt ℝ (fun t ↦ score f p t) t :=
          (hsa (p, t) ht).comp (f := fun u ↦ (p, u)) (analyticAt_const.prod analyticAt_id)
        exact AE3AnalyticIncidence.exists_derivative_before_nonzero
          (U := Ioo (lo (left r)) (hi (left r)) ∩ Ioo (lo (right r)) (hi (right r)))
          (fun t ht ↦ (hpath _ t ht.1).sub (hpath _ t ht.2))
          ((convex_Ioo _ _).inter (convex_Ioo _ _)).isPreconnected ⟨h₁, h₂⟩
          (sub_eq_zero.mpr he) ⟨t, ⟨ht₁, ht₂⟩, sub_ne_zero.mpr ht⟩

/-! ### The standardized score at a held shape -/

open AE4TukeyLambda (quantileExtended)
open AE10TukeyLambda (interiorCDF interiorLogDensity)
open LocScaleTukeyLambda TLHeldScale

private def jac (l p : ℝ) : ℝ := p ^ (l - 1) + (1 - p) ^ (l - 1)

private theorem jac_pos {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) : 0 < jac l p :=
  add_pos (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _)

private theorem quantile_deriv {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (quantileExtended l) (jac l p) p := by
  unfold jac
  by_cases h : l = 0
  · subst l
    have h₁ := (hasDerivAt_id p).log hp.1.ne'
    have h₂ := ((hasDerivAt_id p).const_sub 1).log (sub_pos.mpr hp.2).ne'
    convert h₁.sub h₂ using 1
    · funext y; simp [quantileExtended]
    · simp [rpow_neg_one]; ring
  · have h₁ := hasDerivAt_rpow_const (x := p) (p := l) (Or.inl hp.1.ne')
    have h₂ := (hasDerivAt_rpow_const (x := 1 - p) (p := l)
      (Or.inl (sub_pos.mpr hp.2).ne')).comp p ((hasDerivAt_id p).const_sub 1)
    convert (h₁.sub h₂).div_const l using 1
    · funext y; simp [quantileExtended, h, LocScaleTukeyLambda.quantile]
    · field_simp [h]
      ring

private theorem quantile_strictMono (l : ℝ) :
    StrictMonoOn (quantileExtended l) (Ioo 0 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Ioo 0 1)
  · exact fun t ht ↦ (quantile_deriv ht).continuousAt.continuousWithinAt
  · intro t ht
    have hp : t ∈ Ioo (0 : ℝ) 1 := interior_subset ht
    rw [(quantile_deriv hp).deriv]
    exact jac_pos hp

private theorem cdf_eq {l u p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1)
    (hu : quantileExtended l p = u) : interiorCDF (l, u) = p := by
  have h : ∃ q ∈ Ioo (0 : ℝ) 1, quantileExtended l q = u := ⟨p, hp, hu⟩
  rw [interiorCDF, dite_eq_left h]
  exact (quantile_strictMono l).injOn h.choose_spec.1 hp (h.choose_spec.2.trans hu.symm)

private theorem quantile_reflect (l p : ℝ) :
    quantileExtended l (1 - p) = -quantileExtended l p := by
  by_cases hl : l = 0
  · simp [quantileExtended, hl, show 1 - (1 - p) = p by ring]
  · simp [quantileExtended, hl, LocScaleTukeyLambda.quantile, show 1 - (1 - p) = p by ring]
    ring

private theorem quantile_center (l : ℝ) : quantileExtended l (1 / 2) = 0 := by
  have h := quantile_reflect l (1 / 2)
  rw [show (1 : ℝ) - 1 / 2 = 1 / 2 by norm_num] at h
  linarith

/-- Interior of the standardized support. -/
private def support (l : ℝ) : Set ℝ := quantileExtended l '' Ioo 0 1

private theorem support_convex (l : ℝ) : Convex ℝ (support l) := by
  apply convex_iff_isPreconnected.mpr
  apply (convex_Ioo (0 : ℝ) 1).isPreconnected.image
  exact fun p hp ↦ (quantile_deriv hp).continuousAt.continuousWithinAt

private theorem support_zero (l : ℝ) : (0 : ℝ) ∈ support l :=
  ⟨1 / 2, by norm_num, quantile_center l⟩

private theorem support_open (l : ℝ) : IsOpen (support l) := by
  rw [isOpen_iff_mem_nhds]
  rintro _ ⟨p, hp, rfl⟩
  obtain ⟨G, _, _, h⟩ := AE10TukeyLambda.exists_analytic_joint_inverse l p hp
  have hc : Tendsto (fun u : ℝ ↦ (l, u)) (𝓝 (quantileExtended l p))
      (𝓝 (l, quantileExtended l p)) := by
    have : Continuous fun u : ℝ ↦ (l, u) := by fun_prop
    exact this.tendsto _
  filter_upwards [hc.eventually h] with u hu
  exact ⟨G (l, u), hu.1, hu.2⟩

private theorem support_between {l u v : ℝ} (hv : v ∈ support l)
    (h : u ∈ Icc 0 v ∨ u ∈ Icc v 0) : u ∈ support l := by
  have ho := (support_convex l).ordConnected
  rcases h with h | h
  · exact ho.out (support_zero l) hv h
  · exact ho.out hv (support_zero l) h

/-- Score of the unit-scale density, as a function of the standardized residual. -/
private def std (l z : ℝ) : ℝ :=
  -((l - 1) * ((interiorCDF (l, z)) ^ (l - 2) - (1 - interiorCDF (l, z)) ^ (l - 2))) /
    (jac l (interiorCDF (l, z))) ^ 2

private theorem score_eq {l m s t : ℝ} (hs : 0 < s) (ht : (t - m) / s ∈ support l) :
    deriv (interiorLogDensity l m s) t = std l ((t - m) / s) / s := by
  obtain ⟨p, hp, h⟩ := ht
  rw [(AE10TukeyLambda.interior_score hs hp h).deriv, std, cdf_eq hp h, jac, div_div]
  congr 1
  ring

private theorem std_zero (l : ℝ) : std l 0 = 0 := by
  rw [std, cdf_eq (by norm_num : (1 / 2 : ℝ) ∈ Ioo 0 1) (quantile_center l)]
  norm_num

private theorem pow_order {r p : ℝ} (hr : r ≠ 0) (hp : p ∈ Ioo (0 : ℝ) 1) (h : p ≠ 1 / 2) :
    0 < r * (p ^ r - (1 - p) ^ r) * (p - 1 / 2) := by
  have hq : 0 < 1 - p := sub_pos.mpr hp.2
  rcases h.lt_or_gt with h | h <;> rcases hr.lt_or_gt with hr | hr
  · have := rpow_lt_rpow_of_neg hp.1 (show p < 1 - p by linarith) hr
    exact mul_pos_of_neg_of_neg (mul_neg_of_neg_of_pos hr (by linarith)) (by linarith)
  · have := rpow_lt_rpow hp.1.le (show p < 1 - p by linarith) hr
    exact mul_pos_of_neg_of_neg (mul_neg_of_pos_of_neg hr (by linarith)) (by linarith)
  · have := rpow_lt_rpow_of_neg hq (show 1 - p < p by linarith) hr
    exact mul_pos (mul_pos_of_neg_of_neg hr (by linarith)) (by linarith)
  · have := rpow_lt_rpow hq.le (show 1 - p < p by linarith) hr
    exact mul_pos (mul_pos hr (by linarith)) (by linarith)

/-- Away from shapes one and two the score has a fixed strict sign on each
side of the center. -/
private theorem std_sign {l z : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hz : z ∈ support l) (h : z ≠ 0) :
    (l - 1) * (l - 2) * std l z * z < 0 := by
  obtain ⟨p, hp, rfl⟩ := hz
  have hc : p ≠ 1 / 2 := by
    rintro rfl
    exact h (quantile_center l)
  have hsign : 0 < (p - 1 / 2) * quantileExtended l p := by
    have hh : (1 / 2 : ℝ) ∈ Ioo 0 1 := by norm_num
    rcases hc.lt_or_gt with h | h
    · have := quantile_strictMono l hp hh h
      rw [quantile_center] at this
      exact mul_pos_of_neg_of_neg (by linarith) this
    · have := quantile_strictMono l hh hp h
      rw [quantile_center] at this
      exact mul_pos (by linarith) this
  have hpow := pow_order (sub_ne_zero.mpr h₂) hp hc
  have hl : 0 < (l - 1) ^ 2 := by have := sub_ne_zero.mpr h₁; positivity
  have hj := jac_pos (l := l) hp
  rw [std, cdf_eq hp rfl]
  have hx : 0 < (l - 1) ^ 2 * ((l - 2) * (p ^ (l - 2) - (1 - p) ^ (l - 2)) * (p - 1 / 2)) *
      ((p - 1 / 2) * quantileExtended l p) / (jac l p) ^ 2 := by positivity
  have hsq : 0 < (p - 1 / 2) ^ 2 := by have := sub_ne_zero.mpr hc; positivity
  by_contra! hneg
  have := mul_nonneg hsq.le hneg
  have he : (p - 1 / 2) ^ 2 * ((l - 1) * (l - 2) *
      (-((l - 1) * (p ^ (l - 2) - (1 - p) ^ (l - 2))) / (jac l p) ^ 2) * quantileExtended l p) =
      -((l - 1) ^ 2 * ((l - 2) * (p ^ (l - 2) - (1 - p) ^ (l - 2)) * (p - 1 / 2)) *
      ((p - 1 / 2) * quantileExtended l p) / (jac l p) ^ 2) := by ring
  linarith

private theorem std_ne {l z : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hz : z ∈ support l) (h : z ≠ 0) :
    std l z ≠ 0 := by
  intro he
  have := std_sign h₁ h₂ hz h
  simp [he] at this

private theorem std_continuous (l : ℝ) : ContinuousAt (std l) 0 := by
  have ha : AnalyticAt ℝ (interiorLogDensity l 0 1) 0 := by
    have h := AE10TukeyLambda.interior_logDensity_analytic (l := l) (m := 0) (x := 0) one_pos
      (by norm_num : (1 / 2 : ℝ) ∈ Ioo 0 1) (by rw [quantile_center]; norm_num)
    have hp : AnalyticAt ℝ (fun x : ℝ ↦ ((l, 0, 1, x) : ℝ × ℝ × ℝ × ℝ)) 0 :=
      analyticAt_const.prod (analyticAt_const.prod (analyticAt_const.prod analyticAt_id))
    exact h.comp (f := fun x : ℝ ↦ ((l, 0, 1, x) : ℝ × ℝ × ℝ × ℝ)) hp
  apply ha.deriv.continuousAt.congr
  filter_upwards [(support_open l).mem_nhds (support_zero l)] with z hz
  have := score_eq (l := l) (m := 0) (s := 1) (t := z) one_pos (by simpa using hz)
  simpa using this

private theorem separate_scale {l m s s' : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hs : 0 < s)
    (hss : s < s') : ∃ t, (t - m) / s ∈ support l ∧ (t - m) / s' ∈ support l ∧
      deriv (interiorLogDensity l m s) t ≠ deriv (interiorLogDensity l m s') t := by
  by_contra! hall
  have hs' := hs.trans hss
  let r := s / s'
  have hr₀ : 0 < r := div_pos hs hs'
  have hr₁ : r < 1 := (div_lt_one hs').mpr hss
  have hshrink {u : ℝ} (hu : u ∈ support l) : r * u ∈ support l := by
    apply support_between hu
    rcases le_total 0 u with h | h
    · exact Or.inl ⟨mul_nonneg hr₀.le h, by nlinarith⟩
    · exact Or.inr ⟨by nlinarith, mul_nonpos_of_nonneg_of_nonpos hr₀.le h⟩
  have hstep {u : ℝ} (hu : u ∈ support l) : std l (r * u) = std l u / r := by
    have e₁ : (m + s * u - m) / s = u := by field_simp; ring
    have e₂ : (m + s * u - m) / s' = r * u := by dsimp [r]; field_simp; ring
    have h := hall (m + s * u) (by rwa [e₁]) (by rw [e₂]; exact hshrink hu)
    rw [score_eq hs (by rwa [e₁]), score_eq hs' (by rw [e₂]; exact hshrink hu), e₁, e₂] at h
    generalize std l (r * u) = a at h ⊢
    dsimp [r]
    field_simp at h ⊢
    linarith
  let u := quantileExtended l (3 / 4)
  have hu : u ∈ support l := ⟨3 / 4, by norm_num, rfl⟩
  have hu₀ : u ≠ 0 := by
    have := quantile_strictMono l (by norm_num : (1 / 2 : ℝ) ∈ Ioo 0 1)
      (by norm_num : (3 / 4 : ℝ) ∈ Ioo 0 1) (by norm_num)
    rw [quantile_center] at this
    exact this.ne'
  have hiter (k : ℕ) : r ^ k * u ∈ support l ∧ |std l u| ≤ |std l (r ^ k * u)| := by
    induction k with
    | zero => simp [hu]
    | succ k ih =>
      have e : r ^ (k + 1) * u = r * (r ^ k * u) := by ring
      rw [e, hstep ih.1]
      refine ⟨hshrink ih.1, ih.2.trans ?_⟩
      rw [abs_div, abs_of_pos hr₀]
      exact le_div_self (abs_nonneg _) hr₀ hr₁.le
  have hlim : Tendsto (fun k : ℕ ↦ |std l (r ^ k * u)|) atTop (𝓝 0) := by
    have h : Tendsto (fun k : ℕ ↦ r ^ k * u) atTop (𝓝 0) := by
      simpa using (tendsto_pow_atTop_nhds_zero_of_lt_one hr₀.le hr₁).mul_const u
    have := ((std_continuous l).tendsto.comp h).abs
    simpa [std_zero] using this
  have hle := ge_of_tendsto' hlim fun k ↦ (hiter k).2
  exact std_ne h₁ h₂ hu hu₀ (abs_eq_zero.mp (le_antisymm hle (abs_nonneg _)))

private theorem separate_location {l m s m' s' t : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hs : 0 < s)
    (hs' : 0 < s') (hm : m < m') (ht : (t - m) / s ∈ support l)
    (ht' : (t - m') / s' ∈ support l) :
    ∃ t, (t - m) / s ∈ support l ∧ (t - m') / s' ∈ support l ∧
      deriv (interiorLogDensity l m s) t ≠ deriv (interiorLogDensity l m' s') t := by
  have hmm : (m - m') / s' < 0 := div_neg_of_neg_of_pos (by linarith) hs'
  have hmm' : 0 < (m' - m) / s := div_pos (by linarith) hs
  by_cases h : (m - m') / s' ∈ support l
  · have h₀ : (m - m) / s ∈ support l := by simpa using support_zero l
    refine ⟨m, h₀, h, ?_⟩
    rw [score_eq hs h₀, score_eq hs' h, sub_self, zero_div, std_zero, zero_div]
    exact (div_ne_zero (std_ne h₁ h₂ h hmm.ne) hs'.ne').symm
  by_cases h' : (m' - m) / s ∈ support l
  · have h₀ : (m' - m') / s' ∈ support l := by simpa using support_zero l
    refine ⟨m', h', h₀, ?_⟩
    rw [score_eq hs h', score_eq hs' h₀, sub_self, zero_div, std_zero, zero_div]
    exact div_ne_zero (std_ne h₁ h₂ h' hmm'.ne') hs.ne'
  have hlow : m < t := by
    by_contra! hle
    exact h (support_between ht' (Or.inr
      ⟨div_le_div_of_nonneg_right (by linarith) hs'.le, hmm.le⟩))
  have hup : t < m' := by
    by_contra! hle
    exact h' (support_between ht (Or.inl
      ⟨hmm'.le, div_le_div_of_nonneg_right (by linarith) hs.le⟩))
  refine ⟨t, ht, ht', fun he ↦ ?_⟩
  rw [score_eq hs ht, score_eq hs' ht'] at he
  have hz : 0 < (t - m) / s := div_pos (by linarith) hs
  have hz' : (t - m') / s' < 0 := div_neg_of_neg_of_pos (by linarith) hs'
  have a₁ := neg_of_mul_neg_left (std_sign h₁ h₂ ht hz.ne') hz.le
  have a₂ : 0 < (l - 1) * (l - 2) * std l ((t - m') / s') := by
    by_contra! hh
    exact (mul_nonneg_of_nonpos_of_nonpos hh hz'.le).not_gt (std_sign h₁ h₂ ht' hz'.ne)
  have b₁ := div_neg_of_neg_of_pos a₁ hs
  have b₂ := div_pos a₂ hs'
  rw [mul_div_assoc] at b₁ b₂
  rw [he] at b₁
  linarith

/-- Two different location-scale pairs at one nonuniform held shape never
have the same score throughout the common interior of their supports. -/
private theorem scores_separate {l m s m' s' t : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hs : 0 < s)
    (hs' : 0 < s') (hne : ¬ (m = m' ∧ s = s')) (ht : (t - m) / s ∈ support l)
    (ht' : (t - m') / s' ∈ support l) :
    ∃ t, (t - m) / s ∈ support l ∧ (t - m') / s' ∈ support l ∧
      deriv (interiorLogDensity l m s) t ≠ deriv (interiorLogDensity l m' s') t := by
  rcases lt_trichotomy m m' with h | rfl | h
  · exact separate_location h₁ h₂ hs hs' h ht ht'
  · rcases lt_or_gt_of_ne (fun e ↦ hne ⟨rfl, e⟩) with h | h
    · exact separate_scale h₁ h₂ hs h
    · obtain ⟨u, a, b, c⟩ := separate_scale (m := m) h₁ h₂ hs' h
      exact ⟨u, b, a, c.symm⟩
  · obtain ⟨u, a, b, c⟩ := separate_location h₁ h₂ hs' hs h ht' ht
    exact ⟨u, b, a, c.symm⟩

/-! ### Closed supports above shape one -/

private theorem extended_eq {l : ℝ} (hl : 0 < l) : quantileExtended l = quantile l := by
  funext p
  simp [quantileExtended, hl.ne']

private theorem quantile_continuous {l : ℝ} (hl : 0 < l) : Continuous (quantile l) := by
  unfold quantile
  exact ((continuous_rpow_const hl.le).sub
    ((continuous_rpow_const hl.le).comp (continuous_const.sub continuous_id))).div_const _

private theorem quantile_strictMonoOn {l : ℝ} (hl : 0 < l) :
    StrictMonoOn (quantile l) (Icc 0 1) := by
  intro a ha b hb hab
  unfold quantile
  apply (div_lt_div_iff_of_pos_right hl).mpr
  have h₁ := strictMonoOn_rpow_Ici_of_exponent_pos hl ha.1 hb.1 hab
  have h₂ := strictMonoOn_rpow_Ici_of_exponent_pos hl
    (sub_nonneg.mpr hb.2) (sub_nonneg.mpr ha.2) (sub_lt_sub_left hab 1)
  linarith

private theorem quantile_zero {l : ℝ} (hl : 0 < l) : quantile l 0 = -(1 / l) := by
  simp [quantile, zero_rpow hl.ne', neg_div]

private theorem quantile_one {l : ℝ} (hl : 0 < l) : quantile l 1 = 1 / l := by
  simp [quantile, zero_rpow hl.ne']

private theorem quantile_image {l : ℝ} (hl : 0 < l) :
    quantile l '' Icc 0 1 = Icc (-(1 / l)) (1 / l) := by
  rw [← quantile_zero hl, ← quantile_one hl]
  apply Subset.antisymm
  · rintro _ ⟨p, hp, rfl⟩
    have hm := (quantile_strictMonoOn hl).monotoneOn
    exact ⟨hm (by norm_num) hp hp.1, hm hp (by norm_num) hp.2⟩
  · exact intermediate_value_Icc zero_le_one (quantile_continuous hl).continuousOn

private theorem support_eq {l : ℝ} (hl : 0 < l) : support l = Ioo (-(1 / l)) (1 / l) := by
  rw [← quantile_zero hl, ← quantile_one hl, support, extended_eq hl]
  apply Subset.antisymm
  · rintro _ ⟨p, hp, rfl⟩
    have hm := quantile_strictMonoOn hl
    exact ⟨hm (by norm_num) (Ioo_subset_Icc_self hp) hp.1,
      hm (Ioo_subset_Icc_self hp) (by norm_num) hp.2⟩
  · exact intermediate_value_Ioo zero_le_one (quantile_continuous hl).continuousOn

private theorem mem_support_iff {l m s t : ℝ} (hl : 0 < l) (hs : 0 < s) :
    (t - m) / s ∈ support l ↔ t ∈ Ioo (m - s / l) (m + s / l) := by
  rw [support_eq hl, mem_Ioo, mem_Ioo, lt_div_iff₀ hs, div_lt_iff₀ hs]
  have e : 1 / l * s = s / l := by ring
  rw [neg_mul, e]
  constructor <;> rintro ⟨a, b⟩ <;> constructor <;> linarith

/-- Above shape one the interior formula also gives the density at a contact. -/
private theorem closed_logDensity {l p : ℝ} (hl : 1 < l) (hp : p ∈ Icc (0 : ℝ) 1) :
    interiorLogDensity l 0 1 (quantile l p) = -log (jac l p) := by
  have hl₀ : 0 < l := by linarith
  have hends {p : ℝ} (hp : p = 0 ∨ p = 1) : interiorCDF (l, quantile l p) = 0 := by
    rw [interiorCDF, dite_eq_right]
    rintro ⟨q, hq, he⟩
    have he' : quantile l q = quantile l p := by
      simpa only [extended_eq hl₀] using he
    have := (quantile_strictMonoOn hl₀).injOn (Ioo_subset_Icc_self hq)
      (by rcases hp with rfl | rfl <;> norm_num) he'
    rcases hp with rfl | rfl
    · exact hq.1.ne' this
    · exact hq.2.ne this
  have hz : (0 : ℝ) ^ (l - 1) = 0 := zero_rpow (by linarith)
  simp only [interiorLogDensity, sub_zero, div_one, log_one, zero_sub, neg_zero, jac]
  rcases hp.1.eq_or_lt with h | h
  · rw [← h, hends (Or.inl rfl)]
  rcases hp.2.eq_or_lt with h' | h'
  · rw [h', hends (Or.inr rfl)]
    simp [hz]
  · rw [cdf_eq ⟨h, h'⟩ (by rw [extended_eq hl₀])]

private theorem logDensity_scale (l m s t : ℝ) :
    interiorLogDensity l m s t = interiorLogDensity l 0 1 ((t - m) / s) - log s := by
  simp only [interiorLogDensity, sub_zero, div_one, log_one, neg_zero]
  ring

private theorem closed_continuous {l : ℝ} (hl : 1 < l) :
    ContinuousOn (interiorLogDensity l 0 1) (Icc (-(1 / l)) (1 / l)) := by
  have hl₀ : 0 < l := by linarith
  have hc : ContinuousOn (fun p ↦ -log (jac l p)) (Icc 0 1) := by
    refine (ContinuousOn.log ?_ ?_).neg
    · have h : Continuous fun p : ℝ ↦ p ^ (l - 1) := continuous_rpow_const (by linarith)
      exact (h.add (h.comp (continuous_const.sub continuous_id))).continuousOn
    · intro p hp
      have h₁ := rpow_nonneg hp.1 (l - 1)
      have h₂ := rpow_nonneg (sub_nonneg.mpr hp.2) (l - 1)
      rcases hp.1.eq_or_lt with h | h
      · rw [← h]
        simp [jac, zero_rpow (show l - 1 ≠ 0 by linarith)]
      · exact (add_pos_of_pos_of_nonneg (rpow_pos_of_pos h _) h₂).ne'
  rw [← quantile_image hl₀, continuousOn_iff_isClosed]
  intro T hT
  obtain ⟨C, hC, he⟩ := continuousOn_iff_isClosed.mp hc T hT
  refine ⟨quantile l '' (C ∩ Icc 0 1),
    ((isCompact_Icc.inter_left hC).image (quantile_continuous hl₀)).isClosed, ?_⟩
  ext z
  constructor
  · rintro ⟨hz, p, hp, rfl⟩
    rw [mem_preimage, closed_logDensity hl hp] at hz
    exact ⟨⟨p, he ▸ ⟨hz, hp⟩, rfl⟩, p, hp, rfl⟩
  · rintro ⟨⟨p, hp, rfl⟩, h⟩
    have hp' : p ∈ (fun p ↦ -log (jac l p)) ⁻¹' T ∩ Icc 0 1 := he ▸ hp
    refine ⟨?_, h⟩
    rw [mem_preimage, closed_logDensity hl hp'.2]
    exact hp'.1

/-! ### The quantile graph in physical coordinates -/

private theorem weight_eq {l p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) : weight l p = (jac l p)⁻¹ := by
  by_cases h : l < 1
  · have ha : 0 < p ^ (1 - l) := rpow_pos_of_pos hp.1 _
    have hb : 0 < (1 - p) ^ (1 - l) := rpow_pos_of_pos (sub_pos.mpr hp.2) _
    rw [weight, ite_eq_left h, jac, show l - 1 = -(1 - l) by ring,
      rpow_neg hp.1.le, rpow_neg (sub_nonneg.mpr hp.2.le)]
    field_simp [(add_pos ha hb).ne', ha.ne', hb.ne']
    ring
  · by_cases h' : l = 1
    · subst l
      norm_num [weight, jac, hp.1.ne', (sub_pos.mpr hp.2).ne']
    · rw [weight, ite_eq_right h, ite_eq_right h', jac, one_div]

private theorem graph_prob {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} {q : ℝ × (Fin N → ℝ)}
    (hq : q ∈ graph y l s) (j : Fin N) :
    q.2 j ∈ Icc 0 1 ∧ q.1 + s * quantileExtended l (q.2 j) = y j ∧
      (l ≤ 0 → q.2 j ∈ Ioo 0 1) := by
  by_cases h : l ≤ 0
  · rw [graph, ite_eq_left h] at hq
    exact ⟨Ioo_subset_Icc_self (hq j).1, (hq j).2, fun _ ↦ (hq j).1⟩
  · rw [graph, ite_eq_right h] at hq
    rw [extended_eq (not_le.mp h)]
    exact ⟨(hq j).1, (hq j).2, fun h' ↦ absurd h' h⟩

private theorem graph_resid {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} (hs : 0 < s)
    {q : ℝ × (Fin N → ℝ)} (hq : q ∈ graph y l s) (j : Fin N) :
    quantileExtended l (q.2 j) = (y j - q.1) / s := by
  rw [← (graph_prob hq j).2.1]
  field_simp
  ring

private theorem graph_ext {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} (hs : 0 < s)
    {a b : ℝ × (Fin N → ℝ)} (ha : a ∈ graph y l s) (hb : b ∈ graph y l s) (h : a.1 = b.1) :
    a = b := by
  refine Prod.ext h (funext fun j ↦ ?_)
  have he : quantileExtended l (a.2 j) = quantileExtended l (b.2 j) := by
    rw [graph_resid hs ha, graph_resid hs hb, h]
  by_cases hl : l ≤ 0
  · exact (quantile_strictMono l).injOn ((graph_prob ha j).2.2 hl) ((graph_prob hb j).2.2 hl) he
  · rw [extended_eq (not_le.mp hl)] at he
    exact (quantile_strictMonoOn (not_le.mp hl)).injOn (graph_prob ha j).1 (graph_prob hb j).1 he

/-- A strictly supported location lifts to the graph with positive likelihood. -/
private theorem lift_interior {N : ℕ} {y : Fin N → ℝ} {l m s : ℝ} (hs : 0 < s)
    (h : ∀ j, (y j - m) / s ∈ support l) :
    ∃ p, (m, p) ∈ graph y l s ∧ 0 < graphLikelihood l s (m, p) := by
  choose p hp he using h
  have hval (j : Fin N) : m + s * quantileExtended l (p j) = y j := by
    rw [he j]
    field_simp
    ring
  refine ⟨p, ?_, Finset.prod_pos fun j _ ↦ ?_⟩
  · by_cases hl : l ≤ 0
    · rw [graph, ite_eq_left hl]
      exact fun j ↦ ⟨hp j, hval j⟩
    · rw [graph, ite_eq_right hl]
      refine fun j ↦ ⟨Ioo_subset_Icc_self (hp j), ?_⟩
      rw [← extended_eq (not_le.mp hl)]
      exact hval j
  · rw [weight_eq (hp j)]
    exact div_pos (inv_pos.mpr (jac_pos (hp j))) hs

/-- Distinct feasible locations leave a strictly supported one between them. -/
private theorem midpoint_interior {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} (hs : 0 < s)
    {a b : ℝ × (Fin N → ℝ)} (ha : a ∈ graph y l s) (hb : b ∈ graph y l s) (h : a.1 ≠ b.1)
    (j : Fin N) : (y j - (a.1 + b.1) / 2) / s ∈ support l := by
  have e : (y j - (a.1 + b.1) / 2) / s =
      (1 / 2 : ℝ) • ((y j - a.1) / s) + (1 / 2 : ℝ) • ((y j - b.1) / s) := by
    simp only [smul_eq_mul]
    ring
  by_cases hl : l ≤ 0
  · rw [e]
    exact support_convex l ⟨_, (graph_prob ha j).2.2 hl, graph_resid hs ha j⟩
      ⟨_, (graph_prob hb j).2.2 hl, graph_resid hs hb j⟩ (by norm_num) (by norm_num) (by norm_num)
  · have hl := not_le.mp hl
    have hmem {q : ℝ × (Fin N → ℝ)} (hq : q ∈ graph y l s) :
        (y j - q.1) / s ∈ Icc (-(1 / l)) (1 / l) := by
      rw [← quantile_image hl]
      exact ⟨_, (graph_prob hq j).1, by rw [← extended_eq hl, graph_resid hs hq]⟩
    have h₁ := hmem ha
    have h₂ := hmem hb
    have hne : (y j - a.1) / s ≠ (y j - b.1) / s := by
      intro he
      rw [div_left_inj₀ hs.ne'] at he
      exact h (by linarith)
    rw [support_eq hl, e]
    simp only [smul_eq_mul]
    rcases hne.lt_or_gt with h | h
    · exact ⟨by linarith [h₁.1], by linarith [h₂.2]⟩
    · exact ⟨by linarith [h₂.1], by linarith [h₁.2]⟩

private theorem positive_interior {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} (hl : l < 1)
    {q : ℝ × (Fin N → ℝ)} (hq : q ∈ graph y l s) (hpos : 0 < graphLikelihood l s q)
    (j : Fin N) : q.2 j ∈ Ioo 0 1 := by
  have hb := (graph_prob hq j).1
  by_contra h
  have he : q.2 j = 0 ∨ q.2 j = 1 := by
    by_contra! hh
    exact h ⟨lt_of_le_of_ne hb.1 hh.1.symm, lt_of_le_of_ne hb.2 hh.2⟩
  have hzero : weight l (q.2 j) = 0 := by
    rcases he with he | he <;> rw [he, weight, ite_eq_left hl] <;>
      simp [zero_rpow (sub_pos.mpr hl).ne']
  apply hpos.ne'
  exact Finset.prod_eq_zero (Finset.mem_univ j) (by simp [hzero])

private theorem log_interior {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} (hs : 0 < s)
    {q : ℝ × (Fin N → ℝ)} (hq : q ∈ graph y l s) (hi : ∀ j, q.2 j ∈ Ioo 0 1) :
    log (graphLikelihood l s q) = ∑ j, interiorLogDensity l q.1 s (y j) := by
  rw [graphLikelihood, Real.log_prod fun j _ ↦ ?_]
  · exact Finset.sum_congr rfl fun j _ ↦
      (AE10TukeyLambda.interior_logDensity_eq hs (hi j) (graph_resid hs hq j)).symm
  · rw [weight_eq (hi j)]
    exact (div_pos (inv_pos.mpr (jac_pos (hi j))) hs).ne'

private theorem closed_weight {l p : ℝ} (hl : 1 < l) (hp : p ∈ Icc (0 : ℝ) 1) :
    0 < weight l p ∧ weight l p = (jac l p)⁻¹ := by
  have h₁ := rpow_nonneg hp.1 (l - 1)
  have h₂ := rpow_nonneg (sub_nonneg.mpr hp.2) (l - 1)
  have hw : weight l p = (jac l p)⁻¹ := by
    rw [weight, ite_eq_right hl.not_gt, ite_eq_right hl.ne', jac, one_div]
  rw [hw]
  refine ⟨inv_pos.mpr ?_, rfl⟩
  rcases hp.1.eq_or_lt with h | h
  · rw [← h]
    simp [jac, zero_rpow (show l - 1 ≠ 0 by linarith)]
  · exact add_pos_of_pos_of_nonneg (rpow_pos_of_pos h _) h₂

private theorem log_closed {N : ℕ} {y : Fin N → ℝ} {l s : ℝ} (hl : 1 < l) (hs : 0 < s)
    {q : ℝ × (Fin N → ℝ)} (hq : q ∈ graph y l s) :
    0 < graphLikelihood l s q ∧
      log (graphLikelihood l s q) = ∑ j, interiorLogDensity l q.1 s (y j) := by
  have hw (j : Fin N) := closed_weight hl (graph_prob hq j).1
  refine ⟨Finset.prod_pos fun j _ ↦ div_pos (hw j).1 hs, ?_⟩
  rw [graphLikelihood, Real.log_prod fun j _ ↦ (div_pos (hw j).1 hs).ne']
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  rw [logDensity_scale, ← graph_resid hs hq j, extended_eq (by linarith : 0 < l),
    closed_logDensity hl (graph_prob hq j).1, log_div (hw j).1.ne' hs.ne', (hw j).2, log_inv]

private theorem graph_iff_closed {N : ℕ} {y : Fin N → ℝ} {l m s : ℝ} (hl : 0 < l) (hs : 0 < s) :
    (∃ p, (m, p) ∈ graph y l s) ↔ ∀ j, y j ∈ Icc (m - s / l) (m + s / l) := by
  have h := held_positive_shape_scale_location_graph y hl hs m
  have hg : graph y l s = heldScaleGraph y l s := by rw [graph, ite_eq_right hl.not_ge]
  have hi (j : Fin N) : |y j - m| ≤ s / l ↔ y j ∈ Icc (m - s / l) (m + s / l) := by
    rw [abs_le]
    constructor <;> rintro ⟨a, b⟩ <;> constructor <;> linarith
  simp only [hi] at h
  rw [← h, hg]
  constructor
  · rintro ⟨p, hp⟩
    refine ⟨p, hp, fun q hq ↦ congrArg Prod.snd 
      (graph_ext (y := y) (l := l) (a := (m, q)) (b := (m, p)) hs ?_ ?_ rfl)⟩
    · rw [hg]; exact hq
    · rw [hg]; exact hp
  · exact fun h ↦ h.exists

/-- Every sample has a positive fit at each large enough scale. -/
private theorem exists_positive {N : ℕ} (y : Fin N → ℝ) (l : ℝ) :
    ∃ s > 0, ∃ q ∈ graph y l s, 0 < graphLikelihood l s q := by
  have h (j : Fin N) : ∀ᶠ s : ℝ in atTop, (y j - 0) / s ∈ support l := by
    have hlim : Tendsto (fun s : ℝ ↦ (y j - 0) / s) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop tendsto_id
    exact hlim ((support_open l).mem_nhds (support_zero l))
  obtain ⟨s, hs, hj⟩ := ((eventually_gt_atTop (0 : ℝ)).and (eventually_all.mpr h)).exists
  obtain ⟨p, hp, hpos⟩ := lift_interior hs hj
  exact ⟨s, hs, _, hp, hpos⟩

/-! ### Charts -/

/-- Log density on a chart whose location is the first coordinate and whose
scale is an analytic function of the parameter. -/
private def chart {k : ℕ} (l : ℝ) (i : Fin k) (c : (Fin k → ℝ) → ℝ)
    (z : (Fin k → ℝ) × ℝ) : ℝ := interiorLogDensity l (z.1 i) (c z.1) z.2

private theorem chart_analytic {k : ℕ} (l : ℝ) (i : Fin k) {c : (Fin k → ℝ) → ℝ}
    (hc : AnalyticOnNhd ℝ c univ) (hpos : ∀ p, 0 < c p) :
    AnalyticOnNhd ℝ (chart l i c) {z | (z.2 - z.1 i) / c z.1 ∈ support l} := by
  rintro z ⟨p, hp, hx⟩
  let F (z : (Fin k → ℝ) × ℝ) : ℝ × ℝ × ℝ × ℝ := (l, z.1 i, c z.1, z.2)
  have h₁ : AnalyticAt ℝ (fun z : (Fin k → ℝ) × ℝ ↦ z.1 i) z :=
    ((ContinuousLinearMap.proj i : (Fin k → ℝ) →L[ℝ] ℝ).analyticAt z.1).comp
      (x := z) analyticAt_fst
  have h₂ : AnalyticAt ℝ (fun z : (Fin k → ℝ) × ℝ ↦ c z.1) z :=
    (hc z.1 (mem_univ _)).comp (x := z) analyticAt_fst
  have ha : AnalyticAt ℝ F z := analyticAt_const.prod (h₁.prod (h₂.prod analyticAt_snd))
  exact (AE10TukeyLambda.interior_logDensity_analytic (hpos z.1) hp hx).comp
    (f := F) (x := z) ha

private theorem chart_score {k : ℕ} {l : ℝ} {i : Fin k} {c : (Fin k → ℝ) → ℝ}
    (hc : AnalyticOnNhd ℝ c univ) (hpos : ∀ p, 0 < c p) {p : Fin k → ℝ} {t : ℝ}
    (ht : (t - p i) / c p ∈ support l) :
    score (chart l i c) p t = deriv (interiorLogDensity l (p i) (c p)) t := by
  have hpath : HasDerivAt (fun s : ℝ ↦ (p, s)) (0, 1) t :=
    (hasDerivAt_const t p).prodMk (hasDerivAt_id t)
  exact ((chart_analytic l i hc hpos (p, t) ht).differentiableAt.hasFDerivAt.comp_hasDerivAt
    t hpath).deriv.symm

private theorem chart_separates {k : ℕ} {l : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) {i : Fin k}
    {c : (Fin k → ℝ) → ℝ} (hc : AnalyticOnNhd ℝ c univ) (hpos : ∀ p, 0 < c p)
    (hinj : ∀ p q : Fin k → ℝ, p i = q i → c p = c q → p = q) (p q : Fin k → ℝ) (hne : p ≠ q)
    (hex : ∃ t, (t - p i) / c p ∈ support l ∧ (t - q i) / c q ∈ support l) :
    ∃ t, (t - p i) / c p ∈ support l ∧ (t - q i) / c q ∈ support l ∧
      score (chart l i c) p t ≠ score (chart l i c) q t := by
  obtain ⟨t, hp, hq⟩ := hex
  obtain ⟨u, hu, hv, h⟩ := scores_separate h₁ h₂ (hpos p) (hpos q)
    (fun h ↦ hne (hinj p q h.1 h.2)) hp hq
  exact ⟨u, hu, hv, by rwa [chart_score hc hpos hu, chart_score hc hpos hv]⟩

/-- The contact theorem on a Tukey lambda chart above shape one. -/
private theorem closed_chart_unique {k n : ℕ} (hn : k + k < n) {l : ℝ} (hl : 1 < l) (h₂ : l ≠ 2)
    (i : Fin k) {c : (Fin k → ℝ) → ℝ} (hc : AnalyticOnNhd ℝ c univ) (hpos : ∀ p, 0 < c p)
    (hinj : ∀ p q : Fin k → ℝ, p i = q i → c p = c q → p = q)
    {G : Set (Fin n → ℝ)} (hG : MeasurableSet G)
    (hdense : ∀ x ∈ G, ∀ p, (∀ j, x j ∈ Icc (p i - c p / l) (p i + c p / l)) →
      p ∈ closure {r | ∀ j, x j ∈ Ioo (r i - c r / l) (r i + c r / l)})
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, x ∈ G → ∀ p q,
      (∀ j, x j ∈ Icc (p i - c p / l) (p i + c p / l)) →
      (∀ j, x j ∈ Icc (q i - c q / l) (q i + c q / l)) →
      (∀ r, (∀ j, x j ∈ Icc (r i - c r / l) (r i + c r / l)) →
        ∑ j, (w j : ℝ) * chart l i c (r, x j) ≤ ∑ j, (w j : ℝ) * chart l i c (p, x j)) →
      (∀ r, (∀ j, x j ∈ Icc (r i - c r / l) (r i + c r / l)) →
        ∑ j, (w j : ℝ) * chart l i c (r, x j) ≤ ∑ j, (w j : ℝ) * chart l i c (q, x j)) →
      p = q := by
  have hl₀ : 0 < l := by linarith
  have hproj : AnalyticOnNhd ℝ (fun p : Fin k → ℝ ↦ p i) univ := fun p _ ↦
    (ContinuousLinearMap.proj i : (Fin k → ℝ) →L[ℝ] ℝ).analyticAt p
  have hcl : AnalyticOnNhd ℝ (fun p : Fin k → ℝ ↦ c p / l) univ := fun p hp ↦
    (hc p hp).div_const
  have hcc : Continuous c := continuousOn_univ.mp hc.continuousOn
  have hsupp (p : Fin k → ℝ) (t : ℝ) :=
    mem_support_iff (l := l) (m := p i) (s := c p) (t := t) hl₀ (hpos p)
  apply ae_unique_of_contact_germs hn (lo := fun p ↦ p i - c p / l) (hi := fun p ↦ p i + c p / l)
    (f := chart l i c) (fun p hp ↦ (hproj p hp).sub (hcl p hp))
    (fun p hp ↦ (hproj p hp).add (hcl p hp)) ?_ ?_ ?_ hG hdense w hw
  · exact fun z hz ↦ chart_analytic l i hc hpos z ((hsupp z.1 z.2).mpr hz)
  · have he : chart l i c = fun z ↦
        interiorLogDensity l 0 1 ((z.2 - z.1 i) / c z.1) - log (c z.1) := by
      funext z
      exact logDensity_scale l (z.1 i) (c z.1) z.2
    rw [he]
    refine ContinuousOn.sub ?_ ?_
    · refine (closed_continuous hl).comp (f := fun z : (Fin k → ℝ) × ℝ ↦ (z.2 - z.1 i) / c z.1)
        ?_ ?_
      · exact (Continuous.div (by fun_prop) (by fun_prop)
          fun z : (Fin k → ℝ) × ℝ ↦ (hpos z.1).ne').continuousOn
      · rintro z ⟨h₁, h₂⟩
        have e : 1 / l * c z.1 = c z.1 / l := by ring
        constructor
        · rw [le_div_iff₀ (hpos z.1), neg_mul, e]
          linarith
        · rw [div_le_iff₀ (hpos z.1), e]
          linarith
    · exact (Continuous.log (by fun_prop)
        fun z : (Fin k → ℝ) × ℝ ↦ (hpos z.1).ne').continuousOn
  · intro p q hne hex
    simp only [← hsupp] at hex ⊢
    exact chart_separates hl.ne' h₂ hc hpos hinj p q hne hex

/-! ### Shape and scale held -/

/-- With shape and scale held, three levels leave almost every sample with at
most one maximizing point on the whole feasible quantile graph. This holds at
every real shape other than the two uniforms, contacts included. -/
theorem held_shape_scale_ae_unique {n : ℕ} (hn : 3 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {l s : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      let y := AE5Lomax.expanded w x
      ∀ a ∈ graph y l s, ∀ b ∈ graph y l s,
        IsMaxOn (graphLikelihood l s) (graph y l s) a →
        IsMaxOn (graphLikelihood l s) (graph y l s) b → a = b := by
  have lev {x : Fin n → ℝ} {P : ℝ → Prop} (h : ∀ j, P (AE5Lomax.expanded w x j)) (i : Fin n) :
      P (x i) := by
    obtain ⟨j, hj⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).mpr ⟨i, rfl⟩
    exact hj ▸ h j
  rcases h₁.lt_or_gt with hl | hl
  · filter_upwards [AE10TukeyLambda.held_shape_scale_strict hn w hw h₁ h₂ hs] with x hx
    intro y a ha b hb hma hmb
    by_contra hne
    have hne' : a.1 ≠ b.1 := fun h ↦ hne (graph_ext hs ha hb h)
    obtain ⟨p, hp, hpos⟩ := lift_interior hs (midpoint_interior hs ha hb hne')
    have key {q : ℝ × (Fin (Fintype.card (Σ i, Fin (w i))) → ℝ)} (hq : q ∈ graph y l s)
        (hm : IsMaxOn (graphLikelihood l s) (graph y l s) q) :
        (∀ i, ∃ p ∈ Ioo 0 1, quantileExtended l p = (x i - q.1) / s) ∧
        IsMaxOn (fun m : ℝ ↦ ∑ i, (w i : ℝ) * interiorLogDensity l m s (x i))
          {m | ∀ i, ∃ p ∈ Ioo 0 1, quantileExtended l p = (x i - m) / s} q.1 := by
      have hqpos : 0 < graphLikelihood l s q := hpos.trans_le (hm hp)
      have hi := positive_interior hl hq hqpos
      refine ⟨lev (P := fun t ↦ ∃ p ∈ Ioo 0 1, quantileExtended l p = (t - q.1) / s)
        fun j ↦ ⟨q.2 j, hi j, graph_resid hs hq j⟩, fun m hD ↦ ?_⟩
      obtain ⟨r, hr, hrpos⟩ := lift_interior (y := y) (l := l) (m := m) hs fun j ↦ hD _
      have h := log_le_log hrpos (hm hr)
      rw [log_interior hs hr (positive_interior hl hr hrpos), log_interior hs hq hi,
        AE6Counts.sum_expanded w x (interiorLogDensity l m s),
        AE6Counts.sum_expanded w x (interiorLogDensity l q.1 s)] at h
      exact h
    exact hne' (hx _ (key ha hma).1 _ (key hb hmb).1 (key ha hma).2 (key hb hmb).2)
  · have hl₀ : 0 < l := by linarith
    let G : Set (Fin n → ℝ) := ⋂ i, ⋂ j, {x | x i - x j < 2 * (s / l)}
    have hG : IsOpen G := isOpen_iInter_of_finite fun i ↦ isOpen_iInter_of_finite fun j ↦
      isOpen_lt (by fun_prop) continuous_const
    have huniq := closed_chart_unique (k := 1) (by omega : 1 + 1 < n) hl h₂ 0 (c := fun _ ↦ s)
      analyticOnNhd_const (fun _ ↦ hs)
      (fun p q h _ ↦ funext fun i ↦ by rw [Subsingleton.elim i 0]; exact h)
      hG.measurableSet ?_ w hw
    · filter_upwards [huniq] with x hx
      intro y a ha b hb hma hmb
      by_cases hxG : x ∈ G
      · have key {q : ℝ × (Fin (Fintype.card (Σ i, Fin (w i))) → ℝ)} (hq : q ∈ graph y l s)
            (hm : IsMaxOn (graphLikelihood l s) (graph y l s) q) :
            (∀ i, x i ∈ Icc (q.1 - s / l) (q.1 + s / l)) ∧
            ∀ r : Fin 1 → ℝ, (∀ j, x j ∈ Icc (r 0 - s / l) (r 0 + s / l)) →
              ∑ j, (w j : ℝ) * interiorLogDensity l (r 0) s (x j) ≤
                ∑ j, (w j : ℝ) * interiorLogDensity l q.1 s (x j) := by
          refine ⟨lev (P := fun t ↦ t ∈ Icc (q.1 - s / l) (q.1 + s / l))
            ((graph_iff_closed hl₀ hs).mp ⟨q.2, hq⟩), fun r hr ↦ ?_⟩
          obtain ⟨p, hp⟩ := (graph_iff_closed (y := y) hl₀ hs).mpr fun j ↦ hr _
          have h := log_le_log (log_closed hl hs hp).1 (hm hp)
          rw [(log_closed hl hs hp).2, (log_closed hl hs hq).2,
            AE6Counts.sum_expanded w x (interiorLogDensity l (r 0) s),
            AE6Counts.sum_expanded w x (interiorLogDensity l q.1 s)] at h
          exact h
        have h := hx hxG (fun _ ↦ a.1) (fun _ ↦ b.1) (key ha hma).1 (key hb hmb).1
          (key ha hma).2 (key hb hmb).2
        exact graph_ext hs ha hb (congrFun h 0)
      · -- A sample as wide as the support fixes the location.
        simp only [G, mem_iInter, mem_ofPred_eq, not_forall, not_lt] at hxG
        obtain ⟨i, j, hij⟩ := hxG
        have hc {q : ℝ × (Fin (Fintype.card (Σ i, Fin (w i))) → ℝ)} (hq : q ∈ graph y l s) :=
          lev (P := fun t ↦ t ∈ Icc (q.1 - s / l) (q.1 + s / l))
            ((graph_iff_closed hl₀ hs).mp ⟨q.2, hq⟩)
        apply graph_ext hs ha hb
        linarith [(hc ha i).2, (hc ha j).1, (hc hb i).2, (hc hb j).1]
    · intro x hxG p hp
      have hn0 : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
      obtain ⟨i, hi⟩ := Finite.exists_min x
      obtain ⟨j, hj⟩ := Finite.exists_max x
      have hij : x j - x i < 2 * (s / l) := mem_iInter₂.mp hxG j i
      let m := (x i + x j) / 2
      let g (e : ℝ) : Fin 1 → ℝ := fun _ ↦ p 0 + e * (m - p 0)
      have hg : Tendsto g (𝓝[>] 0) (𝓝 p) := by
        have hc : Continuous g := by unfold g; fun_prop
        have h0 : g 0 = p := funext fun i ↦ by rw [Subsingleton.elim i 0]; simp [g]
        exact h0 ▸ (hc.tendsto 0).mono_left nhdsWithin_le_nhds
      refine mem_closure_of_tendsto hg ?_
      filter_upwards [Ioo_mem_nhdsGT (zero_lt_one' ℝ)] with e he v
      have h₁ : m - s / l < x v := by dsimp [m]; linarith [hi v]
      have h₂ : x v < m + s / l := by dsimp [m]; linarith [hj v]
      have h₃ := (hp v).1
      have h₄ := (hp v).2
      constructor
      · change p 0 + e * (m - p 0) - s / l < x v
        nlinarith [mul_pos he.1 (sub_pos.mpr h₁),
          mul_nonneg (sub_pos.mpr he.2).le (sub_nonneg.mpr h₃)]
      · change x v < p 0 + e * (m - p 0) + s / l
        nlinarith [mul_pos he.1 (sub_pos.mpr h₂),
          mul_nonneg (sub_pos.mpr he.2).le (sub_nonneg.mpr h₄)]

/-- At a held nonuniform shape and scale, positive attainment is the same as
having exactly one fit, for almost every sample with three levels. -/
theorem held_shape_scale_attains_iff {n : ℕ} (hn : 3 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {l s : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      let y := AE5Lomax.expanded w x
      let D := graph y l s
      let L := graphLikelihood l s
      (∃ q ∈ D, 0 < L q ∧ IsMaxOn L D q) ↔ ∃! q, q ∈ D ∧ 0 < L q ∧ IsMaxOn L D q := by
  filter_upwards [held_shape_scale_ae_unique hn w hw h₁ h₂ hs] with x hx
  exact ⟨fun ⟨q, hq, hpos, hm⟩ ↦ ⟨q, ⟨hq, hpos, hm⟩, fun r hr ↦ hx r hr.1 q hq hr.2.2 hm⟩,
    fun ⟨q, hq, _⟩ ↦ ⟨q, hq⟩⟩

/-! ### Shape held, location and scale free -/

/-- A point of the graph at a positive scale that beats every point of the
graph at every positive scale. -/
def HeldShapeWinner {N : ℕ} (y : Fin N → ℝ) (l : ℝ) (z : ℝ × ℝ × (Fin N → ℝ)) : Prop :=
  0 < z.1 ∧ z.2 ∈ graph y l z.1 ∧
    ∀ t > 0, ∀ q ∈ graph y l t, graphLikelihood l t q ≤ graphLikelihood l z.1 z.2

private theorem winner_positive {N : ℕ} {y : Fin N → ℝ} {l : ℝ} {z : ℝ × ℝ × (Fin N → ℝ)}
    (hz : HeldShapeWinner y l z) : 0 < graphLikelihood l z.1 z.2 := by
  obtain ⟨s, hs, q, hq, hpos⟩ := exists_positive y l
  exact hpos.trans_le (hz.2.2 s hs q hq)

/-- `HeldShapeAttains` of the attainment criterion asks for a winner. -/
theorem held_shape_attains_iff_winner {N : ℕ} (y : Fin N → ℝ) (l : ℝ) :
    TL3HeldLambda.HeldShapeAttains y l ↔ ∃ z, HeldShapeWinner y l z :=
  ⟨fun ⟨s, hs, m, p, hp, _, hm⟩ ↦ ⟨(s, m, p), hs, hp, hm⟩,
    fun ⟨z, hz⟩ ↦ ⟨z.1, hz.1, z.2.1, z.2.2, hz.2.1, winner_positive hz, hz.2.2⟩⟩

private theorem uniform_value {N : ℕ} {l s : ℝ} (hl : l = 1 ∨ l = 2)
    (q : ℝ × (Fin N → ℝ)) : graphLikelihood l s q = (l / 2 / s) ^ N := by
  have hw (p : ℝ) : weight l p = l / 2 := by
    rcases hl with rfl | rfl
    · norm_num [weight]
    · unfold weight
      rw [ite_eq_right (by norm_num), ite_eq_right (by norm_num),
        show (2 : ℝ) - 1 = 1 by norm_num, rpow_one, rpow_one]
      norm_num
  simp only [graphLikelihood, hw, Finset.prod_const, Finset.card_univ, Fintype.card_fin]

/-- At the uniform shapes one and two every nonempty sample has at most one
location-scale fit. -/
theorem held_uniform_shape_unique {N : ℕ} (hN : 0 < N) (y : Fin N → ℝ) {l : ℝ}
    (hl : l = 1 ∨ l = 2) {a b : ℝ × ℝ × (Fin N → ℝ)} (ha : HeldShapeWinner y l a)
    (hb : HeldShapeWinner y l b) : a = b := by
  have hl₀ : 0 < l := by rcases hl with rfl | rfl <;> norm_num
  have hmin {z : ℝ × ℝ × (Fin N → ℝ)} (hz : HeldShapeWinner y l z) {t : ℝ} (ht : 0 < t)
      {q : ℝ × (Fin N → ℝ)} (hq : q ∈ graph y l t) : z.1 ≤ t := by
    have h := hz.2.2 t ht q hq
    rw [uniform_value hl, uniform_value hl] at h
    by_contra! hlt
    have := pow_lt_pow_left₀ (div_lt_div_of_pos_left (half_pos hl₀) ht hlt)
      (div_pos (half_pos hl₀) hz.1).le hN.ne'
    linarith
  have hs : a.1 = b.1 := le_antisymm (hmin ha hb.1 hb.2.1) (hmin hb ha.1 ha.2.1)
  have hbg : b.2 ∈ graph y l a.1 := hs ▸ hb.2.1
  refine Prod.ext hs (graph_ext ha.1 ha.2.1 hbg ?_)
  by_contra hne
  have ca := (graph_iff_closed hl₀ ha.1).mp ⟨a.2.2, ha.2.1⟩
  have cb := (graph_iff_closed hl₀ ha.1).mp ⟨b.2.2, hbg⟩
  let d := |a.2.1 - b.2.1|
  have hd : 0 < d := abs_pos.mpr (sub_ne_zero.mpr hne)
  have hd' : d ≤ 2 * (a.1 / l) := by
    refine abs_le.mpr ⟨?_, ?_⟩ <;>
      linarith [(ca ⟨0, hN⟩).1, (ca ⟨0, hN⟩).2, (cb ⟨0, hN⟩).1, (cb ⟨0, hN⟩).2]
  let t := a.1 - l * d / 4
  have htl : t / l = a.1 / l - d / 4 := by dsimp [t]; field_simp
  have ht : 0 < t := by
    have h : 0 < t / l := by
      rw [htl]
      linarith [div_pos ha.1 hl₀]
    exact (div_pos_iff_of_pos_right hl₀).mp h
  obtain ⟨p, hp⟩ := (graph_iff_closed (y := y) (m := (a.2.1 + b.2.1) / 2) hl₀ ht).mpr fun j ↦ by
    rw [htl]
    have h₁ := ca j
    have h₂ := cb j
    rcases abs_cases (a.2.1 - b.2.1) with ⟨h, _⟩ | ⟨h, _⟩ <;>
      constructor <;> dsimp only [d] <;> linarith [h₁.1, h₁.2, h₂.1, h₂.2]
  have := hmin ha ht hp
  dsimp only [t] at this
  nlinarith [mul_pos hl₀ hd]

private theorem exp_analytic : AnalyticOnNhd ℝ (fun p : Fin 2 → ℝ ↦ exp (p 1)) univ := fun p _ ↦
  ((ContinuousLinearMap.proj (1 : Fin 2) : (Fin 2 → ℝ) →L[ℝ] ℝ).analyticAt p).rexp

private theorem chart_injective (p q : Fin 2 → ℝ) (h₀ : p 0 = q 0) (h₁ : exp (p 1) = exp (q 1)) :
    p = q := by
  funext i
  fin_cases i
  · exact h₀
  · exact Real.exp_injective h₁

/-- With the shape held at any real value and location and scale free, five
levels leave almost every sample with at most one global maximizer over the
whole quantile graph, support contacts included. -/
theorem held_shape_ae_unique {n : ℕ} (hn : 5 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (l : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ a b, HeldShapeWinner (AE5Lomax.expanded w x) l a →
        HeldShapeWinner (AE5Lomax.expanded w x) l b → a = b := by
  by_cases hu : l = 1 ∨ l = 2
  · exact ae_of_all _ fun x a b ha hb ↦ held_uniform_shape_unique
      (AE6Counts.expanded_card_pos hw (by omega)) _ hu ha hb
  obtain ⟨h₁, h₂⟩ := not_or.mp hu
  have lev {x : Fin n → ℝ} {P : ℝ → Prop} (h : ∀ j, P (AE5Lomax.expanded w x j)) (i : Fin n) :
      P (x i) := by
    obtain ⟨j, hj⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).mpr ⟨i, rfl⟩
    exact hj ▸ h j
  let c (p : Fin 2 → ℝ) : ℝ := exp (p 1)
  let A (z : ℝ × ℝ × (Fin (Fintype.card (Σ i, Fin (w i))) → ℝ)) : Fin 2 → ℝ := ![z.2.1, log z.1]
  have hA0 (z) : A z 0 = z.2.1 := rfl
  have hAc {z : ℝ × ℝ × (Fin (Fintype.card (Σ i, Fin (w i))) → ℝ)} (hz : 0 < z.1) :
      c (A z) = z.1 := exp_log hz
  have finish {x : Fin n → ℝ} {a b} (ha : HeldShapeWinner (AE5Lomax.expanded w x) l a)
      (hb : HeldShapeWinner (AE5Lomax.expanded w x) l b) (h : A a = A b) : a = b := by
    have hs : a.1 = b.1 := by rw [← hAc ha.1, ← hAc hb.1, h]
    exact Prod.ext hs (graph_ext ha.1 ha.2.1 (hs ▸ hb.2.1) (congrFun h 0))
  rcases lt_or_gt_of_ne h₁ with hl | hl
  · let U : Set ((Fin 2 → ℝ) × ℝ) := {z | (z.2 - z.1 0) / c z.1 ∈ support l}
    have hU : IsOpen U := (support_open l).preimage (f := fun z : (Fin 2 → ℝ) × ℝ ↦
      (z.2 - z.1 0) / c z.1) (Continuous.div (by fun_prop) (by fun_prop) fun z ↦ (exp_pos _).ne')
    have hconn (p q : Fin 2 → ℝ) : IsPreconnected {t | (p, t) ∈ U ∧ (q, t) ∈ U} := by
      let L (p : Fin 2 → ℝ) : ℝ →ᵃ[ℝ] ℝ :=
        { toFun := fun t ↦ (t - p 0) / c p
          linear := (c p)⁻¹ • LinearMap.id
          map_vadd' := by intro t v; simp; ring }
      exact (((support_convex l).affine_preimage (L p)).inter
        ((support_convex l).affine_preimage (L q))).isPreconnected
    have hae := AE5Weighted.ae_unique_of_identifiable_germs (by omega : 2 + 2 < n) hU
      (chart_analytic l 0 exp_analytic fun _ ↦ exp_pos _) (c := fun _ ↦ 0) continuousOn_const
      hconn (chart_separates h₁ h₂ exp_analytic (fun _ ↦ exp_pos _) chart_injective) w hw
    filter_upwards [hae] with x hx a b ha hb
    have key {z} (hz : HeldShapeWinner (AE5Lomax.expanded w x) l z) :
        UniqueAE.Winner (AE3WeightedChart.domain U)
          (AE3WeightedChart.likelihood (chart l 0 c) (fun _ ↦ 0) w) x (A z) := by
      have hi := positive_interior hl hz.2.1 (winner_positive hz)
      refine ⟨lev (P := fun t ↦ (A z, t) ∈ U) fun j ↦ ?_, fun r hr ↦ ?_⟩
      · change (_ - z.2.1) / c (A z) ∈ support l
        rw [hAc hz.1]
        exact ⟨z.2.2 j, hi j, graph_resid hz.1 hz.2.1 j⟩
      · obtain ⟨p, hp, hpos⟩ := lift_interior (y := AE5Lomax.expanded w x) (l := l) (m := r 0)
          (s := c r) (exp_pos _) fun j ↦ hr _
        have h := log_le_log hpos (hz.2.2 _ (exp_pos _) _ hp)
        rw [log_interior (exp_pos _) hp (positive_interior hl hp hpos),
          log_interior hz.1 hz.2.1 hi,
          AE6Counts.sum_expanded w x (interiorLogDensity l (r 0) (c r)),
          AE6Counts.sum_expanded w x (interiorLogDensity l z.2.1 z.1)] at h
        simpa only [AE3WeightedChart.likelihood, chart, hA0, hAc hz.1, zero_add] using h
    exact finish ha hb (hx _ _ (key ha) (key hb))
  · have hl₀ : 0 < l := by linarith
    have huniq := closed_chart_unique (k := 2) (by omega : 2 + 2 < n) hl h₂ 0 (c := c)
      exp_analytic (fun _ ↦ exp_pos _) chart_injective MeasurableSet.univ ?_ w hw
    · filter_upwards [huniq] with x hx a b ha hb
      have key {z} (hz : HeldShapeWinner (AE5Lomax.expanded w x) l z) :
          (∀ i, x i ∈ Icc (A z 0 - c (A z) / l) (A z 0 + c (A z) / l)) ∧
          ∀ r : Fin 2 → ℝ, (∀ j, x j ∈ Icc (r 0 - c r / l) (r 0 + c r / l)) →
            ∑ j, (w j : ℝ) * chart l 0 c (r, x j) ≤
              ∑ j, (w j : ℝ) * chart l 0 c (A z, x j) := by
        rw [hA0, hAc hz.1]
        refine ⟨lev (P := fun t ↦ t ∈ Icc (z.2.1 - z.1 / l) (z.2.1 + z.1 / l))
          ((graph_iff_closed hl₀ hz.1).mp ⟨z.2.2, hz.2.1⟩), fun r hr ↦ ?_⟩
        obtain ⟨p, hp⟩ := (graph_iff_closed (y := AE5Lomax.expanded w x) hl₀
          (exp_pos (r 1))).mpr fun j ↦ hr _
        have h := log_le_log (log_closed hl (exp_pos _) hp).1 (hz.2.2 _ (exp_pos _) _ hp)
        rw [(log_closed hl (exp_pos _) hp).2, (log_closed hl hz.1 hz.2.1).2,
          AE6Counts.sum_expanded w x (interiorLogDensity l (r 0) (exp (r 1))),
          AE6Counts.sum_expanded w x (interiorLogDensity l z.2.1 z.1)] at h
        simpa only [chart, hA0, hAc hz.1] using h
      exact finish ha hb (hx (mem_univ _) _ _ (key ha).1 (key hb).1 (key ha).2 (key hb).2)
    · intro x _ p hp
      let g (e : ℝ) : Fin 2 → ℝ := ![p 0, p 1 + e]
      have hg : Tendsto g (𝓝[>] 0) (𝓝 p) := by
        have hc : Continuous g := by
          refine continuous_pi fun i ↦ ?_
          fin_cases i
          · exact continuous_const
          · exact continuous_const.add continuous_id
        have h0 : g 0 = p := by
          funext i
          fin_cases i <;> simp [g]
        exact h0 ▸ (hc.tendsto 0).mono_left nhdsWithin_le_nhds
      refine mem_closure_of_tendsto hg ?_
      filter_upwards [self_mem_nhdsWithin] with e he j
      have hlt : c p / l < c (g e) / l :=
        div_lt_div_of_pos_right (exp_lt_exp.mpr (lt_add_of_pos_right _ he)) hl₀
      exact ⟨(sub_lt_sub_left hlt _).trans_le (hp j).1,
        (hp j).2.trans_lt (add_lt_add_right hlt _)⟩

/-- At every held real shape, attainment is the same as having exactly one
location-scale fit, for almost every sample with five levels. -/
theorem held_shape_attains_iff {n : ℕ} (hn : 5 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (l : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      TL3HeldLambda.HeldShapeAttains (AE5Lomax.expanded w x) l ↔
        ∃! z, HeldShapeWinner (AE5Lomax.expanded w x) l z := by
  filter_upwards [held_shape_ae_unique hn w hw l] with x hx
  rw [held_shape_attains_iff_winner]
  exact ⟨fun ⟨z, hz⟩ ↦ ⟨z, hz, fun r hr ↦ hx r z hr hz⟩, fun ⟨z, hz, _⟩ ↦ ⟨z, hz⟩⟩

/-- At a held nonnegative shape almost every sample with five levels has
exactly one location-scale fit. -/
theorem held_nonnegative_shape_existsUnique {n : ℕ} (hn : 5 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) {l : ℝ} (hl : 0 ≤ l) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∃! z, HeldShapeWinner (AE5Lomax.expanded w x) l z := by
  let i : Fin n := ⟨0, by omega⟩
  let j : Fin n := ⟨1, by omega⟩
  have hij : i ≠ j := by simp [i, j, Fin.ext_iff]
  let K : Submodule ℝ (Fin n → ℝ) := LinearMap.ker
    ((LinearMap.proj i : (Fin n → ℝ) →ₗ[ℝ] ℝ) - LinearMap.proj j)
  have hK : K ≠ ⊤ := by
    intro h
    have : (Pi.single i 1 : Fin n → ℝ) ∈ K := h ▸ Submodule.mem_top
    simp [K, Pi.single_eq_of_ne hij.symm] at this
  have hne : ∀ᵐ x : Fin n → ℝ ∂volume, x i ≠ x j := by
    filter_upwards [measure_eq_zero_iff_ae_notMem.mp (Measure.addHaar_submodule volume K hK)]
      with x hx he
    exact hx (by simp [K, he])
  filter_upwards [held_shape_attains_iff hn w hw l, hne] with x hx hx'
  apply hx.mp
  obtain ⟨a, b, hab⟩ := (AE6Counts.nonconstant_expanded_iff hw x).mpr ⟨i, j, hx'⟩
  exact ((TL3HeldLambda.held_lambda_criterion _ b l).1 hl).mpr ⟨a, hab⟩

end

end UnivariateML.AE17TukeyHeldShape

end
