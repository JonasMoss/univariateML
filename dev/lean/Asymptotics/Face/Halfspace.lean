module

public import Asymptotics.Face.Quadratic
public import Asymptotics.Basic.Gaussian
import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # One constrained coordinate and chi-bar-square -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E]

/-- Closed-form optimizers on a half-space and its bounding hyperplane,
together with the coordinate and the optimized likelihood-ratio increment. -/
theorem halfspace_quadratic {J : E →L[ℝ] E} (H : Information J)
    {z b v w : E} (hb : J b = z) (hw : J w = v) (hd : 0 < ⟪v, w⟫) :
    let a := ⟪v, b⟫
    let d := ⟪v, w⟫
    let u := b + (max 0 (-a) / d) • w
    let t := b + (-a / d) • w
    u ∈ {h | 0 ≤ ⟪v, h⟫} ∧ IsMinOn (criterion J z) {h | 0 ≤ ⟪v, h⟫} u ∧
    t ∈ {h | ⟪v, h⟫ = 0} ∧ IsMinOn (criterion J z) {h | ⟪v, h⟫ = 0} t ∧
    ⟪v, u⟫ = max 0 a ∧ 2 * (criterion J z t - criterion J z u) = (max 0 a) ^ 2 / d := by
  dsimp only
  let a := ⟪v, b⟫
  let d := ⟪v, w⟫
  let α := max 0 (-a) / d
  let β := -a / d
  let u := b + α • w
  let t := b + β • w
  change u ∈ _ ∧ IsMinOn _ _ u ∧ t ∈ _ ∧ IsMinOn _ _ t ∧
    ⟪v, u⟫ = max 0 a ∧ 2 * (criterion J z t - criterion J z u) = (max 0 a) ^ 2 / d
  have hd' : d ≠ 0 := hd.ne'
  have hu : ⟪v, u⟫ = max 0 a := by
    simp only [u, inner_add_right, real_inner_smul_right]
    change a + (max 0 (-a) / d) * d = _
    rw [div_mul_cancel₀ _ hd']
    rcases le_total a 0 with ha | ha
    · rw [max_eq_right (neg_nonneg.mpr ha), max_eq_left ha]; ring
    · rw [max_eq_left (neg_nonpos.mpr ha), max_eq_right ha, add_zero]
  have ht : ⟪v, t⟫ = 0 := by
    simp only [t, inner_add_right, real_inner_smul_right]
    change a + (-a / d) * d = 0
    rw [div_mul_cancel₀ _ hd', add_neg_cancel]
  have hshift (c : ℝ) (x : E) :
      criterion J z x - criterion J z (b + c • w) =
        ⟪J (x - (b + c • w)), x - (b + c • w)⟫ / 2 +
          c * (⟪v, x⟫ - ⟪v, b + c • w⟫) := by
    rw [criterion_sub H, map_add, map_smul, hb, hw, add_comm z, add_sub_cancel_right,
      real_inner_smul_left, inner_sub_right]
    rw [inner_sub_right]
  have hpos (x : E) : 0 ≤ ⟪J x, x⟫ / 2 :=
    div_nonneg ((mul_nonneg H.positive.le (sq_nonneg _)).trans (H.lower x)) (by norm_num)
  have huopt : IsMinOn (criterion J z) {h | 0 ≤ ⟪v, h⟫} u := by
    intro x (hx : 0 ≤ ⟪v, x⟫)
    change criterion J z u ≤ criterion J z x
    have he := hshift α x
    change _ - criterion J z u = _ at he
    rw [hu] at he
    have hcross : 0 ≤ α * (⟪v, x⟫ - max 0 a) := by
      rcases le_total a 0 with ha | ha
      · rw [max_eq_left ha, sub_zero]
        exact mul_nonneg (div_nonneg (le_max_left _ _) hd.le) hx
      · simp [α, max_eq_left (neg_nonpos.mpr ha)]
    linarith [hpos (x - u)]
  have htopt : IsMinOn (criterion J z) {h | ⟪v, h⟫ = 0} t := by
    intro x (hx : ⟪v, x⟫ = 0)
    change criterion J z t ≤ criterion J z x
    have he := hshift β x
    change _ - criterion J z t = _ at he
    rw [ht, hx, sub_self, mul_zero, add_zero] at he
    linarith [hpos (x - t)]
  refine ⟨show 0 ≤ ⟪v, u⟫ by rw [hu]; exact le_max_left _ _, huopt, ht, htopt, hu, ?_⟩
  have hval (c : ℝ) : criterion J z (b + c • w) - criterion J z b = c ^ 2 * d / 2 := by
    rw [criterion_projection H hb, add_comm b, add_sub_cancel_right, map_smul, hw,
      real_inner_smul_left, real_inner_smul_right]
    change c * (c * d) / 2 = _
    ring
  have hvalU : criterion J z u - criterion J z b = α ^ 2 * d / 2 := hval α
  have hvalT : criterion J z t - criterion J z b = β ^ 2 * d / 2 := hval β
  calc
    _ = (β ^ 2 - α ^ 2) * d := by linarith
    _ = _ := by
      rcases le_total a 0 with ha | ha
      · simp [α, β, max_eq_right (neg_nonneg.mpr ha), max_eq_left ha]
      · simp only [α, β, max_eq_left (neg_nonpos.mpr ha), max_eq_right ha, zero_div,
          ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow, sub_zero]
        field_simp

end Asymptotics.Face

end

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

private theorem gaussian_reflect (v : ℝ≥0) {s : Set ℝ} (hs : MeasurableSet s) :
    gaussianReal 0 v ((fun x : ℝ ↦ -x) ⁻¹' s) = gaussianReal 0 v s := by
  rw [← Measure.map_apply (by fun_prop) hs, gaussianReal_map_neg, neg_zero]

private theorem gaussian_split (v : ℝ≥0) (hv : v ≠ 0) {s : Set ℝ}
    (hs : MeasurableSet s) (hsym : (fun x : ℝ ↦ -x) ⁻¹' s = s) :
    gaussianReal 0 v s = gaussianReal 0 v (s ∩ Ioi 0) + gaussianReal 0 v (s ∩ Ioi 0) := by
  let μ := gaussianReal 0 v
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  have hdis : Disjoint (s ∩ Ioi 0) (s ∩ Iio 0) :=
    Set.disjoint_left.mpr fun x hx hy ↦ (not_lt_of_ge hx.2.le) hy.2
  have he : (s ∩ Ioi 0) ∪ (s ∩ Iio 0) = s \ {0} := by
    ext x
    simp only [mem_union, mem_inter_iff, mem_Ioi, mem_Iio, Set.mem_sdiff, mem_singleton_iff]
    exact ⟨fun h ↦ h.elim (fun ⟨hx, h⟩ ↦ ⟨hx, ne_of_gt h⟩)
      (fun ⟨hx, h⟩ ↦ ⟨hx, ne_of_lt h⟩),
      fun ⟨hx, hn⟩ ↦ (lt_or_gt_of_ne hn).elim (fun h ↦ Or.inr ⟨hx, h⟩)
        (fun h ↦ Or.inl ⟨hx, h⟩)⟩
  have hneg : (fun x : ℝ ↦ -x) ⁻¹' (s ∩ Ioi 0) = s ∩ Iio 0 := by
    rw [preimage_inter, hsym]
    congr 1
    ext x
    simp
  have hr : μ (s ∩ Iio 0) = μ (s ∩ Ioi 0) := by
    rw [← hneg]
    exact gaussian_reflect v (hs.inter measurableSet_Ioi)
  change μ s = _
  rw [← measure_sdiff_null (s := s) (measure_singleton (0 : ℝ)), ← he,
    measure_union hdis (hs.inter measurableSet_Iio), hr]

theorem gaussian_half_nonpositive (v : ℝ≥0) (hv : v ≠ 0) :
    gaussianReal 0 v (Iic 0) = 1 / 2 := by
  let μ := gaussianReal 0 v
  have hsplit := gaussian_split v hv MeasurableSet.univ (preimage_univ)
  rw [measure_univ, univ_inter] at hsplit
  have hcomp : μ (Ioi 0) + μ (Iic 0) = 1 := by
    rw [← measure_union (Set.disjoint_left.mpr fun x hx hy ↦ (not_lt_of_ge hy) hx)
      measurableSet_Iic]
    rw [show Ioi (0 : ℝ) ∪ Iic 0 = univ by
      ext x
      simp]
    exact measure_univ
  have hm : μ (Ioi 0) = 1 / 2 := by
    change 1 = μ (Ioi 0) + μ (Ioi 0) at hsplit
    rw [← two_mul] at hsplit
    have he := congrArg (fun x : ℝ≥0∞ ↦ x / 2) hsplit
    rw [mul_comm, ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)] at he
    exact he.symm
  change μ (Iic 0) = 1 / 2
  apply (ENNReal.add_left_inj (measure_ne_top μ (Ioi 0))).mp
  rw [add_comm (μ (Iic 0)), hcomp, hm]
  exact (ENNReal.add_halves 1).symm

/-- Squaring the positive part of a standard normal has the equal mixture
of a point mass at zero and the squared-standard-normal law. -/
theorem gaussian_positive_square :
    (gaussianReal 0 1).map (fun x ↦ (max 0 x) ^ 2) =
      (1 / 2 : ℝ≥0∞) • Measure.dirac 0 +
        (1 / 2 : ℝ≥0∞) • (gaussianReal 0 1).map (fun x ↦ x ^ 2) := by
  ext s hs
  let μ := gaussianReal 0 1
  let S := (fun x : ℝ ↦ x ^ 2) ⁻¹' s
  have hm : MeasurableSet S := hs.preimage (by fun_prop)
  have hsym : (fun x : ℝ ↦ -x) ⁻¹' S = S := by
    ext x
    simp [S]
  have hsplit := gaussian_split 1 one_ne_zero hm hsym
  have hpos : μ (S ∩ Ioi 0) = (1 / 2 : ℝ≥0∞) * μ S := by
    change μ S = μ (S ∩ Ioi 0) + μ (S ∩ Ioi 0) at hsplit
    rw [← two_mul] at hsplit
    rw [hsplit, ← mul_assoc]
    have htwo : (1 / 2 : ℝ≥0∞) * 2 = 1 :=
      ENNReal.div_mul_cancel (by norm_num) (by norm_num)
    rw [htwo, one_mul]
  rw [Measure.map_apply (by fun_prop) hs, add_apply, smul_apply,
    smul_apply, Measure.map_apply (by fun_prop) hs, Measure.dirac_apply' _ hs]
  change μ ((fun x : ℝ ↦ (max 0 x) ^ 2) ⁻¹' s) =
    (1 / 2) * s.indicator 1 0 + (1 / 2) * μ S
  by_cases h0 : (0 : ℝ) ∈ s
  · have he : (fun x : ℝ ↦ (max 0 x) ^ 2) ⁻¹' s = Iic 0 ∪ (S ∩ Ioi 0) := by
      ext x
      by_cases hx : x ≤ 0
      · simp [hx, h0]
      · simp [S, not_le.mp hx, max_eq_right (le_of_lt (not_le.mp hx))]
    have hdis : Disjoint (Iic 0) (S ∩ Ioi 0) :=
      Set.disjoint_left.mpr fun x hx hy ↦ (not_lt_of_ge hx) hy.2
    rw [he, measure_union hdis (hm.inter measurableSet_Ioi),
      gaussian_half_nonpositive 1 one_ne_zero, hpos]
    simp [h0]
  · have he : (fun x : ℝ ↦ (max 0 x) ^ 2) ⁻¹' s = S ∩ Ioi 0 := by
      ext x
      by_cases hx : x ≤ 0
      · simp [hx, h0, not_lt_of_ge hx]
      · simp [S, not_le.mp hx, max_eq_right (le_of_lt (not_le.mp hx))]
    rw [he, hpos]
    simp [h0]

end Asymptotics.Face

end

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
variable {Ω Ω' X : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace X]
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  {ν : Measure X}

theorem argmax_halfspace_coordinate {C : Set E} (hC : IsClosed C) (hc : Convex ℝ C)
    (h0 : (0 : E) ∈ C) {J : E →L[ℝ] E} (H : Information J)
    {z b v w : E} (hb : J b = z) (hw : J w = v) (hd : 0 < ⟪v, w⟫)
    (he : C = {h | 0 ≤ ⟪v, h⟫}) :
    ⟪v, argmax hC h0 H z⟫ = max 0 ⟪v, b⟫ := by
  let u := b + (max 0 (-⟪v, b⟫) / ⟪v, w⟫) • w
  obtain ⟨hu, humin, _, _, hcoord, _⟩ := halfspace_quadratic H hb hw hd
  obtain ⟨ha, hamin⟩ := argmax_spec hC h0 H z
  have hx : u ∈ C := he ▸ hu
  have hxmin : IsMinOn (criterion J z) C u := he ▸ humin
  rw [argmax_unique hc H ha hx hamin hxmin]
  exact hcoord

end Asymptotics.Face

end

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]

/-- The optimized half-space versus hyperplane LR has the chi-bar-square
law when the standardized information-normal coordinate is standard normal. -/
theorem halfspace_lr_law {Ω : Type*} [MeasurableSpace Ω] {Q : Measure Ω}
    {J : E →L[ℝ] E} (H : Information J) {z b : Ω → E} {v w : E}
    (hb : ∀ ω, J (b ω) = z ω) (hw : J w = v) (hd : 0 < ⟪v, w⟫)
    (hN : HasLaw (fun ω ↦ ⟪v, b ω⟫ / Real.sqrt ⟪v, w⟫) (gaussianReal 0 1) Q) :
    let u (ω : Ω) := b ω + (max 0 (-⟪v, b ω⟫) / ⟪v, w⟫) • w
    let t (ω : Ω) := b ω + (-⟪v, b ω⟫ / ⟪v, w⟫) • w
    HasLaw (fun ω ↦ 2 * (criterion J (z ω) (t ω) - criterion J (z ω) (u ω)))
      ((1 / 2 : ℝ≥0∞) • Measure.dirac 0 +
        (1 / 2 : ℝ≥0∞) • (gaussianReal 0 1).map (fun x ↦ x ^ 2)) Q := by
  rw [← gaussian_positive_square]
  have h := HasLaw.comp (Y := fun x : ℝ ↦ (max 0 x) ^ 2)
    ⟨(show Measurable (fun x : ℝ ↦ (max 0 x) ^ 2) by fun_prop).aemeasurable, rfl⟩ hN
  apply h.congr
  exact ae_of_all Q fun ω ↦ by
    symm
    change (max 0 (⟪v, b ω⟫ / Real.sqrt ⟪v, w⟫)) ^ 2 =
      2 * (criterion J (z ω) (b ω + (-⟪v, b ω⟫ / ⟪v, w⟫) • w) -
        criterion J (z ω) (b ω + (max 0 (-⟪v, b ω⟫) / ⟪v, w⟫) • w))
    rw [(halfspace_quadratic H (hb ω) hw hd).2.2.2.2.2]
    have hs := Real.sqrt_pos.mpr hd
    rw [show max 0 (⟪v, b ω⟫ / Real.sqrt ⟪v, w⟫) =
        max 0 ⟪v, b ω⟫ / Real.sqrt ⟪v, w⟫ by
      rcases le_total ⟪v, b ω⟫ 0 with h | h
      · rw [max_eq_left h, max_eq_left (div_nonpos_of_nonpos_of_nonneg h hs.le), zero_div]
      · rw [max_eq_right h, max_eq_right (div_nonneg h hs.le)]]
    rw [div_pow, Real.sq_sqrt hd.le]

/-- Identification of the shared-score LR limit when the two tangent sets
are a half-space and its bounding hyperplane, respectively. -/
theorem halfspace_argmax_lr_law {Ω : Type*} [MeasurableSpace Ω] {Q : Measure Ω}
    {D F : Set E} (hD : IsClosed D) (hF : IsClosed F) (hd : Convex ℝ D) (hf : Convex ℝ F)
    (h0 : 0 ∈ D) (h0F : 0 ∈ F)
    {J : E →L[ℝ] E} (H : Information J) {z b : Ω → E} {v w : E}
    (hhalf : D = {h | 0 ≤ ⟪v, h⟫}) (hface : F = {h | ⟪v, h⟫ = 0})
    (hb : ∀ ω, J (b ω) = z ω) (hw : J w = v) (hv : 0 < ⟪v, w⟫)
    (hN : HasLaw (fun ω ↦ ⟪v, b ω⟫ / Real.sqrt ⟪v, w⟫) (gaussianReal 0 1) Q) :
    HasLaw (fun ω ↦ 2 * (criterion J (z ω) (argmax hF h0F H (z ω)) -
      criterion J (z ω) (argmax hD h0 H (z ω))))
      ((1 / 2 : ℝ≥0∞) • Measure.dirac 0 +
        (1 / 2 : ℝ≥0∞) • (gaussianReal 0 1).map (fun x ↦ x ^ 2)) Q := by
  apply (halfspace_lr_law H hb hw hv hN).congr
  exact ae_of_all Q fun ω ↦ by
    obtain ⟨hu, humin, ht, htmin, _, _⟩ := halfspace_quadratic H (hb ω) hw hv
    obtain ⟨hbd, hbdmin⟩ := argmax_spec hD h0 H (z ω)
    obtain ⟨hbf, hbfmin⟩ := argmax_spec hF h0F H (z ω)
    have hu' : _ := argmax_unique hd H hbd (hhalf ▸ hu) hbdmin (hhalf ▸ humin)
    have ht' : _ := argmax_unique hf H hbf (hface ▸ ht) hbfmin (hface ▸ htmin)
    dsimp only
    rw [hu', ht']

end Asymptotics.Face

end

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

/-!
## Exact selection probability

One theorem covers every exact-selection limit: a fitted event that agrees
with probability tending to one with the event that the score falls in a
selection region has the limit mass of that region. The region is the
negative half-line for one bound (Gaussian mass one half) and an orthant
for several active bounds.
-/

namespace Asymptotics.Face

namespace ExactSelection

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Events that disagree with probability tending to zero share their limit. -/
theorem tendsto_of_disagree {A B : ℕ → Set Ω} {c : ℝ≥0∞}
    (ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 c))
    (he : Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ ω ∈ A n)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (B n)) atTop (𝓝 c) := by
  let C (n : ℕ) := {ω | ¬ (ω ∈ B n ↔ ω ∈ A n)}
  have hlow (n : ℕ) : P (A n) - P (C n) ≤ P (B n) := by
    apply tsub_le_iff_right.mpr
    refine (measure_mono (t := B n ∪ C n) ?_).trans (measure_union_le _ _)
    exact fun ω hw ↦ or_iff_not_imp_left.mpr fun hn h ↦ hn (h.mpr hw)
  have hhigh (n : ℕ) : P (B n) ≤ P (A n) + P (C n) := by
    refine (measure_mono (t := A n ∪ C n) ?_).trans (measure_union_le _ _)
    exact fun ω hw ↦ or_iff_not_imp_left.mpr fun hn h ↦ hn (h.mp hw)
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa using ENNReal.Tendsto.sub ha he (Or.inr (by simp)))
    (by simpa using ha.add he)
    (Eventually.of_forall hlow) (Eventually.of_forall hhigh)

/-- **Exact selection.** The fitted event has the limit mass of the selection
region `A` if it agrees with `{s n ∈ A}` with probability tending to one and
the limit law puts no mass on the frontier of `A`. -/
theorem region_probability {F : Type*} [MeasurableSpace F] [TopologicalSpace F]
    [OpensMeasurableSpace F] [HasOuterApproxClosed F] {s : ℕ → Ω → F}
    {ν : Measure F} [IsProbabilityMeasure ν]
    (hs : TendstoInDistribution s atTop id (fun _ ↦ P) ν) {A : Set F}
    (hA : MeasurableSet A) (hf : ν (frontier A) = 0) {B : ℕ → Set Ω}
    (he : Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ s n ω ∈ A)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (B n)) atTop (𝓝 (ν A)) := by
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hs.tendsto
    (show ν.map id (frontier A) = 0 by rwa [Measure.map_id])
  change Tendsto (fun n ↦ (P.map (s n)) A) atTop (𝓝 ((ν.map id) A)) at ht
  rw [Measure.map_id] at ht
  refine tendsto_of_disagree (A := fun n ↦ s n ⁻¹' A) (ht.congr fun n ↦ ?_) he
  exact Measure.map_apply_of_aemeasurable (hs.forall_aemeasurable n) hA

/-- One bound: the region is the nonpositive half-line of a scalar score.
The limit may be asymmetric, as under drifting truths. -/
theorem probability {s : ℕ → Ω → ℝ} {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (hs : TendstoInDistribution s atTop id (fun _ ↦ P) ν)
    (h0 : ν {0} = 0) {B : ℕ → Set Ω}
    (he : Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ s n ω ≤ 0)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (B n)) atTop (𝓝 (ν (Iic 0))) :=
  region_probability hs measurableSet_Iic (measure_mono_null (frontier_Iic_subset 0) h0) he

/-- A nondegenerate centered Gaussian score selects the bound with probability one half. -/
theorem gaussian_probability {s : ℕ → Ω → ℝ} {v : ℝ≥0} (hv : v ≠ 0)
    (hs : TendstoInDistribution s atTop id (fun _ ↦ P) (gaussianReal 0 v))
    {B : ℕ → Set Ω}
    (he : Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ s n ω ≤ 0)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (B n)) atTop (𝓝 (1 / 2)) := by
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  simpa only [gaussian_half_nonpositive v hv] using probability hs (measure_singleton _) he

end ExactSelection

/-- The sign event of a nondegenerate centered-normal limit, even when the
censored limit has an atom. -/
theorem gaussian_sign_probability {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {s : ℕ → Ω → ℝ} {v : ℝ≥0} (hv : v ≠ 0)
    (h : TendstoInDistribution s atTop id (fun _ ↦ P) (gaussianReal 0 v)) :
    Tendsto (fun n ↦ P {ω | s n ω ≤ 0}) atTop (𝓝 (1 / 2)) :=
  ExactSelection.gaussian_probability hv h (by simp)

end Asymptotics.Face

end

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal

namespace Asymptotics.Face

theorem gaussian_censored_atom (v : ℝ≥0) (hv : v ≠ 0) :
    ((gaussianReal 0 v).map (fun x : ℝ ↦ max 0 x)) {0} = 1 / 2 := by
  rw [Measure.map_apply (by fun_prop) (measurableSet_singleton _)]
  rw [show (fun x : ℝ ↦ max 0 x) ⁻¹' {0} = Iic 0 by
    ext x
    simp only [mem_preimage, mem_singleton_iff, mem_Iic]
    exact ⟨fun h ↦ h ▸ le_max_right 0 x, max_eq_left⟩]
  exact gaussian_half_nonpositive v hv

variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

/-- The face-normal projection in the canonical Gaussian experiment. -/
theorem gaussian_information_coordinate {S : Matrix (Fin d) (Fin d) ℝ}
    (hS : S.PosSemidef) (v : V) :
    HasLaw (fun x : V ↦ ⟪v, x⟫) (gaussianReal 0 ⟪v, op S v⟫.toNNReal)
      (multivariateGaussian (0 : V) S) := by
  let G := multivariateGaussian (0 : V) S
  let L := innerSL ℝ v
  have hmean : (∫ x, L x ∂G) = 0 := by
    change (∫ x : V, L (id x) ∂G) = 0
    rw [L.integral_comp_comm (φ := id) (μ := G) IsGaussian.integrable_id]
    rw [integral_id_multivariateGaussian']
    exact map_zero L
  have hvar : Var[fun x ↦ L x; G] = ⟪v, op S v⟫ := by
    change Var[fun x : V ↦ ⟪v, x⟫; G] = _
    rw [← covarianceBilin_self IsGaussian.memLp_two_id, covarianceBilin_multivariateGaussian hS,
      ← inner_toEuclideanCLM]
  refine ⟨L.continuous.measurable.aemeasurable, ?_⟩
  change G.map L = _
  rw [IsGaussian.map_eq_gaussianReal, hmean, hvar]

theorem gaussian_standardized_coordinate {S : Matrix (Fin d) (Fin d) ℝ}
    (hS : S.PosSemidef) {v : V} (hv : 0 < ⟪v, op S v⟫) :
    HasLaw (fun x : V ↦ ⟪v, x⟫ / Real.sqrt ⟪v, op S v⟫) (gaussianReal 0 1)
      (multivariateGaussian (0 : V) S) := by
  have h := gaussianReal_div_const (gaussian_information_coordinate hS v)
    (Real.sqrt ⟪v, op S v⟫)
  simp only [zero_div] at h
  convert h using 1
  congr 1
  apply NNReal.eq
  simp only [NNReal.coe_div, NNReal.coe_mk, NNReal.coe_one, Real.coe_toNNReal _ hv.le,
    Real.sq_sqrt hv.le]
  exact (div_self hv.ne').symm

end Asymptotics.Face

end
