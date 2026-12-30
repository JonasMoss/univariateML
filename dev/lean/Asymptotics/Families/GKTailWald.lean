module

public import Asymptotics.Families.GKTailProper

set_option linter.style.header false

/-!
# Wald separation for g-and-k with a free exponent

The interior separation uses a normalized likelihood ratio and
identifiability. At an exterior point every observation except the
limiting median eventually has arbitrarily small log density.
An integrable upper bound permits a common finite neighborhood cover.

## Deviations

This module isolates the upper-envelope hypothesis. It concerns exact
maximizers, or competitors at least as good as truth, on closed restrictions
of median and scale inside the positive-scale model.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GKTail

noncomputable section


variable {p q : Param} {g z : ℝ}

variable {H : Hold}

def Upper (g : ℝ) (p : Param) (H : Hold) :=
  ∃ u : ℝ → ℝ, Integrable u (μ g p) ∧
    ∀ᵐ x ∂μ g p, ∀ q ∈ adm H, L g x q ≤ u x

def contrast (g : ℝ) (p : Param) (x : ℝ) (q : Param) := L g x q - L g x p

private theorem strict_floor (g : ℝ) (hp : p ∈ D) (hq : q ∈ D) (hn : q ≠ p) :
    ∃ f : ℝ → ℝ, Measurable f ∧ Integrable f (μ g p) ∧
      (∀ x, contrast g p x q ≤ f x) ∧ (∫ x, f x ∂μ g p) < 0 := by
  let _ := prob hp g
  let d (x : ℝ) := L g x q - L g x p
  let gap (x : ℝ) := min 1 (exp (d x) - 1 - d x)
  have hd : Measurable d := (L_cont hq g).measurable.sub (L_cont hp g).measurable
  have hm : Measurable gap := measurable_const.min ((hd.exp.sub_const 1).sub hd)
  have hn0 (x) : 0 ≤ gap x := le_min zero_le_one (by linarith [add_one_le_exp (d x)])
  have hi : Integrable gap (μ g p) := by
    refine (integrable_const (μ := μ g p) (1:ℝ)).mono' hm.aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hn0 x)]; exact min_le_left _ _
  have hpos : 0 < ∫ x, gap x ∂μ g p := by
    rw [integral_pos_iff_support_of_nonneg hn0 hi]
    by_contra! hzero
    apply hn
    apply identifiable (g := g) hp hq
    have he : ∀ᵐ x ∂μ g p, gap x = 0 := ae_iff.mpr (nonpos_iff_eq_zero.mp hzero)
    filter_upwards [he] with x hx
    by_contra hne
    have hd' := add_one_lt_exp (show d x ≠ 0 from sub_ne_zero.mpr hne)
    exact (lt_min zero_lt_one (show 0 < exp (d x) - 1 - d x by linarith)).ne hx.symm
  have he : (∫ x, exp (d x) ∂μ g p) = 1 := ratio hp hq g
  have hei : Integrable (fun x ↦ exp (d x)) (μ g p) := by
    by_contra hu
    exact zero_ne_one ((integral_undef hu).symm.trans he)
  have hj : Integrable (fun x ↦ exp (d x) - 1) (μ g p) := hei.sub (integrable_const (1:ℝ))
  refine ⟨fun x ↦ exp (d x) - 1 - gap x, (hd.exp.sub_const _).sub hm, hj.sub hi, ?_, ?_⟩
  · intro x
    change d x ≤ exp (d x) - 1 - gap x
    have hg : gap x ≤ exp (d x) - 1 - d x := min_le_right _ _
    linarith
  · rw [integral_sub hj hi, integral_sub hei (integrable_const _), he,
      integral_const, probReal_univ, one_smul]
    linarith

theorem separates (hp : p ∈ D) (hH : IsClosed H) (hu : Upper g p H)
    {y : Box} (hne : y ≠ embed p) :
    ∃ (U : Set Box) (f : ℝ → ℝ), IsOpen U ∧ y ∈ U ∧ Measurable f ∧
      Integrable f (μ g p) ∧
      (∀ᵐ x ∂μ g p, ∀ q ∈ adm H ∩ embed ⁻¹' U, contrast g p x q ≤ f x) ∧
      (∫ x, f x ∂μ g p) < 0 := by
  let _ := prob hp g
  have hm : ∀ q ∈ adm H, Measurable (fun x ↦ contrast g p x q) :=
    fun _ hq ↦ (L_cont hq.1 g).measurable.sub (L_cont hp g).measurable
  have hc : ∀ x, ContinuousOn (contrast g p x) (adm H) :=
    fun x ↦ ((continuous_L g x).mono (show adm H ⊆ D from fun _ h ↦ h.1)).sub continuousOn_const
  obtain ⟨u, hi, hb⟩ := hu
  have hui : Integrable (fun x ↦ u x - L g x p) (μ g p) := hi.sub (entropy hp g)
  have hub : ∀ᵐ x ∂μ g p, ∀ q ∈ adm H, contrast g p x q ≤ u x - L g x p := by
    filter_upwards [hb] with x hx
    exact fun q hq ↦ sub_le_sub (hx q hq) le_rfl
  by_cases hy : y ∈ embed '' adm H
  · obtain ⟨q, hq, rfl⟩ := hy
    obtain ⟨f, hf, hfi, hb', hg⟩ := strict_floor g hp hq.1
      (fun he ↦ hne (congrArg embed he))
    apply exists_integrable_neighborhood_envelope hm hc hf hfi hui hub _ hg
    refine ae_of_all _ fun x ε hε ↦ ?_
    have hw := (hc x q hq).eventually (gt_mem_nhds
      (show contrast g p x q < f x + ε by linarith [hb' x]))
    obtain ⟨W, hW, hw'⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hw
    refine ⟨embed '' W, embedding.image_mem_nhds.mpr hW, ?_⟩
    rintro a ⟨ha, b, hb'', he⟩
    have : a ∈ W := embedding.injective he ▸ hb''
    exact le_of_lt (hw' ⟨this, ha⟩)
  · apply exists_integrable_neighborhood_envelope (floor := fun _ ↦ (-1:ℝ))
      hm hc measurable_const (integrable_const _) hui hub
    · have hx : ∀ᵐ x ∂μ g p, x ≠ y.1.1.toReal := by
        simpa [ae_iff] using atomless hp g y.1.1.toReal
      filter_upwards [hx] with x h ε hε
      obtain ⟨U, hU, hx'⟩ := escape hH g hy (x := x)
        (fun he ↦ h (by rw [he, EReal.toReal_coe])) (L g x p - 1)
      exact ⟨U, hU, fun q hq ↦ by unfold contrast; linarith [hx' q hq]⟩
    · simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent_of_competitive (hp : p ∈ adm H) (hH : IsClosed H) (hu : Upper g p H)
    (s : IIDSample P (μ g p)) (m : EstimatorSequence Ω Param)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ adm H ∧
      sampleLogLikelihood s (L g) n ω p ≤ sampleLogLikelihood s (L g) n ω (m.estimate n ω))})
      atTop (𝓝 0)) : Consistent P m.estimate p := by
  classical
  let _ := prob hp.1 g
  have he : (fun x ↦ contrast g p x p) = fun _ ↦ 0 := by funext x; simp [contrast]
  refine consistent_of_excludes (domain := adm H) (K := adm H) (δ := 0)
    (C := meanGap s (contrast g p) p) m id id
    (slack := fun _ _ ↦ 0) ?_ ?_ ?_ ?_
  · refine ⟨fun _ ↦ univ, ?_, ?_⟩ <;> simp
  · intro ε hε
    obtain ⟨U, hU, hu'⟩ := embedding.isEmbedding.isInducing.isOpen_iff.mp
      (Metric.isOpen_ball (x := p) (ε := ε))
    have ht : embed p ∈ U := by
      change p ∈ embed ⁻¹' U
      rw [hu']
      exact Metric.mem_ball_self hε
    have sep (z : (Uᶜ : Set Box)) := separates hp.1 hH hu (y := z) (fun e ↦ z.prop (e ▸ ht))
    choose W f hw hz hm hi hb hg using sep
    obtain ⟨F, hF⟩ := hU.isClosed_compl.isCompact.elim_finite_subcover W hw
      (fun z h ↦ mem_iUnion.mpr ⟨⟨z, h⟩, hz _⟩)
    obtain ⟨δ, hδ, hE⟩ := excludes_finite (P := P) (C := meanGap s (contrast g p) p)
      F (fun i ↦ adm H ∩ embed ⁻¹' W i) (fun i _ ↦
        excludes_of_envelope s (by rw [he]; exact measurable_const)
          (by rw [he]; exact integrable_const _) (hm i) (hi i) (hb i)
          (by rw [he, integral_zero]; exact hg i))
    apply hE.mono _ hδ.le
    rintro q ⟨hq, hq'⟩
    have hn : embed q ∈ Uᶜ := by
      change q ∉ embed ⁻¹' U
      rw [hu', Metric.mem_ball]
      exact not_lt.mpr hq'
    obtain ⟨i, hi⟩ := mem_iUnion.mp (hF hn)
    obtain ⟨hf, he'⟩ := mem_iUnion.mp hi
    exact mem_iUnion.mpr ⟨i, mem_iUnion.mpr ⟨hf, hq, he'⟩⟩
  · simp
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hbad hg
    apply hbad
    refine ⟨hg.1, rfl, ?_⟩
    let q := m.estimate n ω
    have hw : sampleLogLikelihood s (L g) n ω p ≤ sampleLogLikelihood s (L g) n ω q := hg.2
    change meanGap s (contrast g p) p n ω q ≤ 0
    rw [meanGap, he]
    simp only [empiricalMean, Finset.sum_const_zero, mul_zero, zero_sub, neg_nonpos, smul_eq_mul]
    apply mul_nonneg (by positivity)
    unfold contrast
    rw [Finset.sum_sub_distrib]
    exact sub_nonneg.mpr hw

end
end Asymptotics.GKTail
end
