module

public import Asymptotics.Families.GandhTailContrast

/-!
# Wald separation for Tukey g-and-h with a free exponent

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

namespace Asymptotics.GandhTail

noncomputable section


variable {p q : Param} {g z : ℝ}

variable {H : Hold}

def Upper (g : ℝ) (p : Param) (H : Hold) :=
  ∃ u : ℝ → ℝ, Integrable u (μ g p) ∧
    ∀ᵐ x ∂μ g p, ∀ q ∈ adm H, pdf g x q ≤ exp (u x)

theorem separates (hp : p ∈ D) (hH : IsClosed H) (hu : Upper g p H)
    {y : Box} (hne : y ≠ embed p) :
    ∃ (U : Set Box) (f : ℝ → ℝ), IsOpen U ∧ y ∈ U ∧ Measurable f ∧
      Integrable f (μ g p) ∧
      (∀ᵐ x ∂μ g p, ∀ q ∈ adm H ∩ embed ⁻¹' U, contrast g p x q ≤ f x) ∧
      (∫ x, f x ∂μ g p) < 0 := by
  let _ := prob hp g
  have hm : ∀ q ∈ adm H, Measurable (fun x ↦ contrast g p x q) :=
    fun _ hq ↦ (measurable_const.max (measurable_ratio g hp hq.1)).log
  have hc : ∀ x, ContinuousOn (contrast g p x) (adm H) := by
    intro x
    have hc' : ContinuousOn (ratio g p x) D := by
      unfold ratio
      by_cases h : 0 < pdf g x p
      · simp only [h,↓reduceIte]
        exact (cont g x).div_const _
      · simp only [h,↓reduceIte]
        exact continuousOn_const
    exact (((continuousOn_const (c := exp (-2))).sup hc').log
      (fun q _ ↦ (lt_max_of_lt_left (exp_pos _)).ne')).mono (fun _ h ↦ h.1)
  obtain ⟨u, hi, hb⟩ := hu
  let v x := max (-2) (u x - log (pdf g x p))
  have hui : Integrable v (μ g p) :=
    (integrable_const (-2:ℝ)).sup (hi.sub (entropy hp g))
  have hub : ∀ᵐ x ∂μ g p, ∀ q ∈ adm H, contrast g p x q ≤ v x := by
    filter_upwards [hb,pos_ae hp g] with x hx hx'
    intro q hq
    rw [contrast,ratio,ite_eq_left hx',log_le_iff_le_exp (lt_max_of_lt_left (exp_pos _))]
    refine max_le (exp_le_exp.mpr (le_max_left _ _)) ?_
    refine le_trans ?_ (exp_le_exp.mpr (le_max_right _ _))
    rw [exp_sub,exp_log hx']
    exact div_le_div_of_nonneg_right (hx q hq) hx'.le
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
      filter_upwards [hx,pos_ae hp g] with x h hh ε hε
      obtain ⟨U, hU, hx'⟩ := escape hH g hy (x := x)
        (fun he ↦ h (by rw [he, EReal.toReal_coe])) (log (pdf g x p) - 2)
      refine ⟨U,hU,fun q hq ↦ ?_⟩
      have ht : pdf g x q / pdf g x p ≤ exp (-2) := by
        rw [div_le_iff₀ hh]
        have hz := hx' q hq
        rw [sub_eq_neg_add,exp_add,exp_log hh] at hz
        exact hz
      rw [contrast,ratio,ite_eq_left hh,max_eq_left ht,log_exp]
      linarith
    · simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent_of_competitive (hp : p ∈ adm H) (hH : IsClosed H) (hu : Upper g p H)
    (s : IIDSample P (μ g p)) (m : EstimatorSequence Ω Param)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ adm H ∧
      0 ≤ ∑ i ∈ Finset.range n, contrast g p (s.obs i ω) (m.estimate n ω))})
      atTop (𝓝 0)) : Consistent P m.estimate p := by
  classical
  let _ := prob hp.1 g
  have he : (fun x ↦ contrast g p x p) = fun _ ↦ 0 := by
    funext x
    have hr : ratio g p x p = 1 := by
      unfold ratio
      split
      · exact div_self (by positivity)
      · rfl
    rw [contrast,hr,max_eq_right (exp_le_one_iff.mpr (by norm_num)),log_one]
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
    change meanGap s (contrast g p) p n ω q ≤ 0
    rw [meanGap, he]
    simp only [empiricalMean, Finset.sum_const_zero, mul_zero, zero_sub, neg_nonpos, smul_eq_mul]
    exact mul_nonneg (by positivity) hg.2

end
end Asymptotics.GandhTail
end
