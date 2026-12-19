module

public import Asymptotics.Families.GB2EdgeRefresh
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-! # Reducing an almost sure GB2 claim to sections in three arrivals

Fix the fourth cumulative spacing and vary the preceding three. Fubini
and successive translations turn a null exception in each such section
into a null exception in four independent spacings. Splitting one
spacing at a time transfers this back to the full path law.

## Deviations

The event must be measurable. Sections may include unordered marks and
negative spacings, so claims restricted to positive paths should be
expressed as implications on that domain.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge

def splice (x : Path) (z : ℝ) (y : ℝ × ℝ × ℝ) : Path :=
  Function.update (Function.update (Function.update (Function.update x 1 y.1)
    2 (y.2.1 - y.1)) 3 (y.2.2 - y.2.1)) 4 (z - y.2.2)

private def after (j : ℕ) (P : Path → Prop) (x : Path) : Prop :=
  ∀ᵐ t : ℝ, P (Function.update x j t)

private theorem measurable_section {X : Type*} [MeasurableSpace X] (μ : Measure ℝ) [SFinite μ]
    {f : X × ℝ → Path} (hf : Measurable f) {P : Path → Prop} (hm : MeasurableSet {x | P x}) :
    MeasurableSet {x : X | ∀ᵐ t ∂μ, P (f (x,t))} := by
  simp only [ae_iff]
  exact measurableSet_eq_fun (measurable_measure_prodMk_left (ν := μ) (hm.preimage hf).compl)
    measurable_const

private theorem after_measurable {P : Path → Prop} (hm : MeasurableSet {x | P x}) (j : ℕ) :
    MeasurableSet {x | after j P x} :=
  measurable_section volume (f := fun z : Path × ℝ ↦ Function.update z.1 j z.2)
    measurable_update' hm

private theorem of_after {P : Path → Prop} (hm : MeasurableSet {x | P x}) (j : ℕ)
    (hh : ∀ᵐ x ∂stdExpSpace, after j P x) : ∀ᵐ x ∂stdExpSpace, P x := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hr := others_measurable j
  have hu := (restore_continuous j).measurable
  have h : ∀ᵐ s ∂(stdExpSpace.map (others j)).prod (expMeasure 1), P (restore j s) := by
    apply (Measure.ae_prod_iff_ae_ae (hm.preimage hu)).mpr
    apply (ae_map_iff hr.aemeasurable (measurable_section (expMeasure 1) hu hm)).mpr
    filter_upwards [hh] with x hx
    have hac : expMeasure 1 ≪ (volume : Measure ℝ) := withDensity_absolutelyContinuous _ _
    simp only [restore_update]
    exact hac.ae_le hx
  rw [← spacing_split] at h
  have he := hr.prodMk (measurable_pi_apply j)
  simpa only [restore_update,Function.update_eq_self] using ae_of_ae_map he.aemeasurable h

private theorem translate {Q : ℝ → Prop} (h : ∀ᵐ t : ℝ, Q t) (s : ℝ) :
    ∀ᵐ t : ℝ, Q (t + s) :=
  (measurePreserving_add_right (volume : Measure ℝ) s).quasiMeasurePreserving.ae h

theorem ae_of_sections {P : Path → Prop} (hm : MeasurableSet {x | P x})
    (hh : ∀ᵐ x ∂stdExpSpace, ∀ z : ℝ, ∀ᵐ y : ℝ × ℝ × ℝ, P (splice x z y)) :
    ∀ᵐ x ∂stdExpSpace, P x := by
  have h₄ := after_measurable hm 4
  have h₃ := after_measurable h₄ 3
  have h₂ := after_measurable h₃ 2
  apply of_after hm 4
  apply of_after h₄ 3
  apply of_after h₃ 2
  apply of_after h₂ 1
  filter_upwards [hh] with x hx
  have hs : Measurable (fun w : ℝ × (ℝ × ℝ × ℝ) ↦ splice x w.1 w.2) := by
    unfold splice
    fun_prop
  have h : ∀ᵐ y : ℝ × ℝ × ℝ, ∀ᵐ z : ℝ, P (splice x z y) :=
    (Measure.ae_ae_comm (p := fun z y ↦ P (splice x z y)) (hm.preimage hs)).mp
      (ae_of_all _ hx)
  have h' := Measure.ae_ae_of_ae_prod h
  filter_upwards [h'] with a ha
  have hb := translate (Measure.ae_ae_of_ae_prod ha) a
  filter_upwards [hb] with b hb'
  filter_upwards [translate hb' (b+a)] with c hc
  simpa only [after,splice,add_sub_cancel_right] using translate hc (c+(b+a))

end Asymptotics.GB2Edge
end
