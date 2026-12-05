module

public import Asymptotics.Families.SgedFixedShapeConsistency
public import Asymptotics.Families.SgedFixedSkewCuspReported
import Mathlib.Analysis.Calculus.ContDiff.WithLp

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedRegular

def positiveFixedDomain (v : ℝ) : Set V := {p | 0<p 1 ∧ 0<p 2 ∧ 0<p 3 ∧ p 2=v}

theorem report_chart_positive {p : V} (hσ : 0<p 1) (hv : 0<p 2) (hξ : 0<p 3) : report (chart p) = p := by
  have hw := fraction_mem hξ
  have hF := sdFactor_pos hv hw
  let B := p 1/sdFactor (p 2) (fraction (p 3))
  have hB : 0 < B := div_pos hσ hF
  have hL : (chart p).2.2.1 = B*fraction (p 3) := rfl
  have hR : (chart p).2.2.2 = B*(1-fraction (p 3)) := rfl
  have hW : SgedKernel.width (chart p) = B := chart_width
  have hw' : (chart p).2.2.1/SgedKernel.width (chart p) = fraction (p 3) := by
    rw [hL,hW]
    field_simp [hB.ne']
  ext i
  fin_cases i
  · change (chart p).2.1+halfMoment (chart p).1*((chart p).2.2.2-(chart p).2.2.1) = p 0
    unfold chart
    ring
  · change SgedKernel.width (chart p)*sdFactor (chart p).1
      ((chart p).2.2.1/SgedKernel.width (chart p)) = p 1
    rw [hw',hW]
    change B*sdFactor (p 2) (fraction (p 3)) = p 1
    dsimp [B]
    field_simp [hF.ne']
  · rfl
  · change sqrt ((chart p).2.2.2/(chart p).2.2.1) = p 3
    rw [hR,hL,mul_div_mul_left _ _ hB.ne']
    have he : (1-fraction (p 3))/fraction (p 3) = (p 3)^2 := by
      unfold fraction
      field_simp
      ring
    rw [he,sqrt_sq hξ.le]

theorem report_contDiffAt_positive {q : SgedKernel.Parameter} (hq : q ∈ SgedSubunit.domain) :
    ContDiffAt ℝ 2 report q := by
  have hv : 0 < q.1 := hq.1
  have hB := SgedSubunit.width_pos hq
  have hw : q.2.2.1/SgedKernel.width q ∈ Ioo 0 1 :=
    ⟨div_pos hq.2.1 hB,(div_lt_one hB).mpr (by unfold SgedKernel.width; linarith [hq.2.2])⟩
  have h0 : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ p.1) q := contDiffAt_fst
  have h1 : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ p.2.1) q := contDiffAt_snd.fst
  have h2 : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ p.2.2.1) q := contDiffAt_snd.snd.fst
  have h3 : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ p.2.2.2) q := contDiffAt_snd.snd.snd
  have hb : ContDiffAt ℝ 2 SgedKernel.width q := h2.add h3
  have hw' := h2.div hb hB.ne'
  have hF : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ sdFactor p.1 (p.2.2.1/SgedKernel.width p)) q :=
    (factor_contDiff hv hw).comp q (g := fun u : ℝ × ℝ ↦ sdFactor u.1 u.2) (f := fun u : SgedKernel.Parameter ↦ (u.1,u.2.2.1/SgedKernel.width u)) (h0.prodMk hw')
  have hm : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ halfMoment p.1) q :=
    (moment_contDiff hv).1.comp q h0
  apply contDiffAt_piLp' 2
  intro i
  fin_cases i
  · exact h1.add (hm.mul (h3.sub h2))
  · exact hb.mul hF
  · exact h0
  · exact (h3.div h2 hq.2.1.ne').sqrt (div_pos hq.2.2 hq.2.1).ne'

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem fixed_shape_consistent_gap {p : V} (hp : p ∈ positiveFixedDomain (p 2))
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ positiveFixedDomain (p 2) ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  let u : EstimatorSequence Ω SgedKernel.Parameter :=
    ⟨fun n w ↦ chart (m.estimate n w),fun n ↦ chart_measurable.comp (m.measurable_estimate n)⟩
  have hc : Consistent P u.estimate (chart p) := by
    apply SgedSubunit.fixed_consistent_near (chart_mem_positive hp.1 hp.2.1 hp.2.2.1) sample u hs
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw h
    exact hw ⟨⟨chart_mem_positive h.1.1 h.1.2.1 h.1.2.2.1,h.1.2.2.2⟩,h.2⟩
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  obtain ⟨δ,hδ,hδe⟩ := Metric.continuousAt_iff.mp
    ((report_contDiffAt_positive (chart_mem_positive hp.1 hp.2.1 hp.2.2.1)).continuousAt) ε hε
  let B (n : ℕ) : Set Ω := {w | ¬(m.estimate n w ∈ positiveFixedDomain (p 2) ∧
    meanGap sample logDensity p n w (m.estimate n w) ≤ slack n w)}
  have ht : Tendsto (fun n ↦ P ({w | δ ≤ dist (u.estimate n w) (chart p)} ∪ B n)) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa [B] using (hc δ hδ).add hfit) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_union_le _ _)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hω
  by_contra h
  simp only [mem_union,mem_ofPred_eq,not_or,not_le] at h
  have hm : m.estimate n ω ∈ positiveFixedDomain (p 2) := (not_not.mp h.2).1
  have h' := hδe h.1
  change dist (report (chart (m.estimate n ω))) (report (chart p)) < ε at h'
  rw [report_chart_positive hm.1 hm.2.1 hm.2.2.1,report_chart_positive hp.1 hp.2.1 hp.2.2.1] at h'
  exact not_lt_of_ge hω h'


/-- Any held slice containing the truth inherits consistency without
the need to prove closedness of that slice in the kernel chart. -/
theorem fixed_shape_held_consistent {p : V} (hp : p ∈ positiveFixedDomain (p 2))
    {D : Set V} (hD : D ⊆ positiveFixedDomain (p 2)) (hpD : p∈D)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity D m) : Consistent P m.estimate p := by
  apply fixed_shape_consistent_gap hp sample m (slack := fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [not_le.mpr hε]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hfit
    apply hbad
    refine ⟨hD hfit.1,?_⟩
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left (hfit.2 hpD) (by positivity)

end Asymptotics.SgedRegular
end
