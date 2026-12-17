module

public import Asymptotics.Families.EdgeBothLift

set_option linter.style.header false

/-! # Recovery at rate n under both moment constraints

When no regular coordinate remains, only the edge noise contributes.
The derivative of the moment chart gives the joint displacement of log
broad width and shape.

## Deviations

The result assumes the interior edge comparison and an approximation
in probability for the scaled regular displacement.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem BothChart.window (hg : BothChart v S G) (hc : 0 < c) (hv : m < v) :
    ∃ e : ℕ → ℝ, Tendsto e atTop (𝓝 0) ∧ WindowLifts v c m S 0 e := by
  obtain ⟨e, he, hl⟩ := hg.lifts hc
  refine ⟨e, he, ?_⟩
  intro B hB
  filter_upwards [hl B hB] with n hn d a hd ha hb u _
  obtain ⟨⟨w, hs, hw⟩, ht⟩ := hn d a hd ha hb
  simp only [smul_zero, dist_zero_right]
  exact ⟨⟨w, hs, fun h ↦ (hv.ne' h).elim, hw⟩, fun t h h' _ ↦ ht t h h'⟩

abbrev BothReport := (ℝ × ℝ × ℝ × ℝ) × ℝ × JointParam

noncomputable def bothSample (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ)
    (φ : ℝ → ℝ → ℝ) (v c : ℝ) (D A : ℕ → Ω → ℝ) (r : ℕ → Ω → JointParam)
    (n : ℕ) (ω : Ω) : BothReport :=
  (edgeData s c D A n ω,
    freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω),
    (n : ℝ) • (jointTrial v n (r n ω) - (jointPoint v).truth))

noncomputable def bothResult (l : ℝ → ℝ) (c : ℝ) (G : ℝ × ℝ → JointParam)
    (a : (ℕ → ℝ) → Option (ℝ × ℝ)) (w : ℕ → ℝ) : BothReport :=
  (edgeOnly a w, criterion l (clock w) (a w),
    fderiv ℝ G (0, 0) ((edgeOnly a w).1 / c, (edgeOnly a w).2.1))

theorem both_transfer {s : IIDSample P ν} (h : Family L c v) (ha : Measurable a)
    (hf : LineFit s L N φ v c m S D A r)
    (ht : TendstoInDistribution (lineSample s L N φ v c m D A r) atTop
      (lineResult (L v) v m 0 a J) (fun _ ↦ P) (freeLaw J))
    (hd : TendstoInMeasure P (fun (n : ℕ) ω ↦ (n : ℝ) • (jointTrial v n (r n ω) -
      (jointPoint v).truth) - fderiv ℝ G (0, 0) (D n ω / c, A n ω)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (bothSample s L N φ v c D A r) atTop
      (bothResult (L v) c G a) (fun _ ↦ P) spacingLaw := by
  let g : (FreeReport × ℝ) × JointParam → BothReport := fun z ↦
    let p := z.1.1
    ((p.1.1, p.1.2.1, p.1.2.2.2, p.2.1), p.2.2,
      z.2 + fderiv ℝ G (0, 0) (p.1.1 / c, p.1.2.1))
  have hg : Continuous g := by unfold g; fun_prop
  have hh := ht.continuous_comp_prodMk_of_tendstoInMeasure_const hg hd (by
    intro n
    have hD := (hf.meas n).fst
    have hA := (hf.meas n).snd.fst
    have hr := (hf.meas n).snd.snd
    unfold jointTrial
    fun_prop)
  have hx : TendstoInDistribution (bothSample s L N φ v c D A r) atTop
      (bothResult (L v) c G a ∘ Prod.fst) (fun _ ↦ P) (freeLaw J) := by
    simp only [g, lineSample,
      freeSample, lineResult, smul_zero, jointQuad, inner_zero_right, map_zero, zero_div,
      sub_zero, add_zero, sub_add_cancel, zero_add] at hh
    exact hh
  have hm : Measurable (bothResult (L v) c G a) := by
    have hp := (h.lineResult_meas (J := J) ha m 0).comp
      (show Measurable (fun w : ℕ → ℝ ↦ (w, (0 : JointParam))) from
        measurable_id.prodMk measurable_const)
    have hu := hg.measurable.comp (hp.prodMk (measurable_const (a := (0 : JointParam))))
    simp only [g, Function.comp_def, lineResult, smul_zero,
      jointQuad, inner_zero_right, map_zero, zero_div, sub_zero, add_zero, zero_add] at hu
    exact hu
  refine ⟨hx.forall_aemeasurable, hm.aemeasurable, ?_⟩
  convert hx.tendsto using 1
  apply congrArg
  apply Subtype.ext
  change spacingLaw.map _ = (freeLaw J).map (bothResult (L v) c G a ∘ Prod.fst)
  rw [freeLaw, ← Measure.map_map hm measurable_fst, Measure.map_fst_prod, measure_univ, one_smul]

end Asymptotics.ThinEdge
