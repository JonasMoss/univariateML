module

public import Asymptotics.Families.EdgeBoundWinner
public import Asymptotics.Families.EdgeBoundSign
import Mathlib.MeasureTheory.Constructions.Polish.Basic

set_option linter.style.header false

/-! # The two contact decisions on the limit window

The Poisson winner determines the width decision. Independently the
sign of the unrestricted shape step determines the shape decision.
Outside an arbitrarily small exceptional set, every trial satisfying
the closed comparisons must give this report, for any finite curvature
constant.

## Deviations

The true shape is on the lower bound and the shape increment is
nonnegative. The report includes the two regular coordinates and the
maximized gain in the oriented chart.
-/

@[expose] public section

open Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.ThinEdge

noncomputable def boundResult (l : ℝ → ℝ) (a : (ℕ → ℝ) → Option (ℝ × ℝ))
    (J : Matrix (Fin 2) (Fin 2) ℝ) (p : FreeNoise) : FreeReport × ℝ :=
  (((edgeJoin (clock p.1) (a p.1), edgeWidth (a p.1), boundOpt J p.2,
    if edgeWidth (a p.1) = 0 then 1 else 0), clock p.1 0,
    criterion l (clock p.1) (a p.1) + jointQuad J p.2 (boundOpt J p.2)),
    if freeOpt J p.2 1 ≤ 0 then 1 else 0)

variable {L : ℝ → ℝ → ℝ} {c v : ℝ} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem Family.boundResult_meas (h : Family L c v) (ha : Measurable a) :
    Measurable (boundResult (L v) a J) := by
  have he := (h.freeResult_meas (J := J) ha).comp
    (show Measurable (fun p : FreeNoise ↦ (p.1, (0 : JointParam))) from
      measurable_fst.prodMk measurable_const)
  have hg : Measurable (fun p : FreeNoise ↦ criterion (L v) (clock p.1) (a p.1)) := by
    simpa [Function.comp_def, freeResult] using he.snd.snd
  have hr : Measurable (fun p : FreeNoise ↦ boundOpt J p.2) :=
    (continuous_boundOpt J).measurable.comp measurable_snd
  have hq : Continuous (fun p : FreeNoise ↦ jointQuad J p.2 (boundOpt J p.2)) := by
    have := continuous_boundOpt J
    unfold jointQuad
    fun_prop
  have hs : Measurable (fun p : FreeNoise ↦ freeOpt J p.2 1) := by
    unfold freeOpt
    fun_prop
  exact ((he.fst.fst.prodMk (he.fst.snd.fst.prodMk (hr.prodMk he.fst.snd.snd.snd))).prodMk
    (he.snd.fst.prodMk (hg.add hq.measurable))).prodMk
      (Measurable.ite (measurableSet_le hs measurable_const) measurable_const measurable_const)

theorem Family.bound_result_window (h : Family L c v) (hJ : J.PosDef) (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w)
    (hne : ∀ᵐ p ∂freeLaw J, freeOpt J p.2 1 ≠ 0)
    {ε : ℝ≥0∞} (hε : 0 < ε) :
    ∃ B₀ > (0 : ℝ), ∀ {B δ : ℝ} (_ : B₀ ≤ B) (hd : 0 < δ) (_ : δ ≤ B₀⁻¹)
      (hb : 0 < B) (C : ℝ), freeLaw J {p | ¬ ∀ t : BoundTrial B δ × unitInterval,
        let q := freeArrival h J hb hd (clock p.1) p.2
        BoundGood C q t.1 t.2 → (freeReport (q, t.1), t.2.val) = boundResult (L v) a J p} ≤ ε := by
  obtain ⟨k, hk, hcover⟩ := h.edge_window J ha hw (continuous_boundOpt J).measurable hε
  refine ⟨k, hk, ?_⟩
  intro B δ hB hd hd' hb C
  have hf : QuasiMeasurePreserving Prod.fst (freeLaw J) spacingLaw :=
    Measure.quasiMeasurePreserving_fst
  refine le_trans (measure_mono_ae ?_) (hcover hB hd')
  filter_upwards [hf.ae clock_arrivals.order, hf.ae spacings_pos, hf.ae hw, hne]
    with p ho hp hwin hn
  intro hbad hgood
  obtain ⟨hc, hD, ha', hA, hr⟩ := hgood
  have hpos : 0 < clock p.1 0 := by simpa [clock] using hp 0
  exact hbad (boundArrival_report h hJ hb hd ho.1 ho.2 hpos hc p.2 hwin.1 hwin.2 hD ha' hA hr hn C)

end Asymptotics.ThinEdge
