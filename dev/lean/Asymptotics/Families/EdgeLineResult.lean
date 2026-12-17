module

public import Asymptotics.Families.EdgeLineWinner
public import Asymptotics.Families.EdgeLineSign
import Mathlib.MeasureTheory.Constructions.Polish.Basic

set_option linter.style.header false

/-! # Limiting report for one regular tangent direction

The edge winner and the regular step depend on independent noise.
An interior tangent is a line or the zero subspace. The lower
shape bound requires an inward ray. On the ray, the sign of the directional score
determines exact contact. A single high-probability window covers
all these quantities, uniformly in the comparison constant.

## Deviations

The edge winner must be measurable and almost surely unique. The
tangent direction is normalized to have unit shape component.
-/

@[expose] public section

open Filter Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.ThinEdge

noncomputable def lineResult (l : ℝ → ℝ) (v m : ℝ) (q : JointParam)
    (a : (ℕ → ℝ) → Option (ℝ × ℝ)) (J : Matrix (Fin 2) (Fin 2) ℝ) (p : FreeNoise) :
    FreeReport × ℝ :=
  let r := lineStep v m J q p.2 • q
  (((edgeJoin (clock p.1) (a p.1), edgeWidth (a p.1), r,
    if edgeWidth (a p.1) = 0 then 1 else 0), clock p.1 0,
    criterion l (clock p.1) (a p.1) + jointQuad J p.2 r),
    if v = m ∧ ⟪p.2, q⟫ ≤ 0 then 1 else 0)

variable {L : ℝ → ℝ → ℝ} {c v m : ℝ} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {q : JointParam} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem Family.lineResult_meas (h : Family L c v) (ha : Measurable a) (m : ℝ) (q : JointParam) :
    Measurable (lineResult (L v) v m q a J) := by
  have he := (h.freeResult_meas (J := J) ha).comp
    (show Measurable (fun p : FreeNoise ↦ (p.1, (0 : JointParam))) from
      measurable_fst.prodMk measurable_const)
  have hg : Measurable (fun p : FreeNoise ↦ criterion (L v) (clock p.1) (a p.1)) := by
    simpa [Function.comp_def, freeResult] using he.snd.snd
  have hr : Continuous (fun p : FreeNoise ↦ lineStep v m J q p.2 • q) :=
    ((continuous_lineStep v m J q).comp continuous_snd).smul continuous_const
  have hq : Continuous (fun p : FreeNoise ↦ jointQuad J p.2 (lineStep v m J q p.2 • q)) := by
    unfold jointQuad
    fun_prop
  have hs : MeasurableSet {p : FreeNoise | v = m ∧ ⟪p.2, q⟫ ≤ 0} := by
    rw [ofPred_and]
    exact (measurableSet_eq_fun measurable_const measurable_const).inter
      (measurableSet_le (measurable_snd.inner measurable_const) measurable_const)
  exact ((he.fst.fst.prodMk (he.fst.snd.fst.prodMk
    (hr.measurable.prodMk he.fst.snd.snd.snd))).prodMk
      (he.snd.fst.prodMk (hg.add hq.measurable))).prodMk
        (Measurable.ite hs measurable_const measurable_const)

theorem Family.line_result_window (h : Family L c v) (hJ : J.PosDef)
    (hq : q 1 = 1 ∨ (q = 0 ∧ v ≠ m))
    (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w)
    {ε : ℝ≥0∞} (hε : 0 < ε) :
    ∃ R₀ > (0 : ℝ), ∀ {R B δ : ℝ} (_ : R₀ ≤ R) (_ : R * (‖q‖ + 1) ≤ B)
      (hd : 0 < δ) (_ : δ ≤ R₀⁻¹) (hb : 0 < B) (C : ℝ),
      freeLaw J {p | ¬ ∀ t : BoundTrial B δ × unitInterval,
        let w := freeArrival h J hb hd (clock p.1) p.2
        LineGood v m q R C 0 w t.1 t.2 →
          (freeReport (w, t.1), t.2.val) = lineResult (L v) v m q a J p} ≤ ε := by
  have hm : Measurable (fun z ↦ lineStep v m J q z • q) :=
    ((continuous_lineStep v m J q).smul continuous_const).measurable
  obtain ⟨k, hk, hcover⟩ := h.edge_window J ha hw hm hε
  refine ⟨k, hk, ?_⟩
  intro R B δ hR hB hd hd' hb C
  have hle : R ≤ B := (le_mul_of_one_le_right (hk.le.trans hR)
    (le_add_of_nonneg_left (norm_nonneg q))).trans hB
  have hf : QuasiMeasurePreserving Prod.fst (freeLaw J) spacingLaw :=
    Measure.quasiMeasurePreserving_fst
  have hne : ∀ᵐ p ∂freeLaw J, v = m → ⟪p.2, q⟫ ≠ 0 := by
    rcases hq with hq | ⟨_, hne⟩
    · exact (line_sign_law hJ hq).1.mono fun _ hh _ ↦ hh
    · exact ae_of_all _ fun _ he ↦ (hne he).elim
  refine le_trans (measure_mono_ae ?_) (hcover hR hd')
  filter_upwards [hf.ae clock_arrivals.order, hf.ae spacings_pos, hf.ae hw,
    hne] with p ho hp hwin hn
  intro hbad hgood
  obtain ⟨hc, hD, ha', hA, hr⟩ := hgood
  have hpos : 0 < clock p.1 0 := by simpa [clock] using hp 0
  have hstep : |lineStep v m J q p.2| ≤ R := by
    rcases hq with hq | ⟨rfl, hne'⟩
    case inr => simpa [lineStep, hne'] using hk.le.trans hR
    simpa only [PiLp.smul_apply, smul_eq_mul, hq, mul_one, Real.norm_eq_abs] using
      (PiLp.norm_apply_le (lineStep v m J q p.2 • q) 1).trans hr
  exact hbad (lineArrival_report h hJ hq hb hd ho.1 ho.2 hpos (hc.trans hle) p.2 hwin.1
    hwin.2 (hD.trans hle) ha' (hA.trans hle) hstep hn C)
end Asymptotics.ThinEdge
