module

public import Asymptotics.Families.EdgeInteriorWinner
import Mathlib.MeasureTheory.Constructions.Polish.Basic

set_option linter.style.header false

/-! # Capturing the free-shape limit report

The arrival sequence determines the edge winner and the first depth.
An independent normal vector determines the regular optimum and the
extra gain. A bound on the reciprocal of the winning width captures
every positive winner while allowing a hard contact of width zero.

## Deviations

The report requires a measurable choice of an almost surely unique
edge winner. The regular optimum is unconstrained.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Topology Set RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.ThinEdge

abbrev FreeNoise := (ℕ → ℝ) × JointParam

noncomputable def freeLaw (J : Matrix (Fin 2) (Fin 2) ℝ) : Measure FreeNoise :=
  spacingLaw.prod (multivariateGaussian 0 J)

instance freeLaw_probability (J : Matrix (Fin 2) (Fin 2) ℝ) :
    IsProbabilityMeasure (freeLaw J) := by unfold freeLaw; infer_instance

noncomputable def freeResult (l : ℝ → ℝ) (a : (ℕ → ℝ) → Option (ℝ × ℝ))
    (J : Matrix (Fin 2) (Fin 2) ℝ) (p : FreeNoise) : FreeReport :=
  ((edgeJoin (clock p.1) (a p.1), edgeWidth (a p.1), freeOpt J p.2,
    if edgeWidth (a p.1) = 0 then 1 else 0), clock p.1 0,
    criterion l (clock p.1) (a p.1) + ⟪p.2, freeOpt J p.2⟫ / 2)

variable {L : ℝ → ℝ → ℝ} {c v : ℝ} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem Family.freeResult_meas (h : Family L c v) (ha : Measurable a) :
    Measurable (freeResult (L v) a J) := by
  let E := EuclideanSpace ℝ (Fin 1)
  have he := (h.fullResult_meas (edgeResult_meas ha 1)).comp
    (show Measurable (fun p : FreeNoise ↦ (p.1, (0 : E))) from
      measurable_fst.prodMk measurable_const)
  have hg : Measurable (fun p : FreeNoise ↦ criterion (L v) (clock p.1) (a p.1)) := by
    simpa [Function.comp_def, fullResult, E] using he.snd.snd
  have hr : Measurable (fun p : FreeNoise ↦ freeOpt J p.2) :=
    (Matrix.toEuclideanCLM (𝕜 := ℝ) J⁻¹).continuous.measurable.comp measurable_snd
  exact (he.fst.fst.prodMk (he.fst.snd.fst.prodMk (hr.prodMk he.fst.snd.snd.snd))).prodMk
    (he.snd.fst.prodMk (hg.add ((measurable_snd.inner hr).div_const _)))

/-- A single window covers the winner, first depth and any measurable
regular solution, including a projection onto a constraint. -/
theorem Family.edge_window (h : Family L c v) (J : Matrix (Fin 2) (Fin 2) ℝ)
    (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w)
    {r : JointParam → JointParam} (hrm : Measurable r)
    {ε : ℝ≥0∞} (hε : 0 < ε) :
    ∃ B₀ > (0 : ℝ), ∀ {B δ : ℝ}, B₀ ≤ B → δ ≤ B₀⁻¹ →
      freeLaw J {p | ¬ (clock p.1 0 ≤ B ∧ |edgeJoin (clock p.1) (a p.1)| ≤ B ∧
        (edgeWidth (a p.1) = 0 ∨ δ ≤ edgeWidth (a p.1)) ∧ edgeWidth (a p.1) ≤ B ∧
        ‖r p.2‖ ≤ B)} ≤ ε := by
  let F := freeResult (L v) a J
  let S (n : ℕ) := {p : FreeNoise | (F p).2.1 ≤ n ∧ |(F p).1.1| ≤ n ∧
    (F p).1.2.1 ≤ n ∧ (F p).1.2.1⁻¹ ≤ n ∧ ‖r p.2‖ ≤ n}
  have hm : Measurable F := h.freeResult_meas ha
  have ht : Tendsto (fun n ↦ freeLaw J (S n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_measure_compl_of_ae_eventually
    · intro n
      exact (measurableSet_le hm.snd.fst measurable_const).inter
        ((measurableSet_le hm.fst.fst.norm measurable_const).inter
          ((measurableSet_le hm.fst.snd.fst measurable_const).inter
            ((measurableSet_le hm.fst.snd.fst.inv measurable_const).inter
              (measurableSet_le (hrm.comp measurable_snd).norm measurable_const))))
    · filter_upwards with p
      have hu (x : ℝ) : ∀ᶠ n : ℕ in atTop, x ≤ n :=
        tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop x)
      exact (hu _).and ((hu _).and ((hu _).and ((hu _).and (hu _))))
  obtain ⟨k, hk, hk'⟩ := ((ht.eventually (gt_mem_nhds hε)).and (eventually_gt_atTop 0)).exists
  have hk₀ : 0 < (k : ℝ) := by positivity
  refine ⟨k, hk₀, ?_⟩
  intro B δ hB hd'
  have hf : QuasiMeasurePreserving Prod.fst (freeLaw J) spacingLaw :=
    Measure.quasiMeasurePreserving_fst
  refine le_trans (measure_mono_ae ?_) hk.le
  filter_upwards [hf.ae hw] with p hwin
  intro hbad hgood
  apply hbad
  obtain ⟨hc, hD, hA, hi, hr⟩ := hgood
  refine ⟨hc.trans hB, hD.trans hB, ?_, hA.trans hB, hr.trans hB⟩
  rcases eq_or_ne (edgeWidth (a p.1)) 0 with hz | hz
  · exact Or.inl hz
  have hA0 : 0 < edgeWidth (a p.1) := by
    cases he : a p.1 with
    | none => exact (hz (by rw [he]; rfl)).elim
    | some x => exact hwin.1.1 x he
  exact Or.inr (hd'.trans ((inv_le_comm₀ hk₀ hA0).mpr hi))

theorem Family.free_result_window (h : Family L c v) (hJ : J.PosDef) (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w)
    {ε : ℝ≥0∞} (hε : 0 < ε) :
    ∃ B₀ > (0 : ℝ), ∀ {B δ : ℝ} (_ : B₀ ≤ B) (hd : 0 < δ) (_ : δ ≤ B₀⁻¹)
      (hb : 0 < B), freeLaw J {p | ¬ ∀ t,
        IsMaxOn (freeArrival h J hb hd (clock p.1) p.2).2 univ t →
        freeReport (freeArrival h J hb hd (clock p.1) p.2, t) = freeResult (L v) a J p} ≤ ε := by
  obtain ⟨k, hk, hcover⟩ := h.edge_window J ha hw
    (r := freeOpt J) (Matrix.toEuclideanCLM (𝕜 := ℝ) J⁻¹).continuous.measurable hε
  refine ⟨k, hk, ?_⟩
  intro B δ hB hd hd' hb
  have hf : QuasiMeasurePreserving Prod.fst (freeLaw J) spacingLaw :=
    Measure.quasiMeasurePreserving_fst
  refine le_trans (measure_mono_ae ?_) (hcover hB hd')
  filter_upwards [hf.ae clock_arrivals.order, hf.ae spacings_pos, hf.ae hw] with p ho hp hwin
  intro hbad hgood
  obtain ⟨hc, hD, ha', hA, hr⟩ := hgood
  have hpos : 0 < clock p.1 0 := by simpa [clock] using hp 0
  exact hbad (freeArrival_report h hJ hb hd ho.1 ho.2 hpos hc p.2 hwin.1 hwin.2 hD ha' hA hr)

end Asymptotics.ThinEdge
