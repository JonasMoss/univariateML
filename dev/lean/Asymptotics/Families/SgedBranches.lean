module

public import Asymptotics.Families.SgedFreeTransfer
public import Asymptotics.Families.SgedData
public import Asymptotics.Basic.BinaryDecision

set_option linter.style.header false

/-! # All four exact SGED selection probabilities

The two reported indicators record exact contact with a hard side.
A continuous polynomial of these indicators selects any one of the four
components, even if the temperature law has atoms at zero.

## Deviations

The probability limit uses the joint law of the reports. Its product
form requires independent, identically distributed limiting temperatures.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedFree
open BhattRace (Path law)

/-- A true bit means the corresponding edge is hard. Both true is
uniform, left alone is right half-GED, right alone is left half-GED
and both false is a finite fit with two positive widths. -/
def face (l r : Bool) (t : ℝ × ℝ) : Prop :=
  (t.1 = 0 ↔ l = true) ∧ (t.2 = 0 ↔ r = true)

noncomputable def select (b : Bool) (x : ℝ) := if b then x else 1 - x

theorem select_continuous (b : Bool) : Continuous (select b) := by
  cases b
  · exact continuous_const.sub continuous_id
  · exact continuous_id

open Classical in
theorem indicator (l r : Bool) (t : ℝ × ℝ) :
    select l (flags t).1 * select r (flags t).2 = if face l r t then 1 else 0 := by
  cases l <;> cases r <;> by_cases hl : t.1 = 0 <;> by_cases hr : t.2 = 0 <;>
    simp [select, flags, face, hl, hr]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Extract the four probabilities directly from weak convergence of the
report, without continuity-set assumptions on either temperature. -/
theorem branch_probability (y : (n : ℕ) → Ω → Fin n → ℝ) (z : ℕ → Ω → Trial)
    (p : Path → Bool → ℝ)
    (h : TendstoInDistribution (fun n ω ↦ SgedData.summary (y n ω) (z n ω))
      atTop (fun w ↦ target w (p w)) (fun _ ↦ P) law) (l r : Bool) :
    Tendsto (fun n ↦ P {ω | face l r (temps (z n ω))}) atTop
      (𝓝 (law {w | face l r (p w true, p w false)})) := by
  classical
  apply BinaryDecision.indicator_tendsto
  have hc := h.continuous_comp ((((select_continuous l).comp continuous_fst).mul
    ((select_continuous r).comp continuous_snd)).comp continuous_snd.fst)
  change TendstoInDistribution
    (fun n ω ↦ select l (flags (temps (z n ω))).1 * select r (flags (temps (z n ω))).2)
    atTop (fun w ↦ select l (flags (p w true, p w false)).1 *
      select r (flags (p w true, p w false)).2) (fun _ ↦ P) law at hc
  simpa only [indicator] using hc

private def bitSet (b : Bool) : Set ℝ := {x | x = 0 ↔ b = true}

private theorem bitSet_measurable (b : Bool) : MeasurableSet (bitSet b) := by
  cases b
  · exact (show bitSet false = {0}ᶜ by ext x; simp [bitSet]) ▸
      (measurableSet_singleton (0 : ℝ)).compl
  · simp [bitSet]

private theorem bit_prob {f : Ω → ℝ} (hf : AEMeasurable f P) (b : Bool) :
    P (f ⁻¹' bitSet b) = if b then P {ω | f ω = 0} else 1 - P {ω | f ω = 0} := by
  cases b
  · have he : f ⁻¹' bitSet false = (f ⁻¹' {0})ᶜ := by ext x; simp [bitSet]
    rw [he, measure_compl₀ (hf.nullMeasurableSet_preimage (measurableSet_singleton _))
      (measure_ne_top _ _), measure_univ]
    rfl
  · simp [bitSet, preimage]

/-- With iid temperatures and common hard probability a, the probabilities
are a², a(1-a), (1-a)a and (1-a)² in the order TT, TF, FT, FF. -/
theorem face_product {f g : Ω → ℝ} (hi : IndepFun f g P)
    (hd : IdentDistrib f g P P) (l r : Bool) :
    P {ω | face l r (f ω,g ω)} =
      (if l then P {ω | f ω = 0} else 1 - P {ω | f ω = 0}) *
      (if r then P {ω | f ω = 0} else 1 - P {ω | f ω = 0}) := by
  change P ((f ⁻¹' bitSet l) ∩ (g ⁻¹' bitSet r)) = _
  rw [hi.measure_inter_preimage_eq_mul _ _ (bitSet_measurable l) (bitSet_measurable r),
    ← hd.measure_mem_eq (bitSet_measurable r), bit_prob hd.aemeasurable_fst,
    bit_prob hd.aemeasurable_fst]

end Asymptotics.SgedFree
