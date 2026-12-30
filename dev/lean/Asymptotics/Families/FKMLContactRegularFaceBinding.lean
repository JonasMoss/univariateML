module

public import Asymptotics.Families.FKMLContactRegularFaceCone
public import Asymptotics.Families.FKMLContactClearanceRetained
import all Asymptotics.Families.FKMLContactGapSpanTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Regular FKML selection at a fitted boundary

The shape on the comparison slice can differ from the fitted shape. At a
binding fit the error is at most twice the clearance margin, so a
strictly positive projected coordinate rules out exact binding.

## Deviations
This is the binding implication for the actual fit at a single contact.
The slack implication requires a separate score estimate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {b : Bool}

def binds (b : Bool) (q : Chart) := if b then q.2.2 = -1 else q.2.1 = 1

def predicted (t : ℝ) (f : Free) (n : ℕ) (w : Ω) :=
  optimum t f (normalizedScore s (scores t) n w)

private theorem bound_slice {q : Chart} {y d : ℝ} (hs : 1 / 2 ≤ q.1.2) (ha : q.2.1 = 1)
    (hd : y - edge q ∈ Icc 0 d) :
    1 - (trial q y d).2.1 ≤ 2 * d := by
  simp only [edge, ha, div_one, mem_Icc] at hd
  have hx : 1 / 2 ≤ q.1.1 - y + d := by linarith
  have hh : 0 ≤ d := hd.1.trans hd.2
  change 1 - q.1.2 / (q.1.1 - y + d) ≤ 2 * d
  rw [sub_le_comm, le_div_iff₀ (by linarith)]
  nlinarith

theorem bound_coordinate (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) (hb : Enabled t f b)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, binds b (Q i.1 i.2) → coord b (predicted s t f i.1 i.2) ≤ ε := by
  have hv := highProbability_tendsto (local_error s ht hm h)
  have hw := ((coord b).continuous.tendsto _).comp hv
  rw [map_zero] at hw
  have he' := half_pos he
  have hp := hw.eventually_const_lt (neg_neg_of_pos he')
  suffices hs : ∀ᶠ i in highProbability P, binds b (Q i.1 i.2) →
      coord b (localFit s t f Q i.1 i.2) ≤ ε / 2 by
    filter_upwards [hp, hs] with i hi hh hq
    change -(ε / 2) < coord b (localFit s t f Q i.1 i.2 - predicted s t f i.1 i.2) at hi
    rw [map_sub] at hi
    linarith [hh hq]
  cases b
  · change f.fast = true ∧ (f.loc = true ∨ f.scale = true) at hb
    have ht' : t ∈ Ico (-1 : ℝ) 1 := ⟨ht.1, by linarith [ht.2]⟩
    have hq := (Clearance.fit_limit s ht' hm h).fst_nhds.snd_nhds
    have hs := hq.eventually_const_lt (show (1 / 2 : ℝ) < 1 by norm_num)
    have hu : active f = true := by simpa [active] using hb.2
    filter_upwards [free_rate s ht' hm h hb.1 hb.2, hs,
      highProbability_atTop P (sqrt_margin.eventually_lt_const (half_pos he'))] with i hi hh hn ha
    have hc := bound_slice hh.le ha hi
    have hd := mul_le_mul_of_nonneg_left hc (sqrt_nonneg (i.1 : ℝ))
    simp only [at_coord, Bool.false_eq_true, ↓reduceIte, localFit, witness, hu, PiLp.smul_apply,
      fitCoord, smul_eq_mul, slice]
    change -(√(i.1 : ℝ) * ((trial _ _ _).2.1 - 1)) ≤ _
    unfold margin at hn ⊢
    linarith
  · have ht' : t = -1 := (show f.slow = true ∧ t = -1 from hb).2
    exact Eventually.of_forall fun i hi ↦ by
      change (Q i.1 i.2).2.2 = -1 at hi
      cases hact : active f <;>
        simp [at_coord, localFit, witness, hact, fitCoord, slice, trial, hi, ht', he'.le]


/-- The remaining sample comparison for each tested direction. -/
def Slack (t : ℝ) (f : Free) (b : Bool) (Q : ℕ → Ω → Chart) :=
  ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P, ¬binds b (Q i.1 i.2) →
    -ε ≤ ⟪normalizedScore s (scores t) i.1 i.2 -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (info t) (predicted s t f i.1 i.2), inward f b⟫

theorem comparison (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) (hb : Enabled t f b)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) (hs : Slack s t f b Q) :
    TestedFace.Comparison P (face hb) (info t) (optimum t f) (normalizedScore s (scores t))
      (fun n ↦ {w | binds b (Q n w)}) := by
  intro ε he
  exact (bound_coordinate s ht hb hm h he).and (hs ε he)

theorem selection (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) (hb : Enabled t f b)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) (hs : Slack s t f b Q) :
    (∀ᶠ i in highProbability P, binds b (Q i.1 i.2) ↔ coord b (predicted s t f i.1 i.2) = 0) ∧
    Tendsto (fun n ↦ P {w | binds b (Q n w)}) atTop (𝓝 (mass t f b)) := by
  have hc := comparison s ht hb hm h hs
  have hp := (moments ht).posDef
  have hz := (moments ht).clt s
  exact ⟨hc.agree hp (continuous_optimum t f) (optimal ht hb) hz,
    hc.probability hp (continuous_optimum t f) (optimal ht hb) hz⟩

theorem both (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) (ha : Enabled t f false)
    (hb : Enabled t f true) (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (hs : ∀ b, Slack s t f b Q) :
    Tendsto (fun n ↦ P {w | (Q n w).2.1 = 1 ∧ (Q n w).2.2 = -1}) atTop (𝓝 (joint t f)) :=
  (comparison s ht ha hm h (hs false)).both (comparison s ht hb hm h (hs true))
    (moments ht).posDef (continuous_optimum t f) (optimal ht ha) (optimal ht hb)
    ((moments ht).clt s)

end RegularFace
end Asymptotics.FKMLContact
