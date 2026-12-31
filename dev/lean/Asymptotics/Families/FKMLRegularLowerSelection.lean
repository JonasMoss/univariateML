module

public import Asymptotics.Families.FKMLRegularLowerCone
public import Asymptotics.Face.ActiveSelection
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact lower-bound selection for regular FKML samples

Both the finite-sample indicator and its probability are compared
with the Gaussian projection. Two eligible bounds are compared on
the same score, including simultaneous selection.

## Deviations
Both shapes are strictly below one half. Physical holds agree with
the truth. The fit must be almost everywhere measurable and eventually
a global maximizer almost surely.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal RealInnerProductSpace
open Asymptotics.Face
namespace Asymptotics.FKMLRegular.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {q z : Chart} {b : Holds} {w : Ω} {n : ℕ} {v : ScoreSpace}

variable [IsProbabilityMeasure P] {j : Bool} {Q : ℕ → Ω → Chart}
  (hq : q ∈ domain)
  (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
  (hK : q ∈ b.set) (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalChoice s hq b Q)

def score (q : Chart) := normalizedScore s (scoreVector q.2.1 q.2.2)

include hq ha hb hK hm h

private theorem inward (hj : Active q b j) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, shape j (Q i.1 i.2) ≠ -1 →
      -ε ≤ ⟪score s q i.1 i.2 - fisherOperator q (scaled q (Q i.1 i.2) i.1), dir j⟫ := by
  have ht := restricted_mle_localization s hq ha hb hK Q hm h
  apply highProbability_of_bounded ht
  intro R hR
  apply highProbability_of_ae_imp (D := fun _ ↦ True) (Eventually.of_forall fun _ ↦ trivial)
  · intro n
    have hx : AEMeasurable (fun w ↦ scaled q (Q n w) n) P :=
      (aemeasurable_const (b := √(n : ℝ))).smul ((offset_measurable q).comp_aemeasurable (hm n))
    have hs : AEMeasurable (fun w ↦ shape j (Q n w)) P := by
      cases j
      · exact (hm n).snd.fst
      exact (hm n).snd.snd
    have hz : AEMeasurable (score s q n) P := (vector_clt ha hb s).forall_aemeasurable n
    simp only [imp_iff_not_or, ofPred_or, ne_eq, not_not]
    exact (nullMeasurableSet_le hx.norm aemeasurable_const).compl.union
      ((nullMeasurableSet_eq_fun hs aemeasurable_const).union
        (nullMeasurableSet_le aemeasurable_const (by fun_prop)))
  have hd : dir j 0 = 0 := by cases j <;> rfl
  filter_upwards [h, slope s (b := b) hq ha hb hR he hd] with w hf hs
  filter_upwards [hf, hs, (tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop (R := ℝ))).eventually (eventually_gt_atTop R)]
    with n hn hsl hn' _ hr hl
  apply hsl _ hn.1 hn.2 hr
  apply path hj hn.1 hl
  change R < √(n : ℝ) at hn'
  have hle : coord j (scaled q (Q n w) n) ≤ R :=
    (le_abs_self _).trans ((PiLp.norm_apply_le _ (index j)).trans hr)
  rw [displacement hj] at hle
  by_contra! h'
  nlinarith


theorem comparison (hj : Active q b j) :
    TestedFace.Comparison P (face hj) (information q.2.1 q.2.2) (optimizer b ha hb)
      (score s q) (fun n ↦ {w | shape j (Q n w) = -1}) := by
  intro ε he
  have hl := highProbability_tendsto (regular_mle s hq ha hb hK Q h hm).1
  have hc := ((coord j).continuous.tendsto _).comp hl
  rw [map_zero] at hc
  have hf : Continuous (fun x ↦ ⟪fisherOperator q x, dir j⟫) := by fun_prop
  have hs := (hf.tendsto _).comp hl
  simp only [map_zero, inner_zero_left] at hs
  have he' := half_pos he
  filter_upwards [hc.eventually_const_lt (neg_neg_of_pos he),
    hs.eventually_const_lt (neg_neg_of_pos he'), inward s hq ha hb hK hm h hj he']
    with i hi hs' hin
  let x := scaled q (Q i.1 i.2) i.1
  let Z := score s q i.1 i.2
  let y := optimizer b ha hb Z
  change -ε < coord j (x - y) at hi
  change -(ε / 2) < ⟪fisherOperator q (x - y), dir j⟫ at hs'
  rw [map_sub] at hi
  rw [map_sub, inner_sub_left] at hs'
  constructor
  · intro hf
    change shape j (Q i.1 i.2) = -1 at hf
    have hx : coord j x = 0 := by simp [x, displacement hj, hf]
    change coord j y ≤ ε
    linarith
  intro hf
  have hn : -(ε / 2) ≤ ⟪Z - fisherOperator q x, dir j⟫ := hin hf
  change -ε ≤ ⟪Z - fisherOperator q y, dir j⟫
  rw [inner_sub_left] at hn ⊢
  linarith

theorem selection (hj : Active q b j) :
    (∀ᶠ i in highProbability P, shape j (Q i.1 i.2) = -1 ↔
      coord j (optimizer b ha hb (score s q i.1 i.2)) = 0) ∧
    Tendsto (fun n ↦ P {w | shape j (Q n w) = -1}) atTop (𝓝 (mass ha hb b j)) := by
  have hc := comparison s hq ha hb hK hm h hj
  have hp := information_posDef ha hb
  exact ⟨hc.agree hp (optimizer_continuous ha hb b) (optimal ha hb hj) (vector_clt ha hb s),
    hc.probability hp (optimizer_continuous ha hb b) (optimal ha hb hj) (vector_clt ha hb s)⟩

theorem single (hj : Active q b j) (ho : ¬Active q b (!j)) :
    Tendsto (fun n ↦ P {w | shape j (Q n w) = -1}) atTop (𝓝 (1 / 2)) := by
  rw [← half ha hb hj ho]
  exact (selection s hq ha hb hK hm h hj).2

theorem joint (hl : Active q b false) (hr : Active q b true) :
    Tendsto (fun n ↦ P {w | (Q n w).2 = (-1, -1)}) atTop
      (𝓝 (multivariateGaussian 0 (information q.2.1 q.2.2)
        {Z | (optimizer b ha hb Z) 2 = 0 ∧ (optimizer b ha hb Z) 3 = 0})) := by
  have hh := (comparison s hq ha hb hK hm h hl).both (comparison s hq ha hb hK hm h hr)
    (information_posDef ha hb) (optimizer_continuous ha hb b) (optimal ha hb hl)
    (optimal ha hb hr) (vector_clt ha hb s)
  refine hh.congr fun n ↦ congrArg P (Set.ext fun w ↦ ?_)
  simp [shape, Prod.ext_iff]

end Asymptotics.FKMLRegular.Lower
