module

public import Asymptotics.Families.FKMLMixedGainReference
import all Asymptotics.Families.FKMLPivotWeakLimit
import all Asymptotics.Families.FKMLPivotCompare
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Common-reference expansion of the mixed FKML gain

The location-only reference gives both the minimum clearance and the
compensated peak on the observed sample. All active fits use this same
peak. An inactive fit is compared at zero displacement.

## Deviations
Pathwise implications on bounded windows. The probabilistic transfer
requires a tight accurate reference, the joint peak law and a negligible
smooth remainder.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q B : ℕ → Ω → Chart} {R L J ε : ℝ} {f : Free} {t r : ℝ}

def peakData (s : IIDSample P unitLaw) (d : Bool) (q : Chart)
    (B : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  ((scaledShift d q B n w, FKMLJoint.objective (orient d q).2.1 (orient d q).2.2
    (gaps s d q) n w (scaledShift d q B n w)), central s d q n w)

def gainValue (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (f : Free) (u : (ℝ × ℝ) × V) :=
  (if f.active then u.1.2 else 0) -
    criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)) u.2 (optimizer ht hr f u.2)

theorem gain_continuous (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (f : Free) : Continuous (gainValue ht hr f) := by
  have hp : Continuous (optimizer ht hr f) :=
    (argmax_lipschitz (cone_closed _ _ _) (cone_convex _ _ _) (cone_zero _ _ _)
      (matrixInformation (moments ht hr).posDef)).continuous
  unfold gainValue criterion
  cases f.active <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop

set_option maxHeartbeats 1200000 in
theorem gain_path (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : MultiFit s hq d f Q) (hB : PivotBase s hq false B)
    (hR : 0 < R) (hL : 0 < L) (hJ : 0 < J) (hε : 0 < ε) :
    ∃ η > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      let z := orient d q
      let g := gaps s d q
      let Y := peakData s d q B n w
      Accurate g n w Y.1.1 1 →
      |scaledSum (fromSide s d) (remainder z.2.1 z.2.2) z.2.1 n w| ≤ η →
      |minLS s d q n w| ≤ J → |residualAt g n w 0| ≤ L →
      ‖Y‖ ≤ R → ‖optimizer ht hr f Y.2‖ ≤ R →
      |sampleGain s q Q n w - gainValue ht hr f Y| < ε := by
  let z := orient d q
  let a := fromSide s d
  let g := gaps s d q
  let t := z.2.1
  let r := z.2.2
  have hz := orient_domain d hq
  have ht' : t ∈ Ico (1/2 : ℝ) 1 := ⟨ht.1.le, ht.2⟩
  have ht₀ : 0 < t := by linarith [ht'.1]
  have hα : 0 < 1/t - 1 := sub_pos.mpr (exponent ht).1
  let M := 1 + (1 + L) / (1/t - 1) * J
  let D := R + L + M
  have hM : 0 < M := by unfold M; positivity
  have hD : 0 < D := by unfold D; positivity
  have hRD : R ≤ D := by unfold D; linarith
  have hε' : 0 < ε/3 := by positivity
  refine ⟨ε/3/4/D, by positivity, ?_⟩
  filter_upwards [sample_interior s, sample_interior a,
    reference_gain s d hq ht hr hf hD hε', power_expansion a g ht hr hD hε',
    pivot_stationary_closed s d false hq ht' hr hB, base_shift a hz ht' hr.2 hD]
    with w hw hp hc he hs hb
  filter_upwards [hc, he, hs, hb, eventually_gt_atTop 0] with n hn hstep hstat hbase hn₀
  dsimp only
  intro ha hrem hmin hpole hY hopt
  let Y := peakData s d q B n w
  let b := shift z (orient d (B n w))
  let p := fun i ↦ a.obs i w
  let C := slowCost z Y.2 (optimizer ht hr f Y.2)
  have hobs (i : ℕ) : g.obs i w = gap t r (p i) := by
    rw [gaps_obs s d hw]
    simp only [p, a, fromSide_obs s d hw]
    rfl
  have hgap (i : ℕ) : 0 < gap t r (p i) :=
    (rpow_pos_of_pos (hp i).1 t).trans_le (power_le_gap ht₀ hz.2.2 ⟨(hp i).1.le, (hp i).2⟩)
  have hpos (i : ℕ) : 0 < g.obs i w := by rw [hobs]; exact hgap i
  have hZ : ‖Y.2‖ ≤ D := (norm_snd_le Y).trans (hY.trans hRD)
  have hX := hopt.trans hRD
  have hleft : ‖Y.1‖ ≤ D := (norm_fst_le Y).trans (hY.trans hRD)
  change |sampleGain s q Q n w - ((if f.active then Y.1.2 else 0) - C)| < ε
  cases hact : f.active with
  | false =>
    have hclear (i : ℕ) (_ : i < n) : (1 + (D+1))⁻¹ * gap t r (p i) ≤ gap t r (p i) + 0 := by
      rw [add_zero]
      exact mul_le_of_le_one_left (hgap i).le (inv_le_one_of_one_le₀ (by linarith))
    have h := hn 0 (by simpa using hD.le) hZ hX hclear (by simp) (by simp [hact])
    simp only [base_chart, mul_zero, sub_zero, Prod.mk.eta, sub_self] at h
    change |sampleGain s q Q n w + C| ≤ ε/3 at h
    simpa using h.trans_lt (show ε/3 < ε by linarith)
  | true =>
    have hnR : |(n:ℝ)^t * b| ≤ D := (norm_fst_le Y.1).trans hleft
    have hvalue : |Y.1.2| ≤ D := (norm_snd_le Y.1).trans hleft
    obtain ⟨hpositive, hrel⟩ := reference_clearance ht g hn₀ hpos hL hmin hpole ha
    have hclear := all_clear s d (q := q) (b := b) (show 0 < D+1 by positivity) hn₀ hw
      (hrel.trans (mul_le_mul_of_nonneg_right (show M ≤ D+1 by unfold D; linarith) hpositive.le))
    have h := hn b hnR hZ hX hclear (by simp [hact]) (fun _ ↦ hstat)
    have hgb (i : ℕ) (hi : i < n) : 0 < gap t r (p i) + b :=
      (mul_pos (by positivity) (hgap i)).trans_le (hclear i hi)
    obtain ⟨_, _, u, hu, hu'⟩ := hbase b hnR hgb
    rw [hu'] at h
    have hh := hstep hobs hrem (hpole.trans (show L ≤ D by unfold D; linarith)) b hnR hvalue u hu
    change |sampleGain s q Q n w - logChange t r n p u + C| ≤ ε/3 at h
    change |logChange t r n p u - Y.1.2| ≤ ε/3 at hh
    rw [abs_le] at h hh
    rw [abs_lt]
    simp only [ite_true]
    constructor <;> linarith only [h, hh, hε]

end Asymptotics.FKMLMixed
