module

public import Asymptotics.Families.FKMLShapeDecision
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Optimized log gain for a single free FKML shape

One score controls the exact boundary event and the optimized gain. The
comparison absorbs the quadratic remainder at the fitted point without
assuming any preliminary rate for that point.

## Deviations
Location, scale and the opposite shape are held at truth. The varying
shape is in [-1, 1/2). The law compares an eventual global fit to the
simple null, in the units of the original sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face
namespace Asymptotics.FKMLMixed.SingleShape

def solution (J r Z : ℝ) := if r = -1 then max 0 (Z / J) else Z / J

def gain (J r Z : ℝ) := -cost J Z (solution J r Z)

theorem solution_continuous (J r : ℝ) : Continuous (solution J r) := by
  unfold solution
  split <;> fun_prop

theorem gain_continuous (J r : ℝ) : Continuous (gain J r) := by
  have h := solution_continuous J r
  unfold gain cost
  fun_prop

private theorem curvature {J r Z X : ℝ} (hj : 0 < J) (hx : r = -1 → 0 ≤ X) :
    cost J Z (solution J r Z) + J / 2 * (X - solution J r Z) ^ 2 ≤ cost J Z X := by
  unfold solution
  have h : cost J Z (Z / J) + J / 2 * (X - Z / J) ^ 2 = cost J Z X := by
    unfold cost
    field_simp
    ring
  split
  next hr =>
    rcases le_total 0 (Z / J) with hz | hz
    · rw [max_eq_right hz, h]
    rw [max_eq_left hz]
    have hz' : Z ≤ 0 := by simpa using (div_le_iff₀ hj).mp hz
    unfold cost
    linarith only [mul_nonpos_of_nonpos_of_nonneg hz' (hx hr)]
  exact h.le

theorem Comparison.squeeze {J Z r R η X G δ : ℝ} (h : Comparison J Z r R η X G)
    (hj : 0 < J) (hv : |solution J r Z| ≤ R) (he : 0 < η) (hη : η ≤ J / 4)
    (hd : 2 * η * R ^ 2 < δ) : |G - gain J r Z| < δ := by
  let v := solution J r Z
  have hv' : r = -1 → 0 ≤ v := by intro hr; simp [v, solution, hr]
  have hvsq : v ^ 2 ≤ R ^ 2 := by
    simpa only [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hv 2
  have hl := h.lower v hv hv'
  have hu := h.upper
  have hdif := curvature (Z := Z) hj h.feasible
  have hc : 2 * η * (X - v) ^ 2 ≤ J / 2 * (X - v) ^ 2 :=
    mul_le_mul_of_nonneg_right (by linarith only [hη]) (sq_nonneg _)
  have hb : η * X ^ 2 ≤ 2 * η * (X - v) ^ 2 + 2 * η * R ^ 2 := by
    have hsq : X ^ 2 ≤ 2 * (X - v) ^ 2 + 2 * R ^ 2 := by
      linarith only [sq_nonneg (X - 2 * v), hvsq]
    linarith only [mul_le_mul_of_nonneg_left hsq he.le]
  change |G - -cost J Z v| < δ
  change cost J Z v + J / 2 * (X - v) ^ 2 ≤ _ at hdif
  rw [abs_lt]
  constructor
  · linarith only [hl, hd, mul_le_mul_of_nonneg_left hvsq he.le, mul_nonneg he.le (sq_nonneg R)]
  linarith only [hu, hdif, hc, hb, hd]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q : Chart} {a b : Option ℝ} {Q : ℕ → Ω → Chart}

theorem gain_law (d : Bool) (hq : q ∈ domain)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hu : side d b a = none)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) (hm : ∀ n, AEMeasurable (Q n) P) :
    let x := orient d q
    let J := variance x.2.1 x.2.2
    TendstoInDistribution (sampleGain s q Q) atTop (gain J x.2.2) (fun _ ↦ P)
      (gaussianReal 0 J.toNNReal) := by
  intro x J
  let Z := normalizedScore (fromSide s d) (rightScore x.2.1 x.2.2)
  have ht := (orient_domain d hq).2.1
  have hJ : 0 < J := (score_moments ht hr).2
  have hz := score_limit (fromSide s d) ht hr
  have hv := hz.continuous_comp (solution_continuous J x.2.2)
  have hg := hz.continuous_comp (gain_continuous J x.2.2)
  refine limit_of_sub_tendstoInMeasure hg (sampleGain_measurable s q hm) ?_
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices h : ∀ᶠ i in highProbability P,
      ‖sampleGain s q Q i.1 i.2 - gain J x.2.2 (Z i.1 i.2)‖ < δ by
    simpa only [not_lt, sub_zero, Function.comp_apply, Z, x] using highProbability_iff.mp h
  apply highProbability_of_bounded (boundedInProbability_of_limit hv)
  intro R hR
  let η := min (J / 4) (δ / (4 * R ^ 2))
  have he : 0 < η := by unfold η; positivity
  have hsmall : 2 * η * R ^ 2 < δ := by
    have hu' := (le_div_iff₀ (by positivity : 0 < 4 * R ^ 2)).mp
      (show η ≤ δ / (4 * R ^ 2) from min_le_right _ _)
    linarith only [hu', hδ]
  apply highProbability_of_ae_imp (D := fun _ ↦ True) (Eventually.of_forall fun _ ↦ trivial)
  · intro n
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le (hv.forall_aemeasurable n).norm aemeasurable_const).compl.union
      (nullMeasurableSet_lt ((sampleGain_measurable s q hm n).sub
        (hg.forall_aemeasurable n)).norm aemeasurable_const)
  filter_upwards [comparison s d hq hr hd hu hf hR he] with w hw
  filter_upwards [hw] with n hn _ hR'
  exact hn.squeeze hJ hR' he (min_le_left _ _) hsmall

end Asymptotics.FKMLMixed.SingleShape
