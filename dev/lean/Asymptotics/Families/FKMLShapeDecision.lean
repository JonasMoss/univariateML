module

public import Asymptotics.Families.FKMLShapeComparison
public import Asymptotics.Families.FKMLContactRegularScore
public import Asymptotics.Face.Halfspace
import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact lower-bound decision for a single free FKML shape

The fitted shape equals minus one eventually exactly on the nonpositive
score event. Its probability tends to one half for every fixed opposite
shape, including critical shapes and contacts.

## Deviations
Only one shape is free. Location and positive scale are arbitrary and
fixed at truth. The probability statement requires measurable choices.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face
namespace Asymptotics.FKMLMixed.SingleShape

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [IsProbabilityMeasure P] (s : IIDSample P unitLaw) {q : Chart}
  {a b : Option ℝ} {Q : ℕ → Ω → Chart}

theorem score_moments (ht : t ∈ Icc (-1 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    (∫ p, rightScore t r p ∂unitLaw) = 0 ∧ 0 < variance t r := by
  rcases ht.2.eq_or_lt with h | h
  · subst t
    exact ⟨rightScore_contact_mean hr.2, rightScore_contact_pos hr.2⟩
  rcases lt_or_ge t (1 / 2) with hl | hl
  · refine ⟨rightScore_mean hl hr.2, ?_⟩
    have hi := fullInformation_pos (x := 0) (y := 0) (z := 0) (w := 1)
      (show t ∈ Ico (-1 : ℝ) (1 / 2) from ⟨ht.1, hl⟩) hr (by simp)
    simpa [variance, fullScore, projection] using hi
  have hM := moments_closed (show t ∈ Ico (1 / 2 : ℝ) 1 from ⟨hl, h⟩) hr
  have hz : (∫ p, rightScore t r p ∂unitLaw) = 0 := by
    simpa [EuclideanSpace.inner_single_right, score] using hM.centered (EuclideanSpace.single 2 1)
  refine ⟨hz, ?_⟩
  have hi : 0 < info t r 2 2 := hM.posDef.diag_pos
  simpa [variance, info, scoreCovariance, covariance, hz, score, sq] using hi

theorem score_limit (ht : t ∈ Icc (-1 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    TendstoInDistribution (normalizedScore s (rightScore t r)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (variance t r).toNNReal) :=
  centered_clt s ((measurable_leftScore _ _).comp (measurable_const.sub measurable_id))
    (rightScore_memLp_closed ht.2 hr.2) (score_moments ht hr).1

theorem sign_test {I Z x : ℝ} (hi : 0 < I) (hx : 0 ≤ x)
    (hup : I * x ^ 2 / 2 - Z * x ≤ I / 4 * x ^ 2)
    (hlo : x = 0 → ∀ v ∈ Icc (0 : ℝ) 1, -(I * v ^ 2 / 2 - Z * v) ≤ I / 4 * v ^ 2) :
    x = 0 ↔ Z ≤ 0 := by
  constructor
  · intro h
    by_contra! hz
    let v := min 1 (Z / I)
    have hv : 0 < v := lt_min one_pos (div_pos hz hi)
    have hv' : v * I ≤ Z := (le_div_iff₀ hi).mp (min_le_right _ _)
    nlinarith only [hlo h v ⟨hv.le,min_le_left _ _⟩, mul_le_mul_of_nonneg_right hv' hv.le,
      mul_pos hi (sq_pos_of_pos hv)]
  intro hz
  by_contra hne
  nlinarith only [hup, mul_nonpos_of_nonpos_of_nonneg hz hx, mul_pos hi (sq_pos_of_ne_zero hne)]

theorem lower_iff (d : Bool) (hq : q ∈ domain)
    (hr : (orient d q).2.2 = -1)
    (hd : side d a b = some (orient d q).2.1) (hu : side d b a = none)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, (orient d (Q n w)).2.2 = -1 ↔
      normalizedScore (fromSide s d) (rightScore (orient d q).2.1 (-1)) n w ≤ 0 := by
  have hh : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2) := by rw [hr]; norm_num
  have hi := (score_moments (orient_domain d hq).2.1 hh).2
  filter_upwards [comparison s d hq hh hd hu hf one_pos
    (div_pos hi (by norm_num : (0 : ℝ) < 4))] with w hw
  filter_upwards [hw, eventually_gt_atTop 0] with n h hn
  let X := √(n : ℝ) * ((orient d (Q n w)).2.2 - (orient d q).2.2)
  have hx : X = 0 ↔ (orient d (Q n w)).2.2 = -1 := by
    unfold X
    rw [mul_eq_zero_iff_left (show √(n : ℝ) ≠ 0 by positivity), sub_eq_zero, hr]
  rw [← hx, ← hr]
  apply sign_test hi (h.feasible hr)
  · have hl := h.lower 0 (by simp) (by simp)
    have hl' : 0 ≤ sampleGain s q Q n w := by simpa [cost] using hl
    exact le_trans (le_add_of_nonneg_left hl') h.upper
  intro he v hv
  have hup := h.upper
  change _ + cost _ _ X ≤ _ * X ^ 2 at hup
  change X = 0 at he
  rw [he] at hup
  have hup' : sampleGain s q Q n w ≤ 0 := by simpa [cost] using hup
  exact le_trans (neg_le_neg (add_le_of_nonpos_left hup'))
    (h.lower v (by rw [abs_of_nonneg hv.1]; exact hv.2) (fun _ ↦ hv.1))

theorem lower_probability (d : Bool) (hq : q ∈ domain)
    (hr : (orient d q).2.2 = -1)
    (hd : side d a b = some (orient d q).2.1) (hu : side d b a = none)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) (hm : ∀ n, AEMeasurable (Q n) P) :
    Tendsto (fun n ↦ P {w | (orient d (Q n w)).2.2 = -1}) atTop (𝓝 (1 / 2)) := by
  have ht := (orient_domain d hq).2.1
  have hh : (-1 : ℝ) ∈ Ico (-1 : ℝ) (1 / 2) := by norm_num
  have hc := score_limit (fromSide s d) ht hh
  apply ExactSelection.gaussian_probability
    (Real.toNNReal_pos.mpr (score_moments ht hh).2).ne' hc
  apply (highProbability_iff (P := P) (Q := fun i ↦ (orient d (Q i.1 i.2)).2.2 = -1 ↔
    normalizedScore (fromSide s d) (rightScore (orient d q).2.1 (-1)) i.1 i.2 ≤ 0)).mp
  have he := lower_iff s d hq hr hd hu hf
  refine highProbability_of_ae_imp (Eventually.of_forall fun _ ↦ True.intro) ?_
    (he.mono fun _ hw ↦ hw.mono fun _ hi _ ↦ hi)
  intro n
  have ho : Continuous (fun z ↦ (orient d z).2.2) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hq' := nullMeasurableSet_eq_fun (ho.measurable.comp_aemeasurable (hm n))
    (aemeasurable_const (b := (-1 : ℝ)))
  have hs := nullMeasurableSet_le (hc.forall_aemeasurable n) (aemeasurable_const (b := (0 : ℝ)))
  simp only [iff_iff_implies_and_implies, imp_iff_not_or, ofPred_or, ofPred_and]
  exact (hq'.compl.union hs).inter (hs.compl.union hq')

end Asymptotics.FKMLMixed.SingleShape
