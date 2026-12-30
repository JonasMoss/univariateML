module

public import Asymptotics.Families.FKMLContactShapeRegular
public import Asymptotics.Families.FKMLCanonical
public import Asymptotics.Face.Halfspace
import all Asymptotics.Families.FKMLContactRegularCompare
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact lower-face selection opposite a single contact

Issue #165. When location and scale are held, even freeing the contact
shape leaves the other shape on the same one-dimensional likelihood.
The relative quadratic remainder can detect arbitrarily small steps,
including a tie of the score at zero.

## Deviations
This comparison requires held location and scale and a free opposite shape
at its lower bound. The contact shape can be free or fixed at one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.FKMLUnits
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart}

namespace Regular

private theorem sign_test {I Z x : ℝ} (hi : 0 < I) (hx : 0 ≤ x)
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

/-- Eventually the MLE hits the lower bound exactly on the nonpositive
score event. The proof compares with a short positive trial when needed. -/
theorem lower_iff (h : GlobalFit s (-1) oppositeOnly Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      (Q n w).2.2 = -1 ↔ normalizedScore s (rightScore 1 (-1)) n w ≤ 0 := by
  let q := trueParam 1 (-1)
  have hr : (-1:ℝ) ∈ Ico (-1:ℝ) (1/2) := by constructor <;> norm_num
  have hr' : (-1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  have hq : q ∈ domain := (truth_mem hr' oppositeOnly).1
  have ha : q.2.1 ∈ Ioc (1/2:ℝ) 1 := by norm_num [q,trueParam]
  have hi : 0 < info (-1) := rightScore_contact_pos hr.2
  obtain ⟨a,ha',hquad⟩ := slow_expansion_closed s hq.1 ha hr one_pos
    (show 0 < info (-1) / 4 by positivity)
  have hl : Tendsto (fun n : ℕ ↦ 1 / √(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [fit_tendsto s hr' h,h,sample_interior s,hquad,all_slow_windows s hq.1 hr.2]
    with w hw hfit hint hQ hW
  have hc := Metric.tendsto_nhds.mp hw.snd_nhds.snd_nhds a ha'
  filter_upwards [eventually_ge_atTop 3,hc,hQ,hW 1,trial_bounds hr (R:=1),
    hl.eventually_lt_const ha'] with n hn hclose hu hwin htrial hsmall
  have hn' : 0 < n := by omega
  have hn₀ : 0 < √(n:ℝ) := by positivity
  let d := (Q n w).2.2 - (-1)
  have hf := hfit n hn
  have hd : 0 ≤ d := sub_nonneg.mpr hf.1.1.2.2.1
  have heq : move q (d • slowAxis) = Q n w := by
    have hm : (Q n w).1.1 = 1 := hf.1.2.1 rfl
    have hs : (Q n w).1.2 = 1 := hf.1.2.2.1 rfl
    have ht : (Q n w).2.1 = 1 := hf.1.2.2.2.1 rfl
    simp [move,q,trueParam,d,slowAxis,Prod.ext_iff,hm,hs,ht]
  have hdom : move q (d • slowAxis) ∈ domain := heq.symm ▸ hf.1.1
  have hreal {u : ℝ} (hp : ∀ i < n, 0 < density (physical q (s.obs i w)) (move q (u • slowAxis))) :
      extendedTotal (observed s hq) logE n w (move q (u • slowAxis)) = ↑(realTotal s (-1) n w u) :=
    total_real (observed s hq) n w _ hp
  have trial (v : ℝ) (hv : v ∈ Icc (0 : ℝ) 1) :
      realTotal s (-1) n w (v / √(n:ℝ)) ≤ realTotal s (-1) n w d ∧
      ∀ i < n, 0 < density (physical q (s.obs i w)) (move q (d • slowAxis)) := by
    have habs : |v| ≤ 1 := (abs_of_nonneg hv.1).trans_le hv.2
    have he : |v / √(n:ℝ)| ≤ 1 / √(n:ℝ) := by
      rw [abs_div,abs_of_pos hn₀]
      exact div_le_div_of_nonneg_right habs hn₀.le
    have hmem := htrial v habs (fun _ ↦ hv.1)
    have hpos := hwin _ (by simp [slowAxis]) (by simp [slowAxis]) (by simp [slowAxis])
      (by rw [norm_smul, norm_slowAxis, mul_one, Real.norm_eq_abs]; exact he) hmem.1
    have hm : logTotal s (-1) n w (move q ((v / √(n:ℝ)) • slowAxis)) ≤
        logTotal s (-1) n w (Q n w) := hf.2 hmem
    rw [← observed_eq s hq hint n,← heq,hreal hpos] at hm
    have hp := total_positive (observed s hq) n w hdom
      (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) hm))
    rw [hreal hp,EReal.coe_le_coe_iff] at hm
    exact ⟨hm,hp⟩
  have aux (y : ℝ) : (n:ℝ)*y^2 = (√(n:ℝ)*y)^2 := by rw [mul_pow,sq_sqrt (by positivity)]
  have hzero := trial 0 ⟨le_rfl,zero_le_one⟩
  rw [zero_div] at hzero
  rw [Real.dist_eq] at hclose
  have hU := (hu d hclose.le).1 hdom hzero.2
  change _ + n * info (-1) * d^2 / 2 ≤ _ at hU
  rw [expansion_eq s (-1) hn' w d,aux d] at hU
  rw [← sub_eq_zero, ← mul_eq_zero_iff_left hn₀.ne']
  apply sign_test hi (mul_nonneg hn₀.le hd)
  · unfold cost at hU
    linarith only [hU,hzero.1]
  intro hx v hv
  have hd0 : d = 0 := (mul_eq_zero.mp hx).resolve_left hn₀.ne'
  have hm := (trial v hv).1
  rw [hd0] at hm
  let e := v / √(n:ℝ)
  have he : |e| ≤ 1 / √(n:ℝ) := by
    rw [show e = _ from rfl,abs_div,abs_of_pos hn₀,abs_of_nonneg hv.1]
    exact div_le_div_of_nonneg_right hv.2 hn₀.le
  have hL := (hu e (he.trans hsmall.le)).2 he
  change -(_ + n * info (-1) * e^2 / 2) ≤ _ at hL
  rw [expansion_eq s (-1) hn' w e,aux e,show √(n:ℝ)*e = v from mul_div_cancel₀ _ hn₀.ne'] at hL
  unfold cost at hL
  change realTotal s (-1) n w e ≤ _ at hm
  linarith only [hm,hL]

end Regular

/-- Transfer a pathwise decision to a probability limit. -/
theorem lower_probability {B : ℕ → Set Ω} (hm : ∀ n, NullMeasurableSet (B n) P)
    (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ B n ↔
      normalizedScore s (rightScore 1 (-1)) n w ≤ 0) :
    Tendsto (fun n ↦ P (B n)) atTop (𝓝 (1 / 2)) := by
  have hr : (-1:ℝ) < 1/2 := by norm_num
  have hS : Measurable (rightScore 1 (-1)) :=
    (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
  have hc := centered_clt s hS (rightScore_memLp_closed le_rfl hr) (rightScore_contact_mean hr)
  apply ExactSelection.gaussian_probability
    (Real.toNNReal_pos.mpr (rightScore_contact_pos hr)).ne' hc
  rw [← highProbability_iff (Q := fun i ↦ i.2 ∈ B i.1 ↔
    normalizedScore s (rightScore 1 (-1)) i.1 i.2 ≤ 0)]
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_
    (he.mono fun _ hw ↦ hw.mono fun _ hh _ ↦ hh)
  intro n
  have hs := nullMeasurableSet_le (hc.forall_aemeasurable n) (aemeasurable_const (b := (0:ℝ)))
  simp only [iff_iff_implies_and_implies, imp_iff_not_or, ofPred_or, ofPred_and]
  exact ((hm n).compl.union hs).inter (hs.compl.union (hm n))

theorem canonical_lower {c : Bool} (h : GlobalFit s (-1) ⟨false, false, c, true⟩ Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).2.1 = 1 ∧
      ((Q n w).2.2 = -1 ↔ normalizedScore s (rightScore 1 (-1)) n w ≤ 0) := by
  have hh : GlobalFit s (-1) oppositeOnly Q := by
    cases c
    · exact h
    exact reduce_both_shapes s (by constructor <;> norm_num) h
  filter_upwards [hh,Regular.lower_iff s hh] with w hw hi
  filter_upwards [eventually_ge_atTop 3,hi] with n hn he
  exact ⟨(hw n hn).1.2.2.2.1 rfl, he⟩

variable {m σ : ℝ} {c : Bool}

theorem left_lower_iff {hp : ((m, σ), 1, -1) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp false ⟨false, false, c, true⟩ Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).2.1 = 1 ∧
      ((Q n w).2.2 = -1 ↔ normalizedScore s (rightScore 1 (-1)) n w ≤ 0) := by
  obtain ⟨M,_,hf,he⟩ := contact_left s hm h
  filter_upwards [canonical_lower s hf,he] with w hw hi
  filter_upwards [hw,hi] with n hn he'
  rw [he'] at hn
  exact hn

theorem right_lower_iff {hp : ((m, σ), -1, 1) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp true ⟨false, false, c, true⟩ Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).2.2 = 1 ∧
      ((Q n w).2.1 = -1 ↔ normalizedScore (orientedRight s) (rightScore 1 (-1)) n w ≤ 0) := by
  obtain ⟨M,_,hf,he⟩ := contact_right s hm h
  filter_upwards [canonical_lower (orientedRight s) ((right_iff s).mp hf),he] with w hw hi
  filter_upwards [hw,hi] with n hn he'
  unfold FKMLTransition.reflected at hn
  rw [he'] at hn
  exact hn

theorem left_lower_probability {hp : ((m, σ), 1, -1) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp false ⟨false, false, c, true⟩ Q) :
    Tendsto (fun n ↦ P {w | (Q n w).2.2 = -1}) atTop (𝓝 (1 / 2)) := by
  apply lower_probability s (fun n ↦ nullMeasurableSet_eq_fun (hm n).snd.snd aemeasurable_const)
  exact (left_lower_iff s hm h).mono fun _ hw ↦ hw.mono fun _ hn ↦ hn.2

theorem right_lower_probability {hp : ((m, σ), -1, 1) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P)
    (h : FKMLMixed.MultiFit s hp true ⟨false, false, c, true⟩ Q) :
    Tendsto (fun n ↦ P {w | (Q n w).2.1 = -1}) atTop (𝓝 (1 / 2)) := by
  apply lower_probability (orientedRight s)
    (fun n ↦ nullMeasurableSet_eq_fun (hm n).snd.fst aemeasurable_const)
  exact (right_lower_iff s hm h).mono fun _ hw ↦ hw.mono fun _ hn ↦ hn.2

end Asymptotics.FKMLContact
