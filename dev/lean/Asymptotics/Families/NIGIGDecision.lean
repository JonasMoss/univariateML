module

public import Asymptotics.Families.NIGIGReject
public import Asymptotics.Families.NIGIGUniform
public import Asymptotics.Families.NIGIGAttain
public import Asymptotics.Families.NIGIGSelector
public import Asymptotics.Families.NIGIGAway
import all Asymptotics.Families.NIGIGComparison
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact finite attainment at positive-rate inverse Gaussian truth

The full ordinary likelihood attains its supremum precisely on the
positive inverse-score branch up to an event of vanishing probability.
On the opposite branch a supported translated IG attains the same
supremum. The two events are asymptotically disjoint.

## Deviations

The right-oriented observations have threshold zero. This result
allows ties within the winning family and uses no numerical fitter.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion Face
open NIGIGApprox NIGIGCompetitor NIGDistinctEscape NIGSecondIGTrace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t R a : ℝ}

noncomputable def data {ν : Measure ℝ} (s : IIDSample P ν) (n : ℕ) (ω : Ω) :=
  fun i : Fin n ↦ s.obs i ω

omit [IsProbabilityMeasure P] in
theorem data_measurable {ν : Measure ℝ} (s : IIDSample P ν) (n : ℕ) :
    AEMeasurable (data s n) P :=
  AEMeasurable.of_eval (fun i ↦ (s.law i).aemeasurable)

omit [IsProbabilityMeasure P] in
theorem data_ll {ν : Measure ℝ} (s : IIDSample P ν) (n : ℕ) (ω : Ω) (p : Param) :
    finLogLikelihood nigLog (data s n ω) p = sampleLogLikelihood s nigLog n ω p := by
  exact Fin.sum_univ_eq_sum_range (fun i ↦ nigLog (s.obs i ω) p) n

omit [IsProbabilityMeasure P] in
theorem data_ig (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (H T u : ℝ) :
    (∑ i, log (UnivariateML.NIGFaces.igDensity H T (data s n ω i - u))) =
      ∑ i ∈ Finset.range n, log (UnivariateML.NIGFaces.igDensity H T (s.obs i ω - u)) :=
  Fin.sum_univ_eq_sum_range (fun i ↦ log (UnivariateML.NIGFaces.igDensity H T (s.obs i ω - u))) n

omit [IsProbabilityMeasure P] in
theorem finite_data (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :
    Finite (data s n ω) ↔ ∃ p, TopFinite s n ω p := by
  simp only [Finite,TopFinite,data_ll]

omit [IsProbabilityMeasure P] in
theorem face_data (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :
    FaceWin (data s n ω) ↔ ∃ H T u, TopIG s n ω H T u := by
  simp only [FaceWin,TopIG,data_ll,data_ig]
  simp [data,Fin.forall_iff]

omit [IsProbabilityMeasure P] in
theorem top_close {s : IIDSample P (law h t)} {n : ℕ} {ω : Ω} {p : Param}
    (hp : TopFinite s n ω p) : Close s n ω p :=
  ⟨hp.1,fun q hq ↦ (hp.2 q hq).trans (le_add_of_nonneg_right (by positivity))⟩

variable (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
include hh ht

private theorem either_win (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, (∀ p, Close s n ω p →
      0 ≤ p.2.1 ∧ ‖√(n:ℝ) • shift h t (chart p)‖ ≤ R) →
      Finite (data s n ω) ∨ FaceWin (data s n ω) := by
  filter_upwards [attain hh ht hR s,support_window hh ht s] with ω hw hs
  filter_upwards [hw,hs R hR,trial_window hh ht hR,eventually_gt_atTop 0] with n hw hs hw' hn hu
  obtain ⟨v,hv,hd,hmax⟩ := hw (fun p hp he ↦ hu p ⟨hp,he⟩)
  let u := (√(n:ℝ))⁻¹ • v
  obtain ⟨hH,hT,hr,hrt,hx⟩ := hw' v hv hd
  change ∀ p ∈ feasible, sampleLogLikelihood s nigLog n ω p ≤ ll s n ω u at hmax
  rcases (show 0 ≤ u 3 from hr).eq_or_lt with e | e
  · right
    apply (face_data s n ω).mpr
    refine ⟨h+u 0,t+u 1,u 2,hH,hT,fun i hi ↦ hx.trans_lt (hs i hi),?_⟩
    simpa only [ll,logModel,ite_eq_left e.symm] using hmax
  · have hβ : 0 < 1 / u 3 - (t+u 1) :=
      sub_pos.mpr ((lt_div_iff₀ e).mpr (by rw [mul_comm]; exact hrt))
    left
    apply (finite_data s n ω).mpr
    refine ⟨(1/u 3,1/u 3-(t+u 1),sqrt ((h+u 0)*u 3),u 2),⟨sqrt_pos.mpr (mul_pos hH e),?_⟩,?_⟩
    · change |1 / u 3 - (t+u 1)| < 1 / u 3
      rw [abs_of_pos hβ]
      exact sub_lt_self _ hT
    simpa only [ll,logModel,ite_eq_right e.ne',
      sampleLogLikelihood,nigLog,observationDensity] using hmax

omit [IsProbabilityMeasure P] in
private theorem positive {n : ℕ} (hn : 0 < n) {ω : Ω} (hz : a ≤ signal s n ω) (ha : 0 < a)
    (he : ∀ p, Close s n ω p → 0 ≤ p.2.1 ∧
      ‖√(n : ℝ) • shift h t (chart p) - projected s n ω‖ < a / 2) :
    ¬FaceWin (data s n ω) := by
  intro hf
  obtain ⟨H,T,u,hH,hT,hu,hb⟩ := (face_data s n ω).mp hf
  have hd := face_close s hn hH hT hu hb he
  have hl := (PiLp.norm_apply_le _ 3).trans hd
  change |√(n:ℝ)*0 - projected s n ω 3| ≤ a/2 at hl
  have hv : projected s n ω 3 = max 0 (signal s n ω) :=
    (NIGNoiseDecision.solution (scoreMoments hh ht).posDef 3 _).2.2.2.2.1
  rw [hv,max_eq_right (ha.le.trans hz),mul_zero,zero_sub,abs_neg,abs_of_pos (ha.trans_le hz)] at hl
  linarith

def Decision (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  (Finite (data s n ω) ↔ 0 < signal s n ω) ∧
  (FaceWin (data s n ω) ↔ signal s n ω < 0)

private theorem measurable_window (n : ℕ) (a R : ℝ) :
    NullMeasurableSet {ω | a ≤ |signal s n ω| → ‖projected s n ω‖ ≤ R → Decision s n ω} P := by
  have hz := ((scoreMoments hh ht).clt s).forall_aemeasurable n
  have hx : AEMeasurable (signal s n) P :=
    (NIGNoiseDecision.continuous_inward _ _).measurable.comp_aemeasurable hz
  have hp : AEMeasurable (projected s n) P :=
    (NIGNoiseDecision.continuous_fit _ _).measurable.comp_aemeasurable hz
  have ha : NullMeasurableSet {ω | a ≤ |signal s n ω|} P :=
    by simpa only [Real.norm_eq_abs] using (nullMeasurableSet_le aemeasurable_const hx.norm :
      NullMeasurableSet {ω | a ≤ ‖signal s n ω‖} P)
  have hr : NullMeasurableSet {ω | ‖projected s n ω‖ ≤ R} P :=
    hp.norm.nullMeasurable measurableSet_Iic
  have hf : NullMeasurableSet {ω | Finite (data s n ω)} P :=
    (data_measurable s n).nullMeasurable (measurable_finite n)
  have hi : NullMeasurableSet {ω | FaceWin (data s n ω)} P :=
    (data_measurable s n).nullMeasurable (measurable_face n)
  have h1 : NullMeasurableSet {ω | 0 < signal s n ω} P := hx.nullMeasurable measurableSet_Ioi
  have h2 : NullMeasurableSet {ω | signal s n ω < 0} P := hx.nullMeasurable measurableSet_Iio
  simp only [Decision,iff_iff_implies_and_implies,imp_iff_not_or,ofPred_or,ofPred_and]
  exact ha.compl.union (hr.compl.union (((hf.compl.union h1).inter (h1.compl.union hf)).inter
    ((hi.compl.union h2).inter (h2.compl.union hi))))

theorem decision : ∀ᶠ i in highProbability P, Decision s i.1 i.2 := by
  have hz := (scoreMoments hh ht).clt s
  have hx := hz.continuous_comp (NIGNoiseDecision.continuous_inward (information h t) 3)
  have hp := hz.continuous_comp (NIGNoiseDecision.continuous_fit (information h t) 3)
  apply highProbability_of_bounded (boundedInProbability_of_limit hp)
  intro R hR
  apply highProbability_of_away hx (NIGNoiseDecision.signs s (scoreMoments hh ht) 3).1
  intro a ha
  obtain ⟨δ,hδ,hr⟩ := reject hh ht (show 0 < R+1 by positivity) ha s
  let ε := min 1 (min δ (a/2))
  have hε : 0 < ε := by unfold ε; positivity
  refine highProbability_of_ae_imp (uniform hh ht s hε) (fun n ↦ measurable_window hh ht s n a R) ?_
  filter_upwards [hr,either_win hh ht s (show 0 < R+1 by positivity)] with ω hr he
  filter_upwards [hr,he,eventually_gt_atTop 0] with n hr he hn hu hsig hb
  change a ≤ |signal s n ω| at hsig
  change ‖projected s n ω‖ ≤ R at hb
  have hu' (p) (hc : Close s n ω p) : 0 ≤ p.2.1 ∧
      ‖√(n:ℝ) • shift h t (chart p)‖ ≤ R+1 := by
    obtain ⟨hp,hp'⟩ := hu p hc
    exact ⟨hp, (norm_le_norm_sub_add _ (projected s n ω)).trans (by
      rw [add_comm R]; exact add_le_add (hp'.le.trans (min_le_left _ _)) hb)⟩
  have hw := he hu'
  rcases le_abs.mp hsig with hz | hz
  · have hf := positive hh ht s hn hz ha fun p hc ↦
      ⟨(hu p hc).1,(hu p hc).2.trans_le ((min_le_right _ _).trans (min_le_right _ _))⟩
    exact ⟨iff_of_true (hw.resolve_right hf) (ha.trans_le hz),
      iff_of_false hf (ha.trans_le hz).not_gt⟩
  · have hneg : signal s n ω ≤ -a := by linarith
    have hf : ¬Finite (data s n ω) := by
      intro hf
      obtain ⟨p,hp⟩ := (finite_data s n ω).mp hf
      obtain ⟨hg,hb⟩ := hu' p (top_close hp)
      exact hr hneg p hg hb ((hu p (top_close hp)).2.trans_le
        ((min_le_right _ _).trans (min_le_left _ _))) hp
    have hx := hneg.trans_lt (neg_neg_of_pos ha)
    exact ⟨iff_of_false hf hx.not_gt,iff_of_true (hw.resolve_left hf) hx⟩

end Asymptotics.NIGIGSelect
