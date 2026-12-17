module

public import Asymptotics.Families.EMGNormalJointAffine
import all Asymptotics.Families.LeftEMGEdgeSelector
import all Asymptotics.Families.EMGRegular

set_option linter.style.header false

/-! # A single EMG selection rule for every normal truth

Compare the fitted normal with a measurable finite candidate. The latter
maximizes whenever the finite supremum is attained. If some global winner
is either normal or finite, this rule is also a global winner, including
comparison with translated exponentials.

## Deviations

In ties the fitted normal takes priority. The rule does not select a
translated exponential when that is the only optimum. Under each normal
truth the probability of failure tends to zero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.EMGNormalJoint
open NormalFaceFit EMGNormalChart EMGNormalSample EMGNormalDecision EMGRegular
open Face (highProbability highProbability_iff)
open LeftEMGEdgeFull (Model feasible likelihood smoothFit)

variable {n : ℕ} {x : Fin n → ℝ} {p : Point} {m s : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def chooseFit (x : Fin n → ℝ) : Point :=
  if best x (first x) < finite x (smoothFit x) then
    (total (smoothFit x), scaleOf (smoothFit x), fraction (smoothFit x))
  else (first x, scale x (first x), 0)

theorem measurable_chooseFit (n : ℕ) : Measurable (chooseFit (n := n)) := by
  have h := LeftEMGEdgeFull.smooth_measurable n
  apply Measurable.ite
  · apply measurableSet_lt
    · unfold best normal scale first second
      fun_prop
    · have hc := UnivariateML.SkewLSGaussian.cdf_continuous.measurable
      unfold finite avg logDensity density UnivariateML.SkewLSEMG.density
      fun_prop
  · unfold total fraction scaleOf
    fun_prop
  · unfold scale first second
    fun_prop

theorem positive_scale (hp : Global x p) : 0 < scale x (first x) := by
  obtain ⟨_,hn,hmax⟩ := hp
  apply sqrt_pos.mpr
  by_contra! h
  let B := adjusted x (decode p)
  let v := exp (-(B+1))
  have hv : 0 < v := exp_pos _
  have hle := (order hn x (.gaussian (first x) v) _).mpr (hmax hv)
  rw [gaussian hn x _ hv] at hle
  change normal x (first x) v ≤ B at hle
  unfold normal at hle
  rw [show log v = -(B+1) from log_exp _] at hle
  have hnum : second x - 2*first x*first x + first x^2 ≤ 0 := by linarith
  linarith [div_nonpos_of_nonpos_of_nonneg hnum (show 0 ≤ 2*v^2 by positivity)]

/-- No sign condition is needed for this finite-sample implication. -/
theorem choose_global (hp : Global x p) : Global x (chooseFit x) := by
  have hv := positive_scale hp
  have hv2 : (scale x (first x))^2 = second x - first x^2 :=
    sq_sqrt (sqrt_pos.mp hv).le
  obtain ⟨hs,ht,ht1,he⟩ := recover (LeftEMGEdgeFull.smooth_spec x).1
  have hf : Valid (chooseFit x) ∧
      best x (first x) ≤ adjusted x (decode (chooseFit x)) ∧
      finite x (smoothFit x) ≤ adjusted x (decode (chooseFit x)) := by
    obtain ⟨hn,_⟩ := hp.2
    unfold chooseFit
    split
    · next h =>
      rw [decode,ite_eq_right ht.ne']
      dsimp only
      rw [← he,smooth]
      exact ⟨⟨hs,ht.le,ht1⟩,h.le,le_rfl⟩
    · next h =>
      rw [decode,ite_eq_left rfl]
      dsimp only
      rw [gaussian hn x _ hv]
      exact ⟨⟨hv,le_rfl,one_pos⟩,le_rfl,le_of_not_gt h⟩
  obtain ⟨⟨hs',ht',ht1'⟩,hn,hmax⟩ := hp
  refine ⟨hf.1,hn,fun z hz ↦ (hmax hz).trans ((order hn x _ _).mp ?_)⟩
  by_cases h : p.2.2 = 0
  · rw [decode,ite_eq_left h,gaussian hn x _ hs']
    apply le_trans _ hf.2.1
    have hl := loss (m := p.1) (Or.inl rfl) hv hv2 hs'
    exact sub_nonpos.mp (hl.trans (div_nonpos_of_nonpos_of_nonneg
      (neg_nonpos.mpr (by positivity)) (by positivity)))
  have h0 := lt_of_le_of_ne ht' (Ne.symm h)
  have hq := par_mem p.1 hs' h0 ht1'
  rw [decode,ite_eq_right h] at hmax ⊢
  have ha : Attained x := ⟨_,hq, fun q hq' ↦
    (order hn x (.smooth q) (.smooth _)).mpr (hmax hq')⟩
  exact ((rule_finite hn ha) hq).trans hf.2.2

theorem raw_global (hs : 0 < s) (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal)) :
    ∀ᶠ w in highProbability P, let x := fun i : Fin w.1 ↦ a.obs i w.2;
      Global x (chooseFit x) := by
  filter_upwards [selector (sampleStd hs a)] with w hw
  have h := move_global m hs hw
  have he : (fun i ↦ m+s*data (sampleStd hs a) w.1 w.2 i) =
      fun i : Fin w.1 ↦ a.obs i w.2 := by
    funext i
    change m+s*((a.obs i w.2-m)/s) = a.obs i w.2
    field_simp
    ring
  rw [he] at h
  exact choose_global h

theorem raw_exists (hs : 0 < s) (a : IIDSample P (gaussianReal m (s ^ 2).toNNReal)) :
    ∃ e : EstimatorSequence Ω Point,
      (∀ n, ∀ᵐ ω ∂P, e.estimate n ω = chooseFit (fun i : Fin n ↦ a.obs i ω)) ∧
      Successful a e := by
  let X (n : ℕ) (ω : Ω) := chooseFit (fun i : Fin n ↦ a.obs i ω)
  have hx (n) : AEMeasurable (X n) P :=
    (measurable_chooseFit n).comp_aemeasurable
      (aemeasurable_pi_iff.mpr fun i ↦ (a.law i).aemeasurable)
  let e : EstimatorSequence Ω Point := ⟨fun n ↦ (hx n).mk (X n),fun n ↦ (hx n).measurable_mk⟩
  have he (n) : ∀ᵐ ω ∂P, e.estimate n ω = X n ω := (hx n).ae_eq_mk.symm
  refine ⟨e,he,?_⟩
  have h : ∀ᶠ w in highProbability P, e.estimate w.1 w.2 = X w.1 w.2 := by
    apply highProbability_iff.mpr
    exact tendsto_const_nhds.congr' (.of_forall fun n ↦ (ae_iff.mp (he n)).symm)
  unfold Successful
  filter_upwards [raw_global hs a, h] with w hw h'
  rw [h']
  exact hw

end Asymptotics.EMGNormalJoint
