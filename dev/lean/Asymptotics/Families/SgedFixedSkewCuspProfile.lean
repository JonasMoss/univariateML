module

public import Asymptotics.Families.SgedSubcriticalRate
public import Asymptotics.Families.CuspCriticalFamilies

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity law)

/-- At fixed skew, the two kernel widths are both multiplied by the
same positive scale. Join and scale are the two independent coordinates. -/
noncomputable def scaledCriterion (p : Parameter) (x : ℝ) (q : ℝ × ℝ) : ℝ :=
  logDensity x (p.1,q.1,q.2*p.2.2.1,q.2*p.2.2.2)

theorem scaledCriterion_eq {p : Parameter} (hp : p∈domain)
    (x t b : ℝ) (hb : 0<b) :
    scaledCriterion p x (t,b) =
      -log (width p)-log (Gamma (1+1/p.1))-log b -
        b^(-p.1)*loss x (p.1,t,p.2.2.1,p.2.2.2) := by
  have hl : 0<p.2.2.1 := hp.2.1
  have hr : 0<p.2.2.2 := hp.2.2
  have he (w z : ℝ) (hw : 0<w) :
      (max z 0/(b*w))^p.1=b^(-p.1)*(max z 0/w)^p.1 := by
    rw [div_rpow (le_max_right _ _) (mul_nonneg hb.le hw.le),mul_rpow hb.le hw.le,
      div_rpow (le_max_right _ _) hw.le,rpow_neg hb.le]
    field_simp [(rpow_pos_of_pos hb p.1).ne',(rpow_pos_of_pos hw p.1).ne']
  unfold scaledCriterion logDensity loss
  change -log (b*p.2.2.1+b*p.2.2.2)-log (Gamma (1+1/p.1))-
    ((max (t-x) 0/(b*p.2.2.1))^p.1+(max (x-t) 0/(b*p.2.2.2))^p.1) = _
  rw [show b*p.2.2.1+b*p.2.2.2=b*width p by unfold width; ring,
    log_mul hb.ne' (width_pos hp).ne',he _ _ hl,he _ _ hr]
  ring

theorem scaled_order {p : Parameter} (hp : p∈domain) {n : ℕ} (x : Fin n → ℝ)
    {s t b : ℝ} (hb : 0<b) :
    finLogLikelihood (scaledCriterion p) x (s,b)≤finLogLikelihood (scaledCriterion p) x (t,b) ↔
      finLogLikelihood (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) x s ≤
      finLogLikelihood (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) x t := by
  simp only [finLogLikelihood]
  simp_rw [scaledCriterion_eq hp _ _ _ hb]
  have hsum (u : ℝ) :
      (∑ i : Fin n, (-log (width p)-log (Gamma (1+1/p.1))-log b-
        b^(-p.1)*loss (x i) (p.1,u,p.2.2.1,p.2.2.2))) =
      (n:ℝ)*(-log (width p)-log (Gamma (1+1/p.1))-log b) -
        b^(-p.1)*(∑ i : Fin n, loss (x i) (p.1,u,p.2.2.1,p.2.2.2)) := by
    rw [Finset.sum_sub_distrib,← Finset.mul_sum]
    simp; ring
  rw [hsum s,hsum t,sub_le_sub_iff_left, mul_le_mul_iff_of_pos_left (rpow_pos_of_pos hb _)]
  simp only [logDensity]
  change _ ↔
    (∑ i : Fin n, (-log (width p)-log (Gamma (1+1/p.1))-loss (x i) (p.1,s,p.2.2.1,p.2.2.2))) ≤
    (∑ i : Fin n, (-log (width p)-log (Gamma (1+1/p.1))-loss (x i) (p.1,t,p.2.2.1,p.2.2.2)))
  simp_rw [Finset.sum_sub_distrib]
  rw [sub_le_sub_iff_left]

/-- Exact common-width multiplier at a finite joint maximizer. -/
theorem multiplier_power_at_max {p : Parameter} (hp : p∈domain)
    {n : ℕ} (hn : 0<n) (x : Fin n → ℝ) {t b : ℝ} (hb : 0<b)
    (hm : IsMaxOn (fun w ↦ finLogLikelihood (scaledCriterion p) x (t,w)) (Ioi 0) b) :
    b^p.1=p.1*(∑ i, loss (x i) (p.1,t,p.2.2.1,p.2.2.2))/(n:ℝ) := by
  let v := p.1
  let S := ∑ i, loss (x i) (p.1,t,p.2.2.1,p.2.2.2)
  let K := -log (width p)-log (Gamma (1+1/v))
  let f (w : ℝ) := (n:ℝ)*K-(n:ℝ)*log w-S*w^(-v)
  have he (w : ℝ) (hw : 0<w) : finLogLikelihood (scaledCriterion p) x (t,w)=f w := by
    unfold finLogLikelihood
    simp_rw [scaledCriterion_eq hp _ _ _ hw]
    change (∑ i : Fin n, (K-log w-w^(-v)*loss (x i) (p.1,t,p.2.2.1,p.2.2.2))) = _
    rw [Finset.sum_sub_distrib,← Finset.mul_sum]
    dsimp [f,S]
    simp
    ring
  have hmf : IsMaxOn f (Ioi 0) b := by
    intro w hw
    change f w ≤ f b
    rw [← he _ hw,← he _ hb]
    exact hm hw
  have hd : HasDerivAt f (-(n:ℝ)*b⁻¹ - S*(-v*b^(-v-1))) b := by
    unfold f
    convert ((hasDerivAt_const b ((n:ℝ)*K)).sub ((hasDerivAt_log hb.ne').const_mul
      (n:ℝ))).sub ((hasDerivAt_rpow_const (Or.inl hb.ne') (p:= -v)).const_mul S) using 1
    ring
  have hz := (hmf.isLocalMax (Ioi_mem_nhds hb)).hasDerivAt_eq_zero hd
  rw [rpow_sub_one hb.ne',rpow_neg hb.le] at hz
  have hbp : b^v≠0 := (rpow_pos_of_pos hb _).ne'
  have hn0 : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  change b^v=v*S/(n:ℝ)
  field_simp [hb.ne',hbp] at hz ⊢
  nlinarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem joint_join_maximizes {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ
      ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩ := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hbad hfit
  apply hbad
  refine ⟨mem_univ _,?_⟩
  intro t _
  have h := hfit.2 (show (t,(m.estimate n w).2)∈{q : ℝ × ℝ | 0<q.2} from hfit.1)
  change sampleLogLikelihood sample (scaledCriterion p) n w (t,(m.estimate n w).2) ≤ _ at h
  change sampleLogLikelihood sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w t ≤ _
  rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h ⊢
  exact (scaled_order hp (fun i : Fin n ↦ sample.obs i w) hfit.1).mp h

theorem joint_join_subcritical_rate {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    Consistent P (fun n w ↦ (m.estimate n w).1) p.2.1 ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|(m.estimate n w).1-p.2.1|^(2*p.1+1)}<η := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ a :=
    joint_join_maximizes hp sample m hm
  exact join_subcritical_rate hp hv sample a ha

theorem joint_join_critical_rate {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    Consistent P (fun n w ↦ (m.estimate n w).1) p.2.1 ∧
    BoundedInProbability P (fun n w ↦ sqrt ((n:ℝ)*log n)*((m.estimate n w).1-p.2.1)) := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ a :=
    joint_join_maximizes hp sample m hm
  exact join_critical_rate hp hv sample a ha

end Asymptotics.SgedSubunit
end
