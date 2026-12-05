module

public import Asymptotics.Families.CuspChaining
public import Asymptotics.Families.CuspLikelihoodGain
public import Asymptotics.Families.CuspHellinger
public import Asymptotics.Families.CuspPowerIncrements
public import Asymptotics.Families.SgedPositiveShapeConsistency
public import Asymptotics.Families.CuspReportedCoordinates

set_option linter.style.header false
public section
open Real MeasureTheory ProbabilityTheory Filter Topology Set
open scoped ENNReal NNReal

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width logDensity density law density_pos logDensity_measurable)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Two-sided population cusp margin with fixed positive widths and shape. -/
theorem join_cusp_drift {p : Parameter} (hp : p∈domain) :
    ∃ c>0, ∃ δ>0, ∀ t : ℝ, |t-p.2.1|≤δ →
      (∫ x,logDensity x (p.1,t,p.2.2.1,p.2.2.2)-logDensity x p ∂law p) ≤
      -c*|t-p.2.1|^(2*p.1+1) := by
  let C := (width p*Gamma (1+1/p.1))⁻¹
  let A (w : ℝ) := C*(exp (-1)*(1-(1/2:ℝ)^p.1)/2)^2*w^(-2*p.1)/2
  let c := min (A p.2.2.1) (A p.2.2.2)
  have hC : 0<C := by
    have hg := Gamma_pos_of_pos (show 0<1+1/p.1 by have := hp.1; positivity)
    exact inv_pos.mpr (mul_pos (width_pos hp) hg)
  have hc : 0<c :=
    lt_min (Cusp.root_gap_coefficient_pos hp.1 hp.2.1 hC)
      (Cusp.root_gap_coefficient_pos hp.1 hp.2.2 hC)
  refine ⟨c,hc,min (p.2.2.1/2) (p.2.2.2/2),lt_min (half_pos hp.2.1) (half_pos hp.2.2),?_⟩
  intro t ht
  let q : Parameter := (p.1,t,p.2.2.1,p.2.2.2)
  have hq : q∈domain := hp
  have hgap := Cusp.mean_gap_ge_hellinger (logDensity_measurable p) (logDensity_measurable q)
    (integral_density hp) (integral_density hq)
    ((integrable_logDensity hp hq).sub (integrable_logDensity hp hp))
  have hhell : c*|t-p.2.1|^(2*p.1+1) ≤
      ∫ x, (sqrt (density p x)-sqrt (density q x))^2 := by
    rcases lt_trichotomy t p.2.1 with h|rfl|h
    · rw [abs_of_neg (sub_neg.mpr h),neg_sub] at ht ⊢
      have h' := hellinger_join_lower hp (sub_pos.mpr h) (ht.trans (min_le_right _ _))
      rw [show p.2.1-(p.2.1-t)=t by ring] at h'
      exact (mul_le_mul_of_nonneg_right (min_le_right _ _) (rpow_nonneg (sub_nonneg.mpr h.le) _)).trans h'
    · simp [q,zero_rpow (by linarith [hp.1] : 2*p.1+1≠0)]
    · rw [abs_of_pos (sub_pos.mpr h)] at ht ⊢
      have h' := hellinger_join_lower_right hp (sub_pos.mpr h) (ht.trans (min_le_left _ _))
      rw [show p.2.1+(t-p.2.1)=t by ring] at h'
      exact (mul_le_mul_of_nonneg_right (min_le_left _ _) (rpow_nonneg (sub_nonneg.mpr h.le) _)).trans h'
  change (∫ x,(sqrt (density p x)-sqrt (density q x))^2) ≤
    -(∫ x,logDensity x q-logDensity x p ∂law p) at hgap
  linarith only [hhell,hgap]

/-- Subcritical SGED join rate when both widths and shape are held.
This is also the reported-mean rate when σ, ν, ξ are held, because
the join offset is then fixed. -/
theorem join_subcritical_rate_gain {p : Parameter} (hp : p∈domain)
    (hv : p.1<1/2) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    Consistent P m.estimate p.2.1 ∧
    (∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|m.estimate n ω-p.2.1|^(2*p.1+1)} < η) ∧
    BoundedInProbability P (fun n w ↦ sampleLogLikelihood sample
        (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w (m.estimate n w) -
      sampleLogLikelihood sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w p.2.1) := by
  letI := probability hp
  have hc := join_consistent hp sample m hm
  refine ⟨hc,?_⟩
  let ℓ := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  have hq : 1<2*p.1+1 := by linarith [hp.1]
  obtain ⟨L,hL,hinc⟩ := log_join_increment hp hv
  obtain ⟨c,hc',δ,hδ,hdrift⟩ := join_cusp_drift hp
  have hobs (x : ℝ) : Continuous (ℓ x) := by
    change Continuous (fun t ↦ -log (width p)-log (Gamma (1+1/p.1)) -
      ((max (t-x) 0/p.2.2.1)^p.1+(max (x-t) 0/p.2.2.2)^p.1))
    exact continuous_const.sub
      ((((continuous_id.sub continuous_const).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)).add
      (((continuous_const.sub continuous_id).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)))
  obtain ⟨B,hB,hTail⟩ := Chaining.power_shell_tail_of_increment
    (θ:=p.2.1) hq sample ℓ (⟨L,hL⟩:ℝ≥0)
    (fun _ ↦ logDensity_measurable _) (fun t ↦ (hinc t p.2.1).1)
    (fun s t ↦ (hinc s t).2) hobs
  have hR := Chaining.power_rate_of_shell_tail hq hc' hB hδ sample ℓ m hc hm hdrift hTail
  refine ⟨hR,Cusp.gain_bounded_of_shell hδ hB (fun r ↦ r^(2*p.1+1)) (zero_rpow (by linarith))
    (continuous_rpow_const (by linarith : 0≤2*p.1+1)).continuousOn
    (fun a ha b hb hab ↦ rpow_lt_rpow ha.1 hab (by linarith)) sample ℓ m hc hm hR ?_
    (fun r hr _ n a ha ↦ hTail r hr n a ha)⟩
  intro t ht
  exact (hdrift t ht).trans (mul_nonpos_of_nonpos_of_nonneg (by linarith) (rpow_nonneg (abs_nonneg _) _))

theorem join_subcritical_rate {p : Parameter} (hp : p∈domain)
    (hv : p.1<1/2) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    Consistent P m.estimate p.2.1 ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|m.estimate n ω-p.2.1|^(2*p.1+1)} < η := by
  have h := join_subcritical_rate_gain hp hv sample m hm
  exact ⟨h.1,h.2.1⟩

end Asymptotics.SgedSubunit

namespace Asymptotics.SgedRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The reported mean is a pure translation when σ, ν, ξ are fixed.
This closes the actual reported mean-only subcritical slice rather than
an oracle for a kernel coordinate detached from the fitted chart. -/
theorem held_mean_subcritical_rate {p : V}
    (hσ : 0<p 1) (hv : 0<p 2) (hv2 : p 2<1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    Consistent P m.estimate (p 0) ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|m.estimate n ω-p 0|^(2*p 2+1)} < η := by
  let q := chart p
  have hw := fraction_mem hξ
  have hB : 0<p 1/sdFactor (p 2) (fraction (p 3)) :=
    div_pos hσ (sdFactor_pos hv hw)
  have hq : q ∈ SgedSubunit.domain :=
    ⟨hv,mul_pos hB hw.1,mul_pos hB (sub_pos.mpr hw.2)⟩
  let k := joinOffset (p 2) (p 3)*p 1
  have hqj : q.2.1 = p 0-k := chart_join_eq p
  have hqv : q.1=p 2 := rfl
  have he (t : ℝ) : chart (WithLp.toLp 2 ![t,p 1,p 2,p 3]) =
      (q.1,t-k,q.2.2.1,q.2.2.2) := by
    apply Prod.ext
    · rfl
    apply Prod.ext
    · rw [chart_join_eq]
      rfl
    · rfl
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ m.estimate n ω-k,fun n ↦ (m.measurable_estimate n).sub_const k⟩
  have ha : MaximizesInProbability sample
      (fun x t ↦ SgedKernel.logDensity x (q.1,t,q.2.2.1,q.2.2.2)) univ a := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hfit
    apply hbad
    refine ⟨mem_univ _,?_⟩
    intro t _
    have hh := hfit.2 (mem_univ (t+k))
    change sampleLogLikelihood sample (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3]))
      n ω (t+k) ≤ _ at hh
    unfold sampleLogLikelihood logDensity at hh
    simp_rw [he,add_sub_cancel_right] at hh
    exact hh
  have hr := SgedSubunit.join_subcritical_rate hq (show q.1<1/2 from hv2) sample a ha
  have hdiff (n : ℕ) (ω : Ω) : a.estimate n ω-q.2.1 = m.estimate n ω-p 0 := by
    rw [hqj]; dsimp [a]; ring
  refine ⟨?_,?_⟩
  · rw [Consistent,tendstoInMeasure_iff_dist] at hr ⊢
    intro ε hε
    simpa only [Real.dist_eq,hdiff] using hr.1 ε hε
  · simpa only [hdiff,hqv] using hr.2

end Asymptotics.SgedRegular
end
