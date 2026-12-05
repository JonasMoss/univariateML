module

public import Asymptotics.Families.CuspChaining
public import Asymptotics.Families.CuspLikelihoodGain
public import Asymptotics.Families.CuspHellinger
public import Asymptotics.Families.CuspPowerIncrements
public import Asymptotics.Families.GedFixedCuspProfile

set_option linter.style.header false
public section
open Real MeasureTheory ProbabilityTheory Filter Topology Set
open scoped ENNReal NNReal

namespace Asymptotics.GedSubunit
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Subcritical GED location rate, with fixed positive width and shape.
The conclusion is equivalent to n^(1/(2ν+1)) times centered location
being bounded in probability. No limit-law hypothesis is used. -/
theorem location_subcritical_rate_gain {p : Parameter} (hp : p∈domain)
    (hv : p.2.2<1/2) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    Consistent P m.estimate p.1 ∧
    (∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|m.estimate n ω-p.1|^(2*p.2.2+1)} < η) ∧
    BoundedInProbability P (fun n w ↦ sampleLogLikelihood sample
        (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w (m.estimate n w) -
      sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w p.1) := by
  letI := law_isProbabilityMeasure hp
  have hc := location_consistent hp sample m hm
  refine ⟨hc,?_⟩
  let ℓ := fun x t ↦ logDensity x (t,p.2.1,p.2.2)
  have hq : 1<2*p.2.2+1 := by linarith [hp.2]
  obtain ⟨L,hL,hinc⟩ := log_location_increment hp hv
  obtain ⟨c,hc',δ,hδ,hdrift⟩ := location_cusp_drift hp
  have hobs (x : ℝ) : Continuous (ℓ x) := by
    change Continuous (fun t ↦ -log (2*p.2.1*Gamma (1+1/p.2.2))-(|x-t|/p.2.1)^p.2.2)
    exact continuous_const.sub ((continuous_rpow_const hp.2.le).comp
      ((continuous_const.sub continuous_id).abs.div_const _))
  obtain ⟨B,hB,hTail⟩ := Chaining.power_shell_tail_of_increment
    (θ:=p.1) hq sample ℓ (⟨L,hL⟩:ℝ≥0)
    (fun _ ↦ measurable_logDensity _) (fun t ↦ (hinc t p.1).1)
    (fun s t ↦ (hinc s t).2) hobs
  have hR := Chaining.power_rate_of_shell_tail hq hc' hB hδ sample ℓ m hc hm hdrift hTail
  refine ⟨hR,Cusp.gain_bounded_of_shell hδ hB (fun r ↦ r^(2*p.2.2+1)) (zero_rpow (by linarith))
    (continuous_rpow_const (by linarith : 0≤2*p.2.2+1)).continuousOn
    (fun a ha b hb hab ↦ rpow_lt_rpow ha.1 hab (by linarith)) sample ℓ m hc hm hR ?_
    (fun r hr _ n a ha ↦ hTail r hr n a ha)⟩
  intro t ht
  exact (hdrift t ht).trans (mul_nonpos_of_nonpos_of_nonneg (by linarith) (rpow_nonneg (abs_nonneg _) _))

theorem location_subcritical_rate {p : Parameter} (hp : p∈domain)
    (hv : p.2.2<1/2) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    Consistent P m.estimate p.1 ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|m.estimate n ω-p.1|^(2*p.2.2+1)} < η := by
  have h := location_subcritical_rate_gain hp hv sample m hm
  exact ⟨h.1,h.2.1⟩

/-- The same location conclusion holds when width is estimated jointly.
The scale marginal and joint limit law are separate questions. -/
theorem joint_location_subcritical_rate {p : Parameter} (hp : p∈domain)
    (hv : p.2.2<1/2) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    Consistent P (fun n ω ↦ (m.estimate n ω).1) p.1 ∧
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*|(m.estimate n ω).1-p.1|^(2*p.2.2+1)} < η := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ (m.estimate n ω).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ a :=
    joint_location_maximizes hp sample m hm
  exact location_subcritical_rate hp hv sample a ha

/-- Exact width profile at any finite joint maximizer. The proof uses
stationarity in the positive width alone, not differentiability in location. -/
theorem width_power_at_max {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {v t b : ℝ} (hv : 0<v) (hb : 0<b)
    (hm : IsMaxOn (fun w ↦ finLogLikelihood logDensity x (t,w,v)) (Ioi 0) b) :
    b^v=v*(∑ i, |x i-t|^v)/(n:ℝ) := by
  let S := ∑ i, |x i-t|^v
  let A := 2*Gamma (1+1/v)
  have hA : 0<A := by dsimp [A]; positivity
  let f (w : ℝ) := -(n:ℝ)*log A-(n:ℝ)*log w-S*w^(-v)
  have he (w : ℝ) (hw : 0<w) : finLogLikelihood logDensity x (t,w,v)=f w := by
    rw [Ged.finLogLikelihood_eq]
    unfold UnivariateML.TwoPieceGED.kernelLogLik
    rw [show 2*w*Gamma (1+1/v)=A*w by dsimp [A]; ring,log_mul hA.ne' hw.ne']
    simp_rw [div_rpow (abs_nonneg _) hw.le,div_eq_mul_inv]
    rw [← Finset.sum_mul]
    dsimp [f,S]
    rw [rpow_neg hw.le]
    ring
  have hmf : IsMaxOn f (Ioi 0) b := by
    intro w hw
    change f w ≤ f b
    rw [← he _ hw,← he _ hb]
    exact hm hw
  have hd : HasDerivAt f (-(n:ℝ)*b⁻¹ - S*(-v*b^(-v-1))) b := by
    unfold f
    convert ((hasDerivAt_const b (-(n:ℝ)*log A)).sub ((hasDerivAt_log hb.ne').const_mul
      (n:ℝ))).sub ((hasDerivAt_rpow_const (Or.inl hb.ne') (p:= -v)).const_mul S) using 1
    ring
  have hz := (hmf.isLocalMax (Ioi_mem_nhds hb)).hasDerivAt_eq_zero hd
  rw [rpow_sub_one hb.ne',rpow_neg hb.le] at hz
  have hbp : b^v≠0 := (rpow_pos_of_pos hb _).ne'
  have hn0 : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  field_simp [hb.ne',hbp] at hz ⊢
  dsimp [S] at hz
  nlinarith

end Asymptotics.GedSubunit
end
