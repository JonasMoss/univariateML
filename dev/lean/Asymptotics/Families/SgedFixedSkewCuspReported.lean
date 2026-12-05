module

public import Asymptotics.Families.SgedFixedSkewCuspNuisance
import all Asymptotics.Families.SgedFixedSkewCuspProfile
public import Asymptotics.Families.CuspRateTransfer

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedRegular

/-- Exact fixed-skew chart, with no local differentiability assumption. -/
theorem fixed_skew_chart {p : V} (hσ : 0<p 1) (q : ℝ × ℝ) :
    chart (WithLp.toLp 2 ![q.1,q.2,p 2,p 3]) =
      ((chart p).1,q.1-joinOffset (p 2) (p 3)*q.2,
        (q.2/p 1)*(chart p).2.2.1,(q.2/p 1)*(chart p).2.2.2) := by
  apply Prod.ext
  · rfl
  apply Prod.ext
  · rw [chart_join_eq]
    rfl
  · apply Prod.ext
    · change q.2/sdFactor (p 2) (fraction (p 3))*fraction (p 3) =
        (q.2/p 1)*(p 1/sdFactor (p 2) (fraction (p 3))*fraction (p 3))
      field_simp [hσ.ne']
    · change q.2/sdFactor (p 2) (fraction (p 3))*(1-fraction (p 3)) =
        (q.2/p 1)*(p 1/sdFactor (p 2) (fraction (p 3))*(1-fraction (p 3)))
      field_simp [hσ.ne']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def fixedSkewKernelEstimate (p : V) (m : EstimatorSequence Ω (ℝ × ℝ)) :
    EstimatorSequence Ω (ℝ × ℝ) :=
  ⟨fun n w ↦ ((m.estimate n w).1-joinOffset (p 2) (p 3)*(m.estimate n w).2,
      (m.estimate n w).2/p 1),fun n ↦
    ((m.measurable_estimate n).fst.sub ((m.measurable_estimate n).snd.const_mul _)).prodMk
      ((m.measurable_estimate n).snd.div_const _)⟩

theorem chart_mem_positive {p : V} (hσ : 0<p 1) (hv : 0<p 2) (hξ : 0<p 3) :
    chart p ∈ SgedSubunit.domain := by
  have hw := fraction_mem hξ
  have hB : 0<p 1/sdFactor (p 2) (fraction (p 3)) :=
    div_pos hσ (sdFactor_pos hv hw)
  exact ⟨hv,mul_pos hB hw.1,mul_pos hB (sub_pos.mpr hw.2)⟩

theorem fixed_skew_kernel_maximizes {p : V} (hσ : 0<p 1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    MaximizesInProbability sample (SgedSubunit.scaledCriterion (chart p)) {q | 0<q.2}
      (fixedSkewKernelEstimate p m) := by
  let a := fixedSkewKernelEstimate p m
  let k := joinOffset (p 2) (p 3)
  have he (x : ℝ) (q : ℝ × ℝ) :
      logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3]) =
        SgedSubunit.scaledCriterion (chart p) x (q.1-k*q.2,q.2/p 1) := by
    unfold logDensity SgedSubunit.scaledCriterion
    rw [fixed_skew_chart hσ]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hbad hfit
  apply hbad
  refine ⟨show 0<(a.estimate n w).2 from div_pos hfit.1 hσ,?_⟩
  intro q hq
  let r : ℝ × ℝ := (q.1+k*(q.2*p 1),q.2*p 1)
  have hr : r∈{q : ℝ × ℝ | 0<q.2} := mul_pos hq hσ
  have h := hfit.2 hr
  change sampleLogLikelihood sample
    (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) n w r ≤ _ at h
  unfold sampleLogLikelihood at h ⊢
  simp_rw [he] at h
  have hr1 : r.1-k*r.2=q.1 := by dsimp [r]; ring
  have hr2 : r.2/p 1=q.2 := by dsimp [r]; field_simp [hσ.ne']
  rw [hr1,hr2] at h
  exact h

/-- The fast coordinate in the reported joint mean/sd fit, at held
shape and skew; the actual mean/sd chart is used. -/
theorem fixed_skew_critical_join_rate {p : V} (hσ : 0<p 1) (hv : p 2=1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    BoundedInProbability P (fun (n:ℕ) w ↦ sqrt ((n:ℝ)*log n)*
      ((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1))) := by
  have hq := chart_mem_positive hσ (show 0<p 2 by rw [hv]; norm_num) hξ
  have ha := fixed_skew_kernel_maximizes hσ sample m hm
  have h := (SgedSubunit.joint_join_critical_rate hq (show (chart p).1=1/2 from hv)
    sample (fixedSkewKernelEstimate p m) ha).2
  have he (n : ℕ) (w : Ω) :
      ((fixedSkewKernelEstimate p m).estimate n w).1-(chart p).2.1 =
      (m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1) := by
    rw [chart_join_eq]
    dsimp [fixedSkewKernelEstimate]
    ring
  simpa only [he] using h

theorem fixed_skew_subcritical_join_rate {p : V} (hσ : 0<p 1) (hv : 0<p 2)
    (hv2 : p 2<1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|(m.estimate n w).1-p 0-
        joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)|^(2*p 2+1)}<η := by
  have hq := chart_mem_positive hσ hv hξ
  have ha := fixed_skew_kernel_maximizes hσ sample m hm
  have h := (SgedSubunit.joint_join_subcritical_rate hq (show (chart p).1<1/2 from hv2)
    sample (fixedSkewKernelEstimate p m) ha).2
  have he (n : ℕ) (w : Ω) :
      ((fixedSkewKernelEstimate p m).estimate n w).1-(chart p).2.1 =
      (m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1) := by
    rw [chart_join_eq]
    dsimp [fixedSkewKernelEstimate]
    ring
  simpa only [he,show (chart p).1=p 2 from rfl] using h

/-- In the reported pair the root-n limit is rank one, not a diagonal
fast-mean/regular-scale limit: the join is negligible on this scale. -/
theorem fixed_skew_reported_rootN_joint {p : V} (hσ : 0<p 1) (hv : 0<p 2)
    (hv2 : p 2≤1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    TendstoInDistribution (fun (n:ℕ) w ↦
      (sqrt (n:ℝ)*((m.estimate n w).1-p 0),sqrt (n:ℝ)*((m.estimate n w).2-p 1)))
      atTop (fun z : ℝ ↦ (joinOffset (p 2) (p 3)*p 1*z,p 1*z))
      (fun _ ↦ P) (gaussianReal 0 (1/p 2).toNNReal) := by
  let k := joinOffset (p 2) (p 3)
  let a := fixedSkewKernelEstimate p m
  have hq := chart_mem_positive hσ hv hξ
  have ha := fixed_skew_kernel_maximizes hσ sample m hm
  have hCLT := SgedSubunit.joint_multiplier_clt hq (show (chart p).1≤1/2 from hv2) sample a ha
  let z : EstimatorSequence Ω ℝ := ⟨fun n w ↦ (a.estimate n w).1,fun n ↦ (a.measurable_estimate n).fst⟩
  have hNeg : TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*(z.estimate n w-(chart p).2.1))
      atTop (fun _ ↦ 0) := by
    rcases hv2.lt_or_eq with h|h
    · exact Cusp.subcritical_rootN_negligible (m:=z) (θ:=(chart p).2.1) (q:=2*p 2+1)
        (by linarith) (by linarith)
        (SgedSubunit.joint_join_subcritical_rate hq (show (chart p).1<1/2 from h) sample a ha).2
    · exact Cusp.critical_rootN_negligible (m:=z)
        (SgedSubunit.joint_join_critical_rate hq (show (chart p).1=1/2 from h) sample a ha).2
  let g : ℝ → ℝ × ℝ := fun z ↦ (k*p 1*z,p 1*z)
  have hg : Continuous g := by unfold g; fun_prop
  have hlim := hCLT.continuous_comp hg
  let R := fun (n:ℕ) w ↦ (sqrt (n:ℝ)*((m.estimate n w).1-p 0),
      sqrt (n:ℝ)*((m.estimate n w).2-p 1))
  let Q := fun (n:ℕ) w ↦ g (sqrt (n:ℝ)*((a.estimate n w).2-1))
  have he (n : ℕ) (w : Ω) : R n w-Q n w =
      (sqrt (n:ℝ)*(z.estimate n w-(chart p).2.1),0) := by
    apply Prod.ext
    · change sqrt (n:ℝ)*((m.estimate n w).1-p 0)-k*p 1*
          (sqrt (n:ℝ)*((m.estimate n w).2/p 1-1)) =
          sqrt (n:ℝ)*((m.estimate n w).1-k*(m.estimate n w).2-(chart p).2.1)
      rw [chart_join_eq]
      change _ = sqrt (n:ℝ)*((m.estimate n w).1-k*(m.estimate n w).2-(p 0-k*p 1))
      field_simp [hσ.ne']
      ring
    · change sqrt (n:ℝ)*((m.estimate n w).2-p 1)-p 1*
          (sqrt (n:ℝ)*((m.estimate n w).2/p 1-1)) = 0
      field_simp [hσ.ne']
      ring
  have herr : TendstoInMeasure P (fun n w ↦ R n w-Q n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have h := (tendstoInMeasure_iff_dist.mp hNeg) ε hε
    refine h.congr' (Eventually.of_forall fun n ↦ ?_)
    congr 1
    ext w
    change ε≤dist (sqrt (n:ℝ)*(z.estimate n w-(chart p).2.1)) 0 ↔ ε≤dist (R n w-Q n w) 0
    rw [he,Prod.dist_eq]
    simp [hε.not_ge]
  have hlim' : TendstoInDistribution Q atTop g (fun _ ↦ P) (gaussianReal 0 (1/p 2).toNNReal) := hlim
  exact limit_of_sub_tendstoInMeasure hlim'
    (fun n ↦
      (((m.measurable_estimate n).fst.sub_const _).const_mul _ |>.prodMk
        (((m.measurable_estimate n).snd.sub_const _).const_mul _)).aemeasurable) herr

end Asymptotics.SgedRegular
end
