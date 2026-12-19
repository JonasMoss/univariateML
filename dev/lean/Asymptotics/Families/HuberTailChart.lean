module

public import Asymptotics.Families.HuberNormalLAN
public import Asymptotics.Families.HuberTailLikelihood
import all Asymptotics.Families.HuberEndpointConsistency

set_option linter.style.header false

/-! # The Huber closure chart near normal truth

A sufficiently small neighborhood of the standard normal endpoint
contains only the normal face and finite cutoffs exceeding any prescribed
threshold. For cutoffs at least one the chart uses Gaussian scale.
The gain then splits into the normal gain and the tail correction at
the corresponding residuals.

## Deviations

The reference normal has zero mean and unit variance. The finite-cutoff
identity requires a cutoff of at least one.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open HuberRegular HuberEndpointConsistency HuberFaceScore
noncomputable section

local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def truth : V := WithLp.toLp 2 ![0,0,1]

theorem truth_mem : truth ∈ chartDomain := by
  exact ⟨zero_le_one,le_rfl⟩

theorem truth_log (x : ℝ) : chartLog x truth = -log (sqrt (2*π)) - x^2/2 := by
  simp [chartLog,truth,normExt,lossExt]

theorem truth_law : N = chartLaw truth := by
  rw [gaussianReal_of_var_ne_zero _ one_ne_zero]
  unfold chartLaw
  congr 1
  funext x
  rw [chartDensity,truth_log,exp_sub,exp_neg,exp_log (by positivity)]
  simp [gaussianPDF,gaussianPDFReal,exp_neg,div_eq_mul_inv]

def score (s : IIDSample P N) (n : ℕ) (ω : Ω) := sampleLogLikelihood s chartLog n ω

theorem near_chart {δ A : ℝ} (hd : 0 < δ) (hA : 0 < A) :
    ∃ r > 0, ∀ q ∈ chartDomain, dist q truth < r →
      |q 0| ≤ δ ∧ |exp (q 1)-1| ≤ δ ∧
        (q 2 = 1 ∨ (q 2 ∈ Ioo (0:ℝ) 1 ∧ A ≤ cut (q 2))) := by
  have ht (i : Fin 3) : Tendsto (fun q : V ↦ q i) (𝓝 truth) (𝓝 (truth i)) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).tendsto truth
  have hm : Tendsto (fun q : V ↦ |q 0|) (𝓝 truth) (𝓝 0) := by
    simpa [truth] using (ht 0).abs
  have hb : Tendsto (fun q : V ↦ |exp (q 1)-1|) (𝓝 truth) (𝓝 0) := by
    simpa [truth] using ((ht 1).rexp.sub_const 1).abs
  have hc : ∀ᶠ q : V in 𝓝 truth, shape A < q 2 :=
    (ht 2).eventually (lt_mem_nhds (shape_mem hA).2)
  obtain ⟨r,hr,h⟩ := Metric.eventually_nhds_iff.mp
    ((hm.eventually (gt_mem_nhds hd)).and ((hb.eventually (gt_mem_nhds hd)).and hc))
  refine ⟨r,hr,?_⟩
  intro q hq hdist
  obtain ⟨h₁,h₂,h₃⟩ := h hdist
  refine ⟨h₁.le,h₂.le,?_⟩
  rcases hq.2.eq_or_lt with he|hu
  · exact Or.inl he
  refine Or.inr ⟨⟨(shape_mem hA).1.trans h₃,hu⟩,?_⟩
  rw [cut,le_div_iff₀ (sub_pos.mpr hu)]
  unfold shape at h₃
  linarith only [(div_lt_iff₀ (by positivity : 0 < 1+A)).mp h₃]

theorem chart_gain_face (s : IIDSample P N) (n : ℕ) (ω : Ω) {q : V} (hq : q 2 = 1) :
    score s n ω q - score s n ω truth = sharpGain LocScale.Normal.loss s n ω (q 0) (exp (q 1)) := by
  unfold score sampleLogLikelihood sharpGain
  rw [← Finset.sum_sub_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [truth_log,chartLog,hq,exp_neg,← div_eq_mul_inv,log_exp]
  simp [normExt,lossExt,LocScale.Normal.loss]
  ring

theorem chart_gain (s : IIDSample P N) (n : ℕ) (ω : Ω) {q : V}
    (hq : q 2 ∈ Ioo (0 : ℝ) 1) (ha : 1 ≤ cut (q 2)) :
    score s n ω q - score s n ω truth =
      sharpGain LocScale.Normal.loss s n ω (q 0) (exp (q 1)) +
        ∑ i ∈ Finset.range n, gain (cut (q 2)) ((s.obs i ω - q 0)/exp (q 1)) := by
  unfold score sampleLogLikelihood sharpGain
  rw [← Finset.sum_sub_distrib,← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [truth_log,chartLog,exp_neg,← div_eq_mul_inv,log_exp,normExt,lossExt,
    ite_eq_right hq.1.ne',ite_eq_right hq.2.ne,ite_eq_right hq.1.ne',ite_eq_right hq.2.ne,
    width,min_eq_left ha]
  simp [gain,LocScale.Normal.loss,HuberRegular.logDensity,HuberRegular.z]
  ring

end
end Asymptotics.HuberTail
end
