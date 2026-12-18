module

public import Asymptotics.Families.SgedFixedSkewCuspNuisance
import all Asymptotics.Families.SgedFixedSkewCuspNuisance
public import Asymptotics.Families.CuspCriticalMle
import all Asymptotics.Families.CuspCriticalReportedLimit

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.RateupSgedLinearization
open Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity density law density_pos density_measurable logDensity_measurable)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem joint_multiplier_power_linearization_of_gain {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p)
      {q | 0<q.2} m)
    (hgain : BoundedInProbability P (fun n w ↦
      sampleLogLikelihood sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w (m.estimate n w).1 -
      sampleLogLikelihood sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w p.2.1)) :
    TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2^p.1-1)-normalizedScore sample (logMultiplierScore p) n w) atTop (fun _ ↦ 0) := by
  let ℓ := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  let G := fun n w ↦ sampleLogLikelihood sample ℓ n w (m.estimate n w).1 -
    sampleLogLikelihood sample ℓ n w p.2.1
  let V := fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).2^p.1-1)
  have hG := Cusp.bounded_div_rootN_negligible (G:=G) hgain
  have hlinear (n : ℕ) (hn : 0<n) (w : Ω)
      (hok : m.estimate n w ∈ {q : ℝ × ℝ | 0<q.2})
      (hmax : IsMaxOn (sampleLogLikelihood sample (scaledCriterion p) n w)
        {q | 0<q.2} (m.estimate n w)) :
      V n w-normalizedScore sample (logMultiplierScore p) n w = -p.1*(G n w/sqrt (n:ℝ)) := by
    let t := (m.estimate n w).1
    let b := (m.estimate n w).2
    have hb : 0<b := hok
    have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    let x := fun i : Fin n ↦ sample.obs i w
    have hmax' : IsMaxOn (fun u ↦ finLogLikelihood (scaledCriterion p) x (t,u)) (Ioi 0) b := by
      intro u hu
      have h := hmax (show (t,u)∈{q : ℝ × ℝ | 0<q.2} from hu)
      change sampleLogLikelihood sample (scaledCriterion p) n w (t,u) ≤
        sampleLogLikelihood sample (scaledCriterion p) n w (t,b) at h
      rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h
      exact h
    have hbw := multiplier_power_at_max hp hn x hb hmax'
    have hsum : (∑ i : Fin n, loss (x i) (p.1,t,p.2.2.1,p.2.2.2)) =
        ∑ i ∈ Finset.range n, loss (sample.obs i w) (p.1,t,p.2.2.1,p.2.2.2) :=
      Fin.sum_univ_eq_sum_range (fun i ↦ loss (sample.obs i w) (p.1,t,p.2.2.1,p.2.2.2)) n
    have hgainEq : G n w =
        (∑ i ∈ Finset.range n, loss (sample.obs i w) p) -
          ∑ i ∈ Finset.range n, loss (sample.obs i w) (p.1,t,p.2.2.1,p.2.2.2) := by
      unfold G sampleLogLikelihood ℓ
      change (∑ i ∈ Finset.range n, (-log (width p)-log (Gamma (1+1/p.1))-
        loss (sample.obs i w) (p.1,t,p.2.2.1,p.2.2.2))) -
        (∑ i ∈ Finset.range n,(-log (width p)-log (Gamma (1+1/p.1))-
        loss (sample.obs i w) p)) = _
      simp only [Finset.sum_sub_distrib]
      ring
    have hspos := (sqrt_pos_of_pos hn0).ne'
    unfold V normalizedScore logMultiplierScore
    simp only [smul_eq_mul,Finset.sum_sub_distrib,Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one]
    rw [show (m.estimate n w).2=b by rfl,hbw,hgainEq,hsum]
    rw [← Finset.mul_sum]
    field_simp [hn0.ne',hspos]
    rw [sq_sqrt hn0.le]
    ring
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have htail := (tendstoInMeasure_iff_dist.mp hG (ε/p.1) (by have := hp.1; positivity))
  have hsum := hm.add htail
  simp only [add_zero] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let BadF : Set Ω := {w | ¬ (m.estimate n w ∈ {q : ℝ × ℝ | 0<q.2} ∧
    IsMaxOn (sampleLogLikelihood sample (scaledCriterion p) n w)
      {q | 0<q.2} (m.estimate n w))}
  let BadG := {w | ε/p.1≤dist (G n w/sqrt (n:ℝ)) 0}
  refine (measure_mono (t := BadF ∪ BadG) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hb
  have hf : ¬ w∈BadF := fun h ↦ hb (Or.inl h)
  have hok : m.estimate n w ∈ {q : ℝ × ℝ | 0<q.2} ∧
    IsMaxOn (sampleLogLikelihood sample (scaledCriterion p) n w)
      {q | 0<q.2} (m.estimate n w) := by exact not_not.mp hf
  change ε≤dist (V n w-normalizedScore sample (logMultiplierScore p) n w) 0 at hw
  rw [Real.dist_eq,sub_zero,hlinear n hn w hok.1 hok.2,abs_mul,abs_neg,abs_of_pos hp.1] at hw
  apply hb (Or.inr ?_)
  change ε/p.1≤dist (G n w/sqrt (n:ℝ)) 0
  rw [Real.dist_eq,sub_zero]
  exact (div_le_iff₀ hp.1).mpr (by linarith)

theorem joint_multiplier_power_linearization {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p)
      {q | 0<q.2} m) :
    TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2^p.1-1)-normalizedScore sample (logMultiplierScore p) n w) atTop (fun _ ↦ 0) := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ a :=
    joint_join_maximizes hp sample m hm
  apply joint_multiplier_power_linearization_of_gain hp sample m hm
  rcases hv.lt_or_eq with h|h
  · exact (join_subcritical_rate_gain hp h sample a ha).2.2
  · exact (join_critical_rate_gain hp h sample a ha).2.2

theorem join_critical_mle_linearization {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    TendstoInMeasure P (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p.2.1) -
      Cusp.centeredUnitContrast sample (fun n t x ↦ logDensity x (p.1,p.2.1+Cusp.criticalStep n*t,p.2.2.1,p.2.2.2)-logDensity x p) n w/joinCriticalI p 1)
      atTop (fun _ ↦ 0) := by
  let := probability hp
  exact Cusp.critical_mle_linearization_from_contrasts (join_critical_contrast hp hv) sample m hm
    (join_critical_rate hp hv sample m hm).2

end Asymptotics.RateupSgedLinearization
end
