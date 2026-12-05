module

public import Asymptotics.Families.SgedFixedSkewCuspNuisance
import all Asymptotics.Families.SgedFixedSkewCuspNuisance
public import Asymptotics.Families.RateupCriticalLinearization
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
  let ℓ := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  let a := p.2.2.1^(-p.1)
  let b := p.2.2.2^(-p.1)
  let A := |a|+|b|
  have ha : 0<a := rpow_pos_of_pos hp.2.1 _
  have hb : 0<b := rpow_pos_of_pos hp.2.2 _
  have hA : 0<A := by dsimp [A]; positivity
  obtain ⟨K,hK,hinc⟩ := critical_join_increment hp hv
  have hobs (x : ℝ) : Continuous (ℓ x) := by
    change Continuous (fun t ↦ -log (width p)-log (Gamma (1+1/p.1)) -
      ((max (t-x) 0/p.2.2.1)^p.1+(max (x-t) 0/p.2.2.2)^p.1))
    exact continuous_const.sub
      ((((continuous_id.sub continuous_const).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)).add
      (((continuous_const.sub continuous_id).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)))
  have habs (s t x : ℝ) : |ℓ x s-ℓ x t|≤A*sqrt |s-t| := by
    have he : ℓ x s-ℓ x t =
        -(Cusp.criticalKernel a b (x-s)-Cusp.criticalKernel a b (x-t)) := by
      dsimp [ℓ,a,b]
      rw [logDensity_twoPiece hp,logDensity_twoPiece hp,
        Cusp.criticalKernel_eq_twoPiece,Cusp.criticalKernel_eq_twoPiece,hv]
      ring
    rw [he,abs_neg]
    have h := Cusp.criticalKernel_abs_increment a b (x-s) (x-t)
    rw [show x-s-(x-t)=t-s by ring,abs_sub_comm t s] at h
    exact h
  have hnorm (t : ℝ) : (∫ x, exp (ℓ x t-ℓ x p.2.1) ∂law p)=1 :=
    Cusp.exp_contrast_normalized (logDensity_measurable p)
      (integral_density (show (p.1,t,p.2.2.1,p.2.2.2)∈domain from hp))
  have hI (s t : ℝ) (hd : |s-t|≤1) :
      (∫ x,(ℓ x s-ℓ x t)^2 ∂law p)≤K*Cusp.criticalGauge |s-t| := by
    rcases lt_trichotomy s t with h|rfl|h
    · rw [abs_of_neg (sub_neg.mpr h),neg_sub] at hd ⊢
      unfold Cusp.criticalGauge
      have hh := (hinc s t h hd).2
      rw [log_div one_ne_zero (sub_pos.mpr h).ne',log_one,zero_sub] at hh
      simpa [sub_eq_add_neg,mul_assoc] using hh
    · simp [Cusp.criticalGauge_zero]
    · have he (x : ℝ) : (ℓ x s-ℓ x t)^2=(ℓ x t-ℓ x s)^2 := by ring
      simp_rw [he]
      rw [abs_of_pos (sub_pos.mpr h)] at hd ⊢
      unfold Cusp.criticalGauge
      have hh := (hinc t s h hd).2
      rw [log_div one_ne_zero (sub_pos.mpr h).ne',log_one,zero_sub] at hh
      simpa [sub_eq_add_neg,mul_assoc] using hh
  let J := joinCriticalI p 1
  have hJ : 0<J := by unfold J joinCriticalI; have h : 0<density p p.2.1 := exp_pos _; positivity
  have htight := (join_critical_rate hp hv sample m hm).2
  apply RateupCriticalLinearization.critical_mle_linearization_from_contrasts hA hK hJ sample ℓ m hm htight (fun t ↦ logDensity_measurable _) hobs habs hnorm hI
  intro s t
  have H := join_critical_difference hp hv s t
  have he : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/8)*2*(s-t)^2=2*J*(s-t)^2 := by unfold J joinCriticalI; ring
  have ht : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/4*(s-t)^2)=2*J*(s-t)^2 := by
    unfold J joinCriticalI
    ring
  rw [ht] at H
  exact H



end Asymptotics.RateupSgedLinearization
end
