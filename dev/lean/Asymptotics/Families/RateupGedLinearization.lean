module

public import Asymptotics.Families.GedCuspNuisance
import all Asymptotics.Families.GedCuspNuisance
public import Asymptotics.Families.RateupCriticalLinearization
import all Asymptotics.Families.CuspCriticalReportedLimit

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.RateupGedLinearization
open Asymptotics.GedSubunit
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem joint_width_power_linearization_of_gain {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m)
    (hgain : BoundedInProbability P (fun n w ↦
      sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w (m.estimate n w).1 -
      sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w p.1)) :
    TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2^p.2.2/p.2.1^p.2.2-1)-normalizedScore sample (logWidthScore p) n w) atTop (fun _ ↦ 0) := by
  let ℓ := fun x t ↦ logDensity x (t,p.2.1,p.2.2)
  let G := fun n w ↦ sampleLogLikelihood sample ℓ n w (m.estimate n w).1 -
    sampleLogLikelihood sample ℓ n w p.1
  let V := fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).2^p.2.2/p.2.1^p.2.2-1)
  have hG := Cusp.bounded_div_rootN_negligible (G:=G) hgain
  have hlinear (n : ℕ) (hn : 0<n) (w : Ω)
      (hok : m.estimate n w ∈ {q : ℝ × ℝ | 0<q.2})
      (hmax : IsMaxOn (sampleLogLikelihood sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) n w)
        {q | 0<q.2} (m.estimate n w)) :
      V n w-normalizedScore sample (logWidthScore p) n w = -p.2.2*(G n w/sqrt (n:ℝ)) := by
    let t := (m.estimate n w).1
    let b := (m.estimate n w).2
    have hb : 0<b := hok
    have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    let x := fun i : Fin n ↦ sample.obs i w
    have hmax' : IsMaxOn (fun u ↦ finLogLikelihood logDensity x (t,u,p.2.2)) (Ioi 0) b := by
      intro u hu
      have h := hmax (show (t,u)∈{q : ℝ × ℝ | 0<q.2} from hu)
      change sampleLogLikelihood sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) n w (t,u) ≤
        sampleLogLikelihood sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) n w (t,b) at h
      rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h
      exact h
    have hbw := width_power_at_max hn x hp.2 hb hmax'
    have hsum (u : ℝ) : ∑ i ∈ Finset.range n,(|sample.obs i w-u|/p.2.1)^p.2.2 =
        (∑ i : Fin n, |x i-u|^p.2.2)/p.2.1^p.2.2 := by
      simp_rw [div_rpow (abs_nonneg _) hp.1.le]
      rw [← Finset.sum_div]
      congr 1
      exact (Fin.sum_univ_eq_sum_range (fun i ↦ |sample.obs i w-u|^p.2.2) n).symm
    have hgainEq : G n w =
        (∑ i ∈ Finset.range n,(|sample.obs i w-p.1|/p.2.1)^p.2.2) -
          ∑ i ∈ Finset.range n,(|sample.obs i w-t|/p.2.1)^p.2.2 := by
      unfold G sampleLogLikelihood ℓ
      change (∑ i ∈ Finset.range n, (-log (2*p.2.1*Gamma (1+1/p.2.2))-
        (|sample.obs i w-t|/p.2.1)^p.2.2)) -
        (∑ i ∈ Finset.range n,(-log (2*p.2.1*Gamma (1+1/p.2.2))-
        (|sample.obs i w-p.1|/p.2.1)^p.2.2)) = _
      simp only [Finset.sum_sub_distrib]
      ring
    have hwpos := (rpow_pos_of_pos hp.1 p.2.2).ne'
    have hspos := (sqrt_pos_of_pos hn0).ne'
    unfold V normalizedScore logWidthScore
    simp only [smul_eq_mul,Finset.sum_sub_distrib,Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one]
    rw [show (m.estimate n w).2=b by rfl,hbw,hgainEq,hsum t]
    rw [← Finset.mul_sum]
    field_simp [hn0.ne',hwpos,hspos]
    rw [sq_sqrt hn0.le]
    ring
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have htail := (tendstoInMeasure_iff_dist.mp hG (ε/p.2.2) (by have := hp.2; positivity))
  have hsum := hm.add htail
  simp only [add_zero] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let BadF : Set Ω := {w | ¬ (m.estimate n w ∈ {q : ℝ × ℝ | 0<q.2} ∧
    IsMaxOn (sampleLogLikelihood sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) n w)
      {q | 0<q.2} (m.estimate n w))}
  let BadG := {w | ε/p.2.2≤dist (G n w/sqrt (n:ℝ)) 0}
  refine (measure_mono (t := BadF ∪ BadG) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hb
  have hf : ¬ w∈BadF := fun h ↦ hb (Or.inl h)
  have hok : m.estimate n w ∈ {q : ℝ × ℝ | 0<q.2} ∧
    IsMaxOn (sampleLogLikelihood sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) n w)
      {q | 0<q.2} (m.estimate n w) := by exact not_not.mp hf
  change ε≤dist (V n w-normalizedScore sample (logWidthScore p) n w) 0 at hw
  rw [Real.dist_eq,sub_zero,hlinear n hn w hok.1 hok.2,abs_mul,abs_neg,abs_of_pos hp.2] at hw
  apply hb (Or.inr ?_)
  change ε/p.2.2≤dist (G n w/sqrt (n:ℝ)) 0
  rw [Real.dist_eq,sub_zero]
  exact (div_le_iff₀ hp.2).mpr (by linarith)

theorem joint_width_power_linearization {p : Parameter} (hp : p∈domain) (hv : p.2.2≤1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2^p.2.2/p.2.1^p.2.2-1)-normalizedScore sample (logWidthScore p) n w) atTop (fun _ ↦ 0) := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ a :=
    joint_location_maximizes hp sample m hm
  apply joint_width_power_linearization_of_gain hp sample m hm
  rcases hv.lt_or_eq with h|h
  · exact (location_subcritical_rate_gain hp h sample a ha).2.2
  · exact (location_critical_rate_gain hp h sample a ha).2.2

theorem location_critical_mle_linearization {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    TendstoInMeasure P (fun n w ↦ Endpoint.criticalRate n*(m.estimate n w-p.1) -
      Cusp.centeredUnitContrast sample (fun n t x ↦ logDensity x (p.1+Cusp.criticalStep n*t,p.2.1,p.2.2)-logDensity x p) n w/locationCriticalI p 1)
      atTop (fun _ ↦ 0) := by
  let := law_isProbabilityMeasure hp
  let ℓ := fun x t ↦ logDensity x (t,p.2.1,p.2.2)
  let a := p.2.1^(-p.2.2)
  let A := |a|+|a|
  have ha : 0<a := rpow_pos_of_pos hp.1 _
  have hA : 0<A := by dsimp [A]; positivity
  obtain ⟨K,hK,hinc⟩ := critical_location_increment hp hv
  have hobs (x : ℝ) : Continuous (ℓ x) := by
    change Continuous (fun t ↦ -log (2*p.2.1*Gamma (1+1/p.2.2))-(|x-t|/p.2.1)^p.2.2)
    exact continuous_const.sub ((continuous_rpow_const hp.2.le).comp
      ((continuous_const.sub continuous_id).abs.div_const _))
  have habs (s t x : ℝ) : |ℓ x s-ℓ x t|≤A*sqrt |s-t| := by
    have he : ℓ x s-ℓ x t =
        -(Cusp.criticalKernel a a (x-s)-Cusp.criticalKernel a a (x-t)) := by
      dsimp [ℓ,a]
      rw [logDensity_twoPiece hp,logDensity_twoPiece hp,
        Cusp.criticalKernel_eq_twoPiece,Cusp.criticalKernel_eq_twoPiece,hv]
      ring
    rw [he,abs_neg]
    have h := Cusp.criticalKernel_abs_increment a a (x-s) (x-t)
    rw [show x-s-(x-t)=t-s by ring,abs_sub_comm t s] at h
    exact h
  have hnorm (t : ℝ) : (∫ x, exp (ℓ x t-ℓ x p.1) ∂law p)=1 :=
    Cusp.exp_contrast_normalized (measurable_logDensity p)
      (integral_density (show (t,p.2.1,p.2.2)∈domain from hp))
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
  let J := locationCriticalI p 1
  have hJ : 0<J := by unfold J locationCriticalI; have h : 0<density p p.1 := exp_pos _; positivity
  have htight := (location_critical_rate hp hv sample m hm).2
  apply RateupCriticalLinearization.critical_mle_linearization_from_contrasts hA hK hJ sample ℓ m hm htight (fun t ↦ measurable_logDensity _) hobs habs hnorm hI
  intro s t
  have H := location_critical_difference hp hv s t
  have he : (((p.2.1^(-p.2.2))^2+(p.2.1^(-p.2.2))^2)*density p p.1/8)*2*(s-t)^2=2*J*(s-t)^2 := by unfold J locationCriticalI; ring
  have ht : (((p.2.1^(-p.2.2))^2+(p.2.1^(-p.2.2))^2)*density p p.1/4*(s-t)^2)=2*J*(s-t)^2 := by
    unfold J locationCriticalI
    ring
  rw [ht] at H
  exact H



end Asymptotics.RateupGedLinearization
end
