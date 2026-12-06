module

public import Asymptotics.Families.GedSubcriticalRate
public import Asymptotics.Families.CuspCriticalFamilies
public import Asymptotics.Reparam.Delta
public import Asymptotics.Families.DiscreteGammaRegular
import Mathlib.Basic.NNReal.Basic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.GedSubunit

/-- Finite-information score for log kernel width (also log reported sd)
when the location is fixed. -/
noncomputable def logWidthScore (p : Parameter) (x : ℝ) :=
  p.2.2*(|x-p.1|/p.2.1)^p.2.2-1

theorem logWidthScore_moments {p : Parameter} (hp : p∈domain) :
    MemLp (logWidthScore p) 2 (law p) ∧
    (∫ x,logWidthScore p x ∂law p)=0 ∧
    (∫ x,logWidthScore p x^2 ∂law p)=p.2.2 := by
  let := law_isProbabilityMeasure hp
  let v := p.2.2
  let U := fun x : ℝ ↦ (|x-p.1|/p.2.1)^v
  have hv : 0<v := hp.2
  have hq : 0<1/v := one_div_pos.mpr hv
  have hG : 0<Gamma (1/v) := Gamma_pos_of_pos hq
  have hU : Integrable U (law p) := integrable_abs_standardized_rpow hp (by linarith)
  have hE : (∫ x,U x ∂law p)=1/v := by
    unfold U
    rw [integral_abs_standardized_rpow hp (by linarith : -1<v)]
    change Gamma ((v+1)/v)/Gamma (1/v)=1/v
    rw [show (v+1)/v=1/v+1 by field_simp; ring, Gamma_add_one hq.ne']
    field_simp [hG.ne']
  have hUsq (x : ℝ) : U x^2=(|x-p.1|/p.2.1)^(2*v) := by
    unfold U
    rw [← rpow_natCast _ 2,← rpow_mul (div_nonneg (abs_nonneg _) hp.1.le)]
    norm_num
    ring_nf
  have hU2 : Integrable (fun x ↦ U x^2) (law p) := by
    simp_rw [hUsq]
    exact integrable_abs_standardized_rpow hp (by linarith)
  have hE2 : (∫ x,U x^2 ∂law p)=(1+v)/v^2 := by
    simp_rw [hUsq]
    rw [integral_abs_standardized_rpow hp (by linarith : -1<2*v)]
    change Gamma ((2*v+1)/v)/Gamma (1/v)=(1+v)/v^2
    rw [show (2*v+1)/v=(1/v+1)+1 by field_simp; ring,
      Gamma_add_one (by positivity : 1/v+1≠0),Gamma_add_one hq.ne']
    field_simp [hG.ne']
  have hM : MemLp U 2 (law p) :=
    (memLp_two_iff_integrable_sq (by unfold U; fun_prop)).mpr hU2
  have hS : MemLp (logWidthScore p) 2 (law p) := (hM.const_mul v).sub (memLp_const _)
  have hmean : (∫ x,logWidthScore p x ∂law p)=0 := by
    change (∫ x,v*U x-1 ∂law p)=0
    rw [integral_sub (hU.const_mul _) (integrable_const _),integral_const_mul,hE,integral_const]
    simp
    field_simp
    norm_num
  have hs (x : ℝ) : logWidthScore p x^2=v^2*U x^2 - 2*v*U x+1 := by
    unfold logWidthScore U v
    ring
  have h2 : (∫ x,logWidthScore p x^2 ∂law p)=v := by
    simp_rw [hs]
    have hI1 := integral_add ((hU2.const_mul (v^2)).sub (hU.const_mul (2*v))) (integrable_const (1:ℝ))
    simp only [Pi.sub_apply] at hI1
    have hI2 := integral_sub (hU2.const_mul (v^2)) (hU.const_mul (2*v))
    rw [hI1,hI2,integral_const_mul,integral_const_mul,hE,hE2,integral_const]
    simp
    field_simp
    ring
  exact ⟨hS,hmean,h2⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem logWidthScore_clt {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (normalizedScore sample (logWidthScore p)) atTop id
      (fun _ ↦ P) (gaussianReal 0 p.2.2.toNNReal) := by
  let := law_isProbabilityMeasure hp
  obtain ⟨hLp,hm,h2⟩ := logWidthScore_moments hp
  let f := logWidthScore p
  have hf : Measurable f := by unfold f logWidthScore; fun_prop
  let X : ℕ → Ω → ℝ := fun i ω ↦ f (sample.obs i ω)
  have hmean : (∫ ω,X 0 ω ∂P)=0 :=
    ((sample.law 0).integral_comp hLp.aestronglyMeasurable).trans hm
  have hV : Var[X 0;P]=p.2.2 := by
    have hvar : Var[X 0;P]=Var[f;law p] := by
      change Var[f ∘ sample.obs 0; P]=_
      rw [← variance_map hf.aemeasurable (sample.law 0).aemeasurable,(sample.law 0).map_eq]
    rw [hvar,variance_of_integral_eq_zero hLp.aemeasurable hm]
    exact h2
  have hG : HasLaw id (gaussianReal 0 Var[X 0;P].toNNReal) (gaussianReal 0 p.2.2.toNNReal) :=
    ⟨measurable_id.aemeasurable,by rw [Measure.map_id,hV]⟩
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((sample.law 0).memLp_comp hLp)
    (sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)) (fun i ↦ (sample.identDistrib i 0).comp hf)
  change TendstoInDistribution (fun (n:ℕ) ω ↦ (sqrt n)⁻¹*
    (∑ i ∈ Finset.range n,X i ω-(n:ℝ)*(∫ ω,X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at h
  rw [hmean] at h
  refine h.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,X,f,smul_eq_mul]

/-- Root-n power-width linearization at a genuine joint maximizer.
The only stochastic input is the O_P(1) profile gain, proved above
for both held-shape cusp regimes. -/
theorem joint_width_power_clt_of_gain {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m)
    (hgain : BoundedInProbability P (fun n w ↦
      sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w (m.estimate n w).1 -
      sampleLogLikelihood sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) n w p.1)) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2^p.2.2/p.2.1^p.2.2-1)) atTop id (fun _ ↦ P)
      (gaussianReal 0 p.2.2.toNNReal) := by
  let ℓ := fun x t ↦ logDensity x (t,p.2.1,p.2.2)
  let G := fun n w ↦ sampleLogLikelihood sample ℓ n w (m.estimate n w).1 -
    sampleLogLikelihood sample ℓ n w p.1
  let V := fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).2^p.2.2/p.2.1^p.2.2-1)
  have hG := Cusp.bounded_div_rootN_negligible (G:=G) hgain
  have hCLT := logWidthScore_clt hp sample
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
  apply limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (by
      unfold V
      have hm' : Measurable (fun w ↦ (m.estimate n w).2) := (m.measurable_estimate n).snd
      have hpow : Measurable (fun x : ℝ ↦ x^p.2.2) := by fun_prop
      exact ((((hpow.comp hm').div_const _).sub_const _).const_mul _).aemeasurable : AEMeasurable (V n) P))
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

theorem joint_width_power_clt {p : Parameter} (hp : p∈domain) (hv : p.2.2≤1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2^p.2.2/p.2.1^p.2.2-1)) atTop id (fun _ ↦ P)
      (gaussianReal 0 p.2.2.toNNReal) := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ a :=
    joint_location_maximizes hp sample m hm
  apply joint_width_power_clt_of_gain hp sample m hm
  rcases hv.lt_or_eq with h|h
  · exact (location_subcritical_rate_gain hp h sample a ha).2.2
  · exact (location_critical_rate_gain hp h sample a ha).2.2

/-- The reported standard deviation has its regular marginal Gaussian
limit even while the location is fitted at a cusp. Its information is
ν/σ². Independence from the fast location limit is a separate claim. -/
theorem joint_reported_sd_clt {p : Parameter} (hp : p∈domain) (hv : p.2.2≤1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    let σ := p.2.1*UnivariateML.Ged.sdFactor p.2.2
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2*UnivariateML.Ged.sdFactor p.2.2-σ)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2/p.2.2).toNNReal) := by
  intro σ
  let v := p.2.2
  let b := p.2.1
  let f := UnivariateML.Ged.sdFactor v
  have hv0 : 0<v := hp.2
  have hb : 0<b := hp.1
  have hf : 0<f := by
    unfold f UnivariateML.Ged.sdFactor
    exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (by positivity))
      (Gamma_pos_of_pos (by positivity)))
  have hσ : 0<σ := mul_pos hb hf
  let mp : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).2^v/b^v,fun n ↦ by
      have hpow : Measurable (fun x : ℝ ↦ x^v) := by fun_prop
      exact (hpow.comp (m.measurable_estimate n).snd).div_const _⟩
  have hP : TendstoInDistribution (rootNError mp.estimate 1) atTop id
      (fun _ ↦ P) (gaussianReal 0 v.toNNReal) := joint_width_power_clt hp hv sample m hm
  let φ : ℝ→ℝ := fun x ↦ σ*x^v⁻¹
  have hd : HasDerivAt φ (σ/v) 1 := by
    have hh := (hasDerivAt_rpow_const (Or.inl (one_ne_zero : (1:ℝ)≠0)) (p:=v⁻¹)).const_mul σ
    simpa [φ,div_eq_mul_inv] using hh
  have hmeas : Measurable φ := by unfold φ; fun_prop
  have hlim := (ScalarRegular.delta_scalar (m:=mp) hd hmeas hP).2
  have hφ1 : φ 1=σ := by simp [φ]
  let D : NNReal := ⟨(σ/v)^2,sq_nonneg _⟩
  have hvar : D*v.toNNReal = (σ^2/v).toNNReal := by
    apply NNReal.eq
    rw [NNReal.coe_mul,Real.coe_toNNReal _ hv0.le,Real.coe_toNNReal _ (by positivity : 0≤σ^2/v)]
    change (σ/v)^2*v=σ^2/v
    field_simp
  rw [hφ1,hvar] at hlim
  let a := fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).2*f-σ)
  have herr : TendstoInMeasure P (fun n w ↦ a n w -
      rootNError (fun n ↦ φ ∘ mp.estimate n) σ n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hfit
    have hw' : 0<(m.estimate n w).2 := hfit.1
    have he : φ (mp.estimate n w)=(m.estimate n w).2*f := by
      dsimp [φ,mp]
      rw [← div_rpow hw'.le hb.le,rpow_rpow_inv (div_nonneg hw'.le hb.le) hv0.ne']
      change b*f*((m.estimate n w).2/b)=_
      field_simp [hb.ne']
    change ε≤dist (a n w-rootNError (fun n ↦ φ ∘ mp.estimate n) σ n w) 0 at hw
    simp only [a,rootNError,Function.comp_apply,he,smul_eq_mul,sub_self,dist_self] at hw
    exact hε.not_ge hw
  apply limit_of_sub_tendstoInMeasure hlim
    (fun n ↦ ((((m.measurable_estimate n).snd.mul_const f).sub_const σ).const_mul _).aemeasurable) herr

end Asymptotics.GedSubunit
end
