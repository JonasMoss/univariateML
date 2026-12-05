module

public import Asymptotics.Families.SgedFixedSkewCuspProfile
public import Asymptotics.Families.GedCuspNuisance
import Mathlib.Basic.NNReal.Basic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity density law density_pos density_measurable logDensity_measurable)

/-- The full signed two-piece observation has the same power-loss
moments as a symmetric GED at held shape; the side weights cancel. -/
theorem loss_pow_moment {q : Parameter} (hq : q∈domain) (k : ℕ) :
    (∫ x,loss x q^k ∂law q) = Gamma (((k:ℝ)*q.1+1)/q.1)/Gamma (1/q.1) := by
  have hv := hq.1
  have hl := hq.2.1
  have hr := hq.2.2
  let f (y : ℝ) := (loss (y+q.2.1) q)^k * exp (-loss (y+q.2.1) q)
  let K := (k:ℝ)*q.1
  have hk : -1<K := by
    have h : 0≤K := by dsimp [K]; positivity
    linarith
  have hright : (∫ y in Ioi (0:ℝ), f y) =
      q.2.2.2*(1/q.1)*Gamma ((K+1)/q.1) := by
    rw [← right_standardized_moment hv hr hk]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : q.2.1<y+q.2.1 := by linarith [show 0<y from hy]
    unfold f
    rw [loss_right hq h.le,add_sub_cancel_right,
      ← rpow_natCast ((y/q.2.2.2)^q.1) k,← rpow_mul (div_nonneg hy.le hr.le)]
    rw [mul_comm q.1 (k:ℝ)]
  have hleft : (∫ y in Iio (0:ℝ), f y) =
      q.2.2.1*(1/q.1)*Gamma ((K+1)/q.1) := by
    have hn : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
      ⟨measurable_neg,Measure.map_neg_eq_self volume⟩
    have he : (fun x : ℝ ↦ -x) ⁻¹' Ioi (0:ℝ) = Iio 0 := by ext x; simp
    have hh := hn.setIntegral_preimage_emb (Homeomorph.neg ℝ).measurableEmbedding
      (s := Ioi (0:ℝ)) (fun y ↦ f (-y))
    rw [he] at hh
    simp only [neg_neg] at hh
    rw [hh,← right_standardized_moment hv hl hk]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : -y+q.2.1<q.2.1 := by linarith [show 0<y from hy]
    change (loss (-y+q.2.1) q)^k*exp (-loss (-y+q.2.1) q) = _
    rw [loss_left hq h.le,show q.2.1-(-y+q.2.1)=y by ring,
      ← rpow_natCast ((y/q.2.2.1)^q.1) k,← rpow_mul (div_nonneg hy.le hl.le)]
    rw [mul_comm q.1 (k:ℝ)]
  have hleft' : (∫ y in Iic (0:ℝ), f y) =
      q.2.2.1*(1/q.1)*Gamma ((K+1)/q.1) := by
    rw [integral_Iic_eq_integral_Iio]
    exact hleft
  have hgk : 0<Gamma ((K+1)/q.1) := Gamma_pos_of_pos (div_pos (by linarith) hv)
  have hir : IntegrableOn f (Ioi 0) := Integrable.of_integral_ne_zero
    (hright.trans_ne (mul_ne_zero (mul_ne_zero hr.ne' (one_div_ne_zero hv.ne')) hgk.ne'))
  have hil : IntegrableOn f (Iic 0) := Integrable.of_integral_ne_zero
    (hleft'.trans_ne (mul_ne_zero (mul_ne_zero hl.ne' (one_div_ne_zero hv.ne')) hgk.ne'))
  have hu := setIntegral_union (μ := (volume : Measure ℝ))
    (disjoint_left.mpr (fun x hx hy ↦ (not_lt_of_ge hx) hy)) measurableSet_Ioi hil hir
  rw [Iic_union_Ioi,Measure.restrict_univ,hleft',hright] at hu
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable q).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos q _).le,smul_eq_mul]
  have htrans := (measurePreserving_add_right (volume : Measure ℝ) q.2.1).integral_comp
    (Homeomorph.addRight q.2.1).measurableEmbedding (fun x ↦ density q x*loss x q^k)
  rw [← htrans]
  have he (y : ℝ) : density q (y+q.2.1)*loss (y+q.2.1) q^k =
      (width q*Gamma (1+1/q.1))⁻¹*f y := by
    rw [density_eq hq]
    unfold f
    ring
  simp only [he]
  rw [integral_const_mul,hu,add_comm 1 _,Gamma_add_one (one_div_ne_zero hv.ne')]
  unfold width K
  field_simp [hv.ne',(Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']
  <;> ring

noncomputable def logMultiplierScore (p : Parameter) (x : ℝ) := p.1*loss x p-1

theorem logMultiplierScore_moments {p : Parameter} (hp : p∈domain) :
    MemLp (logMultiplierScore p) 2 (law p) ∧
    (∫ x,logMultiplierScore p x ∂law p)=0 ∧
    (∫ x,logMultiplierScore p x^2 ∂law p)=p.1 := by
  let := probability hp
  let v := p.1
  let U := fun x : ℝ ↦ loss x p
  have hv : 0<v := hp.1
  have hq : 0<1/v := one_div_pos.mpr hv
  have hG : 0<Gamma (1/v) := Gamma_pos_of_pos hq
  have hE : (∫ x,U x ∂law p)=1/v := by
    have h := loss_pow_moment hp 1
    norm_num only [Nat.cast_one,one_mul,pow_one] at h
    change (∫ x,U x ∂law p)=Gamma ((v+1)/v)/Gamma (1/v) at h
    rw [h,show (v+1)/v=1/v+1 by field_simp; ring,Gamma_add_one hq.ne']
    field_simp [hG.ne']
  have hE2 : (∫ x,U x^2 ∂law p)=(1+v)/v^2 := by
    rw [loss_pow_moment hp 2]
    norm_num only [Nat.cast_ofNat]
    change Gamma ((2*v+1)/v)/Gamma (1/v)=(1+v)/v^2
    rw [show (2*v+1)/v=(1/v+1)+1 by field_simp; ring,
      Gamma_add_one (by positivity : 1/v+1≠0),Gamma_add_one hq.ne']
    field_simp [hG.ne']
  have hU : Integrable U (law p) := Integrable.of_integral_ne_zero (hE.trans_ne hq.ne')
  have hU2 : Integrable (fun x ↦ U x^2) (law p) :=
    Integrable.of_integral_ne_zero (hE2.trans_ne (by positivity))
  have hM : MemLp U 2 (law p) :=
    (memLp_two_iff_integrable_sq (by unfold U loss; fun_prop)).mpr hU2
  have hS : MemLp (logMultiplierScore p) 2 (law p) := (hM.const_mul v).sub (memLp_const _)
  have hmean : (∫ x,logMultiplierScore p x ∂law p)=0 := by
    change (∫ x,v*U x-1 ∂law p)=0
    rw [integral_sub (hU.const_mul _) (integrable_const _),integral_const_mul,hE,integral_const]
    simp
    field_simp
    norm_num
  have hs (x : ℝ) : logMultiplierScore p x^2=v^2*U x^2-2*v*U x+1 := by unfold logMultiplierScore U v; ring
  have h2 : (∫ x,logMultiplierScore p x^2 ∂law p)=v := by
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

theorem logMultiplierScore_clt {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (normalizedScore sample (logMultiplierScore p)) atTop id
      (fun _ ↦ P) (gaussianReal 0 p.1.toNNReal) := by
  let := probability hp
  obtain ⟨hLp,hm,h2⟩ := logMultiplierScore_moments hp
  let f := logMultiplierScore p
  have hf : Measurable f := by unfold f logMultiplierScore loss; fun_prop
  let X : ℕ → Ω → ℝ := fun i ω ↦ f (sample.obs i ω)
  have hmean : (∫ ω,X 0 ω ∂P)=0 :=
    ((sample.law 0).integral_comp hLp.aestronglyMeasurable).trans hm
  have hV : Var[X 0;P]=p.1 := by
    have hvar : Var[X 0;P]=Var[f;law p] := by
      change Var[f ∘ sample.obs 0; P]=_
      rw [← variance_map hf.aemeasurable (sample.law 0).aemeasurable,(sample.law 0).map_eq]
    rw [hvar,variance_of_integral_eq_zero hLp.aemeasurable hm]
    exact h2
  have hG : HasLaw id (gaussianReal 0 Var[X 0;P].toNNReal) (gaussianReal 0 p.1.toNNReal) :=
    ⟨measurable_id.aemeasurable,by rw [Measure.map_id,hV]⟩
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((sample.law 0).memLp_comp hLp)
    (sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)) (fun i ↦ (sample.identDistrib i 0).comp hf)
  change TendstoInDistribution (fun (n:ℕ) ω ↦ (sqrt n)⁻¹*
    (∑ i ∈ Finset.range n,X i ω-(n:ℝ)*(∫ ω,X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at h
  rw [hmean] at h
  refine h.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,X,f,smul_eq_mul]

theorem joint_multiplier_power_clt_of_gain {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p)
      {q | 0<q.2} m)
    (hgain : BoundedInProbability P (fun n w ↦
      sampleLogLikelihood sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w (m.estimate n w).1 -
      sampleLogLikelihood sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) n w p.2.1)) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2^p.1-1)) atTop id (fun _ ↦ P)
      (gaussianReal 0 p.1.toNNReal) := by
  let ℓ := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  let G := fun n w ↦ sampleLogLikelihood sample ℓ n w (m.estimate n w).1 -
    sampleLogLikelihood sample ℓ n w p.2.1
  let V := fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).2^p.1-1)
  have hG := Cusp.bounded_div_rootN_negligible (G:=G) hgain
  have hCLT := logMultiplierScore_clt hp sample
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
  apply limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (by
      unfold V
      have hm' : Measurable (fun w ↦ (m.estimate n w).2) := (m.measurable_estimate n).snd
      have hpow : Measurable (fun x : ℝ ↦ x^p.1) := by fun_prop
      exact (((hpow.comp hm').sub_const _).const_mul _).aemeasurable : AEMeasurable (V n) P))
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

theorem joint_multiplier_power_clt {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p)
      {q | 0<q.2} m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*
      ((m.estimate n w).2^p.1-1)) atTop id (fun _ ↦ P)
      (gaussianReal 0 p.1.toNNReal) := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  have ha : MaximizesInProbability sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ a :=
    joint_join_maximizes hp sample m hm
  apply joint_multiplier_power_clt_of_gain hp sample m hm
  rcases hv.lt_or_eq with h|h
  · exact (join_subcritical_rate_gain hp h sample a ha).2.2
  · exact (join_critical_rate_gain hp h sample a ha).2.2

/-- Fixed-skew common scale has an ordinary root-n marginal limit
even under joint cusp-location estimation. For reported σ, multiply
this scale multiplier by the true σ. -/
theorem joint_multiplier_clt {p : Parameter} (hp : p∈domain) (hv : p.1≤1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (scaledCriterion p) {q | 0<q.2} m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).2-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/p.1).toNNReal) := by
  let v := p.1
  have hv0 : 0<v := hp.1
  let mp : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (m.estimate n w).2^v,fun n ↦ by
      have hpow : Measurable (fun x : ℝ ↦ x^v) := by fun_prop
      exact hpow.comp (m.measurable_estimate n).snd⟩
  have hP : TendstoInDistribution (rootNError mp.estimate 1) atTop id
      (fun _ ↦ P) (gaussianReal 0 v.toNNReal) := joint_multiplier_power_clt hp hv sample m hm
  let φ : ℝ→ℝ := fun x ↦ x^v⁻¹
  have hd : HasDerivAt φ (1/v) 1 := by
    simpa [φ,one_div] using (hasDerivAt_rpow_const (Or.inl (one_ne_zero : (1:ℝ)≠0)) (p:=v⁻¹))
  have hmeas : Measurable φ := by unfold φ; fun_prop
  have hlim := (ScalarRegular.delta_scalar (m:=mp) hd hmeas hP).2
  have hφ1 : φ 1=1 := by simp [φ]
  let D : NNReal := ⟨(1/v)^2,sq_nonneg _⟩
  have hvar : D*v.toNNReal = (1/v).toNNReal := by
    apply NNReal.eq
    rw [NNReal.coe_mul,Real.coe_toNNReal _ hv0.le,Real.coe_toNNReal _ (by positivity : 0≤1/v)]
    change (1/v)^2*v=1/v
    field_simp
  rw [hφ1,hvar] at hlim
  let a := fun (n:ℕ) w ↦ sqrt (n:ℝ)*((m.estimate n w).2-1)
  have herr : TendstoInMeasure P (fun n w ↦ a n w -
      rootNError (fun n ↦ φ ∘ mp.estimate n) 1 n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hfit
    have hw' : 0<(m.estimate n w).2 := hfit.1
    have he : φ (mp.estimate n w)=(m.estimate n w).2 := by
      dsimp [φ,mp]
      rw [rpow_rpow_inv hw'.le hv0.ne']
    change ε≤dist (a n w-rootNError (fun n ↦ φ ∘ mp.estimate n) 1 n w) 0 at hw
    simp only [a,rootNError,Function.comp_apply,he,smul_eq_mul,sub_self,dist_self] at hw
    exact hε.not_ge hw
  apply limit_of_sub_tendstoInMeasure hlim
    (fun n ↦ (((m.measurable_estimate n).snd.sub_const 1).const_mul _).aemeasurable) herr

end Asymptotics.SgedSubunit
end
