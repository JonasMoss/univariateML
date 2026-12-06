module

public import Asymptotics.Families.CuspCriticalEquivalent
public import Asymptotics.Families.CuspSubcriticalCovariance
public import Asymptotics.Families.CuspLocalExperiment
public import Asymptotics.Families.CuspCriticalFamilies
public import Asymptotics.Families.GedCuspL2
public import Asymptotics.Families.SgedSubunitShift
import all Asymptotics.Families.CuspCriticalEquivalent
import all Asymptotics.Families.CuspSubcriticalCovariance
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Cusp

noncomputable def subcriticalStep (v : ℝ) (n : ℕ) := (n:ℝ)^(-(2*v+1)⁻¹)
noncomputable def criticalStep (n : ℕ) := (Endpoint.criticalRate n)⁻¹

theorem subcriticalStep_pos {v : ℝ} {n : ℕ} (hn : 0<n) : 0<subcriticalStep v n :=
  rpow_pos_of_pos (Nat.cast_pos.mpr hn) _

theorem subcriticalStep_tendsto {v : ℝ} (hv : 0<v) :
    Tendsto (subcriticalStep v) atTop (𝓝[>] 0) := by
  apply tendsto_nhdsWithin_iff.mpr
  refine ⟨?_,?_⟩
  · exact (tendsto_rpow_neg_atTop (inv_pos.mpr (by linarith : 0<2*v+1))).comp tendsto_natCast_atTop_atTop
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact subcriticalStep_pos hn

theorem subcriticalStep_normalization {v : ℝ} (hv : 0<v) :
    ∀ᶠ n : ℕ in atTop, (n:ℝ)*(subcriticalStep v n)^(2*v+1)=1 := by
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hq : 2*v+1≠0 := by linarith
  unfold subcriticalStep
  rw [← rpow_mul hn'.le,neg_mul,inv_mul_cancel₀ hq, rpow_neg_one,mul_inv_cancel₀ hn'.ne']

theorem criticalStep_tendsto : Tendsto criticalStep atTop (𝓝[>] 0) := by
  apply tendsto_nhdsWithin_iff.mpr
  exact ⟨Endpoint.criticalRate_atTop.inv_tendsto_atTop,
    (Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop 0)).mono (fun _ h ↦ inv_pos.mpr h)⟩

theorem criticalStep_normalization :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(criticalStep n)^2*log (1/criticalStep n)) atTop (𝓝 (1/2)) := by
  have hl := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have h := (Real.isLittleO_log_id_atTop.tendsto_div_nhds_zero.comp hl).const_mul (1/2:ℝ)
  have H := h.const_add (1/2:ℝ)
  simp only [mul_zero,add_zero] at H
  apply H.congr'
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
  have hn0 : 0<(n:ℝ) := by linarith
  have hln := log_pos hn'
  unfold criticalStep Endpoint.criticalRate
  simp only [one_div,inv_inv,inv_pow,sq_sqrt (mul_nonneg hn0.le hln.le),
    log_sqrt (mul_nonneg hn0.le hln.le),log_mul hn0.ne' hln.ne']
  dsimp only [Function.comp_apply,id_eq]
  field_simp [hn0.ne',hln.ne']
  <;> ring

theorem subcritical_constant_pos {v : ℝ} (hv : 0<v) (hv2 : v<1/2)
    {a b : ℝ} (hb : 0<b) :
    0<∫ x,(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2 := by
  apply integral_pos_of_integrable_nonneg_ne_zero
    (((twoPiecePower_continuous hv a b).comp (continuous_id.add continuous_const)).sub
      (twoPiecePower_continuous hv a b) |>.pow 2)
    (twoPiecePower_unit_sq_integrable hv hv2 a b) (fun _ ↦ sq_nonneg _) (x:=0)
  simp [twoPiecePower,positivePower,zero_rpow hv.ne',hb.ne']

end Asymptotics.Cusp

namespace Asymptotics.GedSubunit
open Cusp

theorem location_subcritical_covariance {p : Parameter} (hp : p∈domain)
    (hv : p.2.2<1/2) (s t : ℝ) :
    Tendsto (fun h : ℝ ↦ (∫ x,
      (logDensity x (p.1+h*s,p.2.1,p.2.2)-logDensity x p)*
      (logDensity x (p.1+h*t,p.2.1,p.2.2)-logDensity x p) ∂law p)/h^(2*p.2.2+1))
      (𝓝[>] 0) (𝓝 (density p p.1*
      ((|s|^(2*p.2.2+1)+|t|^(2*p.2.2+1)-|s-t|^(2*p.2.2+1))/2 *
        ∫ x,(twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) (x+1)-
          twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) x)^2))) := by
  let A := p.2.1^(-p.2.2)
  let B := p.2.1^(-p.2.2)
  have H := subcritical_covariance_equivalent hp.2 hv A B p.1 s t
    (measurable_density p) (continuous_exp.comp (continuous_logDensity_obs hp)).continuousAt
    (fun x ↦ (exp_pos _).le) (density_bound_subunit hp)
  rw [powerContrast_covariance_fractional hp.2 hv] at H
  apply H.congr
  intro h
  congr 1
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply integral_congr_ae
  exact ae_of_all _ fun x ↦ by
    dsimp only
    rw [show (ENNReal.ofReal (density p x)).toReal=density p x from ENNReal.toReal_ofReal (show 0≤density p x from (exp_pos _).le),smul_eq_mul]
    simp_rw [logDensity_twoPiece hp]
    dsimp [powerContrast,A,B]
    rw [show x-(p.1+h*s)=x-p.1-h*s by ring,show x-(p.1+h*t)=x-p.1-h*t by ring]
    ring

theorem location_critical_difference {p : Parameter} (hp : p∈domain)
    (hv : p.2.2=1/2) (s t : ℝ) :
    Tendsto (fun h : ℝ ↦ (∫ x,
      (logDensity x (p.1+h*s,p.2.1,p.2.2)-logDensity x (p.1+h*t,p.2.1,p.2.2))^2 ∂law p)/
        (h^2*log (1/h))) (𝓝[>] 0)
      (𝓝 (((p.2.1^(-p.2.2))^2+(p.2.1^(-p.2.2))^2)*density p p.1/4*(s-t)^2)) := by
  let A := p.2.1^(-p.2.2)
  let B := p.2.1^(-p.2.2)
  have H := critical_difference_equivalent
    (Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero))
    (continuous_exp.comp (continuous_logDensity_obs hp)).continuousAt
    (show 0<density p p.1 from exp_pos _)
    (fun x ↦ (exp_pos _).le) (density_bound_subunit hp) A B s t
  apply H.congr
  intro h
  congr 1
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply integral_congr_ae
  exact ae_of_all _ fun x ↦ by
    dsimp only
    rw [show (ENNReal.ofReal (density p x)).toReal=density p x from ENNReal.toReal_ofReal (show 0≤density p x from (exp_pos _).le),smul_eq_mul]
    rw [logDensity_twoPiece hp,logDensity_twoPiece hp]
    dsimp [A,B]
    rw [criticalKernel_eq_twoPiece,criticalKernel_eq_twoPiece]
    simp only [hv]
    ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem location_shift_gaussian {p : Parameter} (hp : p∈domain) (hv : p.2.2≤1)
    (f : ℕ→ℝ) (hf : Tendsto f atTop (𝓝 0)) (t : ℝ) {I : ℝ} (hI : 0<I)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,
      (logDensity x (p.1+f n*t,p.2.1,p.2.2)-logDensity x p)^2 ∂law p) atTop (𝓝 I))
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1+f n*t,p.2.1,p.2.2)-logDensity (sample.obs i w) p))
      atTop (fun z : ℝ ↦ z-I/2) (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
  let := law_isProbabilityMeasure hp
  let D (n : ℕ) (x : ℝ) := logDensity x (p.1+f n*t,p.2.1,p.2.2)-logDensity x p
  let B (n : ℕ) := (|f n*t|/p.2.1)^p.2.2
  have hm (n : ℕ) : Measurable (D n) := (measurable_logDensity _).sub (measurable_logDensity _)
  have hb (n : ℕ) (x : ℝ) : |D n x|≤B n := by
    have h := contrast_abs_bound hp hv (p.1+f n*t) x
    simpa [D,B,show p.1+f n*t-p.1=f n*t by ring] using h
  have h2 (n : ℕ) : MemLp (D n) 2 (law p) :=
    MemLp.of_bound (hm n).aestronglyMeasurable (B n) (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n x)
  have hB : Tendsto B atTop (𝓝 0) := by
    have hf' : Tendsto (fun n ↦ f n*t) atTop (𝓝 0) := by simpa using hf.mul_const t
    have H := ((hf'.abs.div_const p.2.1).rpow_const (Or.inr hp.2.le))
    simpa [B,zero_div,zero_rpow hp.2.ne'] using H
  apply local_contrast_gaussian hI sample D hm h2 hvar B hB (Eventually.of_forall hb)
  apply Eventually.of_forall
  intro n
  exact exp_contrast_normalized (measurable_logDensity p)
    (integral_density (show (p.1+f n*t,p.2.1,p.2.2)∈domain from hp))

noncomputable def locationCriticalI (p : Parameter) (t : ℝ) := (((p.2.1^(-p.2.2))^2+(p.2.1^(-p.2.2))^2)*density p p.1/8*t^2)

noncomputable def locationSubcriticalI (p : Parameter) (t : ℝ) := (density p p.1*|t|^(2*p.2.2+1)*(∫ x,(twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) (x+1)-twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) x)^2))

theorem location_critical_gaussian_experiment {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    {t : ℝ} (ht : t≠0) (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1+criticalStep n*t,p.2.1,p.2.2)-logDensity (sample.obs i w) p))
      atTop (fun z : ℝ ↦ z-locationCriticalI p t/2) (fun _ ↦ P)
      (gaussianReal 0 (locationCriticalI p t).toNNReal) := by
  have hi : 0<locationCriticalI p t := by
    unfold locationCriticalI
    have ha : 0<p.2.1^(-p.2.2) := rpow_pos_of_pos hp.1 _
    have hb : 0<p.2.1^(-p.2.2) := rpow_pos_of_pos hp.1 _
    have hd : 0<density p p.1 := exp_pos _
    have ht' := sq_pos_of_ne_zero ht
    positivity
  apply location_shift_gaussian hp (by rw [hv]; norm_num) criticalStep (criticalStep_tendsto.mono_right nhdsWithin_le_nhds) t hi _ sample
  have H := (location_critical_difference hp hv t 0).comp criticalStep_tendsto
  have H' := H.mul criticalStep_normalization
  have he : (((p.2.1^(-p.2.2))^2+(p.2.1^(-p.2.2))^2)*density p p.1/4*(t-0)^2)*(1/2) = locationCriticalI p t := by
    unfold locationCriticalI
    ring
  rw [he] at H'
  apply H'.congr'
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
  have hn0 : 0<(n:ℝ) := by linarith
  have hln := log_pos hn'
  have hrate : 1<Endpoint.criticalRate n := by
    -- only positivity of the logarithm is needed eventually; n≥3 suffices
    unfold Endpoint.criticalRate
    have hlog2 : log (2:ℝ)>1/2 := by
      have h := log_lt_sub_one_of_pos (by norm_num : 0<(1/2:ℝ)) (by norm_num : (1/2:ℝ)≠1)
      rw [log_div one_ne_zero (by norm_num : (2:ℝ)≠0),log_one,zero_sub] at h
      linarith
    have hlogn : log (2:ℝ)≤log (n:ℝ) := log_le_log (by norm_num) (by exact_mod_cast hn)
    apply (lt_sqrt (by norm_num : (0:ℝ)≤1)).mpr
    nlinarith [mul_le_mul_of_nonneg_right (show (2:ℝ)≤n by exact_mod_cast hn) hln.le]
  have hs : 0<criticalStep n := inv_pos.mpr (by linarith)
  have hlog : 0<log (1/criticalStep n) := by
    rw [criticalStep,one_div,inv_inv]
    exact log_pos hrate
  dsimp only [Function.comp_apply,mul_zero,add_zero]
  field_simp [hs.ne',hlog.ne']
  <;> ring

theorem location_subcritical_gaussian_experiment {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    {t : ℝ} (ht : t≠0) (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1+subcriticalStep p.2.2 n*t,p.2.1,p.2.2)-logDensity (sample.obs i w) p))
      atTop (fun z : ℝ ↦ z-locationSubcriticalI p t/2) (fun _ ↦ P)
      (gaussianReal 0 (locationSubcriticalI p t).toNNReal) := by
  have hi : 0<locationSubcriticalI p t := by
    unfold locationSubcriticalI
    exact mul_pos (mul_pos (exp_pos _) (rpow_pos_of_pos (abs_pos.mpr ht) _))
      (subcritical_constant_pos hp.2 hv (rpow_pos_of_pos hp.1 _))
  apply location_shift_gaussian hp (by linarith) (subcriticalStep p.2.2)
    ((subcriticalStep_tendsto hp.2).mono_right nhdsWithin_le_nhds) t hi _ sample
  have H := (location_subcritical_covariance hp hv t t).comp (subcriticalStep_tendsto hp.2)
  have he : density p p.1 * ((|t|^(2*p.2.2+1)+|t|^(2*p.2.2+1)-|t-t|^(2*p.2.2+1))/2*
        ∫ x,(twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) (x+1)-twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) x)^2) = locationSubcriticalI p t := by
    unfold locationSubcriticalI
    simp only [sub_self,abs_zero,zero_rpow (by linarith [hp.2] : 2*p.2.2+1≠0),sub_zero]
    ring
  rw [he] at H
  apply H.congr'
  filter_upwards [subcriticalStep_normalization hp.2] with n hn
  dsimp only [Function.comp_apply]
  simp_rw [← pow_two]
  have hz : subcriticalStep p.2.2 n^(2*p.2.2+1)≠0 := by
    intro hz
    rw [hz,mul_zero] at hn
    norm_num at hn
  have he : (subcriticalStep p.2.2 n^(2*p.2.2+1))⁻¹=(n:ℝ) := by
    calc
      _ = ((n:ℝ)*subcriticalStep p.2.2 n^(2*p.2.2+1))*(subcriticalStep p.2.2 n^(2*p.2.2+1))⁻¹ := by rw [hn,one_mul]
      _ = _ := by field_simp
  rw [div_eq_mul_inv,he,mul_comm]



end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open Cusp
open SgedKernel (Parameter width logDensity loss density law density_pos density_measurable logDensity_measurable)

theorem join_subcritical_covariance {p : Parameter} (hp : p∈domain)
    (hv : p.1<1/2) (s t : ℝ) :
    Tendsto (fun h : ℝ ↦ (∫ x,
      (logDensity x (p.1,p.2.1+h*s,p.2.2.1,p.2.2.2)-logDensity x p)*
      (logDensity x (p.1,p.2.1+h*t,p.2.2.1,p.2.2.2)-logDensity x p) ∂law p)/h^(2*p.1+1))
      (𝓝[>] 0) (𝓝 (density p p.2.1*
      ((|s|^(2*p.1+1)+|t|^(2*p.1+1)-|s-t|^(2*p.1+1))/2 *
        ∫ x,(twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) (x+1)-
          twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) x)^2))) := by
  let A := p.2.2.1^(-p.1)
  let B := p.2.2.2^(-p.1)
  have H := subcritical_covariance_equivalent hp.1 hv A B p.2.1 s t
    (density_measurable p) (continuous_exp.comp (continuous_logDensity_obs hp)).continuousAt
    (fun x ↦ (density_pos p x).le) (density_upper hp)
  rw [powerContrast_covariance_fractional hp.1 hv] at H
  apply H.congr
  intro h
  congr 1
  unfold SgedKernel.law
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply integral_congr_ae
  exact ae_of_all _ fun x ↦ by
    dsimp only
    rw [show (ENNReal.ofReal (density p x)).toReal=density p x from ENNReal.toReal_ofReal (show 0≤density p x from (exp_pos _).le),smul_eq_mul]
    simp_rw [logDensity_twoPiece hp]
    dsimp [powerContrast,A,B]
    rw [show x-(p.2.1+h*s)=x-p.2.1-h*s by ring,show x-(p.2.1+h*t)=x-p.2.1-h*t by ring]
    ring

theorem join_critical_difference {p : Parameter} (hp : p∈domain)
    (hv : p.1=1/2) (s t : ℝ) :
    Tendsto (fun h : ℝ ↦ (∫ x,
      (logDensity x (p.1,p.2.1+h*s,p.2.2.1,p.2.2.2)-logDensity x (p.1,p.2.1+h*t,p.2.2.1,p.2.2.2))^2 ∂law p)/
        (h^2*log (1/h))) (𝓝[>] 0)
      (𝓝 (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/4*(s-t)^2)) := by
  let A := p.2.2.1^(-p.1)
  let B := p.2.2.2^(-p.1)
  have H := critical_difference_equivalent
    (Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero))
    (continuous_exp.comp (continuous_logDensity_obs hp)).continuousAt
    (show 0<density p p.2.1 from exp_pos _)
    (fun x ↦ (density_pos p x).le) (density_upper hp) A B s t
  apply H.congr
  intro h
  congr 1
  unfold SgedKernel.law
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply integral_congr_ae
  exact ae_of_all _ fun x ↦ by
    dsimp only
    rw [show (ENNReal.ofReal (density p x)).toReal=density p x from ENNReal.toReal_ofReal (show 0≤density p x from (exp_pos _).le),smul_eq_mul]
    rw [logDensity_twoPiece hp,logDensity_twoPiece hp]
    dsimp [A,B]
    rw [criticalKernel_eq_twoPiece,criticalKernel_eq_twoPiece]
    simp only [hv]
    ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem join_shift_gaussian {p : Parameter} (hp : p∈domain) (hv : p.1≤1)
    (f : ℕ→ℝ) (hf : Tendsto f atTop (𝓝 0)) (t : ℝ) {I : ℝ} (hI : 0<I)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,
      (logDensity x (p.1,p.2.1+f n*t,p.2.2.1,p.2.2.2)-logDensity x p)^2 ∂law p) atTop (𝓝 I))
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1,p.2.1+f n*t,p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p))
      atTop (fun z : ℝ ↦ z-I/2) (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
  let := probability hp
  let D (n : ℕ) (x : ℝ) := logDensity x (p.1,p.2.1+f n*t,p.2.2.1,p.2.2.2)-logDensity x p
  let B (n : ℕ) := (|f n*t|/p.2.2.1)^p.1+(|f n*t|/p.2.2.2)^p.1
  have hm (n : ℕ) : Measurable (D n) := (logDensity_measurable _).sub (logDensity_measurable _)
  have hb (n : ℕ) (x : ℝ) : |D n x|≤B n := by
    have h := contrast_bound hp hv (p.2.1+f n*t) x
    simpa [D,B,shift,shiftBound,show p.2.1+f n*t-p.2.1=f n*t by ring] using h
  have h2 (n : ℕ) : MemLp (D n) 2 (law p) :=
    MemLp.of_bound (hm n).aestronglyMeasurable (B n) (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n x)
  have hB : Tendsto B atTop (𝓝 0) := by
    have hf' : Tendsto (fun n ↦ f n*t) atTop (𝓝 0) := by simpa using hf.mul_const t
    have H₁ := ((hf'.abs.div_const p.2.2.1).rpow_const (Or.inr hp.1.le))
    have H₂ := ((hf'.abs.div_const p.2.2.2).rpow_const (Or.inr hp.1.le))
    simpa [B,zero_div,zero_rpow hp.1.ne'] using H₁.add H₂
  apply local_contrast_gaussian hI sample D hm h2 hvar B hB (Eventually.of_forall hb)
  apply Eventually.of_forall
  intro n
  exact exp_contrast_normalized (logDensity_measurable p)
    (integral_density (show (p.1,p.2.1+f n*t,p.2.2.1,p.2.2.2)∈domain from hp))

noncomputable def joinCriticalI (p : Parameter) (t : ℝ) := (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/8*t^2)

noncomputable def joinSubcriticalI (p : Parameter) (t : ℝ) := (density p p.2.1*|t|^(2*p.1+1)*(∫ x,(twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) (x+1)-twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) x)^2))

theorem join_critical_gaussian_experiment {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    {t : ℝ} (ht : t≠0) (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1,p.2.1+criticalStep n*t,p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p))
      atTop (fun z : ℝ ↦ z-joinCriticalI p t/2) (fun _ ↦ P)
      (gaussianReal 0 (joinCriticalI p t).toNNReal) := by
  have hi : 0<joinCriticalI p t := by
    unfold joinCriticalI
    have ha : 0<p.2.2.1^(-p.1) := rpow_pos_of_pos hp.2.1 _
    have hb : 0<p.2.2.2^(-p.1) := rpow_pos_of_pos hp.2.2 _
    have hd : 0<density p p.2.1 := exp_pos _
    have ht' := sq_pos_of_ne_zero ht
    positivity
  apply join_shift_gaussian hp (by rw [hv]; norm_num) criticalStep (criticalStep_tendsto.mono_right nhdsWithin_le_nhds) t hi _ sample
  have H := (join_critical_difference hp hv t 0).comp criticalStep_tendsto
  have H' := H.mul criticalStep_normalization
  have he : (((p.2.2.1^(-p.1))^2+(p.2.2.2^(-p.1))^2)*density p p.2.1/4*(t-0)^2)*(1/2) = joinCriticalI p t := by
    unfold joinCriticalI
    ring
  rw [he] at H'
  apply H'.congr'
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
  have hn0 : 0<(n:ℝ) := by linarith
  have hln := log_pos hn'
  have hrate : 1<Endpoint.criticalRate n := by
    -- only positivity of the logarithm is needed eventually; n≥3 suffices
    unfold Endpoint.criticalRate
    have hlog2 : log (2:ℝ)>1/2 := by
      have h := log_lt_sub_one_of_pos (by norm_num : 0<(1/2:ℝ)) (by norm_num : (1/2:ℝ)≠1)
      rw [log_div one_ne_zero (by norm_num : (2:ℝ)≠0),log_one,zero_sub] at h
      linarith
    have hlogn : log (2:ℝ)≤log (n:ℝ) := log_le_log (by norm_num) (by exact_mod_cast hn)
    apply (lt_sqrt (by norm_num : (0:ℝ)≤1)).mpr
    nlinarith [mul_le_mul_of_nonneg_right (show (2:ℝ)≤n by exact_mod_cast hn) hln.le]
  have hs : 0<criticalStep n := inv_pos.mpr (by linarith)
  have hlog : 0<log (1/criticalStep n) := by
    rw [criticalStep,one_div,inv_inv]
    exact log_pos hrate
  dsimp only [Function.comp_apply,mul_zero,add_zero]
  field_simp [hs.ne',hlog.ne']
  <;> ring

theorem join_subcritical_gaussian_experiment {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    {t : ℝ} (ht : t≠0) (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1,p.2.1+subcriticalStep p.1 n*t,p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p))
      atTop (fun z : ℝ ↦ z-joinSubcriticalI p t/2) (fun _ ↦ P)
      (gaussianReal 0 (joinSubcriticalI p t).toNNReal) := by
  have hi : 0<joinSubcriticalI p t := by
    unfold joinSubcriticalI
    exact mul_pos (mul_pos (exp_pos _) (rpow_pos_of_pos (abs_pos.mpr ht) _))
      (subcritical_constant_pos hp.1 hv (rpow_pos_of_pos hp.2.2 _))
  apply join_shift_gaussian hp (by linarith) (subcriticalStep p.1)
    ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds) t hi _ sample
  have H := (join_subcritical_covariance hp hv t t).comp (subcriticalStep_tendsto hp.1)
  have he : density p p.2.1 * ((|t|^(2*p.1+1)+|t|^(2*p.1+1)-|t-t|^(2*p.1+1))/2*
        ∫ x,(twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) (x+1)-twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) x)^2) = joinSubcriticalI p t := by
    unfold joinSubcriticalI
    simp only [sub_self,abs_zero,zero_rpow (by linarith [hp.1] : 2*p.1+1≠0),sub_zero]
    ring
  rw [he] at H
  apply H.congr'
  filter_upwards [subcriticalStep_normalization hp.1] with n hn
  dsimp only [Function.comp_apply]
  simp_rw [← pow_two]
  have hz : subcriticalStep p.1 n^(2*p.1+1)≠0 := by
    intro hz
    rw [hz,mul_zero] at hn
    norm_num at hn
  have he : (subcriticalStep p.1 n^(2*p.1+1))⁻¹=(n:ℝ) := by
    calc
      _ = ((n:ℝ)*subcriticalStep p.1 n^(2*p.1+1))*(subcriticalStep p.1 n^(2*p.1+1))⁻¹ := by rw [hn,one_mul]
      _ = _ := by field_simp
  rw [div_eq_mul_inv,he,mul_comm]



end Asymptotics.SgedSubunit

end
