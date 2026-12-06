module

public import Asymptotics.Families.GedSubunitMoments
public import Asymptotics.Families.SgedSubunitMoments
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false
public section
open Real MeasureTheory Set
open scoped ENNReal

namespace Asymptotics.Cusp

/-- Square-root densities on one side of a fixed-width kernel, with
normalizing factor sqrt C. A displacement h to the left is distinguishable
on the interval of length h/2 directly adjacent to the true join. -/
theorem root_gap_lower {v w h x : ℝ} (hv : 0 < v) (hw : 0 < w)
    (hh : 0 < h) (hd : h ≤ w/2) (hx : 0 ≤ x) (hx' : x ≤ h/2) :
    exp (-1)*(1-(1/2:ℝ)^v)*(h/w)^v/2 ≤
      exp (-((x/w)^v)/2) - exp (-(((x+h)/w)^v)/2) := by
  let A := (x/w)^v/2
  let B := ((x+h)/w)^v/2
  have hA : A ≤ ((h/2)/w)^v/2 := by
    dsimp [A]
    exact div_le_div_of_nonneg_right
      (rpow_le_rpow (div_nonneg hx hw.le) (div_le_div_of_nonneg_right hx' hw.le) hv.le) (by norm_num)
  have hB : (h/w)^v/2 ≤ B := by
    dsimp [B]
    exact div_le_div_of_nonneg_right
      (rpow_le_rpow (div_nonneg hh.le hw.le)
        (div_le_div_of_nonneg_right (by linarith) hw.le) hv.le) (by norm_num)
  have hrewrite : ((h/2)/w)^v = (1/2:ℝ)^v*(h/w)^v := by
    rw [show h/2/w=(1/2:ℝ)*(h/w) by ring,mul_rpow (by norm_num) (div_nonneg hh.le hw.le)]
  rw [hrewrite] at hA
  have hgap : (1-(1/2:ℝ)^v)*(h/w)^v/2 ≤ B-A := by linarith
  have hnon : 0 ≤ (1-(1/2:ℝ)^v)*(h/w)^v/2 := by
    apply div_nonneg (mul_nonneg (sub_nonneg.mpr _) (rpow_nonneg (div_nonneg hh.le hw.le) _)) (by norm_num)
    exact rpow_le_one (by norm_num) (by norm_num) hv.le
  have hB1 : B ≤ 1 := by
    dsimp [B]
    have hb : (x+h)/w ≤ 1 := (div_le_one hw).mpr (by linarith)
    linarith [rpow_le_one (div_nonneg (by linarith) hw.le) hb hv.le]
  have he : exp (-A) - exp (-B) = exp (-B)*(exp (B-A)-1) := by
    rw [mul_sub,← exp_add]
    ring_nf
  simp only [neg_div]
  change _ ≤ exp (-A) - exp (-B)
  rw [he]
  calc
    _ = exp (-1)*((1-(1/2:ℝ)^v)*(h/w)^v/2) := by ring
    _ ≤ exp (-B)*((1-(1/2:ℝ)^v)*(h/w)^v/2) :=
      mul_le_mul_of_nonneg_right (exp_le_exp.mpr (by linarith)) hnon
    _ ≤ exp (-B)*(exp (B-A)-1) :=
      mul_le_mul_of_nonneg_left (by linarith [add_one_le_exp (B-A)]) (exp_pos _).le

/-- A genuine lower Hellinger bound, integrated on only one side of the
cusp. It holds for any positive exponent; below one half it has the
nonregular exponent 2v+1. -/
theorem root_gap_integral_lower {v w h C : ℝ} (hv : 0 < v) (hw : 0 < w)
    (hh : 0 < h) (hd : h ≤ w/2) (hC : 0 < C) :
    (C*(exp (-1)*(1-(1/2:ℝ)^v)/2)^2*w^(-2*v)/2)*h^(2*v+1) ≤
      ∫ x in Ioc (0:ℝ) (h/2),
        (sqrt C*exp (-((x/w)^v)/2) -
          sqrt C*exp (-(((x+h)/w)^v)/2))^2 := by
  let b := exp (-1)*(1-(1/2:ℝ)^v)*(h/w)^v/2
  have hb : 0 ≤ b := by
    dsimp [b]
    have h1 := rpow_le_one (by norm_num : (0:ℝ)≤1/2) (by norm_num : (1/2:ℝ)≤1) hv.le
    positivity
  let F := fun x : ℝ ↦ (sqrt C*exp (-((x/w)^v)/2) -
          sqrt C*exp (-(((x+h)/w)^v)/2))^2
  have hcont : Continuous F := by
    dsimp [F]
    have h1 := (continuous_rpow_const hv.le).comp (continuous_id.div_const w)
    have h2 := (continuous_rpow_const hv.le).comp ((continuous_id.add (continuous_const : Continuous (fun _ : ℝ ↦ h))).div_const w)
    exact (((continuous_exp.comp (h1.neg.div_const 2)).const_mul _).sub
      ((continuous_exp.comp (h2.neg.div_const 2)).const_mul _)).pow 2
  have hi : IntegrableOn F (Ioc 0 (h/2)) :=
    (hcont.intervalIntegrable 0 (h/2)).1
  have hm : (∫ x in Ioc (0:ℝ) (h/2), C*b^2) ≤ ∫ x in Ioc (0:ℝ) (h/2), F x := by
    apply integral_mono_ae (integrable_const _) hi
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    have he := root_gap_lower hv hw hh hd hx.1.le hx.2
    change b ≤ _ at he
    have hmul := mul_le_mul_of_nonneg_left he (sqrt_nonneg C)
    have hsq : (sqrt C*b)^2 ≤ F x := by
      dsimp [F]
      rw [← mul_sub]
      nlinarith [mul_nonneg (sqrt_nonneg C) hb]
    simpa [mul_pow,sq_sqrt hC.le] using hsq
  rw [integral_const,smul_eq_mul,Measure.real,Measure.restrict_apply_univ,Real.volume_Ioc,
    sub_zero,ENNReal.toReal_ofReal (by positivity : 0≤h/2)] at hm
  refine le_trans (le_of_eq ?_) hm
  dsimp [b]
  rw [div_rpow hh.le hw.le]
  have hhpow : h^(2*v+1)=h^v*h^v*h := by
    rw [show 2*v+1=v+v+1 by ring,rpow_add hh,rpow_add hh,rpow_one]
  have hwexp : w^(-2*v)=(w^v)⁻¹*(w^v)⁻¹ := by
    rw [show -2*v=-(v+v) by ring,rpow_neg hw.le,rpow_add hw,mul_inv]
  rw [hhpow,hwexp]
  ring

/-- The lower bound on the adjacent interval transfers to the full
squared Hellinger distance for normalized densities. -/
theorem hellinger_lower_of_right {f g : ℝ → ℝ} {m v w h C : ℝ}
    (hv : 0 < v) (hw : 0 < w) (hh : 0 < h) (hd : h ≤ w/2) (hC : 0 < C)
    (hf : Integrable f) (hg : Integrable g) (hf0 : ∀ x, 0 ≤ f x) (hg0 : ∀ x, 0 ≤ g x)
    (hlocal : ∀ x > 0, f (m+x) = C*exp (-((x/w)^v)) ∧
      g (m+x) = C*exp (-(((x+h)/w)^v))) :
    (C*(exp (-1)*(1-(1/2:ℝ)^v)/2)^2*w^(-2*v)/2)*h^(2*v+1) ≤
      ∫ x, (sqrt (f x)-sqrt (g x))^2 := by
  let F := fun x ↦ (sqrt (f x)-sqrt (g x))^2
  have hi : Integrable F := by
    apply ((hf.add hg).const_mul 2).mono'
    · exact ((continuous_sqrt.comp_aestronglyMeasurable hf.aestronglyMeasurable).sub
        (continuous_sqrt.comp_aestronglyMeasurable hg.aestronglyMeasurable)).pow 2
    · filter_upwards [] with x
      change ‖(sqrt (f x)-sqrt (g x))^2‖ ≤ 2*(f x+g x)
      rw [Real.norm_of_nonneg (sq_nonneg _)]
      nlinarith [sq_sqrt (hf0 x),sq_sqrt (hg0 x),sqrt_nonneg (f x),sqrt_nonneg (g x)]
  have ht := (measurePreserving_add_right (volume : Measure ℝ) m).integral_comp
    (Homeomorph.addRight m).measurableEmbedding F
  have hshift : Integrable (fun x ↦ F (m+x)) := by
    have h := (measurePreserving_add_right (volume : Measure ℝ) m).integrable_comp_of_integrable
      hi
    simpa [Function.comp_def,add_comm] using h
  refine (root_gap_integral_lower hv hw hh hd hC).trans ?_
  calc
    _ = ∫ x in Ioc (0:ℝ) (h/2), F (m+x) := by
      apply setIntegral_congr_fun measurableSet_Ioc
      intro x hx
      have h := hlocal x hx.1
      dsimp [F]
      rw [h.1,h.2,sqrt_mul hC.le,sqrt_mul hC.le,← exp_half,← exp_half]
    _ ≤ ∫ x, F (m+x) := setIntegral_le_integral hshift (ae_of_all _ fun _ ↦ sq_nonneg _)
    _ = ∫ x, F x := by simpa [add_comm] using ht

theorem root_gap_coefficient_pos {v w C : ℝ} (hv : 0<v) (hw : 0<w) (hC : 0<C) :
    0 < C*(exp (-1)*(1-(1/2:ℝ)^v)/2)^2*w^(-2*v)/2 := by
  have he := rpow_lt_one (by norm_num : 0≤(1/2:ℝ)) (by norm_num) hv
  positivity

/-- The mean log likelihood gap dominates squared Hellinger distance.
This formulation uses the normalized real log densities directly. -/
theorem mean_gap_ge_hellinger {ℓ k : ℝ → ℝ} (hm : Measurable ℓ) (hk : Measurable k)
    (hℓ : (∫ x, exp (ℓ x))=1) (hki : (∫ x, exp (k x))=1)
    (hΔ : Integrable (fun x ↦ k x-ℓ x)
      (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (ℓ x))))) :
    (∫ x, (sqrt (exp (ℓ x))-sqrt (exp (k x)))^2) ≤
      -(∫ x, k x-ℓ x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (exp (ℓ x))))) := by
  let f := fun x ↦ exp (ℓ x)
  let g := fun x ↦ exp (k x)
  let D := fun x ↦ f x*(k x-ℓ x)
  let F := fun x ↦ (sqrt (f x)-sqrt (g x))^2
  have hf : Integrable f := Integrable.of_integral_ne_zero (hℓ.trans_ne one_ne_zero)
  have hg : Integrable g := Integrable.of_integral_ne_zero (hki.trans_ne one_ne_zero)
  have hD : Integrable D := by
    have h := (integrable_withDensity_iff_integrable_smul'
      (continuous_exp.measurable.comp hm).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)).mp hΔ
    simpa [f,D,ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul] using h
  have hpoint (x : ℝ) : F x ≤ g x-f x-D x := by
    have he : g x-f x-D x-F x = 2*f x*(exp ((k x-ℓ x)/2)-1-(k x-ℓ x)/2) := by
      dsimp [f,g,D,F]
      rw [← exp_half,← exp_half]
      have h₁ : exp (ℓ x/2)^2=exp (ℓ x) := by rw [pow_two,← exp_add]; congr 1; ring
      have h₂ : exp (k x/2)^2=exp (k x) := by rw [pow_two,← exp_add]; congr 1; ring
      have h₃ : exp (ℓ x)*exp ((k x-ℓ x)/2)=exp (ℓ x/2)*exp (k x/2) := by
        rw [← exp_add,← exp_add]; congr 1; ring
      rw [sub_sq,h₁,h₂]
      calc
        _ = 2*(exp (ℓ x/2)*exp (k x/2))-2*exp (ℓ x)-exp (ℓ x)*(k x-ℓ x) := by ring
        _ = _ := by rw [← h₃]; ring
    have h := mul_nonneg (show 0≤2*f x by dsimp [f]; positivity)
      (show 0≤exp ((k x-ℓ x)/2)-1-(k x-ℓ x)/2 by linarith [add_one_le_exp ((k x-ℓ x)/2)])
    linarith
  have hF : Integrable F := by
    apply ((hg.sub hf).sub hD).mono'
      (((continuous_sqrt.measurable.comp (continuous_exp.measurable.comp hm)).sub
        (continuous_sqrt.measurable.comp (continuous_exp.measurable.comp hk))).pow_const 2).aestronglyMeasurable
    filter_upwards [] with x
    change ‖F x‖ ≤ g x-f x-D x
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    exact hpoint x
  have h := integral_mono hF ((hg.sub hf).sub hD) hpoint
  change (∫ x,F x) ≤ ∫ x,g x-f x-D x at h
  have hEq : (∫ x,g x-f x-D x) = (∫ x,g x-f x) - ∫ x,D x := by
    simpa only [Pi.sub_apply] using (integral_sub (hg.sub hf) hD)
  rw [hEq,integral_sub hg hf,show (∫ x,g x)=1 from hki,
    show (∫ x,f x)=1 from hℓ,sub_self,zero_sub] at h
  have he : (∫ x, k x-ℓ x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (exp (ℓ x))))) =
      ∫ x,D x := by
    rw [integral_withDensity_eq_integral_toReal_smul (show Measurable (fun x ↦ exp (ℓ x)) from continuous_exp.measurable.comp hm).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp [D,f,ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
  rw [he]
  exact h

end Asymptotics.Cusp

namespace Asymptotics.GedSubunit

theorem hellinger_location_lower {p : Parameter} (hp : p∈domain)
    {h : ℝ} (hh : 0<h) (hd : h≤p.2.1/2) :
    ((2*p.2.1*Gamma (1+1/p.2.2))⁻¹*
      (exp (-1)*(1-(1/2:ℝ)^p.2.2)/2)^2*p.2.1^(-2*p.2.2)/2)*h^(2*p.2.2+1) ≤
      ∫ x, (sqrt (density p x)-sqrt (density (p.1-h,p.2.1,p.2.2) x))^2 := by
  let q : Parameter := (p.1-h,p.2.1,p.2.2)
  have hq : q∈domain := hp
  apply Cusp.hellinger_lower_of_right (m := p.1) hp.2 hp.1 hh hd
  · have hg := Gamma_pos_of_pos (show 0 < 1+1/p.2.2 by have := hp.2; positivity)
    exact inv_pos.mpr (mul_pos (mul_pos (by norm_num) hp.1) hg)
  · exact Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero)
  · exact Integrable.of_integral_ne_zero ((integral_density hq).trans_ne one_ne_zero)
  · intro x; exact (exp_pos _).le
  · intro x; exact (exp_pos _).le
  · intro x hx
    change density p (p.1+x) = _ ∧ density q (p.1+x) = _
    rw [density_eq hp,density_eq hq]
    change _ = _ ∧ (2*p.2.1*Gamma (1+1/p.2.2))⁻¹*
      exp (-(|p.1+x-(p.1-h)|/p.2.1)^p.2.2) = _
    rw [add_sub_cancel_left,abs_of_pos hx,show p.1+x-(p.1-h)=x+h by ring,
      abs_of_pos (by positivity : 0<x+h)]
    exact ⟨rfl,rfl⟩

theorem hellinger_location_lower_right {p : Parameter} (hp : p∈domain)
    {h : ℝ} (hh : 0<h) (hd : h≤p.2.1/2) :
    ((2*p.2.1*Gamma (1+1/p.2.2))⁻¹*
      (exp (-1)*(1-(1/2:ℝ)^p.2.2)/2)^2*p.2.1^(-2*p.2.2)/2)*h^(2*p.2.2+1) ≤
      ∫ x, (sqrt (density p x)-sqrt (density (p.1+h,p.2.1,p.2.2) x))^2 := by
  let p' : Parameter := (-p.1,p.2.1,p.2.2)
  have hp' : p'∈domain := hp
  have hbound := hellinger_location_lower hp' hh hd
  let F := fun x ↦ (sqrt (density p x)-sqrt (density (p.1+h,p.2.1,p.2.2) x))^2
  have ht := (Measure.measurePreserving_neg (volume : Measure ℝ)).integral_comp
    (Homeomorph.neg ℝ).measurableEmbedding F
  change (∫ x,F (-x))=∫ x,F x at ht
  rw [← ht]
  have hr (x : ℝ) : density p' x = density p (-x) := by
    rw [density_eq hp',density_eq hp]
    change _ * exp (-(|x-(-p.1)|/p.2.1)^p.2.2) =
      _*exp (-(|-x-p.1|/p.2.1)^p.2.2)
    rw [show -x-p.1= -(x-(-p.1)) by ring,abs_neg]
  have hq : (p.1+h,p.2.1,p.2.2)∈domain := hp
  have hq' : (p'.1-h,p'.2.1,p'.2.2)∈domain := hp'
  have hr' (x : ℝ) : density (p'.1-h,p'.2.1,p'.2.2) x =
      density (p.1+h,p.2.1,p.2.2) (-x) := by
    rw [density_eq hq',density_eq hq]
    change _ * exp (-(|x-(-p.1-h)|/p.2.1)^p.2.2) =
      _*exp (-(|-x-(p.1+h)|/p.2.1)^p.2.2)
    rw [show -x-(p.1+h)= -(x-(-p.1-h)) by ring,abs_neg]
  simp_rw [hr,hr'] at hbound
  exact hbound

/-- The global expected log likelihood at the truth has a local cusp
margin in both directions, with explicit positive coefficient. -/
theorem location_cusp_drift {p : Parameter} (hp : p∈domain) :
    ∃ c>0, ∃ δ>0, ∀ t : ℝ, |t-p.1|≤δ →
      (∫ x,logDensity x (t,p.2.1,p.2.2)-logDensity x p ∂law p) ≤
      -c*|t-p.1|^(2*p.2.2+1) := by
  let c := (2*p.2.1*Gamma (1+1/p.2.2))⁻¹*
      (exp (-1)*(1-(1/2:ℝ)^p.2.2)/2)^2*p.2.1^(-2*p.2.2)/2
  have hc : 0<c := by
    apply Cusp.root_gap_coefficient_pos hp.2 hp.1
    have hg := Gamma_pos_of_pos (show 0<1+1/p.2.2 by have := hp.2; positivity)
    exact inv_pos.mpr (mul_pos (mul_pos (by norm_num) hp.1) hg)
  refine ⟨c,hc,p.2.1/2,by have := hp.1; positivity,?_⟩
  intro t ht
  let q : Parameter := (t,p.2.1,p.2.2)
  have hq : q∈domain := hp
  have hgap := Cusp.mean_gap_ge_hellinger (measurable_logDensity p) (measurable_logDensity q)
    (integral_density hp) (integral_density hq)
    ((integrable_logDensity hp hq).sub (integrable_logDensity_truth hp))
  have hhell : c*|t-p.1|^(2*p.2.2+1) ≤
      ∫ x, (sqrt (density p x)-sqrt (density q x))^2 := by
    rcases lt_trichotomy t p.1 with h|rfl|h
    · rw [abs_of_neg (sub_neg.mpr h),neg_sub] at ht ⊢
      have h' := hellinger_location_lower hp (sub_pos.mpr h) ht
      rw [show p.1-(p.1-t)=t by ring] at h'
      exact h'
    · simp [q,zero_rpow (by linarith [hp.2] : 2*p.2.2+1≠0)]
    · rw [abs_of_pos (sub_pos.mpr h)] at ht ⊢
      have h' := hellinger_location_lower_right hp (sub_pos.mpr h) ht
      rw [show p.1+(t-p.1)=t by ring] at h'
      exact h'
  change (∫ x, (sqrt (density p x)-sqrt (density q x))^2) ≤
    -(∫ x,logDensity x q-logDensity x p ∂law p) at hgap
  linarith only [hhell,hgap]

end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width density density_pos)

theorem hellinger_join_lower {p : Parameter} (hp : p∈domain)
    {h : ℝ} (hh : 0<h) (hd : h≤p.2.2.2/2) :
    ((width p*Gamma (1+1/p.1))⁻¹*
      (exp (-1)*(1-(1/2:ℝ)^p.1)/2)^2*p.2.2.2^(-2*p.1)/2)*h^(2*p.1+1) ≤
      ∫ x, (sqrt (density p x)-sqrt (density (p.1,p.2.1-h,p.2.2.1,p.2.2.2) x))^2 := by
  let q : Parameter := (p.1,p.2.1-h,p.2.2.1,p.2.2.2)
  have hq : q∈domain := hp
  apply Cusp.hellinger_lower_of_right (m := p.2.1) hp.1 hp.2.2 hh hd
  · have hg := Gamma_pos_of_pos (show 0 < 1+1/p.1 by have := hp.1; positivity)
    exact inv_pos.mpr (mul_pos (width_pos hp) hg)
  · exact Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero)
  · exact Integrable.of_integral_ne_zero ((integral_density hq).trans_ne one_ne_zero)
  · intro x; exact (density_pos p x).le
  · intro x; exact (density_pos q x).le
  · intro x hx
    change density p (p.2.1+x) = _ ∧ density q (p.2.1+x) = _
    rw [density_eq hp,density_eq hq,loss_right hp (by linarith),
      loss_right hq (by dsimp [q]; linarith)]
    change _ = _ ∧ (width p*Gamma (1+1/p.1))⁻¹*
      exp (-((p.2.1+x-(p.2.1-h))/p.2.2.2)^p.1) = _
    rw [add_sub_cancel_left,show p.2.1+x-(p.2.1-h)=x+h by ring]
    exact ⟨rfl,rfl⟩

theorem density_reflected (p : Parameter) (x : ℝ) :
    density (p.1,-p.2.1,p.2.2.2,p.2.2.1) x = density p (-x) := by
  unfold density SgedKernel.logDensity SgedKernel.loss width
  simp only [Prod.fst,Prod.snd]
  rw [show -p.2.1-x = -x-p.2.1 by ring,
    show x- -p.2.1 = p.2.1- -x by ring]
  rw [add_comm p.2.2.2 p.2.2.1]
  congr 1
  ring

theorem hellinger_join_lower_right {p : Parameter} (hp : p∈domain)
    {h : ℝ} (hh : 0<h) (hd : h≤p.2.2.1/2) :
    ((width p*Gamma (1+1/p.1))⁻¹*
      (exp (-1)*(1-(1/2:ℝ)^p.1)/2)^2*p.2.2.1^(-2*p.1)/2)*h^(2*p.1+1) ≤
      ∫ x, (sqrt (density p x)-sqrt (density (p.1,p.2.1+h,p.2.2.1,p.2.2.2) x))^2 := by
  let p' : Parameter := (p.1,-p.2.1,p.2.2.2,p.2.2.1)
  have hp' : p'∈domain := ⟨hp.1,hp.2.2,hp.2.1⟩
  have hbound := hellinger_join_lower hp' hh hd
  let F := fun x ↦ (sqrt (density p x)-sqrt (density (p.1,p.2.1+h,p.2.2.1,p.2.2.2) x))^2
  have ht := (Measure.measurePreserving_neg (volume : Measure ℝ)).integral_comp
    (Homeomorph.neg ℝ).measurableEmbedding F
  change (∫ x,F (-x))=∫ x,F x at ht
  rw [← ht]
  have hw : width p' = width p := by unfold p' width; simp [add_comm]
  rw [hw] at hbound
  have hq (x : ℝ) : density (p'.1,p'.2.1-h,p'.2.2.1,p'.2.2.2) x =
      density (p.1,p.2.1+h,p.2.2.1,p.2.2.2) (-x) := by
    have he := density_reflected (p.1,p.2.1+h,p.2.2.1,p.2.2.2) x
    change density (p.1,-(p.2.1+h),p.2.2.2,p.2.2.1) x = _ at he
    rw [neg_add] at he
    exact he
  simp_rw [hq,show ∀ x, density p' x=density p (-x) from density_reflected p] at hbound
  exact hbound

end Asymptotics.SgedSubunit
end
