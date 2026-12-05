module

public import Asymptotics.Families.CuspPowerIncrements
import all Asymptotics.Families.CuspPowerIncrements
public import Asymptotics.Families.CuspHellinger

set_option linter.style.header false
public section
open Real MeasureTheory Set
open scoped ENNReal

namespace Asymptotics.Cusp

theorem exp_abs_sub_le_of_nonpos {a b : ℝ} (ha : a≤0) (hb : b≤0) :
    |exp a-exp b|≤|a-b| := by
  have haux (x y : ℝ) (hxy : x<y) (hy : y≤0) : exp y-exp x≤y-x := by
    obtain ⟨z,hz,he⟩ := exists_deriv_eq_slope exp hxy continuous_exp.continuousOn
      (fun t _ ↦ (hasDerivAt_exp t).differentiableAt.differentiableWithinAt)
    rw [(hasDerivAt_exp z).deriv] at he
    have hz0 : z≤0 := hz.2.le.trans hy
    have hE : exp z≤1 := exp_le_one_iff.mpr hz0
    have hx : 0<y-x := sub_pos.mpr hxy
    have hh := (eq_div_iff hx.ne').mp he
    nlinarith [mul_le_mul_of_nonneg_right hE hx.le]
  rcases lt_trichotomy a b with h|rfl|h
  · rw [abs_of_neg (sub_neg.mpr h),abs_of_nonpos (sub_nonpos.mpr (exp_le_exp.mpr h.le)),neg_sub,neg_sub]
    exact haux _ _ h hb
  · simp
  · rw [abs_of_pos (sub_pos.mpr h),abs_of_nonneg (sub_nonneg.mpr (exp_le_exp.mpr h.le))]
    exact haux _ _ h ha

theorem twoPiecePower_nonneg {v a b : ℝ} (ha : 0≤a) (hb : 0≤b) (x : ℝ) :
    0≤twoPiecePower v a b x := by
  -- The definition is the sum of two nonnegative side powers.
  exact add_nonneg (mul_nonneg ha (rpow_nonneg (le_max_right _ _) _))
    (mul_nonneg hb (rpow_nonneg (le_max_right _ _) _))

/-- The upper Hellinger modulus uses the same finite Lebesgue
increment integral as the log-contrast bound. -/
theorem twoPiece_hellinger_upper {v a b C h : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (ha : 0≤a) (hb : 0≤b) (hC : 0<C) (hh : 0<h) :
    (∫ x,(sqrt (C*exp (-twoPiecePower v a b (x+h))) -
      sqrt (C*exp (-twoPiecePower v a b x)))^2) ≤
      C/4*h^(2*v+1)*(∫ x,(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2) := by
  let K := twoPiecePower v a b
  let F := fun x ↦ (sqrt (C*exp (-K (x+h)))-sqrt (C*exp (-K x)))^2
  let G := fun x ↦ C/4*(K (x+h)-K x)^2
  have hG : Integrable G := (twoPiecePower_increment_sq_integrable hv hv2 hh a b).const_mul _
  have hpoint (x : ℝ) : F x≤G x := by
    have hbound := exp_abs_sub_le_of_nonpos (a:= -K (x+h)/2) (b:= -K x/2)
      (by have := twoPiecePower_nonneg (v:=v) ha hb (x+h); dsimp [K]; linarith)
      (by have := twoPiecePower_nonneg (v:=v) ha hb x; dsimp [K]; linarith)
    rw [show -K (x+h)/2-(-K x/2)=-(K (x+h)-K x)/2 by ring,
      abs_div,abs_neg,abs_of_pos (by norm_num : 0<(2:ℝ))] at hbound
    have hs := (sq_le_sq₀ (abs_nonneg _) (div_nonneg (abs_nonneg _) (by norm_num))).mpr hbound
    rw [sq_abs,div_pow,sq_abs] at hs
    dsimp [F,G]
    rw [sqrt_mul hC.le,sqrt_mul hC.le,← exp_half,← exp_half,← mul_sub,mul_pow,sq_sqrt hC.le]
    have hl := mul_le_mul_of_nonneg_left hs hC.le
    linarith only [hl]
  have hF : Integrable F := by
    apply hG.mono'
      ((((continuous_sqrt.comp ((continuous_exp.comp ((twoPiecePower_continuous hv a b).comp
        (continuous_id.add continuous_const)).neg).const_mul C)).sub
        (continuous_sqrt.comp ((continuous_exp.comp (twoPiecePower_continuous hv a b).neg).const_mul C))).pow 2).aestronglyMeasurable)
    filter_upwards [] with x
    change ‖F x‖≤G x
    rw [show ‖F x‖=F x from Real.norm_of_nonneg (sq_nonneg _)]
    exact hpoint x
  have h := integral_mono hF hG hpoint
  unfold G K at h
  rw [integral_const_mul,twoPiecePower_increment_integral hh] at h
  simpa [mul_assoc] using h

theorem twoPiece_hellinger_translation {v a b C : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (ha : 0≤a) (hb : 0≤b) (hC : 0<C) (s t : ℝ) :
    (∫ x,(sqrt (C*exp (-twoPiecePower v a b (x-s)))-
      sqrt (C*exp (-twoPiecePower v a b (x-t))))^2) ≤
      C/4*|s-t|^(2*v+1)*(∫ x,(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2) := by
  let K := twoPiecePower v a b
  have haux (s t : ℝ) (hst : s<t) :
      (∫ x,(sqrt (C*exp (-K (x-s)))-sqrt (C*exp (-K (x-t))))^2) ≤
        C/4*|s-t|^(2*v+1)*(∫ x,(K (x+1)-K x)^2) := by
    let F := fun x ↦ (sqrt (C*exp (-K (x-s)))-sqrt (C*exp (-K (x-t))))^2
    have htrans := (measurePreserving_add_right (volume : Measure ℝ) t).integral_comp
      (Homeomorph.addRight t).measurableEmbedding F
    have he (x : ℝ) : F (x+t)=(sqrt (C*exp (-K (x+(t-s))))-sqrt (C*exp (-K x)))^2 := by
      dsimp [F]
      rw [show x+t-s=x+(t-s) by ring,add_sub_cancel_right]
    change (∫ x,F x)≤_
    rw [← htrans]
    simp_rw [he,abs_of_neg (sub_neg.mpr hst),neg_sub]
    exact twoPiece_hellinger_upper hv hv2 ha hb hC (sub_pos.mpr hst)
  rcases lt_trichotomy s t with h|rfl|h
  · exact haux s t h
  · simp [zero_rpow (by linarith : 2*v+1≠0)]
  · have he (x : ℝ) : (sqrt (C*exp (-K (x-s)))-sqrt (C*exp (-K (x-t))))^2 =
      (sqrt (C*exp (-K (x-t)))-sqrt (C*exp (-K (x-s))))^2 := by ring
    change (∫ x,(sqrt (C*exp (-K (x-s)))-sqrt (C*exp (-K (x-t))))^2)≤_
    simp_rw [he,abs_sub_comm s t]
    exact haux t s h

end Asymptotics.Cusp

namespace Asymptotics.GedSubunit

theorem density_twoPiece {p : Parameter} (hp : p∈domain) (x t : ℝ) :
    density (t,p.2.1,p.2.2) x =
      (2*p.2.1*Gamma (1+1/p.2.2))⁻¹*
        exp (-Cusp.twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) (x-t)) := by
  have hg := Gamma_pos_of_pos (show 0<1+1/p.2.2 by have := hp.2; positivity)
  unfold density Ged.density
  change exp (logDensity x (t,p.2.1,p.2.2)) = _
  rw [logDensity_twoPiece hp,sub_eq_add_neg,exp_add,exp_neg,
    exp_log (mul_pos (mul_pos (by norm_num) hp.1) hg)]

set_option maxHeartbeats 600000 in
theorem hellinger_location_upper {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2) :
    ∃ L≥(0:ℝ), ∀ s t : ℝ,
      (∫ x,(sqrt (density (s,p.2.1,p.2.2) x)-sqrt (density (t,p.2.1,p.2.2) x))^2) ≤
        L*|s-t|^(2*p.2.2+1) := by
  let a := p.2.1^(-p.2.2)
  let C := (2*p.2.1*Gamma (1+1/p.2.2))⁻¹
  let K := Cusp.twoPiecePower p.2.2 a a
  have hg := Gamma_pos_of_pos (show 0<1+1/p.2.2 by have := hp.2; positivity)
  have hC : 0<C := inv_pos.mpr (mul_pos (mul_pos (by norm_num) hp.1) hg)
  have ha : 0≤a := rpow_nonneg hp.1.le _
  refine ⟨C/4*(∫ x,(K (x+1)-K x)^2),mul_nonneg (by positivity) (integral_nonneg fun _ ↦ sq_nonneg _),?_⟩
  intro s t
  simp_rw [density_twoPiece hp]
  have h := Cusp.twoPiece_hellinger_translation hp.2 hv ha ha hC s t
  change _≤(C/4*(∫ x,(K (x+1)-K x)^2))*|s-t|^(2*p.2.2+1)
  have he : (C/4*(∫ x,(K (x+1)-K x)^2))*|s-t|^(2*p.2.2+1)=
      C/4*|s-t|^(2*p.2.2+1)*(∫ x,(K (x+1)-K x)^2) := by ring
  rw [he]
  exact h

end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width density logDensity)

theorem density_twoPiece {p : Parameter} (hp : p∈domain) (x t : ℝ) :
    density (p.1,t,p.2.2.1,p.2.2.2) x =
      (width p*Gamma (1+1/p.1))⁻¹*
        exp (-Cusp.twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) (x-t)) := by
  have hg := Gamma_pos_of_pos (show 0<1+1/p.1 by have := hp.1; positivity)
  unfold density
  rw [logDensity_twoPiece hp,show -log (width p)-log (Gamma (1+1/p.1)) =
    -log (width p*Gamma (1+1/p.1)) by rw [log_mul (width_pos hp).ne' hg.ne']; ring,
    sub_eq_add_neg,exp_add,exp_neg,exp_log (mul_pos (width_pos hp) hg)]

set_option maxHeartbeats 600000 in
theorem hellinger_join_upper {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) :
    ∃ L≥(0:ℝ), ∀ s t : ℝ,
      (∫ x,(sqrt (density (p.1,s,p.2.2.1,p.2.2.2) x)-sqrt (density (p.1,t,p.2.2.1,p.2.2.2) x))^2) ≤
        L*|s-t|^(2*p.1+1) := by
  let a := p.2.2.1^(-p.1)
  let b := p.2.2.2^(-p.1)
  let C := (width p*Gamma (1+1/p.1))⁻¹
  let K := Cusp.twoPiecePower p.1 a b
  have hg := Gamma_pos_of_pos (show 0<1+1/p.1 by have := hp.1; positivity)
  have hC : 0<C := inv_pos.mpr (mul_pos (width_pos hp) hg)
  have ha : 0≤a := rpow_nonneg hp.2.1.le _
  have hb : 0≤b := rpow_nonneg hp.2.2.le _
  refine ⟨C/4*(∫ x,(K (x+1)-K x)^2),mul_nonneg (by positivity) (integral_nonneg fun _ ↦ sq_nonneg _),?_⟩
  intro s t
  simp_rw [density_twoPiece hp]
  have h := Cusp.twoPiece_hellinger_translation hp.1 hv ha hb hC s t
  change _≤(C/4*(∫ x,(K (x+1)-K x)^2))*|s-t|^(2*p.1+1)
  have he : (C/4*(∫ x,(K (x+1)-K x)^2))*|s-t|^(2*p.1+1)=
      C/4*|s-t|^(2*p.1+1)*(∫ x,(K (x+1)-K x)^2) := by ring
  rw [he]
  exact h

end Asymptotics.SgedSubunit
end
