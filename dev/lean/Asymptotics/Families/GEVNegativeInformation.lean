module

public import Asymptotics.Families.GEVExpPoly
public import Asymptotics.Endpoint.GEVScore
import all Asymptotics.Families.FrechetScore

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "d" => LocScale.baseDensity Gumbel.loss
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
open Frechet

private theorem plus {r : ℝ} {f g : ℝ→ℝ}
    (hf : f∈expPoly r) (hg : g∈expPoly r) : (fun z ↦ f z+g z)∈expPoly r := by
  exact (expPoly r).add_mem hf hg

private theorem minus {r : ℝ} {f g : ℝ→ℝ}
    (hf : f∈expPoly r) (hg : g∈expPoly r) : (fun z ↦ f z-g z)∈expPoly r := by
  exact (expPoly r).sub_mem hf hg

private theorem scale {r : ℝ} {f : ℝ→ℝ} (hf : f∈expPoly r) (c : ℝ) :
    (fun z ↦ c*f z)∈expPoly r := (expPoly r).smul_mem c hf

private theorem divc {r : ℝ} {f : ℝ→ℝ} (hf : f∈expPoly r) (c : ℝ) :
    (fun z ↦ f z/c)∈expPoly r := by
  convert scale hf c⁻¹ using 1
  funext z
  ring

private theorem mulc {r : ℝ} {f : ℝ→ℝ} (hf : f∈expPoly r) (c : ℝ) :
    (fun z ↦ f z*c)∈expPoly r := by
  convert scale hf c using 1
  funext z
  ring

theorem neg_velocity_poly {k s : ℝ} (hk : k<0) (h : Param) :
    velocity k s h∈expPoly k⁻¹ := by
  have hr : k⁻¹≤0 := (inv_lt_zero.mpr hk).le
  exact minus (minus (divc (scale (expPoly_id hr) h.1) k)
    (scale (expPoly_exp (r:=k⁻¹) le_rfl) (h.2.1*k/s))) (expPoly_const _ hr)

theorem neg_velocityZ_poly {k s : ℝ} (hk : k<0) (h : Param) :
    velocityZ k s h∈expPoly k⁻¹ :=
  plus (expPoly_const _ (inv_lt_zero.mpr hk).le) (scale (expPoly_exp (r:=k⁻¹) le_rfl) (h.2.1/s))

theorem neg_velocityZZ_poly {k s : ℝ} (hk : k<0) (h : Param) :
    velocityZZ k s h∈expPoly k⁻¹ :=
  scale (expPoly_exp (r:=k⁻¹) le_rfl) (-h.2.1/(k*s))

theorem neg_velocityP_poly {k s : ℝ} (hk : k<0) (h : Param) :
    velocityP k s h∈expPoly k⁻¹ := by
  have hr : k⁻¹≤0 := (inv_lt_zero.mpr hk).le
  have h₁ := plus (expPoly_const (h.1/s-k*h.2.2/s^2) le_rfl)
    (divc (scale (expPoly_id le_rfl) h.1) (k*s))
  have h₂ := expPoly_mul (scale (expPoly_exp (r:=k⁻¹) le_rfl) h.2.1) h₁
  rw [add_zero] at h₂
  exact minus (minus (divc (scale (expPoly_id hr) (-h.1^2)) (k^2)) h₂)
    (expPoly_const _ hr)

theorem neg_velocityPZ_poly {k s : ℝ} (hk : k<0) (h : Param) :
    velocityPZ k s h∈expPoly k⁻¹ := by
  have hr : k⁻¹≤0 := (inv_lt_zero.mpr hk).le
  have h₁ := plus (expPoly_const (h.1/s-k*h.2.2/s^2) le_rfl)
    (divc (scale (expPoly_id le_rfl) h.1) (k*s))
  have h₂ := expPoly_mul (scale (expPoly_exp (r:=k⁻¹) le_rfl) h.2.1) h₁
  rw [add_zero] at h₂
  exact minus (plus (expPoly_const _ hr) (divc h₂ k))
    (divc (mulc (scale (expPoly_exp (r:=k⁻¹) le_rfl) h.2.1) h.1) (k*s))

private theorem exp_minus_one_poly : (fun z : ℝ ↦ exp (-z)-1)∈expPoly 0 := by
  have h := minus (expPoly_exp (r:=0) (t:=1) zero_le_one) (expPoly_const 1 le_rfl)
  simpa using h

private theorem mul0 {r : ℝ} {f g : ℝ→ℝ} (hf : f∈expPoly 0) (hg : g∈expPoly r) :
    (fun z ↦ f z*g z)∈expPoly r := by
  simpa only [zero_add] using expPoly_mul hf hg

theorem neg_projectedS_poly {k s : ℝ} (hk : k<0) (h : Param) :
    projectedS k s h∈expPoly k⁻¹ :=
  plus (neg_velocityZ_poly hk h) (mul0 exp_minus_one_poly (neg_velocity_poly hk h))

theorem neg_projectedSZ_poly {k s : ℝ} (hk : k<0) (h : Param) :
    projectedSZ k s h∈expPoly k⁻¹ := by
  have he : (fun z : ℝ ↦ exp (-z))∈expPoly 0 := by
    simpa using expPoly_exp (r:=0) (t:=1) zero_le_one
  exact plus (minus (neg_velocityZZ_poly hk h) (mul0 he (neg_velocity_poly hk h)))
    (mul0 exp_minus_one_poly (neg_velocityZ_poly hk h))

theorem neg_transportedH_poly {k s : ℝ} (hk : k<0) (h : Param) :
    transportedH k s h∈expPoly (k⁻¹+k⁻¹) := by
  have hr := inv_lt_zero.mpr hk
  exact plus (expPoly_mono (show k⁻¹+k⁻¹≤k⁻¹ by linarith)
    (plus (neg_velocityPZ_poly hk h) (mul0 exp_minus_one_poly (neg_velocityP_poly hk h))))
    (expPoly_mul (neg_projectedSZ_poly hk h) (neg_velocity_poly hk h))

theorem neg_tilt_threshold {k : ℝ} (hk : k < -2) : -1<k⁻¹+k⁻¹ := by
  have hk0 : k<0 := by linarith
  have h : -1/2<k⁻¹ := by
    rw [← one_div]
    apply (lt_div_iff_of_neg hk0).mpr
    linarith
  linarith

private theorem velocity_derivative {k s : ℝ} (hk : k≠0) (h : Param) (z : ℝ) :
    HasDerivAt (velocity k s h) (velocityZ k s h z) z := by
  have he := (((hasDerivAt_id z).const_mul k⁻¹).neg).exp
  have H := ((((hasDerivAt_id z).const_mul h.1).div_const k).sub
    (he.const_mul (h.2.1*k/s))).sub_const (h.2.2*k/s)
  convert H using 1
  · rfl
  · simp [velocityZ,id_eq]
    field_simp [hk]

private theorem projectedS_derivative {k s : ℝ} (hk : k≠0) (h : Param) (z : ℝ) :
    HasDerivAt (projectedS k s h) (projectedSZ k s h z) z := by
  have he := (((hasDerivAt_id z).neg).exp).sub_const 1
  convert (velocityZ_hasDerivAt k s h z).add (he.mul (velocity_derivative hk h z)) using 1
  · rfl
  · unfold projectedSZ
    simp
    ring

private theorem weighted_zero {r t : ℝ} (hr : -1<r) (ht : -1<t)
    {F H : ℝ→ℝ} (hF : F∈expPoly r) (hH : H∈expPoly t)
    (hd : ∀ z, HasDerivAt (fun x ↦ d x*F x) (d z*H z) z) :
    (∫ z,H z ∂standardLaw)=0 := by
  have h := integral_eq_zero_of_hasDerivAt_of_integrable hd
    (expPoly_weighted_integrable ht hH) (expPoly_weighted_integrable hr hF)
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold LocScale.baseDensity Gumbel.loss
    fun_prop
  rw [standardLaw,integral_withDensity_eq_integral_toReal_smul hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hd0 (z : ℝ) : 0≤d z := (exp_pos _).le
  simp_rw [ENNReal.toReal_ofReal (hd0 _),smul_eq_mul]
  exact h

/-- Centeredness of the actual transported score, without requiring any
fourth inverse-gap moment. -/
theorem negative_projectedS_mean {k s : ℝ} (hk : k < -2) (h : Param) :
    (∫ z,projectedS k s h z ∂standardLaw)=0 := by
  have hk0 : k<0 := by linarith
  have hr := neg_tilt_threshold hk
  have hr' : -1<k⁻¹ := by linarith [inv_lt_zero.mpr hk0]
  apply weighted_zero hr' hr' (neg_velocity_poly (s:=s) hk0 h) (neg_projectedS_poly hk0 h)
  intro z
  refine ((density_hasDerivAt z).mul (velocity_derivative (s:=s) hk0.ne h z)).congr_deriv ?_
  unfold projectedS
  ring

/-- Information identity for the finite negative-shape transported log
likelihood. The worst tilt is 2/k, so the exact regular condition k<-2
is sufficient. -/
theorem negative_transported_information_identity {k s : ℝ} (hk : k < -2) (h : Param) :
    (∫ z,transportedH k s h z ∂standardLaw)=
      -(∫ z,(projectedS k s h z)^2 ∂standardLaw) := by
  have hk0 : k<0 := by linarith
  have hr := neg_tilt_threshold hk
  let v := velocity k s h
  let W := velocityP k s h
  let S := projectedS k s h
  let F := fun z ↦ W z+v z*S z
  let H := fun z ↦ transportedH k s h z+(S z)^2
  have hF : F∈expPoly (k⁻¹+k⁻¹) :=
    plus (expPoly_mono (by linarith [inv_lt_zero.mpr hk0]) (neg_velocityP_poly hk0 h))
      (expPoly_mul (neg_velocity_poly (s:=s) hk0 h) (neg_projectedS_poly hk0 h))
  have hsq : (fun z ↦ (S z)^2)∈expPoly (k⁻¹+k⁻¹) := by
    simpa only [pow_two] using expPoly_mul (neg_projectedS_poly hk0 h) (neg_projectedS_poly hk0 h)
  have hH : H∈expPoly (k⁻¹+k⁻¹) := plus (neg_transportedH_poly hk0 h) hsq
  have hi : (∫ z,H z ∂standardLaw)=0 := by
    apply weighted_zero hr hr hF hH
    intro z
    have hd := (density_hasDerivAt z).mul ((velocityP_hasDerivAt k s h z).add
      ((velocity_derivative (s:=s) hk0.ne h z).mul (projectedS_derivative (s:=s) hk0.ne h z)))
    refine hd.congr_deriv ?_
    unfold H transportedH S
    simp only [Pi.add_apply,Pi.mul_apply]
    rw [show projectedS k s h z=velocityZ k s h z+(exp (-z)-1)*velocity k s h z from rfl]
    ring
  unfold H S at hi
  rw [integral_add (expPoly_integrable hr (neg_transportedH_poly hk0 h))
    (expPoly_integrable hr hsq)] at hi
  linarith

end Asymptotics.GEVRegular
end
