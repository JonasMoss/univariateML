module

public import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
public import Mathlib.Analysis.SpecificLimits.Basic
public import Mathlib.Analysis.Calculus.ParametricIntegral
public import Mathlib.Analysis.Calculus.Deriv.MeanValue
public import Mathlib.Analysis.SpecialFunctions.Sqrt
public import Mathlib.Analysis.SpecialFunctions.Exp

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Order-one Bessel bounds for NIG

The scaled (K_1) uses the Laplace representation after substitution
(t=1+u/z): (z e^z K_1(z)=\int_0^\infty e^{-u}\sqrt{u(u+2z)}\,du).
This definition only requires order one.
-/

@[expose] public section

namespace UnivariateML.NIGBessel

open Real Set Filter MeasureTheory
open scoped Topology

noncomputable section

def scaled (z : ℝ) : ℝ :=
  ∫ u in Ioi (0:ℝ), exp (-u)*√(u*(u+2*z))

def K1 (z : ℝ) : ℝ := exp (-z)*scaled z/z

def normalized (z : ℝ) : ℝ := scaled z / (√π/2*√(2*z))

private theorem gamma_int (a : ℝ) (ha : 0 < a) :
    IntegrableOn (fun u : ℝ ↦ exp (-u)*u^(a-1)) (Ioi 0) :=
  GammaIntegral_convergent ha

private theorem gamma_zero :
    ∫ u in Ioi (0:ℝ), exp (-u) = 1 := by
  simpa using (Gamma_eq_integral (show (0:ℝ)<1 by norm_num)).symm

private theorem gamma_linear :
    ∫ u in Ioi (0:ℝ), exp (-u)*u = 1 := by
  have h := Gamma_eq_integral (show (0:ℝ)<2 by norm_num)
  norm_num at h
  exact h.symm

private theorem gamma_half :
    ∫ u in Ioi (0:ℝ), exp (-u)*√u = √π/2 := by
  have h := Gamma_eq_integral (show (0:ℝ)<3/2 by norm_num)
  rw [show (3:ℝ)/2-1 = 1/2 by norm_num, show (3:ℝ)/2 = 1/2+1 by norm_num,
    Gamma_add_one (show (1:ℝ)/2 ≠ 0 by norm_num),
    Gamma_one_half_eq] at h
  simp_rw [← sqrt_eq_rpow] at h
  linarith only [h]

private theorem gamma_three_halves :
    ∫ u in Ioi (0:ℝ), exp (-u)*(√u*u) = (3/2)*(√π/2) := by
  calc
    _ = Gamma (5/2) := by
      rw [Gamma_eq_integral (by norm_num : (0:ℝ)<5/2)]
      apply setIntegral_congr_fun measurableSet_Ioi
      intro u hu
      dsimp only
      rw [sqrt_eq_rpow, show (5:ℝ)/2-1 = 1/2+1 by norm_num,
        rpow_add (mem_Ioi.mp hu), rpow_one]
    _ = _ := by
      rw [show (5:ℝ)/2 = 3/2+1 by norm_num, Gamma_add_one (by norm_num),
        show (3:ℝ)/2 = 1/2+1 by norm_num, Gamma_add_one (by norm_num),
        Gamma_one_half_eq]
      ring

private theorem int_zero : IntegrableOn (fun u : ℝ ↦ exp (-u)) (Ioi 0) := by
  simpa using gamma_int 1 (by norm_num)

private theorem int_linear : IntegrableOn (fun u : ℝ ↦ exp (-u)*u) (Ioi 0) := by
  simpa only [show (2:ℝ)-1 = 1 by norm_num, rpow_one] using gamma_int 2 (by norm_num)

private theorem int_half : IntegrableOn (fun u : ℝ ↦ exp (-u)*√u) (Ioi 0) := by
  simpa only [show (3:ℝ)/2-1 = 1/2 by norm_num, ← sqrt_eq_rpow] using
    gamma_int (3/2) (by norm_num)

private theorem int_three_halves :
    IntegrableOn (fun u : ℝ ↦ exp (-u)*(√u*u)) (Ioi 0) := by
  apply (gamma_int (5/2) (by norm_num)).congr
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
  rw [sqrt_eq_rpow, show (5:ℝ)/2-1 = 1/2+1 by norm_num,
    rpow_add (mem_Ioi.mp hu), rpow_one]

private theorem int_upper (z : ℝ) :
    IntegrableOn (fun u : ℝ ↦ exp (-u)*(u+z)) (Ioi 0) := by
  convert int_linear.add (int_zero.mul_const z) using 1
  funext u
  exact mul_add _ _ _

private theorem integrand_upper {z u : ℝ} (hz : 0 ≤ z) (hu : 0 < u) :
    √(u*(u+2*z)) ≤ u+z := by
  rw [sqrt_le_left (by linarith)]
  nlinarith only [sq_nonneg z]

private theorem scaled_int {z : ℝ} (hz : 0 ≤ z) :
    IntegrableOn (fun u : ℝ ↦ exp (-u)*√(u*(u+2*z))) (Ioi 0) := by
  apply (int_upper z).mono'
  · exact (show Continuous (fun u : ℝ ↦ exp (-u)*√(u*(u+2*z))) by fun_prop).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    have hu' := mem_Ioi.mp hu
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
    exact mul_le_mul_of_nonneg_left (integrand_upper hz hu') (exp_nonneg _)

theorem scaled_small_bounds {z : ℝ} (hz : 0 ≤ z) :
    1 ≤ scaled z ∧ scaled z ≤ 1+z := by
  have hind := scaled_int hz
  constructor
  · rw [← gamma_linear, scaled]
    apply setIntegral_mono_on int_linear hind measurableSet_Ioi
    intro u hu
    have hp := mem_Ioi.mp hu
    apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
    calc
      u = √(u^2) := (sqrt_sq hp.le).symm
      _ ≤ _ := by
        apply sqrt_le_sqrt
        nlinarith only [mul_nonneg hp.le hz]
  · have h := setIntegral_mono_on hind (int_upper z) measurableSet_Ioi
      (fun u hu ↦ mul_le_mul_of_nonneg_left (integrand_upper hz (mem_Ioi.mp hu))
        (exp_nonneg _))
    have he : (fun u : ℝ ↦ exp (-u)*(u+z)) =
        (fun u ↦ exp (-u)*u+exp (-u)*z) := funext fun _ ↦ mul_add _ _ _
    rw [he] at h
    rw [integral_add int_linear (int_zero.mul_const _), gamma_linear,
      integral_mul_const, gamma_zero, one_mul] at h
    exact h

theorem scaled_jensen_bounds {z : ℝ} (hz : 0 < z) :
    (√π/2)*√(2*z) ≤ scaled z ∧ scaled z ≤ (√π/2)*√(2*z+3/2) := by
  let c := √(2*z+3/2)
  have hc : 0 < c := sqrt_pos.2 (by positivity)
  have hc2 : c^2 = 2*z+3/2 := sq_sqrt (by positivity)
  have hind := scaled_int hz.le
  constructor
  · have hi := int_half.mul_const (√(2*z))
    have h := setIntegral_mono_on hi hind measurableSet_Ioi (fun u hu ↦ by
      have hp := mem_Ioi.mp hu
      rw [mul_assoc, ← sqrt_mul hp.le]
      apply mul_le_mul_of_nonneg_left (sqrt_le_sqrt _) (exp_nonneg _)
      nlinarith only [sq_nonneg u])
    rwa [integral_mul_const, gamma_half] at h
  · let A := c-(3/2)/(2*c)
    let B := (2*c)⁻¹
    have hi := (int_half.mul_const A).add (int_three_halves.mul_const B)
    have h := setIntegral_mono_on hind hi measurableSet_Ioi (fun u hu ↦ by
      have hp := mem_Ioi.mp hu
      change _ ≤ exp (-u)*√u*A+exp (-u)*(√u*u)*B
      rw [sqrt_mul hp.le]
      have he : exp (-u)*√u*A+exp (-u)*(√u*u)*B =
          exp (-u)*√u*(A+u*B) := by ring
      rw [he, ← mul_assoc]
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      dsimp [A, B]
      rw [show c-(3/2)/(2*c)+u*(2*c)⁻¹ = (c^2+(u+2*z))/(2*c) by
        field_simp [hc.ne']
        linarith only [hc2]]
      apply (le_div_iff₀ (by positivity)).2
      nlinarith only [sq_sqrt (by positivity : 0 ≤ u+2*z), sq_nonneg (√(u+2*z)-c)])
    simp only [Pi.add_apply] at h
    rw [integral_add (int_half.mul_const A) (int_three_halves.mul_const B),
      integral_mul_const, integral_mul_const, gamma_half, gamma_three_halves] at h
    change scaled z ≤ √π/2*c
    have he : √π/2*A + (3/2*(√π/2))*B = √π/2*c := by
      dsimp [A, B]
      ring
    exact h.trans_eq he

theorem normalized_bounds {z : ℝ} (hz : 0 < z) :
    1 ≤ normalized z ∧ normalized z ≤ √(1+3/(4*z)) := by
  have hp : 0 < √π/2*√(2*z) := by positivity
  have h := scaled_jensen_bounds hz
  refine ⟨(le_div_iff₀ hp).2 (by simpa using h.1), (div_le_iff₀ hp).2 ?_⟩
  have he : √(1+3/(4*z))*√(2*z) = √(2*z+3/2) := by
    rw [← sqrt_mul (by positivity)]
    congr 1
    field_simp [hz.ne']
    ring
  calc
    scaled z ≤ √π/2*√(2*z+3/2) := h.2
    _ = √(1+3/(4*z))*(√π/2*√(2*z)) := by rw [← he]; ring

theorem normalized_tendsto_one : Tendsto normalized atTop (𝓝 1) := by
  have h : Tendsto (fun z : ℝ ↦ 3/(4*z)) atTop (𝓝 0) := by
    have hh := tendsto_inv_atTop_zero.const_mul (3/4 : ℝ)
    simpa only [mul_zero, div_eq_mul_inv, mul_assoc, mul_inv_rev, mul_comm (4:ℝ)⁻¹] using hh
  have hu : Tendsto (fun z : ℝ ↦ √(1+3/(4*z))) atTop (𝓝 1) := by
    simpa only [add_zero, sqrt_one] using (h.const_add 1).sqrt
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    exact (normalized_bounds hz).1
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    exact (normalized_bounds hz).2

theorem z_mul_K1_tendsto_one : Tendsto (fun z ↦ z*K1 z) (𝓝[>] 0) (𝓝 1) := by
  have h : Tendsto (fun z : ℝ ↦ z) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have he : Tendsto (fun z : ℝ ↦ exp (-z)) (𝓝[>] 0) (𝓝 1) := by
    simpa only [neg_zero, exp_zero, Function.comp_def] using continuous_exp.continuousAt.tendsto.comp h.neg
  have hu : Tendsto (fun z : ℝ ↦ exp (-z)*(1+z)) (𝓝[>] 0) (𝓝 1) := by
    simpa only [add_zero, mul_one] using he.mul (h.const_add 1)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' he hu
  · filter_upwards [self_mem_nhdsWithin] with z (hz : 0 < z)
    rw [K1, show z*(exp (-z)*scaled z/z) = exp (-z)*scaled z by
      field_simp [hz.ne']]
    simpa only [mul_one] using mul_le_mul_of_nonneg_left
      (scaled_small_bounds hz.le).1 (exp_nonneg (-z))
  · filter_upwards [self_mem_nhdsWithin] with z (hz : 0 < z)
    rw [K1, show z*(exp (-z)*scaled z/z) = exp (-z)*scaled z by
      field_simp [hz.ne']]
    exact mul_le_mul_of_nonneg_left (scaled_small_bounds hz.le).2 (exp_nonneg (-z))

def prefactor (α δ q : ℝ) : ℝ := δ*scaled (α*q)/(π*q^2)

theorem prefactor_bounds {α δ q : ℝ} (ha : 0 < α) (hd : 0 < δ) (hq : 0 < q) :
    (δ/(π*q^2)+√(α*δ^2/(2*π*q^3)))/2 ≤ prefactor α δ q ∧
    prefactor α δ q ≤ √(α*δ^2/(2*π*q^3)+3*δ^2/(8*π*q^4)) ∧
    prefactor α δ q ≤ δ/(π*q^2)+√(α*δ^2/(2*π*q^3)) := by
  let D := δ/(π*q^2)
  let H := √(α*δ^2/(2*π*q^3))
  let U := √(α*δ^2/(2*π*q^3)+3*δ^2/(8*π*q^4))
  have hD : 0 < D := by dsimp [D]; positivity
  have hH : H = D*(√π/2*√(2*(α*q))) := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
    dsimp [D]
    rw [← sq, mul_pow, mul_pow, div_pow, div_pow, sq_sqrt pi_pos.le,
      sq_sqrt (by positivity : 0 ≤ 2*(α*q))]
    field_simp [pi_ne_zero, hq.ne']
  have hU : U = D*(√π/2*√(2*(α*q)+3/2)) := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
    dsimp [D]
    rw [← sq, mul_pow, mul_pow, div_pow, div_pow, sq_sqrt pi_pos.le,
      sq_sqrt (by positivity : 0 ≤ 2*(α*q)+3/2)]
    field_simp [pi_ne_zero, hq.ne']
    ring
  have he : prefactor α δ q = D*scaled (α*q) := by
    unfold prefactor D
    ring
  have hlo := (scaled_small_bounds (mul_pos ha hq).le).1
  have hj := scaled_jensen_bounds (mul_pos ha hq)
  have hl₁ : D ≤ prefactor α δ q := by
    rw [he, ← mul_one D]
    simpa only [mul_one] using mul_le_mul_of_nonneg_left hlo hD.le
  have hl₂ : H ≤ prefactor α δ q := by
    rw [he, hH]
    exact mul_le_mul_of_nonneg_left hj.1 hD.le
  have hu : prefactor α δ q ≤ U := by
    rw [he, hU]
    exact mul_le_mul_of_nonneg_left hj.2 hD.le
  have hsum : prefactor α δ q ≤ D+H := by
    let c := √(2*(α*q))
    have hc : 0 ≤ c := sqrt_nonneg _
    have hc2 : c^2 = 2*(α*q) := sq_sqrt (by positivity)
    have hi := int_linear.add (int_half.mul_const c)
    have hh := setIntegral_mono_on (scaled_int (mul_pos ha hq).le) hi
      measurableSet_Ioi (fun u hu ↦ by
        have hp := mem_Ioi.mp hu
        change _ ≤ exp (-u)*u+exp (-u)*√u*c
        rw [show exp (-u)*u+exp (-u)*√u*c = exp (-u)*(u+√u*c) by ring]
        apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
        rw [sqrt_le_left (by positivity)]
        have hcross := mul_nonneg hp.le (mul_nonneg (sqrt_nonneg u) hc)
        have hsq : (√u*c)^2 = u*(2*(α*q)) := by rw [mul_pow, sq_sqrt hp.le, hc2]
        nlinarith only [hcross, hsq])
    simp only [Pi.add_apply] at hh
    rw [integral_add int_linear (int_half.mul_const c), integral_mul_const,
      gamma_linear, gamma_half] at hh
    rw [he, hH, show D+D*(√π/2*√(2*(α*q))) = D*(1+√π/2*c) by
      dsimp [c]; ring]
    exact mul_le_mul_of_nonneg_left hh hD.le
  exact ⟨by linarith only [hl₁, hl₂], hu, hsum⟩

def slope (z : ℝ) : ℝ :=
  ∫ u in Ioi (0:ℝ), exp (-u)*(u/√(u*(u+2*z)))

private theorem slope_le_integrand {u z : ℝ} (hu : 0 < u) (hz : 0 ≤ z) :
    u/√(u*(u+2*z)) ≤ 1 := by
  have h := sqrt_le_sqrt (show u^2 ≤ u*(u+2*z) by
    nlinarith only [mul_nonneg hu.le hz])
  rw [sqrt_sq hu.le] at h
  rw [div_le_iff₀ (by positivity), one_mul]
  exact h

private theorem slope_int {z : ℝ} (hz : 0 ≤ z) :
    IntegrableOn (fun u : ℝ ↦ exp (-u)*(u/√(u*(u+2*z)))) (Ioi 0) := by
  apply int_zero.mono'
  · exact (show Measurable (fun u : ℝ ↦ exp (-u)*(u/√(u*(u+2*z)))) by fun_prop).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    have hp := mem_Ioi.mp hu
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
    simpa only [mul_one] using mul_le_mul_of_nonneg_left
      (slope_le_integrand hp hz) (exp_nonneg (-u))

theorem scaled_hasDerivAt {z : ℝ} (hz : 0 < z) : HasDerivAt scaled (slope z) z := by
  apply (hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (μ := volume.restrict (Ioi 0)) (s := Ioi 0)
    (F := fun z u : ℝ ↦ exp (-u)*√(u*(u+2*z)))
    (F' := fun z u : ℝ ↦ exp (-u)*(u/√(u*(u+2*z))))
    (bound := fun u : ℝ ↦ exp (-u))
    (Ioi_mem_nhds hz) ?_ (scaled_int hz.le) (slope_int hz.le).aestronglyMeasurable
    ?_ int_zero ?_).2
  · exact Eventually.of_forall fun z ↦
      (show Continuous (fun u : ℝ ↦ exp (-u)*√(u*(u+2*z))) by fun_prop).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    intro a ha
    have hp := mem_Ioi.mp hu
    have ha' := mem_Ioi.mp ha
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
    simpa only [mul_one] using mul_le_mul_of_nonneg_left
      (slope_le_integrand hp ha'.le) (exp_nonneg (-u))
  · filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    intro a ha
    have hp := mem_Ioi.mp hu
    have ha' := mem_Ioi.mp ha
    have h := (((((hasDerivAt_id a).const_mul 2).const_add u).const_mul u).sqrt
      (by positivity : u*(u+2*a) ≠ 0)).const_mul (exp (-u))
    convert h using 1
    · rfl
    · simp only [id_eq, mul_one]
      ring

theorem slope_continuousWithinAt {z : ℝ} (hz : 0 ≤ z) :
    ContinuousWithinAt slope (Ici 0) z := by
  apply tendsto_integral_filter_of_dominated_convergence (fun u : ℝ ↦ exp (-u))
  · exact Eventually.of_forall fun a ↦
      (show Measurable (fun u : ℝ ↦ exp (-u)*(u/√(u*(u+2*a)))) by fun_prop).aestronglyMeasurable
  · filter_upwards [self_mem_nhdsWithin] with a (ha : 0 ≤ a)
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    have hp := mem_Ioi.mp hu
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
    simpa only [mul_one] using mul_le_mul_of_nonneg_left
      (slope_le_integrand hp ha) (exp_nonneg (-u))
  · exact int_zero
  · filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    have hp := mem_Ioi.mp hu
    have hc : ContinuousAt (fun a : ℝ ↦ exp (-u)*(u/√(u*(u+2*a)))) z := by
      have h : Continuous (fun a : ℝ ↦ √(u*(u+2*a))) := by fun_prop
      exact (continuousAt_const.div h.continuousAt (by positivity)).const_mul _
    exact hc.continuousWithinAt

theorem slope_at_zero : slope 0 = 1 := by
  unfold slope
  rw [← gamma_zero]
  apply setIntegral_congr_fun measurableSet_Ioi
  intro u hu
  have hp := mem_Ioi.mp hu
  change exp (-u)*(u/√(u*(u+2*0))) = exp (-u)
  rw [mul_zero, add_zero, ← sq, sqrt_sq hp.le, div_self hp.ne', mul_one]

theorem slope_bounds {z : ℝ} (hz : 0 < z) : 0 < slope z ∧ slope z ≤ scaled z/(2*z) := by
  constructor
  · unfold slope
    have hp : ∀ u ∈ Ioi (0:ℝ), 0 < exp (-u)*(u/√(u*(u+2*z))) := by
      intro u hu
      have h := mem_Ioi.mp hu
      positivity
    have hn : ∀ᵐ u ∂volume.restrict (Ioi (0:ℝ)),
        0 < exp (-u)*(u/√(u*(u+2*z))) :=
      (ae_restrict_mem measurableSet_Ioi).mono hp
    apply (integral_pos_iff_support_of_nonneg_ae (hn.mono fun _ h ↦ h.le)
      (slope_int hz.le)).2
    have hs : Ioi (0:ℝ) ⊆ Function.support
        (fun u ↦ exp (-u)*(u/√(u*(u+2*z)))) := fun u hu ↦ (hp u hu).ne'
    have hm := measure_mono (μ := volume.restrict (Ioi 0)) hs
    rw [Measure.restrict_apply measurableSet_Ioi, inter_self, Real.volume_Ioi] at hm
    exact (show (0:ENNReal) < ⊤ by simp).trans_le hm
  · unfold slope scaled
    rw [div_eq_mul_inv, ← integral_mul_const]
    apply setIntegral_mono_on (slope_int hz.le) ((scaled_int hz.le).mul_const _)
      measurableSet_Ioi
    intro u hu
    have hp := mem_Ioi.mp hu
    have hq : 0 < √(u*(u+2*z)) := by positivity
    rw [mul_assoc, ← div_eq_mul_inv]
    apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
    rw [div_le_div_iff₀ hq (by positivity), ← sq, sq_sqrt (by positivity)]
    nlinarith only [sq_nonneg u]

theorem scaled_mono : MonotoneOn scaled (Ici 0) := by
  intro a ha b hb hab
  apply setIntegral_mono_on (scaled_int ha) (scaled_int hb) measurableSet_Ioi
  intro u hu
  have hp := mem_Ioi.mp hu
  apply mul_le_mul_of_nonneg_left (sqrt_le_sqrt _) (exp_nonneg _)
  nlinarith only [mul_nonneg hp.le (sub_nonneg.mpr hab)]

theorem slope_antitone : AntitoneOn slope (Ici 0) := by
  intro a ha b hb hab
  apply setIntegral_mono_on (slope_int hb) (slope_int ha) measurableSet_Ioi
  intro u hu
  have hp := mem_Ioi.mp hu
  have hq : 0 < √(u*(u+2*a)) := by change 0 ≤ a at ha; positivity
  apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
  apply div_le_div_of_nonneg_left hp.le hq (sqrt_le_sqrt _)
  nlinarith only [mul_nonneg hp.le (sub_nonneg.mpr hab)]

def scaledK0 (z : ℝ) : ℝ :=
  ∫ u in Ioi (0:ℝ), exp (-u)/√(u*(u+2*z))

def K0 (z : ℝ) : ℝ := exp (-z)*scaledK0 z

private theorem k0_int {z : ℝ} (hz : 0 < z) :
    IntegrableOn (fun u : ℝ ↦ exp (-u)/√(u*(u+2*z))) (Ioi 0) := by
  apply ((gamma_int (1/2) (by norm_num)).mul_const (√(2*z))⁻¹).mono'
  · exact (show Measurable (fun u : ℝ ↦ exp (-u)/√(u*(u+2*z))) by fun_prop).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    have hp := mem_Ioi.mp hu
    change ‖exp (-u)/√(u*(u+2*z))‖ ≤ exp (-u)*u^((1:ℝ)/2-1)*(√(2*z))⁻¹
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity),
      show (1:ℝ)/2-1 = -(1/2) by norm_num, rpow_neg hp.le, ← sqrt_eq_rpow,
      div_eq_mul_inv, mul_assoc, ← mul_inv, ← sqrt_mul hp.le]
    apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
    apply inv_anti₀ (by positivity)
    apply sqrt_le_sqrt
    nlinarith only [sq_nonneg u]

theorem scaled_sub_slope {z : ℝ} (hz : 0 < z) :
    scaled z - slope z = z*scaledK0 z := by
  let f (u : ℝ) := exp (-u)*√(u*(u+2*z))
  let F (u : ℝ) := exp (-u)*(u/√(u*(u+2*z))) +
    z*(exp (-u)/√(u*(u+2*z))) - f u
  have hf : Continuous f := by dsimp [f]; fun_prop
  have hder (u : ℝ) (hu : u ∈ Ioi 0) : HasDerivAt f (F u) u := by
    have hp := mem_Ioi.mp hu
    have hq : 0 < √(u*(u+2*z)) := by positivity
    have h := ((hasDerivAt_id u).neg.exp).mul
      (((hasDerivAt_id u).mul ((hasDerivAt_id u).add_const (2*z))).sqrt
        (by positivity : u*(u+2*z) ≠ 0))
    convert h using 1
    · rfl
    · dsimp [F, f]
      field_simp [hq.ne']
      ring
  have hint : IntegrableOn F (Ioi 0) :=
    ((slope_int hz.le).add ((k0_int hz).const_mul z)).sub (scaled_int hz.le)
  have hlim : Tendsto f atTop (𝓝 0) := by
    have h := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).add
      (tendsto_exp_neg_atTop_nhds_zero.const_mul z)
    have h' : Tendsto (fun u : ℝ ↦ exp (-u)*(u+z)) atTop (𝓝 0) := by
      convert h using 1
      · funext u
        simp only [pow_one]
        ring
      · ring
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h'
    · exact Eventually.of_forall fun _ ↦ by dsimp [f]; positivity
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with u hu
      exact mul_le_mul_of_nonneg_left (integrand_upper hz.le hu) (exp_nonneg _)
  have h := integral_Ioi_of_hasDerivAt_of_tendsto hf.continuousAt.continuousWithinAt
    hder hint hlim
  have hf₀ : f 0 = 0 := by simp [f]
  rw [hf₀, sub_zero] at h
  change (∫ u in Ioi (0:ℝ), F u) = 0 at h
  let L (u : ℝ) := exp (-u)*(u/√(u*(u+2*z)))
  let R (u : ℝ) := z*(exp (-u)/√(u*(u+2*z)))
  have hiL : IntegrableOn L (Ioi 0) := slope_int hz.le
  have hiR : IntegrableOn R (Ioi 0) := (k0_int hz).const_mul z
  have hie : (∫ u in Ioi (0:ℝ), F u) =
      (∫ u in Ioi (0:ℝ), L u)+(∫ u in Ioi (0:ℝ), R u)-
        (∫ u in Ioi (0:ℝ), f u) := by
    exact (integral_sub (hiL.add hiR) (scaled_int hz.le)).trans
      (congrArg (fun r : ℝ ↦ r-(∫ u in Ioi (0:ℝ), f u)) (integral_add hiL hiR))
  rw [hie] at h
  have hr : (∫ u in Ioi (0:ℝ), R u) = z*scaledK0 z := integral_const_mul _ _
  rw [hr] at h
  change slope z + z*scaledK0 z - scaled z = 0 at h
  linarith only [h]

theorem scaled_zero : scaled 0 = 1 := by
  have h := scaled_small_bounds (show (0:ℝ) ≤ 0 by rfl)
  linarith only [h.1, h.2]

theorem scaled_continuousOn : ContinuousOn scaled (Ici 0) := by
  intro z hz
  have h : 0 ≤ z := hz
  rcases h.eq_or_lt with hz' | hz'
  · subst z
    change Tendsto scaled (𝓝[≥] 0) (𝓝 (scaled 0))
    rw [scaled_zero]
    have ht : Tendsto (fun z : ℝ ↦ z) (𝓝[≥] 0) (𝓝 0) := nhdsWithin_le_nhds
    have hu : Tendsto (fun z : ℝ ↦ 1+z) (𝓝[≥] 0) (𝓝 1) := by
      simpa only [add_zero] using ht.const_add 1
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    · filter_upwards [self_mem_nhdsWithin] with z (hz : 0 ≤ z)
      exact (scaled_small_bounds hz).1
    · filter_upwards [self_mem_nhdsWithin] with z (hz : 0 ≤ z)
      exact (scaled_small_bounds hz).2
  · exact (scaled_hasDerivAt hz').continuousAt.continuousWithinAt

theorem scaled_right_derivative : HasDerivWithinAt scaled 1 (Ioi 0) 0 := by
  apply (hasDerivWithinAt_iff_tendsto_slope' (by simp : (0:ℝ) ∉ Ioi 0)).2
  have h := (slope_continuousWithinAt (z := 0) le_rfl).mono
    (Ioi_subset_Ici_self : Ioi (0:ℝ) ⊆ Ici 0)
  change Tendsto slope (𝓝[>] 0) (𝓝 (slope 0)) at h
  rw [show slope 0 = 1 from slope_at_zero] at h
  have h' : Tendsto slope (𝓝[>] 0) (𝓝 1) := h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' h' tendsto_const_nhds
  all_goals
    filter_upwards [self_mem_nhdsWithin] with z (hz : 0 < z)
    obtain ⟨c, hc, he⟩ := exists_deriv_eq_slope scaled hz
      (scaled_continuousOn.mono (fun _ hx ↦ hx.1))
      (fun x hx ↦ (scaled_hasDerivAt hx.1).differentiableAt.differentiableWithinAt)
    rw [(scaled_hasDerivAt hc.1).deriv] at he
    rw [slope_def_field, ← he]
  · exact slope_antitone hc.1.le hz.le hc.2.le
  · rw [← slope_at_zero]
    exact slope_antitone le_rfl hc.1.le hc.1.le

end
end UnivariateML.NIGBessel
end
