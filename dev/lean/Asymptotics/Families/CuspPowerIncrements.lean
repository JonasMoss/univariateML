module

public import Asymptotics.Families.GedSubunitMoments
public import Asymptotics.Families.SgedSubunitMoments
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false
public section
open Real MeasureTheory Set
open scoped ENNReal

namespace Asymptotics.Cusp

noncomputable def positivePower (v x : ℝ) := (max x 0)^v

theorem power_increment_tail {v x h : ℝ} (hv : 0 < v) (hv1 : v ≤ 1)
    (hx : 0 < x) (hh : 0 < h) :
    0 ≤ (x+h)^v-x^v ∧ (x+h)^v-x^v ≤ v*h*x^(v-1) := by
  have hc := continuous_rpow_const hv.le
  have hxd : x < x+h := by linarith
  obtain ⟨z,hz,he⟩ := exists_deriv_eq_slope (fun t : ℝ ↦ t^v) hxd hc.continuousOn
    (fun t ht ↦ (hasDerivAt_rpow_const (Or.inl (hx.trans ht.1).ne') (p:=v)).differentiableAt.differentiableWithinAt)
  rw [(hasDerivAt_rpow_const (Or.inl (hx.trans hz.1).ne') (p:=v)).deriv,
    show x+h-x=h by ring] at he
  have hpow := rpow_le_rpow_of_nonpos hx hz.1.le (by linarith : v-1≤0)
  have he' := (eq_div_iff hh.ne').mp he
  constructor
  · exact sub_nonneg.mpr (rpow_le_rpow hx.le hxd.le hv.le)
  · nlinarith [mul_le_mul_of_nonneg_left hpow (show 0≤v*h by positivity)]

theorem positivePower_continuous {v : ℝ} (hv : 0 < v) : Continuous (positivePower v) :=
  (continuous_rpow_const hv.le).comp (continuous_id.max continuous_const)

theorem positivePower_increment_unit_sq_integrable {v : ℝ} (hv : 0<v) (hv2 : v<1/2) :
    Integrable (fun x ↦ (positivePower v (x+1)-positivePower v x)^2) := by
  let F := fun x ↦ (positivePower v (x+1)-positivePower v x)^2
  have hc : Continuous F := (((positivePower_continuous hv).comp
    (continuous_id.add continuous_const)).sub (positivePower_continuous hv)).pow 2
  have hmid : IntegrableOn F (Ioc (-1) 1) :=
    (hc.intervalIntegrable (-1) 1).1
  have hleft : IntegrableOn F (Iic (-1)) := by
    have he : F =ᵐ[volume.restrict (Iic (-1))] (fun _ ↦ (0:ℝ)) := by
      filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Iic] with x hx
      have hx' : x ≤ -1 := hx
      simp [F,positivePower,max_eq_right (show x+1≤0 by linarith),
        max_eq_right (show x≤0 by linarith),zero_rpow hv.ne']
    exact (integrable_congr he).mpr (integrable_zero _ _ _)
  have hright : IntegrableOn F (Ioi 1) := by
    apply ((integrableOn_Ioi_rpow_of_lt (a:=2*v-2) (by linarith) zero_lt_one).const_mul (v^2)).mono'
      hc.measurable.aestronglyMeasurable
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioi] with x hx
    have hx0 : 0<x := zero_lt_one.trans hx
    have h := power_increment_tail hv (by linarith) hx0 one_pos
    have hs : ((x+1)^v-x^v)^2 ≤ (v*1*x^(v-1))^2 := by
      have hnon : 0≤v*1*x^(v-1) := by positivity
      nlinarith [mul_nonneg (sub_nonneg.mpr h.2) (add_nonneg h.1 hnon)]
    dsimp [F,positivePower]
    rw [max_eq_left hx0.le,max_eq_left (by positivity : 0≤x+1),abs_of_nonneg (sq_nonneg _)]
    have hpow : (v*1*x^(v-1))^2 = v^2*x^(2*v-2) := by
      rw [mul_one,mul_pow,← rpow_natCast (x^(v-1)) 2,← rpow_mul hx0.le]
      norm_num
      ring_nf <;> simp
    exact hs.trans_eq hpow
  have hu : Iic (-1:ℝ) ∪ Ioc (-1) 1 ∪ Ioi 1 = univ := by
    ext x
    simp only [mem_union,mem_Iic,mem_Ioc,mem_Ioi,mem_univ,iff_true]
    by_cases h : x≤ -1
    · exact Or.inl (Or.inl h)
    by_cases h' : x≤1
    · exact Or.inl (Or.inr ⟨lt_of_not_ge h,h'⟩)
    · exact Or.inr (lt_of_not_ge h')
  have hi := (hleft.union hmid).union hright
  rw [hu,integrableOn_univ] at hi
  exact hi

/-- Exact scaling of the unweighted squared shift increments, the
source of the exponent 2v+1 in the subcritical experiment. -/
theorem positivePower_increment_integral {v h : ℝ} (hv : 0<v) (hh : 0<h) :
    (∫ x, (positivePower v (x+h)-positivePower v x)^2) =
      h^(2*v+1) * ∫ x, (positivePower v (x+1)-positivePower v x)^2 := by
  let F := fun x ↦ (positivePower v (x+1)-positivePower v x)^2
  have hhom (t : ℝ) : positivePower v (h*t) = h^v*positivePower v t := by
    unfold positivePower
    rw [show max (h*t) 0 = h*max t 0 by
      rcases le_total 0 t with ht|ht
      · rw [max_eq_left ht,max_eq_left (mul_nonneg hh.le ht)]
      · rw [max_eq_right ht,max_eq_right (mul_nonpos_of_nonneg_of_nonpos hh.le ht),mul_zero],
      mul_rpow hh.le (le_max_right _ _)]
  have he (x : ℝ) : (positivePower v (x+h)-positivePower v x)^2 = (h^v)^2*F (h⁻¹*x) := by
    have hx : h*(h⁻¹*x)=x := by field_simp
    have hx' : positivePower v x = h^v*positivePower v (h⁻¹*x) := by
      rw [← hhom,hx]
    rw [show x+h=h*(h⁻¹*x+1) by rw [mul_add,hx,mul_one],hhom,hx']
    dsimp [F]
    ring
  simp_rw [he]
  rw [integral_const_mul,Measure.integral_comp_inv_mul_left,abs_of_pos hh,smul_eq_mul]
  have hp : h^(2*v+1)=(h^v)^2*h := by
    rw [show 2*v+1=v+v+1 by ring,rpow_add hh,rpow_add hh,rpow_one,pow_two]
  rw [hp]
  ring

noncomputable def twoPiecePower (v a b x : ℝ) :=
  a*positivePower v (-x) + b*positivePower v x

theorem twoPiecePower_continuous {v : ℝ} (hv : 0<v) (a b : ℝ) :
    Continuous (twoPiecePower v a b) :=
  (((positivePower_continuous hv).comp continuous_neg).const_mul a).add
    ((positivePower_continuous hv).const_mul b)

theorem twoPiecePower_unit_sq_integrable {v : ℝ} (hv : 0<v) (hv2 : v<1/2) (a b : ℝ) :
    Integrable (fun x ↦ (twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2) := by
  let R := fun x ↦ positivePower v (x+1)-positivePower v x
  let L := fun x ↦ positivePower v (-(x+1))-positivePower v (-x)
  have hR : Integrable (fun x ↦ (R x)^2) := positivePower_increment_unit_sq_integrable hv hv2
  have hL : Integrable (fun x ↦ (L x)^2) := by
    have h := (measurePreserving_add_right (volume : Measure ℝ) (-1)).integrable_comp_of_integrable hR
    have h' := (Measure.measurePreserving_neg (volume : Measure ℝ)).integrable_comp_of_integrable h
    convert h' using 1
    funext x
    change (L x)^2 = (R (-x+ -1))^2
    unfold L R
    rw [show -x+ -1+1 = -x by ring,show -(x+1) = -x+ -1 by ring]
    ring
  apply (((hL.const_mul (a^2)).add (hR.const_mul (b^2))).const_mul 2).mono'
    ((((twoPiecePower_continuous hv a b).comp (continuous_id.add continuous_const)).sub
      (twoPiecePower_continuous hv a b)).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2‖ ≤ _
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  change _ ≤ 2*(a^2*(L x)^2 + b^2*(R x)^2)
  unfold twoPiecePower L R
  nlinarith [sq_nonneg (a*(positivePower v (-(x+1))-positivePower v (-x))-
    b*(positivePower v (x+1)-positivePower v x))]

theorem twoPiecePower_hom {v h : ℝ} (hh : 0<h) (a b t : ℝ) :
    twoPiecePower v a b (h*t)=h^v*twoPiecePower v a b t := by
  have hhom (z : ℝ) : positivePower v (h*z) = h^v*positivePower v z := by
    unfold positivePower
    rw [show max (h*z) 0 = h*max z 0 by
      rcases le_total 0 z with hz|hz
      · rw [max_eq_left hz,max_eq_left (mul_nonneg hh.le hz)]
      · rw [max_eq_right hz,max_eq_right (mul_nonpos_of_nonneg_of_nonpos hh.le hz),mul_zero],
      mul_rpow hh.le (le_max_right _ _)]
  unfold twoPiecePower
  rw [← mul_neg,hhom,hhom]
  ring

theorem twoPiecePower_increment_scale {v h : ℝ} (hh : 0<h) (a b x : ℝ) :
    (twoPiecePower v a b (x+h)-twoPiecePower v a b x)^2 =
      (h^v)^2*(twoPiecePower v a b (h⁻¹*x+1)-twoPiecePower v a b (h⁻¹*x))^2 := by
  have hx : h*(h⁻¹*x)=x := by field_simp
  have hx' : twoPiecePower v a b x = h^v*twoPiecePower v a b (h⁻¹*x) := by
    rw [← twoPiecePower_hom hh,hx]
  rw [show x+h=h*(h⁻¹*x+1) by rw [mul_add,hx,mul_one],
    twoPiecePower_hom hh,hx']
  ring

theorem twoPiecePower_increment_sq_integrable {v h : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (hh : 0<h) (a b : ℝ) :
    Integrable (fun x ↦ (twoPiecePower v a b (x+h)-twoPiecePower v a b x)^2) := by
  simp_rw [twoPiecePower_increment_scale hh]
  exact ((twoPiecePower_unit_sq_integrable hv hv2 a b).comp_mul_left' (inv_ne_zero hh.ne')).const_mul _

theorem twoPiecePower_increment_integral {v h : ℝ} (hh : 0<h) (a b : ℝ) :
    (∫ x, (twoPiecePower v a b (x+h)-twoPiecePower v a b x)^2) =
      h^(2*v+1) * ∫ x, (twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2 := by
  simp_rw [twoPiecePower_increment_scale hh]
  rw [integral_const_mul]
  let F := fun x ↦ (twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2
  change (h^v)^2 * (∫ x, F (h⁻¹*x)) = h^(2*v+1) * ∫ x, F x
  rw [Measure.integral_comp_inv_mul_left,abs_of_pos hh,smul_eq_mul]
  rw [show 2*v+1=v+v+1 by ring,rpow_add hh,rpow_add hh,rpow_one,pow_two]
  ring

/-- Uniform bound in the translate, under any bounded nonnegative
density. This is the increment estimate used in the scalar
Kolmogorov-Chentsov argument. -/
theorem twoPiecePower_weighted_increment {v h : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (hh : 0<h) (a b t : ℝ) {f : ℝ → ℝ} (hf : Measurable f)
    {C : ℝ} (hf0 : ∀ x, 0 ≤ f x) (hfC : ∀ x, f x ≤ C) :
    Integrable (fun x ↦ f x*(twoPiecePower v a b (x-t+h)-twoPiecePower v a b (x-t))^2) ∧
    (∫ x, f x*(twoPiecePower v a b (x-t+h)-twoPiecePower v a b (x-t))^2) ≤
      C*h^(2*v+1)*∫ x, (twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2 := by
  let F := fun x ↦ (twoPiecePower v a b (x+h)-twoPiecePower v a b x)^2
  have hI : Integrable F := twoPiecePower_increment_sq_integrable hv hv2 hh a b
  have hJ : Integrable (fun x ↦ F (x-t)) := by
    have h := (measurePreserving_add_right (volume : Measure ℝ) (-t)).integrable_comp_of_integrable hI
    simpa [Function.comp_def,sub_eq_add_neg] using h
  have hB : Integrable (fun x ↦ f x*F (x-t)) := by
    apply (hJ.const_mul C).mono' (hf.aestronglyMeasurable.mul (hJ.aestronglyMeasurable))
    filter_upwards [] with x
    change ‖f x*F (x-t)‖ ≤ C*F (x-t)
    rw [Real.norm_of_nonneg (mul_nonneg (hf0 x) (sq_nonneg _))]
    exact mul_le_mul_of_nonneg_right (hfC x) (sq_nonneg _)
  refine ⟨hB,?_⟩
  have he := integral_mono hB (hJ.const_mul C) (fun x ↦
    mul_le_mul_of_nonneg_right (hfC x) (sq_nonneg _) : ∀ x, f x*F (x-t) ≤ C*F (x-t))
  rw [integral_const_mul] at he
  have ht := (measurePreserving_add_right (volume : Measure ℝ) (-t)).integral_comp
    (Homeomorph.addRight (-t)).measurableEmbedding F
  have htrans : (∫ x, F (x-t)) = ∫ x, F x := by
    simpa [sub_eq_add_neg] using ht
  rw [htrans] at he
  dsimp [F] at he
  rw [twoPiecePower_increment_integral hh] at he
  simpa [mul_assoc] using he

end Asymptotics.Cusp

namespace Asymptotics.GedSubunit

theorem logDensity_twoPiece {p : Parameter} (hp : p∈domain) (x t : ℝ) :
    logDensity x (t,p.2.1,p.2.2) =
      -log (2*p.2.1*Gamma (1+1/p.2.2)) -
      Cusp.twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) (x-t) := by
  change -log (2*p.2.1*Gamma (1+1/p.2.2))-(|x-t|/p.2.1)^p.2.2 = _
  unfold Cusp.twoPiecePower Cusp.positivePower
  rw [div_rpow (abs_nonneg _) hp.1.le,rpow_neg hp.1.le]
  rcases le_total 0 (x-t) with hx|hx
  · rw [abs_of_nonneg hx,max_eq_right (neg_nonpos.mpr hx),max_eq_left hx,zero_rpow hp.2.ne']
    ring
  · rw [abs_of_nonpos hx,max_eq_left (neg_nonneg.mpr hx),max_eq_right hx,zero_rpow hp.2.ne']
    ring

theorem density_bound_subunit {p : Parameter} (hp : p∈domain) (x : ℝ) :
    density p x ≤ (2*p.2.1*Gamma (1+1/p.2.2))⁻¹ := by
  rw [density_eq hp]
  have hg := Gamma_pos_of_pos (show 0<1+1/p.2.2 by have := hp.2; positivity)
  have h : 0≤(2*p.2.1*Gamma (1+1/p.2.2))⁻¹ := inv_nonneg.mpr (mul_nonneg (mul_nonneg (by norm_num) hp.1.le) hg.le)
  exact mul_le_of_le_one_right h (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (div_nonneg (abs_nonneg _) hp.1.le) _)))

/-- All location increments of the actual GED log density, uniformly in
both alternate locations, have the subcritical second moment modulus. -/
theorem log_location_increment {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2) :
    ∃ L≥(0:ℝ), ∀ s t : ℝ,
      MemLp (fun x ↦ logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2)) 2 (law p) ∧
      (∫ x, (logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2))^2 ∂law p) ≤
        L*|s-t|^(2*p.2.2+1) := by
  let a := p.2.1^(-p.2.2)
  let C := (2*p.2.1*Gamma (1+1/p.2.2))⁻¹
  let F := Cusp.twoPiecePower p.2.2 a a
  let L := C*(∫ x, (F (x+1)-F x)^2)
  have hC : 0≤C := (exp_pos _).le.trans (density_bound_subunit hp p.1)
  have hL : 0≤L := mul_nonneg hC (integral_nonneg fun _ ↦ sq_nonneg _)
  refine ⟨L,hL,?_⟩
  have haux (s t : ℝ) (hst : s<t) :
      MemLp (fun x ↦ logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2)) 2 (law p) ∧
      (∫ x, (logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2))^2 ∂law p) ≤
        L*|s-t|^(2*p.2.2+1) := by
    have hw := Cusp.twoPiecePower_weighted_increment hp.2 hv (h:=t-s)
      (sub_pos.mpr hst) a a t (measurable_density p)
      (fun x ↦ (exp_pos _).le) (density_bound_subunit hp)
    let D := fun x ↦ logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2)
    have he (x : ℝ) : D x^2 = (F (x-t+(t-s))-F (x-t))^2 := by
      dsimp [D]
      rw [logDensity_twoPiece hp,logDensity_twoPiece hp,show x-t+(t-s)=x-s by ring]
      dsimp [F,a]
      ring
    have hden (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (exp_pos _).le
    have hi : Integrable (fun x ↦ D x^2) (law p) := by
      unfold law Ged.law
      rw [integrable_withDensity_iff_integrable_smul' (measurable_density p).ennreal_ofReal
        (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
      simp only [hden,smul_eq_mul,he]
      exact hw.1
    refine ⟨(memLp_two_iff_integrable_sq ((measurable_logDensity _).sub
      (measurable_logDensity _)).aestronglyMeasurable).mpr hi,?_⟩
    change (∫ x,D x^2 ∂law p) ≤ _
    unfold law Ged.law
    rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [hden,smul_eq_mul,he]
    rw [abs_of_neg (sub_neg.mpr hst),neg_sub]
    dsimp [L,F,C]
    simpa [mul_assoc,mul_left_comm,mul_comm] using hw.2
  intro s t
  rcases lt_trichotomy s t with h|rfl|h
  · exact haux s t h
  · simp [hL,zero_rpow (by linarith [hp.2] : 2*p.2.2+1≠0)]
  · have h' := haux t s h
    have he : (fun x ↦ logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2)) =
        -(fun x ↦ logDensity x (t,p.2.1,p.2.2)-logDensity x (s,p.2.1,p.2.2)) := by ext x; simp
    refine ⟨he.symm ▸ h'.1.neg,?_⟩
    have he2 (x : ℝ) : (logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2))^2 =
      (logDensity x (t,p.2.1,p.2.2)-logDensity x (s,p.2.1,p.2.2))^2 := by ring
    simp_rw [he2,abs_sub_comm s t]
    exact h'.2

end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width logDensity loss density law density_pos density_measurable logDensity_measurable)

theorem logDensity_twoPiece {p : Parameter} (hp : p∈domain) (x t : ℝ) :
    logDensity x (p.1,t,p.2.2.1,p.2.2.2) =
      -log (width p)-log (Gamma (1+1/p.1)) -
      Cusp.twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) (x-t) := by
  unfold logDensity loss Cusp.twoPiecePower Cusp.positivePower
  change -log (width p)-log (Gamma (1+1/p.1)) -
    ((max (t-x) 0/p.2.2.1)^p.1+(max (x-t) 0/p.2.2.2)^p.1) = _
  rw [div_rpow (le_max_right _ _) hp.2.1.le,div_rpow (le_max_right _ _) hp.2.2.le,
    rpow_neg hp.2.1.le,rpow_neg hp.2.2.le,neg_sub]
  ring

theorem log_join_increment {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) :
    ∃ L≥(0:ℝ), ∀ s t : ℝ,
      MemLp (fun x ↦ logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2)) 2 (law p) ∧
      (∫ x, (logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2))^2 ∂law p) ≤
        L*|s-t|^(2*p.1+1) := by
  let a := p.2.2.1^(-p.1)
  let b := p.2.2.2^(-p.1)
  let C := (width p*Gamma (1+1/p.1))⁻¹
  let F := Cusp.twoPiecePower p.1 a b
  let L := C*(∫ x, (F (x+1)-F x)^2)
  have hC : 0≤C := (density_pos p p.2.1).le.trans (density_upper hp p.2.1)
  have hL : 0≤L := mul_nonneg hC (integral_nonneg fun _ ↦ sq_nonneg _)
  refine ⟨L,hL,?_⟩
  have haux (s t : ℝ) (hst : s<t) :
      MemLp (fun x ↦ logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2)) 2 (law p) ∧
      (∫ x, (logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2))^2 ∂law p) ≤
        L*|s-t|^(2*p.1+1) := by
    have hw := Cusp.twoPiecePower_weighted_increment hp.1 hv (h:=t-s)
      (sub_pos.mpr hst) a b t (density_measurable p)
      (fun x ↦ (density_pos p x).le) (density_upper hp)
    let D := fun x ↦ logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2)
    have he (x : ℝ) : D x^2 = (F (x-t+(t-s))-F (x-t))^2 := by
      dsimp [D]
      rw [logDensity_twoPiece hp,logDensity_twoPiece hp,show x-t+(t-s)=x-s by ring]
      dsimp [F,a,b]
      ring
    have hden (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (density_pos p x).le
    have hi : Integrable (fun x ↦ D x^2) (law p) := by
      unfold law
      rw [integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
        (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
      simp only [hden,smul_eq_mul,he]
      exact hw.1
    refine ⟨(memLp_two_iff_integrable_sq ((logDensity_measurable _).sub
      (logDensity_measurable _)).aestronglyMeasurable).mpr hi,?_⟩
    change (∫ x,D x^2 ∂law p) ≤ _
    unfold law
    rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [hden,smul_eq_mul,he]
    rw [abs_of_neg (sub_neg.mpr hst),neg_sub]
    dsimp [L,F,C]
    simpa [mul_assoc,mul_left_comm,mul_comm] using hw.2
  intro s t
  rcases lt_trichotomy s t with h|rfl|h
  · exact haux s t h
  · simp [hL,zero_rpow (by linarith [hp.1] : 2*p.1+1≠0)]
  · have h' := haux t s h
    have he : (fun x ↦ logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2)) =
        -(fun x ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)-logDensity x (p.1,s,p.2.2.1,p.2.2.2)) := by ext x; simp
    refine ⟨he.symm ▸ h'.1.neg,?_⟩
    have he2 (x : ℝ) : (logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2))^2 =
      (logDensity x (p.1,t,p.2.2.1,p.2.2.2)-logDensity x (p.1,s,p.2.2.1,p.2.2.2))^2 := by ring
    simp_rw [he2,abs_sub_comm s t]
    exact h'.2

end Asymptotics.SgedSubunit
end
