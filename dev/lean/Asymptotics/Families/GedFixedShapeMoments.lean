module
public import Asymptotics.Families.GedCuspLocationLimit
import all Asymptotics.Families.GedSubunitMoments
import all Asymptotics.Families.GedCuspL2
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix
namespace Asymptotics.GedSubunit
local notation "V" => EuclideanSpace ℝ (Fin 2)

noncomputable def powerLoss (p : Parameter) (x : ℝ) := (|x-p.1|/p.2.1)^p.2.2

theorem powerLoss_measurable (p : Parameter) : Measurable (powerLoss p) := by unfold powerLoss; fun_prop

theorem powerLoss_mean {p : Parameter} (hp : p∈domain) :
    (∫ x,powerLoss p x ∂law p)=1/p.2.2 := by
  unfold powerLoss
  rw [integral_abs_standardized_rpow hp (by linarith [hp.2] : -1<p.2.2)]
  rw [show (p.2.2+1)/p.2.2=1/p.2.2+1 by field_simp [hp.2.ne'];ring,
    Gamma_add_one (one_div_ne_zero hp.2.ne')]
  field_simp [hp.2.ne',(Gamma_pos_of_pos (one_div_pos.mpr hp.2)).ne']
  have hG : Gamma (1/p.2.2)≠0 := (Gamma_pos_of_pos (one_div_pos.mpr hp.2)).ne'
  field_simp [hG]

theorem powerLoss_second {p : Parameter} (hp : p∈domain) :
    (∫ x,powerLoss p x^2 ∂law p)=(1/p.2.2+1)*(1/p.2.2) := by
  have he (x : ℝ) : powerLoss p x^2=(|x-p.1|/p.2.1)^(2*p.2.2) := by
    unfold powerLoss
    rw [← rpow_natCast,← rpow_mul (div_nonneg (abs_nonneg _) hp.1.le)]
    norm_num
    rw [mul_comm]
  simp_rw [he]
  rw [integral_abs_standardized_rpow hp (by linarith [hp.2] : -1<2*p.2.2)]
  rw [show (2*p.2.2+1)/p.2.2=(1/p.2.2+1)+1 by field_simp [hp.2.ne'];ring,
    Gamma_add_one (by have := hp.2; positivity : 1/p.2.2+1≠0),
    Gamma_add_one (one_div_ne_zero hp.2.ne')]
  field_simp [hp.2.ne',(Gamma_pos_of_pos (one_div_pos.mpr hp.2)).ne']
  have hG : Gamma (1/p.2.2)≠0 := (Gamma_pos_of_pos (one_div_pos.mpr hp.2)).ne'
  field_simp [hG]

theorem powerLoss_memLp {p : Parameter} (hp : p∈domain) : MemLp (powerLoss p) 2 (law p) := by
  apply (memLp_two_iff_integrable_sq (powerLoss_measurable p).aestronglyMeasurable).mpr
  apply Integrable.of_integral_ne_zero
  rw [powerLoss_second hp]
  have hv := hp.2
  positivity

noncomputable def rateScore (p : Parameter) (x : ℝ) := 1/p.2.2-powerLoss p x

theorem rateScore_measurable (p : Parameter) : Measurable (rateScore p) :=
  measurable_const.sub (powerLoss_measurable p)

theorem rateScore_memLp {p : Parameter} (hp : p∈domain) : MemLp (rateScore p) 2 (law p) := by
  let := law_isProbabilityMeasure hp
  exact (memLp_const _).sub (powerLoss_memLp hp)

theorem rateScore_mean {p : Parameter} (hp : p∈domain) :
    (∫ x,rateScore p x ∂law p)=0 := by
  let := law_isProbabilityMeasure hp
  unfold rateScore
  rw [integral_sub (integrable_const _) ((powerLoss_memLp hp).integrable (by norm_num)),
    powerLoss_mean hp,integral_const]
  simp

theorem rateScore_second {p : Parameter} (hp : p∈domain) :
    (∫ x,rateScore p x^2 ∂law p)=1/p.2.2 := by
  let := law_isProbabilityMeasure hp
  have h := powerLoss_memLp hp
  have he (x : ℝ) : rateScore p x^2=(1/p.2.2)^2+powerLoss p x^2-(2/p.2.2)*powerLoss p x := by
    unfold rateScore
    ring
  simp_rw [he]
  have hi : Integrable (fun x ↦ (1/p.2.2)^2+powerLoss p x^2) (law p) := (integrable_const _).add h.integrable_sq
  rw [integral_sub hi ((h.integrable (by norm_num)).const_mul _),
    integral_add (integrable_const _) h.integrable_sq,integral_const,powerLoss_second hp,integral_const_mul,powerLoss_mean hp]
  simp
  ring

theorem crossScore_zero {p : Parameter} (hp : p∈domain) :
    (∫ x,locationScore p x*rateScore p x ∂law p)=0 := by
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul
    (measurable_density p).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal=Ged.density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [he,smul_eq_mul]
  let f (z : ℝ) := Ged.density (0,p.2.1,p.2.2) z *
    (locationScore (0,p.2.1,p.2.2) z*rateScore (0,p.2.1,p.2.2) z)
  have hshift : (∫ x,Ged.density p x*(locationScore p x*rateScore p x)) = ∫ x,f (x+ -p.1) := by
    apply integral_congr_ae
    filter_upwards [] with x
    simp [f,Ged.density,Ged.logDensity,locationScore,rateScore,powerLoss,sub_eq_add_neg]
  rw [hshift,(measurePreserving_add_right (volume : Measure ℝ) (-p.1)).integral_comp
    (Homeomorph.addRight (-p.1)).measurableEmbedding f]
  apply NonSmooth.Laplace.integral_odd_zero
  intro z
  simp [f,Ged.density,Ged.logDensity,locationScore,rateScore,powerLoss,NonSmooth.Laplace.absSlope_odd]

noncomputable def jointScore (p : Parameter) (x : ℝ) : V :=
  WithLp.toLp 2 ![locationScore p x,rateScore p x]

noncomputable def jointInfo (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![locationInformation p,1/p.2.2]

theorem jointScore_inner (p : Parameter) (u : V) (x : ℝ) :
    ⟪jointScore p x,u⟫=locationScore p x*u 0+rateScore p x*u 1 := by
  simp [jointScore,PiLp.inner_apply,Fin.sum_univ_two,mul_comm]

theorem jointScore_moments {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) :
    ScoreMoments (law p) (jointScore p) (jointInfo p) := by
  let := law_isProbabilityMeasure hp
  have hL := location_score_memLp hp hv
  have hR := rateScore_memLp hp
  refine ⟨?_,?_,?_,?_,?_⟩
  · rw [jointInfo,Matrix.posDef_diagonal_iff]
    intro i
    fin_cases i
    · exact locationInformation_pos hp hv
    · exact one_div_pos.mpr hp.2
  · apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp
    apply measurable_pi_iff.mpr
    intro i
    fin_cases i
    · exact location_score_measurable p
    · exact rateScore_measurable p
  · intro u
    simp_rw [jointScore_inner]
    exact (hL.mul_const _).add (hR.mul_const _)
  · intro u
    simp_rw [jointScore_inner]
    rw [integral_add ((hL.integrable (by norm_num)).mul_const _) ((hR.integrable (by norm_num)).mul_const _),
      integral_mul_const,integral_mul_const,location_score_centered hp,rateScore_mean hp]
    ring
  · intro u
    let f := fun x ↦ locationScore p x*u 0
    let g := fun x ↦ rateScore p x*u 1
    have hf : MemLp f 2 (law p) := hL.mul_const (u 0)
    have hg : MemLp g 2 (law p) := hR.mul_const (u 1)
    have hm : (∫ x,f x+g x ∂law p)=0 := by
      rw [integral_add (hf.integrable (by norm_num)) (hg.integrable (by norm_num))]
      dsimp [f,g]
      rw [integral_mul_const,integral_mul_const,location_score_centered hp,rateScore_mean hp]
      ring
    simp_rw [jointScore_inner]
    have hfg : MemLp (fun x ↦ f x+g x) 2 (law p) := hf.add hg
    change Var[fun x ↦ f x+g x;law p]=_
    rw [variance_of_integral_eq_zero hfg.aemeasurable hm]
    have he (x : ℝ) : (f x+g x)^2=f x^2+g x^2+2*(f x*g x) := by ring
    simp_rw [he]
    have hi : Integrable (fun x ↦ f x^2+g x^2) (law p) := hf.integrable_sq.add hg.integrable_sq
    have hij : Integrable (fun x ↦ f x*g x) (law p) := hf.integrable_mul hg
    rw [integral_add hi (hij.const_mul _),
      integral_add hf.integrable_sq hg.integrable_sq,integral_const_mul]
    have hcross : (∫ x,f x*g x ∂law p)=0 := by
      have he (x : ℝ) : f x*g x=locationScore p x*rateScore p x*(u 0*u 1) := by dsimp [f,g];ring
      simp_rw [he]
      rw [integral_mul_const,crossScore_zero hp,zero_mul]
    rw [hcross]
    dsimp [f,g]
    simp_rw [mul_pow,integral_mul_const]
    rw [location_information hp hv,rateScore_second hp,real_inner_comm,Matrix.inner_toEuclideanCLM]
    simp [jointInfo,Matrix.mulVec,dotProduct,Fin.sum_univ_two,locationInformation]
    ring
end Asymptotics.GedSubunit
end
