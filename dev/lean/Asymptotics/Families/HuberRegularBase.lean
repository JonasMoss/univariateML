module

public import Asymptotics.Families.StudentNuisance
public import Asymptotics.Families.BurrLocal
public import UnivariateML.Family.LocScaleHuber
import all UnivariateML.Family.LocScaleHuber
import all UnivariateML.Family.Huber
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Huber density normalization and exponential tail bounds -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace Interval

namespace Asymptotics.HuberRegular

open UnivariateML.Huber (rho clip rho_eq_piecewise)
open UnivariateML.LocScaleHuber (normalizer normalizer_pos normalizer_hasDerivAt rho_laplace_bounds)

abbrev V := EuclideanSpace ℝ (Fin 3)

def domain : Set V := {p | 0<p 1 ∧ 0<p 2}

theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

noncomputable def kernel (c z : ℝ) : ℝ := exp (-rho c z)

theorem kernel_continuous (c : ℝ) : Continuous (kernel c) := by
  unfold kernel rho clip
  fun_prop

theorem kernel_even {c : ℝ} (hc : 0≤c) (z : ℝ) : kernel c (-z)=kernel c z := by
  rw [kernel,kernel,rho_eq_piecewise hc,rho_eq_piecewise hc,abs_neg,neg_sq]

theorem kernel_upper {c : ℝ} (hc : 0<c) (z : ℝ) :
    kernel c z ≤ exp (c^2/2)*exp (-c*|z|) := by
  rw [kernel,← exp_add]
  apply exp_le_exp.mpr
  linarith [(rho_laplace_bounds (z:=z) hc.le).1]

theorem kernel_integrable {c : ℝ} (hc : 0<c) : Integrable (kernel c) := by
  have hi := (Asymptotics.Burr.integrable_abs_pow_exp 0 hc).const_mul (exp (c^2/2))
  apply hi.mono' (kernel_continuous c).aestronglyMeasurable
  filter_upwards [] with z
  rw [Real.norm_of_nonneg (show 0≤kernel c z from (exp_pos _).le)]
  simpa using kernel_upper hc z

theorem kernel_integral {c : ℝ} (hc : 0<c) : (∫ z,kernel c z)=normalizer c := by
  have hi := kernel_integrable hc
  have hsplit := integral_add_compl (s:=Iic (0:ℝ)) measurableSet_Iic hi
  rw [compl_Iic] at hsplit
  have he := integral_comp_neg_Iic (0:ℝ) (kernel c)
  simp_rw [kernel_even hc.le,neg_zero] at he
  rw [he] at hsplit
  have hsplit2 := setIntegral_union (Ioc_disjoint_Ioi le_rfl) measurableSet_Ioi
    (hi.integrableOn (s:=Ioc (0:ℝ) c)) (hi.integrableOn (s:=Ioi c))
  have hu : Ioc (0:ℝ) c ∪ Ioi c=Ioi 0 := by
    ext x; simp
    constructor
    · rintro (⟨h,_⟩|h) <;> linarith
    · intro h; by_cases hh : x≤c; exact Or.inl ⟨h,hh⟩; exact Or.inr (lt_of_not_ge hh)
  rw [hu] at hsplit2
  have hcore : (∫ z in Ioc (0:ℝ) c,kernel c z) = ∫ z in (0:ℝ)..c,exp (-(z^2/2)) := by
    rw [intervalIntegral.integral_of_le hc.le]
    apply setIntegral_congr_fun measurableSet_Ioc
    intro z hz
    rw [kernel,rho_eq_piecewise hc.le,abs_of_nonneg hz.1.le,if_pos hz.2]
  have htail : (∫ z in Ioi c,kernel c z)=exp (-(c^2/2))/c := by
    have hEq : ∀ z∈Ioi c,kernel c z=exp (c^2/2)*exp (-c*z) := by
      intro z hz
      have hz' : c<z := hz
      rw [kernel,rho_eq_piecewise hc.le,abs_of_pos (hc.trans hz'),if_neg (not_le.mpr hz'),← exp_add]
      congr 1
      ring
    rw [setIntegral_congr_fun measurableSet_Ioi hEq,integral_const_mul,
      integral_exp_mul_Ioi (a := -c) (neg_neg_of_pos hc)]
    rw [neg_div_neg_eq,← mul_div_assoc,← exp_add]
    congr 2 <;> ring
  rw [hcore,htail] at hsplit2
  rw [← hsplit,hsplit2]
  unfold normalizer
  ring

noncomputable def z (x : ℝ) (p : V) : ℝ := (x-p 0)/p 1
noncomputable def logDensity (x : ℝ) (p : V) : ℝ :=
  -log (p 1*normalizer (p 2))-rho (p 2) (z x p)
noncomputable def density (x : ℝ) (p : V) := exp (logDensity x p)

theorem density_pos (x : ℝ) (p : V) : 0<density x p := exp_pos _
theorem density_formula (x : ℝ) {p : V} (hp : p∈domain) :
    density x p = (p 1*normalizer (p 2))⁻¹*kernel (p 2) (z x p) := by
  unfold density logDensity kernel
  rw [exp_sub,exp_neg,exp_log (mul_pos hp.1 (normalizer_pos hp.2)),div_eq_mul_inv,exp_neg]

theorem density_integral {p : V} (hp : p∈domain) : (∫ x,density x p)=1 := by
  simp_rw [density_formula _ hp]
  rw [integral_const_mul]
  unfold z
  rw [integral_sub_right_eq_self (fun x ↦ kernel (p 2) (x/p 1)),
    Measure.integral_comp_div,abs_of_pos hp.1,smul_eq_mul,kernel_integral hp.2]
  exact inv_mul_cancel₀ (mul_pos hp.1 (normalizer_pos hp.2)).ne'

theorem logDensity_continuous (p : V) : Continuous (fun x ↦ logDensity x p) := by
  unfold logDensity z rho clip
  fun_prop

theorem density_continuous (p : V) : Continuous (fun x ↦ density x p) :=
  (logDensity_continuous p).rexp

noncomputable def law (p : V) : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem density_integrable {p : V} (hp : p∈domain) : Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p∈domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (density_pos x p).le),density_integral hp,ENNReal.ofReal_one]

theorem law_null_iff (p : V) (S : Set ℝ) : law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (density_continuous p).measurable.ennreal_ofReal]
  have he : {x | ENNReal.ofReal (density x p)≠0}=univ := by
    ext x
    simp [density_pos x p]
  rw [he,univ_inter]

theorem integrable_law_iff (p : V) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous p).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul]

theorem density_exp_upper {p : V} (hp : p∈domain) :
    ∃ C a : ℝ, 0<C ∧ 0<a ∧ ∀ x,density x p≤C*exp (-a*|x|) := by
  let a := p 2/p 1
  have ha : 0<a := div_pos hp.2 hp.1
  let C := (p 1*normalizer (p 2))⁻¹*exp ((p 2)^2/2)*exp (a*|p 0|)
  have hC : 0<C := by dsimp [C]; positivity [hp.1,normalizer_pos hp.2]
  refine ⟨C,a,hC,ha,fun x ↦ ?_⟩
  rw [density_formula _ hp]
  have h := kernel_upper hp.2 (z x p)
  refine (mul_le_mul_of_nonneg_left h (inv_pos.mpr (mul_pos hp.1 (normalizer_pos hp.2))).le).trans ?_
  have hr : |x|-|p 0|≤|x-p 0| := abs_sub_abs_le_abs_sub _ _
  have harg : -p 2*|z x p|≤a*|p 0|-a*|x| := by
    unfold z a
    rw [abs_div,abs_of_pos hp.1]
    have hh := mul_le_mul_of_nonneg_left hr ha.le
    dsimp [a] at hh
    nlinarith only [hh,show p 2*(|x-p 0|/p 1)=p 2/p 1*|x-p 0| by ring]
  calc
    _ ≤ (p 1*normalizer (p 2))⁻¹*(exp ((p 2)^2/2)*exp (a*|p 0|-a*|x|)) :=
      mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left (exp_le_exp.mpr harg) (exp_pos _).le)
        (by positivity [hp.1,normalizer_pos hp.2])
    _ = _ := by unfold C; rw [exp_sub,show -a*|x|=-(a*|x|) by ring,exp_neg,div_eq_mul_inv]; ring

theorem power_integrable {p : V} (hp : p∈domain) (k : ℕ) :
    Integrable (fun x : ℝ ↦ |x|^k) (law p) := by
  obtain ⟨C,a,hC,ha,hD⟩ := density_exp_upper hp
  rw [integrable_law_iff]
  apply ((Asymptotics.Burr.integrable_abs_pow_exp k ha).const_mul C).mono'
    ((density_continuous p).mul (continuous_abs.pow k)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*|x|^k‖≤_
  rw [Real.norm_of_nonneg (by positivity [density_pos x p])]
  calc
    _ ≤ (C*exp (-a*|x|))*|x|^k := mul_le_mul_of_nonneg_right (hD x) (by positivity)
    _ = _ := by ring

theorem truth_log_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  letI := probability hp
  have hi : Integrable (fun x : ℝ ↦ |x|) (law p) := by simpa using power_integrable hp 1
  have hZ : Integrable (fun x ↦ |z x p|) (law p) := by
    unfold z
    apply ((hi.add (integrable_const |p 0|)).div_const (p 1)).mono'
      (((continuous_id.sub continuous_const).div_const _).abs).aestronglyMeasurable
    filter_upwards [] with x
    rw [Real.norm_of_nonneg (abs_nonneg _),abs_div,abs_of_pos hp.1]
    exact div_le_div_of_nonneg_right (abs_sub _ _) hp.1.le
  apply ((integrable_const |log (p 1*normalizer (p 2))|).add (hZ.const_mul (p 2))).mono'
    (logDensity_continuous p).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_eq_abs]
  unfold logDensity
  have hn : 0≤rho (p 2) (z x p) := UnivariateML.LocScaleHuber.rho_nonneg hp.2.le
  exact (abs_sub _ _).trans (by rw [abs_neg,abs_of_nonneg hn]; exact add_le_add le_rfl (rho_laplace_bounds hp.2.le).2)

theorem interval_bound {p : V} (hp : p∈domain) {C : ℝ}
    (hC : ∀ x,density x p≤C) (m d : ℝ) (hd : 0<d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal≤C*(4*d) := by
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (density_integrable hp).restrict (s := S)
  have hn : 0≤ᵐ[volume.restrict S] fun x ↦ density x p := ae_of_all _ fun x ↦ (density_pos x p).le
  change (law p S).toReal≤_
  rw [law,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp

end Asymptotics.HuberRegular
