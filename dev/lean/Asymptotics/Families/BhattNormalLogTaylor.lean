module
public import Asymptotics.Families.BhattNormalContrast
import all Asymptotics.Families.BhattNormalContrast
import Mathlib.Analysis.Calculus.Taylor

set_option linter.style.header false

public section
open Real Set MeasureTheory Filter Topology
open scoped ContDiff
namespace Asymptotics.BhattNormalLogTaylor
open Asymptotics.BhattNormalContrast

noncomputable def kernel5 (z t u : ℝ) :=
  ((-z*u-t*u^2)^5-10*u^2*(-z*u-t*u^2)^3+15*u^4*(-z*u-t*u^2))*kernel z t u

theorem kernel4_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernelDDDD z v u) (kernel5 z t u) t := by
  have ha := (hasDerivAt_const t (-z*u)).sub ((hasDerivAt_id t).mul_const (u^2))
  have h := (((ha.pow 4).sub ((ha.pow 2).const_mul (6*u^2))).add_const (3*u^4)).mul
    (kernel_deriv z t u)
  convert h using 1
  · rfl
  · unfold kernel5 kernelD
    simp only [Pi.pow_apply,Pi.sub_apply,Pi.add_apply,id_eq]
    ring

noncomputable def average4 (z t : ℝ) := (∫ u in (-1:ℝ)..1,kernelDDDD z t u)/2
noncomputable def average5 (z t : ℝ) := (∫ u in (-1:ℝ)..1,kernel5 z t u)/2

theorem averageDDD_deriv (z t : ℝ) :
    HasDerivAt (averageDDD z) (average4 z t) t :=
  differentiate_average (by unfold kernelDDD kernel; fun_prop)
    (by unfold kernelDDDD kernel; fun_prop) (kernelDDD_deriv z) t

theorem average4_deriv (z t : ℝ) :
    HasDerivAt (average4 z) (average5 z t) t :=
  differentiate_average (by unfold kernelDDDD kernel; fun_prop)
    (by unfold kernel5 kernel; fun_prop) (kernel4_deriv z) t

theorem average_pos (z t : ℝ) : 0<BhattNormalContrast.average z t := by
  unfold BhattNormalContrast.average
  apply div_pos _ (by norm_num)
  have hC : Continuous (kernel z t) := by unfold kernel; fun_prop
  rw [intervalIntegral.integral_of_le (by norm_num : (-1:ℝ)≤1)]
  apply (integral_pos_iff_support_of_nonneg (fun u ↦ (exp_pos _).le) (hC.intervalIntegrable (-1) 1).1).2
  have he : Function.support (kernel z t)=univ := by
    ext u
    simp [kernel,(exp_pos _).ne']
  change 0<(volume.restrict (Ioc (-1:ℝ) 1)) (Function.support (kernel z t))
  rw [he,Measure.restrict_apply MeasurableSet.univ,univ_inter,Real.volume_Ioc]
  norm_num

noncomputable def R1 (z t : ℝ) := averageD z t/BhattNormalContrast.average z t
noncomputable def R2 (z t : ℝ) := averageDD z t/BhattNormalContrast.average z t
noncomputable def R3 (z t : ℝ) := averageDDD z t/BhattNormalContrast.average z t
noncomputable def R4 (z t : ℝ) := average4 z t/BhattNormalContrast.average z t
noncomputable def R5 (z t : ℝ) := average5 z t/BhattNormalContrast.average z t

private theorem ratio_deriv {F G : ℝ→ℝ} {z t : ℝ}
    (h : HasDerivAt F (G t) t) :
    HasDerivAt (fun v ↦ F v/BhattNormalContrast.average z v)
      (G t/BhattNormalContrast.average z t-(F t/BhattNormalContrast.average z t)*R1 z t) t := by
  convert h.div (average_deriv z t) (average_pos z t).ne' using 1 <;> try rfl
  unfold R1
  field_simp [(average_pos z t).ne'] <;> ring

theorem R1_deriv (z t : ℝ) :
    HasDerivAt (R1 z) (R2 z t-R1 z t*R1 z t) t :=
  ratio_deriv (averageD_deriv z t)
theorem R2_deriv (z t : ℝ) :
    HasDerivAt (R2 z) (R3 z t-R2 z t*R1 z t) t :=
  ratio_deriv (averageDD_deriv z t)
theorem R3_deriv (z t : ℝ) :
    HasDerivAt (R3 z) (R4 z t-R3 z t*R1 z t) t :=
  ratio_deriv (averageDDD_deriv z t)
theorem R4_deriv (z t : ℝ) :
    HasDerivAt (R4 z) (R5 z t-R4 z t*R1 z t) t :=
  ratio_deriv (average4_deriv z t)

noncomputable def H (z t : ℝ) := log (BhattNormalContrast.average z t)
noncomputable def H2 (z t : ℝ) := R2 z t-(R1 z t)^2
noncomputable def H3 (z t : ℝ) := R3 z t-3*R1 z t*R2 z t+2*(R1 z t)^3
noncomputable def H4 (z t : ℝ) :=
  R4 z t-4*R1 z t*R3 z t-3*(R2 z t)^2+12*(R1 z t)^2*R2 z t-6*(R1 z t)^4
noncomputable def H5 (z t : ℝ) :=
  R5 z t-5*R1 z t*R4 z t-10*R2 z t*R3 z t+20*(R1 z t)^2*R3 z t+
    30*R1 z t*(R2 z t)^2-60*(R1 z t)^3*R2 z t+24*(R1 z t)^5

theorem H_deriv (z t : ℝ) : HasDerivAt (H z) (R1 z t) t :=
  (average_deriv z t).log (average_pos z t).ne'

theorem H1_deriv (z t : ℝ) : HasDerivAt (R1 z) (H2 z t) t := by
  convert R1_deriv z t using 1
  unfold H2
  ring

theorem H2_deriv (z t : ℝ) : HasDerivAt (H2 z) (H3 z t) t := by
  convert (R2_deriv z t).sub ((R1_deriv z t).pow 2) using 1
  · rfl
  · unfold H3
    ring

theorem H3_deriv (z t : ℝ) : HasDerivAt (H3 z) (H4 z t) t := by
  convert ((R3_deriv z t).sub (((R1_deriv z t).const_mul 3).mul (R2_deriv z t))).add
    (((R1_deriv z t).pow 3).const_mul 2) using 1
  · rfl
  · unfold H4
    ring

theorem H4_deriv (z t : ℝ) : HasDerivAt (H4 z) (H5 z t) t := by
  convert ((((R4_deriv z t).sub (((R1_deriv z t).const_mul 4).mul (R3_deriv z t))).sub
    (((R2_deriv z t).pow 2).const_mul 3)).add
    ((((R1_deriv z t).pow 2).const_mul 12).mul (R2_deriv z t))).sub
    (((R1_deriv z t).pow 4).const_mul 6) using 1
  · rfl
  · unfold H5
    simp only [Pi.pow_apply]
    ring

noncomputable def B (z : ℝ) := 1+|z|

theorem B_pos (z : ℝ) : 0<B z := by unfold B; positivity
theorem B_ge_one (z : ℝ) : 1≤B z := by unfold B; linarith [abs_nonneg z]

private theorem slope_bound {z t u : ℝ} (ht : |t|≤1) (hu : u∈Icc (-1:ℝ) 1) :
    |-z*u-t*u^2|≤B z := by
  have hu1 : |u|≤1 := abs_le.mpr hu
  have hh : |u|^2≤1 := by nlinarith [abs_nonneg u]
  calc
    _ ≤ |-z*u|+|t*u^2| := abs_sub _ _
    _ = |z| *|u|+|t| *|u|^2 := by rw [abs_mul,abs_mul,abs_neg,abs_pow]
    _ ≤ |z|+1 := by
      have h1 := mul_le_mul_of_nonneg_left hu1 (abs_nonneg z)
      have h2 := mul_le_mul ht hh (sq_nonneg _) (by norm_num : (0:ℝ)≤1)
      linarith
    _ = _ := by unfold B; ring

private theorem average_ratio_bound {F : ℝ→ℝ} {z t C : ℝ}
    (hF : Continuous F) (h : ∀ u∈Icc (-1:ℝ) 1, |F u|≤C*kernel z t u) :
    |((∫ u in (-1:ℝ)..1,F u)/2)/BhattNormalContrast.average z t|≤C := by
  have hk : Continuous (kernel z t) := by unfold kernel; fun_prop
  have hA := average_pos z t
  rw [abs_div,abs_of_pos hA]
  apply (div_le_iff₀ hA).mpr
  rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2),BhattNormalContrast.average]
  apply (div_le_iff₀ (by norm_num : (0:ℝ)<2)).mpr
  have hi := intervalIntegral.integral_mono_on (μ:=volume) (by norm_num : (-1:ℝ)≤1)
    (hF.abs.intervalIntegrable _ _) ((hk.const_mul C).intervalIntegrable _ _) h
  rw [intervalIntegral.integral_const_mul] at hi
  exact ((intervalIntegral.abs_integral_le_integral_abs (by norm_num : (-1:ℝ)≤1)).trans hi).trans_eq (by ring)

theorem R_bounds {z t : ℝ} (ht : |t|≤1) :
    |R1 z t|≤B z ∧ |R2 z t|≤2*(B z)^2 ∧ |R3 z t|≤4*(B z)^3 ∧
    |R4 z t|≤10*(B z)^4 ∧ |R5 z t|≤26*(B z)^5 := by
  have hb := B_ge_one z
  have hb0 := (B_pos z).le
  have hP (k : ℕ) : 1≤(B z)^k := one_le_pow₀ hb
  have hP' {i j : ℕ} (h : i≤j) : (B z)^i≤(B z)^j := pow_le_pow_right₀ hb h
  have hsmall {u : ℝ} (hu : u∈Icc (-1:ℝ) 1) (k : ℕ) : |u|^k≤1 := by
    simpa using pow_le_pow_left₀ (abs_nonneg u) (abs_le.mpr hu) k
  have hbig {u : ℝ} (hu : u∈Icc (-1:ℝ) 1) (k : ℕ) :
      |-z*u-t*u^2|^k≤(B z)^k := pow_le_pow_left₀ (abs_nonneg _) (slope_bound ht hu) k
  refine ⟨?_,?_,?_,?_,?_⟩
  · unfold R1 averageD
    apply average_ratio_bound (by unfold kernelD kernel; fun_prop)
    intro u hu
    unfold kernelD
    rw [abs_mul,abs_of_pos (show 0<kernel z t u from exp_pos _)]
    exact mul_le_mul_of_nonneg_right (slope_bound ht hu) (exp_pos _).le
  · unfold R2 averageDD
    apply average_ratio_bound (by unfold kernelDD kernel; fun_prop)
    intro u hu
    unfold kernelDD
    rw [abs_mul,abs_of_pos (show 0<kernel z t u from exp_pos _)]
    apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    calc
      _ ≤ |-z*u-t*u^2|^2+|u|^2 := by
        have h := abs_sub ((-z*u-t*u^2)^2) (u^2)
        rw [abs_pow,abs_pow] at h
        exact h
      _ ≤ _ := by linarith [hbig hu 2,hsmall hu 2,hP 2]
  · unfold R3 averageDDD
    apply average_ratio_bound (by unfold kernelDDD kernel; fun_prop)
    intro u hu
    unfold kernelDDD
    rw [abs_mul,abs_of_pos (show 0<kernel z t u from exp_pos _)]
    apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    have h2 := mul_le_mul (hsmall hu 2) (hbig hu 1) (by positivity) (by norm_num : (0:ℝ)≤1)
    simp only [pow_one,one_mul] at h2
    calc
      _ ≤ |-z*u-t*u^2|^3+3*|u|^2*|-z*u-t*u^2| := by
        have h := abs_sub ((-z*u-t*u^2)^3) (3*u^2*(-z*u-t*u^2))
        rw [abs_pow,abs_mul,abs_mul,abs_pow,abs_of_nonneg (by norm_num : (0:ℝ)≤3)] at h
        exact h
      _ ≤ _ := by linarith [hbig hu 3,hP' (show 1≤3 by decide)]
  · unfold R4 average4
    apply average_ratio_bound (by unfold kernelDDDD kernel; fun_prop)
    intro u hu
    unfold kernelDDDD
    rw [abs_mul,abs_of_pos (show 0<kernel z t u from exp_pos _)]
    apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    have h2 := mul_le_mul (hsmall hu 2) (hbig hu 2) (by positivity) (by norm_num : (0:ℝ)≤1)
    simp only [one_mul] at h2
    calc
      _ ≤ |-z*u-t*u^2|^4+6*|u|^2*|-z*u-t*u^2|^2+3*|u|^4 := by
        refine (abs_add_le _ _).trans ?_
        have h := abs_sub ((-z*u-t*u^2)^4) (6*u^2*(-z*u-t*u^2)^2)
        simp only [abs_pow,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤6),
          abs_of_nonneg (by norm_num : (0:ℝ)≤3)] at h ⊢
        linarith
      _ ≤ _ := by linarith [hbig hu 4,hsmall hu 4,hP 4,hP' (show 2≤4 by decide)]
  · unfold R5 average5
    apply average_ratio_bound (by unfold kernel5 kernel; fun_prop)
    intro u hu
    unfold kernel5
    rw [abs_mul,abs_of_pos (show 0<kernel z t u from exp_pos _)]
    apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    have h2 := mul_le_mul (hsmall hu 2) (hbig hu 3) (by positivity) (by norm_num : (0:ℝ)≤1)
    have h4 := mul_le_mul (hsmall hu 4) (hbig hu 1) (by positivity) (by norm_num : (0:ℝ)≤1)
    simp only [one_mul,pow_one] at h2 h4
    calc
      _ ≤ |-z*u-t*u^2|^5+10*|u|^2*|-z*u-t*u^2|^3+15*|u|^4*|-z*u-t*u^2| := by
        refine (abs_add_le _ _).trans ?_
        have h := abs_sub ((-z*u-t*u^2)^5) (10*u^2*(-z*u-t*u^2)^3)
        simp only [abs_pow,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤10),
          abs_of_nonneg (by norm_num : (0:ℝ)≤15)] at h ⊢
        linarith
      _ ≤ _ := by linarith [hbig hu 5,hP' (show 1≤5 by decide),hP' (show 3≤5 by decide)]

theorem H5_bound {z t : ℝ} (ht : |t|≤1) :
    |H5 z t|≤500*(B z)^5 := by
  obtain ⟨h1,h2,h3,h4,h5⟩ := R_bounds ht
  have hb := (B_pos z).le
  have h14 : |R1 z t*R4 z t|≤10*(B z)^5 := by
    rw [abs_mul]
    calc
      _ ≤ B z*(10*(B z)^4) := mul_le_mul h1 h4 (abs_nonneg _) hb
      _ = _ := by ring
  have h23 : |R2 z t*R3 z t|≤8*(B z)^5 := by
    rw [abs_mul]
    calc
      _ ≤ (2*(B z)^2)*(4*(B z)^3) := mul_le_mul h2 h3 (abs_nonneg _) (by positivity)
      _ = _ := by ring
  have h113 : |(R1 z t)^2*R3 z t|≤4*(B z)^5 := by
    rw [abs_mul,abs_pow]
    calc
      _ ≤ (B z)^2*(4*(B z)^3) := mul_le_mul
        (pow_le_pow_left₀ (abs_nonneg _) h1 2) h3 (abs_nonneg _) (by positivity)
      _ = _ := by ring
  have h122 : |R1 z t*(R2 z t)^2|≤4*(B z)^5 := by
    rw [abs_mul,abs_pow]
    calc
      _ ≤ B z*(2*(B z)^2)^2 := mul_le_mul h1
        (pow_le_pow_left₀ (abs_nonneg _) h2 2) (by positivity) hb
      _ = _ := by ring
  have h1112 : |(R1 z t)^3*R2 z t|≤2*(B z)^5 := by
    rw [abs_mul,abs_pow]
    calc
      _ ≤ (B z)^3*(2*(B z)^2) := mul_le_mul
        (pow_le_pow_left₀ (abs_nonneg _) h1 3) h2 (abs_nonneg _) (by positivity)
      _ = _ := by ring
  have h11111 : |(R1 z t)^5|≤(B z)^5 := by
    rw [abs_pow]
    exact pow_le_pow_left₀ (abs_nonneg _) h1 5
  obtain ⟨h5l,h5u⟩ := abs_le.mp h5
  obtain ⟨h14l,h14u⟩ := abs_le.mp h14
  obtain ⟨h23l,h23u⟩ := abs_le.mp h23
  obtain ⟨h113l,h113u⟩ := abs_le.mp h113
  obtain ⟨h122l,h122u⟩ := abs_le.mp h122
  obtain ⟨h1112l,h1112u⟩ := abs_le.mp h1112
  obtain ⟨h11111l,h11111u⟩ := abs_le.mp h11111
  unfold H5
  apply abs_le.mpr
  constructor <;> linarith

noncomputable def kernel6 (z t u : ℝ) :=
  ((-z*u-t*u^2)^6-15*u^2*(-z*u-t*u^2)^4+
     45*u^4*(-z*u-t*u^2)^2-15*u^6)*kernel z t u

theorem kernel5_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernel5 z v u) (kernel6 z t u) t := by
  have ha := (hasDerivAt_const t (-z*u)).sub ((hasDerivAt_id t).mul_const (u^2))
  have h := (((ha.pow 5).sub ((ha.pow 3).const_mul (10*u^2))).add (ha.const_mul (15*u^4))).mul
    (kernel_deriv z t u)
  convert h using 1
  · rfl
  · unfold kernel6 kernelD
    simp only [Pi.pow_apply,Pi.sub_apply,Pi.add_apply,id_eq]
    ring

theorem average5_hasDeriv (z t : ℝ) :
    HasDerivAt (average5 z) ((∫ u in (-1:ℝ)..1,kernel6 z t u)/2) t :=
  differentiate_average (by unfold kernel5 kernel; fun_prop)
    (by unfold kernel6 kernel; fun_prop) (kernel5_deriv z) t

theorem H_contDiff_five (z : ℝ) : ContDiff ℝ 5 (H z) := by
  have h4 : ContDiff ℝ 1 (H4 z) := by
    rw [show (1:ℕ∞ω)=0+1 by rfl,contDiff_succ_iff_deriv,
      show deriv (H4 z)=H5 z from funext fun t ↦ (H4_deriv z t).deriv]
    refine ⟨fun t ↦ (H4_deriv z t).differentiableAt,by simp,contDiff_zero.mpr ?_⟩
    have h5c : Continuous (average5 z) := continuous_iff_continuousAt.mpr fun t ↦
      (average5_hasDeriv z t).continuousAt
    have hAc : Continuous (BhattNormalContrast.average z) := continuous_iff_continuousAt.mpr fun t ↦ (average_deriv z t).continuousAt
    have hR5 : Continuous (R5 z) := h5c.div hAc (fun t ↦ (average_pos z t).ne')
    have hR1 : Continuous (R1 z) := continuous_iff_continuousAt.mpr fun t ↦ (R1_deriv z t).continuousAt
    have hR2 : Continuous (R2 z) := continuous_iff_continuousAt.mpr fun t ↦ (R2_deriv z t).continuousAt
    have hR3 : Continuous (R3 z) := continuous_iff_continuousAt.mpr fun t ↦ (R3_deriv z t).continuousAt
    have hR4 : Continuous (R4 z) := continuous_iff_continuousAt.mpr fun t ↦ (R4_deriv z t).continuousAt
    unfold H5
    fun_prop
  have h3 : ContDiff ℝ 2 (H3 z) := by
    rw [show (2:ℕ∞ω)=1+1 by rfl,contDiff_succ_iff_deriv,
      show deriv (H3 z)=H4 z from funext fun t ↦ (H3_deriv z t).deriv]
    exact ⟨fun t ↦ (H3_deriv z t).differentiableAt,by simp,h4⟩
  have h2 : ContDiff ℝ 3 (H2 z) := by
    rw [show (3:ℕ∞ω)=2+1 by rfl,contDiff_succ_iff_deriv,
      show deriv (H2 z)=H3 z from funext fun t ↦ (H2_deriv z t).deriv]
    exact ⟨fun t ↦ (H2_deriv z t).differentiableAt,by simp,h3⟩
  have h1 : ContDiff ℝ 4 (R1 z) := by
    rw [show (4:ℕ∞ω)=3+1 by rfl,contDiff_succ_iff_deriv,
      show deriv (R1 z)=H2 z from funext fun t ↦ (H1_deriv z t).deriv]
    exact ⟨fun t ↦ (H1_deriv z t).differentiableAt,by simp,h2⟩
  rw [show (5:ℕ∞ω)=4+1 by rfl,contDiff_succ_iff_deriv,
    show deriv (H z)=R1 z from funext fun t ↦ (H_deriv z t).deriv]
  exact ⟨fun t ↦ (H_deriv z t).differentiableAt,by simp,h1⟩

theorem H_zero_derivs (z : ℝ) :
    H z 0=0 ∧ R1 z 0=0 ∧ H2 z 0=(z^2-1)/3 ∧ H3 z 0=0 ∧
    H4 z 0=(z^4-6*z^2+3)/5-(z^2-1)^2/3 := by
  obtain ⟨h,h2⟩ := average_normal_derivatives z
  have hD : averageD z 0=0 := (average_deriv z 0).unique h
  have hDD : averageDD z 0=(z^2-1)/3 := (averageD_deriv z 0).unique h2
  have h4 : average4 z 0=(z^4-6*z^2+3)/5 :=
    (averageDDD_deriv z 0).unique (average_fourth_at_normal z)
  have h3 : averageDDD z 0=0 := by
    unfold averageDDD
    have he : kernelDDD z 0=fun u ↦ (-z^3+3*z)*u^3 := by
      funext u
      simp [kernelDDD,kernel]
      ring
    rw [he,intervalIntegral.integral_const_mul,integral_pow]
    norm_num
  unfold H H2 H3 H4 R1 R2 R3 R4
  rw [average_zero,hD,hDD,h3,h4]
  norm_num
  ring

noncomputable def quartic (z : ℝ) :=
  ((z^4-6*z^2+3)/5-(z^2-1)^2/3)/24

/-- A uniform deterministic fourth-order log-density expansion with
an explicit polynomial fifth-order envelope, valid throughout the
unit-width neighborhood and all real observations. -/
theorem log_taylor_bound {z t : ℝ} (ht : t∈Icc (0:ℝ) 1) :
    |H z t - t^2*widthSqScore z - t^4*quartic z|≤
      500*(B z)^5*t^5 := by
  have hD1 : deriv (H z)=R1 z := funext fun t ↦ (H_deriv z t).deriv
  have hD2 : deriv (R1 z)=H2 z := funext fun t ↦ (H1_deriv z t).deriv
  have hD3 : deriv (H2 z)=H3 z := funext fun t ↦ (H2_deriv z t).deriv
  have hD4 : deriv (H3 z)=H4 z := funext fun t ↦ (H3_deriv z t).deriv
  have hD5 : deriv (H4 z)=H5 z := funext fun t ↦ (H4_deriv z t).deriv
  have hdiff := H_contDiff_five z
  have hwithin (j : ℕ) (hj : j≤5) (u : ℝ) (hu : u∈Icc (0:ℝ) 1) :
      iteratedDerivWithin j (H z) (Icc 0 1) u = iteratedDeriv j (H z) u :=
    iteratedDerivWithin_eq_iteratedDeriv (uniqueDiffOn_Icc (by norm_num))
      (hdiff.of_le (by exact_mod_cast hj)).contDiffAt hu
  have hiter (u : ℝ) : iteratedDeriv 5 (H z) u=H5 z u := by
    rw [iteratedDeriv_succ',iteratedDeriv_succ',iteratedDeriv_succ',iteratedDeriv_succ',
      iteratedDeriv_one,hD1,hD2,hD3,hD4,hD5]
  have hbound (u : ℝ) (hu : u∈Icc (0:ℝ) 1) :
      ‖iteratedDerivWithin 5 (H z) (Icc 0 1) u‖≤500*(B z)^5 := by
    rw [hwithin 5 le_rfl u hu,hiter,Real.norm_eq_abs]
    exact H5_bound (by rw [abs_of_nonneg hu.1]; exact hu.2)
  have h := taylor_mean_remainder_bound (n:=4) hdiff.contDiffOn ht hbound
  obtain ⟨h0,h1,h2,h3,h4⟩ := H_zero_derivs z
  have hpoly : taylorWithinEval (H z) 4 (Icc 0 1) 0 t =
      t^2*widthSqScore z+t^4*quartic z := by
    rw [taylor_within_apply]
    simp only [Finset.sum_range_succ,Finset.sum_range_zero,zero_add]
    rw [hwithin 0 (by decide) 0 (by constructor <;> norm_num),
        hwithin 1 (by decide) 0 (by constructor <;> norm_num),
        hwithin 2 (by decide) 0 (by constructor <;> norm_num),
        hwithin 3 (by decide) 0 (by constructor <;> norm_num),
        hwithin 4 (by decide) 0 (by constructor <;> norm_num)]
    simp only [iteratedDeriv_succ',iteratedDeriv_one,iteratedDeriv_zero,hD1,hD2,hD3,hD4]
    norm_num [h0,h1,h2,h3,h4,widthSqScore,quartic,smul_eq_mul]
    ring
  rw [hpoly,Real.norm_eq_abs] at h
  have h' : 0≤500*(B z)^5*t^5 := by have := ht.1; have := B_pos z; positivity
  rw [show H z t-t^2*widthSqScore z-t^4*quartic z =
    H z t-(t^2*widthSqScore z+t^4*quartic z) by ring]
  norm_num [Nat.factorial] at h
  exact h.trans (div_le_self h' (show 1≤(24:ℝ) by norm_num))

#print axioms kernel4_deriv
#print axioms averageDDD_deriv
#print axioms average4_deriv
#print axioms average_pos
#print axioms R1_deriv
#print axioms R2_deriv
#print axioms R3_deriv
#print axioms R4_deriv
#print axioms H_deriv
#print axioms H1_deriv
#print axioms H2_deriv
#print axioms H3_deriv
#print axioms H4_deriv
#print axioms B_pos
#print axioms B_ge_one
#print axioms R_bounds
#print axioms H5_bound
#print axioms kernel5_deriv
#print axioms average5_hasDeriv
#print axioms H_contDiff_five
#print axioms H_zero_derivs
#print axioms log_taylor_bound

end Asymptotics.BhattNormalLogTaylor
end
