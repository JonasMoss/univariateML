module

public import Asymptotics.Families.FKMLContactFreeHessian
public import Asymptotics.Families.FKMLContactLeftInformation
public import Asymptotics.Families.FKMLJointInformation
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixed-endpoint information and projection at an FKML contact, issue #142

Eliminating the unconstrained second shape gives a scalar quadratic in
the first shape with a positive Schur complement. Only this scalar
optimizer needs to be clipped at zero.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact.Both

def A (t : ℝ) := info 1 t 0 0
def B (t : ℝ) := info 1 t 0 1
def C (t : ℝ) := info 1 t 1 1

def fisher (t : ℝ) (x : Pair) : Pair :=
  (A t*x.1+B t*x.2,B t*x.1+C t*x.2)

def projectShape (t : ℝ) (Z : Pair) : Pair :=
  let x := min 0 ((Z.1-B t*Z.2/C t)/(A t-B t^2/C t))
  (x,(Z.2-B t*x)/C t)

theorem projectShape_continuous (t : ℝ) : Continuous (projectShape t) := by
  unfold projectShape
  simp only [div_eq_mul_inv]
  fun_prop

variable {t : ℝ}

theorem fisher_outer (ht : t ∈ Ico (1/2:ℝ) 1) (v : Pair) :
    fisher t v = ∫ p, project v (score 1 t p) • score 1 t p ∂unitLaw := by
  have hs := joint_memLp ht
  have hi := hs.integrable one_le_two
  have h₁ := fst_integral hi
  have h₂ := snd_integral hi
  rw [joint_mean ht,Prod.fst_zero] at h₁
  rw [joint_mean ht,Prod.snd_zero] at h₂
  have hm := contact_outer_integrable ht v
  ext
  · rw [fst_integral hm]
    simp [fisher,A,B,info,scoreCovariance,covariance,central,vec,← h₁,← h₂,project]
    simp_rw [add_mul,mul_assoc]
    rw [integral_add,integral_const_mul,integral_const_mul]
    case hf => exact (hs.fst.integrable_mul hs.fst).const_mul v.1
    case hg => exact (hs.snd.integrable_mul hs.fst).const_mul v.2
    simp_rw [mul_comm ((score 1 t _).2) ((score 1 t _).1)]
    ring
  · rw [snd_integral hm]
    simp [fisher,B,C,info,scoreCovariance,covariance,central,vec,← h₁,← h₂,project]
    simp_rw [add_mul,mul_assoc]
    rw [integral_add,integral_const_mul,integral_const_mul]
    case hf => exact (hs.fst.integrable_mul hs.snd).const_mul v.1
    case hg => exact (hs.snd.integrable_mul hs.snd).const_mul v.2
    ring

theorem population_fisher (ht : t ∈ Ico (1/2:ℝ) 1) {v : Pair} (hv : ‖v‖ ≤ 1) :
    (∫ p, H 1 t p v ∂unitLaw) = -fisher t v := by
  rw [FKMLContact.population ht hv,fisher_outer ht]

theorem fisher_pos (ht : t ∈ Ico (1/2:ℝ) 1) {v : Pair} (hv : v ≠ 0) :
    0 < project v (fisher t v) := by
  have hi := contact_outer_integrable ht v
  rw [fisher_outer ht,project,fst_integral hi,snd_integral hi,
    ← integral_const_mul,← integral_const_mul,← integral_add (hi.fst.const_mul _) (hi.snd.const_mul _)]
  apply (joint_information_pos ht hv).trans_eq
  apply integral_congr_ae
  filter_upwards with p
  simp only [Prod.smul_fst,Prod.smul_snd,smul_eq_mul,project]
  ring

theorem fisher_lower (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∃ c > (0:ℝ), ∀ x : Pair, c*‖x‖^2 ≤ project x (fisher t x) := by
  have hs : (Metric.sphere (0:Pair) 1).Nonempty :=
    ⟨(1,0),by simp [Prod.norm_def]⟩
  have hc : Continuous (fun x : Pair ↦ project x (fisher t x)) := by
    unfold project fisher
    fun_prop
  obtain ⟨y,hy,hmin⟩ := (isCompact_sphere (0:Pair) 1).exists_isMinOn hs hc.continuousOn
  have hy' : y ≠ 0 := by intro h; simp [h] at hy
  refine ⟨_,fisher_pos ht hy',fun x ↦ ?_⟩
  by_cases hx : x = 0
  · simp [hx,project]
  have h₀ := norm_pos_iff.mpr hx
  have h₁ : ‖x‖⁻¹ • x ∈ Metric.sphere (0:Pair) 1 := by
    rw [Metric.mem_sphere,dist_zero_right,norm_smul,Real.norm_of_nonneg (by positivity),
      inv_mul_cancel₀ h₀.ne']
  apply (le_div_iff₀ (sq_pos_of_pos h₀)).mp
  apply (hmin h₁).trans_eq
  simp only [project,fisher,Prod.smul_fst,Prod.smul_snd,smul_eq_mul]
  ring

theorem C_pos (ht : t ∈ Ico (1/2:ℝ) 1) : 0 < C t := by
  simpa [project,fisher] using fisher_pos ht (v:=(0,1)) (by simp)

theorem schur_pos (ht : t ∈ Ico (1/2:ℝ) 1) : 0 < A t-B t^2/C t := by
  have h := C_pos ht
  apply (fisher_pos ht (v:=(1,-B t/C t)) (by simp)).trans_eq
  simp only [project,fisher]
  field_simp
  ring

theorem projectShape_fst (t : ℝ) (Z : Pair) : (projectShape t Z).1 ≤ 0 := min_le_left _ _

theorem projectShape_normal (ht : t ∈ Ico (1/2:ℝ) 1) (Z : Pair) {x : Pair} (hx : x.1 ≤ 0) :
    let u := projectShape t Z
    0 ≤ project (u-x) (Z-fisher t u) := by
  intro u
  have hc := C_pos ht
  let D := A t-B t^2/C t
  let z := Z.1-B t*Z.2/C t
  have hd : 0 < D := schur_pos ht
  have hu : u.2 = (Z.2-B t*u.1)/C t := rfl
  have hv : (Z-fisher t u).2 = 0 := by
    simp only [fisher,Prod.snd_sub,hu]
    field_simp
    ring
  have hw : (Z-fisher t u).1 = z-D*u.1 := by
    simp only [fisher,Prod.fst_sub,hu,z,D]
    ring
  rw [project,hv,hw,mul_zero,add_zero,Prod.fst_sub,show u.1 = min 0 (z/D) by rfl]
  rcases le_total 0 z with h|h
  · rw [min_eq_left (div_nonneg h hd.le),mul_zero,sub_zero]
    exact mul_nonneg (sub_nonneg.mpr hx) h
  rw [min_eq_right (div_nonpos_of_nonpos_of_nonneg h hd.le),mul_div_cancel₀ _ hd.ne']
  simp

def gain (t : ℝ) (Z x : Pair) := project x Z - project x (fisher t x)/2

theorem projectShape_gain (ht : t ∈ Ico (1/2:ℝ) 1) (Z : Pair) {x : Pair} (hx : x.1 ≤ 0) :
    let u := projectShape t Z
    project (u-x) (fisher t (u-x))/2 ≤ gain t Z u - gain t Z x := by
  intro u
  have h : 0 ≤ project (u-x) (Z-fisher t u) := projectShape_normal ht Z hx
  simp only [gain,project,fisher,Prod.fst_sub,Prod.snd_sub] at h ⊢
  linarith only [h]

end Asymptotics.FKMLContact.Both
