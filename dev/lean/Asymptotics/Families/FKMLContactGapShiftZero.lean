module

public import Asymptotics.Families.FKMLContactGapTrialSupport
public import Asymptotics.Families.FKMLSlowBasic
public import Asymptotics.Families.FKMLRegularTail
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # Slow-shape likelihood at the FKML contact

Issue #142. The density is 1/2 at contact for all admissible opposite
shapes. The logarithm and slow score vary at most linearly in the
probability near this endpoint, including the observation at contact.
-/

public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {t b u v : ℝ}

theorem rightScore_zero (t : ℝ) : rightScore 1 t 0 = 0 := by
  simp [rightScore,leftScore,velocity]

private theorem score_linear (t : ℝ) :
    ∃ C > (0:ℝ), ∀ᶠ u in 𝓝 (0:ℝ), |rightScore 1 t u| ≤ C*|u| := by
  have h : DifferentiableAt ℝ (rightScore 1 t) 0 := by
    have hd := (velocity_deriv (show (1:ℝ) ∈ Ioc (0:ℝ) 1 from ⟨one_pos,le_rfl⟩) t).differentiableAt
    have hv : DifferentiableAt ℝ (fun u : ℝ ↦ velocity t (1-u)) 0 :=
      (show DifferentiableAt ℝ (velocity t) (1-(0:ℝ)) by simpa using hd).comp 0
        (show DifferentiableAt ℝ (fun u : ℝ ↦ 1-u) 0 by fun_prop)
    unfold rightScore leftScore locationScore contribution displacement
    simp only [sub_self,rpow_zero,zero_mul,zero_div]
    apply DifferentiableAt.add
    · fun_prop (disch := norm_num)
    · exact hv.mul (by fun_prop (disch := norm_num))
  obtain ⟨C,hC,hb⟩ := h.isBigO_sub.exists_pos
  refine ⟨C,hC,?_⟩
  simpa only [rightScore_zero,sub_zero,norm_eq_abs] using hb.bound

private theorem log_jac (hb : b ∈ Icc (-1:ℝ) 1) (hv : v ∈ Icc (0:ℝ) (1/2)) :
    |log ((1+(1-v)^(b-1))⁻¹) - log ((2:ℝ)⁻¹)| ≤ 4*v := by
  have hp : 0 < 1-v := by linarith [hv.2]
  have h₁ : 1-v ≤ 1 := sub_le_self _ hv.1
  have h₂ := one_le_rpow_of_pos_of_le_one_of_nonpos hp h₁ (sub_nonpos.mpr hb.2)
  have h₃ := rpow_le_rpow_of_exponent_ge hp h₁ (by linarith [hb.1] : -2 ≤ b-1)
  have h₄ : log (1+(1-v)^(b-1)) ≤ log (2*((1-v)^(-2:ℝ))) :=
    Real.log_le_log (by positivity) (by linarith)
  rw [Real.log_mul (by norm_num) (rpow_pos_of_pos hp _).ne',Real.log_rpow hp] at h₄
  have h₅ := log_le_sub_one_of_pos (inv_pos.mpr hp)
  rw [Real.log_inv] at h₅
  have h₆ : (1-v)⁻¹ ≤ 1+2*v := by
    rw [inv_le_iff_one_le_mul₀ hp]
    nlinarith [hv.1,hv.2]
  have h₇ : log 2 ≤ log (1+(1-v)^(b-1)) := Real.log_le_log (by norm_num) (by linarith)
  rw [Real.log_inv,Real.log_inv,abs_of_nonpos (by linarith : -log (1+(1-v)^(b-1)) - -log 2 ≤ 0)]
  linarith

private theorem log_near (ht : t ∈ Icc (-1:ℝ) 1) (hb : b ∈ Icc (-1:ℝ) 1)
    (hu : u ∈ Icc (0:ℝ) (1/6)) :
    0 < density (physical (trueParam 1 t) u) (trueParam 1 b) ∧
    |log (density (physical (trueParam 1 t) u) (trueParam 1 b)) - log ((2:ℝ)⁻¹)| ≤ 12*u := by
  have hq : trueParam 1 b ∈ domain := ⟨one_pos,⟨by norm_num [trueParam],le_rfl⟩,hb⟩
  rw [true_gap one_pos]
  rcases hu.1.eq_or_lt with h|h
  · rw [← h,contact_gap_zero,contact_eq hq (Or.inl ⟨rfl,by simp [trueParam]⟩)]
    norm_num [trueParam]
  have h₀ : 0 < gap 1 t u := by
    simpa using (rpow_pos_of_pos h (1:ℝ)).trans_le
      (power_le_gap one_pos ht ⟨h.le,by linarith [hu.2]⟩)
  have h₁ := gap_le_power_add one_pos ht (show u ∈ Icc (0:ℝ) (1/2) from
    ⟨hu.1,by linarith [hu.2]⟩)
  rw [rpow_one,one_mul] at h₁
  have h₂ := power_le_gap one_pos hb (show (1/2:ℝ) ∈ Ico (0:ℝ) 1 from by constructor <;> norm_num)
  rw [rpow_one] at h₂
  obtain ⟨v,hv,he⟩ := contact_gap_image b (show (1/2:ℝ) ∈ Ico (0:ℝ) 1 from
    by constructor <;> norm_num) ⟨h₀.le,by linarith [hu.2]⟩
  have hv₀ : 0 < v := hv.1.lt_of_ne (by
    intro e
    rw [← e,contact_gap_zero] at he
    linarith)
  have hv' : v ∈ Ioo (0:ℝ) 1 := ⟨hv₀,by linarith [hv.2]⟩
  have hv₁ := power_le_gap one_pos hb ⟨hv.1,hv'.2⟩
  rw [rpow_one,he] at hv₁
  rw [← he,← true_gap one_pos,density_on hq hv']
  refine ⟨weight_pos hq hv',?_⟩
  simp only [FKMLGlobal.weight,trueParam,sub_self,rpow_zero,one_mul]
  exact (log_jac hb hv).trans (by linarith)

theorem shift_zero (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ C > (0:ℝ), ∃ δ > (0:ℝ), ∀ u ∈ Ico (0:ℝ) δ, ∀ x : ℝ, |x| ≤ δ →
      move (trueParam 1 t) (x • slowAxis) ∈ domain →
      0 < density (physical (trueParam 1 t) u) (move (trueParam 1 t) (x • slowAxis)) ∧
      |residual (trueParam 1 t) (x • slowAxis) u| ≤ C*u := by
  obtain ⟨C,hC,h⟩ := score_linear t
  obtain ⟨δ,hδ,hd⟩ := Metric.eventually_nhds_iff.mp h
  refine ⟨24+C,by positivity,min δ (1/6),by positivity,?_⟩
  intro u hu x hx hm
  have hu' : u ∈ Icc (0:ℝ) (1/6) := ⟨hu.1,(lt_min_iff.mp hu.2).2.le⟩
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have he : move (trueParam 1 t) (x • slowAxis) = trueParam 1 (t+x) := by
    simp [move,trueParam,slowAxis]
  rw [he] at hm
  have h₀ := log_near ht' ht' hu'
  have h₁ := log_near ht' (show t+x ∈ Icc (-1:ℝ) 1 from hm.2.2) hu'
  have h₂ := hd (y:=u) (by rw [Real.dist_eq,sub_zero,abs_of_nonneg hu.1]; exact (lt_min_iff.mp hu.2).1)
  rw [abs_of_nonneg hu.1] at h₂
  rw [he]
  refine ⟨h₁.1,?_⟩
  rw [FKMLRegular.residual,real_inner_smul_right,slow_inner,logAt,logAt,he,move_zero]
  change |log (density (physical (trueParam 1 t) u) (trueParam 1 (t+x))) -
    log (density (physical (trueParam 1 t) u) (trueParam 1 t)) - x*rightScore 1 t u| ≤ _
  apply (abs_sub _ _).trans
  rw [abs_mul]
  have hx' : |x| ≤ 1 := by linarith [(le_min_iff.mp hx).2]
  have h₃ := abs_sub_le (log (density (physical (trueParam 1 t) u) (trueParam 1 (t+x)))) (log ((2:ℝ)⁻¹)) (log (density (physical (trueParam 1 t) u) (trueParam 1 t)))
  rw [abs_sub_comm (log ((2:ℝ)⁻¹))] at h₃
  linarith [h₀.2,h₁.2,mul_le_of_le_one_left (abs_nonneg (rightScore 1 t u)) hx']

end Asymptotics.FKMLContact
