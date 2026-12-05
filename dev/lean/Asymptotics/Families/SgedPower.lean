module

public import Asymptotics.Families.GedKernel
import Mathlib.Analysis.Calculus.ContDiff.Operations

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology
open scoped ContDiff

namespace Asymptotics.SgedPower

open GedKernel (term)
def sign (left : Bool) : ℝ := if left then -1 else 1

noncomputable def U (left : Bool) (k : ℕ) (p : ℝ × ℝ) : ℝ :=
  (term false k p+sign left*term true k p)/2

theorem sign_sq (left : Bool) : sign left ^ 2 = 1 := by cases left <;> norm_num [sign]
theorem abs_sign (left : Bool) : |sign left| = 1 := by cases left <;> norm_num [sign]

theorem U_zero (left : Bool) (k : ℕ) {v : ℝ} (hv : 0 < v) : U left k (0,v) = 0 := by
  simp [U,GedKernel.term_zero _ _ hv]

theorem U_eq (left : Bool) (k : ℕ) (p : ℝ × ℝ) (hv : 0 < p.2) :
    U left k p = (max (sign left*p.1) 0)^p.2 * (log |p.1|)^k := by
  by_cases hz : p.1 = 0
  · rw [show U left k p = 0 by rw [← Prod.eta p,hz,U_zero _ _ hv]]
    simp [hz,zero_rpow hv.ne']
  rcases lt_or_gt_of_ne hz with h|h
  · cases left <;> simp [U,term,GedKernel.sign,sign,h,abs_of_neg h,
      max_eq_right h.le,max_eq_left (neg_nonneg.mpr h.le),zero_rpow hv.ne'] <;> ring
  · cases left <;> simp [U,term,GedKernel.sign,sign,not_lt.mpr h.le,abs_of_pos h,
      max_eq_left h.le,max_eq_right (neg_nonpos.mpr h.le),zero_rpow hv.ne'] <;> ring

local notation "F" => ContinuousLinearMap.fst ℝ ℝ ℝ
local notation "S" => ContinuousLinearMap.snd ℝ ℝ ℝ

theorem U_deriv (left : Bool) (p : ℝ × ℝ) (hv : 1 < p.2) :
    HasFDerivAt (U left 0)
      ((sign left*p.2*U left 0 (p.1,p.2-1)) • F + U left 1 p • S) p := by
  have h := ((GedKernel.power_deriv false p hv).add
    ((GedKernel.power_deriv true p hv).const_mul (sign left))).const_mul (1/2:ℝ)
  have he : (fun q : ℝ × ℝ ↦ (1/2:ℝ)*(term false 0 q+sign left*term true 0 q)) = U left 0 := by funext q; unfold U; ring
  rw [show (fun y ↦ (1/2:ℝ)*((term false 0 + fun q ↦ sign left*term true 0 q) y)) = U left 0 from he] at h
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro q
  cases left <;> simp [U,sign,smul_apply] <;> ring

theorem U_log_deriv (left : Bool) (p : ℝ × ℝ) (hv : 1 < p.2) :
    HasFDerivAt (U left 1)
      ((sign left*(p.2*U left 1 (p.1,p.2-1)+U left 0 (p.1,p.2-1))) • F +
        U left 2 p • S) p := by
  have h := ((GedKernel.logpower_deriv false p hv).add
    ((GedKernel.logpower_deriv true p hv).const_mul (sign left))).const_mul (1/2:ℝ)
  have he : (fun q : ℝ × ℝ ↦ (1/2:ℝ)*(term false 1 q+sign left*term true 1 q)) = U left 1 := by funext q; unfold U; ring
  rw [show (fun y ↦ (1/2:ℝ)*((term false 1 + fun q ↦ sign left*term true 1 q) y)) = U left 1 from he] at h
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro q
  cases left <;> simp [U,sign,smul_apply] <;> ring

theorem U_continuousAt (left : Bool) (k : ℕ) (p : ℝ × ℝ) (hv : 0 < p.2) :
    ContinuousAt (U left k) p :=
  ((GedKernel.continuousAt_term false k p hv).add
    ((GedKernel.continuousAt_term true k p hv).const_mul (sign left))).div_const 2

theorem U_abs_le (left : Bool) (k : ℕ) (p : ℝ × ℝ) {B : ℝ}
    (he : |term false k p| ≤ B) (ho : |term true k p| ≤ B) :
    |U left k p| ≤ B := by
  rw [U,abs_div,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
  apply (div_le_iff₀ (by norm_num : (0:ℝ) < 2)).mpr
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul,abs_sign,one_mul]
  linarith

def region (a : ℝ) : Set (ℝ × ℝ) := {p | a < p.2}
theorem region_open (a : ℝ) : IsOpen (region a) := isOpen_lt continuous_const continuous_snd

theorem U_contDiffOn_one (left : Bool) : ContDiffOn ℝ 1 (U left 0) (region 1) := by
  rw [show (1:ℕ∞ω) = 0+1 by rfl,contDiffOn_succ_iff_fderiv_of_isOpen (region_open 1)]
  refine ⟨fun p hp ↦ (U_deriv left p hp).differentiableAt.differentiableWithinAt,by simp,?_⟩
  rw [contDiffOn_zero]
  have h : ContinuousOn (fun p : ℝ × ℝ ↦ (sign left*p.2*U left 0 (p.1,p.2-1)) • F+
      U left 1 p • S) (region 1) := by
    intro p hp
    have h₀ : ContinuousAt (fun q : ℝ × ℝ ↦ U left 0 (q.1,q.2-1)) p :=
      (U_continuousAt left 0 (p.1,p.2-1) (sub_pos.mpr hp)).comp
        (f := fun q : ℝ × ℝ ↦ (q.1,q.2-1)) (x := p)
        (continuous_fst.continuousAt.prodMk (continuous_snd.continuousAt.sub continuousAt_const))
    have h₁ := U_continuousAt left 1 p (by linarith [show 1 < p.2 from hp])
    exact ((continuousAt_const.mul continuous_snd.continuousAt |>.mul h₀).smul continuousAt_const
      |>.add (h₁.smul continuousAt_const)).continuousWithinAt
  exact h.congr fun p hp ↦ (U_deriv left p hp).fderiv

theorem U_log_contDiffOn_one (left : Bool) : ContDiffOn ℝ 1 (U left 1) (region 1) := by
  rw [show (1:ℕ∞ω) = 0+1 by rfl,contDiffOn_succ_iff_fderiv_of_isOpen (region_open 1)]
  refine ⟨fun p hp ↦ (U_log_deriv left p hp).differentiableAt.differentiableWithinAt,by simp,?_⟩
  rw [contDiffOn_zero]
  have h : ContinuousOn (fun p : ℝ × ℝ ↦ (sign left*(p.2*U left 1 (p.1,p.2-1)+
      U left 0 (p.1,p.2-1))) • F+U left 2 p • S) (region 1) := by
    intro p hp
    have h₀ (k : ℕ) : ContinuousAt (fun q : ℝ × ℝ ↦ U left k (q.1,q.2-1)) p :=
      (U_continuousAt left k (p.1,p.2-1) (sub_pos.mpr hp)).comp
        (f := fun q : ℝ × ℝ ↦ (q.1,q.2-1)) (x := p)
        (continuous_fst.continuousAt.prodMk (continuous_snd.continuousAt.sub continuousAt_const))
    have h₁ := U_continuousAt left 2 p (by linarith [show 1 < p.2 from hp])
    exact ((continuousAt_const.mul ((continuous_snd.continuousAt.mul (h₀ 1)).add (h₀ 0))).smul
      continuousAt_const |>.add (h₁.smul continuousAt_const)).continuousWithinAt
  exact h.congr fun p hp ↦ (U_log_deriv left p hp).fderiv

theorem U_contDiffOn_two (left : Bool) : ContDiffOn ℝ 2 (U left 0) (region 2) := by
  rw [show (2:ℕ∞ω) = 1+1 by rfl,contDiffOn_succ_iff_fderiv_of_isOpen (region_open 2)]
  have hs : region 2 ⊆ region 1 := fun p hp ↦ by change 2 < p.2 at hp; change 1 < p.2; linarith
  refine ⟨fun p hp ↦ (U_deriv left p (hs hp)).differentiableAt.differentiableWithinAt,by simp,?_⟩
  have h₀ : ContDiffOn ℝ 1 (fun p : ℝ × ℝ ↦ U left 0 (p.1,p.2-1)) (region 2) :=
    (U_contDiffOn_one left).comp (contDiff_fst.prodMk (contDiff_snd.sub contDiff_const)).contDiffOn
      (fun p hp ↦ by change 2 < p.2 at hp; change 1 < p.2-1; linarith)
  have h₁ := (U_log_contDiffOn_one left).mono hs
  have h : ContDiffOn ℝ 1 (fun p : ℝ × ℝ ↦ (sign left*p.2*U left 0 (p.1,p.2-1)) • F+
      U left 1 p • S) (region 2) :=
    ((contDiffOn_const.mul contDiff_snd.contDiffOn |>.mul h₀).smul contDiffOn_const).add
      (h₁.smul contDiffOn_const)
  exact h.congr fun p hp ↦ (U_deriv left p (hs hp)).fderiv

end Asymptotics.SgedPower
end
