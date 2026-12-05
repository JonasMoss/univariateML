module

public import Asymptotics.Families.ParetoClanMixedUniform
public import Asymptotics.Families.SupportConditionalLog
import Mathlib.Analysis.SpecialFunctions.Exp

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.ParetoClanConditionalScore
local notation "V" => GB2.Parameter

/-- The derivative of the sigmoid is exponentially small at both ends. -/
theorem sigmoid_tail (x : ℝ) :
    sigmoid x*(1-sigmoid x) ≤ exp (-|x|) := by
  have h := exp_pos x
  have h1 : 0<1+exp x := by positivity
  have he : sigmoid x*(1-sigmoid x)=exp x/(1+exp x)^2 := by
    unfold sigmoid
    rw [exp_neg]
    field_simp [h.ne']
    ring
  rw [he]
  by_cases hx : 0≤x
  · rw [abs_of_nonneg hx,exp_neg]
    apply (div_le_iff₀ (sq_pos_of_pos h1)).mpr
    rw [← div_eq_inv_mul]
    exact (le_div_iff₀ h).mpr (by nlinarith)
  · rw [abs_of_neg (lt_of_not_ge hx),neg_neg]
    apply (div_le_iff₀ (sq_pos_of_pos h1)).mpr
    nlinarith [mul_nonneg h.le (show 0≤(1+exp x)^2-1 by nlinarith)]

theorem scaled_sigmoid_tail (x : ℝ) :
    |x*sigmoid x*(1-sigmoid x)|≤1 := by
  have hu := And.intro (sigmoid_pos x) (sigmoid_lt_one x)
  rw [abs_mul,abs_mul,abs_of_pos hu.1,abs_of_pos (sub_pos.mpr hu.2),mul_assoc]
  calc
    _ ≤ |x| * exp (-|x|) := mul_le_mul_of_nonneg_left (sigmoid_tail x) (abs_nonneg _)
    _ ≤ exp (-1) := Real.mul_exp_neg_le_exp_neg_one _
    _ ≤ 1 := by rw [← exp_zero]; exact exp_le_exp.mpr (by norm_num)

/-- A uniform observation-coordinate derivative bound, with no polynomial
growth loss in the logarithmic tail. -/
theorem obsScore_bounded {S : Set V} (hS : IsCompact S) (hSD : S⊆GB2.domain) :
    ∃ C≥0, ∀ i : Fin 4, ∀ y q, q∈S → |ParetoClanJoint.obsScore y q i|≤C := by
  have hc (i : Fin 4) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨A,hA⟩ := hS.bddAbove_image ((hc 0).continuousOn)
  obtain ⟨B,hB⟩ := hS.bddAbove_image ((hc 1).continuousOn)
  obtain ⟨D,hD⟩ := hS.bddAbove_image ((hc 2).continuousOn)
  obtain ⟨E,hE⟩ := hS.bddAbove_image ((hc 3).continuousOn.inv₀ (fun p hp ↦ (hSD hp).2.2.2.ne'))
  let M := max 1 (max A (max B (max D E)))
  have hM : 1≤M := le_max_left _ _
  refine ⟨5*M+M^2+2*M^4,by positivity [zero_lt_one.trans_le hM],?_⟩
  intro i y q hq
  have hp := hSD hq
  have h0 : q 0≤M := (hA (mem_image_of_mem _ hq)).trans (by dsimp [M]; exact le_max_of_le_right (le_max_left _ _))
  have h1 : q 1≤M := (hB (mem_image_of_mem _ hq)).trans (by dsimp [M]; exact le_max_of_le_right (le_max_of_le_right (le_max_left _ _)))
  have h2 : q 2≤M := (hD (mem_image_of_mem _ hq)).trans (by dsimp [M]; exact le_max_of_le_right (le_max_of_le_right (le_max_of_le_right (le_max_left _ _))))
  have h3 : (q 3)⁻¹≤M := (hE (mem_image_of_mem _ hq)).trans (by dsimp [M]; exact le_max_of_le_right (le_max_of_le_right (le_max_of_le_right (le_max_right _ _))))
  let z := y-log (q 3)
  let u := sigmoid (q 0*z)
  have hu : 0<u ∧ u<1 := ⟨sigmoid_pos _,sigmoid_lt_one _⟩
  have huv : 0≤u*(1-u) := mul_nonneg hu.1.le (by linarith [hu.2])
  have huv1 : u*(1-u)≤1 := by nlinarith [mul_le_mul_of_nonneg_left (show 1-u≤1 by linarith [hu.1]) hu.1.le]
  have hw : |q 1-(q 1+q 2)*u|≤3*M := by
    apply (abs_sub _ _).trans
    rw [abs_of_pos hp.2.1,abs_of_nonneg (mul_nonneg (by positivity [hp.2.1,hp.2.2.1]) hu.1.le)]
    nlinarith [mul_le_mul_of_nonneg_left hu.2.le (show 0≤q 1+q 2 by positivity [hp.2.1,hp.2.2.1])]
  have hz : |q 0*z*((q 1+q 2)*u*(1-u))|≤2*M := by
    rw [show q 0*z*((q 1+q 2)*u*(1-u))=(q 1+q 2)*(q 0*z*u*(1-u)) by ring,
      abs_mul,abs_of_pos (add_pos hp.2.1 hp.2.2.1)]
    exact (mul_le_mul_of_nonneg_left (scaled_sigmoid_tail (q 0*z)) (by positivity [hp.2.1,hp.2.2.1])).trans (by linarith)
  fin_cases i
  · change |q 1-(q 1+q 2)*u-q 0*z*((q 1+q 2)*u*(1-u))|≤_
    exact (abs_sub _ _).trans (by nlinarith [hw,hz])
  · change |q 0*(1-u)|≤_
    rw [abs_of_nonneg (mul_nonneg hp.1.le (by linarith [hu.2]))]
    have H := mul_le_mul_of_nonneg_left (show 1-u≤1 by linarith [hu.1]) hp.1.le
    nlinarith
  · change |-(q 0)*u|≤_
    rw [neg_mul,abs_neg,abs_of_nonneg (mul_nonneg hp.1.le hu.1.le)]
    nlinarith [mul_le_mul_of_nonneg_left hu.2.le hp.1.le]
  · change |q 0^2*((q 1+q 2)*u*(1-u))/(q 3)|≤_
    have hK0 : 0≤(q 1+q 2)*u*(1-u) := mul_nonneg (mul_nonneg (add_nonneg hp.2.1.le hp.2.2.1.le) hu.1.le) (sub_nonneg.mpr hu.2.le)
    have hi : 0≤(q 3)⁻¹ := inv_nonneg.mpr hp.2.2.2.le
    have hq0 := hp.1.le
    rw [div_eq_mul_inv,abs_of_nonneg (mul_nonneg (mul_nonneg (sq_nonneg _) hK0) hi)]
    have hK : (q 1+q 2)*u*(1-u)≤2*M := by
      rw [mul_assoc]
      nlinarith [mul_le_mul_of_nonneg_left huv1 (show 0≤q 1+q 2 by positivity [hp.2.1,hp.2.2.1])]
    have H : q 0^2*((q 1+q 2)*u*(1-u))*(q 3)⁻¹ ≤ M^2*(2*M)*M := by
      gcongr
    nlinarith

theorem score_log_lipschitz {S : Set V} (hS : IsCompact S) (hSD : S⊆GB2.domain) :
    ∃ C≥0, ∀ i q, q∈S → ∀ x y : ℝ,
      |GB2.score (log x) q i-GB2.score (log y) q i|≤C*|log x-log y| := by
  obtain ⟨C,hC,H⟩ := obsScore_bounded hS hSD
  refine ⟨C,hC,fun i q hq x y ↦ ?_⟩
  have hh := Convex.norm_image_sub_le_of_norm_deriv_le
    (f:=fun t ↦ GB2.score t q i) (s:=Set.univ)
    (fun t _ ↦ (ParetoClanJoint.obsScore_coord_deriv (hSD hq) t i).differentiableAt)
    (fun t _ ↦ by rw [(ParetoClanJoint.obsScore_coord_deriv (hSD hq) t i).deriv,Real.norm_eq_abs]; exact H i t q hq)
    (convex_univ : Convex ℝ (Set.univ : Set ℝ)) (mem_univ (log y)) (mem_univ (log x))
  simpa [Real.norm_eq_abs] using hh

end Asymptotics.ParetoClanConditionalScore
