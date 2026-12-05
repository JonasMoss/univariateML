module

public import Asymptotics.Families.GenBetaEdge
public import Asymptotics.Families.SupportRegularQuadratic

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.GenBetaMixedContrast

open GenBetaMoving GenBetaPowerLocal

noncomputable def gapScore (p : V) (d : ℝ) :=
  (p 2-1)*p 0*Kumar.r (p 0) (log d)/d-p 0*p 1

/-- The free-power upper gap, in log-distance coordinates. The leading
inverse-distance singularity has coefficient shape2 minus one. -/
theorem inverse_residual {a d : ℝ} (ha : 0<a) (hd : 0<d) :
    0≤d⁻¹-a*Kumar.r a (log d)/d ∧
      d⁻¹-a*Kumar.r a (log d)/d≤a := by
  have hR := Kumar.r_le ha (log d)
  have hR' := mul_le_mul_of_nonneg_left hR ha.le
  rw [mul_inv_cancel₀ ha.ne'] at hR'
  have hbase := Kumar.base_pos ha (log d)
  have hB := (Kumar.base_comparison ha (log d)).2
  rw [exp_log hd] at hB
  have hlow : exp (-(a*d))≤a*Kumar.r a (log d) := by
    unfold Kumar.r
    rw [exp_log hd]
    rw [← mul_div_assoc,← mul_assoc]
    apply (le_div_iff₀ hbase).mpr
    have hh := mul_le_mul_of_nonneg_right hB (exp_pos (-(a*d))).le
    simpa only [mul_comm (exp (-(a*d))) (Kumar.base a (log d))] using hh
  have hExp : 1-exp (-(a*d))≤a*d := by
    linarith [add_one_le_exp (-(a*d))]
  constructor
  · apply sub_nonneg.mpr
    rw [inv_eq_one_div]
    exact div_le_div_of_nonneg_right hR' hd.le
  · have hh : (1-a*Kumar.r a (log d))/d≤a := by
      apply (div_le_iff₀ hd).mpr
      linarith
    rw [sub_div,one_div] at hh
    exact hh

/-- The exact outward endpoint score differs from the leading pole
by a bounded term, uniformly for fixed positive power and shapes. -/
theorem gapScore_residual {p : V} (hp : p∈positiveDomain) {d : ℝ} (hd : 0<d) :
    |gapScore p d-(p 2-1)*d⁻¹|≤|p 2-1| * p 0+p 0*p 1 := by
  obtain ⟨hl,hu⟩ := inverse_residual hp.1 hd
  unfold gapScore
  rw [show (p 2-1)*p 0*Kumar.r (p 0) (log d)/d-p 0*p 1-(p 2-1)*d⁻¹ =
    -(p 2-1)*(d⁻¹-p 0*Kumar.r (p 0) (log d)/d)-(p 0*p 1) by ring]
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_neg,abs_of_nonneg hl,abs_of_nonneg (mul_nonneg hp.1.le hp.2.1.le)]
  exact add_le_add (mul_le_mul_of_nonneg_left hu (abs_nonneg _)) le_rfl

/-- Shift of a nuisance score coordinate on a cleared window. This includes
the free power coordinate and the upper shape coordinate. -/
theorem nuisance_shift_bound {p : V} (hp : p∈positiveDomain) {d u : ℝ}
    (hd : 0<d) (hu : |u|≤d/2) (i : Fin 3) :
    |score (log (d+u)) p i-score (log d) p i|≤
    ((p 0+p 1)+2*(3*|p 2-1| *(p 0)⁻¹+1)/d) * |u| := by
  let f (x : ℝ) := score (log x) p i
  let A := Icc (d/2) (3*d/2)
  have hD (x : ℝ) (hx : x∈A) :
      HasDerivAt f (obsScore (log x) p i*x⁻¹) x := by
    have hx0 : 0<x := by exact (half_pos hd).trans_le hx.1
    exact (obsScore_deriv hp (log x) i).comp x (hasDerivAt_log hx0.ne')
  have hB (x : ℝ) (hx : x∈A) :
      ‖deriv f x‖≤(p 0+p 1)+2*(3*|p 2-1| *(p 0)⁻¹+1)/d := by
    have hx0 : 0<x := (half_pos hd).trans_le hx.1
    have hC : 0≤3*|p 2-1| *(p 0)⁻¹+1 := by positivity [hp.1]
    have hI : x⁻¹≤2/d := by
      have hh := inv_anti₀ (half_pos hd) hx.1
      simpa [inv_div,one_div] using hh
    rw [(hD x hx).deriv,Real.norm_eq_abs,abs_mul,abs_of_nonneg (inv_nonneg.mpr hx0.le)]
    have hb := obsScore_bound hp (log x) i
    rw [exp_log hx0] at hb
    calc
      _ ≤ ((p 0+p 1)*x+3*|p 2-1| *(p 0)⁻¹+1)*x⁻¹ :=
        mul_le_mul_of_nonneg_right hb (inv_nonneg.mpr hx0.le)
      _ = (p 0+p 1)+(3*|p 2-1| *(p 0)⁻¹+1)*x⁻¹ := by field_simp [hx0.ne']; ring
      _ ≤ _ := by
        have hh := mul_le_mul_of_nonneg_left hI hC
        linarith [show (3*|p 2-1| *(p 0)⁻¹+1)*(2/d)=
          2*(3*|p 2-1| *(p 0)⁻¹+1)/d by ring]
  have hA : d∈A := ⟨by linarith,by linarith⟩
  have hA' : d+u∈A := ⟨by linarith [(abs_le.mp hu).1],by linarith [(abs_le.mp hu).2]⟩
  have H := Convex.norm_image_sub_le_of_norm_deriv_le
    (fun x hx ↦ (hD x hx).differentiableAt) hB (convex_Icc _ _) hA hA'
  simpa [f,Real.norm_eq_abs] using H

end Asymptotics.GenBetaMixedContrast
