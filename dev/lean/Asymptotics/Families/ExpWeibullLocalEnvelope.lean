module

public import Asymptotics.Families.ExpWeibullLocalTail

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory RealInnerProductSpace Real
open scoped InnerProductSpace

namespace Asymptotics.ExpWeibull

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "R1" => InnerProductSpace.rankOne ℝ

theorem norm_e (i : Fin 3) : ‖e i‖=1 := by simp [e,PiLp.norm_single]

private theorem power_mono {w : ℝ} (hw : 1≤w) {i j : ℕ} (hij : i≤j) :
    w^i≤w^j := pow_le_pow_right₀ hw hij

theorem R_bounds (z : ℝ) : 0≤R z ∧ R z≤1 := by
  unfold R
  exact ⟨div_nonneg (exp_pos _).le (R_den_pos _).le,
    (div_le_one (R_den_pos _)).mpr (by linarith [add_one_le_exp (exp z)])⟩

theorem box_primitive_bound {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ∃ C≥2, ∀ p∈box a b, ∀ y,
      let W := C*tailMoment C 1 y
      2≤W ∧ (∀ i:Fin 3, |p i|≤W) ∧ (∀ i:Fin 3, |(p i)⁻¹|≤W) ∧
      |y-log (p 1)|≤W ∧ |z y p|≤W ∧ exp (z y p)≤W := by
  let D := |log a|+|log b|
  let C := 2+b+a⁻¹+D+b*D+exp (b*D)
  have hD : 0≤D := by unfold D; positivity
  have hC : 2≤C := by unfold C; linarith [inv_nonneg.mpr ha.le,mul_nonneg hb.le hD,exp_pos (b*D)]
  have hbC : b≤C := by unfold C; linarith [inv_nonneg.mpr ha.le,mul_nonneg hb.le hD,exp_pos (b*D)]
  have haiC : a⁻¹≤C := by unfold C; linarith [mul_nonneg hb.le hD,exp_pos (b*D)]
  have hDC : D≤C := by unfold C; linarith [inv_nonneg.mpr ha.le,mul_nonneg hb.le hD,exp_pos (b*D)]
  have hEC : exp (b*D)≤C := by unfold C; linarith [inv_nonneg.mpr ha.le,mul_nonneg hb.le hD]
  have hbDC : b*D≤C := by unfold C; linarith [inv_nonneg.mpr ha.le,exp_pos (b*D)]
  refine ⟨C,hC,?_⟩
  intro p hp y
  let W := C*tailMoment C 1 y
  have hC0 : 0≤C := by linarith
  have hE0 : 1≤exp (C*max y 0) := one_le_exp_iff.mpr (mul_nonneg hC0 (le_max_right _ _))
  have hW : C*(1+|y|)≤W := by
    unfold W tailMoment
    rw [pow_one,← mul_assoc]
    exact le_mul_of_one_le_right (by positivity) hE0
  have hCW : C≤W := (by nlinarith [abs_nonneg y] : C≤C*(1+|y|)).trans hW
  have hpW (i : Fin 3) : |p i|≤W := by
    rw [abs_of_pos (ha.trans_le (hp i).1)]
    exact (hp i).2.trans (hbC.trans hCW)
  have hiW (i : Fin 3) : |(p i)⁻¹|≤W := by
    rw [abs_of_pos (inv_pos.mpr (ha.trans_le (hp i).1))]
    exact ((inv_le_inv₀ (ha.trans_le (hp i).1) ha).mpr (hp i).1).trans (haiC.trans hCW)
  have hlogW : |y-log (p 1)|≤W := by
    apply (abs_sub _ _).trans
    have H := (box_log_bound ha hp).trans hDC
    exact (by nlinarith [abs_nonneg y,mul_nonneg (show 0≤C-1 by linarith) (abs_nonneg y)] :
      |y|+|log (p 1)|≤C*(1+|y|)).trans hW
  have hzW : |z y p|≤W := by
    unfold z
    rw [abs_mul,abs_of_pos (ha.trans_le (hp 0).1)]
    have H := mul_le_mul (hp 0).2 ((abs_sub y (log (p 1))).trans (add_le_add_right (box_log_bound ha hp) |y|))
      (abs_nonneg _) hb.le
    have H' : b*(|y|+D)≤C*(1+|y|) := by
      nlinarith only [hbDC,mul_le_mul_of_nonneg_right hbC (abs_nonneg y)]
    exact H.trans (H'.trans hW)
  have hEW : exp (z y p)≤W := by
    have H : z y p≤b*D+C*max y 0 := by
      have H := box_z_upper ha hp y
      nlinarith only [H,mul_le_mul_of_nonneg_right hbC (le_max_right y 0)]
    unfold W tailMoment
    rw [pow_one]
    calc
      exp (z y p)≤exp (b*D+C*max y 0) := exp_le_exp.mpr H
      _ ≤ C*exp (C*max y 0) := by rw [exp_add]; exact mul_le_mul_of_nonneg_right hEC (exp_pos _).le
      _ ≤ C*((1+|y|)*exp (C*max y 0)) := by
        apply mul_le_mul_of_nonneg_left _ hC0
        exact le_mul_of_one_le_left (exp_pos _).le (by linarith [abs_nonneg y])
  exact ⟨hC.trans hCW,hpW,hiW,hlogW,hzW,hEW⟩

private theorem scalar_core_bound {c t W : ℝ} (hc : 0<c) (h2 : 2≤W)
    (hcW : c≤W) (htW : |t|≤W) (hEW : exp t≤W) :
    |A c t|≤2*W^2 ∧ |B c t|≤W^2 ∧ |AA c t|≤3*W^3 ∧
      |AB c t|≤2*W^3 ∧ |BB c t|≤W^3 := by
  have h1 : 1≤W := by linarith
  have hW0 : 0≤W := by linarith
  have hR := R_bounds t
  have hRa : |R t|≤1 := by rw [abs_of_nonneg hR.1]; exact hR.2
  have hC : |c-1|≤W := by rw [abs_le]; constructor <;> linarith
  have hE : |1-exp t|≤W := by rw [abs_le]; constructor <;> linarith [exp_pos t]
  have hA : |A c t|≤2*W^2 := by
    unfold A
    apply (abs_add_le _ _).trans
    rw [abs_mul]
    have H := mul_le_mul hC hRa (abs_nonneg _) hW0
    nlinarith only [H,hE,power_mono h1 (show 1≤2 by decide)]
  have hB : |B c t|≤W^2 := by
    unfold B
    rw [abs_of_nonpos (logcdfZ_bounds t).2.2]
    have H := (logcdfZ_bounds t).1
    have hW := mul_nonneg hW0 (show 0≤W-2 by linarith)
    nlinarith only [H,hEW,(abs_le.mp htW).1,hW]
  have hAA : |AA c t|≤3*W^3 := by
    unfold AA
    apply (abs_add_le _ _).trans
    rw [abs_neg,abs_of_pos (exp_pos _),abs_mul,abs_mul]
    have H : |1-exp t-R t|≤2*W := by
      rw [abs_le]
      constructor <;> linarith [exp_pos t,hR.1,hR.2]
    have H' := mul_le_mul (mul_le_mul hC hRa (abs_nonneg _) hW0) H (abs_nonneg _) (by positivity : 0≤W*1)
    nlinarith only [H',hEW,power_mono h1 (show 1≤3 by decide),power_mono h1 (show 2≤3 by decide)]
  refine ⟨hA,hB,hAA,?_,?_⟩
  · unfold AB
    nlinarith only [hRa,power_mono h1 (show 0≤3 by decide)]
  · simp [BB,pow_nonneg hW0]

private theorem geometric_bounds {p : V} {y W : ℝ} (h1 : 1≤W)
    (hpW : ∀ i:Fin 3, |p i|≤W) (hiW : ∀ i:Fin 3, |(p i)⁻¹|≤W)
    (hlogW : |y-log (p 1)|≤W) :
    ‖zDir y p‖≤2*W^2 ∧ ‖zHess p‖≤3*W^3 := by
  have hW0 : 0≤W := zero_le_one.trans h1
  have hZD : ‖zDir y p‖≤2*W^2 := by
    unfold zDir
    apply (norm_sub_le _ _).trans
    simp only [norm_smul,Real.norm_eq_abs,norm_e,mul_one,abs_div,div_eq_mul_inv,abs_mul,← abs_inv]
    have H := mul_le_mul (hpW 0) (hiW 1) (abs_nonneg _) hW0
    nlinarith only [hlogW,H,power_mono h1 (show 1≤2 by decide)]
  have hZH : ‖zHess p‖≤3*W^3 := by
    unfold zHess
    apply (norm_add_le _ _).trans
    rw [norm_smul,norm_smul,Real.norm_eq_abs,abs_neg]
    have H₁ : ‖R1 (e 0) (e 1)+R1 (e 1) (e 0)‖≤2 := by
      refine (norm_add_le _ _).trans ?_
      simp [InnerProductSpace.norm_rankOne,norm_e] <;> norm_num
    have H₂ := mul_le_mul (hiW 1) H₁ (norm_nonneg _) hW0
    have H₃ : |p 0/(p 1)^2|≤W^3 := by
      rw [abs_div,abs_pow,div_eq_mul_inv,← inv_pow,← abs_inv]
      have H := mul_le_mul (hpW 0) (pow_le_pow_left₀ (abs_nonneg _) (hiW 1) 2) (sq_nonneg _) hW0
      nlinarith only [H]
    simp only [InnerProductSpace.norm_rankOne,norm_e,mul_one,Real.norm_eq_abs]
    nlinarith only [H₂,H₃,power_mono h1 (show 1≤3 by decide)]
  exact ⟨hZD,hZH⟩

private theorem norm_bounds {p : V} {y W : ℝ} (h1 : 1≤W)
    (hiW : ∀ i:Fin 3, |(p i)⁻¹|≤W)
    (hZD : ‖zDir y p‖≤2*W^2) (hZH : ‖zHess p‖≤3*W^3)
    (hAp : |A (p 2) (z y p)|≤2*W^2)
    (hBp : |B (p 2) (z y p)|≤W^2)
    (hAAp : |AA (p 2) (z y p)|≤3*W^3)
    (hABp : |AB (p 2) (z y p)|≤2*W^3)
    (hBBp : |BB (p 2) (z y p)|≤W^3) :
    ‖score y p‖≤40*W^7 ∧ ‖hessian y p‖≤40*W^7 := by
  have hW0 : 0≤W := zero_le_one.trans h1
  constructor
  · unfold score
    apply (norm_add_le _ _).trans
    apply (add_le_add_left (norm_add_le _ _) _).trans
    apply (add_le_add_left (add_le_add_left (norm_add_le _ _) _) _).trans
    simp only [norm_smul,Real.norm_eq_abs,norm_e,mul_one]
    have H := mul_le_mul hAp hZD (norm_nonneg _) (by positivity : 0≤2*W^2)
    nlinarith only [hiW 0,hiW 2,H,hBp,power_mono h1 (show 1≤7 by decide),
      power_mono h1 (show 2≤7 by decide),power_mono h1 (show 4≤7 by decide),power_mono h1 (show 0≤7 by decide)]
  · unfold hessian
    apply (norm_add_le _ _).trans
    apply (add_le_add_left (norm_add_le _ _) _).trans
    apply (add_le_add_left (add_le_add_left (norm_add_le _ _) _) _).trans
    apply (add_le_add_left (add_le_add_left (add_le_add_left (norm_add_le _ _) _) _) _).trans
    apply (add_le_add_left (add_le_add_left (add_le_add_left (add_le_add_left (norm_sub_le _ _) _) _) _) _).trans
    simp only [norm_smul,Real.norm_eq_abs,abs_neg,abs_pow,InnerProductSpace.norm_rankOne,norm_e,mul_one]
    have H₀ := pow_le_pow_left₀ (abs_nonneg _) (hiW 0) 2
    have H₂ := pow_le_pow_left₀ (abs_nonneg _) (hiW 2) 2
    have HAA := mul_le_mul hAAp (mul_le_mul hZD hZD (norm_nonneg _) (by positivity : 0≤2*W^2))
      (mul_nonneg (norm_nonneg _) (norm_nonneg _)) (by positivity : 0≤3*W^3)
    have Hsum : ‖R1 (zDir y p) (e 2)+R1 (e 2) (zDir y p)‖≤4*W^2 := by
      refine (norm_add_le _ _).trans ?_
      simp [InnerProductSpace.norm_rankOne,norm_e] <;> norm_num
      linarith
    have HAB := mul_le_mul hABp Hsum (norm_nonneg _) (by positivity : 0≤2*W^3)
    have HA := mul_le_mul hAp hZH (norm_nonneg _) (by positivity : 0≤2*W^2)
    nlinarith only [H₀,H₂,HAA,HAB,hBBp,HA,power_mono h1 (show 2≤7 by decide),
      power_mono h1 (show 3≤7 by decide),power_mono h1 (show 5≤7 by decide)]
theorem box_score_hessian_bound {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ∃ C≥1, ∀ p∈box a b, ∀ y,
      ‖score y p‖≤40*(C*tailMoment C 1 y)^7 ∧
      ‖hessian y p‖≤40*(C*tailMoment C 1 y)^7 := by
  obtain ⟨C,hC,H⟩ := box_primitive_bound ha hb
  refine ⟨C,by linarith,?_⟩
  intro p hp y
  let W := C*tailMoment C 1 y
  obtain ⟨h1,hpW,hiW,hlogW,hsW,hEW⟩ := H p hp y
  have hc : 0<p 2 := ha.trans_le (hp 2).1
  have hcW : p 2≤W := (le_abs_self _).trans (hpW 2)
  obtain ⟨hA,hB,hAA,hAB,hBB⟩ := scalar_core_bound hc h1 hcW hsW hEW
  obtain ⟨hZD,hZH⟩ := geometric_bounds (by linarith : 1≤W) hpW hiW hlogW
  exact norm_bounds (by linarith : 1≤W) hiW hZD hZH hA hB hAA hAB hBB

end Asymptotics.ExpWeibull
end
