module

public import Asymptotics.Families.PGWLocalTail

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory RealInnerProductSpace Real
open scoped InnerProductSpace

namespace Asymptotics.PGW
open UnivariateML.PGWEnvelope (softplus logistic)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "R1" => InnerProductSpace.rankOne ℝ

theorem norm_e (i : Fin 3) : ‖e i‖=1 := by simp [e,PiLp.norm_single]

private theorem power_mono {w : ℝ} (hw : 1≤w) {i j : ℕ} (hij : i≤j) :
    w^i≤w^j := pow_le_pow_right₀ hw hij

theorem box_primitive_bound {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ∃ C≥1, ∀ p∈box a b, ∀ y,
      let W := C*tailMoment C 1 y
      1≤W ∧ (∀ i:Fin 3, |p i|≤W) ∧ (∀ i:Fin 3, |(p i)⁻¹|≤W) ∧
      |y-log (p 1)|≤W ∧ softplus (z y p)≤W ∧ exp (p 2*softplus (z y p))≤W := by
  let D := |log a|+|log b|
  let C := 2+b+b*b+a⁻¹+D+b*D+exp (b*(log 2+b*D))+log 2
  have hC : 1≤C := by
    have hl := log_nonneg (by norm_num : (1:ℝ)≤2)
    unfold C D
    linarith [show 0≤b*b by positivity,inv_nonneg.mpr ha.le,abs_nonneg (log a),abs_nonneg (log b),
      show 0≤b*(|log a|+|log b|) by positivity,exp_pos (b*(log 2+b*(|log a|+|log b|)))]
  have hbC : b≤C := by unfold C D; linarith [sq_nonneg b,inv_nonneg.mpr ha.le,abs_nonneg (log a),abs_nonneg (log b),show 0≤b*(|log a|+|log b|) by positivity,exp_pos (b*(log 2+b*(|log a|+|log b|))),log_nonneg (by norm_num : (1:ℝ)≤2)]
  have hbbC : b*b≤C := by unfold C D; linarith [inv_nonneg.mpr ha.le,abs_nonneg (log a),abs_nonneg (log b),show 0≤b*(|log a|+|log b|) by positivity,exp_pos (b*(log 2+b*(|log a|+|log b|))),log_nonneg (by norm_num : (1:ℝ)≤2)]
  have haiC : a⁻¹≤C := by unfold C D; linarith [sq_nonneg b,abs_nonneg (log a),abs_nonneg (log b),show 0≤b*(|log a|+|log b|) by positivity,exp_pos (b*(log 2+b*(|log a|+|log b|))),log_nonneg (by norm_num : (1:ℝ)≤2)]
  have hDC : D≤C := by unfold C; linarith [sq_nonneg b,inv_nonneg.mpr ha.le,show 0≤b*D by unfold D; positivity,exp_pos (b*(log 2+b*D)),log_nonneg (by norm_num : (1:ℝ)≤2)]
  have hSC : log 2+b*D≤C := by unfold C; linarith [sq_nonneg b,inv_nonneg.mpr ha.le,show 0≤D by unfold D; positivity,exp_pos (b*(log 2+b*D))]
  have hEC : exp (b*(log 2+b*D))≤C := by
    unfold C
    linarith [sq_nonneg b,inv_nonneg.mpr ha.le,show 0≤D by unfold D; positivity,show 0≤b*D by unfold D; positivity,log_nonneg (by norm_num : (1:ℝ)≤2)]
  refine ⟨C,hC,?_⟩
  intro p hp y
  let W := C*tailMoment C 1 y
  let s := softplus (z y p)
  let l := logistic (z y p)
  let c := p 2
  let E := exp (c*s)
  have hpD := box_domain ha hp
  have hC0 : 0≤C := hC.trans' zero_le_one
  have hE0 : 1≤exp (C*max y 0) := one_le_exp_iff.mpr (mul_nonneg hC0 (le_max_right _ _))
  have hW : C*(1+|y|)≤W := by
    unfold W tailMoment
    rw [pow_one,← mul_assoc]
    exact le_mul_of_one_le_right (by positivity) hE0
  have hCW : C≤W := (by nlinarith [abs_nonneg y] : C≤C*(1+|y|)).trans hW
  have h1 : 1≤W := hC.trans hCW
  have hW0 : 0≤W := zero_le_one.trans h1
  have hpW (i : Fin 3) : |p i|≤W := by
    rw [abs_of_pos (ha.trans_le (hp i).1)]
    exact (hp i).2.trans (hbC.trans hCW)
  have hiW (i : Fin 3) : |(p i)⁻¹|≤W := by
    rw [abs_of_pos (inv_pos.mpr (ha.trans_le (hp i).1))]
    exact ((inv_le_inv₀ (ha.trans_le (hp i).1) ha).mpr (hp i).1).trans (haiC.trans hCW)
  have hlogW : |y-log (p 1)|≤W := by
    apply (abs_sub _ _).trans
    have H := (box_log_bound ha hp).trans hDC
    exact (by nlinarith [abs_nonneg y,mul_nonneg (sub_nonneg.mpr hC) (abs_nonneg y)] :
      |y|+|log (p 1)|≤C*(1+|y|)).trans hW
  have hs0 : 0≤s := softplus_nonneg _
  have hsW : s≤W := by
    have hZ := box_z_upper ha hp y
    have hS := (softplus_upper (z y p)).trans
      (add_le_add_right (max_le hZ (by positivity)) (log 2))
    have hmax : max y 0≤|y| := max_le (le_abs_self _) (abs_nonneg _)
    have H : log 2+b*(max y 0+D)≤C*(1+|y|) := by
      nlinarith only [hSC,hbC,mul_le_mul_of_nonneg_left hmax hb.le,
        mul_le_mul_of_nonneg_right hbC (abs_nonneg y)]
    have hS' : s≤log 2+b*(max y 0+D) := by dsimp [D] at *; linarith
    exact hS'.trans (H.trans hW)
  have hl0 : 0≤l := (logistic_bounds _).1
  have hl1 : l≤1 := (logistic_bounds _).2
  have hc0 : 0<c := hpD.2.2
  have hcW : c≤W := (le_abs_self _).trans (hpW 2)
  have hE1 : 1≤E := one_le_exp_iff.mpr (mul_nonneg hc0.le hs0)
  have hEW : E≤W := by
    have hZ := box_z_upper ha hp y
    have hS := (softplus_upper (z y p)).trans
      (add_le_add_right (max_le hZ (by positivity)) (log 2))
    have H : c*s≤b*(log 2+b*D)+C*max y 0 := by
      have H₁ := mul_le_mul_of_nonneg_left hS hc0.le
      have H₂ := mul_le_mul_of_nonneg_right (hp 2).2
        (show 0≤log 2+b*(max y 0+D) by positivity)
      nlinarith only [H₁,H₂,mul_le_mul_of_nonneg_right hbbC (le_max_right y 0)]
    unfold E W tailMoment
    rw [pow_one]
    calc
      exp (c*s)≤exp (b*(log 2+b*D)+C*max y 0) := exp_le_exp.mpr H
      _ ≤ C*exp (C*max y 0) := by rw [exp_add]; exact mul_le_mul_of_nonneg_right hEC (exp_pos _).le
      _ ≤ C*((1+|y|)*exp (C*max y 0)) := by
        apply mul_le_mul_of_nonneg_left _ hC0
        exact le_mul_of_one_le_left (exp_pos _).le (by linarith [abs_nonneg y])
  exact ⟨h1,hpW,hiW,hlogW,hsW,hEW⟩

private theorem scalar_core_bound {c t W : ℝ} (hc : 0<c) (h1 : 1≤W)
    (hcW : c≤W) (hsW : softplus t≤W) (hEW : exp (c*softplus t)≤W) :
    |A c t|≤2*W^2 ∧ |B c t|≤W^2 ∧ |AA c t|≤3*W^3 ∧
      |AB c t|≤2*W^3 ∧ |BB c t|≤W^3 := by
  let s := softplus t
  let l := logistic t
  let E := exp (c*s)
  have hs0 : 0≤s := softplus_nonneg _
  have hl0 : 0≤l := (logistic_bounds _).1
  have hl1 : l≤1 := (logistic_bounds _).2
  have hE1 : 1≤E := one_le_exp_iff.mpr (mul_nonneg hc.le hs0)
  have hW0 : 0≤W := zero_le_one.trans h1
  have h1l : |1-l|≤1 := by rw [abs_of_nonneg (sub_nonneg.mpr hl1)]; linarith
  have h1E : |1-E|≤W := by rw [abs_of_nonpos (sub_nonpos.mpr hE1)]; linarith
  have hla : |l|≤1 := by rwa [abs_of_nonneg hl0]
  have hca : |c|≤W := by rwa [abs_of_pos hc]
  have hsa : |s|≤W := by rwa [abs_of_nonneg hs0]
  have hEa : |E|≤W := by rwa [abs_of_nonneg (zero_le_one.trans hE1)]
  have hAp : |A c t|≤2*W^2 := by
    unfold A
    change |1-l+c*l*(1-E)|≤_
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_mul]
    have H := mul_le_mul (mul_le_mul hca hla (abs_nonneg _) hW0) h1E (abs_nonneg _) (by positivity : 0≤W*1)
    nlinarith only [h1l,H,power_mono h1 (show 0≤2 by decide)]
  have hBp : |B c t|≤W^2 := by
    unfold B
    change |s*(1-E)|≤_
    rw [abs_mul,pow_two]
    exact mul_le_mul hsa h1E (abs_nonneg _) hW0
  have hAAp : |AA c t|≤3*W^3 := by
    unfold AA
    change |-l*(1-l)+c*l*(1-l)*(1-E)-c^2*l^2*E|≤_
    apply (abs_sub _ _).trans
    apply (add_le_add_left (abs_add_le _ _) _).trans
    simp only [abs_mul,abs_neg,abs_pow]
    have H₁ := mul_le_mul hla h1l (abs_nonneg _) (by norm_num : (0:ℝ)≤1)
    have H₂ := mul_le_mul (mul_le_mul (mul_le_mul hca hla (abs_nonneg _) hW0)
      h1l (abs_nonneg _) (by positivity : 0≤W*1)) h1E (abs_nonneg _) (by positivity : 0≤W*1*1)
    have H₃ := mul_le_mul (mul_le_mul (pow_le_pow_left₀ (abs_nonneg c) hca 2)
      (pow_le_pow_left₀ (abs_nonneg l) hla 2) (sq_nonneg _) (sq_nonneg _)) hEa (abs_nonneg _) (by positivity : 0≤W^2*1^2)
    nlinarith only [H₁,H₂,H₃,power_mono h1 (show 0≤3 by decide),power_mono h1 (show 2≤3 by decide)]
  have hABp : |AB c t|≤2*W^3 := by
    unfold AB
    change |l*(1-E)-c*l*s*E|≤_
    apply (abs_sub _ _).trans
    simp only [abs_mul]
    have H₁ := mul_le_mul hla h1E (abs_nonneg _) (by norm_num : (0:ℝ)≤1)
    have H₂ := mul_le_mul (mul_le_mul (mul_le_mul hca hla (abs_nonneg _) hW0)
      hsa (abs_nonneg _) (by positivity : 0≤W*1)) hEa (abs_nonneg _) (by positivity : 0≤W*1*W)
    nlinarith only [H₁,H₂,power_mono h1 (show 1≤3 by decide)]
  have hBBp : |BB c t|≤W^3 := by
    unfold BB
    change |-(s^2)*E|≤_
    simp only [abs_mul,abs_neg,abs_pow]
    have H := mul_le_mul (pow_le_pow_left₀ (abs_nonneg s) hsa 2) hEa (abs_nonneg _) (sq_nonneg _)
    nlinarith only [H]
  exact ⟨hAp,hBp,hAAp,hABp,hBBp⟩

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
  refine ⟨C,hC,?_⟩
  intro p hp y
  let W := C*tailMoment C 1 y
  obtain ⟨h1,hpW,hiW,hlogW,hsW,hEW⟩ := H p hp y
  have hc : 0<p 2 := ha.trans_le (hp 2).1
  have hcW : p 2≤W := (le_abs_self _).trans (hpW 2)
  obtain ⟨hA,hB,hAA,hAB,hBB⟩ := scalar_core_bound hc h1 hcW hsW hEW
  obtain ⟨hZD,hZH⟩ := geometric_bounds h1 hpW hiW hlogW
  exact norm_bounds h1 hiW hZD hZH hA hB hAA hAB hBB

end Asymptotics.PGW
end
