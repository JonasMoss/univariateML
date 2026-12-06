module

public import Asymptotics.Families.SlashConfine
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.LinearMap
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-! # Physical location-scale derivatives of the slash family -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.SlashRegular

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 2) : ℝ :=
  let u := z x p
  let s := p 1
  ![-deriv g u/s,(-1-u*deriv g u)/s] i

noncomputable def gradient (x : ℝ) (p : V) : V :=
  WithLp.toLp 2 (fun i ↦ scoreCoord x p i)

noncomputable def hessEntry (x : ℝ) (p : V) (i j : Fin 2) : ℝ :=
  let u := z x p
  let s := p 1
  let a := deriv g u
  let b := deriv (deriv g) u
  ![![b/s^2,(a+u*b)/s^2],
    ![(a+u*b)/s^2,(1+2*u*a+u^2*b)/s^2]] i j

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := op (hessEntry x p)

theorem z_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (z x) (-(p 1)⁻¹ • pr 0 - (z x p / p 1) • pr 1) p := by
  have h := ((pr 0).hasFDerivAt (x := p)).const_sub x
  have hi := (hasDerivAt_inv (show 0 < p 1 from hp).ne').comp_hasFDerivAt p
    ((pr 1).hasFDerivAt (x := p))
  convert h.mul hi using 1
  · funext q
    simp [z,div_eq_mul_inv]
  · ext v
    simp [z,smul_apply,sub_apply,neg_apply]
    field_simp [(show 0 < p 1 from hp).ne']
    ring

theorem log_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  have hs : 0 < p 1 := hp
  have h := ((pr 1).hasFDerivAt (x := p)).log hs.ne' |>.neg
  have hg := ((g_analytic (z x p)).differentiableAt.hasDerivAt).comp_hasFDerivAt p (z_deriv x hp)
  refine (h.add hg).congr_fderiv ?_
  ext v
  simp [gradient,scoreCoord,PiLp.inner_apply,Fin.sum_univ_two,Real.inner_apply,
    smul_apply,sub_apply,add_apply,neg_apply]
  field_simp [hs.ne']
  ring

theorem hess_apply (x : ℝ) (p v : V) (i : Fin 2) :
    hessian x p v i = ∑ j : Fin 2, hessEntry x p i j*v j := by
  rw [show hessian x p v i = ((hessEntry x p)*ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  rfl

theorem scoreCoord_deriv (x : ℝ) {p : V} (hp : p ∈ domain) (i : Fin 2) :
    HasFDerivAt (fun q ↦ scoreCoord x q i)
      (∑ j : Fin 2, hessEntry x p i j • pr j) p := by
  have hs : 0 < p 1 := hp
  have hz := z_deriv x hp
  have hd := ((g_analytic (z x p)).deriv.differentiableAt.hasDerivAt).comp_hasFDerivAt p hz
  have hi := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt (x := p))
  fin_cases i
  · have h := hd.neg.mul hi
    change HasFDerivAt (fun q : V ↦ -deriv g (z x q)/q 1) _ p
    convert h using 1
    · funext q; simp [div_eq_mul_inv]
    · ext v
      simp [hessEntry,Fin.sum_univ_two, smul_apply,sub_apply,add_apply,neg_apply]
      field_simp [hs.ne']
      ring
  · have h := (((hz.mul hd).const_sub (-1:ℝ))).mul hi
    change HasFDerivAt (fun q : V ↦ (-1-z x q*deriv g (z x q))/q 1) _ p
    convert h using 1
    · funext q; simp [div_eq_mul_inv]
    · ext v
      simp [hessEntry,Fin.sum_univ_two,smul_apply,sub_apply,add_apply,neg_apply]
      field_simp [hs.ne']
      ring

theorem gradient_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  apply HasFDerivAt.hasFDerivWithinAt
  refine (scoreCoord_deriv x hp i).congr_fderiv ?_
  ext v
  simp [hess_apply,ContinuousLinearMap.comp_apply,ContinuousLinearMap.sum_apply,smul_apply]

theorem scoreCoord_continuous (p : V) (i : Fin 2) :
    Continuous (fun x ↦ scoreCoord x p i) := by
  have hz : Continuous (fun x ↦ z x p) := (continuous_id.sub continuous_const).div_const _
  have hd := g_deriv_continuous.comp hz
  fin_cases i
  · exact hd.neg.div_const _
  · exact (continuous_const.sub (hz.mul hd)).div_const _

theorem gradient_measurable (p : V) : Measurable (fun x ↦ gradient x p) :=
  ((PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    (continuous_pi fun i ↦ scoreCoord_continuous p i)).measurable

theorem hessEntry_continuous (p : V) (i j : Fin 2) :
    Continuous (fun x ↦ hessEntry x p i j) := by
  have hz : Continuous (fun x ↦ z x p) := (continuous_id.sub continuous_const).div_const _
  have ha := g_deriv_continuous.comp hz
  have hb := g_second_continuous.comp hz
  fin_cases i <;> fin_cases j <;> simp only [hessEntry,Matrix.cons_val_zero,Matrix.cons_val_one,
    Matrix.head_cons,Matrix.tail_cons] <;> fun_prop

theorem hessian_measurable (p : V) : Measurable (fun x ↦ hessian x p) :=
  ((op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)).toAlgEquiv.toLinearEquiv.toLinearMap.continuous_of_finiteDimensional.comp
    (continuous_pi fun i ↦ continuous_pi fun j ↦ hessEntry_continuous p i j)).measurable

theorem hessEntry_parameter_continuous (x : ℝ) {p : V} (hp : p ∈ domain) (i j : Fin 2) :
    ContinuousAt (fun q ↦ hessEntry x q i j) p := by
  have hz : ContinuousAt (z x) p := (z_deriv x hp).continuousAt
  have ha : ContinuousAt (fun q ↦ deriv g (z x q)) p := g_deriv_continuous.continuousAt.comp' hz
  have hb : ContinuousAt (fun q ↦ deriv (deriv g) (z x q)) p := g_second_continuous.continuousAt.comp' hz
  have hc (i : Fin 2) : ContinuousAt (fun q : V ↦ q i) p := (PiLp.continuous_apply 2 _ i).continuousAt
  have h1 : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
  have h2 : (p 1)^2 ≠ 0 := pow_ne_zero _ h1
  fin_cases i <;> fin_cases j <;> simp only [hessEntry,Matrix.cons_val_zero,Matrix.cons_val_one,
    Matrix.head_cons,Matrix.tail_cons] <;> fun_prop

theorem hessian_continuousAt (x : ℝ) {p : V} (hp : p ∈ domain) :
    ContinuousAt (hessian x) p := by
  exact (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)).toAlgEquiv.toLinearEquiv.toLinearMap.continuous_of_finiteDimensional.continuousAt.comp'
    (continuousAt_pi.mpr fun i ↦ continuousAt_pi.mpr fun j ↦ hessEntry_parameter_continuous x hp i j)

theorem norm_hessian_le (x : ℝ) (p : V) {B : ℝ} (hB : 0 ≤ B)
    (hb : ∀ i j, |hessEntry x p i j| ≤ B) : ‖hessian x p‖ ≤ 2*B := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hi (i : Fin 2) : ‖hessian x p v i‖ ≤ 2*B*‖v‖ := by
    rw [hess_apply,Real.norm_eq_abs]
    calc
      _ ≤ ∑ j : Fin 2, |hessEntry x p i j*v j| := Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ j : Fin 2, B*‖v‖ := by
        apply Finset.sum_le_sum
        intro j _
        rw [abs_mul]
        exact mul_le_mul (hb i j) (PiLp.norm_apply_le v j) (abs_nonneg _) hB
      _ = _ := by simp; ring
  -- A sharper entry calculation gives the factor two by Cauchy-Schwarz.
  -- We use a three-factor estimate on the Euclidean operator instead below.
  have hsum : ‖hessian x p v‖^2 = ∑ i : Fin 2, ‖(hessian x p v) i‖^2 :=
    EuclideanSpace.norm_sq_eq _
  have hrow (i : Fin 2) : ‖hessian x p v i‖^2 ≤ 2*B^2*‖v‖^2 := by
    rw [hess_apply,Fin.sum_univ_two,Real.norm_eq_abs,sq_abs]
    have h0 := hb i 0
    have h1 := hb i 1
    have hv : ‖v‖^2 = ‖v 0‖^2+‖v 1‖^2 := by rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
    have h00 : (hessEntry x p i 0*v 0)^2 ≤ B^2*(v 0)^2 := by
      rw [mul_pow]
      apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
      simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h0 2
    have h11 : (hessEntry x p i 1*v 1)^2 ≤ B^2*(v 1)^2 := by
      rw [mul_pow]
      apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
      simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h1 2
    rw [Real.norm_eq_abs,Real.norm_eq_abs,sq_abs,sq_abs] at hv
    rw [hv]
    nlinarith only [h00,h11,sq_nonneg (hessEntry x p i 0*v 0-hessEntry x p i 1*v 1)]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [hsum,Fin.sum_univ_two]
  nlinarith only [hrow 0,hrow 1]

theorem compact_derivative_envelopes {K : Set V} (hK : IsCompact K) (hKD : K ⊆ domain) :
    ∃ B > (0:ℝ), ∀ x q, q ∈ K → ‖hessian x q‖ ≤ B ∧ ‖gradient x q‖^2 ≤ B := by
  obtain ⟨C,hC,hbound⟩ := derivative_bounds
  have hd : ∃ d > (0:ℝ), ∀ q ∈ K, d ≤ q 1 := by
    by_cases h : K.Nonempty
    · obtain ⟨q,hq,hmin⟩ := hK.exists_isMinOn h
        (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn
      exact ⟨q 1,hKD hq,fun r hr ↦ hmin hr⟩
    · exact ⟨1,one_pos,fun q hq ↦ False.elim (h ⟨q,hq⟩)⟩
  obtain ⟨d,hd,hdq⟩ := hd
  let B := 2*(1+3*C)/d^2+2*((1+C)/d)^2
  refine ⟨B,by dsimp [B]; positivity,fun x q hq ↦ ?_⟩
  have hs : 0 < q 1 := hKD hq
  obtain ⟨ha,hza,hb,hzb,hzzb⟩ := hbound (z x q)
  have hdiv {r : ℝ} (hr : |r| ≤ 1+3*C) : |r/q 1^2| ≤ (1+3*C)/d^2 := by
    rw [abs_div,abs_of_pos (sq_pos_of_pos hs)]
    exact (div_le_div_of_nonneg_right hr (sq_nonneg _)).trans
      (div_le_div_of_nonneg_left (by linarith) (sq_pos_of_pos hd)
        (pow_le_pow_left₀ hd.le (hdq q hq) 2))
  have hentries (i j : Fin 2) : |hessEntry x q i j| ≤ (1+3*C)/d^2 := by
    fin_cases i <;> fin_cases j <;> apply hdiv
    · linarith
    · exact (abs_add_le _ _).trans (by linarith)
    · exact (abs_add_le _ _).trans (by linarith)
    · have h : |1+2*z x q*deriv g (z x q)| ≤ 1+2*C := by
        refine (abs_add_le _ _).trans ?_
        rw [abs_one,show 2*z x q*deriv g (z x q)=2*(z x q*deriv g (z x q)) by ring,
          abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤2)]
        linarith
      exact (abs_add_le _ _).trans (by linarith)
  have hscore (i : Fin 2) : |scoreCoord x q i| ≤ (1+C)/d := by
    have H {r : ℝ} (hr : |r| ≤ 1+C) : |r/q 1| ≤ (1+C)/d := by
      rw [abs_div,abs_of_pos hs]
      exact (div_le_div_of_nonneg_right hr hs.le).trans
        (div_le_div_of_nonneg_left (by linarith) hd (hdq q hq))
    fin_cases i <;> apply H
    · rw [abs_neg]; linarith
    · exact (abs_sub _ _).trans (by rw [abs_neg,abs_one]; linarith)
  constructor
  · exact (norm_hessian_le x q (by positivity) hentries).trans (by dsimp [B]; rw [show 2*((1+3*C)/d^2)=2*(1+3*C)/d^2 by ring]; exact le_add_of_nonneg_right (by positivity))
  · rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
    simp only [gradient,Real.norm_eq_abs]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) (hscore 0) 2
    have h1 := pow_le_pow_left₀ (abs_nonneg _) (hscore 1) 2
    dsimp [B]
    nlinarith only [h0,h1,show 0 ≤ 2*(1+3*C)/d^2 by positivity]

end Asymptotics.SlashRegular
