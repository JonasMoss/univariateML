module

public import Asymptotics.Families.SkewNormalInteriorConfine
import all Asymptotics.Families.StudentCommon
import all Asymptotics.Families.StudentRegular
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewNormalInterior

open Singular.SkewNormal (directDomain density density_pos density_integral directDomain_open
  directLogDensity directLogDensity_formula directLogDensity_upper directLogDensity_measurable
  directLogDensity_continuousOn logConstant millsRatio millsRatio_hasDerivAt
  millsRatio_linear_bound logCDF_abs_bound)
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos cdf_pos cdf_zero
  cdf_lt_one cdf_strictMono cdf_continuous cdf_hasDerivAt cdf_atBot cdf_atTop mills)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

noncomputable def z (x : ℝ) (p : V) : ℝ := (x-p 0)/p 1
noncomputable def u (x : ℝ) (p : V) : ℝ := p 2*z x p
noncomputable def millsD (v : ℝ) : ℝ := -v*millsRatio v-(millsRatio v)^2

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 3) : ℝ :=
  let a := p 2
  let s := p 1
  let y := z x p
  let m := millsRatio (u x p)
  ![(y-a*m)/s,(-1+y^2-a*y*m)/s,y*m] i

noncomputable def gradient (x : ℝ) (p : V) : V :=
  WithLp.toLp 2 (fun i ↦ scoreCoord x p i)

noncomputable def hessEntry (x : ℝ) (p : V) (i j : Fin 3) : ℝ :=
  let a := p 2
  let s := p 1
  let y := z x p
  let m := millsRatio (u x p)
  let d := millsD (u x p)
  ![![(-1+a^2*d)/s^2,(-2*y+a*m+a^2*y*d)/s^2,-(m+a*y*d)/s],
    ![(-2*y+a*m+a^2*y*d)/s^2,(1-3*y^2+2*a*y*m+a^2*y^2*d)/s^2,-(y*m+a*y^2*d)/s],
    ![-(m+a*y*d)/s,-(y*m+a*y^2*d)/s,y^2*d]] i j

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := op (hessEntry x p)

theorem z_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) :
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

theorem u_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    HasFDerivAt (u x)
      (z x p • pr 2 + p 2 • (-(p 1)⁻¹ • pr 0 - (z x p / p 1) • pr 1)) p := by
  exact ((pr 2).hasFDerivAt (x := p)).mul (z_deriv x hp) |>.congr_fderiv (by
    ext v; simp [smul_apply]; ring)

theorem log_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    HasFDerivAt (directLogDensity x) (innerSL ℝ (gradient x p)) p := by
  have hs : 0 < p 1 := hp
  have h := (((pr 1).hasFDerivAt (x := p)).log hs.ne').const_sub logConstant
  have hm := ((cdf_hasDerivAt (u x p)).log (cdf_pos _).ne').comp_hasFDerivAt p (u_deriv x hp)
  have h' := (h.sub ((z_deriv x hp).pow 2 |>.const_mul (1/2:ℝ))).add hm
  have hrel : (fun q : V ↦ logConstant-log (q 1)-(z x q)^2*(1/2)+log (Φ (u x q))) =ᶠ[𝓝 p] directLogDensity x := by
    filter_upwards [directDomain_open.mem_nhds hp] with q hq
    rw [directLogDensity_formula x hq]
    unfold u z
    ring
  apply (h'.congr_of_eventuallyEq (by
    filter_upwards [hrel] with q hq
    simp only [Function.comp_apply,Pi.add_apply,Pi.sub_apply,PiLp.proj_apply] 
    rw [← hq]
    ring)).congr_fderiv
  ext v
  simp [gradient,scoreCoord,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,smul_apply,sub_apply,add_apply,neg_apply,millsRatio]
  field_simp [hs.ne',(cdf_pos (u x p)).ne']
  ring

private theorem hess_apply (x : ℝ) (p v : V) (i : Fin 3) :
    hessian x p v i = ∑ j : Fin 3, hessEntry x p i j*v j := by
  rw [show hessian x p v i = ((hessEntry x p)*ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  rfl

theorem scoreCoord_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) (i : Fin 3) :
    HasFDerivAt (fun q ↦ scoreCoord x q i)
      (∑ j : Fin 3, hessEntry x p i j • pr j) p := by
  have hs : 0 < p 1 := hp
  have hz := z_deriv x hp
  have ha := (pr 2).hasFDerivAt (x := p)
  have hi := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt (x := p))
  have hm := (millsRatio_hasDerivAt (u x p)).comp_hasFDerivAt p (u_deriv x hp)
  fin_cases i
  · have h := (hz.sub (ha.mul hm)).mul hi
    convert h using 1
    · funext q
      simp [scoreCoord,div_eq_mul_inv]
    · ext v
      simp [hessEntry,Fin.sum_univ_three,smul_apply,sub_apply,add_apply,neg_apply,millsD,u]
      field_simp [hs.ne']
      ring
  · have h := (((hz.pow 2).const_add (-1)).sub ((ha.mul hz).mul hm)).mul hi
    convert h using 1
    · funext q
      simp [scoreCoord,div_eq_mul_inv]
    · ext v
      simp [hessEntry,Fin.sum_univ_three,smul_apply,sub_apply,add_apply,neg_apply,millsD,u]
      field_simp [hs.ne']
      ring
  · have h := hz.mul hm
    convert h using 1
    · funext q
      rfl
    · ext v
      simp [hessEntry,Fin.sum_univ_three,smul_apply,sub_apply,add_apply,neg_apply,millsD,u]
      field_simp [hs.ne']
      ring

theorem gradient_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  apply HasFDerivAt.hasFDerivWithinAt
  apply (scoreCoord_deriv x hp i).congr_fderiv
  ext v
  simp [hess_apply,smul_apply]


theorem mills_continuous : Continuous millsRatio :=
  continuous_iff_continuousAt.mpr fun y ↦ (millsRatio_hasDerivAt y).continuousAt

theorem millsD_continuous : Continuous millsD :=
  (continuous_id.neg.mul mills_continuous).sub (mills_continuous.pow 2)

theorem scoreCoord_continuous (p : V) (i : Fin 3) :
    Continuous (fun x ↦ scoreCoord x p i) := by
  have hz : Continuous (fun x ↦ z x p) := (continuous_id.sub continuous_const).div_const _
  have hu : Continuous (fun x ↦ u x p) := hz.const_mul _
  have hm := mills_continuous.comp hu
  fin_cases i
  · exact (hz.sub (hm.const_mul _)).div_const _
  · exact ((continuous_const.add (hz.pow 2)).sub ((hz.const_mul _).mul hm)).div_const _
  · exact hz.mul hm

theorem gradient_measurable (p : V) : Measurable (fun x ↦ gradient x p) :=
  ((PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
    (continuous_pi fun i ↦ scoreCoord_continuous p i)).measurable

theorem hessEntry_continuous (p : V) (i j : Fin 3) :
    Continuous (fun x ↦ hessEntry x p i j) := by
  have hz : Continuous (fun x ↦ z x p) := (continuous_id.sub continuous_const).div_const _
  have hu : Continuous (fun x ↦ u x p) := hz.const_mul _
  have hm : Continuous (fun x ↦ millsRatio (u x p)) := mills_continuous.comp hu
  have hd : Continuous (fun x ↦ millsD (u x p)) := millsD_continuous.comp hu
  fin_cases i <;> fin_cases j <;> simp only [hessEntry,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
    Matrix.head_cons,Matrix.tail_cons] <;> fun_prop

theorem hessian_measurable (p : V) : Measurable (fun x ↦ hessian x p) :=
  ((op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)).toAlgEquiv.toLinearEquiv.toLinearMap.continuous_of_finiteDimensional.comp
    (continuous_pi fun i ↦ continuous_pi fun j ↦ hessEntry_continuous p i j)).measurable

theorem hessEntry_parameter_continuous (x : ℝ) {p : V} (hp : p ∈ directDomain) (i j : Fin 3) :
    ContinuousAt (fun q ↦ hessEntry x q i j) p := by
  have hz : ContinuousAt (z x) p := (z_deriv x hp).continuousAt
  have hu : ContinuousAt (u x) p := (u_deriv x hp).continuousAt
  have hm : ContinuousAt (fun q ↦ millsRatio (u x q)) p := mills_continuous.continuousAt.comp' hu
  have hd : ContinuousAt (fun q ↦ millsD (u x q)) p := millsD_continuous.continuousAt.comp' hu
  have hc (i : Fin 3) : ContinuousAt (fun q : V ↦ q i) p := (PiLp.continuous_apply 2 _ i).continuousAt
  have h1 : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
  have h2 : (p 1)^2 ≠ 0 := pow_ne_zero _ h1
  fin_cases i <;> fin_cases j <;> simp only [hessEntry,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
    Matrix.head_cons,Matrix.tail_cons] <;> fun_prop

theorem hessian_continuousAt (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    ContinuousAt (hessian x) p := by
  exact (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)).toAlgEquiv.toLinearEquiv.toLinearMap.continuous_of_finiteDimensional.continuousAt.comp'
    (continuousAt_pi.mpr fun i ↦ continuousAt_pi.mpr fun j ↦ hessEntry_parameter_continuous x hp i j)

private theorem norm_hessian_le (x : ℝ) (p : V) {B : ℝ} (hB : 0 ≤ B)
    (hb : ∀ i j, |hessEntry x p i j| ≤ B) : ‖hessian x p‖ ≤ 9*B := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hi (i : Fin 3) : ‖(hessian x p v) i‖ ≤ 3*B*‖v‖ := by
    rw [hess_apply,Real.norm_eq_abs]
    calc
      _ ≤ ∑ j : Fin 3, |hessEntry x p i j*v j| := Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ _j : Fin 3, B*‖v‖ := by
        apply Finset.sum_le_sum
        intro j _
        rw [abs_mul]
        exact mul_le_mul (hb i j) (PiLp.norm_apply_le v j) (abs_nonneg _) hB
      _ = _ := by simp; ring
  have hn : ‖hessian x p v‖^2 = ∑ i : Fin 3, ‖(hessian x p v) i‖^2 :=
    EuclideanSpace.norm_sq_eq _
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [hn,Fin.sum_univ_three]
  have h0 := pow_le_pow_left₀ (norm_nonneg _) (hi 0) 2
  have h1 := pow_le_pow_left₀ (norm_nonneg _) (hi 1) 2
  have h2 := pow_le_pow_left₀ (norm_nonneg _) (hi 2) 2
  nlinarith only [h0,h1,h2,sq_nonneg (B*‖v‖)]

/-- A single polynomial bound for primitive residual and Mills terms. -/
theorem primitives_bound {K : Set V} (hK : IsCompact K) (hdom : K ⊆ directDomain) :
    ∃ A ≥ (1:ℝ), ∀ x q, q ∈ K →
      let Y := A*(1+x^2)^2
      |q 2| ≤ Y ∧ |(q 1)⁻¹| ≤ Y ∧ |z x q| ≤ Y ∧
        |millsRatio (u x q)| ≤ Y ∧ |millsD (u x q)| ≤ Y := by
  obtain ⟨R₀,hR₀⟩ := hK.isBounded.exists_norm_le
  let R := |R₀|+1
  have hR : 0 < R := by dsimp [R]; positivity
  have hS : ∃ d > (0:ℝ), ∀ q ∈ K, d ≤ q 1 := by
    by_cases h : K.Nonempty
    · obtain ⟨q,hq,hmin⟩ := hK.exists_isMinOn h (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousOn
      exact ⟨q 1,hdom hq,fun w hw ↦ hmin hw⟩
    · exact ⟨1,one_pos,fun q hq ↦ (h ⟨q,hq⟩).elim⟩
  obtain ⟨d,hd,hdq⟩ := hS
  obtain ⟨C,hC,hCbound⟩ := millsRatio_linear_bound
  let Z := (1+R)/d
  let U := R*Z
  let M := C*(1+U)
  let D := U*M+M^2
  let A := 1+R+d⁻¹+Z+M+D
  have hZ : 0 < Z := by dsimp [Z]; positivity
  have hU : 0 < U := by dsimp [U]; positivity
  have hM : 0 < M := by dsimp [M]; positivity
  have hD : 0 < D := by dsimp [D]; positivity
  have hd' : 0 < d⁻¹ := inv_pos.mpr hd
  have hA : 1 ≤ A := by dsimp [A]; linarith
  refine ⟨A,hA,?_⟩
  intro x q hq
  let W := 1+x^2
  have hW : 1 ≤ W := by dsimp [W]; linarith [sq_nonneg x]
  have hW2 : W ≤ W^2 := by nlinarith
  have hnorm : ‖q‖ ≤ R := by dsimp [R]; linarith [hR₀ q hq,le_abs_self R₀]
  have hq0 := (PiLp.norm_apply_le q 0).trans hnorm
  have hq2 := (PiLp.norm_apply_le q 2).trans hnorm
  rw [Real.norm_eq_abs] at hq0 hq2
  have hq1 : 0 < q 1 := hdom hq
  have hqi : |(q 1)⁻¹| ≤ d⁻¹ := by rw [abs_of_pos (inv_pos.mpr hq1)]; exact (inv_le_inv₀ hq1 hd).2 (hdq q hq)
  have hzx : |z x q| ≤ Z*W := by
    have hx : |x| ≤ W := by dsimp [W]; nlinarith [sq_nonneg (|x|-1),sq_abs x]
    unfold z
    rw [abs_div,abs_of_pos hq1,div_eq_mul_inv]
    have h := mul_le_mul ((abs_sub _ _).trans (add_le_add hx hq0))
      (by simpa [abs_of_pos (inv_pos.mpr hq1)] using hqi) (inv_nonneg.mpr hq1.le) (by linarith : 0 ≤ W+R)
    dsimp [Z]
    have hh : W+R ≤ (1+R)*W := by nlinarith
    have hh' := mul_le_mul_of_nonneg_right hh (inv_nonneg.mpr hd.le)
    rw [div_eq_mul_inv]
    nlinarith only [h,hh']
  have hux : |u x q| ≤ U*W := by
    rw [u,abs_mul]
    dsimp [U]
    have hh := mul_le_mul hq2 hzx (abs_nonneg _) hR.le
    nlinarith only [hh]
  have hmx : |millsRatio (u x q)| ≤ M*W := by
    refine (hCbound _).trans ?_
    dsimp [M]
    have hh : 1+|u x q| ≤ (1+U)*W := by linarith
    simpa [mul_assoc] using mul_le_mul_of_nonneg_left hh hC.le
  have hdx : |millsD (u x q)| ≤ D*W^2 := by
    unfold millsD
    refine (abs_sub _ _).trans ?_
    rw [abs_mul,abs_neg,abs_pow]
    have h₁ := mul_le_mul hux hmx (abs_nonneg _) (by positivity : 0 ≤ U*W)
    have h₂ := pow_le_pow_left₀ (abs_nonneg _) hmx 2
    dsimp [D]
    nlinarith only [h₁,h₂]
  have bound (k : ℝ) (hk : k ≤ A) : k ≤ A*W^2 := hk.trans (le_mul_of_one_le_right (by linarith) (by nlinarith))
  have boundW (k : ℝ) (hk : 0 ≤ k) (hkA : k ≤ A) : k*W ≤ A*W^2 :=
    mul_le_mul hkA hW2 (by linarith) (by linarith)
  change |q 2| ≤ A*W^2 ∧ |(q 1)⁻¹| ≤ A*W^2 ∧ |z x q| ≤ A*W^2 ∧
    |millsRatio (u x q)| ≤ A*W^2 ∧ |millsD (u x q)| ≤ A*W^2
  refine ⟨hq2.trans (bound R (by dsimp [A]; linarith)),
    hqi.trans (bound _ (by dsimp [A]; linarith)),
    hzx.trans (boundW Z hZ.le (by dsimp [A]; linarith)),
    hmx.trans (boundW M hM.le (by dsimp [A]; linarith)),
    hdx.trans (mul_le_mul_of_nonneg_right (by dsimp [A]; linarith) (sq_nonneg _))⟩


theorem entries_bound (x : ℝ) (p : V) {Y : ℝ} (hY : 1 ≤ Y)
    (ha : |p 2| ≤ Y) (he : |(p 1)⁻¹| ≤ Y)
    (hy : |z x p| ≤ Y) (hm : |millsRatio (u x p)| ≤ Y)
    (hd : |millsD (u x p)| ≤ Y) :
    (∀ i, |scoreCoord x p i| ≤ 3*Y^4) ∧
      (∀ i j, |hessEntry x p i j| ≤ 7*Y^7) := by
  let a := p 2
  let e := (p 1)⁻¹
  let y := z x p
  let m := millsRatio (u x p)
  let d := millsD (u x p)
  have hY0 : 0 ≤ Y := zero_le_one.trans hY
  have hP (i j : ℕ) (h : i ≤ j) : Y^i ≤ Y^j := pow_le_pow_right₀ hY h
  have hP1 : 1 ≤ Y^7 := one_le_pow₀ hY
  have hP2 : 1 ≤ Y^4 := one_le_pow₀ hY
  have hs0 : |(y-a*m)*e| ≤ 3*Y^4 := by
    rw [abs_mul]
    have h := (abs_sub y (a*m)).trans (by rw [abs_mul]; gcongr : |y|+|a*m| ≤ Y+Y*Y)
    calc
      _ ≤ (Y+Y*Y)*Y := mul_le_mul h he (abs_nonneg _) (by positivity)
      _ ≤ _ := by nlinarith only [hP 2 4 (by decide),hP 3 4 (by decide),hP2]
  have hs1 : |(-1+y^2-a*y*m)*e| ≤ 3*Y^4 := by
    rw [abs_mul]
    have hh : |-1+y^2-a*y*m| ≤ 1+Y^2+Y^3 := by
      refine (abs_sub _ _).trans ?_
      have h := abs_add_le (-1:ℝ) (y^2)
      rw [abs_neg,abs_one,abs_pow] at h
      rw [abs_mul,abs_mul]
      calc
        _ ≤ 1+|y|^2+|a| * |y| * |m| := by linarith
        _ ≤ 1+Y^2+Y*Y*Y := by gcongr
        _ = _ := by ring
    calc
      _ ≤ (1+Y^2+Y^3)*Y := mul_le_mul hh he (abs_nonneg _) (by positivity)
      _ ≤ _ := by nlinarith only [hP 1 4 (by decide),hP 3 4 (by decide)]
  have hs2 : |y*m| ≤ 3*Y^4 := by
    rw [abs_mul]
    exact (mul_le_mul hy hm (abs_nonneg _) hY0).trans (by nlinarith only [hP 2 4 (by decide),hP2])
  have h00 : |(-1+a^2*d)*e^2| ≤ 7*Y^7 := by
    rw [abs_mul,abs_pow]
    have h := abs_add_le (-1:ℝ) (a^2*d)
    rw [abs_neg,abs_one,abs_mul,abs_pow] at h
    have h' : |-1+a^2*d| ≤ 1+Y^2*Y := h.trans (by gcongr)
    calc
      _ ≤ (1+Y^2*Y)*Y^2 := by gcongr
      _ ≤ _ := by nlinarith only [hP 2 7 (by decide),hP 5 7 (by decide),hP1]
  have h01 : |(-2*y+a*m+a^2*y*d)*e^2| ≤ 7*Y^7 := by
    rw [abs_mul,abs_pow]
    have h : |-2*y+a*m+a^2*y*d| ≤ 2*Y+Y^2+Y^4 := by
      refine (abs_add_le _ _).trans ?_
      have hh := abs_add_le (-2*y) (a*m)
      simp only [abs_mul,abs_neg,abs_of_nonneg (by norm_num : (0:ℝ)≤2),abs_pow] at hh ⊢
      calc
        _ ≤ 2* |y|+|a| * |m|+|a|^2* |y| * |d| := by linarith
        _ ≤ 2*Y+Y*Y+Y^2*Y*Y := by gcongr
        _ = _ := by ring
    calc
      _ ≤ (2*Y+Y^2+Y^4)*Y^2 := by gcongr
      _ ≤ _ := by nlinarith only [hP 3 7 (by decide),hP 4 7 (by decide),hP 6 7 (by decide),hP1]
  have h02 : |(-(m+a*y*d))*e| ≤ 7*Y^7 := by
    rw [abs_mul,abs_neg]
    have h : |m+a*y*d| ≤ Y+Y^3 := by
      refine (abs_add_le _ _).trans ?_
      rw [abs_mul,abs_mul]
      calc
        _ ≤ Y+Y*Y*Y := by gcongr
        _ = _ := by ring
    calc
      _ ≤ (Y+Y^3)*Y := by gcongr
      _ ≤ _ := by nlinarith only [hP 2 7 (by decide),hP 4 7 (by decide),hP1]
  have h11 : |(1-3*y^2+2*a*y*m+a^2*y^2*d)*e^2| ≤ 7*Y^7 := by
    rw [abs_mul,abs_pow]
    have h : |1-3*y^2+2*a*y*m+a^2*y^2*d| ≤ 1+3*Y^2+2*Y^3+Y^5 := by
      refine (abs_add_le _ _).trans ?_
      have h' := abs_add_le (1-3*y^2) (2*a*y*m)
      have h'' := abs_sub (1:ℝ) (3*y^2)
      simp only [abs_mul,abs_pow,abs_one,abs_of_nonneg (by norm_num : (0:ℝ)≤2),
        abs_of_nonneg (by norm_num : (0:ℝ)≤3)] at h' h'' ⊢
      calc
        _ ≤ 1+3* |y|^2+2* |a| * |y| * |m|+|a|^2* |y|^2* |d| := by linarith
        _ ≤ 1+3*Y^2+2*Y*Y*Y+Y^2*Y^2*Y := by gcongr
        _ = _ := by ring
    calc
      _ ≤ (1+3*Y^2+2*Y^3+Y^5)*Y^2 := by gcongr
      _ ≤ _ := by nlinarith only [hP 2 7 (by decide),hP 4 7 (by decide),hP 5 7 (by decide)]
  have h12 : |(-(y*m+a*y^2*d))*e| ≤ 7*Y^7 := by
    rw [abs_mul,abs_neg]
    have h : |y*m+a*y^2*d| ≤ Y^2+Y^4 := by
      refine (abs_add_le _ _).trans ?_
      rw [abs_mul,abs_mul,abs_mul,abs_pow]
      calc
        _ ≤ Y*Y+Y*Y^2*Y := by gcongr
        _ = _ := by ring
    calc
      _ ≤ (Y^2+Y^4)*Y := by gcongr
      _ ≤ _ := by nlinarith only [hP 3 7 (by decide),hP 5 7 (by decide),hP1]
  have h22 : |y^2*d| ≤ 7*Y^7 := by
    rw [abs_mul,abs_pow]
    calc
      _ ≤ Y^2*Y := by gcongr
      _ ≤ _ := by nlinarith only [hP 3 7 (by decide),hP1]
  constructor
  · intro i
    fin_cases i
    · simpa [scoreCoord,div_eq_mul_inv,a,e,y,m] using hs0
    · simpa [scoreCoord,div_eq_mul_inv,a,e,y,m] using hs1
    · exact hs2
  · intro i j
    fin_cases i <;> fin_cases j <;>
      first | (simpa [hessEntry,div_eq_mul_inv,inv_pow,a,e,y,m,d] using h00) |
        (simpa [hessEntry,div_eq_mul_inv,inv_pow,a,e,y,m,d] using h01) |
        (simpa [hessEntry,div_eq_mul_inv,a,e,y,m,d] using h02) |
        (simpa [hessEntry,div_eq_mul_inv,inv_pow,a,e,y,m,d] using h11) |
        (simpa [hessEntry,div_eq_mul_inv,a,e,y,m,d] using h12) | exact h22

theorem polynomial_bound (x : ℝ) : (1+x^2)^16 ≤ 65536*(1+x^32) := by
  by_cases hx : x^2 ≤ 1
  · have h := pow_le_pow_left₀ (by positivity : 0 ≤ 1+x^2) (show 1+x^2 ≤ 2 by linarith) 16
    norm_num at h
    nlinarith only [h,show 0 ≤ x^32 by positivity]
  · have h := pow_le_pow_left₀ (by positivity : 0 ≤ 1+x^2) (show 1+x^2 ≤ 2*x^2 by linarith) 16
    rw [mul_pow,← pow_mul] at h
    norm_num at h
    linarith only [h]

theorem compact_derivative_envelopes {K : Set V} (hK : IsCompact K) (hdom : K ⊆ directDomain) :
    ∃ C > (0:ℝ), ∀ x q, q ∈ K →
      ‖hessian x q‖ ≤ C*(1+x^32) ∧ ‖gradient x q‖^2 ≤ C*(1+x^32) := by
  obtain ⟨A,hA,hB⟩ := primitives_bound hK hdom
  let C := 63*A^8*65536
  refine ⟨C,by dsimp [C]; positivity,?_⟩
  intro x q hq
  let Y := A*(1+x^2)^2
  have hY : 1 ≤ Y := by dsimp [Y]; nlinarith [sq_nonneg x,show 0 ≤ A*x^2 by positivity, show 0 ≤ A*x^4 by positivity]
  obtain ⟨ha,he,hy,hm,hd⟩ := hB x q hq
  obtain ⟨hs,hh⟩ := entries_bound x q hY ha he hy hm hd
  have hpow : Y^8 ≤ A^8*65536*(1+x^32) := by
    dsimp [Y]
    rw [mul_pow,← pow_mul]
    norm_num only [Nat.reduceMul]
    have h := mul_le_mul_of_nonneg_left (polynomial_bound x) (show 0 ≤ A^8 by positivity)
    linarith only [h]
  constructor
  · refine (norm_hessian_le x q (by positivity) hh).trans ?_
    have h7 := pow_le_pow_right₀ hY (show 7 ≤ 8 by decide)
    dsimp [C]
    linarith only [hpow,h7]
  · have hsq (i : Fin 3) : (scoreCoord x q i)^2 ≤ 9*Y^8 := by
      have h := pow_le_pow_left₀ (abs_nonneg _) (hs i) 2
      rw [sq_abs,mul_pow,← pow_mul] at h
      norm_num at h
      exact h
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    simp only [gradient,Real.norm_eq_abs,sq_abs]
    dsimp [C]
    nlinarith only [hsq 0,hsq 1,hsq 2,hpow,show 0 ≤ Y^8 by positivity]

end Asymptotics.SkewNormalInterior
