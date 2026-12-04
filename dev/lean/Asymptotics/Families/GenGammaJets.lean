module

public import Asymptotics.Families.GenGammaDefectBounds
import all Asymptotics.Families.GenGammaSmooth
import Mathlib.Tactic.FinCases
import Mathlib.Analysis.Calculus.ContDiff.Deriv

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real RealInnerProductSpace InnerProductSpace
open scoped InnerProductSpace ContDiff

namespace Asymptotics.GenGamma

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

private theorem pr_norm (i : Fin 3) : ‖pr i‖ ≤ 1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by norm_num)
  intro v
  simpa using PiLp.norm_apply_le v i

/-- A bound on both a scalar function and its first derivative at a point. -/
private def Jet (p : Parameter) (f : Parameter → ℝ) (M : ℝ) : Prop :=
  ∃ d : Parameter →L[ℝ] ℝ, HasFDerivAt f d p ∧ ‖f p‖ ≤ M ∧ ‖d‖ ≤ M

private theorem Jet.nonneg {p : Parameter} {f : Parameter → ℝ} {M : ℝ} (h : Jet p f M) :
    0 ≤ M := by obtain ⟨d,hd,hf,hn⟩ := h; exact (norm_nonneg _).trans hf

private theorem Jet.mono {p : Parameter} {f : Parameter → ℝ} {M N : ℝ}
    (h : Jet p f M) (hm : M ≤ N) : Jet p f N := by
  obtain ⟨d,hd,hf,hn⟩ := h
  exact ⟨d,hd,hf.trans hm,hn.trans hm⟩

private theorem Jet.const (p : Parameter) (c : ℝ) : Jet p (fun _ ↦ c) ‖c‖ :=
  ⟨0,hasFDerivAt_const c p,le_rfl,by simp⟩

private theorem Jet.coord (p : Parameter) (i : Fin 3) {A : ℝ} (hA : 1 ≤ A)
    (h : |p i| ≤ A) : Jet p (fun q ↦ q i) A :=
  ⟨pr i,(pr i).hasFDerivAt,h,(pr_norm i).trans hA⟩

private theorem Jet.add {p : Parameter} {f g : Parameter → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q+g q) (A+B) := by
  obtain ⟨d,hd,hf,hn⟩ := hf
  obtain ⟨e,he,hg,he'⟩ := hg
  exact ⟨d+e,hd.add he,(norm_add_le _ _).trans (add_le_add hf hg),
    (norm_add_le _ _).trans (add_le_add hn he')⟩

private theorem Jet.neg {p : Parameter} {f : Parameter → ℝ} {A : ℝ}
    (hf : Jet p f A) : Jet p (fun q ↦ -f q) A := by
  obtain ⟨d,hd,hf,hn⟩ := hf
  exact ⟨-d,hd.neg,by simpa using hf,by simpa using hn⟩

private theorem Jet.sub {p : Parameter} {f g : Parameter → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q-g q) (A+B) := by
  simpa only [sub_eq_add_neg] using hf.add hg.neg

private theorem Jet.mul {p : Parameter} {f g : Parameter → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q*g q) (2*A*B) := by
  have hA := hf.nonneg
  have hB := hg.nonneg
  obtain ⟨d,hd,hf,hn⟩ := hf
  obtain ⟨e,he,hg,he'⟩ := hg
  refine ⟨f p • e + g p • d, hd.mul he, ?_, ?_⟩
  · rw [norm_mul]
    have h := mul_le_mul hf hg (norm_nonneg _) hA
    nlinarith [mul_nonneg hA hB]
  · refine (norm_add_le _ _).trans ?_
    rw [norm_smul,norm_smul]
    have h₁ := mul_le_mul hf he' (norm_nonneg _) hA
    have h₂ := mul_le_mul hg hn (norm_nonneg _) hB
    linarith

private theorem Jet.comp {p : Parameter} {f : Parameter → ℝ} {g : ℝ → ℝ}
    {A B : ℝ} (hf : Jet p f A) (hg : HasDerivAt g (deriv g (f p)) (f p))
    (hval : ‖g (f p)‖ ≤ B) (hder : ‖deriv g (f p)‖ ≤ B) (hA : 1 ≤ A) :
    Jet p (fun q ↦ g (f q)) (A*B) := by
  obtain ⟨d,hd,hf,hn⟩ := hf
  have hB := (norm_nonneg _).trans hval
  refine ⟨deriv g (f p) • d, hg.comp_hasFDerivAt p hd, ?_, ?_⟩
  · exact hval.trans (by nlinarith)
  · rw [norm_smul,mul_comm A B]
    exact mul_le_mul hder hn (norm_nonneg _) hB

private theorem inv_jet {p : Parameter} (hp : p ∈ domain) {A : ℝ} (hA : 1 ≤ A)
    (hi : (p 1)⁻¹ ≤ A) : Jet p (fun q ↦ (q 1)⁻¹) (A^2) := by
  have hs : 0 < p 1 := hp
  have hd := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt (x := p))
  refine ⟨_,hd,?_,?_⟩
  · rw [Real.norm_of_nonneg (inv_nonneg.mpr hs.le)]
    exact hi.trans (by nlinarith)
  · rw [norm_smul,Real.norm_eq_abs,abs_neg,abs_of_nonneg (by positivity : 0 ≤ ((p 1)^2)⁻¹)]
    have hh := mul_le_mul (show ((p 1)^2)⁻¹ ≤ A^2 by rw [← inv_pow]; exact pow_le_pow_left₀ (by positivity) hi 2)
      (pr_norm 1) (norm_nonneg _) (by positivity : 0 ≤ A^2)
    simpa using hh

private noncomputable def zFun (y : ℝ) (p : Parameter) : ℝ := (y-p 0)/p 1
private noncomputable def wFun (y : ℝ) (p : Parameter) : ℝ := p 2*zFun y p

private theorem score_formula {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    score y p = WithLp.toLp 2 ![
      (2*zFun y p*expDefect (wFun y p)+p 2*(zFun y p)^2*deriv expDefect (wFun y p))*(p 1)⁻¹,
      (-1+2*(zFun y p)^2*expDefect (wFun y p)+p 2*(zFun y p)^3*deriv expDefect (wFun y p))*(p 1)⁻¹,
      deriv peak (p 2)-(zFun y p)^3*deriv expDefect (wFun y p)] := by
  have hs : 0 < p 1 := hp
  let z := zFun y
  let w := wFun y
  have hμ := (pr 0).hasFDerivAt (x := p)
  have hσ := (pr 1).hasFDerivAt (x := p)
  have hQ := (pr 2).hasFDerivAt (x := p)
  have hz := ((hasFDerivAt_const y p).sub hμ).mul ((hasDerivAt_inv hs.ne').comp_hasFDerivAt p hσ)
  have hw := hQ.mul hz
  have hpeak := (peak_contDiff.differentiable (by norm_num) (p 2)).hasDerivAt
  have hB := (expDefect_analytic (p 2*z p)).differentiableAt.hasDerivAt
  have h := ((hσ.log hs.ne').neg.add (hpeak.comp_hasFDerivAt p hQ)).sub
    ((hz.pow 2).mul (hB.comp_hasFDerivAt p hw))
  have he : logDensity y =ᶠ[𝓝 p] fun r ↦
      -log (r 1)+peak (r 2)-z r^2*expDefect (w r) := by
    filter_upwards [(interior p hp).isOpen_domain.mem_nhds hp] with r hr
    exact logDensity_smooth_formula hr y
  have hh := (h.congr_of_eventuallyEq (he.trans (Eventually.of_forall fun r ↦ by
    simp [z,w,zFun,wFun,div_eq_mul_inv]))).unique (hasFDerivAt_logDensity hp y)
  have hvec : (innerSL ℝ (WithLp.toLp 2 ![
      (2*zFun y p*expDefect (wFun y p)+p 2*(zFun y p)^2*deriv expDefect (wFun y p))*(p 1)⁻¹,
      (-1+2*(zFun y p)^2*expDefect (wFun y p)+p 2*(zFun y p)^3*deriv expDefect (wFun y p))*(p 1)⁻¹,
      deriv peak (p 2)-(zFun y p)^3*deriv expDefect (wFun y p)] : Parameter)) = innerSL ℝ (score y p) := by
    rw [← hh]
    ext v
    simp [PiLp.inner_apply, Fin.sum_univ_three, zFun,wFun,z, div_eq_mul_inv]
    field_simp [hs.ne']
    ring
  exact (toDual ℝ Parameter).injective hvec.symm

noncomputable def jetRadius (A y : ℝ) : ℝ :=
  1+A^2+4*A*(|y|+A)*A^2

private theorem jetRadius_pos {A : ℝ} (hA : 1 ≤ A) (y : ℝ) : 1 ≤ jetRadius A y := by
  unfold jetRadius
  have h : 0 ≤ 4*A*(|y|+A)*A^2 := by positivity
  linarith [sq_nonneg A]

private theorem primitive_jets {p : Parameter} (hp : p ∈ domain) {A : ℝ}
    (hA : 1 ≤ A) (hm : |p 0| ≤ A) (hq : |p 2| ≤ A) (hi : (p 1)⁻¹ ≤ A)
    (y : ℝ) :
    Jet p (fun r ↦ (r 1)⁻¹) (jetRadius A y) ∧
    Jet p (fun r ↦ r 2) (jetRadius A y) ∧
    Jet p (zFun y) (jetRadius A y) ∧ Jet p (wFun y) (jetRadius A y) := by
  have hA0 : 0 ≤ A := by linarith
  let R := jetRadius A y
  have hR : 1 ≤ R := jetRadius_pos hA y
  have hA2 : A ≤ A^2 := by nlinarith
  have hZ := ((Jet.const p y).sub (Jet.coord p 0 hA hm)).mul (inv_jet hp hA hi)
  have hz : Jet p (zFun y) (2*(|y|+A)*A^2) := by
    change Jet p (fun r ↦ (y-r 0)/r 1) _
    simpa only [div_eq_mul_inv,Real.norm_eq_abs] using hZ
  have hw := (Jet.coord p 2 hA hq).mul hz
  have hW : 2*A*(2*(|y|+A)*A^2) ≤ R := by
    dsimp [R,jetRadius]
    linarith [sq_nonneg A]
  have hZR : 2*(|y|+A)*A^2 ≤ R := by
    apply le_trans _ hW
    have hh : 0 ≤ 2*(|y|+A)*A^2 := by positivity
    nlinarith [mul_nonneg (show 0 ≤ 2*A-1 by linarith) hh]
  have hAR : A^2 ≤ R := by
    dsimp [R,jetRadius]
    have h : 0 ≤ 4*A*(|y|+A)*A^2 := by positivity
    linarith
  exact ⟨(inv_jet hp hA hi).mono hAR,(Jet.coord p 2 hA hq).mono (hA2.trans hAR),
    hz.mono hZR,hw.mono hW⟩

private theorem coordinate_bounds {p : Parameter} (hp : p ∈ domain) (y : ℝ)
    {A D : ℝ} (hA : 1 ≤ A) (hm : |p 0| ≤ A) (hq : |p 2| ≤ A) (hi : (p 1)⁻¹ ≤ A)
    (hpeak₁ : |deriv peak (p 2)| ≤ A) (hpeak₂ : |deriv (deriv peak) (p 2)| ≤ A)
    (hD : 1 ≤ D) (hB : expDefect (wFun y p) ≤ D) :
    ∀ i : Fin 3, ‖score y p i‖ ≤ 100*(jetRadius A y)^6*D ∧
      ‖(pr i).comp (hessian y p)‖ ≤ 100*(jetRadius A y)^6*D := by
  let R := jetRadius A y
  have hR : 1 ≤ R := jetRadius_pos hA y
  have hR0 : 0 ≤ R := by linarith
  have hD0 : 0 ≤ D := by linarith
  obtain ⟨hInv,hQ,hz,hw⟩ := primitive_jets hp hA hm hq hi y
  have hbound := defect_bounds (wFun y p)
  have hb : Jet p (fun r ↦ expDefect (wFun y r)) (R*D) :=
    hw.comp (expDefect_analytic _).differentiableAt.hasDerivAt
      (by rw [Real.norm_of_nonneg hbound.1]; exact hB)
      (by rw [Real.norm_of_nonneg hbound.2.1]; exact hbound.2.2.2.1.trans hB) hR
  have hb' : Jet p (fun r ↦ deriv expDefect (wFun y r)) (R*D) :=
    hw.comp (expDefect_analytic _).deriv.differentiableAt.hasDerivAt
      (by rw [Real.norm_of_nonneg hbound.2.1]; exact hbound.2.2.2.1.trans hB)
      (by rw [Real.norm_of_nonneg hbound.2.2.1]; exact hbound.2.2.2.2.1.trans hB) hR
  have hpk : Jet p (fun r ↦ deriv peak (r 2)) A := by
    have hpkd := ((show ContDiff ℝ (1+1) peak from peak_contDiff).deriv').differentiable (by norm_num)
    have hd : HasDerivAt (deriv peak) (deriv (deriv peak) (p 2)) (p 2) := (hpkd (p 2)).hasDerivAt
    have hc := hd.comp_hasFDerivAt p ((pr 2).hasFDerivAt (x := p))
    refine ⟨deriv (deriv peak) (p 2) • pr 2, hc, hpeak₁,?_⟩
    rw [norm_smul,Real.norm_eq_abs]
    exact (mul_le_mul hpeak₂ (pr_norm 2) (norm_nonneg _) (by linarith)).trans_eq (mul_one _)
  have hAR : A ≤ R := by
    dsimp [R,jetRadius]; have hh : 0 ≤ 4*A*(|y|+A)*A^2 := by positivity
    nlinarith
  have hpk := hpk.mono hAR
  have hz2 : Jet p (fun r ↦ (zFun y r)^2) (2*R*R) := by simpa only [pow_two] using hz.mul hz
  have hz3 : Jet p (fun r ↦ (zFun y r)^3) (2*(2*R*R)*R) := by
    simpa only [pow_succ] using hz2.mul hz
  have hc2 : Jet p (fun _ ↦ (2:ℝ)) 2 := by simpa using Jet.const p (2:ℝ)
  have hc1 : Jet p (fun _ ↦ (-1:ℝ)) 1 := by simpa using Jet.const p (-1:ℝ)
  have h0 := (((hc2.mul hz).mul hb).add ((hQ.mul hz2).mul hb')).mul hInv
  have h1 := ((hc1.add ((hc2.mul hz2).mul hb)).add ((hQ.mul hz3).mul hb')).mul hInv
  have h2 := hpk.sub (hz3.mul hb')
  have hpows (k : ℕ) (hk : k ≤ 6) : R^k ≤ R^6 := pow_le_pow_right₀ hR hk
  have hpowD (k : ℕ) (hk : k ≤ 6) : R^k*D ≤ R^6*D :=
    mul_le_mul_of_nonneg_right (hpows k hk) hD0
  have hRD : R ≤ R^6*D := by
    calc
      R = R^1 := by ring
      _ ≤ R^6 := hpows 1 (by decide)
      _ ≤ _ := by nlinarith [mul_nonneg (pow_nonneg hR0 6) (show 0 ≤ D-1 by linarith)]
  have h0' : Jet p (fun r ↦
      (2*zFun y r*expDefect (wFun y r)+r 2*(zFun y r)^2*deriv expDefect (wFun y r))*(r 1)⁻¹)
      (100*R^6*D) := by
    apply h0.mono
    nlinarith only [hpowD 3 (by decide),hpowD 5 (by decide),mul_nonneg (pow_nonneg hR0 6) hD0]
  have h1' : Jet p (fun r ↦
      (-1+2*(zFun y r)^2*expDefect (wFun y r)+r 2*(zFun y r)^3*deriv expDefect (wFun y r))*(r 1)⁻¹)
      (100*R^6*D) := by
    apply h1.mono
    nlinarith only [hpowD 4 (by decide),hRD,mul_nonneg (pow_nonneg hR0 6) hD0]
  have h2' : Jet p (fun r ↦ deriv peak (r 2)-(zFun y r)^3*deriv expDefect (wFun y r))
      (100*R^6*D) := by
    apply h2.mono
    nlinarith only [hpowD 4 (by decide),hRD,mul_nonneg (pow_nonneg hR0 6) hD0]
  have hjet (i : Fin 3) : Jet p (fun r ↦ score y r i) (100*R^6*D) := by
    let f : Parameter → Parameter := fun r ↦ WithLp.toLp 2 ![
      (2*zFun y r*expDefect (wFun y r)+r 2*(zFun y r)^2*deriv expDefect (wFun y r))*(r 1)⁻¹,
      (-1+2*(zFun y r)^2*expDefect (wFun y r)+r 2*(zFun y r)^3*deriv expDefect (wFun y r))*(r 1)⁻¹,
      deriv peak (r 2)-(zFun y r)^3*deriv expDefect (wFun y r)]
    have hh : Jet p (fun r ↦ f r i) (100*R^6*D) := by
      fin_cases i
      · exact h0'
      · exact h1'
      · exact h2'
    obtain ⟨d,hd,hv,hn⟩ := hh
    have he : (fun r ↦ score y r i) =ᶠ[𝓝 p] fun r ↦ f r i := by
      filter_upwards [(interior p hp).isOpen_domain.mem_nhds hp] with r hr
      exact congrArg (fun v : Parameter ↦ v i) (score_formula hr y)
    exact ⟨d,hd.congr_of_eventuallyEq he,by simpa [score_formula hp y] using hv,hn⟩
  intro i
  obtain ⟨d,hd,hv,hn⟩ := hjet i
  have he := hd.unique ((pr i).hasFDerivAt.comp p (score_deriv hp y))
  exact ⟨hv,he ▸ hn⟩

theorem score_hessian_bound {p : Parameter} (hp : p ∈ domain) (y : ℝ)
    {A D : ℝ} (hA : 1 ≤ A) (hm : |p 0| ≤ A) (hq : |p 2| ≤ A) (hi : (p 1)⁻¹ ≤ A)
    (hpeak₁ : |deriv peak (p 2)| ≤ A) (hpeak₂ : |deriv (deriv peak) (p 2)| ≤ A)
    (hD : 1 ≤ D) (hB : expDefect (p 2*((y-p 0)/p 1)) ≤ D) :
    ‖score y p‖ ≤ 300*(jetRadius A y)^6*D ∧
    ‖hessian y p‖ ≤ 300*(jetRadius A y)^6*D := by
  let M := 100*(jetRadius A y)^6*D
  have hM : 0 ≤ M := by have := jetRadius_pos hA y; dsimp [M]; positivity
  have hb := coordinate_bounds hp y hA hm hq hi hpeak₁ hpeak₂ hD hB
  have hv (v : Parameter) (B : ℝ) (hB : 0 ≤ B) (h : ∀ i, ‖v i‖ ≤ B) : ‖v‖ ≤ 3*B := by
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
    nlinarith [pow_le_pow_left₀ (norm_nonneg _) (h 0) 2,
      pow_le_pow_left₀ (norm_nonneg _) (h 1) 2,pow_le_pow_left₀ (norm_nonneg _) (h 2) 2,sq_nonneg B]
  have he : 300*(jetRadius A y)^6*D = 3*M := by dsimp [M]; ring
  rw [he]
  refine ⟨hv _ M hM (fun i ↦ (hb i).1),?_⟩
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 3) : ‖hessian y p v i‖ ≤ M*‖v‖ :=
    (((pr i).comp (hessian y p)).le_opNorm v).trans
      (mul_le_mul_of_nonneg_right (hb i).2 (norm_nonneg _))
  exact (hv _ _ (by positivity) hrow).trans_eq (by ring)

end Asymptotics.GenGamma
