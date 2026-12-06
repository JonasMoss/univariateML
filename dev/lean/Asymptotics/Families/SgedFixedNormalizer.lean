module
public import Asymptotics.Families.SgedFixedShapeMoments
public import Asymptotics.Families.RelativeScoreLLN
import Mathlib.Analysis.Calculus.FDeriv.WithLp
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

def fixedTruth (p : Parameter) : V := WithLp.toLp 2 ![p.2.1,1,1]
def fixedRateDomain : Set V := {u | 0<u 1 ∧ 0<u 2}
noncomputable def fixedWidth (p : Parameter) (u : V) :=
  p.2.2.1*(u 1)^(-1/p.1)+p.2.2.2*(u 2)^(-1/p.1)
noncomputable def fixedNormalizer (p : Parameter) (u : V) := -log (fixedWidth p u)-log (Gamma (1+1/p.1))

theorem fixedWidth_pos {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈fixedRateDomain) :
    0<fixedWidth p u := add_pos (mul_pos hp.2.1 (rpow_pos_of_pos hu.1 _))
      (mul_pos hp.2.2 (rpow_pos_of_pos hu.2 _))

noncomputable def normGradient (p : Parameter) (u : V) : V :=
  WithLp.toLp 2 ![0,p.2.2.1/p.1*(u 1)^(-1/p.1-1)/fixedWidth p u,
    p.2.2.2/p.1*(u 2)^(-1/p.1-1)/fixedWidth p u]

theorem fixedWidth_derivative (p : Parameter) {u : V} (hu : u∈fixedRateDomain) :
    HasFDerivAt (fixedWidth p)
      ((p.2.2.1*(-1/p.1)*(u 1)^(-1/p.1-1)) • pr 1+
        (p.2.2.2*(-1/p.1)*(u 2)^(-1/p.1-1)) • pr 2) u := by
  have h1 := ((hasDerivAt_rpow_const (x := u 1) (p := -1/p.1) (Or.inl hu.1.ne')).const_mul p.2.2.1).comp_hasFDerivAt u (pr 1).hasFDerivAt
  have h2 := ((hasDerivAt_rpow_const (x := u 2) (p := -1/p.1) (Or.inl hu.2.ne')).const_mul p.2.2.2).comp_hasFDerivAt u (pr 2).hasFDerivAt
  rw [mul_assoc p.2.2.1, mul_assoc p.2.2.2]
  exact h1.fun_add h2

theorem normalizer_derivative {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈fixedRateDomain) :
    HasFDerivAt (fixedNormalizer p) (innerSL ℝ (normGradient p u)) u := by
  have h := (((fixedWidth_derivative p hu).log (fixedWidth_pos hp hu).ne').neg).sub_const (log (Gamma (1+1/p.1)))
  apply h.congr_fderiv
  ext z
  simp [normGradient,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply]
  ring

noncomputable def normHessian (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  let a := leftFraction p
  let b := rightFraction p
  !![0,0,0;0,(a/p.1)^2-a*(1/p.1+1)*(1/p.1),(a/p.1)*(b/p.1);
    0,(a/p.1)*(b/p.1),(b/p.1)^2-b*(1/p.1+1)*(1/p.1)]

theorem normGradient_at_truth (p : Parameter) :
    normGradient p (fixedTruth p)=WithLp.toLp 2 ![0,leftFraction p/p.1,rightFraction p/p.1] := by
  ext i
  fin_cases i
  · rfl
  · simp [normGradient,fixedTruth,fixedWidth,leftFraction,width]
    ring
  · simp [normGradient,fixedTruth,fixedWidth,rightFraction,width]
    ring

theorem normGradient_derivative {p : Parameter} (hp : p∈domain) :
    HasFDerivAt (normGradient p) (op (normHessian p)) (fixedTruth p) := by
  let u := fixedTruth p
  let f : V → Fin 3 → ℝ := fun z ↦ ![0,p.2.2.1/p.1*(z 1)^(-1/p.1-1)/fixedWidth p z,
    p.2.2.2/p.1*(z 2)^(-1/p.1-1)/fixedWidth p z]
  let D : V →L[ℝ] (Fin 3 → ℝ) := (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).toContinuousLinearMap.comp (op (normHessian p))
  have hu : u∈fixedRateDomain := ⟨by change (0:ℝ)<1;norm_num,by change (0:ℝ)<1;norm_num⟩
  have hW := fixedWidth_derivative p hu
  have hWu : fixedWidth p u=width p := by simp [fixedWidth,u,fixedTruth,width]
  have hW' : HasFDerivAt (fixedWidth p)
      ((p.2.2.1*(-1/p.1)) • pr 1+(p.2.2.2*(-1/p.1)) • pr 2) u := by
    simpa [u,fixedTruth] using hW
  have hf : HasFDerivAt f D u := by
    apply hasFDerivAt_pi'.mpr
    intro i
    fin_cases i
    · change HasFDerivAt (fun _ : V ↦ (0:ℝ)) ((ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 3 ↦ ℝ) 0).comp D) u
      have he : (ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 3 ↦ ℝ) 0).comp D=0 := by
        ext z
        change (op (normHessian p) z) 0=0
        simp [Matrix.ofLp_toEuclideanCLM,normHessian,Matrix.mulVec,dotProduct,Fin.sum_univ_three]
      rw [he]
      exact hasFDerivAt_const _ _
    · change HasFDerivAt (fun z : V ↦ p.2.2.1/p.1*(z 1)^(-1/p.1-1)/fixedWidth p z)
        ((ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 3 ↦ ℝ) 1).comp D) u
      have hd := ((hasDerivAt_rpow_const (x := (1:ℝ)) (p := -1/p.1-1) (Or.inl one_ne_zero)).const_mul (p.2.2.1/p.1)).comp_hasFDerivAt u (pr 1).hasFDerivAt
      have hi := (hasDerivAt_inv (fixedWidth_pos hp hu).ne').comp_hasFDerivAt u hW'
      have h := hd.fun_mul hi
      simp only [div_eq_mul_inv]
      apply h.congr_fderiv
      ext z
      change _ = (op (normHessian p) z) 1
      simp [Matrix.ofLp_toEuclideanCLM,normHessian,Matrix.mulVec,dotProduct,Fin.sum_univ_three,leftFraction,rightFraction,u,fixedTruth,fixedWidth,width]
      field_simp [(width_pos hp).ne',hp.1.ne', (add_pos hp.2.1 hp.2.2).ne']
      ring
    · change HasFDerivAt (fun z : V ↦ p.2.2.2/p.1*(z 2)^(-1/p.1-1)/fixedWidth p z)
        ((ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin 3 ↦ ℝ) 2).comp D) u
      have hd := ((hasDerivAt_rpow_const (x := (1:ℝ)) (p := -1/p.1-1) (Or.inl one_ne_zero)).const_mul (p.2.2.2/p.1)).comp_hasFDerivAt u (pr 2).hasFDerivAt
      have hi := (hasDerivAt_inv (fixedWidth_pos hp hu).ne').comp_hasFDerivAt u hW'
      have h := hd.fun_mul hi
      simp only [div_eq_mul_inv]
      apply h.congr_fderiv
      ext z
      change _ = (op (normHessian p) z) 2
      simp [Matrix.ofLp_toEuclideanCLM,normHessian,Matrix.mulVec,dotProduct,Fin.sum_univ_three,leftFraction,rightFraction,u,fixedTruth,fixedWidth,width]
      field_simp [(width_pos hp).ne',hp.1.ne', (add_pos hp.2.1 hp.2.2).ne']
      ring
  have h := (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.hasFDerivAt.comp u hf
  have hD : (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.toContinuousLinearMap.comp D=op (normHessian p) := by
    ext z
    rfl
  rw [hD] at h
  exact h

theorem normHessian_hermitian (p : Parameter) : (normHessian p).IsHermitian := by
  ext i j
  fin_cases i <;> fin_cases j <;> simp [normHessian,Matrix.conjTranspose_apply,mul_comm]

theorem fixedNormalizer_quadratic {p : Parameter} (hp : p∈domain) :
    ∀ ε>0, ∃ δ>0, ∀ h : V, ‖h‖<δ →
      |fixedNormalizer p (fixedTruth p+h)-fixedNormalizer p (fixedTruth p)-
        ⟪normGradient p (fixedTruth p),h⟫-⟪op (normHessian p) h,h⟫/2|≤ε*‖h‖^2 := by
  intro ε hε
  let u := fixedTruth p
  let J := op (normHessian p)
  have hsym (x y : V) : ⟪J x,y⟫=⟪J y,x⟫ :=
    (information_inner_comm (normHessian_hermitian p) x y).trans (real_inner_comm _ _)
  have h := (hasFDerivAt_iff_isLittleO_nhds_zero.mp (normGradient_derivative hp)).bound hε
  obtain ⟨ρ,hρ,hsmall⟩ := Metric.mem_nhds_iff.mp h
  let δ := min (1/2) ρ
  refine ⟨δ,lt_min (by norm_num) hρ,fun z hz ↦ ?_⟩
  let S := Metric.closedBall u ‖z‖
  let F (q : V) := fixedNormalizer p q-⟪normGradient p u,q-u⟫-⟪J (q-u),q-u⟫/2
  have hdomain (q : V) (hq : q∈S) : q∈fixedRateDomain := by
    have hn : ‖q-u‖≤‖z‖ := by simpa [S,Metric.mem_closedBall,dist_eq_norm] using hq
    have hb : ‖q-u‖<1/2 := hn.trans_lt (hz.trans_le (min_le_left _ _))
    have h1 := (PiLp.norm_apply_le (q-u) 1).trans_lt hb
    have h2 := (PiLp.norm_apply_le (q-u) 2).trans_lt hb
    rw [Real.norm_eq_abs,PiLp.sub_apply,show u 1=(1:ℝ) from rfl] at h1
    rw [Real.norm_eq_abs,PiLp.sub_apply,show u 2=(1:ℝ) from rfl] at h2
    exact ⟨by linarith [(abs_lt.mp h1).1],by linarith [(abs_lt.mp h2).1]⟩
  have hD (q : V) (hq : q∈S) : HasFDerivWithinAt F
      (innerSL ℝ (normGradient p q-normGradient p u-J (q-u))) S q := by
    have hh := (normalizer_derivative hp (hdomain q hq)).sub ((innerSL ℝ (normGradient p u)).hasFDerivAt.comp q ((hasFDerivAt_id q).sub_const u))
    have he := hh.sub (RelativeScoreLLN.quadratic_deriv J hsym u q)
    have he' : HasFDerivAt F (innerSL ℝ (normGradient p q)-innerSL ℝ (normGradient p u)-innerSL ℝ (J (q-u))) q := he
    rw [← map_sub,← map_sub] at he'
    exact he'.hasFDerivWithinAt
  have hbound (q : V) (hq : q∈S) :
      ‖innerSL ℝ (normGradient p q-normGradient p u-J (q-u))‖≤ε*‖z‖ := by
    rw [innerSL_apply_norm]
    have hn : ‖q-u‖≤‖z‖ := by simpa [S,Metric.mem_closedBall,dist_eq_norm] using hq
    have hb := hsmall (show q-u∈Metric.ball 0 ρ from by
      rw [Metric.mem_ball,dist_zero_right]
      exact hn.trans_lt (hz.trans_le (min_le_right _ _)))
    change ‖normGradient p (fixedTruth p+(q-u))-normGradient p (fixedTruth p)-op (normHessian p) (q-u)‖≤ε*‖q-u‖ at hb
    change ‖normGradient p (u+(q-u))-normGradient p u-J (q-u)‖≤ε*‖q-u‖ at hb
    rw [add_sub_cancel] at hb
    exact hb.trans (mul_le_mul_of_nonneg_left hn hε.le)
  have hb := (convex_closedBall u ‖z‖).norm_image_sub_le_of_norm_hasFDerivWithin_le
    hD hbound (Metric.mem_closedBall_self (norm_nonneg _))
    (show u+z∈S by simp [S,Metric.mem_closedBall,dist_eq_norm])
  have he : F (u+z)-F u=fixedNormalizer p (u+z)-fixedNormalizer p u-
    ⟪normGradient p u,z⟫-⟪J z,z⟫/2 := by simp [F];ring
  rw [Real.norm_eq_abs,he,show u+z-u=z by abel] at hb
  simpa [u,J,pow_two,mul_assoc] using hb
end Asymptotics.SgedSubunit
end
