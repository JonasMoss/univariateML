module

public import Asymptotics.Families.ParetoClanJointMajorant

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ParetoClanJoint

local notation "V" => GB2.Parameter
local notation "W" => EuclideanSpace ℝ (Fin 5)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "PZ" => TrGamma.growthProfile 0

/-- Convert an entrywise bound to an operator norm bound in the
five-dimensional reported parameter coordinates. -/
theorem matrix_norm_bound (A : Matrix (Fin 5) (Fin 5) ℝ) {C : ℝ}
    (hC : 0≤C) (h : ∀ i j, |A i j|≤C) : ‖op A‖≤25*C := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 5) : ‖(op A v) i‖≤5*C*‖v‖ := by
    rw [show (op A v) i=(A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _,
      Matrix.mulVec,dotProduct]
    have hj (j : Fin 5) : ‖A i j*v j‖≤C*‖v‖ := by
      rw [norm_mul]
      exact mul_le_mul (by simpa [Real.norm_eq_abs] using h i j)
        (PiLp.norm_apply_le v j) (norm_nonneg _) hC
    exact (norm_sum_le _ _).trans ((Finset.sum_le_sum fun j _ ↦ hj j).trans
      (by simp; ring_nf; exact le_rfl))
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_succ,Fin.sum_univ_four]
  have hj (i : Fin 5) : ‖op A v i‖^2≤(5*C*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
  nlinarith only [hj 0,hj ((0:Fin 4).succ),hj ((1:Fin 4).succ),hj ((2:Fin 4).succ),hj ((3:Fin 4).succ),sq_nonneg (C*‖v‖)]

theorem nuisance_hessian_entry_bound (p : V) (y : ℝ) (i j : Fin 4) :
    |GB2.hessianMatrix y p i j|≤‖GB2.hessian y p‖ := by
  let v : V := EuclideanSpace.single j 1
  have hv : ‖v‖=1 := by simp [v,PiLp.norm_single]
  have h := ((PiLp.norm_apply_le (GB2.hessian y p v) i).trans
    ((GB2.hessian y p).le_opNorm v))
  rw [hv,mul_one] at h
  have he : (GB2.hessian y p v) i=GB2.hessianMatrix y p i j := by
    rw [show (GB2.hessian y p v) i=(GB2.hessianMatrix y p *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  rw [he,Real.norm_eq_abs] at h
  exact h

theorem coefficient_uniform {S : Set V} (hS : IsCompact S) (_hSD : S⊆GB2.domain) :
    ∃ B≥0, ∀ p∈S, 1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2)≤B := by
  let f (p : V) := 1+p 0*(p 1+p 2)+p 0^2*(p 1+p 2)
  have hf : Continuous f := by
    unfold f
    exact (continuous_const.add ((PiLp.continuous_apply 2 _ 0).mul
      ((PiLp.continuous_apply 2 _ 1).add (PiLp.continuous_apply 2 _ 2)))).add
      (((PiLp.continuous_apply 2 _ 0).pow 2).mul
        ((PiLp.continuous_apply 2 _ 1).add (PiLp.continuous_apply 2 _ 2)))
  obtain ⟨B,hB⟩ := hS.bddAbove_image hf.continuousOn
  exact ⟨max B 0,le_max_right _ _,fun q hq ↦ (hB (mem_image_of_mem _ hq)).trans (le_max_left _ _)⟩

/-- Full joint Hessian envelope. The mixed blocks are controlled by
inverse-gap times a polynomial in the true log excess; Cauchy's
inequality reduces this to the inverse-gap second moment and log
moments, so the sharp edge condition remains >2. -/
theorem envelope {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    {S : Set V} (hS : IsCompact S) (hSD : S⊆GB2.domain) (t : ℝ) :
    ∃ E : ℝ→ℝ, Integrable E (GB2.law p) ∧
      ∀ y z, tail z∈S → |z 0-t|≤1 → ‖upperHessian t y z‖≤E y := by
  let := GB2.law_isProbabilityMeasure hp
  obtain ⟨B,hB,hbb⟩ := coefficient_uniform hS hSD
  obtain ⟨C,hC,N,hobs⟩ := obsScore_growth hS hSD
  obtain ⟨D,hD,M,hshape⟩ := GB2.score_hessian_growth hS hSD
  let K := log (16:ℝ)+4
  have hK : 0≤K := by dsimp [K]; linarith [log_nonneg (by norm_num : (1:ℝ)≤16)]
  let A := B*(176^2+256)
  let F := 176*C*K^N
  let G := D*K^M
  have hA : 0≤A := by dsimp [A]; positivity
  have hF : 0≤F := by dsimp [F]; positivity
  have hG : 0≤G := by dsimp [G]; positivity
  let e (y : ℝ) := A*exp (-2*y)+F*(exp (-2*y)+(PZ y)^(N*2))+G*(PZ y)^M
  have hi : Integrable (fun y ↦ exp (-2*y)) (GB2.law p) :=
    ParetoClanThreshold.exp_integrable hp (t:= -2) (by linarith)
      (by have hh := mul_pos hp.1 hp.2.2.1; linarith)
  have hei : Integrable e (GB2.law p) :=
    ((hi.const_mul A).add ((hi.add (GB2.growthProfile_pow_integrable hp (N*2))).const_mul F)).add
      ((GB2.growthProfile_pow_integrable hp M).const_mul G)
  refine ⟨fun y ↦ 25*e y,hei.const_mul 25,?_⟩
  intro y z hz hm
  let q := tail z
  let w := obs t y z
  let r := ratio t y z
  let r₂ := ratio2 t y z
  have hq := hSD hz
  have hZ : 0≤PZ y := (zero_le_one.trans (TrGamma.growthProfile_one_le 0 y))
  have hwZ : 0≤PZ w := (zero_le_one.trans (TrGamma.growthProfile_one_le 0 w))
  have hobsZ : PZ w≤K*PZ y := obs_growth_bound t y z hm
  have hr := (ratio_bound t y z).1
  have hr₂ := (ratio_bound t y z).2
  have her : r^2≤176^2*exp (-2*y) := by
    have hh := pow_le_pow_left₀ (abs_nonneg _) hr 2
    rw [sq_abs,mul_pow,← exp_nat_mul] at hh
    norm_num at hh
    norm_num [r]
    exact hh
  have hcoef : |1-GB2.obsDerivative w q-ParetoClanThreshold.k w q|≤B := by
    calc
      _ ≤ |1-GB2.obsDerivative w q|+|ParetoClanThreshold.k w q| := abs_sub _ _
      _ ≤ 1+q 0*(q 1+q 2)+q 0^2*(q 1+q 2) := by
        rw [abs_of_nonneg (ParetoClanThreshold.k_bound hq w).1]
        linarith only [ParetoClanThreshold.coefficient_bound hq w,(ParetoClanThreshold.k_bound hq w).2]
      _ ≤ B := hbb q hz
  have hcoef' : |GB2.obsDerivative w q-1|≤B := by
    rw [abs_sub_comm]
    have hh := ParetoClanThreshold.coefficient_bound hq w
    have hnn := (ParetoClanThreshold.k_bound hq w).1.trans (ParetoClanThreshold.k_bound hq w).2
    linarith only [hh,hnn,hbb q hz]
  have h00 : |(1-GB2.obsDerivative w q-ParetoClanThreshold.k w q)*r^2+
      (GB2.obsDerivative w q-1)*r₂|≤A*exp (-2*y) := by
    calc
      _ ≤ |(1-GB2.obsDerivative w q-ParetoClanThreshold.k w q)*r^2|+
          |(GB2.obsDerivative w q-1)*r₂| := abs_add_le _ _
      _ ≤ B*(176^2*exp (-2*y))+B*(256*exp (-2*y)) := by
        simp only [abs_mul,abs_pow,sq_abs]
        exact add_le_add (mul_le_mul hcoef her (sq_nonneg _) hB)
          (mul_le_mul hcoef' hr₂ (abs_nonneg _) hB)
      _ = _ := by dsimp [A]; ring
  have hcross (i : Fin 4) : |-r*obsScore w q i|≤F*(exp (-2*y)+(PZ y)^(N*2)) := by
    have hco : |obsScore w q i|≤C*K^N*(PZ y)^N := by
      apply (hobs i w q hz).trans
      rw [mul_assoc,← mul_pow]
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hwZ hobsZ N) hC
    have hprod : exp (-y)*(PZ y)^N≤exp (-2*y)+(PZ y)^(N*2) := by
      have hh := sq_nonneg (exp (-y)-(PZ y)^N)
      have hsq : (exp (-y))^2=exp (-2*y) := by rw [← exp_nat_mul]; norm_num
      rw [show (PZ y)^(N*2)=((PZ y)^N)^2 from pow_mul _ _ _,← hsq]
      nlinarith [mul_nonneg (exp_pos (-y)).le (pow_nonneg hZ N)]
    rw [abs_mul,abs_neg]
    calc
      _ ≤ (176*exp (-y))*(C*K^N*(PZ y)^N) :=
        mul_le_mul hr hco (abs_nonneg _) (by positivity)
      _ = F*(exp (-y)*(PZ y)^N) := by dsimp [F]; ring
      _ ≤ _ := mul_le_mul_of_nonneg_left hprod hF
  have hsh (i j : Fin 4) : |GB2.hessianMatrix w q i j|≤G*(PZ y)^M := by
    apply (nuisance_hessian_entry_bound q w i j).trans
    apply ((hshape w q hz).2).trans
    unfold G
    rw [mul_assoc,← mul_pow]
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hwZ hobsZ M) hD
  have hAe : 0≤A*exp (-2*y) := by positivity
  have hFe : 0≤F*(exp (-2*y)+(PZ y)^(N*2)) := by positivity
  have hGe : 0≤G*(PZ y)^M := by positivity
  have hE : 0≤e y := by dsimp [e]; positivity
  apply matrix_norm_bound _ hE
  intro i j
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · change |(1-GB2.obsDerivative w q-ParetoClanThreshold.k w q)*r^2+
        (GB2.obsDerivative w q-1)*r₂|≤e y
      exact h00.trans (by dsimp [e]; linarith only [hFe,hGe])
    · change |-r*obsScore w q j'|≤e y
      exact (hcross j').trans (by dsimp [e]; linarith only [hAe,hGe])
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · change |-r*obsScore w q i'|≤e y
      exact (hcross i').trans (by dsimp [e]; linarith only [hAe,hGe])
    · change |GB2.hessianMatrix w q i' j'|≤e y
      exact (hsh i' j').trans (by dsimp [e]; linarith only [hAe,hFe])

end Asymptotics.ParetoClanJoint
end
