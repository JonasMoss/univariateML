module

public import Asymptotics.Families.NSBetaJointScore
public import Asymptotics.Families.LocalRootClip
public import Asymptotics.Families.RelativeScoreHeld
public import Asymptotics.Families.ParetoClanJointLocal
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.NSBetaJoint

local notation "W" => EuclideanSpace ℝ (Fin 4)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)
local notation "ψ" => TrGamma.psi

def domain : Set W := {z | z 0<z 1 ∧ 2<z 2 ∧ 2<z 3}

theorem isOpen_domain : IsOpen domain := by
  have hc (i : Fin 4) : Continuous (fun z : W ↦ z i) := PiLp.continuous_apply 2 _ i
  exact (isOpen_lt (hc 0) (hc 1)).inter
    ((isOpen_lt continuous_const (hc 2)).inter (isOpen_lt continuous_const (hc 3)))

def truth (a b : ℝ) : W := WithLp.toLp 2 ![0,1,a,b]

theorem truth_mem {a b : ℝ} (ha : 2<a) (hb : 2<b) : truth a b∈domain :=
  ⟨zero_lt_one,ha,hb⟩

def interiorPoint {a b : ℝ} (ha : 2<a) (hb : 2<b) : InteriorPoint W :=
  ⟨domain,isOpen_domain,truth a b,truth_mem ha hb⟩

noncomputable def G0 (h d : ℝ) := Frechet.smoothGap h d
noncomputable def G1 (h d : ℝ) := deriv (Frechet.smoothGap h) d
noncomputable def G2 (h d : ℝ) := deriv (deriv (Frechet.smoothGap h)) d
noncomputable def L0 (y : ℝ) (z : W) := G0 (sigmoid y/2) (sigmoid y-z 0)
noncomputable def U0 (y : ℝ) (z : W) := G0 ((1-sigmoid y)/2) (z 1-sigmoid y)
noncomputable def LR (y : ℝ) (z : W) := G1 (sigmoid y/2) (sigmoid y-z 0)/L0 y z
noncomputable def UR (y : ℝ) (z : W) := G1 ((1-sigmoid y)/2) (z 1-sigmoid y)/U0 y z
noncomputable def LR2 (y : ℝ) (z : W) := G2 (sigmoid y/2) (sigmoid y-z 0)/L0 y z
noncomputable def UR2 (y : ℝ) (z : W) := G2 ((1-sigmoid y)/2) (z 1-sigmoid y)/U0 y z

theorem L0_pos (y : ℝ) (z : W) : 0<L0 y z := Frechet.smoothGap_pos (half_pos (sigmoid_pos _)) _
theorem U0_pos (y : ℝ) (z : W) : 0<U0 y z := Frechet.smoothGap_pos (half_pos (sub_pos.mpr (sigmoid_lt_one _))) _

noncomputable def upper (y : ℝ) (z : W) :=
  -UnivariateML.Beta.logBeta (z 2,z 3)-(z 2+z 3-1)*log (z 1-z 0)+
    (z 2-1)*log (L0 y z)+(z 3-1)*log (U0 y z)

noncomputable def upperScore (y : ℝ) (z : W) : W :=
  let w := z 1-z 0
  let c := z 2+z 3-1
  WithLp.toLp 2 ![c*w⁻¹-(z 2-1)*LR y z,-c*w⁻¹+(z 3-1)*UR y z,
    ψ (z 2+z 3)-ψ (z 2)-log w+log (L0 y z),
    ψ (z 2+z 3)-ψ (z 3)-log w+log (U0 y z)]

noncomputable def upperHessianMatrix (y : ℝ) (z : W) : Matrix (Fin 4) (Fin 4) ℝ :=
  let w := z 1-z 0
  let c := z 2+z 3-1
  let A := c*w⁻¹^2
  let B := deriv ψ (z 2+z 3)
  !![A+(z 2-1)*(LR2 y z-(LR y z)^2),-A,w⁻¹-LR y z,w⁻¹;
    -A,A+(z 3-1)*(UR2 y z-(UR y z)^2),-w⁻¹,-w⁻¹+UR y z;
    w⁻¹-LR y z,-w⁻¹,B-deriv ψ (z 2),B;
    w⁻¹,-w⁻¹+UR y z,B,B-deriv ψ (z 3)]

noncomputable def upperHessian (y : ℝ) (z : W) : W→L[ℝ] W :=
  op (upperHessianMatrix y z)

theorem logL_deriv (y : ℝ) (z : W) :
    HasFDerivAt (fun q : W ↦ log (L0 y q)) (-(LR y z) • pr 0) z := by
  have h := Frechet.smoothGap_hasDerivAt (half_pos (sigmoid_pos y)) (sigmoid y-z 0)
  have H := (h.congr_deriv h.deriv.symm).comp_hasFDerivAt z
    ((pr 0).hasFDerivAt.const_sub (sigmoid y))
  refine (H.log (L0_pos y z).ne').congr_fderiv ?_
  ext v
  simp [LR,L0,G0,G1,div_eq_mul_inv]; ring

theorem logU_deriv (y : ℝ) (z : W) :
    HasFDerivAt (fun q : W ↦ log (U0 y q)) ((UR y z) • pr 1) z := by
  have h := Frechet.smoothGap_hasDerivAt (half_pos (sub_pos.mpr (sigmoid_lt_one y))) (z 1-sigmoid y)
  have H := (h.congr_deriv h.deriv.symm).comp_hasFDerivAt z
    ((pr 1).hasFDerivAt.sub_const (sigmoid y))
  refine (H.log (U0_pos y z).ne').congr_fderiv ?_
  ext v
  simp [UR,U0,G0,G1,div_eq_mul_inv,mul_comm] <;> ring

theorem LR_deriv (y : ℝ) (z : W) :
    HasFDerivAt (LR y) (((LR y z)^2-LR2 y z) • pr 0) z := by
  have hh := half_pos (sigmoid_pos y)
  have h₁ := Frechet.smoothGap_deriv_hasDerivAt hh (sigmoid y-z 0)
  have h₀ := Frechet.smoothGap_hasDerivAt hh (sigmoid y-z 0)
  have h := (h₁.congr_deriv h₁.deriv.symm).div (h₀.congr_deriv h₀.deriv.symm) (L0_pos y z).ne'
  have H := h.comp_hasFDerivAt z ((pr 0).hasFDerivAt.const_sub (sigmoid y))
  apply H.congr_fderiv
  ext v
  simp [LR,LR2,L0,G0,G1,G2]
  field_simp [(L0_pos y z).ne']
  ring

theorem UR_deriv (y : ℝ) (z : W) :
    HasFDerivAt (UR y) ((UR2 y z-(UR y z)^2) • pr 1) z := by
  have hh := half_pos (sub_pos.mpr (sigmoid_lt_one y))
  have h₁ := Frechet.smoothGap_deriv_hasDerivAt hh (z 1-sigmoid y)
  have h₀ := Frechet.smoothGap_hasDerivAt hh (z 1-sigmoid y)
  have h := (h₁.congr_deriv h₁.deriv.symm).div (h₀.congr_deriv h₀.deriv.symm) (U0_pos y z).ne'
  have H := h.comp_hasFDerivAt z ((pr 1).hasFDerivAt.sub_const (sigmoid y))
  apply H.congr_fderiv
  ext v
  simp [UR,UR2,U0,G0,G1,G2]
  field_simp [(U0_pos y z).ne']
  ring <;> simp

private theorem logGamma_deriv {a : ℝ} (ha : 0<a) :
    HasDerivAt (log ∘ Real.Gamma) (ψ a) a := by
  have h := Real.hasDerivAt_Gamma_of_pos ha
  rw [TrGamma.psi,h.deriv]
  exact h.log (Gamma_pos_of_pos ha).ne'

theorem upper_deriv {z : W} (hz : z∈domain) (y : ℝ) :
    HasFDerivAt (upper y) (innerSL ℝ (upperScore y z)) z := by
  have ha : 0<z 2 := by linarith [hz.2.1]
  have hb : 0<z 3 := by linarith [hz.2.2]
  have hw := sub_pos.mpr hz.1
  have h₂ := (pr 2).hasFDerivAt (x:=z)
  have h₃ := (pr 3).hasFDerivAt (x:=z)
  have hW := ((pr 1).hasFDerivAt (x:=z)).sub ((pr 0).hasFDerivAt (x:=z))
  have hG1 := (logGamma_deriv ha).comp_hasFDerivAt z h₂
  have hG2 := (logGamma_deriv hb).comp_hasFDerivAt z h₃
  have hGs := (logGamma_deriv (add_pos ha hb)).comp_hasFDerivAt z (h₂.add h₃)
  have H := ((((hG1.add hG2).sub hGs).neg.sub (((h₂.add h₃).sub_const 1).mul (hW.log hw.ne'))).add
    ((h₂.sub_const 1).mul (logL_deriv y z))).add ((h₃.sub_const 1).mul (logU_deriv y z))
  have he : upper y =ᶠ[𝓝 z] (fun q : W ↦
    -(log (Gamma (q 2))+log (Gamma (q 3))-log (Gamma (q 2+q 3)))-
    (q 2+q 3-1)*log (q 1-q 0)+(q 2-1)*log (L0 y q)+(q 3-1)*log (U0 y q)) := by
    filter_upwards [isOpen_domain.mem_nhds hz] with q hq
    unfold upper
    rw [BetaPrime.logBeta_eq (by linarith [hq.2.1]) (by linarith [hq.2.2])]
  refine (H.congr_of_eventuallyEq he).congr_fderiv ?_
  ext v
  simp [upperScore,PiLp.inner_apply,Fin.sum_univ_four,sub_apply,smul_apply]
  ring

theorem upperScore_deriv {z : W} (hz : z∈domain) (y : ℝ) :
    HasFDerivAt (upperScore y) (upperHessian y z) z := by
  have ha : 0<z 2 := by linarith [hz.2.1]
  have hb : 0<z 3 := by linarith [hz.2.2]
  have hw := sub_pos.mpr hz.1
  have h₂ := (pr 2).hasFDerivAt (x:=z)
  have h₃ := (pr 3).hasFDerivAt (x:=z)
  have hW := ((pr 1).hasFDerivAt (x:=z)).sub ((pr 0).hasFDerivAt (x:=z))
  have hI := (hasDerivAt_inv hw.ne').comp_hasFDerivAt z hW
  have g1 := ((TrGamma.analyticAt_psi ha).differentiableAt.hasDerivAt).comp_hasFDerivAt z h₂
  have g2 := ((TrGamma.analyticAt_psi hb).differentiableAt.hasDerivAt).comp_hasFDerivAt z h₃
  have gs := ((TrGamma.analyticAt_psi (add_pos ha hb)).differentiableAt.hasDerivAt).comp_hasFDerivAt z (h₂.add h₃)
  have hC := (h₂.add h₃).sub_const 1
  have hop (v : W) (i : Fin 4) : (upperHessian y z v) i=(upperHessianMatrix y z *ᵥ v.ofLp) i :=
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((hC.mul hI).sub ((h₂.sub_const 1).mul (LR_deriv y z))).congr_fderiv ?_
    ext v
    change _=(upperHessian y z v) 0
    rw [hop]
    simp [upperHessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_four,sub_apply,smul_apply,← inv_pow]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((hC.neg.mul hI).add ((h₃.sub_const 1).mul (UR_deriv y z))).congr_fderiv ?_
    ext v
    change _=(upperHessian y z v) 1
    rw [hop]
    simp [upperHessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_four,sub_apply,smul_apply,← inv_pow]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine (((gs.sub g1).sub (hW.log hw.ne')).add (logL_deriv y z)).congr_fderiv ?_
    ext v
    change _=(upperHessian y z v) 2
    rw [hop]
    simp [upperHessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_four,sub_apply,smul_apply]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine (((gs.sub g2).sub (hW.log hw.ne')).add (logU_deriv y z)).congr_fderiv ?_
    ext v
    change _=(upperHessian y z v) 3
    rw [hop]
    simp [upperHessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_four,sub_apply,smul_apply]
    ring

theorem clip_truth {d : ℝ} (hd : 0<d) :
    G0 (d/2) d=d ∧ G1 (d/2) d=1 ∧ G2 (d/2) d=0 := by
  have hh : 0<d/2 := half_pos hd
  have hneg : 1-d/(d/2)<0 := by
    rw [sub_neg,lt_div_iff₀ hh,one_mul]
    exact half_lt_self hd
  refine ⟨Frechet.smoothGap_eq hh (half_le_self hd.le),?_,?_⟩
  · rw [G1,(Frechet.smoothGap_hasDerivAt hh d).deriv,Frechet.threeHalf_neg hneg,mul_zero,sub_zero]
  · rw [G2,(Frechet.smoothGap_deriv_hasDerivAt hh d).deriv,Frechet.oneHalf_neg hneg,mul_zero]

theorem clip_at_truth (a b y : ℝ) :
    L0 y (truth a b)=sigmoid y ∧ U0 y (truth a b)=1-sigmoid y ∧
    LR y (truth a b)=1+exp (-y) ∧ UR y (truth a b)=1+exp y ∧
    LR2 y (truth a b)=0 ∧ UR2 y (truth a b)=0 := by
  obtain ⟨hL,hL1,hL2⟩ := clip_truth (sigmoid_pos y)
  obtain ⟨hU,hU1,hU2⟩ := clip_truth (sub_pos.mpr (sigmoid_lt_one y))
  have h1 : L0 y (truth a b)=sigmoid y := by simpa [L0,truth] using hL
  have h2 : U0 y (truth a b)=1-sigmoid y := by simpa [U0,truth] using hU
  refine ⟨h1,h2,?_,?_,?_,?_⟩
  · unfold LR
    rw [h1]
    simp only [truth,PiLp.toLp_apply,Matrix.cons_val_zero,sub_zero,hL1]
    apply (div_eq_iff (sigmoid_pos _).ne').mpr
    exact (sigmoid_inv y).symm
  · unfold UR
    rw [h2]
    have he : (truth a b) 1=1 := rfl
    rw [he,hU1]
    apply (div_eq_iff (sub_pos.mpr (sigmoid_lt_one _)).ne').mpr
    exact (sigmoid_compl_inv y).symm
  · unfold LR2
    rw [h1]
    have he : (truth a b) 0=0 := rfl
    rw [he,sub_zero,hL2,zero_div]
  · unfold UR2
    rw [h2]
    have he : (truth a b) 1=1 := rfl
    rw [he,hU2,zero_div]

theorem upperScore_truth (a b y : ℝ) : upperScore y (truth a b)=score a b y := by
  obtain ⟨hL,hU,hLR,hUR,_,_⟩ := clip_at_truth a b y
  simp only [truth] at hL hU hLR hUR
  ext i
  fin_cases i
  · simp [upperScore,truth,score,hLR]
    ring
  · simp [upperScore,truth,score,hUR]
    ring
  · simp [upperScore,truth,score,shapeScore_zero,hL]
  · simp [upperScore,truth,score,shapeScore_one,hU]

noncomputable def truthMatrix (a b y : ℝ) : Matrix (Fin 4) (Fin 4) ℝ :=
  let c := a+b-1
  let B := deriv ψ (a+b)
  !![c-(a-1)*(1+exp (-y))^2,-c,-exp (-y),1;
    -c,c-(b-1)*(1+exp y)^2,-1,exp y;
    -exp (-y),-1,B-deriv ψ a,B;
    1,exp y,B,B-deriv ψ b]

theorem upperHessian_truth (a b y : ℝ) :
    upperHessianMatrix y (truth a b)=truthMatrix a b y := by
  obtain ⟨hL,hU,hLR,hUR,hLR2,hUR2⟩ := clip_at_truth a b y
  simp only [truth] at hLR hUR hLR2 hUR2
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [upperHessianMatrix,truthMatrix,truth,hLR,hUR,hLR2,hUR2] <;> ring

theorem truthMatrix_symm (a b y : ℝ) (i j : Fin 4) :
    truthMatrix a b y i j=truthMatrix a b y j i := by
  fin_cases i <;> fin_cases j <;> rfl

theorem information_entry {a b : ℝ} (ha : 2<a) (hb : 2<b) (i j : Fin 4) :
    information a b i j=∫ y,score a b y i*score a b y j ∂law a b := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  rw [information,covariance_eq_sub (coordinate_memLp ha hb i) (coordinate_memLp ha hb j),
    coordinate_mean ha hb i,zero_mul,sub_zero]
  rfl

theorem lower_column (a b y : ℝ) (i : Fin 4) :
    truthMatrix a b y i 0=(if i=0 ∨ i=1 then score a b y i else 0)-
      scoreDeriv a b y i*(1+exp (-y)) := by
  have h := sigmoid_inv y
  fin_cases i <;> simp [truthMatrix,score,scoreDeriv]
  · ring
  · rw [exp_neg]
    field_simp [(exp_pos y).ne']
    ring
  · rw [show (1-sigmoid y)*(1+exp (-y))=exp (-y) by nlinarith [h]]
  · nlinarith [h]

theorem upper_column (a b y : ℝ) (i : Fin 4) :
    truthMatrix a b y i 1= -(if i=0 ∨ i=1 then score a b y i else 0)-
      scoreDeriv a b y i*(1+exp y) := by
  have h := sigmoid_compl_inv y
  fin_cases i <;> simp [truthMatrix,score,scoreDeriv]
  · rw [exp_neg]
    field_simp [(exp_pos y).ne']
    ring
  · ring
  · nlinarith [h]
  · nlinarith [h]

theorem column_mean {a b : ℝ} (ha : 2<a) (hb : 2<b) (i : Fin 4) :
    (∫ y,truthMatrix a b y i 0 ∂law a b)= -information a b i 0 ∧
    (∫ y,truthMatrix a b y i 1 ∂law a b)= -information a b i 1 := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  have hi : Integrable (fun y ↦ if i=0 ∨ i=1 then score a b y i else 0) (law a b) := by
    split_ifs
    · exact (coordinate_memLp ha hb i).integrable (by norm_num)
    · exact integrable_zero _ _ _
  have hm : (∫ y,if i=0 ∨ i=1 then score a b y i else 0 ∂law a b)=0 := by
    split_ifs
    · exact coordinate_mean ha hb i
    · simp
  have hL : Integrable (fun y ↦ scoreDeriv a b y i*(1+exp (-y))) (law a b) :=
    (scoreDeriv_memLp ha hb i).integrable_mul ((memLp_const 1).add (exp_memLp ha hb).2)
  have hU : Integrable (fun y ↦ scoreDeriv a b y i*(1+exp y)) (law a b) :=
    (scoreDeriv_memLp ha hb i).integrable_mul ((memLp_const 1).add (exp_memLp ha hb).1)
  constructor
  · simp_rw [lower_column]
    rw [integral_sub hi hL,hm,zero_sub,lower_cross_mean ha hb,information_entry ha hb]
  · simp_rw [upper_column]
    change (∫ y, (-(fun y ↦ if i=0 ∨ i=1 then score a b y i else 0)) y-scoreDeriv a b y i*(1+exp y) ∂law a b)=_
    rw [integral_sub hi.neg hU]
    change (∫ y,-(if i=0 ∨ i=1 then score a b y i else 0) ∂law a b) - _ = _
    rw [integral_neg,hm,neg_zero,zero_sub,upper_cross_mean ha hb,information_entry ha hb]

theorem truthMatrix_entry_mean {a b : ℝ} (ha : 2<a) (hb : 2<b) (i j : Fin 4) :
    (∫ y,truthMatrix a b y i j ∂law a b)= -information a b i j := by
  have hp := betaParam_domain (by linarith : 0<a) (by linarith : 0<b)
  have hsym (i j : Fin 4) : information a b i j=information a b j i := by
    simp [information,covariance_comm]
  fin_cases j
  · exact (column_mean ha hb i).1
  · exact (column_mean ha hb i).2
  · fin_cases i
    · change (∫ y,truthMatrix a b y (0:Fin 4) (2:Fin 4) ∂law a b)= -information a b (0:Fin 4) (2:Fin 4)
      simp_rw [truthMatrix_symm a b _ (0:Fin 4) (2:Fin 4)]
      rw [hsym]
      exact (column_mean ha hb 2).1
    · change (∫ y,truthMatrix a b y (1:Fin 4) (2:Fin 4) ∂law a b)= -information a b (1:Fin 4) (2:Fin 4)
      simp_rw [truthMatrix_symm a b _ (1:Fin 4) (2:Fin 4)]
      rw [hsym]
      exact (column_mean ha hb 2).2
    · have h := ParetoClanJoint.nuisance_entry_mean hp (1:Fin 4) (1:Fin 4)
      exact h
    · have h := ParetoClanJoint.nuisance_entry_mean hp (2:Fin 4) (1:Fin 4)
      exact h
  · fin_cases i
    · change (∫ y,truthMatrix a b y (0:Fin 4) (3:Fin 4) ∂law a b)= -information a b (0:Fin 4) (3:Fin 4)
      simp_rw [truthMatrix_symm a b _ (0:Fin 4) (3:Fin 4)]
      rw [hsym]
      exact (column_mean ha hb 3).1
    · change (∫ y,truthMatrix a b y (1:Fin 4) (3:Fin 4) ∂law a b)= -information a b (1:Fin 4) (3:Fin 4)
      simp_rw [truthMatrix_symm a b _ (1:Fin 4) (3:Fin 4)]
      rw [hsym]
      exact (column_mean ha hb 3).2
    · have h := ParetoClanJoint.nuisance_entry_mean hp (1:Fin 4) (2:Fin 4)
      exact h
    · have h := ParetoClanJoint.nuisance_entry_mean hp (2:Fin 4) (2:Fin 4)
      exact h

theorem ratio_bounds (y : ℝ) (z : W) :
    |LR y z|≤176*(1+exp (-y)) ∧ |LR2 y z|≤256*(1+exp (-y))^2 ∧
    |UR y z|≤176*(1+exp y) ∧ |UR2 y z|≤256*(1+exp y)^2 := by
  obtain ⟨hL,hL2⟩ := LocalRootClip.smoothGap_relative_bounds (half_pos (sigmoid_pos y)) (sigmoid y-z 0)
  obtain ⟨hU,hU2⟩ := LocalRootClip.smoothGap_relative_bounds
    (half_pos (sub_pos.mpr (sigmoid_lt_one y))) (z 1-sigmoid y)
  have h1 : (sigmoid y)⁻¹=1+exp (-y) := by
    rw [sigmoid_def,inv_inv]
  have h2 : (1-sigmoid y)⁻¹=1+exp y := by
    have hu : 1-sigmoid y≠0 := (sub_pos.mpr (sigmoid_lt_one _)).ne'
    apply (inv_eq_iff_eq_inv).mpr
    field_simp [(show 1+exp y≠0 by positivity)]
    nlinarith [sigmoid_compl_inv y]
  refine ⟨?_,?_,?_,?_⟩
  · rw [LR,abs_div,abs_of_pos (L0_pos y z),div_le_iff₀ (L0_pos y z)]
    have he : 88/(sigmoid y/2)=176*(1+exp (-y)) := by rw [← h1]; field_simp [(sigmoid_pos y).ne'] <;> ring
    rw [← he]
    exact hL
  · rw [LR2,abs_div,abs_of_pos (L0_pos y z),div_le_iff₀ (L0_pos y z)]
    have he : 64/(sigmoid y/2)^2=256*(1+exp (-y))^2 := by rw [← h1]; field_simp [(sigmoid_pos y).ne'] <;> ring
    rw [← he]
    exact hL2
  · rw [UR,abs_div,abs_of_pos (U0_pos y z),div_le_iff₀ (U0_pos y z)]
    have he : 88/((1-sigmoid y)/2)=176*(1+exp y) := by rw [← h2]; field_simp [(sub_pos.mpr (sigmoid_lt_one y)).ne'] <;> ring
    rw [← he]
    exact hU
  · rw [UR2,abs_div,abs_of_pos (U0_pos y z),div_le_iff₀ (U0_pos y z)]
    have he : 64/((1-sigmoid y)/2)^2=256*(1+exp y)^2 := by rw [← h2]; field_simp [(sub_pos.mpr (sigmoid_lt_one y)).ne'] <;> ring
    rw [← he]
    exact hU2

theorem coefficients_uniform {K : Set W} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ C≥0,∀ z∈K, |(z 2+z 3-1)*(z 1-z 0)⁻¹^2|≤C ∧ |(z 1-z 0)⁻¹|≤C ∧
      |z 2-1|≤C ∧ |z 3-1|≤C ∧
      |deriv ψ (z 2+z 3)| +|deriv ψ (z 2)| +|deriv ψ (z 3)|≤C := by
  have hc (i : Fin 4) : Continuous (fun z : W ↦ z i) := PiLp.continuous_apply 2 _ i
  have hw : ContinuousOn (fun z : W ↦ (z 1-z 0)⁻¹) K :=
    ((hc 1).sub (hc 0)).continuousOn.inv₀ (fun z hz ↦ (sub_pos.mpr (hKD hz).1).ne')
  have ha : ContinuousOn (fun z : W ↦ z 2-1) K := ((hc 2).sub continuous_const).continuousOn
  have hb : ContinuousOn (fun z : W ↦ z 3-1) K := ((hc 3).sub continuous_const).continuousOn
  have hd (i : Fin 4) (h : ∀ z∈K,0<z i) : ContinuousOn (fun z : W ↦ deriv ψ (z i)) K := by
    intro z hz
    exact ((TrGamma.analyticAt_psi (h z hz)).deriv.continuousAt.comp
      (f:=fun z : W ↦ z i) (hc i).continuousAt).continuousWithinAt
  have hda := hd 2 (fun z hz ↦ by linarith [(hKD hz).2.1])
  have hdb := hd 3 (fun z hz ↦ by linarith [(hKD hz).2.2])
  have hds : ContinuousOn (fun z : W ↦ deriv ψ (z 2+z 3)) K := by
    intro z hz
    have h : 0<z 2+z 3 := by linarith [(hKD hz).2.1,(hKD hz).2.2]
    exact ((TrGamma.analyticAt_psi h).deriv.continuousAt.comp
      (f:=fun z : W ↦ z 2+z 3) ((hc 2).add (hc 3)).continuousAt).continuousWithinAt
  let f (z : W) := |(z 2+z 3-1)*(z 1-z 0)⁻¹^2| +|(z 1-z 0)⁻¹| + |z 2-1| + |z 3-1| +
    (|deriv ψ (z 2+z 3)| +|deriv ψ (z 2)| +|deriv ψ (z 3)|)
  have hf : ContinuousOn f K := by
    unfold f
    exact ((((((hc 2).add (hc 3)).sub continuous_const).continuousOn.mul (hw.pow 2)).abs.add hw.abs).add
      ha.abs |>.add hb.abs).add ((hds.abs.add hda.abs).add hdb.abs)
  obtain ⟨B,hB⟩ := hK.bddAbove_image hf
  refine ⟨max B 0,le_max_right _ _,fun z hz ↦ ?_⟩
  have h := (hB (mem_image_of_mem _ hz)).trans (le_max_left B 0)
  dsimp [f] at h
  refine ⟨?_,?_,?_,?_,?_⟩ <;>
    linarith [abs_nonneg ((z 2+z 3-1)*(z 1-z 0)⁻¹^2),abs_nonneg ((z 1-z 0)⁻¹),
      abs_nonneg (z 2-1),abs_nonneg (z 3-1),abs_nonneg (deriv ψ (z 2+z 3)),
      abs_nonneg (deriv ψ (z 2)),abs_nonneg (deriv ψ (z 3))]

noncomputable def edgeProfile (y : ℝ) := 1+(1+exp (-y))^2+(1+exp y)^2

theorem edgeProfile_integrable {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    Integrable edgeProfile (law a b) := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  have hL : MemLp (fun y : ℝ ↦ 1+exp (-y)) 2 (law a b) := (memLp_const 1).add (exp_memLp ha hb).2
  have hU : MemLp (fun y : ℝ ↦ 1+exp y) 2 (law a b) := (memLp_const 1).add (exp_memLp ha hb).1
  exact ((integrable_const (1:ℝ)).add ((memLp_two_iff_integrable_sq hL.aestronglyMeasurable).mp hL)).add
    ((memLp_two_iff_integrable_sq hU.aestronglyMeasurable).mp hU)

theorem envelope {a b : ℝ} (ha : 2<a) (hb : 2<b)
    {K : Set W} (hK : IsCompact K) (hKD : K⊆domain) :
    ∃ E : ℝ→ℝ, Integrable E (law a b) ∧
      ∀ y z, z∈K → ‖upperHessian y z‖≤E y := by
  obtain ⟨C,hC,hCC⟩ := coefficients_uniform hK hKD
  let B := C+C*(256+176^2)+176
  have hB : 0≤B := by dsimp [B]; positivity
  refine ⟨fun y ↦ 16*(B*edgeProfile y),
    ((edgeProfile_integrable ha hb).const_mul B).const_mul 16,?_⟩
  intro y z hz
  obtain ⟨hA,hw,h2,h3,hψ⟩ := hCC z hz
  obtain ⟨hL,hL2,hU,hU2⟩ := ratio_bounds y z
  let Z := edgeProfile y
  have hZ : 1≤Z := by unfold Z edgeProfile; nlinarith [sq_nonneg (1+exp (-y)),sq_nonneg (1+exp y)]
  have hZ0 : 0≤Z := by linarith
  have hZL : (1+exp (-y))^2≤Z := by unfold Z edgeProfile; nlinarith [sq_nonneg (1+exp y)]
  have hZU : (1+exp y)^2≤Z := by unfold Z edgeProfile; nlinarith [sq_nonneg (1+exp (-y))]
  have hL1 : 1+exp (-y)≤Z := by nlinarith [sq_nonneg (exp (-y)),exp_pos (-y)]
  have hU1 : 1+exp y≤Z := by nlinarith [sq_nonneg (exp y),exp_pos y]
  have hLsq : (LR y z)^2≤176^2*(1+exp (-y))^2 := by
    have h := pow_le_pow_left₀ (abs_nonneg _) hL 2
    rwa [sq_abs,mul_pow] at h
  have hUsq : (UR y z)^2≤176^2*(1+exp y)^2 := by
    have h := pow_le_pow_left₀ (abs_nonneg _) hU 2
    rwa [sq_abs,mul_pow] at h
  have hCz := mul_le_mul_of_nonneg_left hZ hC
  have h00 : |(z 2+z 3-1)*(z 1-z 0)⁻¹^2+(z 2-1)*(LR2 y z-(LR y z)^2)|≤B*Z := by
    calc
      _ ≤ |(z 2+z 3-1)*(z 1-z 0)⁻¹^2| +|z 2-1| * |LR2 y z-(LR y z)^2| := by
        rw [← abs_mul]; exact abs_add_le _ _
      _ ≤ C+C*((256+176^2)*(1+exp (-y))^2) := by
        apply add_le_add hA
        apply mul_le_mul h2 _ (abs_nonneg _) hC
        exact (abs_sub _ _).trans (by rw [abs_of_nonneg (sq_nonneg (LR y z))]; nlinarith only [hL2,hLsq])
      _ ≤ _ := by dsimp [B]; nlinarith [mul_le_mul_of_nonneg_left hZL (by positivity : 0≤C*(256+176^2))]
  have h11 : |(z 2+z 3-1)*(z 1-z 0)⁻¹^2+(z 3-1)*(UR2 y z-(UR y z)^2)|≤B*Z := by
    calc
      _ ≤ |(z 2+z 3-1)*(z 1-z 0)⁻¹^2| +|z 3-1| * |UR2 y z-(UR y z)^2| := by
        rw [← abs_mul]; exact abs_add_le _ _
      _ ≤ C+C*((256+176^2)*(1+exp y)^2) := by
        apply add_le_add hA
        apply mul_le_mul h3 _ (abs_nonneg _) hC
        exact (abs_sub _ _).trans (by rw [abs_of_nonneg (sq_nonneg (UR y z))]; nlinarith only [hU2,hUsq])
      _ ≤ _ := by dsimp [B]; nlinarith [mul_le_mul_of_nonneg_left hZU (by positivity : 0≤C*(256+176^2))]
  have hC' : C≤B*Z := by dsimp [B]; nlinarith [mul_nonneg hC hZ0]
  have h02 : |(z 1-z 0)⁻¹-LR y z|≤B*Z := by
    apply (abs_sub _ _).trans
    dsimp [B]
    nlinarith [mul_nonneg hC hZ0]
  have h13 : |-(z 1-z 0)⁻¹+UR y z|≤B*Z := by
    apply (abs_add_le _ _).trans
    rw [abs_neg]
    dsimp [B]
    nlinarith [mul_nonneg hC hZ0]
  apply GenBetaMoving.matrix_norm_bound _ (mul_nonneg hB hZ0)
  intro i j
  fin_cases i <;> fin_cases j <;> simp [upperHessianMatrix,← inv_pow] <;>
    first
    | exact h00
    | simpa [inv_pow] using h00
    | exact h11
    | simpa [inv_pow] using h11
    | exact h02
    | exact h13
    | exact hA.trans hC'
    | simpa [inv_pow] using hA.trans hC'
    | exact hw.trans hC'
    | simpa [abs_inv] using hw.trans hC'
    | rw [abs_neg]; exact hA.trans hC'
    | rw [abs_neg]; exact hw.trans hC'
    | exact (abs_sub _ _).trans (by linarith [abs_nonneg (deriv ψ (z 2)),abs_nonneg (deriv ψ (z 3))])
    | linarith [abs_nonneg (deriv ψ (z 2)),abs_nonneg (deriv ψ (z 3))]


theorem G0_continuous {h d : ℝ→ℝ} (hh : Continuous h) (hd : Continuous d)
    (hp : ∀ y,0<h y) : Continuous (fun y ↦ G0 (h y) (d y)) := by
  have hZ : Continuous (fun y ↦ 1-d y/h y) := continuous_const.sub (hd.div hh (fun y ↦ (hp y).ne'))
  unfold G0 Frechet.smoothGap
  exact hd.add (hh.mul ((Real.continuous_rpow_const (by norm_num : 0≤(5/2:ℝ))).comp hZ))

theorem G1_continuous {h d : ℝ→ℝ} (hh : Continuous h) (hd : Continuous d)
    (hp : ∀ y,0<h y) : Continuous (fun y ↦ G1 (h y) (d y)) := by
  have he (y : ℝ) : G1 (h y) (d y)=1-(5/2)*(1-d y/h y)^(3/2:ℝ) :=
    (Frechet.smoothGap_hasDerivAt (hp y) _).deriv
  simp_rw [he]
  exact continuous_const.sub (continuous_const.mul
    ((Real.continuous_rpow_const (by norm_num : 0≤(3/2:ℝ))).comp
      (continuous_const.sub (hd.div hh (fun y ↦ (hp y).ne')))))

theorem upperScore_continuous_obs (z : W) : Continuous (fun y ↦ upperScore y z) := by
  have hLh : Continuous (fun y : ℝ ↦ sigmoid y/2) := continuous_sigmoid.div_const 2
  have hLd : Continuous (fun y : ℝ ↦ sigmoid y-z 0) := continuous_sigmoid.sub continuous_const
  have hUh : Continuous (fun y : ℝ ↦ (1-sigmoid y)/2) :=
    (continuous_const.sub continuous_sigmoid).div_const 2
  have hUd : Continuous (fun y : ℝ ↦ z 1-sigmoid y) := continuous_const.sub continuous_sigmoid
  have hL := G0_continuous hLh hLd (fun y ↦ half_pos (sigmoid_pos y))
  have hU := G0_continuous hUh hUd (fun y ↦ half_pos (sub_pos.mpr (sigmoid_lt_one y)))
  have hR_L : Continuous (fun y ↦ LR y z) := (G1_continuous hLh hLd
    (fun y ↦ half_pos (sigmoid_pos y))).div hL (fun y ↦ (L0_pos y z).ne')
  have hR_U : Continuous (fun y ↦ UR y z) := (G1_continuous hUh hUd
    (fun y ↦ half_pos (sub_pos.mpr (sigmoid_lt_one y)))).div hU (fun y ↦ (U0_pos y z).ne')
  have hLog_L : Continuous (fun y ↦ log (L0 y z)) := hL.log (fun y ↦ (L0_pos y z).ne')
  have hLog_U : Continuous (fun y ↦ log (U0 y z)) := hU.log (fun y ↦ (U0_pos y z).ne')
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_const.sub (hR_L.const_mul _)
  · exact continuous_const.add (hR_U.const_mul _)
  · exact continuous_const.add hLog_L
  · exact continuous_const.add hLog_U

theorem truthMatrix_continuous (a b : ℝ) : Continuous (truthMatrix a b) := by
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  fin_cases i <;> fin_cases j <;> simp [truthMatrix] <;> fun_prop

theorem truthHessian_continuous (a b : ℝ) : Continuous (fun y ↦ upperHessian y (truth a b)) := by
  simp_rw [upperHessian,upperHessian_truth]
  have hOp : Continuous (op : Matrix (Fin 4) (Fin 4) ℝ → _) :=
    (op : Matrix (Fin 4) (Fin 4) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  exact hOp.comp (truthMatrix_continuous a b)

theorem mean_hessian {a b : ℝ} (ha : 2<a) (hb : 2<b)
    (hi : Integrable (fun y ↦ upperHessian y (truth a b)) (law a b)) :
    (∫ y,upperHessian y (truth a b) ∂law a b) = -op (information a b) := by
  apply (op).symm.injective
  rw [map_neg]
  change (op).symm (∫ y,upperHessian y (truth a b) ∂law a b) = -(op).symm (op (information a b))
  rw [(op).symm_apply_apply]
  ext i j
  let v : W := EuclideanSpace.single j 1
  let ev : (W→L[ℝ] W)→L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ W v)
  have he (M : Matrix (Fin 4) (Fin 4) ℝ) : ev (op M)=M i j := by
    change (op M v) i=M i j
    rw [show (op M v) i=(M *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  rw [← he ((op).symm (∫ y,upperHessian y (truth a b) ∂law a b)),
    (op).apply_symm_apply,← ev.integral_comp_comm hi]
  simp only [Function.comp_def,upperHessian,upperHessian_truth,he,Matrix.neg_apply]
  exact truthMatrix_entry_mean ha hb i j

theorem localData_nonempty {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    Nonempty (RelativeScoreLLN.LocalData (law a b) (interiorPoint ha hb)
      upper upperScore (fun y ↦ upperHessian y (truth a b))) := by
  let z := truth a b
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_domain.mem_nhds (truth_mem ha hb))
  let ρ := r/2
  have hρ : 0<ρ := half_pos hr
  have hD : Metric.closedBall z ρ⊆domain := by
    intro q hq
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt (half_lt_self hr)))
  obtain ⟨E,hEi,hB⟩ := envelope ha hb (isCompact_closedBall z ρ) hD
  have hzt : z∈Metric.closedBall z ρ := Metric.mem_closedBall_self hρ.le
  have hHm := (truthHessian_continuous a b).measurable
  refine ⟨⟨ρ,hρ,hD,fun y q hq ↦ upper_deriv (hD hq) y,
    fun y q hq ↦ (upperScore_deriv (hD hq) y).continuousAt.continuousWithinAt,
    fun q _ ↦ (upperScore_continuous_obs q).measurable,
    hHm,hEi.mono' hHm.aestronglyMeasurable (ae_of_all _ fun y ↦ hB y z hzt),
    ae_of_all _ fun y ↦ upperScore_deriv (truth_mem ha hb) y,
    E,hEi,?_⟩⟩
  exact ae_of_all _ fun y q hq ↦
    Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
      (fun w hw ↦ (upperScore_deriv (hD hw) y).hasFDerivWithinAt)
      (fun w hw ↦ hB y w hw) (convex_closedBall _ _) hzt hq

noncomputable def localData {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    RelativeScoreLLN.LocalData (law a b) (interiorPoint ha hb) upper upperScore
      (fun y ↦ upperHessian y (truth a b)) := Classical.choice (localData_nonempty ha hb)

theorem upperScoreMoments {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    ScoreMoments (law a b) (fun y ↦ upperScore y (truth a b)) (information a b) := by
  simp_rw [upperScore_truth]
  exact scoreMoments ha hb

theorem upperMeanHessian {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    (∫ y,upperHessian y (truth a b) ∂law a b)= -op (information a b) :=
  mean_hessian ha hb (localData ha hb).integrable_hessian
end Asymptotics.NSBetaJoint
end
