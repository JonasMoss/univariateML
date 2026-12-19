module

public import Asymptotics.Families.GammaFaceScore

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory RealInnerProductSpace Matrix
open scoped InnerProductSpace Matrix ENNReal

namespace Asymptotics.GammaFace

noncomputable section

abbrev Nuisance := TrGamma.Parameter

def logObs (y : ℝ) (p : Nuisance) : ℝ := p 1*(y-log (p 2))

theorem logObs_memLp {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    MemLp (fun y ↦ logObs y p) 2 (TrGamma.law p) := by
  let := TrGamma.law_isProbabilityMeasure hp
  have h : MemLp (fun y : ℝ ↦ y) 2 (TrGamma.law p) := by
    simpa using memLp_of_mem_interior_integrableExpSet
      (TrGamma.expSet_interior hp (t := 0) (by simpa using hp.1)) (2:NNReal)
  exact (h.sub (memLp_const _)).const_mul _

theorem logPower_integrable {p : Nuisance} (hp : p ∈ TrGamma.domain) (n : ℕ) :
    Integrable (fun y ↦ poweredObs y p^n*logObs y p) (TrGamma.law p) :=
  (poweredObs_memLp hp n).integrable_mul (logObs_memLp hp)

theorem log_moment_zero {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, logObs y p ∂TrGamma.law p) = Special.psi (p 0) := by
  simpa [logObs,Gamma_pos_of_pos hp.1 |>.ne'] using log_power_moment hp 0

theorem log_moment_one {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, poweredObs y p*logObs y p ∂TrGamma.law p) =
      p 0*Special.psi (p 0)+1 := by
  have he := log_power_moment hp 1
  simp only [Nat.cast_one,pow_one] at he
  change (∫ y, poweredObs y p*logObs y p ∂TrGamma.law p) = _ at he
  rw [he,Gamma_add_one hp.1.ne',mul_div_cancel_right₀ _ (Gamma_pos_of_pos hp.1).ne',
    psi_add_one hp.1]
  field_simp [hp.1.ne']

theorem log_moment_two {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, poweredObs y p^2*logObs y p ∂TrGamma.law p) =
      p 0*(p 0+1)*Special.psi (p 0)+2*p 0+1 := by
  have he := log_power_moment hp 2
  change (∫ y, poweredObs y p^2*logObs y p ∂TrGamma.law p) =
    Gamma (p 0+2)/Gamma (p 0)*Special.psi (p 0+2) at he
  rw [he,show p 0+2=p 0+1+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+1 ≠ 0),
    Gamma_add_one hp.1.ne',psi_add_one (by linarith [hp.1] : 0 < p 0+1),psi_add_one hp.1]
  field_simp [hp.1.ne',Gamma_pos_of_pos hp.1 |>.ne',show p 0+1 ≠ 0 by linarith [hp.1]]
  ring

theorem log_moment_three {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, poweredObs y p^3*logObs y p ∂TrGamma.law p) =
      p 0*(p 0+1)*(p 0+2)*Special.psi (p 0)+3*p 0^2+6*p 0+2 := by
  have he := log_power_moment hp 3
  change (∫ y, poweredObs y p^3*logObs y p ∂TrGamma.law p) =
    Gamma (p 0+3)/Gamma (p 0)*Special.psi (p 0+3) at he
  rw [he,show p 0+3=p 0+2+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+2 ≠ 0),
    psi_add_one (by linarith [hp.1] : 0 < p 0+2),
    show p 0+2=p 0+1+1 by ring,Gamma_add_one (by linarith [hp.1] : p 0+1 ≠ 0),
    Gamma_add_one hp.1.ne',psi_add_one (by linarith [hp.1] : 0 < p 0+1),psi_add_one hp.1]
  field_simp [hp.1.ne',Gamma_pos_of_pos hp.1 |>.ne',
    show p 0+1 ≠ 0 by linarith [hp.1],show p 0+1+1 ≠ 0 by linarith [hp.1]]
  ring

theorem transverse_log_moment {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, transverseScore y p*logObs y p ∂TrGamma.law p) = 1/2 := by
  let := TrGamma.law_isProbabilityMeasure hp
  let k := p 0
  let C := k*(k-1)/2
  have h0 := (logObs_memLp hp).integrable (by norm_num)
  have h1 := logPower_integrable hp 1
  have h2 := logPower_integrable hp 2
  simp only [pow_one] at h1
  have he (y : ℝ) : transverseScore y p*logObs y p =
      (1/2)*(poweredObs y p^2*logObs y p)-k*(poweredObs y p*logObs y p)+C*logObs y p := by
    unfold transverseScore
    dsimp [C,k]
    ring
  have hA : Integrable (fun y ↦ (1/2)*(poweredObs y p^2*logObs y p)-
      k*(poweredObs y p*logObs y p)) (TrGamma.law p) :=
    (h2.const_mul _).sub (h1.const_mul _)
  simp_rw [he]
  rw [integral_add hA (h0.const_mul _),integral_sub (h2.const_mul _) (h1.const_mul _)]
  simp only [integral_const_mul]
  rw [log_moment_two hp,log_moment_one hp,log_moment_zero hp]
  dsimp [C,k]
  ring

theorem transverse_power_moment {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, transverseScore y p*poweredObs y p ∂TrGamma.law p) = p 0 := by
  let := TrGamma.law_isProbabilityMeasure hp
  let k := p 0
  let C := k*(k-1)/2
  have h1 := (poweredObs_memLp hp 1).integrable (by norm_num)
  have h2 := (poweredObs_memLp hp 2).integrable (by norm_num)
  have h3 := (poweredObs_memLp hp 3).integrable (by norm_num)
  simp only [pow_one] at h1
  have he (y : ℝ) : transverseScore y p*poweredObs y p =
      (1/2)*poweredObs y p^3-k*poweredObs y p^2+C*poweredObs y p := by
    unfold transverseScore
    dsimp [C,k]
    ring
  have hA : Integrable (fun y ↦ (1/2)*poweredObs y p^3-k*poweredObs y p^2)
      (TrGamma.law p) := (h3.const_mul _).sub (h2.const_mul _)
  simp_rw [he]
  rw [integral_add hA (h1.const_mul _),integral_sub (h3.const_mul _) (h2.const_mul _)]
  simp only [integral_const_mul]
  rw [gamma_moment_three hp,gamma_moment_two hp,gamma_moment_one hp]
  dsimp [C,k]
  ring

theorem transverse_power_log_moment {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, transverseScore y p*poweredObs y p*logObs y p ∂TrGamma.law p) =
      p 0*Special.psi (p 0)+3*p 0/2+1 := by
  let := TrGamma.law_isProbabilityMeasure hp
  let k := p 0
  let C := k*(k-1)/2
  have h1 := logPower_integrable hp 1
  have h2 := logPower_integrable hp 2
  have h3 := logPower_integrable hp 3
  simp only [pow_one] at h1
  have he (y : ℝ) : transverseScore y p*poweredObs y p*logObs y p =
      (1/2)*(poweredObs y p^3*logObs y p)-k*(poweredObs y p^2*logObs y p)+
        C*(poweredObs y p*logObs y p) := by
    unfold transverseScore
    dsimp [C,k]
    ring
  have hA : Integrable (fun y ↦ (1/2)*(poweredObs y p^3*logObs y p)-
      k*(poweredObs y p^2*logObs y p)) (TrGamma.law p) :=
    (h3.const_mul _).sub (h2.const_mul _)
  simp_rw [he]
  rw [integral_add hA (h1.const_mul _),integral_sub (h3.const_mul _) (h2.const_mul _)]
  simp only [integral_const_mul]
  rw [log_moment_three hp,log_moment_two hp,log_moment_one hp]
  dsimp [C,k]
  ring

def mixedScore (y : ℝ) (p : Nuisance) : Nuisance :=
  let Y := poweredObs y p
  WithLp.toLp 2 ![-Y+p 0-1/2,
    (Y-p 0)*Y*(y-log (p 2)),
    -(p 1/p 2)*(Y-p 0)*Y]

theorem transverse_hasFDerivAt {p : Nuisance} (hp : p ∈ TrGamma.domain) (y : ℝ) :
    HasFDerivAt (transverseScore y) (innerSL ℝ (mixedScore y p)) p := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have h2 := (pr 2).hasFDerivAt (x := p)
  have he := (h1.mul ((h2.log hp.2.2.ne').const_sub y)).exp
  have h := (((he.pow 2).const_mul (1/2)).sub (h0.mul he)).add
    ((h0.mul (h0.sub_const 1)).const_mul (1/2))
  have heq : (fun r : Nuisance ↦ (1/2)*(poweredObs y r)^2-r 0*poweredObs y r+
      (1/2)*(r 0*(r 0-1))) = transverseScore y := by
    funext r; unfold transverseScore; ring
  rw [← heq]
  refine h.congr_fderiv ?_
  ext v
  simp [mixedScore,poweredObs,PiLp.inner_apply,Fin.sum_univ_three,sub_apply,smul_apply,pr]
  ring

theorem mixed_mean {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, mixedScore y p 0 ∂TrGamma.law p) = -1/2 ∧
    (∫ y, mixedScore y p 1 ∂TrGamma.law p) =
        (p 0*Special.psi (p 0)+p 0+1)/p 1 ∧
    (∫ y, mixedScore y p 2 ∂TrGamma.law p) = -(p 1*p 0/p 2) := by
  let := TrGamma.law_isProbabilityMeasure hp
  have h1 := (poweredObs_memLp hp 1).integrable (by norm_num)
  have h2 := (poweredObs_memLp hp 2).integrable (by norm_num)
  simp only [pow_one] at h1
  have hl1 := logPower_integrable hp 1
  have hl2 := logPower_integrable hp 2
  simp only [pow_one] at hl1
  refine ⟨?_,?_,?_⟩
  · have he (y : ℝ) : mixedScore y p 0 = -poweredObs y p+(p 0-1/2) := by
      change -poweredObs y p+p 0-1/2 = _
      ring
    simp_rw [he]
    have hn : Integrable (fun y ↦ -poweredObs y p) (TrGamma.law p) := h1.neg
    rw [integral_add hn (integrable_const _),integral_neg,gamma_moment_one hp,
      integral_const,probReal_univ,one_smul]
    ring
  · have he (y : ℝ) : mixedScore y p 1 =
      (poweredObs y p^2*logObs y p-p 0*(poweredObs y p*logObs y p))/p 1 := by
      change (poweredObs y p-p 0)*poweredObs y p*(y-log (p 2)) = _
      unfold logObs
      field_simp [hp.2.1.ne'] <;> ring
    simp_rw [he]
    rw [integral_div,integral_sub hl2 (hl1.const_mul _),integral_const_mul,
      log_moment_two hp,log_moment_one hp]
    congr 1
    ring
  · have he (y : ℝ) : mixedScore y p 2 =
      -(p 1/p 2)*(poweredObs y p^2-p 0*poweredObs y p) := by
      change -(p 1/p 2)*(poweredObs y p-p 0)*poweredObs y p = _
      ring
    simp_rw [he]
    rw [integral_const_mul,integral_sub h2 (h1.const_mul _),integral_const_mul,
      gamma_moment_two hp,gamma_moment_one hp]
    ring

theorem cross_score_product {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    (∫ y, transverseScore y p*TrGamma.score y p 0 ∂TrGamma.law p) = 1/2 ∧
    (∫ y, transverseScore y p*TrGamma.score y p 1 ∂TrGamma.law p) =
        -(p 0*Special.psi (p 0)+p 0+1)/p 1 ∧
    (∫ y, transverseScore y p*TrGamma.score y p 2 ∂TrGamma.law p) = p 1*p 0/p 2 := by
  let := TrGamma.law_isProbabilityMeasure hp
  let T := fun y ↦ transverseScore y p
  let Y := fun y ↦ poweredObs y p
  let W := fun y ↦ logObs y p
  have hT := (transverse_memLp hp).integrable (by norm_num)
  have hTY : Integrable (fun y ↦ T y*Y y) (TrGamma.law p) := by
    have h := poweredObs_memLp hp 1
    simp only [pow_one] at h
    exact (transverse_memLp hp).integrable_mul h
  have hTW : Integrable (fun y ↦ T y*W y) (TrGamma.law p) :=
    (transverse_memLp hp).integrable_mul (logObs_memLp hp)
  have hTYW : Integrable (fun y ↦ T y*Y y*W y) (TrGamma.law p) := by
    let C := p 0*(p 0-1)/2
    have he (y : ℝ) : T y*Y y*W y =
        (1/2)*(poweredObs y p^3*logObs y p)-p 0*(poweredObs y p^2*logObs y p)+
        C*(poweredObs y p*logObs y p) := by
      dsimp [T,Y,W,C,transverseScore]; ring
    simp_rw [he]
    have h1 := logPower_integrable hp 1
    simp only [pow_one] at h1
    exact (((logPower_integrable hp 3).const_mul _).sub
      ((logPower_integrable hp 2).const_mul _)).add (h1.const_mul _)
  refine ⟨?_,?_,?_⟩
  · have he (y : ℝ) : T y*TrGamma.score y p 0 = T y*W y-Special.psi (p 0)*T y := by
      change T y*(W y-Special.psi (p 0)) = _
      ring
    change (∫ y, T y*TrGamma.score y p 0 ∂TrGamma.law p) = _
    simp_rw [he]
    rw [integral_sub hTW (hT.const_mul _),integral_const_mul]
    change (∫ y, transverseScore y p*logObs y p ∂TrGamma.law p)-
      Special.psi (p 0)*(∫ y, transverseScore y p ∂TrGamma.law p) = _
    rw [transverse_log_moment hp,transverse_mean hp]
    ring
  · have he (y : ℝ) : T y*TrGamma.score y p 1 =
      (T y+p 0*(T y*W y)-T y*Y y*W y)/p 1 := by
      change T y*(1/p 1+(p 0-Y y)*(y-log (p 2))) = _
      dsimp [W,logObs]
      field_simp [hp.2.1.ne'] <;> ring
    change (∫ y, T y*TrGamma.score y p 1 ∂TrGamma.law p) = _
    simp_rw [he]
    have hA : Integrable (fun y ↦ T y+p 0*(T y*W y)) (TrGamma.law p) :=
      hT.add (hTW.const_mul _)
    rw [integral_div,integral_sub hA hTYW,integral_add hT (hTW.const_mul _),integral_const_mul]
    change ((∫ y, transverseScore y p ∂TrGamma.law p)+p 0*
      (∫ y, transverseScore y p*logObs y p ∂TrGamma.law p)-
      (∫ y, transverseScore y p*poweredObs y p*logObs y p ∂TrGamma.law p))/p 1 = _
    rw [transverse_mean hp,transverse_log_moment hp,transverse_power_log_moment hp]
    congr 1
    ring
  · have he (y : ℝ) : T y*TrGamma.score y p 2 =
      (p 1/p 2)*(T y*Y y-p 0*T y) := by
      change T y*(p 1*(Y y-p 0)/p 2) = _
      ring
    change (∫ y, T y*TrGamma.score y p 2 ∂TrGamma.law p) = _
    simp_rw [he]
    rw [integral_const_mul,integral_sub hTY (hT.const_mul _),integral_const_mul]
    change (p 1/p 2)*((∫ y, transverseScore y p*poweredObs y p ∂TrGamma.law p)-
      p 0*(∫ y, transverseScore y p ∂TrGamma.law p)) = _
    rw [transverse_power_moment hp,transverse_mean hp]
    ring

theorem mixed_information_identity {p : Nuisance} (hp : p ∈ TrGamma.domain) (i : Fin 3) :
    (∫ y, mixedScore y p i ∂TrGamma.law p) =
      -(∫ y, transverseScore y p*TrGamma.score y p i ∂TrGamma.law p) := by
  have h := mixed_mean hp
  have h' := cross_score_product hp
  fin_cases i
  · change (∫ y, mixedScore y p 0 ∂TrGamma.law p) = -(∫ y, transverseScore y p*TrGamma.score y p 0 ∂TrGamma.law p)
    rw [h.1,h'.1]; ring
  · change (∫ y, mixedScore y p 1 ∂TrGamma.law p) = -(∫ y, transverseScore y p*TrGamma.score y p 1 ∂TrGamma.law p)
    rw [h.2.1,h'.2.1]; ring
  · change (∫ y, mixedScore y p 2 ∂TrGamma.law p) = -(∫ y, transverseScore y p*TrGamma.score y p 2 ∂TrGamma.law p)
    rw [h.2.2,h'.2.2]


end
end Asymptotics.GammaFace
