module

public import Asymptotics.Families.BNBinomNegativeBinomialFace
public import Asymptotics.Families.BNBinomLocal
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.PSeries
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.Analysis.Calculus.ParametricIntegral
import all UnivariateML.Family.Base8bBNBinom
import all Asymptotics.Families.NbinomHeldProb
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology RealInnerProductSpace InnerProductSpace MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators
open scoped InnerProductSpace
open scoped ContDiff

namespace Asymptotics.BNBinomNegativeBinomialFace
noncomputable section
local notation "V" => EuclideanSpace ℝ (Fin 3)
open UnivariateML.Base8bBNBinom

def seamZero (p : V) : ℝ :=
  -p 0*log (1+p 1)+GammaRatioSeam.ratioExt (p 0) (p 2)-
    GammaRatioSeam.ratioExt (p 0) (p 2/(1+p 1))

def seamStep (j : ℕ) (p : V) : ℝ :=
  log (p 0+j)+log (p 1+p 2*j)-log (1+p 1+p 2*(p 0+j))-log ((j:ℝ)+1)

def extLog (k : ℕ) (p : V) : ℝ :=
  seamZero p+∑ j∈Finset.range k,seamStep j p

theorem seamZero_eq {p : V} (hp : p∈domain) : logDensity 0 p=seamZero p := by
  have hr : 0<p 0 := hp.1
  have hq : 0<p 1 := hp.2.1
  have hs : 0<1+p 1 := by positivity
  by_cases ht : p 2=0
  · rw [face_logDensity ht]
    unfold NbinomRegular.logDensity NbinomHeldProb.logMass seamZero
    simp [ht,nbParam,GammaRatioSeam.ratioExt_zero,log_inv]
  · have ht' : 0<p 2 := lt_of_le_of_ne hp.2.2 (Ne.symm ht)
    have ha : 0<(p 2)⁻¹ := inv_pos.mpr ht'
    have hb : 0<p 1/p 2 := div_pos hq ht'
    unfold logDensity mass seamZero
    rw [if_neg ht]
    simp only [gammaMass,Finset.range_zero,Finset.prod_empty,mul_one]
    have hG {z : ℝ} (hz : 0<z) : Gamma z≠0 := (Gamma_pos_of_pos hz).ne'
    rw [log_div (mul_ne_zero (hG (by positivity)) (hG (by positivity)))
      (mul_ne_zero (hG ha) (hG (by positivity))),
      log_mul (hG (by positivity)) (hG (by positivity)),log_mul (hG ha) (hG (by positivity))]
    rw [GammaRatioSeam.ratioExt_identity hr ht',GammaRatioSeam.ratioExt_identity hr (div_pos ht' hs)]
    have he : (p 2/(1+p 1))⁻¹=(p 2)⁻¹+p 1/p 2 := by field_simp
    rw [he]
    have he' : (p 2)⁻¹+p 1/p 2=(p 2)⁻¹*(1+p 1) := by ring
    rw [he',log_mul ha.ne' hs.ne']
    rw [← he']
    ring

theorem logDensity_succ {p : V} (hp : p∈domain) (k : ℕ) :
    logDensity (k+1) p=logDensity k p+seamStep k p := by
  have h := step_eq hp k
  have hm := mass_pos hp k
  have hmp := mass_pos hp (k+1)
  have hk : 0<(k:ℝ)+1 := by positivity
  have hr := hp.1
  have hq := hp.2.1
  have ht := hp.2.2
  have hd : 0<1+p 1+p 2*(p 0+k) := by positivity
  have hn : 0<p 1+p 2*k := by positivity
  have hnr : 0<p 0+k := by positivity
  have he : mass p (k+1)=mass p k*((p 0+k)*(p 1+p 2*k)/(1+p 1+p 2*(p 0+k))/((k:ℝ)+1)) := by
    unfold step at h
    field_simp [hm.ne',hk.ne',hd.ne'] at h ⊢
    nlinarith only [h]
  unfold logDensity seamStep
  rw [he,log_mul hm.ne' (by positivity), log_div (by positivity) hk.ne',
    log_div (by positivity) hd.ne',log_mul hnr.ne' hn.ne']

theorem extLog_eq {p : V} (hp : p∈domain) (k : ℕ) : extLog k p=logDensity k p := by
  induction k with
  | zero => simpa [extLog] using (seamZero_eq hp).symm
  | succ k ih =>
    rw [logDensity_succ hp]
    unfold extLog at ih ⊢
    rw [Finset.sum_range_succ]
    linarith

theorem seamZero_contDiffAt {p : V} (hp : p∈domain) : ContDiffAt ℝ 2 seamZero p := by
  have hr := hp.1
  have hq := hp.2.1
  have ht := hp.2.2
  have h₁ := GammaRatioSeam.contDiffAt_ratioExt (p 0,p 2) (by positivity)
  have h₂ := GammaRatioSeam.contDiffAt_ratioExt (p 0,p 2/(1+p 1)) (by positivity)
  have hcoord (i : Fin 3) : ContDiffAt ℝ 2 (fun z : V ↦ z i) p :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).contDiff.contDiffAt
  unfold seamZero
  have ha : ContDiffAt ℝ 2 (fun z : V ↦ (z 0,z 2)) p := by fun_prop
  have hb : ContDiffAt ℝ 2 (fun z : V ↦ (z 0,z 2/(1+z 1))) p := by fun_prop (disch := positivity)
  have h1 := h₁.comp p ha
  have h2 := h₂.comp p hb
  have h0 : ContDiffAt ℝ 2 (fun z : V ↦ -z 0*log (1+z 1)) p := by fun_prop (disch := positivity)
  exact (h0.add h1).sub h2

theorem seamStep_contDiffAt {p : V} (hp : p∈domain) (j : ℕ) : ContDiffAt ℝ 2 (seamStep j) p := by
  have hr := hp.1
  have hq := hp.2.1
  have ht := hp.2.2
  have hcoord (i : Fin 3) : ContDiffAt ℝ 2 (fun z : V ↦ z i) p :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).contDiff.contDiffAt
  unfold seamStep
  fun_prop (disch := positivity)

theorem extLog_contDiffAt {p : V} (hp : p∈domain) (k : ℕ) : ContDiffAt ℝ 2 (extLog k) p := by
  induction k with
  | zero =>
    have he : extLog 0=seamZero := by funext q; simp [extLog]
    rw [he]
    exact seamZero_contDiffAt hp
  | succ k ih =>
    have he : extLog (k+1)=fun q ↦ extLog k q+seamStep k q := by
      funext q
      simp [extLog,Finset.sum_range_succ,add_assoc]
    rw [he]
    exact ih.add (seamStep_contDiffAt hp k)

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

def score (k : ℕ) (p : V) : V := gradient (extLog k) p
def hessian (k : ℕ) (p : V) : V →L[ℝ] V := fderiv ℝ (score k) p

theorem score_deriv {p : V} (hp : p∈domain) (k : ℕ) :
    HasFDerivAt (extLog k) (innerSL ℝ (score k p)) p := by
  have h := (extLog_contDiffAt hp k).differentiableAt (by norm_num) |>.hasFDerivAt
  convert h using 1
  ext v
  change toDual ℝ V ((toDual ℝ V).symm (fderiv ℝ (extLog k) p)) v = _
  rw [LinearIsometryEquiv.apply_symm_apply]

theorem seamStep_deriv {p : V} (hp : p∈domain) (j : ℕ) :
    HasFDerivAt (seamStep j)
      ((p 0+j)⁻¹ • pr 0 + (p 1+p 2*j)⁻¹ • (pr 1+(j:ℝ) • pr 2) -
      (1+p 1+p 2*(p 0+j))⁻¹ • (pr 1+p 2 • pr 0+(p 0+j) • pr 2)) p := by
  have hr := hp.1
  have hq := hp.2.1
  have ht := hp.2.2
  have ha := ((pr 0).hasFDerivAt (x:=p)).add_const (j:ℝ)
  have hb := ((pr 1).hasFDerivAt (x:=p)).add (((pr 2).hasFDerivAt (x:=p)).mul_const (j:ℝ))
  have hc := (((pr 1).hasFDerivAt (x:=p)).const_add 1).add (((pr 2).hasFDerivAt (x:=p)).mul ha)
  have h := ((ha.log (by positivity : p 0+(j:ℝ)≠0)).add
    (hb.log (by positivity : p 1+p 2*j≠0))).sub (hc.log (by positivity : 1+p 1+p 2*(p 0+j)≠0))
  apply (h.sub_const (log ((j:ℝ)+1))).congr_fderiv
  ext v
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.sub_apply,
    ContinuousLinearMap.smul_apply,smul_eq_mul,PiLp.proj_apply,Pi.add_apply,Pi.mul_apply]
  ring

theorem score_step_inner {p : V} (hp : p∈domain) (j : ℕ) (v : V) :
    ⟪score (j+1) p,v⟫_ℝ-⟪score j p,v⟫_ℝ =
      v 0/(p 0+j)+(v 1+(j:ℝ)*v 2)/(p 1+p 2*j)-
      (v 1+p 2*v 0+(p 0+j)*v 2)/(1+p 1+p 2*(p 0+j)) := by
  have h := (score_deriv hp j).add (seamStep_deriv hp j)
  have he : extLog (j+1)=extLog j+seamStep j := by
    funext q
    simp [extLog,Finset.sum_range_succ,add_assoc,Pi.add_apply]
  rw [← he] at h
  have hh := congrArg (fun f : V→L[ℝ]ℝ ↦ f v) ((score_deriv hp (j+1)).unique h)
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.sub_apply,ContinuousLinearMap.smul_apply,
    smul_eq_mul,PiLp.proj_apply] at hh
  change ⟪score (j+1) p,v⟫_ℝ = ⟪score j p,v⟫_ℝ + _ at hh
  rw [hh]
  simp [div_eq_mul_inv]
  ring

theorem score_projection_constant {r q : ℝ} (hr : 0<r) (hq : 0<q) {v : V}
    (hv : ∀ k : ℕ, ⟪score k (truth r q),v⟫_ℝ=⟪score 0 (truth r q),v⟫_ℝ) :
    v=0 := by
  have hs (j : ℕ) : v 0/(r+j)+v 1/(q*(1+q))+
      ((j:ℝ)-r*q)*v 2/(q*(1+q))=0 := by
    have h := score_step_inner (truth_mem hr hq) j v
    rw [hv (j+1),hv j,sub_self] at h
    change 0=v 0/(r+j)+(v 1+(j:ℝ)*v 2)/(q+0*j)-
      (v 1+0*v 0+(r+j)*v 2)/(1+q+0*(r+j)) at h
    simp only [zero_mul,add_zero,zero_add] at h
    field_simp (disch := positivity) at h ⊢
    linear_combination -h
  have hpoly (j : ℕ) : v 0*q*(1+q)+v 1*(r+j)+((j:ℝ)-r*q)*v 2*(r+j)=0 := by
    have h := hs j
    field_simp (disch := positivity) at h
    linear_combination h
  have h0 := hpoly 0
  have h1 := hpoly 1
  have h2 := hpoly 2
  norm_num at h0 h1 h2
  have hv2 : v 2=0 := by linear_combination (h2-2*h1+h0)/2
  simp only [hv2,mul_zero,zero_mul,neg_zero,add_zero] at h0 h1
  have hv1 : v 1=0 := by linear_combination h1-h0
  rw [hv1,zero_mul,add_zero] at h0
  have hv0 : v 0=0 := ((mul_eq_zero.mp h0).resolve_right (by positivity) |> mul_eq_zero.mp).resolve_right hq.ne'
  ext i
  fin_cases i <;> assumption

theorem held_beta_mass_swap (k : ℕ) (r a b : ℝ) :
    gammaMass k b a r=gammaMass k r a b := gammaMass_swap k r a b


theorem mass_le_one {p : V} (hp : p∈domain) (k : ℕ) : mass p k≤1 := by
  have h := mass_normalized hp
  exact h.summable.le_tsum k (fun i _ ↦ (mass_pos hp i).le) |>.trans_eq h.tsum_eq

/-- Arbitrarily strong polynomial tail envelope in a sufficiently small
positive inverse-shape collar. It is uniform over the two nuisance coordinates. -/
theorem polynomial_tail (R : ℝ) (hR : 1≤R) (m : ℕ) :
    ∃ δ>0, ∃ C>0, ∀ p∈domain, p 0≤R → p 1≤R → p 2≤δ →
      ∀ k : ℕ, mass p k≤C/((k:ℝ)+1)^m := by
  let B : ℝ := (m:ℝ)+R+1
  have hB : 0<B := by dsimp [B]; positivity
  let δ := 1/(2*B)
  have hδ : 0<δ := by positivity
  obtain ⟨N,hN⟩ := exists_nat_gt (2*B*(1+R))
  let C := ((N:ℝ)+1)^m
  have hC : 0<C := by positivity
  refine ⟨δ,hδ,C,hC,?_⟩
  intro p hp hr hq ht
  have hp₀ := hp.1
  have hp₁ := hp.2.1
  have hp₂ := hp.2.2
  have hratio (k : ℕ) (hk : N≤k) :
      step p k/((k:ℝ)+1)≤(((k:ℝ)+1)/((k:ℝ)+2))^m := by
    let x : ℝ := k
    have hx : 0≤x := Nat.cast_nonneg k
    have hxN : (N:ℝ)≤x := by dsimp [x]; exact_mod_cast hk
    have hxB : 2*B*(1+R)≤x := hN.le.trans hxN
    have hd : 0<1+p 1+p 2*x := by positivity
    have hd' : 0<1+p 1+p 2*(p 0+x) := by positivity
    have hδx : p 2*x≤δ*x := mul_le_mul_of_nonneg_right ht hx
    have hxdiv : 1+R+δ*x≤(x+1)/B := by
      dsimp [δ] at hδx ⊢
      apply (le_div_iff₀ hB).mpr
      have hh : 1/(2*B)*x*B=x/2 := by field_simp
      nlinarith only [hxB,hh]
    have hD : 1+p 1+p 2*x≤(x+1)/B := by linarith
    have hInv : B/(x+1)≤(1+p 1+p 2*x)⁻¹ := by
      apply (div_le_iff₀ (by positivity : 0<x+1)).mpr
      rw [mul_comm,← div_eq_mul_inv,le_div_iff₀ hd]
      simpa [mul_comm] using (le_div_iff₀ hB).mp hD
    have hb : (p 1+p 2*x)/(1+p 1+p 2*x)≤1-B/(x+1) := by
      have he : (p 1+p 2*x)/(1+p 1+p 2*x)=1-(1+p 1+p 2*x)⁻¹ := by field_simp <;> ring
      rw [he]
      exact sub_le_sub_left hInv 1
    have hfirst : (p 0+x)/(x+1)≤(R+x)/(x+1) :=
      div_le_div_of_nonneg_right (by linarith) (by positivity)
    have hf : 0≤(p 0+x)/(x+1) := by positivity
    have hb0 : 0≤(p 1+p 2*x)/(1+p 1+p 2*x) := by positivity
    have hfrac : step p k/((k:ℝ)+1)≤(R+x)/(x+1)*(1-B/(x+1)) := by
      calc
        _ ≤ (p 0+x)/(x+1)*((p 1+p 2*x)/(1+p 1+p 2*x)) := by
          unfold step
          change (p 0+x)*(p 1+p 2*x)/(1+p 1+p 2*(p 0+x))/(x+1)≤_
          rw [show (p 0+x)/(x+1)*((p 1+p 2*x)/(1+p 1+p 2*x))=
            (p 0+x)*(p 1+p 2*x)/(1+p 1+p 2*x)/(x+1) by ring]
          apply div_le_div_of_nonneg_right _ (by positivity)
          exact div_le_div_of_nonneg_left (by positivity) hd (by nlinarith [mul_nonneg hp₂ hp₀.le])
        _ ≤ _ := mul_le_mul hfirst hb hb0 (by positivity)
    have hlin : (R+x)/(x+1)*(1-B/(x+1))≤1-(m:ℝ)/(x+2) := by
      have hE : (R+x)/(x+1)=1+(R-1)/(x+1) := by field_simp <;> ring
      rw [hE]
      have h₁ : 0≤(R-1)/(x+1) := div_nonneg (by linarith) (by positivity)
      have h₂ : 0≤B/(x+1) := by positivity
      have h₃ : (R-1)/(x+1)-B/(x+1)= -((m:ℝ)+2)/(x+1) := by
        rw [← sub_div]; congr 1; dsimp [B]; ring
      have h₄ : (m:ℝ)/(x+2)≤((m:ℝ)+2)/(x+1) := by
        apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
        nlinarith
      rw [neg_div] at h₃
      nlinarith only [h₃,h₄,mul_nonneg h₁ h₂]
    have hbern := one_add_mul_sub_le_pow (a := (x+1)/(x+2))
      (by exact (by norm_num : (-1:ℝ)≤0).trans (by positivity : 0≤(x+1)/(x+2))) m
    have he : 1+(m:ℝ)*((x+1)/(x+2)-1)=1-(m:ℝ)/(x+2) := by field_simp <;> ring
    rw [he] at hbern
    exact hfrac.trans (hlin.trans hbern)
  intro k
  induction k with
  | zero => simpa [C] using (mass_le_one hp 0).trans (show 1≤((N:ℝ)+1)^m from one_le_pow₀ (by linarith [Nat.cast_nonneg (α:=ℝ) N]))
  | succ k ih =>
    by_cases hk : N≤k
    · have hr := hratio k hk
      have he := step_eq hp k
      have hm := mass_pos hp k
      have hstep : mass p (k+1)=mass p k*(step p k/((k:ℝ)+1)) := by
        field_simp [hm.ne',show (k:ℝ)+1≠0 by positivity] at he ⊢
        nlinarith only [he]
      rw [hstep,Nat.cast_succ]
      calc
        _ ≤ (C/((k:ℝ)+1)^m)*((((k:ℝ)+1)/((k:ℝ)+2))^m) :=
          mul_le_mul ih hr (div_nonneg (by unfold step; positivity) (by positivity)) (by positivity)
        _ = _ := by
          rw [div_pow]
          field_simp
          ring
    · apply (mass_le_one hp (k+1)).trans
      rw [le_div_iff₀ (by positivity),one_mul]
      dsimp [C]
      exact pow_le_pow_left₀ (by positivity) (by exact_mod_cast (show k+1+1≤N+1 by omega)) m

local notation "axis" => BNBinomLocal.axis

def stepGrad (j : ℕ) (p : V) : V :=
  (p 0+j)⁻¹ • axis 0+(p 1+p 2*j)⁻¹ • (axis 1+(j:ℝ) • axis 2)-
    (1+p 1+p 2*(p 0+j))⁻¹ • (axis 1+p 2 • axis 0+(p 0+j) • axis 2)

def stepCurv (j : ℕ) (p : V) : V→L[ℝ]V :=
  -(p 0+j)⁻¹^2 • (pr 0).smulRight (axis 0)-
  (p 1+p 2*j)⁻¹^2 • (pr 1+(j:ℝ) • pr 2).smulRight (axis 1+(j:ℝ) • axis 2)+
  (1+p 1+p 2*(p 0+j))⁻¹^2 •
    (pr 1+p 2 • pr 0+(p 0+j) • pr 2).smulRight (axis 1+p 2 • axis 0+(p 0+j) • axis 2)-
  (1+p 1+p 2*(p 0+j))⁻¹ • ((pr 2).smulRight (axis 0)+(pr 0).smulRight (axis 2))

theorem stepGrad_deriv {p : V} (hp : p∈domain) (j : ℕ) :
    HasFDerivAt (stepGrad j) (stepCurv j p) p := by
  have hr := hp.1
  have hq := hp.2.1
  have ht := hp.2.2
  have ha := ((pr 0).hasFDerivAt (x:=p)).add_const (j:ℝ)
  have hb := ((pr 1).hasFDerivAt (x:=p)).add (((pr 2).hasFDerivAt (x:=p)).mul_const (j:ℝ))
  have hc := (((pr 1).hasFDerivAt (x:=p)).const_add 1).add (((pr 2).hasFDerivAt (x:=p)).mul ha)
  have h0 := (hasDerivAt_inv (by positivity : p 0+(j:ℝ)≠0)).comp_hasFDerivAt p ha
  have h1 := (hasDerivAt_inv (by positivity : p 1+p 2*j≠0)).comp_hasFDerivAt p hb
  have h2 := (hasDerivAt_inv (by positivity : 1+p 1+p 2*(p 0+j)≠0)).comp_hasFDerivAt p hc
  have hvec := (((pr 2).hasFDerivAt (x:=p)).smul_const (axis 0)).const_add (axis 1) |>.add
    (ha.smul_const (axis 2))
  have h := ((h0.smul_const (axis 0)).add (h1.smul_const (axis 1+(j:ℝ) • axis 2))).sub (h2.smul hvec)
  apply h.congr_fderiv
  ext v i
  simp [stepCurv,Pi.add_apply,Pi.mul_apply,sub_apply,smul_apply,_root_.zpow_neg,inv_pow]
  ring

theorem score_formula {p : V} (hp : p∈domain) (k : ℕ) :
    score k p=gradient seamZero p+∑ j∈Finset.range k,stepGrad j p := by
  induction k with
  | zero =>
    have he : extLog 0=seamZero := by funext q; simp [extLog]
    simp [score,he]
  | succ k ih =>
    have he : score (k+1) p=score k p+stepGrad k p := by
      apply ext_inner_right ℝ
      intro v
      have h := score_step_inner hp k v
      rw [inner_add_left]
      simp only [stepGrad,inner_add_left,inner_sub_left,real_inner_smul_left,BNBinomLocal.axis_inner]
      simpa [div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc,add_comm,add_left_comm,add_assoc] using
        (sub_eq_iff_eq_add.mp h).trans (add_comm _ _)
    rw [he,ih,Finset.sum_range_succ,add_assoc]

theorem score_contDiffAt {p : V} (hp : p∈domain) (k : ℕ) : ContDiffAt ℝ 1 (score k) p := by
  unfold score gradient
  exact ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
    ((extLog_contDiffAt hp k).fderiv_right (m:=1) (by norm_num))

theorem hessian_continuousAt {p : V} (hp : p∈domain) (k : ℕ) :
    ContinuousAt (hessian k) p :=
  (score_contDiffAt hp k).continuousAt_fderiv (by norm_num)

theorem grad_seamZero_contDiffAt {p : V} (hp : p∈domain) : ContDiffAt ℝ 1 (gradient seamZero) p := by
  unfold gradient
  exact ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
    ((seamZero_contDiffAt hp).fderiv_right (m:=1) (by norm_num))


theorem domain_convex : Convex ℝ domain :=
  ((convex_Ioi (0:ℝ)).linear_preimage (pr 0).toLinearMap).inter
    (((convex_Ioi (0:ℝ)).linear_preimage (pr 1).toLinearMap).inter
      ((convex_Ici (0:ℝ)).linear_preimage (pr 2).toLinearMap))

theorem domain_uniqueDiff : UniqueDiffOn ℝ domain := by
  apply uniqueDiffOn_convex domain_convex
  let D : Set V := {z | 0<z 0 ∧ 0<z 1 ∧ 0<z 2}
  have hD : IsOpen D := (isOpen_lt continuous_const (pr 0).continuous).inter
    ((isOpen_lt continuous_const (pr 1).continuous).inter
      (isOpen_lt continuous_const (pr 2).continuous))
  have hsub : D⊆domain := fun z hz ↦ ⟨hz.1,hz.2.1,hz.2.2.le⟩
  exact ⟨!₂[1,1,1], interior_mono hsub (by rw [hD.interior_eq]; exact ⟨zero_lt_one,zero_lt_one,zero_lt_one⟩)⟩

theorem hessian_formula {p : V} (hp : p∈domain) (k : ℕ) :
    hessian k p=fderiv ℝ (gradient seamZero) p+∑ j∈Finset.range k,stepCurv j p := by
  have h := ((grad_seamZero_contDiffAt hp).differentiableAt (by norm_num)).hasFDerivAt.add
    (HasFDerivAt.fun_sum (u:=Finset.range k) fun j _ ↦ stepGrad_deriv hp j)
  have h' := h.hasFDerivWithinAt (s:=domain)
  have hh := h'.congr (fun q hq ↦ score_formula hq k) (score_formula hp k)
  have h₀ := ((score_contDiffAt hp k).differentiableAt (by norm_num)).hasFDerivAt.hasFDerivWithinAt
    (s:=domain)
  exact (h₀.fderivWithin (domain_uniqueDiff p hp)).symm.trans (hh.fderivWithin (domain_uniqueDiff p hp))

theorem axis_norm (i : Fin 3) : ‖axis i‖=1 := by
  fin_cases i <;> simp [BNBinomLocal.axis,EuclideanSpace.norm_eq,Fin.sum_univ_three]

theorem pr_norm (i : Fin 3) : ‖pr i‖≤1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
  intro v
  simpa using PiLp.norm_apply_le v i

set_option maxHeartbeats 800000 in
theorem step_bounds {p : V} (hp : p∈domain) {a R : ℝ} (ha : 0<a) (ha1 : a≤1)
    (ha0 : a≤p 0) (haq : a≤p 1) (hR : 1≤R) (hr : p 0≤R) (ht : p 2≤1)
    (j : ℕ) :
    ‖stepGrad j p‖≤a⁻¹*(R+4)*((j:ℝ)+1) ∧
    ‖stepCurv j p‖≤(a⁻¹^2*(1+1+(R+2)^2)+2*a⁻¹)*((j:ℝ)+1)^2 := by
  have hr0 := hp.1
  have hq0 := hp.2.1
  have ht0 := hp.2.2
  have hj : 0≤(j:ℝ) := Nat.cast_nonneg j
  let b := a⁻¹
  have hb : 0<b := inv_pos.mpr ha
  have h0 : 0<(p 0+j)⁻¹ := by positivity
  have h1 : 0<(p 1+p 2*j)⁻¹ := by positivity
  have h2 : 0<(1+p 1+p 2*(p 0+j))⁻¹ := by positivity
  have h0b : (p 0+j)⁻¹≤b := inv_anti₀ ha (by linarith)
  have h1b : (p 1+p 2*j)⁻¹≤b := inv_anti₀ ha (by nlinarith)
  have h2b : (1+p 1+p 2*(p 0+j))⁻¹≤b := inv_anti₀ ha (by nlinarith)
  have hv1 : ‖axis 1+(j:ℝ) • axis 2‖≤(j:ℝ)+1 := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,Real.norm_of_nonneg hj,axis_norm,axis_norm,mul_one]
    linarith
  have hf1 : ‖pr 1+(j:ℝ) • pr 2‖≤(j:ℝ)+1 := by
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,Real.norm_of_nonneg hj]
    linarith [pr_norm 1,mul_le_mul_of_nonneg_left (pr_norm 2) hj]
  have hv2 : ‖axis 1+p 2 • axis 0+(p 0+j) • axis 2‖≤(R+2)*((j:ℝ)+1) := by
    calc
      _ ≤ ‖axis 1‖+‖p 2 • axis 0‖+‖(p 0+j) • axis 2‖ :=
        (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
      _ ≤ _ := by
        rw [norm_smul,norm_smul,Real.norm_of_nonneg ht0,Real.norm_of_nonneg (by positivity),axis_norm,axis_norm,axis_norm]
        nlinarith only [hr,ht,hR,hj,mul_nonneg (show 0≤R from by linarith) hj]
  have hf2 : ‖pr 1+p 2 • pr 0+(p 0+j) • pr 2‖≤(R+2)*((j:ℝ)+1) := by
    calc
      _ ≤ ‖pr 1‖+‖p 2 • pr 0‖+‖(p 0+j) • pr 2‖ :=
        (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
      _ ≤ _ := by
        rw [norm_smul,norm_smul,Real.norm_of_nonneg ht0,Real.norm_of_nonneg (by positivity)]
        nlinarith only [pr_norm 1,mul_le_mul_of_nonneg_left (pr_norm 0) ht0,
          mul_le_mul_of_nonneg_left (pr_norm 2) (show 0≤p 0+j by positivity),
          hr,ht,hR,hj,mul_nonneg (show 0≤R from by linarith) hj]
  constructor
  · unfold stepGrad
    calc
      _ ≤ ‖(p 0+j)⁻¹ • axis 0‖+‖(p 1+p 2*j)⁻¹ • (axis 1+(j:ℝ) • axis 2)‖+
          ‖(1+p 1+p 2*(p 0+j))⁻¹ • (axis 1+p 2 • axis 0+(p 0+j) • axis 2)‖ :=
        (norm_sub_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
      _ ≤ b+b*((j:ℝ)+1)+b*((R+2)*((j:ℝ)+1)) := by
        rw [norm_smul,norm_smul,norm_smul,Real.norm_of_nonneg h0.le,Real.norm_of_nonneg h1.le,
          Real.norm_of_nonneg h2.le,axis_norm,mul_one]
        exact add_le_add (add_le_add h0b (mul_le_mul h1b hv1 (norm_nonneg _) hb.le))
          (mul_le_mul h2b hv2 (norm_nonneg _) hb.le)
      _ ≤ _ := by
        change b+b*((j:ℝ)+1)+b*((R+2)*((j:ℝ)+1))≤b*(R+4)*((j:ℝ)+1)
        nlinarith only [mul_nonneg hb.le hj]
  · unfold stepCurv
    calc
      _ ≤ ‖-(p 0+j)⁻¹^2 • (pr 0).smulRight (axis 0)‖+
          ‖(p 1+p 2*j)⁻¹^2 • (pr 1+(j:ℝ) • pr 2).smulRight (axis 1+(j:ℝ) • axis 2)‖+
          ‖(1+p 1+p 2*(p 0+j))⁻¹^2 •
            (pr 1+p 2 • pr 0+(p 0+j) • pr 2).smulRight (axis 1+p 2 • axis 0+(p 0+j) • axis 2)‖+
          ‖(1+p 1+p 2*(p 0+j))⁻¹ • ((pr 2).smulRight (axis 0)+(pr 0).smulRight (axis 2))‖ :=
        (norm_sub_le _ _).trans (add_le_add ((norm_add_le _ _).trans
          (add_le_add (norm_sub_le _ _) le_rfl)) le_rfl)
      _ ≤ b^2+b^2*((j:ℝ)+1)^2+b^2*((R+2)*((j:ℝ)+1))^2+2*b := by
        simp only [norm_smul,Real.norm_eq_abs,abs_neg,abs_of_nonneg (sq_nonneg ((p 0+j)⁻¹)),
          abs_of_nonneg (sq_nonneg ((p 1+p 2*j)⁻¹)),
          abs_of_nonneg (sq_nonneg ((1+p 1+p 2*(p 0+j))⁻¹)),
          abs_of_nonneg h2.le,ContinuousLinearMap.norm_smulRight_apply,axis_norm,mul_one]
        have hh : ‖(pr 2).smulRight (axis 0)+(pr 0).smulRight (axis 2)‖≤2 := by
          refine (norm_add_le _ _).trans ?_
          rw [ContinuousLinearMap.norm_smulRight_apply,ContinuousLinearMap.norm_smulRight_apply,axis_norm,axis_norm,mul_one,mul_one]
          linarith [pr_norm 2,pr_norm 0]
        have hA := mul_le_mul (pow_le_pow_left₀ h0.le h0b 2) (pr_norm 0) (norm_nonneg _) (sq_nonneg b)
        have hB := mul_le_mul (pow_le_pow_left₀ h1.le h1b 2)
          (mul_le_mul hf1 hv1 (norm_nonneg _) (by positivity)) (by positivity) (sq_nonneg b)
        have hC := mul_le_mul (pow_le_pow_left₀ h2.le h2b 2)
          (mul_le_mul hf2 hv2 (norm_nonneg _) (by positivity)) (by positivity) (sq_nonneg b)
        have hD := mul_le_mul h2b hh (norm_nonneg _) hb.le
        nlinarith only [hA,hB,hC,hD]
      _ ≤ _ := by
        change b^2+b^2*((j:ℝ)+1)^2+b^2*((R+2)*((j:ℝ)+1))^2+2*b≤_
        change _≤(b^2*(1+1+(R+2)^2)+2*b)*((j:ℝ)+1)^2
        have hJ : 1≤((j:ℝ)+1)^2 := by nlinarith
        have hh := mul_le_mul_of_nonneg_left hJ (show 0≤b^2+2*b by positivity)
        ring_nf at hh ⊢
        linarith only [hh]

theorem norm_bounds {p : V} (hp : p∈domain) {a R C : ℝ} (ha : 0<a) (ha1 : a≤1)
    (ha0 : a≤p 0) (haq : a≤p 1) (hR : 1≤R) (hr : p 0≤R) (ht : p 2≤1)
    (hg : ‖gradient seamZero p‖≤C) (hH : ‖fderiv ℝ (gradient seamZero) p‖≤C) (k : ℕ) :
    ‖score k p‖≤(C+a⁻¹*(R+4))*((k:ℝ)+1)^2 ∧
    ‖hessian k p‖≤(C+(a⁻¹^2*(1+1+(R+2)^2)+2*a⁻¹))*((k:ℝ)+1)^3 := by
  have hC : 0≤C := (norm_nonneg _).trans hg
  let B := a⁻¹*(R+4)
  let D := a⁻¹^2*(1+1+(R+2)^2)+2*a⁻¹
  have hB : 0≤B := by dsimp [B]; positivity
  have hD : 0≤D := by dsimp [D]; positivity
  have hk : 0≤(k:ℝ) := Nat.cast_nonneg k
  constructor
  · rw [score_formula hp]
    refine (norm_add_le _ _).trans ((add_le_add hg (norm_sum_le _ _)).trans ?_)
    calc
      _ ≤ C+∑ _∈Finset.range k,B*((k:ℝ)+1) := by
        apply add_le_add le_rfl
        apply Finset.sum_le_sum
        intro j hj
        have hj' : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
        exact (step_bounds hp ha ha1 ha0 haq hR hr ht j).1.trans
          (mul_le_mul_of_nonneg_left (by linarith) hB)
      _ = C+k* (B*((k:ℝ)+1)) := by simp [nsmul_eq_mul]
      _ ≤ _ := by
        change _≤(C+B)*((k:ℝ)+1)^2
        nlinarith only [mul_nonneg hC hk,mul_nonneg hC (sq_nonneg (k:ℝ)),mul_nonneg hB hk,hB]
  · rw [hessian_formula hp]
    refine (norm_add_le _ _).trans ((add_le_add hH (norm_sum_le _ _)).trans ?_)
    calc
      _ ≤ C+∑ _∈Finset.range k,D*((k:ℝ)+1)^2 := by
        apply add_le_add le_rfl
        apply Finset.sum_le_sum
        intro j hj
        have hj' : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
        exact (step_bounds hp ha ha1 ha0 haq hR hr ht j).2.trans
          (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) (by linarith) 2) hD)
      _ = C+k* (D*((k:ℝ)+1)^2) := by simp [nsmul_eq_mul]
      _ ≤ _ := by
        change _≤(C+D)*((k:ℝ)+1)^3
        nlinarith only [mul_nonneg hC hk,mul_nonneg hC (sq_nonneg (k:ℝ)),
          mul_nonneg hC (pow_nonneg hk 3),mul_nonneg hD hk,mul_nonneg hD (sq_nonneg (k:ℝ)),hD]

structure Collar (p : V) where
  radius : ℝ
  radius_pos : 0<radius
  C : ℝ
  C_pos : 0<C
  bound : ∀ z∈Metric.closedBall p radius, z∈domain → ∀ k : ℕ,
    mass z k≤C/((k:ℝ)+1)^10 ∧
    ‖score k z‖≤C*((k:ℝ)+1)^2 ∧
    ‖hessian k z‖≤C*((k:ℝ)+1)^3

theorem collar_exists {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    Nonempty (Collar (truth r q)) := by
  let p := truth r q
  have hp := truth_mem hr hq
  let R := max 1 (max (r+1) (q+1))
  have hR : 1≤R := le_max_left _ _
  have hrR : r<R := (lt_add_one r).trans_le ((le_max_left _ _).trans (le_max_right _ _))
  have hqR : q<R := (lt_add_one q).trans_le ((le_max_right _ _).trans (le_max_right _ _))
  let a := min 1 (min (r/2) (q/2))
  have ha : 0<a := lt_min zero_lt_one (lt_min (half_pos hr) (half_pos hq))
  have ha1 : a≤1 := min_le_left _ _
  have har : a<r := ((min_le_right _ _).trans (min_le_left _ _)).trans_lt (half_lt_self hr)
  have haq : a<q := ((min_le_right _ _).trans (min_le_right _ _)).trans_lt (half_lt_self hq)
  obtain ⟨δ,hδ,C₀,hC₀,hT⟩ := polynomial_tail R hR 10
  let C₁ := ‖gradient seamZero p‖+‖fderiv ℝ (gradient seamZero) p‖+1
  have hC₁ : 0<C₁ := by positivity
  have hgrad : ContinuousAt (gradient seamZero) p := (grad_seamZero_contDiffAt hp).continuousAt
  have hH : ContinuousAt (fderiv ℝ (gradient seamZero)) p :=
    (grad_seamZero_contDiffAt hp).continuousAt_fderiv (by norm_num)
  have hg₀ : ‖gradient seamZero p‖<C₁ := by dsimp [C₁]; linarith [norm_nonneg (fderiv ℝ (gradient seamZero) p)]
  have hH₀ : ‖fderiv ℝ (gradient seamZero) p‖<C₁ := by dsimp [C₁]; linarith [norm_nonneg (gradient seamZero p)]
  have hev : ∀ᶠ z in 𝓝 p, a≤z 0 ∧ a≤z 1 ∧ z 0≤R ∧ z 1≤R ∧ z 2≤min δ 1 ∧
      ‖gradient seamZero z‖≤C₁ ∧ ‖fderiv ℝ (gradient seamZero) z‖≤C₁ := by
    filter_upwards [ (pr 0).continuous.continuousAt (x:=p) (Ioi_mem_nhds har),
      (pr 1).continuous.continuousAt (x:=p) (Ioi_mem_nhds haq),
      (pr 0).continuous.continuousAt (x:=p) (Iio_mem_nhds hrR),
      (pr 1).continuous.continuousAt (x:=p) (Iio_mem_nhds hqR),
      (pr 2).continuous.continuousAt (x:=p) (Iio_mem_nhds (lt_min hδ zero_lt_one)),
      hgrad.norm (Iio_mem_nhds hg₀),hH.norm (Iio_mem_nhds hH₀)] with z h0 h1 h2 h3 h4 hg hH
    exact ⟨h0.le,h1.le,h2.le,h3.le,h4.le,hg.le,hH.le⟩
  obtain ⟨ε,hε,hball⟩ := Metric.mem_nhds_iff.mp hev
  let C := C₀+C₁+a⁻¹*(R+4)+(a⁻¹^2*(1+1+(R+2)^2)+2*a⁻¹)
  have hC : 0<C := by dsimp [C]; positivity
  refine ⟨⟨ε/2,half_pos hε,C,hC,?_⟩⟩
  intro z hz hd k
  have hz' : z∈Metric.ball p ε := Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hz).trans_lt (half_lt_self hε))
  obtain ⟨h0,h1,h2,h3,h4,hg,hH⟩ := hball hz'
  have hb := norm_bounds hd ha ha1 h0 h1 hR h2 (h4.trans (min_le_right _ _)) hg hH k
  refine ⟨(hT z hd h2 h3 (h4.trans (min_le_left _ _)) k).trans ?_,hb.1.trans ?_,hb.2.trans ?_⟩
  · apply div_le_div_of_nonneg_right _ (by positivity)
    dsimp [C]
    linarith [show 0≤a⁻¹*(R+4) by positivity,show 0≤a⁻¹^2*(1+1+(R+2)^2)+2*a⁻¹ by positivity]
  · apply mul_le_mul_of_nonneg_right _ (by positivity)
    dsimp [C]
    linarith [show 0≤a⁻¹^2*(1+1+(R+2)^2)+2*a⁻¹ by positivity]
  · apply mul_le_mul_of_nonneg_right _ (by positivity)
    dsimp [C]
    linarith [show 0≤a⁻¹*(R+4) by positivity]

def collar {r q : ℝ} (hr : 0<r) (hq : 0<q) : Collar (truth r q) :=
  Classical.choice (collar_exists hr hq)

def fMass (k : ℕ) (p : V) : ℝ := exp (extLog k p)
def weightedScore (k : ℕ) (p : V) : V := fMass k p • score k p
def weightedHessian (k : ℕ) (p : V) : V→L[ℝ]V :=
  fMass k p • ((innerSL ℝ (score k p)).smulRight (score k p)+hessian k p)

theorem fMass_eq {p : V} (hp : p∈domain) (k : ℕ) : fMass k p=mass p k := by
  rw [fMass,extLog_eq hp,exp_logDensity hp]

theorem fMass_deriv {p : V} (hp : p∈domain) (k : ℕ) :
    HasFDerivAt (fMass k) (innerSL ℝ (weightedScore k p)) p := by
  have hh := (score_deriv hp k).exp
  apply hh.congr_fderiv
  ext v
  simp [weightedScore,fMass,real_inner_smul_left,ContinuousLinearMap.smul_apply]

theorem weightedScore_deriv {p : V} (hp : p∈domain) (k : ℕ) :
    HasFDerivAt (weightedScore k) (weightedHessian k p) p := by
  have hh := (fMass_deriv hp k).smul ((score_contDiffAt hp k).differentiableAt (by norm_num)).hasFDerivAt
  apply hh.congr_fderiv
  ext v i
  simp [weightedScore,weightedHessian,hessian,real_inner_smul_left,smul_apply,mul_add,add_comm,mul_assoc]

theorem power_integrable (A : ℝ) {m : ℕ} (hm : 1<m) :
    Integrable (fun k : ℕ ↦ A/((k:ℝ)+1)^m) Measure.count := by
  rw [integrable_count_iff]
  have hs : Summable (fun k : ℕ ↦ 1/(k:ℝ)^m) := summable_one_div_nat_pow.mpr hm
  have hs' := (hs.comp_injective Nat.succ_injective).mul_left |A|
  apply hs'.congr
  intro k
  simp [Real.norm_eq_abs,abs_div,abs_of_nonneg (show 0≤(k:ℝ)+1 by positivity),Nat.cast_succ,div_eq_mul_inv]

theorem weighted_bounds {r q : ℝ} (N : Collar (truth r q)) {p : V}
    (hp : p∈domain) (hn : p∈Metric.closedBall (truth r q) N.radius) (k : ℕ) :
    ‖fMass k p‖≤N.C/((k:ℝ)+1)^10 ∧
    ‖weightedScore k p‖≤N.C^2/((k:ℝ)+1)^8 ∧
    ‖weightedHessian k p‖≤(N.C^3+N.C^2)/((k:ℝ)+1)^6 := by
  obtain ⟨hm,hg,hH⟩ := N.bound p hn hp k
  have hC := N.C_pos
  have hk : 0<((k:ℝ)+1) := by positivity
  have hk1 : 1≤((k:ℝ)+1) := by linarith [Nat.cast_nonneg (α:=ℝ) k]
  refine ⟨by rw [fMass_eq hp,Real.norm_of_nonneg (mass_pos hp k).le]; exact hm,?_,?_⟩
  · rw [weightedScore,norm_smul,fMass_eq hp,Real.norm_of_nonneg (mass_pos hp k).le]
    calc
      _ ≤ (N.C/((k:ℝ)+1)^10)*(N.C*((k:ℝ)+1)^2) := mul_le_mul hm hg (norm_nonneg _) (by positivity)
      _ = _ := by field_simp <;> ring
  · have hB : ‖(innerSL ℝ (score k p)).smulRight (score k p)+hessian k p‖≤
        N.C^2*((k:ℝ)+1)^4+N.C*((k:ℝ)+1)^3 := by
      refine (norm_add_le _ _).trans (add_le_add ?_ hH)
      rw [ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,← sq]
      exact (pow_le_pow_left₀ (norm_nonneg _) hg 2).trans (by ring_nf; rfl)
    rw [weightedHessian,norm_smul,fMass_eq hp,Real.norm_of_nonneg (mass_pos hp k).le]
    calc
      _ ≤ (N.C/((k:ℝ)+1)^10)*(N.C^2*((k:ℝ)+1)^4+N.C*((k:ℝ)+1)^3) :=
        mul_le_mul hm hB (norm_nonneg _) (by positivity)
      _ ≤ _ := by
        have hh : ((k:ℝ)+1)^3≤((k:ℝ)+1)^4 := by
          rw [pow_succ]
          exact le_mul_of_one_le_right (by positivity) hk1
        calc
          _ ≤ (N.C/((k:ℝ)+1)^10)*((N.C^2+N.C)*((k:ℝ)+1)^4) := by
            apply mul_le_mul_of_nonneg_left _ (by positivity)
            rw [add_mul]
            exact add_le_add le_rfl (mul_le_mul_of_nonneg_left hh hC.le)
          _ = _ := by field_simp <;> ring

theorem count_integral_mass {p : V} (hp : p∈domain) :
    (∫ k, fMass k p ∂(Measure.count:Measure ℕ))=1 := by
  have hi : Integrable (fun k ↦ fMass k p) Measure.count := by
    rw [integrable_count_iff]
    simp_rw [fMass_eq hp,Real.norm_of_nonneg (mass_pos hp _).le]
    exact (mass_normalized hp).summable
  rw [integral_countable hi]
  simp only [Measure.real,Measure.count_singleton,ENNReal.toReal_one,one_smul]
  simp_rw [fMass_eq hp]
  exact (mass_normalized hp).tsum_eq

def positiveDomain : Set V := {p | 0<p 0 ∧ 0<p 1 ∧ 0<p 2}
theorem positiveDomain_open : IsOpen positiveDomain :=
  (isOpen_lt continuous_const (pr 0).continuous).inter
    ((isOpen_lt continuous_const (pr 1).continuous).inter (isOpen_lt continuous_const (pr 2).continuous))
theorem positiveDomain_subset : positiveDomain⊆domain := fun p hp ↦ ⟨hp.1,hp.2.1,hp.2.2.le⟩

theorem weightedScore_zero {r q : ℝ} (N : Collar (truth r q)) {p : V}
    (hp : p∈positiveDomain) (hn : p∈Metric.ball (truth r q) N.radius) :
    (∫ k, weightedScore k p ∂(Measure.count:Measure ℕ))=0 := by
  let S := Metric.ball (truth r q) N.radius∩positiveDomain
  have hS : S∈𝓝 p := (Metric.isOpen_ball.inter positiveDomain_open).mem_nhds ⟨hn,hp⟩
  have hB (z : V) (hz : z∈S) (k : ℕ) := weighted_bounds N (positiveDomain_subset hz.2)
    (Metric.mem_closedBall.mpr (Metric.mem_ball.mp hz.1).le) k
  have hi : Integrable (fun k ↦ fMass k p) Measure.count := by
    exact (power_integrable N.C (by decide : 1<(10:ℕ))).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ (hB p ⟨hn,hp⟩ k).1)
  have hg : Integrable (fun k ↦ weightedScore k p) Measure.count :=
    (power_integrable (N.C^2) (by decide : 1<(8:ℕ))).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ (hB p ⟨hn,hp⟩ k).2.1)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le (μ:=(Measure.count:Measure ℕ))
    (F:=fun z k ↦ fMass k z) (F':=fun z k ↦ innerSL ℝ (weightedScore k z))
    (bound:=fun k ↦ N.C^2/((k:ℝ)+1)^8) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k z hz ↦ by rw [innerSL_apply_norm]; exact (hB z hz k).2.1)
    (power_integrable (N.C^2) (by decide : 1<(8:ℕ)))
    (ae_of_all _ fun k z hz ↦ fMass_deriv (positiveDomain_subset hz.2) k)
  have he : (fun z ↦ ∫ k, fMass k z ∂(Measure.count:Measure ℕ)) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [hS] with z hz
    exact count_integral_mass (positiveDomain_subset hz.2)
  have hh := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)
  have h : innerSL ℝ (∫ k, weightedScore k p ∂(Measure.count:Measure ℕ))=0 := by
    rw [← (innerSL ℝ : V→L[ℝ](V→L[ℝ]ℝ)).integral_comp_comm hg]
    exact hh
  have hh := congrArg (fun f : V→L[ℝ]ℝ ↦ f (∫ k, weightedScore k p ∂(Measure.count:Measure ℕ))) h
  change ⟪(∫ k, weightedScore k p ∂(Measure.count:Measure ℕ)),(∫ k, weightedScore k p ∂(Measure.count:Measure ℕ))⟫_ℝ = 0 at hh
  exact inner_self_eq_zero.mp hh

theorem weightedHessian_zero {r q : ℝ} (N : Collar (truth r q)) {p : V}
    (hp : p∈positiveDomain) (hn : p∈Metric.ball (truth r q) N.radius) :
    (∫ k, weightedHessian k p ∂(Measure.count:Measure ℕ))=0 := by
  let S := Metric.ball (truth r q) N.radius∩positiveDomain
  have hS : S∈𝓝 p := (Metric.isOpen_ball.inter positiveDomain_open).mem_nhds ⟨hn,hp⟩
  have hB (z : V) (hz : z∈S) (k : ℕ) := weighted_bounds N (positiveDomain_subset hz.2)
    (Metric.mem_closedBall.mpr (Metric.mem_ball.mp hz.1).le) k
  have hg : Integrable (fun k ↦ weightedScore k p) Measure.count :=
    (power_integrable (N.C^2) (by decide : 1<(8:ℕ))).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ (hB p ⟨hn,hp⟩ k).2.1)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le (μ:=(Measure.count:Measure ℕ))
    (F:=fun z k ↦ weightedScore k z) (F':=fun z k ↦ weightedHessian k z)
    (bound:=fun k ↦ (N.C^3+N.C^2)/((k:ℝ)+1)^6) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hg Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k z hz ↦ (hB z hz k).2.2)
    (power_integrable (N.C^3+N.C^2) (by decide : 1<(6:ℕ)))
    (ae_of_all _ fun k z hz ↦ weightedScore_deriv (positiveDomain_subset hz.2) k)
  have he : (fun z ↦ ∫ k, weightedScore k z ∂(Measure.count:Measure ℕ)) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [hS] with z hz
    exact weightedScore_zero N hz.2 hz.1
  exact (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)

def approach (r q : ℝ) (n : ℕ) : V := !₂[r,q,((n:ℝ)+1)⁻¹]

theorem approach_mem {r q : ℝ} (hr : 0<r) (hq : 0<q) (n : ℕ) :
    approach r q n∈positiveDomain := ⟨hr,hq,by change 0<((n:ℝ)+1)⁻¹; positivity⟩

theorem approach_tendsto (r q : ℝ) : Tendsto (approach r q) atTop (𝓝 (truth r q)) := by
  have hn : Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)⁻¹) atTop (𝓝 0) := by
    exact tendsto_inv_atTop_zero.comp ((tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop))
  have hc : Continuous (fun t : ℝ ↦ (!₂[r,q,t]:V)) := by fun_prop
  exact hc.continuousAt.tendsto.comp hn

theorem weightedScore_continuousAt {p : V} (hp : p∈domain) (k : ℕ) :
    ContinuousAt (weightedScore k) p := by
  unfold weightedScore fMass
  exact (Real.continuous_exp.continuousAt.comp (extLog_contDiffAt hp k).continuousAt).smul (score_contDiffAt hp k).continuousAt

theorem weightedHessian_continuousAt {p : V} (hp : p∈domain) (k : ℕ) :
    ContinuousAt (weightedHessian k) p := by
  have h := (score_contDiffAt hp k).continuousAt
  have hH := hessian_continuousAt hp k
  have hM : ContinuousAt (fun p ↦ Real.exp (extLog k p)) p := Real.continuous_exp.continuousAt.comp (extLog_contDiffAt hp k).continuousAt
  unfold weightedHessian fMass
  have hc : ContinuousAt (fun z ↦ (innerSL ℝ (score k z)).smulRight (score k z)) p :=
    ((ContinuousLinearMap.smulRightL ℝ V V).continuous.continuousAt.comp
      ((innerSL ℝ : V→L[ℝ](V→L[ℝ]ℝ)).continuous.continuousAt.comp h)).clm_apply h
  exact hM.smul (hc.add hH)

theorem seam_weightedScore_zero {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    (∫ k, weightedScore k (truth r q) ∂(Measure.count:Measure ℕ))=0 := by
  let N := collar hr hq
  have hn := approach_tendsto r q
  have hb : ∀ᶠ n in atTop, approach r q n∈Metric.ball (truth r q) N.radius :=
    hn (Metric.ball_mem_nhds _ N.radius_pos)
  have hlim := tendsto_integral_filter_of_dominated_convergence
    (μ:=(Measure.count:Measure ℕ)) (F:=fun n k ↦ weightedScore k (approach r q n))
    (f:=fun k ↦ weightedScore k (truth r q)) (bound:=fun k ↦ N.C^2/((k:ℝ)+1)^8)
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    (hb.mono fun n hn ↦ ae_of_all _ fun k ↦
      (weighted_bounds N (positiveDomain_subset (approach_mem hr hq n)) (Metric.ball_subset_closedBall hn) k).2.1)
    (power_integrable (N.C^2) (by decide : 1<(8:ℕ)))
    (ae_of_all _ fun k ↦ (weightedScore_continuousAt (truth_mem hr hq) k).tendsto.comp hn)
  have he : (fun n ↦ ∫ k, weightedScore k (approach r q n) ∂(Measure.count:Measure ℕ)) =ᶠ[atTop] fun _ ↦ (0:V) :=
    hb.mono fun n hn ↦ weightedScore_zero N (approach_mem hr hq n) hn
  exact tendsto_nhds_unique (hlim.congr' he) tendsto_const_nhds

theorem seam_weightedHessian_zero {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    (∫ k, weightedHessian k (truth r q) ∂(Measure.count:Measure ℕ))=0 := by
  let N := collar hr hq
  have hn := approach_tendsto r q
  have hb : ∀ᶠ n in atTop, approach r q n∈Metric.ball (truth r q) N.radius :=
    hn (Metric.ball_mem_nhds _ N.radius_pos)
  have hlim := tendsto_integral_filter_of_dominated_convergence
    (μ:=(Measure.count:Measure ℕ)) (F:=fun n k ↦ weightedHessian k (approach r q n))
    (f:=fun k ↦ weightedHessian k (truth r q)) (bound:=fun k ↦ (N.C^3+N.C^2)/((k:ℝ)+1)^6)
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    (hb.mono fun n hn ↦ ae_of_all _ fun k ↦
      (weighted_bounds N (positiveDomain_subset (approach_mem hr hq n)) (Metric.ball_subset_closedBall hn) k).2.2)
    (power_integrable (N.C^3+N.C^2) (by decide : 1<(6:ℕ)))
    (ae_of_all _ fun k ↦ (weightedHessian_continuousAt (truth_mem hr hq) k).tendsto.comp hn)
  have he : (fun n ↦ ∫ k, weightedHessian k (approach r q n) ∂(Measure.count:Measure ℕ)) =ᶠ[atTop] fun _ ↦ (0:V→L[ℝ]V) :=
    hb.mono fun n hn ↦ weightedHessian_zero N (approach_mem hr hq n) hn
  exact tendsto_nhds_unique (hlim.congr' he) tendsto_const_nhds

theorem truth_law_density {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    law (truth r q)=(Measure.count:Measure ℕ).withDensity (fun k ↦ ENNReal.ofReal (mass (truth r q) k)) := by
  apply Measure.ext_of_singleton
  intro k
  have h := truth_singleton hr hq k
  rw [measureReal_def] at h
  rw [withDensity_apply _ (measurableSet_singleton k),lintegral_singleton,Measure.count_singleton,mul_one]
  rw [← h,ENNReal.ofReal_toReal (measure_ne_top _ _)]

theorem truth_integral_eq {r q : ℝ} (hr : 0<r) (hq : 0<q)
    {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E] (f : ℕ→E) :
    (∫ k, f k ∂law (truth r q))=∫ k, mass (truth r q) k • f k ∂(Measure.count:Measure ℕ) := by
  rw [truth_law_density hr hq,integral_withDensity_eq_integral_toReal_smul Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext k
  rw [ENNReal.toReal_ofReal (mass_pos (truth_mem hr hq) k).le]

theorem truth_power_integrable {r q : ℝ} (hr : 0<r) (hq : 0<q) {m : ℕ} (hm : m≤6) :
    Integrable (fun k : ℕ ↦ ((k:ℝ)+1)^m) (law (truth r q)) := by
  let N := collar hr hq
  have hnorm (k : ℕ) : mass (truth r q) k≤N.C/((k:ℝ)+1)^10 :=
    (N.bound _ (Metric.mem_closedBall_self N.radius_pos.le) (truth_mem hr hq) k).1
  rw [truth_law_density hr hq,integrable_withDensity_iff_integrable_smul' Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply (power_integrable N.C (by decide : 1<(4:ℕ))).mono'
    Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  have hm0 := (mass_pos (truth_mem hr hq) k).le
  have hN := N.C_pos
  rw [ENNReal.toReal_ofReal hm0,smul_eq_mul,Real.norm_of_nonneg (mul_nonneg hm0 (by positivity))]
  calc
    _ ≤ (N.C/((k:ℝ)+1)^10)*((k:ℝ)+1)^6 := by
      exact mul_le_mul (hnorm k) (pow_le_pow_right₀ (by linarith [Nat.cast_nonneg (α:=ℝ) k]) hm)
        (by positivity) (by positivity)
    _ = _ := by field_simp <;> ring

theorem norm_score_truth {r q : ℝ} (hr : 0<r) (hq : 0<q) (k : ℕ) :
    ‖score k (truth r q)‖≤(collar hr hq).C*((k:ℝ)+1)^2 :=
  ((collar hr hq).bound _ (Metric.mem_closedBall_self (collar hr hq).radius_pos.le) (truth_mem hr hq) k).2.1

theorem hessian_integrable {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    Integrable (fun k ↦ hessian k (truth r q)) (law (truth r q)) := by
  let N := collar hr hq
  exact ((truth_power_integrable hr hq (by decide : (3:ℕ)≤6)).const_mul N.C).mono'
    Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ (N.bound _ (Metric.mem_closedBall_self N.radius_pos.le) (truth_mem hr hq) k).2.2)

theorem score_memLp {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    MemLp (fun k ↦ score k (truth r q)) 2 (law (truth r q)) := by
  apply (memLp_two_iff_integrable_sq_norm Measurable.of_discrete.aestronglyMeasurable).mpr
  let N := collar hr hq
  refine ((truth_power_integrable hr hq (by decide : (4:ℕ)≤6)).const_mul (N.C^2)).mono'
    Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun k ↦ ?_)
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  exact (pow_le_pow_left₀ (norm_nonneg _) (norm_score_truth hr hq k) 2).trans (by dsimp [N]; ring_nf; rfl)

theorem score_centered {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    (∫ k,score k (truth r q) ∂law (truth r q))=0 := by
  rw [truth_integral_eq hr hq]
  have he (k : ℕ) : mass (truth r q) k • score k (truth r q)=weightedScore k (truth r q) := by
    rw [weightedScore,fMass_eq (truth_mem hr hq)]
  simp_rw [he]
  exact seam_weightedScore_zero hr hq

theorem score_projection_memLp {r q : ℝ} (hr : 0<r) (hq : 0<q) (v : V) :
    MemLp (fun k ↦ ⟪score k (truth r q),v⟫_ℝ) 2 (law (truth r q)) := by
  have h := (innerSL ℝ v).comp_memLp' (score_memLp hr hq)
  convert h using 1
  funext k
  exact real_inner_comm _ _

open Matrix
open scoped Matrix

local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem score_coord_memLp {r q : ℝ} (hr : 0<r) (hq : 0<q) (i : Fin 3) :
    MemLp (fun k ↦ score k (truth r q) i) 2 (law (truth r q)) :=
  (pr i).comp_memLp' (score_memLp hr hq)

theorem score_mean {r q : ℝ} (hr : 0<r) (hq : 0<q) (v : V) :
    (∫ k, ⟪score k (truth r q),v⟫_ℝ ∂law (truth r q))=0 := by
  have he : (∫ k, ⟪score k (truth r q),v⟫_ℝ ∂law (truth r q)) =
      (innerSL ℝ v) (∫ k, score k (truth r q) ∂law (truth r q)) := by
    rw [← (innerSL ℝ v).integral_comp_comm ((score_memLp hr hq).integrable (by norm_num))]
    apply integral_congr_ae
    exact ae_of_all _ fun k ↦ real_inner_comm _ _
  rw [he,score_centered hr hq,map_zero]

theorem score_mean_coord {r q : ℝ} (hr : 0<r) (hq : 0<q) (i : Fin 3) :
    (∫ k, score k (truth r q) i ∂law (truth r q))=0 := by
  have h := score_mean hr hq (axis i)
  simp_rw [BNBinomLocal.inner_axis] at h
  exact h

def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun k ↦ score k p i,fun k ↦ score k p j; law p]

theorem score_variance {r q : ℝ} (hr : 0<r) (hq : 0<q) (v : V) :
    Var[fun k ↦ ⟪score k (truth r q),v⟫_ℝ;law (truth r q)] =
      ⟪op (information (truth r q)) v,v⟫_ℝ := by
  have h := score_coord_memLp hr hq
  rw [← covariance_self (score_projection_memLp hr hq v).aemeasurable,
    real_inner_comm v (op (information (truth r q)) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {r q : ℝ} (hr : 0<r) (hq : 0<q) : (information (truth r q)).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun k ↦ ⟪score k (truth r q),v⟫_ℝ;law (truth r q)] by
    rw [score_variance hr hq v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hr hq v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : ℕ) : ⟪score k (truth r q),v⟫_ℝ = ∫ x, ⟪score x (truth r q),v⟫_ℝ ∂law (truth r q) := by
    apply he
    intro hz
    have hh := truth_singleton hr hq k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (mass_pos (truth_mem hr hq) k).ne' hh.symm
  exact hx (congrArg WithLp.ofLp (score_projection_constant hr hq (fun k ↦ (h k).trans (h 0).symm)))

theorem scoreMoments {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    ScoreMoments (law (truth r q)) (fun k ↦ score k (truth r q)) (information (truth r q)) :=
  ⟨information_posDef hr hq,Measurable.of_discrete,score_projection_memLp hr hq,
    score_mean hr hq,score_variance hr hq⟩

def rankTerm (k : ℕ) (p : V) : V→L[ℝ]V :=
  (innerSL ℝ (score k p)).smulRight (score k p)

theorem rankTerm_integrable {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    Integrable (fun k ↦ rankTerm k (truth r q)) (law (truth r q)) := by
  have hi := (memLp_two_iff_integrable_sq_norm Measurable.of_discrete.aestronglyMeasurable).mp (score_memLp hr hq)
  refine hi.mono' Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun k ↦ ?_)
  rw [rankTerm,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,← sq]

theorem mean_hessian {r q : ℝ} (hr : 0<r) (hq : 0<q) :
    (∫ k,hessian k (truth r q) ∂law (truth r q)) = -op (information (truth r q)) := by
  let p := truth r q
  have hp := truth_mem hr hq
  have hi := hessian_integrable hr hq
  have hR := rankTerm_integrable hr hq
  have hsum : (∫ k, (rankTerm k p+hessian k p) ∂law p)=0 := by
    rw [truth_integral_eq hr hq]
    have he (k : ℕ) : mass p k • (rankTerm k p+hessian k p)=weightedHessian k p := by
      rw [weightedHessian,fMass_eq hp,rankTerm]
    exact (integral_congr_ae (ae_of_all _ he)).trans (seam_weightedHessian_zero hr hq)
  have hmat : (∫ k, rankTerm k p ∂law p)=op (information p) := by
    apply ContinuousLinearMap.ext
    intro v
    conv_lhs => rw [BNBinomLocal.axis_expansion v]
    conv_rhs => rw [BNBinomLocal.axis_expansion v]
    simp only [map_sum,map_smul]
    congr 1
    funext j
    congr 1
    ext i
    let ev : (V→L[ℝ]V)→L[ℝ]ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ V (axis j))
    change ev (∫ k,rankTerm k p ∂law p)=_
    rw [← ev.integral_comp_comm hR]
    have he (k : ℕ) : ev (rankTerm k p)=score k p i*score k p j := by
      simp [ev,rankTerm,BNBinomLocal.inner_axis,mul_comm]
    change (∫ k,ev (rankTerm k p) ∂law p)=_
    rw [integral_congr_ae (ae_of_all _ he)]
    have hc := covariance_eq_sub (score_coord_memLp hr hq i) (score_coord_memLp hr hq j)
    rw [score_mean_coord hr hq i,score_mean_coord hr hq j,zero_mul,sub_zero] at hc
    change information p i j=(∫ k,score k p i*score k p j ∂law p) at hc
    rw [← hc]
    rw [show ((op (information p)) (axis j)) i = ((information p)*ᵥ(WithLp.ofLp (axis j))) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    simp [Matrix.mulVec,dotProduct,BNBinomLocal.axis]
  rw [integral_add hR hi,hmat] at hsum
  exact eq_neg_of_add_eq_zero_left (by simpa only [add_comm] using hsum)

open Face FaceHessianCommon
end
end Asymptotics.BNBinomNegativeBinomialFace

end
