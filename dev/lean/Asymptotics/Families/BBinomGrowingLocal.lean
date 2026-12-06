module

public import Asymptotics.Families.BBinomGrowingSeam
public import Asymptotics.Families.ClippedLog
public import Asymptotics.Families.CMBGrowingLimit
public import Asymptotics.Families.BNBinomSeamLocal
import all Asymptotics.Families.BBinomGrowingSeam
import all Asymptotics.Families.BNBinomSeamDensity
import all Asymptotics.Families.GammaRatioSeam
import all Asymptotics.Families.ClippedLog
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Analysis.Calculus.Gradient.Basic

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix InnerProductSpace
open scoped ENNReal InnerProductSpace Matrix ContDiff
namespace Asymptotics.BBinomGrowingFace
noncomputable section
open Face DiscreteGrowingSizeFace FaceHessianCommon
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "W" => EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- A C² majorizing log-likelihood on a fixed ambient neighborhood.
The denominator is unchanged on the physical support, while the
numerator is unchanged when the observed count is small relative to N. -/
def threshold (q : ℝ) := min (1/2) (q/2)
def zeroLog (a : ℝ) (p : V) := BNBinomNegativeBinomialFace.seamZero (reflected a p)
def numArg (j : ℕ) (p : V) := 1-p 1*(j:ℝ)
def denArg (j : ℕ) (p : V) := 1+p 0-p 1*((j:ℝ)+1)
def smoothStep (a q : ℝ) (j : ℕ) (p : V) :=
  log (a+j)+ClippedLog.f (threshold q) (numArg j p)-
    ClippedLog.f (threshold q) (denArg j p)-log ((j:ℝ)+1)
def smoothLog (a q : ℝ) (k : ℕ) (p : V) :=
  zeroLog a p+∑ j∈Finset.range k,smoothStep a q j p

theorem threshold_pos {q : ℝ} (hq : 0<q) : 0<threshold q := lt_min (by norm_num) (half_pos hq)

theorem smoothStep_ge {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V} (hp : p∈domain)
    (hnear : p 1<p 0) (h0 : q/2≤p 0) (j : ℕ) (hk : p 1*((j:ℝ)+1)≤1) :
    BNBinomNegativeBinomialFace.seamStep j (reflected a p)≤smoothStep a q j p := by
  have ht := lattice_nonneg hp.2
  have hd : 0<denom a p := denom_pos ha hp hnear
  have hn : 0<numArg j p := by
    unfold numArg
    by_cases hp1 : p 1=0
    · simp [hp1]
    · have ht' : 0<p 1 := lt_of_le_of_ne ht (Ne.symm hp1)
      nlinarith
  have hD : threshold q≤denArg j p := by
    unfold denArg
    have h := min_le_right (1/2:ℝ) (q/2)
    unfold threshold
    linarith
  have hDp := (threshold_pos hq).trans_le hD
  rw [reflected_step hd j hn hDp]
  unfold smoothStep
  rw [ClippedLog.high_f hD]
  have h := ClippedLog.upper (threshold_pos hq) hn
  unfold numArg at h
  unfold numArg denArg
  linarith

theorem smooth_log_ge {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V} (hp : p∈domain)
    (hnear : p 1<p 0) (h0 : q/2≤p 0) (k : ℕ) (hk : p 1*(k:ℝ)≤1) :
    log (mass a k p)≤smoothLog a q k p := by
  rw [reflected_log ha hp hnear k hk]
  unfold BNBinomNegativeBinomialFace.extLog smoothLog zeroLog
  apply add_le_add_right
  apply Finset.sum_le_sum
  intro j hj
  have hjk : (j:ℝ)+1≤k := by exact_mod_cast Finset.mem_range.mp hj
  exact smoothStep_ge ha hq hp hnear h0 j ((mul_le_mul_of_nonneg_left hjk (lattice_nonneg hp.2)).trans hk)

theorem smoothStep_eq {a q : ℝ} (hq : 0<q) {p : V} (hd : 0<denom a p) (j : ℕ)
    (hn : threshold q≤numArg j p) (hD : threshold q≤denArg j p) :
    smoothStep a q j p=BNBinomNegativeBinomialFace.seamStep j (reflected a p) := by
  unfold smoothStep
  rw [ClippedLog.high_f hn,ClippedLog.high_f hD,
    reflected_step hd j ((threshold_pos hq).trans_le hn) ((threshold_pos hq).trans_le hD)]
  rfl

theorem smooth_log_eq {a q : ℝ} (ha : 0<a) (hq : 0<q) {p : V} (hp : p∈domain)
    (hnear : p 1<p 0) (h0 : q/2≤p 0) (k : ℕ) (hk : p 1*(k:ℝ)≤1/2) :
    log (mass a k p)=smoothLog a q k p := by
  rw [reflected_log ha hp hnear k (hk.trans (by norm_num))]
  unfold BNBinomNegativeBinomialFace.extLog smoothLog zeroLog
  congr 1
  apply Finset.sum_congr rfl
  intro j hj
  have hjk : (j:ℝ)+1≤k := by exact_mod_cast Finset.mem_range.mp hj
  have ht := lattice_nonneg hp.2
  have h := (mul_le_mul_of_nonneg_left hjk ht).trans hk
  symm
  apply smoothStep_eq hq (denom_pos ha hp hnear) j
  · unfold threshold numArg
    have hj' : p 1*(j:ℝ)≤1/2 := by nlinarith
    exact (min_le_left _ _).trans (by linarith)
  · unfold threshold denArg
    exact (min_le_right _ _).trans (by linarith)

theorem reflected_smooth {a : ℝ} {p : V} (hp : denom a p≠0) :
    ContDiffAt ℝ 2 (reflected a) p := by
  have hc (i : Fin 2) : ContDiffAt ℝ 2 (fun p : V ↦ p i) p := contDiffAt_piLp_apply 2
  have hd : ContDiffAt ℝ 2 (denom a) p := by unfold denom; fun_prop
  apply contDiffAt_piLp' 2
  intro i
  fin_cases i
  · exact contDiffAt_const
  · exact hd.inv hp
  · exact (hc 1).neg.div hd hp

theorem zero_smooth_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    ContDiffAt ℝ 2 (zeroLog a) (truth q) := by
  have hq' := inv_pos.mpr hq
  have h := BNBinomNegativeBinomialFace.seamZero_contDiffAt (BNBinomNegativeBinomialFace.truth_mem ha hq')
  rw [← reflected_truth] at h
  exact h.comp _ (reflected_smooth (by simpa [denom,truth] using hq.ne'))

theorem smoothStep_contDiff {a q : ℝ} (hq : 0<q) (j : ℕ) :
    ContDiff ℝ 2 (smoothStep a q j) := by
  unfold smoothStep
  have hc (i : Fin 2) : ContDiff ℝ 2 (fun p : V ↦ p i) := (pr i).contDiff
  have hn : ContDiff ℝ 2 (numArg j) := by unfold numArg; fun_prop
  have hd : ContDiff ℝ 2 (denArg j) := by unfold denArg; fun_prop
  exact ((contDiff_const.add ((ClippedLog.contDiff_f (threshold_pos hq)).comp hn)).sub
    ((ClippedLog.contDiff_f (threshold_pos hq)).comp hd)).sub contDiff_const

theorem smoothLog_contDiffAt {a q : ℝ} (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 (zeroLog a) p) (k : ℕ) :
    ContDiffAt ℝ 2 (smoothLog a q k) p := by
  induction k with
  | zero =>
    have he : smoothLog a q 0=zeroLog a := by funext p; simp [smoothLog]
    rw [he]; exact hp
  | succ k ih =>
    have he : smoothLog a q (k+1)=fun p ↦ smoothLog a q k p+smoothStep a q k p := by
      funext p; simp [smoothLog,Finset.sum_range_succ,add_assoc]
    rw [he]
    exact ih.add (smoothStep_contDiff hq k).contDiffAt

theorem smoothLog_eventually_eq {a q : ℝ} (hq : 0<q) (k : ℕ) :
    smoothLog a q k =ᶠ[𝓝 (truth q)] fun p ↦ BNBinomNegativeBinomialFace.extLog k (reflected a p) := by
  have hd : ∀ᶠ p : V in 𝓝 (truth q), 0<denom a p :=
    (show Continuous (denom a) by unfold denom; fun_prop).continuousAt.eventually
      (Ioi_mem_nhds (by simpa [denom,truth] using hq))
  have hN : ∀ᶠ p : V in 𝓝 (truth q), ∀ j∈Finset.range k, threshold q≤numArg j p := by
    apply (Filter.eventually_all_finset _).mpr
    intro j hj
    have hc : Continuous (numArg j) := by unfold numArg; fun_prop
    have h : threshold q<numArg j (truth q) := by
      change min (1/2) (q/2)<1-0*(j:ℝ)
      linarith [min_le_left (1/2:ℝ) (q/2)]
    exact (hc.continuousAt.eventually (Ioi_mem_nhds h)).mono fun _ h ↦ h.le
  have hD : ∀ᶠ p : V in 𝓝 (truth q), ∀ j∈Finset.range k, threshold q≤denArg j p := by
    apply (Filter.eventually_all_finset _).mpr
    intro j hj
    have hc : Continuous (denArg j) := by unfold denArg; fun_prop
    have h : threshold q<denArg j (truth q) := by
      change min (1/2) (q/2)<1+q-0*((j:ℝ)+1)
      linarith [min_le_left (1/2:ℝ) (q/2)]
    exact (hc.continuousAt.eventually (Ioi_mem_nhds h)).mono fun _ h ↦ h.le
  filter_upwards [hd,hN,hD] with p hp hn hD
  unfold smoothLog zeroLog BNBinomNegativeBinomialFace.extLog
  congr 1
  exact Finset.sum_congr rfl fun j hj ↦ smoothStep_eq hq hp j (hn j hj) (hD j hj)

def score (a q : ℝ) (k : ℕ) (p : V) := gradient (smoothLog a q k) p
def hessian (a q : ℝ) (k : ℕ) (p : V) := fderiv ℝ (score a q k) p

theorem score_deriv {a q : ℝ} (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 (zeroLog a) p) (k : ℕ) :
    HasFDerivAt (smoothLog a q k) (innerSL ℝ (score a q k p)) p := by
  have h := (smoothLog_contDiffAt hq hp k).differentiableAt (by norm_num) |>.hasFDerivAt
  convert h using 1
  ext v
  change toDual ℝ V ((toDual ℝ V).symm (fderiv ℝ (smoothLog a q k) p)) v = _
  rw [LinearIsometryEquiv.apply_symm_apply]

theorem score_contDiffAt {a q : ℝ} (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 (zeroLog a) p) (k : ℕ) :
    ContDiffAt ℝ 1 (score a q k) p := by
  unfold score gradient
  exact ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
    ((smoothLog_contDiffAt hq hp k).fderiv_right (m:=1) (by norm_num))

theorem hessian_continuousAt {a q : ℝ} (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 (zeroLog a) p) (k : ℕ) :
    ContinuousAt (hessian a q k) p :=
  (score_contDiffAt hq hp k).continuousAt_fderiv (by norm_num)

def numLin (j : ℕ) : V→L[ℝ]ℝ := -(j:ℝ) • pr 1
def denLin (j : ℕ) : V→L[ℝ]ℝ := pr 0-((j:ℝ)+1) • pr 1

theorem num_deriv (j : ℕ) (p : V) : HasFDerivAt (numArg j) (numLin j) p := by
  have h := ((pr 1).hasFDerivAt (x:=p)).mul_const (j:ℝ) |>.const_sub 1
  unfold numArg numLin
  have he : (-(j:ℝ) • pr 1 : V→L[ℝ]ℝ)= -((j:ℝ) • pr 1) := by
    ext v; simp
  rw [he]
  exact h

theorem den_deriv (j : ℕ) (p : V) : HasFDerivAt (denArg j) (denLin j) p := by
  have h := ((pr 0).hasFDerivAt (x:=p)).const_add 1 |>.sub
    (((pr 1).hasFDerivAt (x:=p)).mul_const ((j:ℝ)+1))
  exact h

def affGrad (l : V→L[ℝ]ℝ) : V := l.adjoint 1

theorem affGrad_inner (l : V→L[ℝ]ℝ) (v : V) :
    ⟪affGrad l,v⟫_ℝ=l v := by
  rw [affGrad,l.adjoint_inner_left]
  simp

def stepGrad (q : ℝ) (j : ℕ) (p : V) : V :=
  ClippedLog.g (threshold q) (numArg j p) • affGrad (numLin j)-
  ClippedLog.g (threshold q) (denArg j p) • affGrad (denLin j)

def stepHess (q : ℝ) (j : ℕ) (p : V) : V→L[ℝ]V :=
  ClippedLog.H (threshold q) (numArg j p) • (numLin j).smulRight (affGrad (numLin j))-
  ClippedLog.H (threshold q) (denArg j p) • (denLin j).smulRight (affGrad (denLin j))

theorem step_deriv {a q : ℝ} (hq : 0<q) (j : ℕ) (p : V) :
    HasFDerivAt (smoothStep a q j) (innerSL ℝ (stepGrad q j p)) p := by
  have hn := (ClippedLog.hasDerivAt_f (threshold_pos hq) (numArg j p)).comp_hasFDerivAt p (num_deriv j p)
  have hd := (ClippedLog.hasDerivAt_f (threshold_pos hq) (denArg j p)).comp_hasFDerivAt p (den_deriv j p)
  have h := ((hn.const_add (log (a+(j:ℝ)))).sub hd).sub_const (log ((j:ℝ)+1))
  apply h.congr_fderiv
  ext v
  simp [stepGrad,inner_sub_left,real_inner_smul_left,affGrad_inner]

theorem stepGrad_deriv {q : ℝ} (hq : 0<q) (j : ℕ) (p : V) :
    HasFDerivAt (stepGrad q j) (stepHess q j p) p := by
  have hn := (ClippedLog.hasDerivAt_g (threshold_pos hq) (numArg j p)).comp_hasFDerivAt p (num_deriv j p)
  have hd := (ClippedLog.hasDerivAt_g (threshold_pos hq) (denArg j p)).comp_hasFDerivAt p (den_deriv j p)
  have h := (hn.smul_const (affGrad (numLin j))).sub (hd.smul_const (affGrad (denLin j)))
  apply h.congr_fderiv
  ext v i
  simp [stepHess,mul_smul]

def zeroHess (a : ℝ) (p : V) := fderiv ℝ (gradient (zeroLog a)) p

theorem score_formula {a q : ℝ} (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 (zeroLog a) p) (k : ℕ) :
    score a q k p=gradient (zeroLog a) p+∑ j∈Finset.range k,stepGrad q j p := by
  have hz : HasFDerivAt (zeroLog a) (innerSL ℝ (gradient (zeroLog a) p)) p := by
    have h := (hp.differentiableAt (by norm_num)).hasFDerivAt
    convert h using 1
    ext v
    change toDual ℝ V ((toDual ℝ V).symm (fderiv ℝ (zeroLog a) p)) v=_
    rw [LinearIsometryEquiv.apply_symm_apply]
  have h := hz.add (HasFDerivAt.fun_sum (u:=Finset.range k) fun j _ ↦ step_deriv (a:=a) hq j p)
  apply ext_inner_right ℝ
  intro v
  have he := congrArg (fun l : V→L[ℝ]ℝ ↦ l v) ((score_deriv hq hp k).unique h)
  simpa [inner_add_left,sum_inner] using he

theorem hessian_formula {a q : ℝ} (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 (zeroLog a) p) (k : ℕ) :
    hessian a q k p=zeroHess a p+∑ j∈Finset.range k,stepHess q j p := by
  have hz : ContDiffAt ℝ 1 (gradient (zeroLog a)) p :=
    ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
      (hp.fderiv_right (m:=1) (by norm_num))
  have hd := (hz.differentiableAt (by norm_num)).hasFDerivAt.add
    (HasFDerivAt.fun_sum (u:=Finset.range k) fun j _ ↦ stepGrad_deriv hq j p)
  have he : score a q k =ᶠ[𝓝 p] fun z ↦ gradient (zeroLog a) z+∑ j∈Finset.range k,stepGrad q j z := by
    filter_upwards [hp.eventually (by norm_num)] with z hz
    exact score_formula hq hz k
  exact (hd.congr_of_eventuallyEq he).fderiv

theorem pr_norm (i : Fin 2) : ‖pr i‖≤1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
  intro v
  simpa using PiLp.norm_apply_le v i

theorem numLin_norm (j : ℕ) : ‖numLin j‖≤(j:ℝ)+1 := by
  rw [numLin,norm_smul,Real.norm_eq_abs,abs_neg,abs_of_nonneg (Nat.cast_nonneg _)]
  exact (mul_le_of_le_one_right (Nat.cast_nonneg _) (pr_norm 1)).trans (by linarith)

theorem denLin_norm (j : ℕ) : ‖denLin j‖≤2*((j:ℝ)+1) := by
  unfold denLin
  calc
    _≤‖pr 0‖+‖((j:ℝ)+1) • pr 1‖ := norm_sub_le _ _
    _≤1+((j:ℝ)+1) := by
      rw [norm_smul,Real.norm_of_nonneg (by positivity : 0≤(j:ℝ)+1)]
      exact add_le_add (pr_norm 0) (mul_le_of_le_one_right (by positivity) (pr_norm 1))
    _≤_ := by linarith [Nat.cast_nonneg (α:=ℝ) j]

theorem affGrad_norm (l : V→L[ℝ]ℝ) : ‖affGrad l‖≤‖l‖ := by
  unfold affGrad
  have h := l.adjoint.le_opNorm (1:ℝ)
  simpa using h

theorem rank_bound (l : V→L[ℝ]ℝ) : ‖l.smulRight (affGrad l)‖≤‖l‖^2 := by
  rw [ContinuousLinearMap.norm_smulRight_apply,sq]
  exact mul_le_mul_of_nonneg_left (affGrad_norm l) (norm_nonneg _)

theorem stepHess_bound {q : ℝ} (hq : 0<q) (j : ℕ) (p : V) :
    ‖stepHess q j p‖≤5*(threshold q)⁻¹^2*((j:ℝ)+1)^2 := by
  have hN := ClippedLog.H_bound (threshold_pos hq) (numArg j p)
  have hD := ClippedLog.H_bound (threshold_pos hq) (denArg j p)
  have hn := (rank_bound (numLin j)).trans (pow_le_pow_left₀ (norm_nonneg _) (numLin_norm j) 2)
  have hd := (rank_bound (denLin j)).trans (pow_le_pow_left₀ (norm_nonneg _) (denLin_norm j) 2)
  unfold stepHess
  calc
    _≤‖ClippedLog.H (threshold q) (numArg j p) • (numLin j).smulRight (affGrad (numLin j))‖+
      ‖ClippedLog.H (threshold q) (denArg j p) • (denLin j).smulRight (affGrad (denLin j))‖ :=
        norm_sub_le _ _
    _≤(threshold q)⁻¹^2*((j:ℝ)+1)^2+(threshold q)⁻¹^2*(2*((j:ℝ)+1))^2 := by
      simp only [norm_smul,Real.norm_eq_abs]
      exact add_le_add (mul_le_mul hN hn (norm_nonneg _) (sq_nonneg _))
        (mul_le_mul hD hd (norm_nonneg _) (sq_nonneg _))
    _=_ := by ring

def adjL : (V→L[ℝ]W)→L[ℝ](W→L[ℝ]V) :=
  (ContinuousLinearMap.adjoint : (V→L[ℝ]W)≃ₗᵢ[ℝ](W→L[ℝ]V)).toContinuousLinearMap

def pullMap (a : ℝ) (p : V) := fderiv ℝ (reflected a) p
def pullAdj (a : ℝ) (p : V) := adjL (pullMap a p)
def pullScore (a : ℝ) (k : ℕ) (p : V) :=
  pullAdj a p (BNBinomNegativeBinomialFace.score k (reflected a p))

def pullHess (a : ℝ) (k : ℕ) (p : V) : V→L[ℝ]V :=
  Held.compress (pullMap a p) (BNBinomNegativeBinomialFace.hessian k (reflected a p))+
    (fderiv ℝ (pullAdj a) p).flip (BNBinomNegativeBinomialFace.score k (reflected a p))

theorem pullMap_injective {a q : ℝ} (hq : 0<q) :
    Function.Injective (pullMap a (truth q)) := by
  let g : W→V := fun w ↦ !₂[(1+(a-1)*w 2)/w 1,-w 2/w 1]
  have hd : denom a (truth q)≠0 := by simpa [denom,truth] using hq.ne'
  have hg : DifferentiableAt ℝ g (reflected a (truth q)) := by
    have h : (reflected a (truth q)) 1≠0 := by rw [reflected_truth]; exact inv_ne_zero hq.ne'
    have hc (i : Fin 3) : ContDiffAt ℝ 2 (fun p : W ↦ p i) (reflected a (truth q)) := contDiffAt_piLp_apply 2
    have hg : ContDiffAt ℝ 2 g (reflected a (truth q)) := by
      apply contDiffAt_piLp' 2
      intro i
      fin_cases i
      · exact (contDiffAt_const.add (contDiffAt_const.mul (hc 2))).div (hc 1) h
      · exact (hc 2).neg.div (hc 1) h
    exact hg.differentiableAt (by norm_num)
  have hf := (reflected_smooth hd).differentiableAt (by norm_num)
  have hcomp := hg.hasFDerivAt.comp (truth q) hf.hasFDerivAt
  have he : (fun p : V ↦ p)=ᶠ[𝓝 (truth q)] fun p ↦ g (reflected a p) := by
    have hd : ∀ᶠ p : V in 𝓝 (truth q), denom a p≠0 :=
      (show Continuous (denom a) by unfold denom; fun_prop).continuousAt.eventually
        (isOpen_ne.mem_nhds hd)
    filter_upwards [hd] with p hp
    ext i
    fin_cases i
    · change p 0=(1+(a-1)*(-p 1/denom a p))/(denom a p)⁻¹
      field_simp [hp]
      unfold denom
      ring
    · change p 1=-(-p 1/denom a p)/(denom a p)⁻¹
      field_simp [hp]
      <;> ring
  have hi := (hcomp.congr_of_eventuallyEq he).unique (hasFDerivAt_id (truth q))
  intro x y hxy
  have hx := congrArg (fun l : V→L[ℝ]V ↦ l x) hi
  have hy := congrArg (fun l : V→L[ℝ]V ↦ l y) hi
  change fderiv ℝ g (reflected a (truth q)) (pullMap a (truth q) x)=x at hx
  change fderiv ℝ g (reflected a (truth q)) (pullMap a (truth q) y)=y at hy
  rw [hxy,hy] at hx
  exact hx.symm

theorem score_pull_eventually {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    score a q k =ᶠ[𝓝 (truth q)] pullScore a k := by
  have hF := reflected_smooth (a:=a) (p:=truth q) (by simpa [denom,truth] using hq.ne')
  have hB := BNBinomNegativeBinomialFace.extLog_contDiffAt (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hq)) k
  rw [← reflected_truth] at hB
  have hB' := hF.continuousAt.tendsto.eventually (hB.eventually (by norm_num))
  filter_upwards [(smoothLog_eventually_eq (a:=a) hq k).gradient,
    hF.eventually (by norm_num),hB'] with p hp hf hb
  change gradient (smoothLog a q k) p=pullScore a k p
  rw [hp]
  have h := (hb.differentiableAt (by norm_num)).hasFDerivAt.comp p
    (hf.differentiableAt (by norm_num)).hasFDerivAt
  apply ext_inner_right ℝ
  intro v
  unfold gradient pullScore pullAdj adjL pullMap BNBinomNegativeBinomialFace.score
  rw [show (fun p ↦ BNBinomNegativeBinomialFace.extLog k (reflected a p))=BNBinomNegativeBinomialFace.extLog k ∘ reflected a from rfl,h.fderiv]
  change ⟪(toDual ℝ V).symm ((fderiv ℝ (BNBinomNegativeBinomialFace.extLog k) (reflected a p)).comp
      (fderiv ℝ (reflected a) p)),v⟫_ℝ=
    ⟪(fderiv ℝ (reflected a) p).adjoint ((toDual ℝ W).symm
      (fderiv ℝ (BNBinomNegativeBinomialFace.extLog k) (reflected a p))),v⟫_ℝ
  rw [ContinuousLinearMap.adjoint_inner_left]
  change toDual ℝ V ((toDual ℝ V).symm _) v=toDual ℝ W ((toDual ℝ W).symm _) _
  rw [LinearIsometryEquiv.apply_symm_apply,LinearIsometryEquiv.apply_symm_apply]
  rfl

theorem score_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    score a q k (truth q)=(pullMap a (truth q)).adjoint
      (BNBinomNegativeBinomialFace.score k (BNBinomNegativeBinomialFace.truth a q⁻¹)) := by
  have h := (score_pull_eventually ha hq k).eq_of_nhds
  rw [h]
  simp [pullScore,pullAdj,adjL,reflected_truth]

theorem hessian_truth {a q : ℝ} (ha : 0<a) (hq : 0<q) (k : ℕ) :
    hessian a q k (truth q)=pullHess a k (truth q) := by
  have hc := reflected_smooth (a:=a) (p:=truth q) (by simpa [denom,truth] using hq.ne')
  have hA : ContDiffAt ℝ 1 (pullAdj a) (truth q) :=
    adjL.contDiff.contDiffAt.comp _ (hc.fderiv_right (m:=1) (by norm_num))
  have hB := BNBinomNegativeBinomialFace.score_contDiffAt
    (BNBinomNegativeBinomialFace.truth_mem ha (inv_pos.mpr hq)) k
  rw [← reflected_truth] at hB
  have hd := (hA.differentiableAt (by norm_num)).hasFDerivAt.clm_apply
    ((hB.differentiableAt (by norm_num)).hasFDerivAt.comp (truth q)
      (hc.differentiableAt (by norm_num)).hasFDerivAt)
  unfold hessian
  rw [(score_pull_eventually ha hq k).fderiv_eq]
  exact hd.fderiv

def information (a q : ℝ) :=
  Held.information (pullMap a (truth q))
    (BNBinomNegativeBinomialFace.information (BNBinomNegativeBinomialFace.truth a q⁻¹))

theorem scoreMoments {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    ScoreMoments (law a q) (fun k ↦ score a q k (truth q)) (information a q) := by
  simp_rw [score_truth ha hq]
  exact Held.scoreMoments_restrict (BNBinomNegativeBinomialFace.scoreMoments ha (inv_pos.mpr hq))
    (pullMap a (truth q)) (pullMap_injective hq)

theorem mean_hessian {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    (∫ k,hessian a q k (truth q) ∂law a q)=-op (information a q) := by
  have hG := (BNBinomNegativeBinomialFace.score_memLp ha (inv_pos.mpr hq)).integrable (by norm_num)
  have hH := BNBinomNegativeBinomialFace.hessian_integrable ha (inv_pos.mpr hq)
  let A := pullMap a (truth q)
  let D := (fderiv ℝ (pullAdj a) (truth q)).flip
  simp_rw [hessian_truth ha hq,pullHess,reflected_truth]
  change (∫ k,Held.compress A (BNBinomNegativeBinomialFace.hessian k (BNBinomNegativeBinomialFace.truth a q⁻¹))+
    D (BNBinomNegativeBinomialFace.score k (BNBinomNegativeBinomialFace.truth a q⁻¹)) ∂law a q)=_
  unfold law
  rw [integral_add ((Held.compress A).integrable_comp hH) (D.integrable_comp hG),
    (Held.compress A).integral_comp_comm hH,D.integral_comp_comm hG,
    BNBinomNegativeBinomialFace.mean_hessian ha (inv_pos.mpr hq),
    BNBinomNegativeBinomialFace.score_centered ha (inv_pos.mpr hq),map_zero,add_zero,map_neg]
  congr 1
  rw [information,Held.information_operator,Held.compress_apply]

def localTruth (q : ℝ) : InteriorPoint V := ⟨univ,isOpen_univ,truth q,mem_univ _⟩

theorem zeroHess_continuousAt {a : ℝ} {p : V}
    (hp : ContDiffAt ℝ 2 (zeroLog a) p) : ContinuousAt (zeroHess a) p := by
  have h : ContDiffAt ℝ 1 (gradient (zeroLog a)) p :=
    ((toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp p
      (hp.fderiv_right (m:=1) (by norm_num))
  exact h.continuousAt_fderiv (by norm_num)

theorem hessian_bound {a q : ℝ} (hq : 0<q) {p : V}
    (hp : ContDiffAt ℝ 2 (zeroLog a) p) (k : ℕ) {C : ℝ} (hC : 0≤C) (hz : ‖zeroHess a p‖≤C) :
    ‖hessian a q k p‖≤(C+5*(threshold q)⁻¹^2)*((k:ℝ)+1)^3 := by
  rw [hessian_formula hq hp k]
  have hs : ‖∑ j∈Finset.range k,stepHess q j p‖≤
      5*(threshold q)⁻¹^2*((k:ℝ)+1)^3 := by
    calc
      _≤∑ j∈Finset.range k,‖stepHess q j p‖ := norm_sum_le _ _
      _≤∑ j∈Finset.range k,5*(threshold q)⁻¹^2*((j:ℝ)+1)^2 :=
        Finset.sum_le_sum fun j _ ↦ stepHess_bound hq j p
      _≤∑ j∈Finset.range k,5*(threshold q)⁻¹^2*((k:ℝ)+1)^2 := by
        apply Finset.sum_le_sum
        intro j hj
        have h : (j:ℝ)≤k := by exact_mod_cast (Finset.mem_range.mp hj).le
        gcongr
      _=5*(threshold q)⁻¹^2*((k:ℝ)+1)^2*(k:ℝ) := by simp; ring
      _≤_ := by
        rw [show ((k:ℝ)+1)^3=((k:ℝ)+1)^2*((k:ℝ)+1) by ring,← mul_assoc]
        exact mul_le_mul_of_nonneg_left (by linarith) (by positivity)
  have h1 : 1≤((k:ℝ)+1)^3 := one_le_pow₀ (by linarith [Nat.cast_nonneg (α:=ℝ) k])
  have hC' := mul_le_mul_of_nonneg_left h1 hC
  have h := (norm_add_le _ _).trans (add_le_add hz hs)
  linarith [hC']

theorem localLikelihood_exists {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    Nonempty (LocalLikelihood (ν:=law a q) (localTruth q) (smoothLog a q) (score a q) (hessian a q)) := by
  have he := (zero_smooth_truth ha hq).eventually (by norm_num)
  obtain ⟨r,hr,hball⟩ := Metric.nhds_basis_closedBall.mem_iff.mp he
  have hC : ContinuousOn (zeroHess a) (Metric.closedBall (truth q) r) :=
    fun p hp ↦ (zeroHess_continuousAt (hball hp)).continuousWithinAt
  obtain ⟨C,hC⟩ := (isCompact_closedBall (truth q) r).bddAbove_image hC.norm
  have hC0 : 0≤C := (norm_nonneg _).trans (hC ⟨truth q,Metric.mem_closedBall_self hr.le,rfl⟩)
  let B (k : ℕ) := (C+5*(threshold q)⁻¹^2)*((k:ℝ)+1)^3
  have hB : Integrable B (law a q) :=
    (BNBinomNegativeBinomialFace.truth_power_integrable ha (inv_pos.mpr hq) (by decide : (3:ℕ)≤6)).const_mul _
  refine ⟨⟨r,hr,subset_univ _,?_,?_,?_,fun _ _ ↦ Measurable.of_discrete,B,hB,?_⟩⟩
  · intro k p hp
    exact score_deriv hq (hball hp) k
  · intro k p hp
    exact (score_contDiffAt hq (hball hp) k).differentiableAt (by norm_num) |>.hasFDerivAt
  · intro k p hp
    exact (hessian_continuousAt hq (hball hp) k).continuousWithinAt
  · intro k p hp
    exact hessian_bound hq (hball hp) k hC0 (hC ⟨p,hp,rfl⟩)

end
end Asymptotics.BBinomGrowingFace
end
