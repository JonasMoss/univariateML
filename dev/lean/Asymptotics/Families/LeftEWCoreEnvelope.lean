module

public import Asymptotics.Families.LeftEWCoreMean
public import Asymptotics.Families.LeftPGWMeanHessian
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.LeftEWCoreEnvelope
open ExpWeibullInverseFace LeftEWCoreHessian LeftEWCoreMean LeftEWExpQuotient LeftEWFlatCorrection
open PGW (e inner_e)
open LeftPGWHessian (norm_e)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "R1" => InnerProductSpace.rankOne ℝ

theorem zHess_bound : ‖zHess‖≤2 := by
  unfold zHess
  rw [norm_neg]
  apply (norm_add_le _ _).trans
  norm_num [InnerProductSpace.norm_rankOne,norm_e]

theorem rank_bound (v u : V) {D : ℝ} (hv : ‖v‖≤D) (hu : ‖u‖≤D) :
    ‖R1 v u‖≤D^2 := by
  rw [InnerProductSpace.norm_rankOne,pow_two]
  exact mul_le_mul hv hu (norm_nonneg _) ((norm_nonneg _).trans hv)

theorem cross_bound (v : V) (i : Fin 3) {D : ℝ} (hv : ‖v‖≤D) :
    ‖R1 v (e i)+R1 (e i) v‖≤2*D := by
  apply (norm_add_le _ _).trans
  simp only [InnerProductSpace.norm_rankOne,norm_e,mul_one,one_mul]
  linarith

theorem wGrad_bound (y : ℝ) (p : V) {D E : ℝ} (hD : 1≤D)
    (hz : |phase y p|≤D) (hg : ‖zGrad y p‖≤D) (hE : exp (max (x y p) 0)≤E) :
    ‖wGrad y p‖≤2*E*D^2 := by
  have e0 : 0≤E := (exp_pos _).le.trans hE
  have h1 := (exp_le_exp.mpr (le_max_left (x y p) 0)).trans hE
  have h2 := derivative_bounds (x y p)
  unfold wGrad
  apply (norm_add_le _ _).trans
  simp only [norm_smul,Real.norm_eq_abs,abs_of_pos (exp_pos _),norm_e,mul_one,abs_mul,abs_pow,sq_abs,abs_of_nonneg h2.1]
  have H1 := mul_le_mul h1 hg (norm_nonneg _) e0
  have H2 := mul_le_mul (by simpa only [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hz 2)
    (h2.2.1.trans hE) h2.1 (sq_nonneg D)
  have H3 := mul_le_mul_of_nonneg_left (show D≤D^2 by nlinarith) e0
  nlinarith only [H1,H2,H3]

theorem wHess_bound (y : ℝ) (p : V) {D E : ℝ} (hD : 1≤D)
    (hz : |phase y p|≤D) (hg : ‖zGrad y p‖≤D) (ht : |p 2|≤1)
    (hE : exp (max (x y p) 0)≤E) :
    ‖wHess y p‖≤6*E*D^3 := by
  have e0 : 0≤E := (exp_pos _).le.trans hE
  have h1 := (exp_le_exp.mpr (le_max_left (x y p) 0)).trans hE
  have h2 := derivative_bounds (x y p)
  let P := exp (x y p) • zHess
  let Q := (p 2*exp (x y p)) • R1 (zGrad y p) (zGrad y p)
  let R := (phase y p*exp (x y p)) • (R1 (zGrad y p) (e 2)+R1 (e 2) (zGrad y p))
  let S := ((phase y p)^3*deriv (deriv expQ) (x y p)) • R1 (e 2) (e 2)
  have hP : ‖P‖≤2*E := by
    unfold P
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    simpa [mul_comm] using mul_le_mul h1 zHess_bound (norm_nonneg _) e0
  have hQ : ‖Q‖≤E*D^2 := by
    unfold Q
    rw [norm_smul,Real.norm_eq_abs,abs_mul,abs_of_pos (exp_pos _)]
    have h := mul_le_mul ht h1 (exp_pos _).le (by norm_num : (0:ℝ)≤1)
    rw [one_mul] at h
    exact mul_le_mul h (rank_bound _ _ hg hg) (norm_nonneg _) e0
  have hR : ‖R‖≤2*E*D^2 := by
    unfold R
    rw [norm_smul,Real.norm_eq_abs,abs_mul,abs_of_pos (exp_pos _)]
    have H := mul_le_mul hz h1 (exp_pos _).le (by linarith : 0≤D)
    have H' := mul_le_mul H (cross_bound (zGrad y p) 2 hg) (norm_nonneg _) (by positivity)
    convert H' using 1 <;> ring
  have hS : ‖S‖≤E*D^3 := by
    unfold S
    rw [norm_smul,Real.norm_eq_abs,abs_mul,abs_pow,abs_of_nonneg h2.2.2.1,
      InnerProductSpace.norm_rankOne,norm_e,mul_one,mul_one]
    have H := mul_le_mul (pow_le_pow_left₀ (abs_nonneg _) hz 3)
      (h2.2.2.2.trans hE) h2.2.2.1 (by positivity : 0≤D^3)
    simpa only [mul_comm] using H
  change ‖P+Q+R+S‖≤_
  have H := (norm_add_le (P+Q+R) S).trans (add_le_add ((norm_add_le (P+Q) R).trans
    (add_le_add ((norm_add_le P Q).trans (add_le_add hP hQ)) hR)) hS)
  have hD3 : 1≤D^3 := one_le_pow₀ hD
  have hD23 : D^2≤D^3 := by simpa [pow_succ] using mul_le_mul_of_nonneg_left hD (sq_nonneg D)
  have hA := mul_le_mul_of_nonneg_left hD3 e0
  have hB := mul_le_mul_of_nonneg_left hD23 e0
  linarith

theorem hessian_bound (y : ℝ) (p : V) {D E W : ℝ} (hD : 1≤D) (hE1 : 1≤E) (hW : 1≤W)
    (hz : |phase y p|≤D) (hg : ‖zGrad y p‖≤D) (ht : |p 2|≤1)
    (hk : |(p 0)⁻¹|≤D) (hE : exp (max (x y p) 0)≤E) (hw : exp (-w y p)≤W) :
    ‖hessian y p‖≤25*W*E^2*D^4 := by
  have d0 : 0≤D := by linarith
  have e0 : 0≤E := by linarith
  have w0 : 0≤W := by linarith
  have hp0 : ‖-(p 0)⁻¹^2 • R1 (e 0) (e 0)‖≤D^2 := by
    rw [norm_smul,Real.norm_eq_abs,abs_neg,abs_pow,InnerProductSpace.norm_rankOne,norm_e,mul_one,mul_one]
    exact pow_le_pow_left₀ (abs_nonneg _) hk 2
  have hp1 : ‖p 2 • zHess‖≤2 := by
    rw [norm_smul,Real.norm_eq_abs]
    simpa using mul_le_mul ht zHess_bound (norm_nonneg _) (by norm_num : (0:ℝ)≤1)
  have hp2 := cross_bound (zGrad y p) 2 hg
  have hp3 : ‖(exp (-w y p)-1) • wHess y p‖≤(W+1)*(6*E*D^3) := by
    rw [norm_smul,Real.norm_eq_abs]
    apply mul_le_mul _ (wHess_bound y p hD hz hg ht hE) (norm_nonneg _) (by positivity)
    exact (abs_sub _ _).trans (by rw [abs_of_pos (exp_pos _),abs_one]; linarith)
  have hp4 : ‖exp (-w y p) • R1 (wGrad y p) (wGrad y p)‖≤W*(2*E*D^2)^2 := by
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    exact mul_le_mul hw (rank_bound _ _ (wGrad_bound y p hD hz hg hE)
      (wGrad_bound y p hD hz hg hE)) (norm_nonneg _) w0
  unfold hessian
  have H := (norm_sub_le _ _).trans (add_le_add ((norm_add_le _ _).trans
    (add_le_add ((norm_add_le _ _).trans (add_le_add ((norm_add_le _ _).trans
      (add_le_add hp0 hp1)) hp2)) hp3)) hp4)
  apply H.trans
  have hd2 : 1≤D^2 := one_le_pow₀ hD
  have hd3 : D^2≤D^3 := by simpa [pow_succ] using mul_le_mul_of_nonneg_left hD (sq_nonneg D)
  have hd4 : D^3≤D^4 := by simpa [pow_succ] using mul_le_mul_of_nonneg_left hD (pow_nonneg d0 3)
  have hD' : D≤D^2 := by nlinarith
  have hE' : E≤E^2 := by nlinarith
  have hbig : D^3≤W*E^2*D^4 := by
    calc
      _ ≤ D^4 := hd4
      _ ≤ 1*D^4 := by ring_nf; exact le_rfl
      _ ≤ _ := mul_le_mul_of_nonneg_right (one_le_mul_of_one_le_of_one_le hW (one_le_pow₀ hE1)) (by positivity)
  have hmain : (W+1)*(6*E*D^3)≤12*(W*E^2*D^4) := by
    have H := mul_le_mul (show W+1≤2*W by linarith) (mul_le_mul hE' hd4 (by positivity) (by positivity)) (by positivity) (by positivity : 0≤2*W)
    nlinarith only [H]
  nlinarith only [hbig,hd3,hd2,hD',hmain]

noncomputable def radius (k : ℝ) := min (k/2) (min k⁻¹ (1/16))
noncomputable def Dsize (k z : ℝ) := (4+2*k+2*k⁻¹)*(1+|z|)
noncomputable def Esize (z : ℝ) := exp ((1+|z|)/8)
noncomputable def Wsize (z : ℝ) := exp 2*(1+exp (-2*z))
noncomputable def envelope (k m y : ℝ) :=
  let z := k*(y-m)
  25*Wsize z*(Esize z)^2*(Dsize k z)^4

theorem radius_pos {k : ℝ} (hk : 0<k) : 0<radius k :=
  lt_min (by positivity) (lt_min (inv_pos.mpr hk) (by norm_num))

theorem local_coefficients {k : ℝ} (hk : 0<k) (m y : ℝ) {p : V}
    (hp : p∈domain) (hn : ‖p-truth k m‖≤radius k) :
    let z := k*(y-m)
    1≤Dsize k z ∧ 1≤Esize z ∧ 1≤Wsize z ∧
    |phase y p|≤Dsize k z ∧ ‖zGrad y p‖≤Dsize k z ∧ |p 2|≤1 ∧
    |(p 0)⁻¹|≤Dsize k z ∧ exp |x y p|≤Esize z ∧
    exp (-phase y p)≤Wsize z := by
  let z := k*(y-m)
  have hc (i : Fin 3) : |p i-truth k m i|≤radius k := by
    simpa only [Real.norm_eq_abs,PiLp.sub_apply] using (PiLp.norm_apply_le (p-truth k m) i).trans hn
  have h0 : |p 0-k|≤k/2 := (hc 0).trans (min_le_left _ _)
  have h1 : |p 1-m|≤k⁻¹ := (hc 1).trans ((min_le_right _ _).trans (min_le_left _ _))
  have h2 : |p 2|≤1/16 := by simpa [truth] using (hc 2).trans ((min_le_right _ _).trans (min_le_right _ _))
  obtain ⟨h0l,h0u⟩ := abs_le.mp h0
  have hkl : k/2≤p 0 := by linarith
  have hku : p 0≤2*k := by linarith
  have hratio : 0≤p 0/k ∧ p 0/k≤2 := ⟨div_nonneg hp.1.le hk.le,(div_le_iff₀ hk).mpr hku⟩
  have hy : k*|y-p 1|≤|z|+1 := by
    have hh := mul_le_mul_of_nonneg_left (abs_sub_le y m (p 1)) hk.le
    have he : k*|y-m|=|z| := by unfold z; rw [abs_mul,abs_of_pos hk]
    have H := mul_le_mul_of_nonneg_left h1 hk.le
    rw [mul_inv_cancel₀ hk.ne'] at H
    rw [mul_add,he,abs_sub_comm m (p 1)] at hh
    linarith
  have hz : |phase y p|≤2*(1+|z|) := by
    unfold phase
    rw [abs_mul,abs_of_pos hp.1]
    have h := mul_le_mul_of_nonneg_right hku (abs_nonneg (y-p 1))
    nlinarith only [h,hy]
  have hi : (p 0)⁻¹≤2*k⁻¹ := by
    have h := inv_le_inv₀ hp.1 (by positivity : 0<k/2) |>.mpr hkl
    rwa [inv_div,div_eq_mul_inv] at h
  have hy' : |y-p 1|≤k⁻¹*(1+|z|) := by
    rw [mul_comm k⁻¹,← div_eq_mul_inv]
    exact (le_div_iff₀ hk).mpr (by linarith [hy, mul_comm |y-p 1| k])
  have hg : ‖zGrad y p‖≤|y-p 1|+p 0 := by
    unfold zGrad
    apply (norm_sub_le _ _).trans
    simp [norm_smul,norm_e,Real.norm_eq_abs,abs_of_pos hp.1]
  have hD : 1≤Dsize k z := by
    unfold Dsize
    nlinarith [abs_nonneg z, inv_pos.mpr hk, mul_nonneg (show 0≤4+2*k+2*k⁻¹ by positivity) (abs_nonneg z)]
  have hE : 1≤Esize z := by unfold Esize; exact one_le_exp_iff.mpr (by positivity)
  have hW : 1≤Wsize z := by
    unfold Wsize
    exact one_le_mul_of_one_le_of_one_le (one_le_exp_iff.mpr (by norm_num)) (by linarith [exp_pos (-2*z)])
  have hx : exp |x y p|≤Esize z := by
    unfold Esize
    apply exp_le_exp.mpr
    have ht := mul_le_mul h2 hz (abs_nonneg _) (by norm_num : (0:ℝ)≤1/16)
    rw [← abs_mul] at ht
    unfold x
    linarith
  have hw : exp (-phase y p)≤Wsize z := by
    have hb : -phase y p≤2+max (-2*z) 0 := by
      have he : phase y p=(p 0/k)*z+p 0*(m-p 1) := by unfold phase z; field_simp; ring
      have hB := mul_le_mul hku h1 (abs_nonneg _) (by positivity : 0≤2*k)
      rw [mul_assoc,mul_inv_cancel₀ hk.ne',mul_one] at hB
      rw [abs_sub_comm] at hB
      have hC : -p 0*(m-p 1)≤2 := by
        have H := neg_abs_le (p 0*(m-p 1))
        rw [abs_mul,abs_of_pos hp.1] at H
        linarith
      rw [he]
      rcases le_or_gt 0 z with hz0|hz0
      · have H := mul_nonneg hratio.1 hz0
        linarith [le_max_right (-2*z) 0]
      · have H := mul_le_mul_of_nonpos_right hratio.2 hz0.le
        linarith [le_max_left (-2*z) 0]
    calc
      _ ≤ exp (2+max (-2*z) 0) := exp_le_exp.mpr hb
      _ ≤ Wsize z := by
        unfold Wsize
        rw [exp_add]
        apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
        rcases le_or_gt 0 (-2*z) with h|h
        · rw [max_eq_left h]; linarith
        · rw [max_eq_right h.le,exp_zero]; linarith [exp_pos (-2*z)]
  refine ⟨hD,hE,hW,hz.trans ?_,hg.trans ?_,h2.trans (by norm_num),?_,hx,hw⟩
  · unfold Dsize; nlinarith [abs_nonneg z,inv_pos.mpr hk,mul_nonneg (show 0≤2*k+2*k⁻¹ by positivity) (abs_nonneg z)]
  · unfold Dsize
    nlinarith [hy',hku,abs_nonneg z,inv_pos.mpr hk,mul_nonneg (show 0≤4+2*k+k⁻¹ by positivity) (abs_nonneg z)]
  · rw [abs_of_pos (inv_pos.mpr hp.1)]
    apply hi.trans
    unfold Dsize
    nlinarith [abs_nonneg z,inv_pos.mpr hk,mul_nonneg (show 0≤4+2*k+2*k⁻¹ by positivity) (abs_nonneg z)]

theorem local_hessian_bound {k : ℝ} (hk : 0<k) (m y : ℝ) {p : V}
    (hp : p∈domain) (hn : ‖p-truth k m‖≤radius k) :
    ‖hessian y p‖≤envelope k m y := by
  obtain ⟨hD,hE,hW,hz,hg,ht,hk',he,hw⟩ := local_coefficients hk m y hp hn
  exact hessian_bound y p hD hE hW hz hg ht hk'
    ((exp_le_exp.mpr (max_le (le_abs_self _) (abs_nonneg _))).trans he)
    ((exp_le_exp.mpr (neg_le_neg (w_ge hp.2 y))).trans hw)

noncomputable def remainderEnvelope (k m y : ℝ) :=
  let z := k*(y-m)
  6*(Wsize z+(Wsize z)^2*(1+Esize z))

theorem local_correction_bound {k : ℝ} (hk : 0<k) (m y : ℝ) {p : V}
    (hp : p∈domain) (hn : ‖p-truth k m‖≤radius k) :
    |extLog y p-coreLog y p|≤(p 2)^3*remainderEnvelope k m y := by
  obtain ⟨hD,hE,hW,hz,hg,ht,hk',he,hw⟩ := local_coefficients hk m y hp hn
  rcases hp.2.eq_or_lt with h|h
  · rw [core_face h.symm,sub_self,h.symm]
    simp
  have hB := correction_bound h y
  apply hB.trans
  have he' := (exp_le_exp.mpr (neg_le_abs (x y p))).trans he
  have hw2 : exp (-2*phase y p)≤(Wsize (k*(y-m)))^2 := by
    rw [show -2*phase y p=(2:ℕ)*(-phase y p) by push_cast; ring,exp_nat_mul]
    exact pow_le_pow_left₀ (exp_pos _).le hw 2
  have ht' : p 2≤1 := (le_abs_self _).trans ht
  have H := mul_le_mul ht' he' (exp_pos _).le (by norm_num : (0:ℝ)≤1)
  have HH := mul_le_mul hw2 (add_le_add_left H 1) (by positivity)
    (sq_nonneg (Wsize (k*(y-m))))
  have HF := mul_le_mul_of_nonneg_left (add_le_add hw HH) (show 0≤6*(p 2)^3 by positivity)
  unfold remainderEnvelope
  dsimp only
  unfold x at HF
  nlinarith only [HF]

theorem exp_half_integrable : Integrable (fun z : ℝ ↦ exp (-|z|/2)) := by
  have hp : IntegrableOn (fun z : ℝ ↦ exp (-z/2)) (Ioi 0) := by
    have H := integrableOn_rpow_mul_exp_neg_mul_rpow (p:=1) (s:=0) (b:=1/2)
      (by norm_num) (by norm_num) (by norm_num)
    convert H using 1
    funext z
    simp [div_eq_mul_inv]
    ring
  have hp' : IntegrableOn (fun z : ℝ ↦ exp (-|z|/2)) (Ioi 0) :=
    hp.congr_fun (fun z hz ↦ by rw [abs_of_pos (show 0<z from hz)]) measurableSet_Ioi
  have hm : IntegrableOn (fun z : ℝ ↦ exp (-|z|/2)) (Iic 0) := by
    rw [← Measure.map_neg_eq_self (volume : Measure ℝ)]
    let M : MeasurableEmbedding fun x : ℝ => -x := (Homeomorph.neg ℝ).measurableEmbedding
    rw [M.integrableOn_map_iff]
    simp_rw [Function.comp_def,abs_neg,neg_preimage,neg_Iic,neg_zero]
    exact Iff.mpr integrableOn_Ici_iff_integrableOn_Ioi hp'
  rw [← integrableOn_univ,← Iic_union_Ioi (a:=(0:ℝ))]
  exact hm.union hp'

theorem poly_abs_bound (z : ℝ) : (1+|z|)^4 ≤ (24*4^4*exp (1/4))*exp (|z|/4) := by
  have H := pow_div_factorial_le_exp ((1+|z|)/4) (by positivity) 4
  norm_num at H
  rw [add_div,exp_add] at H
  nlinarith only [H]

theorem base_tilt_bound (z : ℝ) :
    base z*exp (|z|/2)*(1+exp (-4*z))≤2*exp 18*exp (-|z|/2) := by
  unfold base LocScale.baseDensity Gumbel.loss
  rw [mul_add,mul_one]
  rcases le_or_gt 0 z with hz|hz
  · rw [abs_of_nonneg hz,← exp_add,← exp_add]
    have h1 : exp (-(z+exp (-z))+z/2)≤exp (-z/2) := exp_le_exp.mpr (by linarith [exp_pos (-z)])
    have h2 : exp (-(z+exp (-z))+z/2+-4*z)≤exp (-z/2) := exp_le_exp.mpr (by linarith [exp_pos (-z)])
    have h3 := one_le_exp_iff.mpr (by norm_num : (0:ℝ)≤18)
    nlinarith only [h1,h2,mul_nonneg (sub_nonneg.mpr h3) (exp_pos (-z/2)).le]
  · rw [abs_of_neg hz,← exp_add,← exp_add]
    have hE := pow_div_factorial_le_exp (-z) (by linarith : 0≤-z) 2
    norm_num at hE
    have hB : -6*z-exp (-z)≤18 := by nlinarith [sq_nonneg (z+6)]
    have h1 : exp (-(z+exp (-z))+-z/2)≤exp (18-(-z)/2) := exp_le_exp.mpr (by linarith)
    have h2 : exp (-(z+exp (-z))+-z/2+-4*z)≤exp (18-(-z)/2) := exp_le_exp.mpr (by linarith)
    calc
      _ ≤ exp (18-(-z)/2)+exp (18-(-z)/2) := add_le_add h1 h2
      _ = _ := by rw [show 18-(-z)/2=18+(-(-z)/2) by ring,exp_add]; ring

noncomputable def commonEnv (z : ℝ) := (1+|z|)^4*exp (|z|/4)*(1+exp (-4*z))

theorem common_integrable : Integrable (fun z ↦ base z*commonEnv z) := by
  let C := (24*4^4*exp (1/4))* (2*exp 18)
  refine (exp_half_integrable.const_mul C).mono' (by unfold commonEnv base LocScale.baseDensity Gumbel.loss; fun_prop)
    (ae_of_all _ fun z ↦ ?_)
  rw [Real.norm_eq_abs,abs_of_nonneg (by unfold commonEnv base LocScale.baseDensity; positivity)]
  have h1 := mul_le_mul_of_nonneg_right (poly_abs_bound z)
    (show 0≤base z*exp (|z|/4)*(1+exp (-4*z)) by unfold base LocScale.baseDensity; positivity)
  have h2 := mul_le_mul_of_nonneg_left (base_tilt_bound z) (show 0≤24*4^4*exp (1/4) by positivity)
  rw [show |z|/2=|z|/4+|z|/4 by ring,exp_add] at h2
  unfold commonEnv C
  change _≤_
  nlinarith only [h1,h2]

theorem W_bound (z : ℝ) : Wsize z≤2*exp 2*(1+exp (-4*z)) := by
  unfold Wsize
  have he : exp (-4*z)=(exp (-2*z))^2 := by rw [show -4*z=(2:ℕ)*(-2*z) by push_cast; ring,exp_nat_mul]
  rw [he]
  have h := sq_nonneg (exp (-2*z)-1)
  have hh := mul_le_mul_of_nonneg_left (show 1+exp (-2*z)≤2*(1+(exp (-2*z))^2) by nlinarith) (exp_pos 2).le
  linarith

theorem W_squared_bound (z : ℝ) : (Wsize z)^2≤2*(exp 2)^2*(1+exp (-4*z)) := by
  unfold Wsize
  rw [mul_pow,show -4*z=(2:ℕ)*(-2*z) by push_cast; ring,exp_nat_mul]
  have h := mul_le_mul_of_nonneg_left (show (1+exp (-2*z))^2≤2*(1+(exp (-2*z))^2) by nlinarith [sq_nonneg (exp (-2*z)-1)]) (sq_nonneg (exp 2))
  linarith

theorem E_square_eq (z : ℝ) : (Esize z)^2=exp (1/4)*exp (|z|/4) := by
  unfold Esize
  rw [← exp_nat_mul,← exp_add]
  congr 1
  push_cast
  ring

theorem envelope_integrable {k : ℝ} (hk : 0<k) (m : ℝ) :
    Integrable (envelope k m) (law (truth k m)) := by
  rw [law_locScale hk]
  let B (z : ℝ) := 25*Wsize z*(Esize z)^2*(Dsize k z)^4
  let C := 50*exp 2*exp (1/4)*(4+2*k+2*k⁻¹)^4
  have hB : Integrable (fun z ↦ base z*B z) := by
    refine (common_integrable.const_mul C).mono' (by unfold B base LocScale.baseDensity Gumbel.loss Wsize Esize Dsize; fun_prop)
      (ae_of_all _ fun z ↦ ?_)
    rw [Real.norm_eq_abs,abs_of_nonneg (by unfold B base LocScale.baseDensity Wsize Esize Dsize; positivity)]
    unfold B C commonEnv
    rw [E_square_eq,Dsize,mul_pow]
    have H := mul_le_mul_of_nonneg_left (W_bound z)
      (show 0≤base z*25*(exp (1/4)*exp (|z|/4))*((4+2*k+2*k⁻¹)^4*(1+|z|)^4) by unfold base LocScale.baseDensity; positivity)
    change _≤_
    linarith only [H]
  have H := LocScale.integrable_standardized_of_weighted (p:=(!₂[m,k⁻¹]:EuclideanSpace ℝ (Fin 2)))
    (inv_pos.mpr hk) Gumbel.contDiff_loss.continuous hB
  convert H using 1
  funext y
  unfold envelope B
  change _=25*Wsize ((y-m)/k⁻¹)*(Esize ((y-m)/k⁻¹))^2*(Dsize k ((y-m)/k⁻¹))^4
  rw [div_inv_eq_mul,mul_comm (y-m) k]

theorem remainder_integrable {k : ℝ} (hk : 0<k) (m : ℝ) :
    Integrable (remainderEnvelope k m) (law (truth k m)) := by
  rw [law_locScale hk]
  let B (z : ℝ) := 6*(Wsize z+(Wsize z)^2*(1+Esize z))
  let C := 6*(2*exp 2+4*(exp 2)^2*exp (1/4))
  have hB : Integrable (fun z ↦ base z*B z) := by
    refine (common_integrable.const_mul C).mono' (by unfold B base LocScale.baseDensity Gumbel.loss Wsize Esize; fun_prop)
      (ae_of_all _ fun z ↦ ?_)
    have he : 1≤Esize z := one_le_exp_iff.mpr (by positivity)
    have he' : 1+Esize z≤2*(Esize z)^2 := by nlinarith
    have h := mul_le_mul (W_squared_bound z) he' (by positivity) (by positivity)
    have hf : 1≤(1+|z|)^4 := one_le_pow₀ (by linarith [abs_nonneg z])
    have hx : 1≤exp (|z|/4) := one_le_exp_iff.mpr (by positivity)
    have hc : 1≤exp (1/4:ℝ) := one_le_exp_iff.mpr (by norm_num)
    have H := W_bound z
    rw [E_square_eq] at h
    rw [Real.norm_eq_abs,abs_of_nonneg (by unfold B base LocScale.baseDensity Wsize Esize; positivity)]
    have h' : Wsize z≤2*exp 2*(1+exp (-4*z))*exp (|z|/4) := H.trans (by
      simpa only [mul_one] using mul_le_mul_of_nonneg_left hx (by positivity : 0≤2*exp 2*(1+exp (-4*z))))
    have hb : B z≤C*exp (|z|/4)*(1+exp (-4*z)) := by
      unfold B C
      nlinarith only [h,h']
    have hb' := mul_le_mul_of_nonneg_right hf (show 0≤C*exp (|z|/4)*(1+exp (-4*z)) by unfold C; positivity)
    have hC := mul_le_mul_of_nonneg_left (hb.trans (by simpa only [one_mul] using hb')) (show 0≤base z from (exp_pos _).le)
    unfold commonEnv
    change _≤_
    linarith only [hC]
  have H := LocScale.integrable_standardized_of_weighted (p:=(!₂[m,k⁻¹]:EuclideanSpace ℝ (Fin 2)))
    (inv_pos.mpr hk) Gumbel.contDiff_loss.continuous hB
  convert H using 1
  funext y
  unfold remainderEnvelope B
  change _=6*(Wsize ((y-m)/k⁻¹)+(Wsize ((y-m)/k⁻¹))^2*(1+Esize ((y-m)/k⁻¹)))
  rw [div_inv_eq_mul,mul_comm (y-m) k]

#print axioms envelope_integrable
#print axioms remainder_integrable
#print axioms local_correction_bound
#print axioms local_hessian_bound
#print axioms hessian_bound
end Asymptotics.LeftEWCoreEnvelope
