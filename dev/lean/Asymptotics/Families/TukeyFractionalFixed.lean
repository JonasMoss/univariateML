module

public import Asymptotics.Families.TukeyFractionalShape
public import Asymptotics.Families.TukeyFractionalLocationError
public import Asymptotics.Families.TukeyFractionalRadiusTransfer
public import Asymptotics.Families.TukeyFractionalPoleSum
import all Asymptotics.Families.TukeyFractionalLocationError
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyShapeTransfer
import all Asymptotics.Families.TukeyFractionalRadiusTransfer
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Families.TukeyHeldScaleSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional Tukey likelihood at fixed shape

At feasible inverse affine tests the actual log gain is the sum of
the two compensated edge logs up to a term vanishing in probability.

## Deviations

The two shifts are fixed in extreme units. This is a pointwise
comparison and does not assert localization of any maximizing fit.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Edge.Window
namespace Asymptotics.TukeyLambdaRegular.Fractional
open TukeyFractionalCenter Endpoint
variable {l : ℝ}


/-! ## Residual after removing both logarithmic poles -/

private def smoothPart (l x : ℝ) :=
  log (density x (subuniformParam l)) - (1/l-1)*log x - (1/l-1)*log (2-x)

private theorem smooth_deriv (h0 : 0 < l) (h1 : l < 1) {x : ℝ} (hx : x ∈ Ioo (0 : ℝ) 2) :
    HasDerivAt (smoothPart l) (rem l h0 x) x := by
  obtain ⟨hu,he⟩ := subuniform_quantile_inverse h0 hx
  have h := subuniformObsScore_deriv h0 h1 hu
  rw [he] at h
  have hh := (h.sub (((hasDerivAt_id' x).log hx.1.ne').const_mul (1/l-1))).sub
    ((((hasDerivAt_id' x).const_sub 2).log (sub_pos.mpr hx.2).ne').const_mul (1/l-1))
  unfold smoothPart rem subuniformPhysicalScore
  convert hh using 1
  ring

private theorem rem_reflect (h0 : 0 < l) (h1 : l < 1) {x : ℝ} (hx : x ∈ Ioo (0 : ℝ) 2) :
    rem l h0 (2-x) = -rem l h0 x := by
  unfold rem
  rw [subuniformPhysicalScore_reflect h0 h1 hx,show 2-(2-x)=x by ring]
  ring

private theorem rem_deriv_reflect (h0 : 0 < l) (h1 : l < 1) {x : ℝ}
    (hx : x ∈ Ioo (0 : ℝ) 2) : deriv (rem l h0) (2-x) = deriv (rem l h0) x := by
  have hy : 2-x ∈ Ioo (0 : ℝ) 2 := ⟨by linarith [hx.2],by linarith [hx.1]⟩
  have h := (rem_deriv h0 h1 hy).differentiableAt.hasDerivAt.comp x
    ((hasDerivAt_id' x).const_sub 2)
  have hh : (rem l h0 ∘ fun z ↦ 2-z) =ᶠ[𝓝 x] fun z ↦ -rem l h0 z := by
    filter_upwards [Ioo_mem_nhds hx.1 hx.2] with z hz using rem_reflect h0 h1 hz
  have he := (h.congr_of_eventuallyEq hh.symm).unique
    (rem_deriv h0 h1 hx).differentiableAt.hasDerivAt.neg
  simpa using he

private theorem smooth_taylor (hl : 1 / 2 < l) (h1 : l < 1) {η : ℝ} (hη : 0 < η)
    (hη1 : η ≤ 1) :
    ∃ C ≥ 0, ∀ x y : ℝ, x ∈ Ioo (0 : ℝ) 2 → η*x ≤ y → η*(2-x) ≤ 2-y →
      |smoothPart l y - smoothPart l x - (y-x)*rem l (by linarith) x| ≤
        C * nearestEdge x ^ (1/l-3) * |y-x|^2 := by
  have h0 : 0 < l := by linarith
  have he : 1/l-3 ≤ 0 := by linarith [(div_lt_iff₀ h0).mpr (show 1 < 2*l by linarith)]
  obtain ⟨C,hC,hb⟩ := rem_bounds hl h1
  refine ⟨C*η^(1/l-3),by positivity,?_⟩
  intro x y hx hy hy'
  let d := nearestEdge x
  have hd : 0 < d := lt_min hx.1 (sub_pos.mpr hx.2)
  have ha : 0 < η*d := mul_pos hη hd
  let S := Icc (η*d) (2-η*d)
  have hs : S ⊆ Ioo (0 : ℝ) 2 := fun z hz ↦ ⟨ha.trans_le hz.1,by linarith [hz.2]⟩
  have hdx : d ≤ x := min_le_left _ _
  have hdx' : d ≤ 2-x := min_le_right _ _
  have hsmall := mul_le_of_le_one_left hd.le hη1
  have hxs : x ∈ S := ⟨hsmall.trans hdx,by linarith⟩
  have hys : y ∈ S := ⟨(mul_le_mul_of_nonneg_left hdx hη.le).trans hy,
    by linarith [mul_le_mul_of_nonneg_left hdx' hη.le]⟩
  let B := C*η^(1/l-3)*d^(1/l-3)
  have hB : 0 ≤ B := by unfold B; positivity
  have hder (z : ℝ) (hz : z ∈ S) : ‖deriv (rem l h0) z‖ ≤ B := by
    rw [Real.norm_eq_abs]
    have aux (t : ℝ) (ht : η*d ≤ t) (ht' : t ≤ 1) : |deriv (rem l h0) t| ≤ B := by
      apply (hb t ⟨ha.trans_le ht,ht'⟩).2.trans
      apply (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_nonpos ha ht he) hC).trans_eq
      rw [mul_rpow hη.le hd.le,←mul_assoc]
    rcases le_total z 1 with h|h
    · exact aux z hz.1 h
    rw [←rem_deriv_reflect h0 h1 (hs hz)]
    exact aux _ (by linarith [hz.2]) (by linarith)
  let T := S ∩ Metric.closedBall x |y-x|
  let f := fun z ↦ smoothPart l z - z*rem l h0 x
  have hf (z : ℝ) (hz : z ∈ T) : HasDerivAt f (rem l h0 z - rem l h0 x) z := by
    simpa only [one_mul] using! (smooth_deriv h0 h1 (hs hz.1)).sub
      ((hasDerivAt_id' z).mul_const (rem l h0 x))
  have hf' (z : ℝ) (hz : z ∈ T) : ‖deriv f z‖ ≤ B * |y-x| := by
    rw [(hf z hz).deriv]
    have h := Convex.norm_image_sub_le_of_norm_deriv_le
      (fun w hw ↦ (rem_deriv h0 h1 (hs hw)).differentiableAt) hder (convex_Icc _ _) hxs hz.1
    exact h.trans (mul_le_mul_of_nonneg_left (by simpa [dist_eq_norm] using
      (Metric.mem_closedBall.mp hz.2)) hB)
  have hh := Convex.norm_image_sub_le_of_norm_deriv_le
    (fun z hz ↦ (hf z hz).differentiableAt) hf'
    ((convex_Icc _ _).inter (convex_closedBall x _))
    ⟨hxs,Metric.mem_closedBall_self (abs_nonneg _)⟩
    ⟨hys,by simp [Real.dist_eq]⟩
  rw [Real.norm_eq_abs,Real.norm_eq_abs,mul_assoc B,←sq] at hh
  rwa [show smoothPart l y - smoothPart l x - (y-x)*rem l h0 x = f y - f x by unfold f; ring]


private theorem pole_error {η x r D u d M : ℝ} (hr : 0 < r) (hx : 0 < x)
    (hd : 0 < d) (hdx : d ≤ x) (hd1 : d ≤ 1) (hη : 0 < η)
    (hu : |u| ≤ M) (hD : |u - D * x| ≤ M)
    (hy : η * x ≤ x + (u - D * x) / r) (hb : η * x ≤ x + u / r) {p : ℝ} (hp : p ≤ -1) :
    |log (x + (u - D * x) / r) - log x - logMark u (r * x) + D / r| ≤
      (|D| *M / η) / r^2 * d^p := by
  let y := x+(u-D*x)/r
  let b := x+u/r
  have hy0 : 0 < y := (mul_pos hη hx).trans_le hy
  have hb0 : 0 < b := (mul_pos hη hx).trans_le hb
  have hM := (abs_nonneg u).trans hu
  have aux (z : ℝ) (hz : η*x ≤ z) (h : |z-x| ≤ M/r) :
      |D/r * ((z-x)/z)| ≤ (|D| *M/η)/r^2*d^p := by
    have hz' : 0 < z := (mul_pos hη hx).trans_le hz
    rw [abs_mul,abs_div,abs_div,abs_of_pos hr,abs_of_pos hz']
    calc
      _ ≤ |D|/r * (M/r/(η*d)) := mul_le_mul_of_nonneg_left
        (div_le_div₀ (by positivity) h (mul_pos hη hd)
          ((mul_le_mul_of_nonneg_left hdx hη.le).trans hz))
        (by positivity)
      _ = (|D| *M/η)/r^2*d^(-1:ℝ) := by rw [Real.rpow_neg_one]; ring
      _ ≤ _ := mul_le_mul_of_nonneg_left (rpow_le_rpow_of_exponent_ge hd hd1 hp) (by positivity)
  have hy' := aux y hy (by unfold y; rw [add_sub_cancel_left,abs_div,abs_of_pos hr]
                           exact div_le_div_of_nonneg_right hD hr.le)
  have hb' := aux b hb (by unfold b; rw [add_sub_cancel_left,abs_div,abs_of_pos hr]
                           exact div_le_div_of_nonneg_right hu hr.le)
  have ht : logMark u (r*x) = log b - log x := by
    unfold logMark
    rw [←log_div hb0.ne' hx.ne',show 1+u/(r*x)=b/x by unfold b; field_simp]
  have hl := log_le_sub_one_of_pos (div_pos hb0 hy0)
  have hh := log_le_sub_one_of_pos (div_pos hy0 hb0)
  rw [log_div hb0.ne' hy0.ne'] at hl
  rw [log_div hy0.ne' hb0.ne'] at hh
  have he : r*(y-b) = -D*x := by unfold y b; field_simp; ring
  have he1 : b/y-1-D/r = -(D/r*((y-x)/y)) := by field_simp; linarith only [he]
  have he2 : y/b-1+D/r = D/r*((b-x)/b) := by field_simp; linarith only [he]
  rw [ht,abs_le]
  change _ ≤ log y - _ - _ + _ ∧ log y - _ - _ + _ ≤ _
  constructor
  · linarith only [hl,he1,(abs_le.mp hy').1]
  · linarith only [hh,he2,(abs_le.mp hb').2]

/-! ## Single-observation error in the inverse affine chart -/

private def drift (l : ℝ) (h0 : 0 < l) (u v x : ℝ) :=
  (u-(u+v)/2*x)*cutRem l h0 x

private theorem drift_eq (h0 : 0 < l) (h1 : l < 1) {x : ℝ} (hx : x ∈ Ioo (0 : ℝ) 2)
    (u v : ℝ) :
    drift l h0 u v x + drift l h0 v u (2-x) = (u-(u+v)/2*x)*rem l h0 x := by
  unfold drift
  rcases le_total x 1 with h|h
  · rw [cutRem_zero h0 (by linarith : 1 ≤ 2-x)]
    simp [cutRem,min_eq_left h]
  rw [cutRem_zero h0 h]
  unfold cutRem
  rw [min_eq_left (by linarith : 2-x ≤ 1),rem_reflect h0 h1 hx]
  ring

open MovingShape

private theorem density_affine (h0 : 0 < l) (h1 : l < 1) {r u v x : ℝ}
    (hr : 0 < r) (ha : 0 < 1 - (u + v) / 2 / r)
    (hy : x + (u - (u + v) / 2 * x) / r ∈ Ioo (0 : ℝ) 2) :
    let a := 1 - (u + v) / 2 / r
    log (density x (param (u / (r * a)) (v / (r * a)) l)) =
      log a +
        log (density (x + (u - (u + v) / 2 * x) / r) (subuniformParam l)) := by
  intro a
  have ha' : 0 < a := ha
  let L := u/(r*a)
  let R := v/(r*a)
  have hb : 1+(L+R)/2 = a⁻¹ := by
    unfold L R
    field_simp
    unfold a
    field_simp
    ring
  have h : 0 < 1+(L+R)/2 := hb.symm ▸ inv_pos.mpr ha'
  have he : (x+L)/(1+(L+R)/2) = x+(u-(u+v)/2*x)/r := by
    rw [hb,div_inv_eq_mul]
    unfold L
    rw [add_mul,div_mul_eq_div_div,div_mul_cancel₀ _ ha'.ne']
    unfold a
    ring
  have hx : x ∈ Ioo (-L) (2+R) := by
    rw [← he] at hy
    exact ⟨by linarith [(lt_div_iff₀ h).mp hy.1],by linarith [(div_lt_iff₀ h).mp hy.2]⟩
  rw [(density_shift h0 h1 h hx).1,he,hb,div_inv_eq_mul,
    log_mul (density_pos h0 h1 hy).ne' ha'.ne',add_comm]

set_option maxHeartbeats 900000 in
-- Normalize the two pole corrections, Jacobian and Taylor term together.
private theorem affine_bound (hl : 1 / 2 < l) (h1 : l < 1) (u v : ℝ) {η : ℝ}
    (hη : 0 < η) (hη1 : η ≤ 1 / 2) :
    let D := (u + v) / 2
    let β := 1 / l - 1
    ∃ K ≥ 0, ∀ r x : ℝ, 0 < r → D / r ≤ η → x ∈ Ioo (0 : ℝ) 2 →
      2 * η * x ≤ x + u / r → 2 * η * (2 - x) ≤ 2 - x + v / r →
      let a := 1 - D / r
      |log (density x (param (u / (r * a)) (v / (r * a)) l)) -
        log (density x (subuniformParam l)) -
        β * logMark u (r * x) - β * logMark v (r * (2 - x)) -
        (drift l (by linarith) u v x + drift l (by linarith) v u (2 - x) -
          (1 + 2 * β) * D) / r| ≤
        K / r^2 * nearestEdge x ^ (1 / l - 3) := by
  intro D β
  have h0 : 0 < l := by linarith
  have hβ : 0 < β := sub_pos.mpr ((one_lt_div h0).mpr h1)
  have hp : 1/l-3 ≤ -1 := by linarith [(div_lt_iff₀ h0).mpr (show 1 < 2*l by linarith)]
  obtain ⟨C,hC,hT⟩ := smooth_taylor hl h1 hη (by linarith)
  let M := |u| + |v| + 2*|D|
  let A := |D| * M / η
  have hM : 0 ≤ M := by unfold M; positivity
  have hA : 0 ≤ A := by unfold A; positivity
  refine ⟨C*M^2 + (1+2*β)*A,by positivity,?_⟩
  intro r x hr hD hx hu hv a
  have hx' := sub_pos.mpr hx.2
  have hdx : nearestEdge x ≤ x := min_le_left _ _
  have hdv : nearestEdge x ≤ 2-x := min_le_right _ _
  have hd : 0 < nearestEdge x := lt_min hx.1 hx'
  have hd1 := (nearestEdge_bounds hx).2
  have hu' : η*x ≤ x+u/r := by linarith [mul_pos hη hx.1]
  have hv' : η*(2-x) ≤ 2-x+v/r := by linarith [mul_pos hη hx']
  let y := x+(u-D*x)/r
  have hy : η*x ≤ y := by
    rw [show y = x+u/r-D/r*x by unfold y; ring]
    linarith [mul_le_mul_of_nonneg_right hD hx.1.le]
  have he : 2-x+(v-D*(2-x))/r = 2-y := by unfold y D; ring
  have hy' : η*(2-x) ≤ 2-y := by
    rw [←he,show 2-x+(v-D*(2-x))/r = 2-x+v/r-D/r*(2-x) by ring]
    linarith [mul_le_mul_of_nonneg_right hD hx'.le]
  have hym : y ∈ Ioo (0 : ℝ) 2 :=
    ⟨(mul_pos hη hx.1).trans_le hy,by linarith [mul_pos hη hx']⟩
  have hux : |u-D*x| ≤ M := by
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_pos hx.1]
    unfold M
    linarith [mul_le_mul_of_nonneg_left hx.2.le (abs_nonneg D),abs_nonneg v]
  have hvx : |v-D*(2-x)| ≤ M := by
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_pos hx']
    unfold M
    linarith [mul_le_mul_of_nonneg_left hx.1.le (abs_nonneg D),abs_nonneg u]
  have hL := pole_error hr hx.1 hd hdx hd1 hη (by unfold M; linarith [abs_nonneg v,abs_nonneg D] :
    |u| ≤ M) hux hy hu' hp
  have hR := pole_error hr hx' hd hdv hd1 hη (by unfold M; linarith [abs_nonneg u,abs_nonneg D] :
    |v| ≤ M) hvx (by rw [he]; exact hy') hv' hp
  rw [he] at hR
  have ha : η ≤ a := by unfold a; linarith
  have hJ := pole_error hr zero_lt_one hd hd1 hd1 hη (by simpa using hM : |(0 : ℝ)| ≤ M)
    (D:=D) (by
      simp only [mul_one,zero_sub,abs_neg]
      unfold M
      linarith [abs_nonneg u,abs_nonneg v,abs_nonneg D])
    (by rw [mul_one,mul_one,zero_sub,neg_div,←sub_eq_add_neg]; exact ha) (by simp; linarith) hp
  simp only [mul_one,zero_sub,neg_div,←sub_eq_add_neg,log_one,sub_zero,logMark,
    zero_div,add_zero] at hJ
  have hS := hT x y hx hy hy'
  have hdis : |y-x| ≤ M/r := by
    unfold y
    rw [add_sub_cancel_left,abs_div,abs_of_pos hr]
    exact div_le_div_of_nonneg_right hux hr.le
  have hS' := hS.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hdis 2)
    (mul_nonneg hC (rpow_nonneg hd.le _)))
  rw [density_affine h0 h1 hr (hη.trans_le ha) hym,drift_eq h0 h1 hx]
  have hL' := mul_le_mul_of_nonneg_left hL hβ.le
  have hR' := mul_le_mul_of_nonneg_left hR hβ.le
  rw [←abs_of_pos hβ,←abs_mul] at hL' hR'
  simp only [abs_of_pos hβ] at hL' hR'
  unfold smoothPart at hS'
  rw [div_pow,show y-x=(u-D*x)/r by unfold y; ring] at hS'
  unfold A a y D β at *
  rw [abs_le]
  constructor
  · linear_combination (abs_le.mp hL').1 + (abs_le.mp hR').1 + (abs_le.mp hJ).1 +
      (abs_le.mp hS').1
  · linear_combination (abs_le.mp hL').2 + (abs_le.mp hR').2 + (abs_le.mp hJ).2 +
      (abs_le.mp hS').2

/-! ## Centering by reflection and the folded radius identity -/

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem drift_control (hl : 1 / 2 < l) (h1 : l < 1) (u v : ℝ)
    (s : IIDSample P (law (subuniformParam l))) :
    let f := drift l (by linarith) u v
    let μ := law (subuniformParam l)
    Integrable f μ ∧ TendstoInMeasure P (fun n w ↦
      (∑ i ∈ Finset.range n, (f (s.obs i w) - ∫ x, f x ∂μ)) / Edge.scale 1 (1/l) n)
        atTop (fun _ ↦ 0) := by
  intro f μ
  have h0 : 0 < l := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  have hα := (one_lt_div h0).mpr h1
  have hα' : 1/l < 2 := (div_lt_iff₀ h0).mpr (by linarith)
  obtain ⟨C,hC,hb⟩ := rem_bounds hl h1
  obtain ⟨he,hd⟩ := subuniform_edge_law h0 h1
  have hsupp : ∀ᵐ d ∂μ,d ∈ Ioc (0 : ℝ) 2 :=
    (subuniform_support h0 h1).mono fun _ h ↦ ⟨h.1,h.2.le⟩
  have hm : Measurable f := by
    have hc := (clampedCDF_continuous h0).measurable
    unfold f drift cutRem rem subuniformPhysicalScore subuniformObsScore
    fun_prop
  let D := (u+v)/2
  let K := (|u| + |D|)*C
  have hK : 0 ≤ K := by unfold K; positivity
  have hf : ∀ᵐ d ∂μ, |f d| ≤ K*d^(1/l-1-1) := by
    filter_upwards [hsupp] with d hd
    unfold f drift
    rcases le_total d 1 with h|h
    · have hle : |u-D*d| ≤ |u| + |D| := by
        refine (abs_sub _ _).trans (add_le_add le_rfl ?_)
        rw [abs_mul,abs_of_pos hd.1]
        exact mul_le_of_le_one_right (abs_nonneg D) h
      unfold cutRem K
      rw [min_eq_left h,abs_mul,show 1/l-1-1 = 1/l-2 by ring,mul_assoc]
      exact mul_le_mul hle (hb d ⟨hd.1,h⟩).1 (abs_nonneg _) (by positivity)
    rw [cutRem_zero h0 h,mul_zero,abs_zero]
    exact mul_nonneg hK (rpow_nonneg hd.1.le _)
  refine ⟨?_,centered_weaker_pole_bounded he hd hα hα' (κ:=1/l-1)
    (by linarith) (by linarith) hK (by norm_num : (0 : ℝ)<2) hsupp hm hf s⟩
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) μ := by
    simpa only [pow_one] using Edge.inverse_moment_integrable he hd 1 (by simpa using hα)
  apply (hi.const_mul (K * 2^(1/l-1))).mono hm.aestronglyMeasurable
  filter_upwards [hf,hsupp] with d h hD
  rw [Real.norm_eq_abs,Real.norm_of_nonneg
    (mul_nonneg (by positivity) (inv_nonneg.mpr hD.1.le))]
  apply h.trans
  rw [rpow_sub hD.1,rpow_one,div_eq_mul_inv,←mul_assoc]
  apply mul_le_mul_of_nonneg_right _ (inv_nonneg.mpr hD.1.le)
  exact mul_le_mul_of_nonneg_left (rpow_le_rpow hD.1.le hD.2 (by linarith)) hK

private theorem drift_mean (hl : 1 / 2 < l) (h1 : l < 1) (u v : ℝ)
    (s : IIDSample P (law (subuniformParam l))) :
    let f := drift l (by linarith)
    let μ := law (subuniformParam l)
    let β := 1/l-1
    (∫ x, f u v x ∂μ) + (∫ x, f v u x ∂μ) + (u+v)*β*(∫ x, x⁻¹ ∂μ) =
      (1+2*β)*((u+v)/2) := by
  intro f μ β
  have h0 : 0 < l := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  let := fractionalFold_probability h0 h1
  let ν := fractionalFoldLaw l
  let B := fun d ↦ radiusResidual l h0 d + β*d⁻¹ + (1+2*β)
  obtain ⟨he,hd⟩ := subuniform_edge_law h0 h1
  obtain ⟨he',hd'⟩ := foldedEdge_law h0 h1
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) μ := by
    simpa only [pow_one] using Edge.inverse_moment_integrable he hd 1
      (by simpa using (one_lt_div h0).mpr h1)
  have hi' : Integrable (fun d : ℝ ↦ d⁻¹) ν := by
    let : IsProbabilityMeasure (μ.map nearestEdge) := fractionalFold_probability h0 h1
    simpa only [pow_one] using! Edge.inverse_moment_integrable he' hd' 1
      (by simpa using (one_lt_div h0).mpr h1)
  have hR := radiusResidual_integrable hl h1
  have hB : Integrable B ν := (hR.add (hi'.const_mul β)).add (integrable_const _)
  have hmean : (∫ d, B d ∂ν) = 1+2*β := by
    unfold B
    rw [integral_add (show Integrable (fun d ↦ radiusResidual l h0 d + β*d⁻¹) ν from
      hR.add (hi'.const_mul β)) (integrable_const _),
      integral_add hR (hi'.const_mul β),integral_const_mul,integral_const,
      probReal_univ,one_smul,radiusResidual_center hl h1]
    unfold β
    ring
  let G := fun x ↦ f u v x + f v u x + (u+v)*β*x⁻¹
  have hf := (drift_control hl h1 u v s).1
  have hg := (drift_control hl h1 v u s).1
  have hG : Integrable G μ := (hf.add hg).add (hi.const_mul _)
  have hG' : (∫ x, G x ∂μ) =
      (∫ x, f u v x ∂μ) + (∫ x, f v u x ∂μ) + (u+v)*β*(∫ x, x⁻¹ ∂μ) := by
    unfold G
    rw [integral_add (show Integrable (fun d ↦ f u v d + f v u d) μ from hf.add hg)
      (hi.const_mul _),integral_add hf hg,integral_const_mul]
  have aux (d : ℝ) (hd : d ∈ Ioc (0 : ℝ) 1) : G d + G (2-d) = (u+v)*B d := by
    unfold G f drift B radiusResidual
    rw [cutRem_zero h0 (by linarith [hd.2] : 1 ≤ 2-d)]
    unfold cutRem rem β
    rw [min_eq_left hd.2]
    have h2 : 0 < 2-d := by linarith [hd.2]
    field_simp [hd.1.ne']
    ring
  have heq : (fun x ↦ G x + G (2-x)) =ᵐ[μ] fun x ↦ (u+v)*B (nearestEdge x) := by
    filter_upwards [subuniform_support h0 h1] with x hx
    unfold nearestEdge
    rcases le_total x 1 with h|h
    · rw [min_eq_left (by linarith : x ≤ 2-x)]
      exact aux x ⟨hx.1,h⟩
    rw [min_eq_right (by linarith : 2-x ≤ x),add_comm]
    simpa only [show 2-(2-x) = x by ring] using aux (2-x) ⟨sub_pos.mpr hx.2,by linarith⟩
  have ht : Measurable (fun x : ℝ ↦ 2-x) := by fun_prop
  have hmap : μ.map (fun x ↦ 2-x) = μ := subuniform_reflect_law h0 h1
  have hiG : Integrable G (μ.map (fun x ↦ 2-x)) := hmap.symm ▸ hG
  have HH := integral_congr_ae heq
  have hiG' : Integrable (fun x ↦ G (2-x)) μ := hiG.comp_measurable ht
  rw [integral_add hG hiG',← integral_map ht.aemeasurable
    hiG.aestronglyMeasurable,hmap,integral_const_mul,← integral_map
    nearestEdge_measurable.aemeasurable hB.aestronglyMeasurable] at HH
  change (∫ x, G x ∂μ) + (∫ x, G x ∂μ) = (u+v)*(∫ d, B d ∂ν) at HH
  rw [hmean,hG'] at HH
  linarith

/-! ## Summation on relatively clear trials -/

/-- Log gain for the actual shifted density at the true shape.
Use only on the interior of the shifted support. -/
@[expose] def fixedGain (s : IIDSample P (law (subuniformParam l))) (u v : ℝ)
    (n : ℕ) (w : Ω) :=
  let r := Edge.scale 1 (1/l) n
  let a := 1-(u+v)/2/r
  ∑ i ∈ Finset.range n, (log (density (s.obs i w) (param (u/(r*a)) (v/(r*a)) l)) -
    log (density (s.obs i w) (subuniformParam l)))

private def centered (h0 : 0 < l) (s : IIDSample P (law (subuniformParam l)))
    (u v : ℝ) (n : ℕ) (w : Ω) :=
  (∑ i ∈ Finset.range n, (drift l h0 u v (s.obs i w) -
    ∫ x, drift l h0 u v x ∂law (subuniformParam l))) / Edge.scale 1 (1/l) n

private def poles (s : IIDSample P (law (subuniformParam l))) (K : ℝ) (n : ℕ) (w : Ω) :=
  ∑ i ∈ Finset.range n, K/(Edge.scale 1 (1/l) n)^2 * (s.obs i w)^(1/l-3)

private def controlled (h0 : 0 < l) (s : IIDSample P (law (subuniformParam l)))
    (u v b K ε : ℝ) (n : ℕ) (w : Ω) : Prop :=
  Edge.Clear (Edge.scale 1 (1/l) n) u b n (fun i ↦ s.obs i w) ∧
  |centered h0 s u v n w| < ε ∧ poles s K n w < ε

private theorem control_prob (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v : ℝ)
    {ε ρ : ℝ} (hε : 0 < ε) (hρ : 0 < ρ) :
    ∃ b ∈ Ioo (0 : ℝ) 1, ∀ K ≥ 0, ∀ᶠ n in atTop,
      P.real {w | ¬ controlled (by linarith) s u v b K ε n w} ≤ ρ := by
  have h0 : 0 < l := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  obtain ⟨he,hd⟩ := subuniform_edge_law h0 h1
  have hα := (one_lt_div h0).mpr h1
  have hα2 : 1/l < 2 := (div_lt_iff₀ h0).mpr (by linarith)
  have hp : 0 < ρ/3 := by positivity
  obtain ⟨b,hb,hc⟩ := Edge.relative_clearance he s u hp
  refine ⟨b,hb,?_⟩
  intro K hK
  have hP := weaker_pole_sum he hd hα hα2 (κ:=1/l-1) (by linarith) (by linarith) hK s
  rw [show 1/l-1-2 = 1/l-3 by ring] at hP
  have hC : TendstoInMeasure P (centered h0 s u v) atTop (fun _ ↦ 0) :=
    (drift_control hl h1 u v s).2
  filter_upwards [hc,(tendstoInMeasure_iff_measureReal_norm.mp hC ε hε).eventually
    (gt_mem_nhds hp),(tendstoInMeasure_iff_measureReal_norm.mp hP ε hε).eventually
    (gt_mem_nhds hp)] with n h1' h2 h3
  refine le_trans ?_ (((add_le_add (add_le_add h1' h2.le) h3.le).trans (by linarith)))
  refine le_trans (measureReal_mono ?_) ((measureReal_union_le _ _).trans
    (add_le_add (measureReal_union_le _ _) le_rfl))
  intro w hw
  by_contra hh
  obtain ⟨hBC,hP'⟩ := not_or.mp hh
  obtain ⟨hB',hC'⟩ := not_or.mp hBC
  apply hw
  refine ⟨not_not.mp hB',?_,?_⟩
  · by_contra! h
    apply hC'
    simpa using h
  · by_contra! h
    apply hP'
    change ε ≤ ‖poles s K n w - 0‖
    simpa using h.trans (le_abs_self _)

private theorem sum_identity (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v : ℝ) (n : ℕ) (w : Ω) :
    let h0 : 0 < l := by linarith
    let t := subuniformReflectedSample h0 h1 s
    let r := Edge.scale 1 (1/l) n
    let β := 1/l-1
    let D := (u+v)/2
    let a := 1-D/r
    fixedGain s u v n w - sampleLog 1 (1/l) s u n w - sampleLog 1 (1/l) t v n w -
      centered h0 s u v n w - centered h0 t v u n w =
    ∑ i ∈ Finset.range n,
      (log (density (s.obs i w) (param (u/(r*a)) (v/(r*a)) l)) -
       log (density (s.obs i w) (subuniformParam l)) -
       β*logMark u (r*s.obs i w) - β*logMark v (r*t.obs i w) -
       (drift l h0 u v (s.obs i w) + drift l h0 v u (t.obs i w) - (1+2*β)*D)/r) := by
  intro h0 t r β D a
  have he := drift_mean hl h1 u v s
  unfold fixedGain sampleLog centered Edge.Window.sampleDistance
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,← Finset.sum_div,← Finset.mul_sum]
  unfold a r β D
  rw [←he]
  ring


/-- At a fixed feasible test the two compensated logs exhaust the
fixed-shape likelihood increment in probability. -/
theorem fixed_remainder (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v : ℝ) {ε : ℝ} (hε : 0 < ε) :
    let t := subuniformReflectedSample (by linarith : 0 < l) h1 s
    let r := Edge.scale 1 (1/l)
    Tendsto (fun n ↦ P.real {w | (Edge.feasible (r n) n (fun j ↦ s.obs j w) u ∧
      Edge.feasible (r n) n (fun j ↦ 2-s.obs j w) v) ∧
      ε ≤ |fixedGain s u v n w - sampleLog 1 (1/l) s u n w -
        sampleLog 1 (1/l) t v n w|}) atTop (𝓝 0) := by
  intro t r
  have h0 : 0 < l := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  have he := (subuniform_edge_law h0 h1).1
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le measureReal_nonneg,?_⟩
  intro ρ hρ
  have hp : 0 < ρ/3 := by positivity
  have he' : 0 < ε/4 := by positivity
  obtain ⟨b,hb,hB⟩ := control_prob hl h1 s u v he' hp
  obtain ⟨c,hc,hC⟩ := control_prob hl h1 t v u he' hp
  let η := min b c / 2
  have hη : 0 < η := div_pos (lt_min hb.1 hc.1) (by norm_num)
  have hηb : 2*η ≤ b := by unfold η; linarith [min_le_left b c]
  have hηc : 2*η ≤ c := by unfold η; linarith [min_le_right b c]
  obtain ⟨K,hK,hbound⟩ := affine_bound hl h1 u v hη (by linarith [hb.2])
  have hsmall : Tendsto (fun n ↦ (u+v)/2/r n) atTop (𝓝 0) := by
    simpa [r,div_eq_mul_inv] using (Edge.scale_tendsto he).inv_tendsto_atTop.const_mul ((u+v)/2)
  filter_upwards [hB K hK,hC K hK,hsmall.eventually (gt_mem_nhds hη),
    eventually_gt_atTop (0:ℕ)] with n hL hR hD hn
  have hr : 0 < r n := Edge.scale_pos he hn
  refine lt_of_le_of_lt ?_ ((add_le_add hL hR).trans_lt (by linarith))
  refine le_trans (measureReal_mono ?_) (measureReal_union_le _ _)
  rintro w ⟨⟨hu,hv⟩,herr⟩
  by_contra hh
  obtain ⟨hl',hr'⟩ := not_or.mp hh
  obtain ⟨hleft,hf,hpL⟩ : controlled h0 s u v b K (ε/4) n w := not_not.mp hl'
  obtain ⟨hright,hg,hpR⟩ : controlled h0 t v u c K (ε/4) n w := not_not.mp hr'
  have H : |fixedGain s u v n w - sampleLog 1 (1/l) s u n w -
      sampleLog 1 (1/l) t v n w - centered h0 s u v n w - centered h0 t v u n w| ≤
      poles s K n w + poles t K n w := by
    rw [sum_identity hl h1 s u v n w]
    unfold poles
    rw [←Finset.sum_add_distrib]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    apply Finset.sum_le_sum
    intro i hi
    have hi' := Finset.mem_range.mp hi
    let x := s.obs i w
    have hx : 0 < x := (hleft i hi').1
    have hy : 0 < 2-x := (hright i hi').1
    have hup := hleft.gap (L:=u/r n) hr (by rw [mul_div_cancel₀ _ hr.ne']; simpa using hb.1.le)
      hu i hi'
    have hvp := hright.gap (L:=v/r n) hr (by rw [mul_div_cancel₀ _ hr.ne']; simpa using hc.1.le)
      hv i hi'
    apply (hbound (r n) x hr hD.le ⟨hx,by linarith⟩
      ((mul_le_mul_of_nonneg_right hηb hx.le).trans hup.le)
      ((mul_le_mul_of_nonneg_right hηc hy.le).trans hvp.le)).trans
    change K/(r n)^2 * (min x (2-x))^(1/l-3) ≤
      K/(r n)^2*x^(1/l-3) + K/(r n)^2*(2-x)^(1/l-3)
    rw [←mul_add]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    rcases le_total x (2-x) with h|h
    · rw [min_eq_left h]
      exact le_add_of_nonneg_right (rpow_nonneg hy.le _)
    rw [min_eq_right h]
    exact le_add_of_nonneg_left (rpow_nonneg hx.le _)
  apply (not_lt_of_ge herr)
  rw [abs_lt] at hf hg ⊢
  rw [abs_le] at H
  constructor <;> linarith

end Asymptotics.TukeyLambdaRegular.Fractional
