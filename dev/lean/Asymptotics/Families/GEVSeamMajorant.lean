module

public import Asymptotics.Families.GEVNegativeVector
public import Asymptotics.Families.GEVSeamAnalytic
import Mathlib.Analysis.Calculus.ContDiff.Deriv

set_option linter.style.header false
public section
open Set Filter Topology Real
open scoped ContDiff

namespace Asymptotics.GEVRegular

/-- A fixed cutoff in the standardized support argument, rather than
in physical distance. This makes the same upper extension work for
both signs of shape and across the Gumbel seam. -/
@[expose] noncomputable def seamGap (b : ℝ) : ℝ := boundedGap (1/2) b

theorem seamGap_pos (b : ℝ) : 0<seamGap b :=
  (by norm_num : (0:ℝ)<1/2/2).trans_le (boundedGap_bounds (by norm_num : 0<(1/2:ℝ)) b).1

theorem seamGap_eq {b : ℝ} (hb : 1/2≤b) : seamGap b=b :=
  boundedGap_eq (by norm_num) hb

theorem seamGap_contDiff : ContDiff ℝ 2 seamGap := by
  have hD : ∀ b, HasDerivAt seamGap (boundedGapD (1/2) b) b :=
    fun b ↦ boundedGap_hasDerivAt (by norm_num) b
  have hDD : ∀ b, HasDerivAt (boundedGapD (1/2)) (boundedGapDD (1/2) b) b :=
    fun b ↦ boundedGapD_hasDerivAt (by norm_num) b
  rw [show (2:ℕ∞ω)=1+1 by norm_num,contDiff_succ_iff_deriv]
  refine ⟨fun b ↦ (hD b).differentiableAt,by simp,?_⟩
  rw [show deriv seamGap=boundedGapD (1/2) from funext fun b ↦ (hD b).deriv,contDiff_one_iff_deriv]
  refine ⟨fun b ↦ (hDD b).differentiableAt,?_⟩
  rw [show deriv (boundedGapD (1/2))=boundedGapDD (1/2) from funext fun b ↦ (hDD b).deriv]
  unfold boundedGapDD
  exact (Negative.continuous_unitFloorDD.comp (continuous_id.div_const _)).div_const _

@[expose] noncomputable def seamLogGap (w : ℝ) : ℝ := log (seamGap (1+w))

theorem seamLogGap_contDiff : ContDiff ℝ 2 seamLogGap :=
  ((seamGap_contDiff.comp (contDiff_const.add contDiff_id)).log
    (fun x ↦ (seamGap_pos _).ne'))

theorem seamLogGap_eq {w : ℝ} (hw : -1/2≤w) :
    seamLogGap w=log (1+w) := by
  unfold seamLogGap
  rw [seamGap_eq (by linarith)]

@[expose] noncomputable def seamSlope (w : ℝ) : ℝ := dslope seamLogGap 0 w

theorem seamSlope_zero : seamSlope 0=1 := by
  have he : seamLogGap=ᶠ[𝓝 0] (fun w ↦ log (1+w)) := by
    filter_upwards [Ioi_mem_nhds (by norm_num : (-1/2:ℝ)<0)] with w hw
    exact seamLogGap_eq hw.le
  rw [seamSlope,dslope_same,he.deriv_eq]
  simpa [logSlope,dslope_same] using logSlope_zero

theorem seamSlope_nonzero {w : ℝ} (hw : w≠0) :
    seamSlope w=seamLogGap w/w := by
  rw [seamSlope,dslope_of_ne _ hw,slope_def_field,seamLogGap_eq (by norm_num : (-1/2:ℝ)≤0)]
  simp

theorem seamSlope_eq {w : ℝ} (hw : -1/2≤w) : seamSlope w=logSlope w := by
  by_cases h : w=0
  · subst w
    rw [seamSlope_zero,logSlope_zero]
  · rw [seamSlope_nonzero h,logSlope_nonzero h,seamLogGap_eq hw]

theorem seamSlope_contDiff : ContDiff ℝ 2 seamSlope := by
  apply contDiff_iff_contDiffAt.mpr
  intro w
  by_cases h : w=0
  · subst w
    apply ((logSlope_analytic (by norm_num : (-1:ℝ)<0)).contDiffAt (n:=2)).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds (by norm_num : (-1/2:ℝ)<0)] with t ht
    exact seamSlope_eq ht.le
  · have hf : ContDiffAt ℝ 2 (fun w ↦ seamLogGap w/w) w :=
      seamLogGap_contDiff.contDiffAt.div contDiffAt_id h
    apply hf.congr_of_eventuallyEq
    filter_upwards [eventually_ne_nhds h] with t ht
    exact seamSlope_nonzero ht

theorem seamSlope_pos (w : ℝ) : 0<seamSlope w := by
  rcases lt_trichotomy w 0 with h|rfl|h
  · rw [seamSlope_nonzero h.ne,seamLogGap]
    apply div_pos_of_neg_of_neg _ h
    apply log_neg (seamGap_pos _)
    have hb := (boundedGap_bounds (by norm_num : 0<(1/2:ℝ)) (1+w)).2.1
    exact hb.trans_lt (max_lt (by norm_num) (by linarith))
  · rw [seamSlope_zero]; norm_num
  · rw [seamSlope_eq (by linarith),logSlope_nonzero h.ne']
    exact div_pos (log_pos (by linarith)) h

@[expose] noncomputable def seamUpper (d : ℝ) (p : Param) : ℝ :=
  let z := standardized d p
  let u := z*seamSlope (p.2.2*z)
  (-log p.2.1-seamLogGap (p.2.2*z)-u-exp (-u))

theorem seamUpper_contDiffAt {d : ℝ} {p : Param} (hs : 0<p.2.1) :
    ContDiffAt ℝ 2 (seamUpper d) p := by
  have hz : ContDiffAt ℝ 2 (standardized d) p := by
    unfold standardized
    fun_prop (disch := exact hs.ne')
  have hw : ContDiffAt ℝ 2 (fun q : Param ↦ q.2.2*standardized d q) p :=
    contDiffAt_snd.snd.mul hz
  have hu : ContDiffAt ℝ 2 (fun q : Param ↦ standardized d q*seamSlope (q.2.2*standardized d q)) p :=
    hz.mul (seamSlope_contDiff.contDiffAt.comp p hw)
  have hl : ContDiffAt ℝ 2 (fun q : Param ↦ seamLogGap (q.2.2*standardized d q)) p :=
    seamLogGap_contDiff.contDiffAt.comp p hw
  exact (((contDiffAt_snd.fst.log hs.ne').neg.sub hl).sub hu).sub hu.neg.exp

theorem seamUpper_eq {d : ℝ} {p : Param} (hw : -1/2≤p.2.2*standardized d p) :
    seamUpper d p=seamLog d p := by
  unfold seamUpper seamLog
  dsimp only
  rw [seamSlope_eq hw,seamLogGap_eq hw]

@[expose] noncomputable def shapeLog (ξ b : ℝ) : ℝ :=
  (-1-1/ξ)*log b-exp (log b*(-1/ξ))

theorem shapeLog_derivative {ξ b : ℝ} (hξ : ξ≠0) (hb : 0<b) :
    HasDerivAt (shapeLog ξ) ((b^(-1/ξ)-(1+ξ))/(ξ*b)) b := by
  have hl := (hasDerivAt_id b).log hb.ne'
  have H := (hl.const_mul (-1-1/ξ)).sub ((hl.mul_const (-1/ξ)).exp)
  convert H using 1
  · rfl
  · rw [Real.rpow_def_of_pos hb]
    field_simp [hξ,hb.ne']
    simp
    ring

/-- Both signs of regular shape have increasing log density as the
standardized gap rises from zero to one half. -/
theorem shapeLog_monotone {ξ : ℝ} (hlo : -1/2≤ξ) (hhi : ξ≤1/2) (hξ : ξ≠0) :
    MonotoneOn (shapeLog ξ) (Ioc 0 (1/2)) := by
  apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
  · intro b hb
    exact (shapeLog_derivative hξ hb.1).continuousAt.continuousWithinAt
  · intro b hb
    exact (shapeLog_derivative hξ (interior_subset hb).1).differentiableAt.differentiableWithinAt
  · intro b hb
    have hb' : b∈Ioc (0:ℝ) (1/2) := interior_subset hb
    rw [(shapeLog_derivative hξ hb'.1).deriv]
    rcases lt_or_gt_of_ne hξ with hneg|hpos
    · have hr : 2≤ -1/ξ := (le_div_iff_of_neg hneg).mpr (by linarith)
      have hpow : b^(-1/ξ)≤1/4 := by
        calc
          _≤(1/2:ℝ)^(-1/ξ) := Real.rpow_le_rpow hb'.1.le hb'.2 (by linarith)
          _≤(1/2:ℝ)^(2:ℝ) := Real.rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num) hr
          _=_ := by norm_num [Real.rpow_two]
      exact div_nonneg_of_nonpos (by linarith) (mul_nonpos_of_nonpos_of_nonneg hneg.le hb'.1.le)
    · have hr : -1/ξ≤ -2 := (div_le_iff₀ hpos).mpr (by linarith)
      have hpow : 4≤b^(-1/ξ) := by
        calc
          4=(1/2:ℝ)^(-2:ℝ) := by rw [Real.rpow_neg (by norm_num),Real.rpow_two]; norm_num
          _≤(1/2:ℝ)^(-1/ξ) := Real.rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num) hr
          _≤_ := Real.rpow_le_rpow_of_nonpos hb'.1 hb'.2 (by linarith)
      exact div_nonneg (by linarith) (mul_nonneg hpos.le hb'.1.le)

theorem seamUpper_formula {d : ℝ} {p : Param} (hξ : p.2.2≠0) :
    seamUpper d p = -log p.2.1+shapeLog p.2.2 (seamGap (supportArg d p)) := by
  let z := standardized d p
  change -log p.2.1-seamLogGap (p.2.2*z)-z*seamSlope (p.2.2*z)-
    exp (-(z*seamSlope (p.2.2*z)))= -log p.2.1+shapeLog p.2.2 (seamGap (1+p.2.2*z))
  unfold shapeLog
  by_cases hz : z=0
  · rw [hz,mul_zero,seamLogGap_eq (by norm_num : (-1/2:ℝ)≤0)]
    simp
    rw [seamGap_eq (by norm_num : (1/2:ℝ)≤1)]
    simp; ring
  · rw [seamSlope_nonzero (mul_ne_zero hξ hz)]
    have he : z*(seamLogGap (p.2.2*z)/(p.2.2*z))=seamLogGap (p.2.2*z)/p.2.2 := by field_simp
    rw [he]
    unfold seamLogGap
    change _ = -log p.2.1+((-1-1/p.2.2)*log (seamGap (1+p.2.2*z))-
      exp (log (seamGap (1+p.2.2*z))*(-1/p.2.2)))
    rw [show -(log (seamGap (1+p.2.2*z))/p.2.2)=log (seamGap (1+p.2.2*z))*(-1/p.2.2) by ring]
    ring

theorem seamUpper_majorizes {d : ℝ} {p : Param} (hp : p∈Endpoint.GEV.fitDomain)
    (hlo : -1/2<p.2.2) (hhi : p.2.2≤1/2) :
    Endpoint.GEV.logDensity d p≤(seamUpper d p:EReal) := by
  by_cases hξ : p.2.2=0
  · have hw : -1/2≤p.2.2*standardized d p := by rw [hξ,zero_mul]; norm_num
    have ha : 0<supportArg d p := by unfold supportArg; rw [hξ,zero_mul,add_zero]; norm_num
    rw [seamLog_eq hp ha,seamUpper_eq hw]
  · by_cases hb : 0<supportArg d p
    · by_cases hcut : 1/2≤supportArg d p
      · have hc : -1/2≤p.2.2*standardized d p := by
          change 1/2≤1+p.2.2*standardized d p at hcut
          linarith
        rw [seamLog_eq hp hb,seamUpper_eq hc]
      · rw [finiteLog_eq hp hξ hb,seamUpper_formula hξ]
        apply EReal.coe_le_coe_iff.mpr
        have hgap := boundedGap_bounds (by norm_num : 0<(1/2:ℝ)) (supportArg d p)
        have h := shapeLog_monotone hlo.le hhi hξ
          ⟨hb,(le_of_not_ge hcut)⟩
          ⟨seamGap_pos _,hgap.2.1.trans (max_eq_left (le_of_not_ge hcut)).le⟩ hgap.2.2
        change shapeLog p.2.2 (supportArg d p)≤shapeLog p.2.2 (seamGap (supportArg d p)) at h
        unfold finiteLog shapeLog at *
        linarith
    · have hd : Endpoint.GEV.density d p=0 := by
        unfold Endpoint.GEV.density
        dsimp only
        rw [ite_eq_right hξ]
        change (if 0<supportArg d p then _ else _)=0
        rw [ite_eq_right hb]
        split
        · rename_i h
          linarith [h.1]
        · rfl
      simp [Endpoint.GEV.logDensity,hd]

end Asymptotics.GEVRegular
end
