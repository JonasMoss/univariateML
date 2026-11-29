module

public import UnivariateML.Family.D7DGamma
public import Mathlib.Probability.Moments.Variance
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

/-!
## Deviations

The positive-cell variance bound and the deviance cutoff are verified.
These estimates apply to the conditional laws through their support.
The profile score identity, analyticity of the nuisance optimum, and
the zero-cell variance bound are separate analytic requirements.
-/

@[expose] public section

open Real Set MeasureTheory ProbabilityTheory
open scoped ProbabilityTheory

namespace UnivariateML.D8DGamma

/-- The positive-cell contribution to the trace is bounded by the
square of the explicit reciprocal endpoint bound divided by four. -/
theorem positive_cell_variance {Ω : Type*} [MeasurableSpace Ω] (P : Measure Ω)
    [IsProbabilityMeasure P] (Y : Ω → ℝ) (hY : AEMeasurable Y P)
    {k u m : ℝ} (hk : 0 < k) (hu : 0 < u) (hm : m ∈ Icc u (u+1))
    (hCell : ∀ᵐ z ∂P, Y z ∈ Icc k (k+1)) :
    let B := max |1/k-1/(u+1)| |1/(k+1)-1/u|
    variance (fun z ↦ log (Y z)-Y z/m) P ≤ (B/2)^2 := by
  intro B
  let Z (y : ℝ) := log y-y/m
  have hm' : 0 < m := hu.trans_le hm.1
  have hk' : 0 < k+1 := by positivity
  have hu' : 0 < u+1 := by positivity
  have hD {x : ℝ} (hx : x ∈ Icc k (k+1)) :
      HasDerivAt Z (1/x-1/m) x := by
    have hx' := hk.trans_le hx.1
    convert (hasDerivAt_log hx'.ne').sub ((hasDerivAt_id x).div_const m) using 1
    · rfl
    · simp only [one_div]
  have hB : 0 ≤ B := (abs_nonneg _).trans (le_max_left _ _)
  have hDB (y : ℝ) (hy : y ∈ Icc k (k+1)) : ‖deriv Z y‖ ≤ B := by
    rw [(hD hy).deriv,Real.norm_eq_abs,abs_le]
    have hy0 := hk.trans_le hy.1
    have hl := one_div_le_one_div_of_le hy0 hy.2
    have hu := one_div_le_one_div_of_le hk hy.1
    have lm := one_div_le_one_div_of_le hm' hm.2
    have um := one_div_le_one_div_of_le (by assumption : 0 < u) hm.1
    have h1 : -(1/(k+1)-1/u) ≤ B := (neg_le_abs _).trans (le_max_right _ _)
    have h2 : 1/k-1/(u+1) ≤ B := (le_abs_self _).trans (le_max_left _ _)
    constructor <;> linarith only [hl,hu,lm,um,h1,h2]
  have hc : ContinuousOn Z (Icc k (k+1)) :=
    fun _ hx ↦ (hD hx).continuousAt.continuousWithinAt
  have hS : (Icc k (k+1)).Nonempty := ⟨k,le_rfl,by linarith⟩
  obtain ⟨l,hl,hmin⟩ := isCompact_Icc.exists_isMinOn hS hc
  obtain ⟨v,hv,hmax⟩ := isCompact_Icc.exists_isMaxOn hS hc
  have hZ : AEMeasurable (fun z ↦ Z (Y z)) P :=
    (measurable_log.sub (measurable_id.div_const m)).comp_aemeasurable hY
  have hw : 0 ≤ Z v-Z l := sub_nonneg.mpr (hmax hl)
  have hgap := (convex_Icc k (k+1)).norm_image_sub_le_of_norm_deriv_le
    (fun _ hx ↦ (hD hx).differentiableAt) hDB hl hv
  rw [Real.norm_eq_abs,abs_of_nonneg hw,Real.norm_eq_abs] at hgap
  have hdiff : |v-l| ≤ 1 := abs_le.mpr ⟨by linarith [hl.2,hv.1],by linarith [hl.1,hv.2]⟩
  have hbound : Z v-Z l ≤ B :=
    hgap.trans (by simpa using mul_le_mul_of_nonneg_left hdiff hB)
  refine (variance_le_sq_of_bounded (hCell.mono fun z hz ↦ ⟨hmin hz,hmax hz⟩) hZ).trans ?_
  exact pow_le_pow_left₀ (by positivity) (div_le_div_of_nonneg_right hbound (by norm_num)) _

private noncomputable def d (t : ℝ) := t-1-log t

private theorem dev_nonneg {t : ℝ} (ht : 0 < t) : 0 ≤ d t :=
  sub_nonneg.mpr (log_le_sub_one_of_pos ht)

private theorem dev_pos {t : ℝ} (ht : 0 < t) (hne : t ≠ 1) : 0 < d t :=
  sub_pos.mpr (log_lt_sub_one_of_pos ht hne)

private theorem dev_increasing : MonotoneOn d (Ici 1) := by
  have H (t : ℝ) (ht : 0 < t) : HasDerivAt d (1-t⁻¹) t :=
    ((hasDerivAt_id t).sub_const 1).sub (hasDerivAt_log ht.ne')
  apply monotoneOn_of_deriv_nonneg (convex_Ici _)
    (fun t ht ↦ (H t (zero_lt_one.trans_le ht)).continuousAt.continuousWithinAt)
    (fun t ht ↦ (H t (zero_lt_one.trans_le (interior_subset ht))).differentiableAt.differentiableWithinAt)
  intro t ht
  have h : 1 ≤ t := interior_subset ht
  rw [(H t (zero_lt_one.trans_le h)).deriv]
  exact sub_nonneg.mpr (inv_le_one_of_one_le₀ h)

private theorem dev_decreasing : AntitoneOn d (Ioc 0 1) := by
  have H (t : ℝ) (ht : 0 < t) : HasDerivAt d (1-t⁻¹) t :=
    ((hasDerivAt_id t).sub_const 1).sub (hasDerivAt_log ht.ne')
  apply antitoneOn_of_deriv_nonpos (convex_Ioc _ _)
    (fun t ht ↦ (H t ht.1).continuousAt.continuousWithinAt)
    (fun t ht ↦ (H t (interior_subset ht).1).differentiableAt.differentiableWithinAt)
  intro t ht
  have h : t ∈ Ioc (0 : ℝ) 1 := interior_subset ht
  rw [(H t h.1).deriv]
  exact sub_nonpos.mpr ((one_le_inv₀ h.1).mpr h.2)

/-- The deviance from two separated cells has a positive lower bound
uniformly over the latent mean. The weights need only be positive. -/
theorem separated_cells_deviance {b h w v : ℝ} (hb : 0 < b) (hbh : b < h)
    (hw : 0 < w) (hv : 0 < v) :
    let M := (w*b+v*h)/(w+v)
    let D := fun t : ℝ ↦ t-1-log t
    let C := w*D (b/M)+v*D (h/M)
    0 < C ∧ ∀ m > 0, ∀ x ∈ Ioc (0 : ℝ) b, ∀ y ≥ h,
      C ≤ w*D (x/m)+v*D (y/m) := by
  intro M D C
  have hh := hb.trans hbh
  have hW : 0 < w+v := add_pos hw hv
  have hl : b < M := by
    apply (lt_div_iff₀ hW).mpr
    nlinarith only [mul_pos hv (sub_pos.mpr hbh)]
  have hu : M < h := by
    apply (div_lt_iff₀ hW).mpr
    nlinarith only [mul_pos hw (sub_pos.mpr hbh)]
  have hM := hb.trans hl
  have pos : 0 < C := by
    change 0 < w*d (b/M)+v*d (h/M)
    exact add_pos (mul_pos hw (dev_pos (div_pos hb hM) (div_lt_one hM |>.mpr hl).ne))
      (mul_pos hv (dev_pos (div_pos hh hM) (one_lt_div hM |>.mpr hu).ne'))
  have opt (m : ℝ) (hm : 0 < m) : C ≤ w*d (b/m)+v*d (h/m) := by
    have hE : w*d (b/m)+v*d (h/m)-C = (w+v)*d (M/m) := by
      unfold C D d
      rw [log_div hb.ne' hm.ne',log_div hh.ne' hm.ne',
        log_div hb.ne' hM.ne',log_div hh.ne' hM.ne',log_div hM.ne' hm.ne']
      have he : w*b+v*h = M*(w+v) := (eq_div_iff hW.ne').mp rfl |>.symm
      field_simp [hm.ne',hM.ne']
      nlinarith only [congrArg (fun t : ℝ ↦ (M-m)*t) he]
    have hp := mul_nonneg hW.le (dev_nonneg (div_pos hM hm))
    linarith
  refine ⟨pos,?_⟩
  intro m hm x hx y hy
  have hy' := hh.trans_le hy
  change C ≤ w*d (x/m)+v*d (y/m)
  by_cases hmb : m < b
  · have h1 : h/b ∈ Ici (1 : ℝ) := (one_le_div hb).mpr hbh.le
    have h2 : h/b ≤ y/m := div_le_div₀ hy'.le hy hm hmb.le
    have h3 := dev_increasing h1 (h1.trans h2) h2
    have H := opt b hb
    have hb0 : d (b/b) = 0 := by simp [d,hb.ne']
    rw [hb0,mul_zero,zero_add] at H
    exact (H.trans (mul_le_mul_of_nonneg_left h3 hv.le)).trans
      (le_add_of_nonneg_left (mul_nonneg hw.le (dev_nonneg (div_pos hx.1 hm))))
  by_cases hmh : h < m
  · have h1 : b/h ∈ Ioc (0 : ℝ) 1 := ⟨div_pos hb hh,(div_le_one hh).mpr hbh.le⟩
    have h2 : x/m ≤ b/h := div_le_div₀ hb.le hx.2 hh hmh.le
    have h3 := dev_decreasing ⟨div_pos hx.1 hm,h2.trans h1.2⟩ h1 h2
    have H := opt h hh
    have hh0 : d (h/h) = 0 := by simp [d,hh.ne']
    rw [hh0,mul_zero,add_zero] at H
    exact (H.trans (mul_le_mul_of_nonneg_left h3 hw.le)).trans
      (le_add_of_nonneg_right (mul_nonneg hv.le (dev_nonneg (div_pos hy' hm))))
  · have hl' : b/m ∈ Ioc (0 : ℝ) 1 := ⟨div_pos hb hm,(div_le_one hm).mpr (le_of_not_gt hmb)⟩
    have hu' : h/m ∈ Ici (1 : ℝ) := (one_le_div hm).mpr (le_of_not_gt hmh)
    have hp := div_le_div_of_nonneg_right hx.2 hm.le
    have hq := div_le_div_of_nonneg_right hy hm.le
    exact (opt m hm).trans (add_le_add (mul_le_mul_of_nonneg_left
      (dev_decreasing ⟨div_pos hx.1 hm,hp.trans hl'.2⟩ hl' hp) hw.le)
      (mul_le_mul_of_nonneg_left (dev_increasing hu' (hu'.trans hq) hq) hv.le))

end UnivariateML.D8DGamma
end
