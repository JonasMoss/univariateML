module

public import Asymptotics.Families.FrechetScore
public import Asymptotics.Families.FrechetGeometry
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# A smooth extension for Fréchet likelihoods

## Deviations

The local smoothness and equality arguments need only positive shape.
Global domination by this extension is used only on the fitted domain
with shape at least one.
-/

public section

open Set Filter Topology

namespace Asymptotics.Frechet

/-- The real power with exponent 5/2 vanishes on the negative half-axis. -/
theorem halfPower_neg {t : ℝ} (ht : t < 0) : t ^ (5/2 : ℝ) = 0 := by
  rw [Real.rpow_def_of_neg ht, show (5/2 : ℝ)*Real.pi = Real.pi/2 + (1:ℤ)*(2*Real.pi) by push_cast; ring,
    Real.cos_add_int_mul_two_pi, Real.cos_pi_div_two, mul_zero]

theorem halfPower_nonneg (t : ℝ) : 0 ≤ t ^ (5/2 : ℝ) := by
  by_cases ht : 0 ≤ t
  · exact Real.rpow_nonneg ht _
  · rw [halfPower_neg (lt_of_not_ge ht)]

/-- Smooth floor agreeing with the gap above the cutoff. -/
@[expose] noncomputable def smoothGap (h y : ℝ) : ℝ :=
  y + h * (1-y/h) ^ (5/2 : ℝ)

theorem smoothGap_contDiff (h : ℝ) : ContDiff ℝ 2 (smoothGap h) := by
  unfold smoothGap
  apply contDiff_id.add
  apply contDiff_const.mul
  exact (Real.contDiff_rpow_const_of_le (n:=2) (p:=5/2) (by norm_num)).comp
    (contDiff_const.sub (contDiff_id.div_const h))

theorem smoothGap_ge {h : ℝ} (hh : 0 < h) (y : ℝ) : y ≤ smoothGap h y := by
  unfold smoothGap
  linarith [mul_nonneg hh.le (halfPower_nonneg (1-y/h))]

theorem smoothGap_eq {h y : ℝ} (hh : 0 < h) (hy : h ≤ y) : smoothGap h y = y := by
  rcases eq_or_lt_of_le hy with rfl | hy
  · simp [smoothGap,hh.ne',Real.zero_rpow (by norm_num : (5/2:ℝ) ≠ 0)]
  · have ht : 1-y/h < 0 := by rw [sub_neg,lt_div_iff₀ hh]; linarith
    simp [smoothGap,halfPower_neg ht]

theorem smoothGap_pos {h : ℝ} (hh : 0 < h) (y : ℝ) : 0 < smoothGap h y := by
  by_cases hy : 0 < y
  · exact hy.trans_le (smoothGap_ge hh y)
  · have ht : 1 ≤ 1-y/h := by
      have := div_nonpos_of_nonpos_of_nonneg (le_of_not_gt hy) hh.le
      linarith
    have he : 1-y/h ≤ (1-y/h) ^ (5/2:ℝ) := by
      conv_lhs => rw [← Real.rpow_one (1-y/h)]
      exact Real.rpow_le_rpow_of_exponent_le ht (by norm_num)
    have hm := mul_le_mul_of_nonneg_left he hh.le
    have hid : h*(1-y/h) = h-y := by field_simp
    rw [hid] at hm
    unfold smoothGap
    linarith

theorem smoothGap_le_cutoff {h y : ℝ} (hh : 0 < h) (hy : 0 ≤ y) (hhy : y ≤ h) :
    smoothGap h y ≤ h := by
  have ht : 0 ≤ 1-y/h := by rw [sub_nonneg,div_le_iff₀ hh]; linarith
  have ht' : 1-y/h ≤ 1 := by linarith [div_nonneg hy hh.le]
  have he := Real.rpow_le_self_of_le_one ht ht' (by norm_num : (1:ℝ) ≤ 5/2)
  have hm := mul_le_mul_of_nonneg_left he hh.le
  have hid : h*(1-y/h) = h-y := by field_simp
  rw [hid] at hm
  unfold smoothGap
  linarith

/-- The extension never approaches zero faster than its cutoff. -/
theorem smoothGap_lower {h : ℝ} (hh : 0 < h) (y : ℝ) : h/8 ≤ smoothGap h y := by
  by_cases hy : h/8 ≤ y
  · exact hy.trans (smoothGap_ge hh y)
  by_cases hz : y ≤ 0
  · have ht : 1 ≤ 1-y/h := by linarith [div_nonpos_of_nonpos_of_nonneg hz hh.le]
    have he : 1-y/h ≤ (1-y/h) ^ (5/2:ℝ) := by
      conv_lhs => rw [← Real.rpow_one (1-y/h)]
      exact Real.rpow_le_rpow_of_exponent_le ht (by norm_num)
    have hm := mul_le_mul_of_nonneg_left he hh.le
    have hid : h*(1-y/h) = h-y := by field_simp
    rw [hid] at hm
    unfold smoothGap
    linarith
  · have ht : (1/2:ℝ) ≤ 1-y/h := by
      have hyy : y/h ≤ 1/8 := by rw [div_le_iff₀ hh]; linarith
      linarith
    have he : (1/8:ℝ) ≤ (1-y/h) ^ (5/2:ℝ) := by
      calc
        (1/8:ℝ) = (1/2:ℝ) ^ (3:ℝ) := by rw [show (3:ℝ) = (3:ℕ) by norm_num,Real.rpow_natCast]; norm_num
        _ ≤ (1/2:ℝ) ^ (5/2:ℝ) :=
          Real.rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num) (by norm_num)
        _ ≤ _ := Real.rpow_le_rpow (by norm_num) ht (by norm_num)
    have hm := mul_le_mul_of_nonneg_left he hh.le
    unfold smoothGap
    linarith

/-- With shape at least one the log density is increasing below half scale. -/
theorem logDensity_monotone_small_gap {k s : ℝ} (hk : 1 ≤ k) (hs : 0 < s) :
    MonotoneOn (UnivariateML.Frechet.logDensity k s) (Ioc 0 (s/2)) := by
  have deriv_at (y : ℝ) (hy : 0 < y) : HasDerivAt (UnivariateML.Frechet.logDensity k s)
      ((k*(y/s)^(-k)-(1+k))/y) y := by
    have hh := hasDerivAt_threshold (k:=k) (s:=s) (μ:=0) (x:=y) (by linarith) hs hy
    have hh' : HasDerivAt (fun m ↦ UnivariateML.Frechet.logDensity k s (y-m))
        ((1+k-k*(y/s)^(-k))/y) (y - id y) := by simpa using hh
    have hd := hh'.comp y ((hasDerivAt_id y).const_sub y)
    convert hd using 1
    · funext z
      simp
    · simp
      ring
  apply monotoneOn_of_deriv_nonneg (convex_Ioc _ _)
  · intro y hy
    exact (deriv_at y hy.1).continuousAt.continuousWithinAt
  · intro y hy
    have hyy : y ∈ Ioc 0 (s/2) := interior_subset hy
    exact (deriv_at y hyy.1).differentiableAt.differentiableWithinAt
  · intro y hy
    have hyy : y ∈ Ioc 0 (s/2) := interior_subset hy
    have hd' := deriv_at y hyy.1
    rw [hd'.deriv]
    have hb : 0 < y/s := div_pos hyy.1 hs
    have hc : y/s ≤ 1/2 := by rw [div_le_iff₀ hs]; linarith [hyy.2]
    have he : 2 ≤ (y/s)^(-k) := by
      have h1 := Real.rpow_le_rpow_of_nonpos hb hc (by linarith : -k ≤ 0)
      have h2 := Real.rpow_le_rpow_of_exponent_ge (by norm_num : 0 < (1/2:ℝ))
        (by norm_num : (1/2:ℝ) ≤ 1) (by linarith : -k ≤ -1)
      rw [Real.rpow_neg_one] at h2
      norm_num at h2
      exact h2.trans h1
    apply div_nonneg _ hyy.1.le
    nlinarith

/-- Pointwise upper comparison on all feasible gaps, independent of how close
the competitor is to the moving endpoint. -/
theorem logDensity_le_majorant {k s h y : ℝ} (hk : 1 ≤ k) (hs : 0 < s)
    (hh : 0 < h) (hcut : h ≤ s/2) (hy : 0 < y) :
    UnivariateML.Frechet.logDensity k s y ≤
      UnivariateML.Frechet.logDensity k s (smoothGap h y) := by
  by_cases hhy : h ≤ y
  · rw [smoothGap_eq hh hhy]
  · exact logDensity_monotone_small_gap hk hs
      ⟨hy,(le_of_not_ge hhy).trans hcut⟩
      ⟨smoothGap_pos hh y,(smoothGap_le_cutoff hh hy.le (le_of_not_ge hhy)).trans hcut⟩
      (smoothGap_ge hh y)

/-- The observation-dependent cutoff is strictly below the true gap and
below half the scale throughout a fixed scale neighborhood. -/
@[expose] noncomputable def cutoff (truth : Param) (x : ℝ) : ℝ :=
  min ((x-truth.2.1)/2) (truth.2.2/4)

@[expose] noncomputable def upperLog (truth : Param) (x : ℝ) (p : Param) : ℝ :=
  UnivariateML.Frechet.logDensity p.1 p.2.2 (smoothGap (cutoff truth x) (x-p.2.1))

theorem law_probability_pos {p : Param} (hp : p ∈ positiveDomain) :
    MeasureTheory.IsProbabilityMeasure (law p) := by
  apply (MeasureTheory.Measure.isProbabilityMeasure_map_iff
    (measurable_standardize p.1 p.2.1 p.2.2).aemeasurable).mp
  change MeasureTheory.IsProbabilityMeasure
    ((reportedLaw p.1 p.2.1 p.2.2).map (standardize p.1 p.2.1 p.2.2))
  rw [standardize_map_reportedLaw hp.1 hp.2]
  exact standardLaw_probability

theorem cutoff_pos {truth : Param} (ht : truth ∈ positiveDomain) {x : ℝ}
    (hx : truth.2.1 < x) : 0 < cutoff truth x := by
  exact lt_min (by linarith) (by have := ht.2; positivity)

theorem upperLog_eq_near_truth {truth : Param} (ht : truth ∈ positiveDomain) {x : ℝ}
    (hx : truth.2.1 < x) :
    upperLog truth x =ᶠ[𝓝 truth] (fun p ↦
      UnivariateML.Frechet.logDensity p.1 p.2.2 (x-p.2.1)) := by
  have hc : cutoff truth x < x-truth.2.1 := by
    have := min_le_left ((x-truth.2.1)/2) (truth.2.2/4)
    unfold cutoff
    linarith
  have hh : Continuous (fun p : Param ↦ x-p.2.1) := by fun_prop
  filter_upwards [hh.continuousAt.eventually (eventually_gt_nhds hc)] with p hp
  unfold upperLog
  rw [smoothGap_eq (cutoff_pos ht hx) hp.le]

theorem upperLog_contDiffAt {truth : Param} (ht : truth ∈ positiveDomain) {x : ℝ}
    (hx : truth.2.1 < x) {p : Param} (hk : 0 < p.1) (hs : 0 < p.2.2) :
    ContDiffAt ℝ 2 (upperLog truth x) p := by
  have hg : ContDiff ℝ 2 (fun q : Param ↦ smoothGap (cutoff truth x) (x-q.2.1)) :=
    (smoothGap_contDiff _).comp (by fun_prop)
  have hb : ContDiffAt ℝ 2 (fun q : Param ↦
      smoothGap (cutoff truth x) (x-q.2.1)/q.2.2) p :=
    hg.contDiffAt.div (by fun_prop) hs.ne'
  have hbp : 0 < smoothGap (cutoff truth x) (x-p.2.1)/p.2.2 :=
    div_pos (smoothGap_pos (cutoff_pos ht hx) _) hs
  have hl := hb.log hbp.ne'
  unfold upperLog UnivariateML.Frechet.logDensity
  exact (((contDiffAt_fst.log hk.ne').sub (contDiffAt_snd.snd.log hs.ne')).sub
    ((contDiffAt_const.add contDiffAt_fst).mul hl)).sub
      (hb.rpow contDiffAt_fst.neg hbp.ne')

theorem feasible_log_le_upperLog {truth p : Param} (ht : truth ∈ fitDomain)
    (hp : p ∈ fitDomain) {x : ℝ} (hx : truth.2.1 < x)
    (hfeas : p.2.1 < x) (hs : truth.2.2/2 ≤ p.2.2) :
    UnivariateML.Frechet.logDensity p.1 p.2.2 (x-p.2.1) ≤ upperLog truth x p := by
  apply logDensity_le_majorant hp.1 hp.2 (cutoff_pos (fitDomain_positive ht) hx) _
    (sub_pos.mpr hfeas)
  have := min_le_right ((x-truth.2.1)/2) (truth.2.2/4)
  unfold cutoff
  linarith

end Asymptotics.Frechet

end
