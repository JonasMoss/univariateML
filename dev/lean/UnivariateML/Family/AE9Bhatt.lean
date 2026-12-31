module

public import UnivariateML.Family.AE4Bhatt
public import UnivariateML.Family.SkewLSBhatt
public import UnivariateML.Family.RBBhatt
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE6Compete
public import UnivariateML.Generic.AE4Gaussian
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.Analytic.IsolatedZeros

set_option linter.style.header false

/-!
# Fixed-center and fixed-scale Bhattacharjee likelihood

## Deviations

The score identifies the physical parameters across the included normal
seam. The chart uses negative auxiliary widths for that seam and positive
coordinates for positive widths. The uniform comparison varies the range
or covering radius on its active sample coordinates.

The signed analytic stationary-width inventory remains open. The exact crossing
samples are in `CX2BhattThreshold.held_mu` and `CX2BhattThreshold.held_sigma`,
and the fixed-scale second-moment normal rule is
`CX2BhattThreshold.held_sigma_normal_iff`.
-/

@[expose] public section

namespace UnivariateML.AE9Bhatt

open Set Filter MeasureTheory Real UnivariateML.SkewLSGaussian
open scoped Topology

noncomputable section

private def dens (a r s : ℝ) :=
  if a = 0 then φ (r / s) / s else
    (Φ ((r + a) / s) - Φ ((r - a) / s)) / (2 * a)

private theorem dens_pos {a r s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) :
    0 < dens a r s := by
  rcases ha.eq_or_lt with h | h
  · subst a
    simpa [dens] using div_pos (phi_pos (r / s)) hs
  · simp only [dens, h.ne', ite_false]
    exact div_pos (sub_pos.mpr (cdf_strictMono
      ((div_lt_div_iff_of_pos_right hs).mpr (by linarith)))) (by positivity)

private theorem mass_eq (r : ℝ) {a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) :
    AE4Bhatt.mass r s a / (2 * s) = dens a r s := by
  rcases ha.eq_or_lt with h | ha
  · subst a
    simp [AE4Bhatt.mass, dens, intervalIntegral.integral_const, smul_eq_mul]
    ring
  · let W (v : ℝ) := φ ((r - v) / s) + φ ((r + v) / s)
    have hφ : Continuous φ := continuous_iff_continuousAt.mpr
      (fun t ↦ (phi_hasDerivAt t).continuousAt)
    have hc : Continuous W := by unfold W; fun_prop
    have hd (v : ℝ) :
        HasDerivAt (fun y ↦ Φ ((r + y) / s) - Φ ((r - y) / s)) (W v / s) v := by
      have hp := (cdf_hasDerivAt ((r + v) / s)).comp v
        (((hasDerivAt_id v).const_add r).div_const s)
      have hm := (cdf_hasDerivAt ((r - v) / s)).comp v
        (((hasDerivAt_id v).const_sub r).div_const s)
      convert hp.sub hm using 1
      · rfl
      · unfold W
        ring
    have he := intervalIntegral.integral_eq_sub_of_hasDerivAt (fun v _ ↦ hd v)
      ((hc.div_const s).intervalIntegrable 0 a)
    rw [intervalIntegral.integral_div] at he
    simp only [add_zero, sub_zero, sub_self] at he
    have hscale := intervalIntegral.smul_integral_comp_mul_left W (a := (0 : ℝ)) (b := 1) a
    change a * AE4Bhatt.mass r s a = _ at hscale
    rw [mul_zero, mul_one] at hscale
    rw [← hscale] at he
    rw [dens, ite_eq_right ha.ne', ← he]
    field_simp

private def physicalScore (m s a x : ℝ) : ℝ :=
  if a = 0 then -(x - m) / s ^ 2 else AE4Bhatt.spatialScore (x - m) s a

private theorem score_analytic (m : ℝ) {s a : ℝ} (hs : 0 < s) (ha : 0 ≤ a) :
    AnalyticOnNhd ℝ (physicalScore m s a) univ := by
  intro x _
  by_cases hz : a = 0
  · subst a
    rw [show physicalScore m s 0 = fun t : ℝ ↦ -(t - m) / s ^ 2 from
      funext fun t ↦ by simp [physicalScore]]
    fun_prop
  · have hp : 0 < a := lt_of_le_of_ne ha (Ne.symm hz)
    let l (t : ℝ) := (t - m - a) / s
    let u (t : ℝ) := (t - m + a) / s
    have hl : AnalyticAt ℝ l x := by unfold l; fun_prop
    have hu : AnalyticAt ℝ u x := by unfold u; fun_prop
    have good : 0 < Φ (u x) - Φ (l x) :=
      sub_pos.mpr (cdf_strictMono ((div_lt_div_iff_of_pos_right hs).mpr (by linarith)))
    have hnum := ((AE4Gaussian.analyticAt_phi _).comp hu).sub
      ((AE4Gaussian.analyticAt_phi _).comp hl)
    have hden := (analyticAt_const (v := s)).mul (((AE4Gaussian.analyticAt_Phi _).comp hu).sub
      ((AE4Gaussian.analyticAt_Phi _).comp hl))
    rw [show physicalScore m s a = fun t ↦ AE4Bhatt.spatialScore (t-m) s a from
      funext fun _ ↦ by simp [physicalScore, hz]]
    exact hnum.div hden (mul_pos hs good).ne'

private theorem score_centre_iff (m x : ℝ) {s a : ℝ} (hs : 0 < s) (ha : 0 ≤ a) :
    physicalScore m s a x = 0 ↔ x = m := by
  by_cases hz : a = 0
  · simp [physicalScore, hz, hs.ne', sub_eq_zero, eq_comm]
  · have hp : 0 < a := lt_of_le_of_ne ha (Ne.symm hz)
    have hD : 0 < s * (Φ ((x-m+a)/s) - Φ ((x-m-a)/s)) :=
      mul_pos hs (sub_pos.mpr (cdf_strictMono ((div_lt_div_iff_of_pos_right hs).mpr (by linarith))))
    simp only [physicalScore, hz, ite_false, AE4Bhatt.spatialScore, div_eq_zero_iff,
      hD.ne', or_false, sub_eq_zero]
    rw [phi_formula, phi_formula]
    constructor
    · intro he
      have hc : (1 : ℝ) / sqrt (2 * π) ≠ 0 := by positivity
      have E := exp_injective (mul_left_cancel₀ hc he)
      have hh : (x-m+a)^2 = (x-m-a)^2 := by
        rw [div_pow, div_pow] at E
        have := (div_left_inj₀ (sq_pos_of_pos hs).ne').mp (show
          ((x-m+a)^2 / s^2) = ((x-m-a)^2 / s^2) by linarith)
        exact this
      have hprod : (x-m) * a = 0 := by nlinarith
      exact sub_eq_zero.mp ((mul_eq_zero.mp hprod).resolve_right hp.ne')
    · rintro rfl
      rw [sub_self, zero_add, zero_sub, neg_div, neg_sq]

private theorem score_linear_bounds {d s a : ℝ} (hd : 0 < d) (hs : 0 < s) (ha : 0 < a) :
    -d / s ^ 2 < AE4Bhatt.spatialScore d s a ∧
      AE4Bhatt.spatialScore d s a ≤ (a-d) / s ^ 2 := by
  let V (v : ℝ) := v * (φ ((d-v)/s) - φ ((d+v)/s))
  let W (v : ℝ) := φ ((d-v)/s) + φ ((d+v)/s)
  have hφ : Continuous φ := continuous_iff_continuousAt.mpr
    (fun t ↦ (phi_hasDerivAt t).continuousAt)
  have hV : Continuous V := by unfold V; fun_prop
  have hW : Continuous W := by unfold W; fun_prop
  have vpos (v : ℝ) (hv : 0 < v) : 0 < V v := by
    unfold V
    rw [phi_formula, phi_formula]
    apply mul_pos hv (sub_pos.mpr (mul_lt_mul_of_pos_left _ (by positivity)))
    apply exp_lt_exp.mpr
    have E : ((d-v)/s)^2 < ((d+v)/s)^2 := by
      rw [div_pow, div_pow, div_lt_div_iff_of_pos_right (sq_pos_of_pos hs)]
      nlinarith [mul_pos hd hv]
    linarith
  have I : 0 < ∫ v in 0..a, V v :=
    intervalIntegral.integral_pos ha hV.continuousOn (fun _ hv ↦ (vpos _ hv.1).le)
      ⟨a, ⟨ha.le,le_rfl⟩, vpos a ha⟩
  have hp (v : ℝ) : HasDerivAt (fun t ↦ (d+t)/s) (1/s) v :=
    ((hasDerivAt_id v).const_add d).div_const s
  have hm (v : ℝ) : HasDerivAt (fun t ↦ (d-t)/s) (-1/s) v :=
    ((hasDerivAt_id v).const_sub d).div_const s
  have hmass (v : ℝ) :
      HasDerivAt (fun t ↦ Φ ((d+t)/s) - Φ ((d-t)/s)) (W v / s) v := by
    convert ((cdf_hasDerivAt _).comp v (hp v)).sub ((cdf_hasDerivAt _).comp v (hm v)) using 1
    · rfl
    · unfold W
      ring
  have hpdf (v : ℝ) : HasDerivAt (fun t ↦ φ ((d+t)/s) - φ ((d-t)/s))
      ((V v - d * W v) / s ^ 2) v := by
    convert ((phi_hasDerivAt _).comp v (hp v)).sub ((phi_hasDerivAt _).comp v (hm v)) using 1
    · rfl
    · unfold V W
      ring
  have M := intervalIntegral.integral_eq_sub_of_hasDerivAt (fun v _ ↦ hmass v)
    ((hW.div_const s).intervalIntegrable 0 a)
  have D := intervalIntegral.integral_eq_sub_of_hasDerivAt (fun v _ ↦ hpdf v)
    (((hV.sub (hW.const_mul d)).div_const (s ^ 2)).intervalIntegrable 0 a)
  simp only [add_zero, sub_zero, sub_self] at M D
  rw [intervalIntegral.integral_div] at M
  rw [intervalIntegral.integral_div, intervalIntegral.integral_sub
    (hV.intervalIntegrable 0 a) ((hW.const_mul d).intervalIntegrable 0 a),
    intervalIntegral.integral_const_mul] at D
  have J : 0 < ∫ v in 0..a, W v :=
    intervalIntegral.integral_pos ha hW.continuousOn
      (fun v _ ↦ (add_pos (phi_pos _) (phi_pos _)).le)
      ⟨a, ⟨ha.le,le_rfl⟩,add_pos (phi_pos _) (phi_pos _)⟩
  unfold AE4Bhatt.spatialScore
  rw [← D, ← M]
  have E : s * ((∫ v in 0..a, W v) / s) = ∫ v in 0..a, W v := by
    field_simp
  rw [E]
  have H : ((∫ v in 0..a, V v) - d * (∫ v in 0..a, W v)) / s ^ 2 /
      (∫ v in 0..a, W v) = -d / s ^ 2 + (∫ v in 0..a, V v) / (s ^ 2 * (∫ v in 0..a, W v)) := by
    field_simp [hs.ne',J.ne'] ; ring
  rw [H]
  refine ⟨lt_add_of_pos_right _ (div_pos I (mul_pos (sq_pos_of_pos hs) J)), ?_⟩
  have bound : (∫ v in 0..a, V v) ≤ a * (∫ v in 0..a, W v) := by
    rw [← intervalIntegral.integral_const_mul]
    apply intervalIntegral.integral_mono_on ha.le (hV.intervalIntegrable _ _)
      ((hW.const_mul a).intervalIntegrable _ _)
    intro v hv
    change v * (φ ((d-v)/s) - φ ((d+v)/s)) ≤ a * (φ ((d-v)/s) + φ ((d+v)/s))
    calc
      _ ≤ v * (φ ((d-v)/s) + φ ((d+v)/s)) :=
        mul_le_mul_of_nonneg_left (by linarith [phi_pos ((d+v)/s)]) hv.1
      _ ≤ _ := mul_le_mul_of_nonneg_right hv.2 (add_pos (phi_pos _) (phi_pos _)).le
  have he := div_le_div_of_nonneg_right bound (mul_pos (sq_pos_of_pos hs) J).le
  rw [show a * (∫ v in 0..a, W v) / (s ^ 2 * (∫ v in 0..a, W v)) = a / s ^ 2 by
    field_simp [hs.ne',J.ne']] at he
  rw [sub_div, neg_div]
  linarith

private theorem linear_bounds {m s a x : ℝ} (hx : m < x) (hs : 0 < s) (ha : 0 ≤ a) :
    -(x-m) / s ^ 2 ≤ physicalScore m s a x ∧
      physicalScore m s a x ≤ (a-(x-m)) / s ^ 2 := by
  rcases ha.eq_or_lt with h | h
  · subst a
    simp [physicalScore, zero_sub]
  · obtain ⟨hl,hu⟩ := score_linear_bounds (sub_pos.mpr hx) hs h
    simpa only [physicalScore, h.ne', ite_false] using And.intro hl.le hu



/-- Equality of the spatial score on an open real interval identifies
the Gaussian scale, center and width, including the normal seam. -/
private theorem identifiable_score_germs {s t a b m u : ℝ} (hs : 0 < s) (ht : 0 < t)
    (ha : 0 ≤ a) (hb : 0 ≤ b) {lo hi : ℝ} (hseg : lo < hi)
    (he : ∀ x ∈ Ioo lo hi,
      (if a = 0 then -(x - m) / s ^ 2 else AE4Bhatt.spatialScore (x - m) s a) =
      (if b = 0 then -(x - u) / t ^ 2 else AE4Bhatt.spatialScore (x - u) t b)) :
    m = u ∧ s = t ∧ a = b := by
  have he' : ∀ x, physicalScore m s a x = physicalScore u t b x := by
    have han := (score_analytic m hs ha).sub (score_analytic u ht hb)
    have hmid : (lo+hi)/2 ∈ Ioo lo hi := ⟨by linarith, by linarith⟩
    have hz : (fun x ↦ physicalScore m s a x - physicalScore u t b x) =ᶠ[𝓝 ((lo+hi)/2)] 0 := by
      filter_upwards [IsOpen.mem_nhds isOpen_Ioo hmid] with x hx
      exact sub_eq_zero.mpr (he x hx)
    have E := han.eqOn_zero_of_preconnected_of_eventuallyEq_zero
      isPreconnected_univ (mem_univ _) hz
    exact fun x ↦ sub_eq_zero.mp (E (mem_univ x))
  have hc : m = u := (score_centre_iff u m ht hb).mp
    ((he' m).symm.trans ((score_centre_iff m m hs ha).mpr rfl))
  subst u
  have hst : s = t := by
    rcases lt_trichotomy s t with h | h | h
    · have D : 0 < (s^2)⁻¹ - (t^2)⁻¹ := sub_pos.mpr
        ((inv_lt_inv₀ (sq_pos_of_pos ht) (sq_pos_of_pos hs)).mpr (by nlinarith))
      let d := (a / s^2 + 1) / ((s^2)⁻¹ - (t^2)⁻¹)
      have hd : 0 < d := div_pos (by positivity) D
      have xh : m < m + d := lt_add_of_pos_right _ hd
      have P := (linear_bounds xh ht hb).1.trans ((he' (m+d)).symm.le.trans (linear_bounds xh hs ha).2)
      rw [add_sub_cancel_left] at P
      have E : d * ((s^2)⁻¹ - (t^2)⁻¹) = a / s^2 + 1 :=
        div_mul_cancel₀ _ D.ne'
      simp only [div_eq_mul_inv] at P E
      linarith [show (a-d) * (s^2)⁻¹ = a * (s^2)⁻¹ - d * (s^2)⁻¹ by ring,
        show d * ((s^2)⁻¹ - (t^2)⁻¹) = d * (s^2)⁻¹ - d * (t^2)⁻¹ by ring]
    · exact h
    · have D : 0 < (t^2)⁻¹ - (s^2)⁻¹ := sub_pos.mpr
        ((inv_lt_inv₀ (sq_pos_of_pos hs) (sq_pos_of_pos ht)).mpr (by nlinarith))
      let d := (b / t^2 + 1) / ((t^2)⁻¹ - (s^2)⁻¹)
      have hd : 0 < d := div_pos (by positivity) D
      have xh : m < m + d := lt_add_of_pos_right _ hd
      have P := (linear_bounds xh hs ha).1.trans ((he' (m+d)).le.trans (linear_bounds xh ht hb).2)
      rw [add_sub_cancel_left] at P
      have E : d * ((t^2)⁻¹ - (s^2)⁻¹) = b / t^2 + 1 :=
        div_mul_cancel₀ _ D.ne'
      simp only [div_eq_mul_inv] at P E
      linarith [show (b-d) * (t^2)⁻¹ = b * (t^2)⁻¹ - d * (t^2)⁻¹ by ring,
        show d * ((t^2)⁻¹ - (s^2)⁻¹) = d * (t^2)⁻¹ - d * (s^2)⁻¹ by ring]
  subst t
  refine ⟨rfl, rfl, ?_⟩
  have H := he' (m+1)
  rw [physicalScore, physicalScore, show m+1-m = 1 by ring] at H
  rcases ha.eq_or_lt with ha | ha <;> rcases hb.eq_or_lt with hb | hb
  · exact ha.symm.trans hb
  · simp only [← ha, ite_true, hb.ne', ite_false] at H
    exact (((score_linear_bounds zero_lt_one hs hb).1).ne H).elim
  · simp only [← hb, ite_true, ha.ne', ite_false] at H
    exact (((score_linear_bounds zero_lt_one hs ha).1).ne H.symm).elim
  · simp only [ha.ne', hb.ne', ite_false] at H
    exact (AE4Bhatt.spatialScore_strictMono zero_lt_one hs).injOn ha hb H

private theorem fixed_score_inj {m s a b x : ℝ} (hs : 0 < s)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hx : x ≠ m)
    (he : physicalScore m s a x = physicalScore m s b x) : a = b := by
  have pos (x : ℝ) (hx : m < x)
      (he : physicalScore m s a x = physicalScore m s b x) : a = b := by
    have d : 0 < x-m := sub_pos.mpr hx
    rcases ha.eq_or_lt with ha | ha <;> rcases hb.eq_or_lt with hb | hb
    · exact ha.symm.trans hb
    · simp only [physicalScore, ← ha, ite_true, hb.ne', ite_false] at he
      exact ((score_linear_bounds d hs hb).1.ne he).elim
    · simp only [physicalScore, ← hb, ite_true, ha.ne', ite_false] at he
      exact ((score_linear_bounds d hs ha).1.ne he.symm).elim
    · simp only [physicalScore, ha.ne', hb.ne', ite_false] at he
      exact (AE4Bhatt.spatialScore_strictMono d hs).injOn ha hb he
  rcases lt_or_gt_of_ne hx with hx | hx
  · have reflect (a : ℝ) :
        physicalScore m s a (m + (m-x)) = -physicalScore m s a x := by
      unfold physicalScore
      split
      · ring
      · unfold AE4Bhatt.spatialScore
        rw [show m + (m-x) - m + a = -(x-m-a) by ring,
          show m + (m-x) - m - a = -(x-m+a) by ring, neg_div, neg_div,
          cdf_reflect, cdf_reflect,
          show ∀ u v : ℝ, 1-u-(1-v) = v-u from fun u v ↦ by ring]
        simp only [show ∀ t, φ (-t) = φ t from fun t ↦ by simp [phi_formula]]
        rw [← neg_sub, neg_div]
    apply pos (m + (m-x)) (by linarith)
    rw [reflect, reflect, he]
  · exact pos x hx he

private theorem product_eq {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (m : ℝ) {a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) :
    SkewLSBhatt.likelihood (AE5Lomax.expanded w x) a m s =
      exp (AE4Bhatt.logLik w m s a x) := by
  change (∏ j, dens a (AE5Lomax.expanded w x j - m) s) = _
  symm
  rw [← exp_log (Finset.prod_pos (fun _ _ ↦ dens_pos ha hs))]
  congr 1
  rw [Real.log_prod (fun _ _ ↦ (dens_pos ha hs).ne'),
    AE6Counts.sum_expanded w x (fun t ↦ log (dens a (t - m) s))]
  simp only [AE4Bhatt.logLik, mass_eq _ ha hs]

private theorem log_dens_derivative (m : ℝ) {s a : ℝ} (hs : 0 < s) (ha : 0 ≤ a) (x : ℝ) :
    HasDerivAt (fun t ↦ log (dens a (t-m) s)) (physicalScore m s a x) x := by
  by_cases hz : a = 0
  · subst a
    have E : (fun t ↦ log (dens 0 (t-m) s)) =
        fun t ↦ log (1 / sqrt (2 * π)) - log s - ((t-m)/s)^2/2 := by
      funext t
      simp only [dens, ite_true]
      rw [log_div (phi_pos _).ne' hs.ne', phi_formula,
        log_mul (by positivity) (exp_pos _).ne', log_exp]
      ring
    rw [E]
    change HasDerivAt _ (physicalScore m s 0 x) x
    simp only [physicalScore, ite_true]
    have h : HasDerivAt (fun t ↦ (t-m)/s) (1/s) x :=
      ((hasDerivAt_id x).sub_const m).div_const s
    convert (h.pow 2 |>.div_const 2 |>.const_sub (log (1/sqrt (2*π)) - log s)) using 1
    simp only [Nat.reduceSub, pow_one, Nat.cast_ofNat]
    ring
  · have hp : 0 < a := lt_of_le_of_ne ha (Ne.symm hz)
    let l (t : ℝ) := (t-m-a)/s
    let u (t : ℝ) := (t-m+a)/s
    have hl : HasDerivAt l (1/s) x :=
      (((hasDerivAt_id x).sub_const m).sub_const a).div_const s
    have hu : HasDerivAt u (1/s) x :=
      (((hasDerivAt_id x).sub_const m).add_const a).div_const s
    have hm := ((cdf_hasDerivAt (u x)).comp x hu).sub
      ((cdf_hasDerivAt (l x)).comp x hl)
    have H : 0 < Φ (u x) - Φ (l x) :=
      sub_pos.mpr (cdf_strictMono ((div_lt_div_iff_of_pos_right hs).mpr (by linarith)))
    have hd : HasDerivAt (fun t ↦ log ((Φ (u t) - Φ (l t))/(2*a)))
        ((φ (u x)*(1/s) - φ (l x)*(1/s))/(2*a) /
          ((Φ (u x) - Φ (l x))/(2*a))) x :=
      (hm.div_const (2*a)).log (div_pos H (mul_pos two_pos hp)).ne'
    simp only [dens, physicalScore, hz, ite_false, AE4Bhatt.spatialScore]
    convert hd using 1
    change (φ (u x) - φ (l x)) / (s * (Φ (u x) - Φ (l x))) = _
    field_simp [hs.ne', hp.ne', H.ne']

private def chartDomain {d : ℕ} (ξ s : (Fin d → ℝ) → ℝ) : Set ((Fin d → ℝ) × ℝ) :=
  {z | 0 < s z.1 ∧ ξ z.1 ≠ 0}

private def chartKernel {d : ℕ} (ξ m s : (Fin d → ℝ) → ℝ) (z : (Fin d → ℝ) × ℝ) :=
  log (dens (max (ξ z.1) 0) (z.2 - m z.1) (s z.1))

private theorem chart_analytic {d : ℕ} (ξ m s : (Fin d → ℝ) → ℝ)
    (hξ : AnalyticOnNhd ℝ ξ univ) (hm : AnalyticOnNhd ℝ m univ)
    (hs : AnalyticOnNhd ℝ s univ) :
    AnalyticOnNhd ℝ (chartKernel ξ m s) (chartDomain ξ s) := by
  intro z hz
  have hξ' := (hξ z.1 trivial).comp (x := z) analyticAt_fst
  have hm' := (hm z.1 trivial).comp (x := z) analyticAt_fst
  have hs' := (hs z.1 trivial).comp (x := z) analyticAt_fst
  have hsc : 0 < s z.1 := hz.1
  have hd : AnalyticAt ℝ (fun y : (Fin d → ℝ) × ℝ ↦ y.2 - m y.1) z :=
    analyticAt_snd.sub hm'
  rcases lt_or_gt_of_ne hz.2 with hn | hp
  · let g (y : (Fin d → ℝ) × ℝ) := (y.2 - m y.1) / s y.1
    have hg : AnalyticAt ℝ g z := hd.div hs' hsc.ne'
    have hφ : AnalyticAt ℝ (fun y ↦ φ (g y)) z :=
      (AE4Gaussian.analyticAt_phi (g z)).comp (f := g) (x := z) hg
    let f (y : (Fin d → ℝ) × ℝ) := φ (g y) / s y.1
    have hf : AnalyticAt ℝ f z := hφ.div hs' hsc.ne'
    have hl : AnalyticAt ℝ (fun y ↦ log (f y)) z :=
      (analyticAt_log (div_pos (phi_pos (g z)) hsc)).comp (f := f) (x := z) hf
    refine hl.congr ?_
    filter_upwards [hξ'.continuousAt.eventually_lt continuousAt_const hn] with y hy
    change ξ y.1 < 0 at hy
    simp [chartKernel, f, g, max_eq_right hy.le, dens]
  · let l (y : (Fin d → ℝ) × ℝ) := (y.2-m y.1-ξ y.1)/s y.1
    let u (y : (Fin d → ℝ) × ℝ) := (y.2-m y.1+ξ y.1)/s y.1
    have hl : AnalyticAt ℝ l z := (hd.sub hξ').div hs' hsc.ne'
    have hu : AnalyticAt ℝ u z := (hd.add hξ').div hs' hsc.ne'
    have hc₁ := (AE4Gaussian.analyticAt_Phi (l z)).comp (f := l) (x := z) hl
    have hc₂ := (AE4Gaussian.analyticAt_Phi (u z)).comp (f := u) (x := z) hu
    let f (y : (Fin d → ℝ) × ℝ) := (Φ (u y) - Φ (l y))/(2*ξ y.1)
    have hden : AnalyticAt ℝ (fun y : (Fin d → ℝ) × ℝ ↦ 2 * ξ y.1) z :=
      analyticAt_const.mul hξ'
    have hf : AnalyticAt ℝ f z := (hc₂.sub hc₁).div hden (mul_pos two_pos hp).ne'
    have H : 0 < Φ (u z) - Φ (l z) :=
      sub_pos.mpr (cdf_strictMono ((div_lt_div_iff_of_pos_right hsc).mpr (by linarith)))
    have hlog : AnalyticAt ℝ (fun y ↦ log (f y)) z :=
      (analyticAt_log (div_pos H (mul_pos two_pos hp))).comp (f := f) (x := z) hf
    refine hlog.congr ?_
    filter_upwards [continuousAt_const.eventually_lt hξ'.continuousAt hp] with y hy
    change 0 < ξ y.1 at hy
    simp [chartKernel, f, l, u, max_eq_left hy.le, dens, hy.ne']

private def decode {d : ℕ} (ξ m s : (Fin d → ℝ) → ℝ) (p : Fin d → ℝ) : ℝ × ℝ × ℝ :=
  (max (ξ p) 0, m p, s p)

private theorem chart_winner {d n : ℕ} (hdn : d + d < n)
    (ξ m s : (Fin d → ℝ) → ℝ)
    (hξ : AnalyticOnNhd ℝ ξ univ) (hm : AnalyticOnNhd ℝ m univ)
    (hs : AnalyticOnNhd ℝ s univ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (S : Set (ℝ × ℝ × ℝ))
    (hmap : ∀ q, 0 < s q → ξ q ≠ 0 → decode ξ m s q ∈ S)
    (hsurj : ∀ p ∈ S, ∃ q, 0 < s q ∧ ξ q ≠ 0 ∧ decode ξ m s q = p) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p ∈ S, ∀ q ∈ S,
      IsMaxOn (fun u : ℝ × ℝ × ℝ ↦
        SkewLSBhatt.likelihood (AE5Lomax.expanded w x) u.1 u.2.1 u.2.2) S p →
      IsMaxOn (fun u : ℝ × ℝ × ℝ ↦
        SkewLSBhatt.likelihood (AE5Lomax.expanded w x) u.1 u.2.1 u.2.2) S q → p = q := by
  let f := chartKernel ξ m s
  let U := chartDomain ξ s
  let C := decode ξ m s
  have ξc : Continuous ξ := continuous_iff_continuousAt.mpr (fun p ↦ (hξ p trivial).continuousAt)
  have sc : Continuous s := continuous_iff_continuousAt.mpr (fun p ↦ (hs p trivial).continuousAt)
  have hU : IsOpen U := (isOpen_lt continuous_const (sc.comp continuous_fst)).inter
    ((isOpen_ne : IsOpen ({u : ℝ | u ≠ 0} : Set ℝ)).preimage (ξc.comp continuous_fst))
  have hf : AnalyticOnNhd ℝ f U := chart_analytic ξ m s hξ hm hs
  let g (z : (Fin d → ℝ) × ℝ) := AE5Weighted.score f z.1 z.2
  have hg : AnalyticOnNhd ℝ g U := by
    intro z hz
    exact ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : (Fin d → ℝ) × ℝ)).analyticAt _).comp
      (hf.fderiv_of_isOpen hU z hz)
  have hD (p t) (hpt : (p,t) ∈ U) : HasDerivAt (fun y ↦ f (p,y)) (g (p,t)) t :=
    (hf _ hpt).differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
  have hscore (p t) (hpt : (p,t) ∈ U) :
      g (p,t) = physicalScore (m p) (s p) (max (ξ p) 0) t :=
    (hD p t hpt).unique (log_dens_derivative (m p) (s := s p) (a := max (ξ p) 0)
      hpt.1 (le_max_right _ _) t)
  have conn (p q : Fin d → ℝ) : IsPreconnected {t | (p,t) ∈ U ∧ (q,t) ∈ U} := by
    by_cases H : (p,0) ∈ U ∧ (q,0) ∈ U
    · have E : {t | (p,t) ∈ U ∧ (q,t) ∈ U} = univ := Set.eq_univ_of_forall fun _ ↦ H
      rw [E]
      exact isPreconnected_univ
    · have E : {t | (p,t) ∈ U ∧ (q,t) ∈ U} = ∅ := Set.eq_empty_iff_forall_notMem.mpr fun _ ↦ H
      rw [E]
      exact isPreconnected_empty
  have ident (p q) (hn : C p ≠ C q) (he : ∃ t, (p,t) ∈ U ∧ (q,t) ∈ U) :
      ∃ t, (p,t) ∈ U ∧ (q,t) ∈ U ∧ g (p,t) ≠ g (q,t) := by
    obtain ⟨t, hp, hq⟩ := he
    by_contra! H
    have eq (x : ℝ) : physicalScore (m p) (s p) (max (ξ p) 0) x =
        physicalScore (m q) (s q) (max (ξ q) 0) x := by
      rw [← hscore p x hp, ← hscore q x hq]
      exact H x hp hq
    have ⟨hm,hs,hξ⟩ := identifiable_score_germs hp.1 hq.1
      (le_max_right _ _) (le_max_right _ _) zero_lt_one (fun x _ ↦ eq x)
    exact hn (Prod.ext hξ (Prod.ext hm hs))
  filter_upwards [AE3WeightedChart.ae_unique_class_of_analytic_score hdn hU hf.continuousOn hg
    (c := fun _ ↦ 0) continuousOn_const hD conn C ident w hw] with x H p hp q hq hmp hmq
  obtain ⟨u, hu, hu', eu⟩ := hsurj p hp
  obtain ⟨v, hv, hv', ev⟩ := hsurj q hq
  let L := AE3WeightedChart.likelihood f (fun _ ↦ 0) w
  have E (r : Fin d → ℝ) (hr : 0 < s r) :
      SkewLSBhatt.likelihood (AE5Lomax.expanded w x) (C r).1 (C r).2.1 (C r).2.2 =
        exp (L r x) := by
    change SkewLSBhatt.likelihood (AE5Lomax.expanded w x) (max (ξ r) 0) (m r) (s r) = _
    rw [product_eq w x (m r) (le_max_right (ξ r) 0) hr]
    congr 1
    simp only [L, f, AE3WeightedChart.likelihood, zero_add, chartKernel,
      AE4Bhatt.logLik, mass_eq _ (le_max_right _ _) hr]
  have win (r : Fin d → ℝ) (hr : 0 < s r) (hr' : ξ r ≠ 0)
      (hmax : IsMaxOn (fun u : ℝ × ℝ × ℝ ↦
        SkewLSBhatt.likelihood (AE5Lomax.expanded w x) u.1 u.2.1 u.2.2) S (C r)) :
      UniqueAE.Winner (AE3WeightedChart.domain U) L x r := by
    refine ⟨fun _ ↦ ⟨hr, hr'⟩, fun b hb ↦ ?_⟩
    have hb' := hb ⟨0, by omega⟩
    apply exp_le_exp.mp
    rw [← E b hb'.1, ← E r hr]
    exact hmax (hmap b hb'.1 hb'.2)
  rw [← eu] at hmp
  rw [← ev] at hmq
  rw [← eu, ← ev]
  exact H u v (win u hu hu' hmp) (win v hv hv' hmq)

private theorem chart_face_ne {d n : ℕ}
    (ξ m s : (Fin d → ℝ) → ℝ)
    (hξ : AnalyticOnNhd ℝ ξ univ) (hm : AnalyticOnNhd ℝ m univ)
    (hs : AnalyticOnNhd ℝ s univ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (S : Set (ℝ × ℝ × ℝ))
    (hmap : ∀ q, 0 < s q → ξ q ≠ 0 → decode ξ m s q ∈ S)
    (hsurj : ∀ p ∈ S, ∃ q, 0 < s q ∧ ξ q ≠ 0 ∧ decode ξ m s q = p)
    (u : (Fin n → ℝ) →L[ℝ] ℝ) (b : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 0 < u x + b → ∀ p ∈ S,
      IsMaxOn (fun v : ℝ × ℝ × ℝ ↦
        SkewLSBhatt.likelihood (AE5Lomax.expanded w x) v.1 v.2.1 v.2.2) S p →
      (∃ i, u (Pi.single i 1) = 0 ∧ x i ≠ p.2.1) →
      (1 / (u x + b)) ^ Fintype.card (Σ i, Fin (w i)) ≠
        SkewLSBhatt.likelihood (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2 := by
  let E := Fin n → ℝ
  let P := Fin d → ℝ
  let N := Fintype.card (Σ i, Fin (w i))
  let f := chartKernel ξ m s
  let U := chartDomain ξ s
  let A := AE3WeightedChart.domain (n := n) U
  let L := AE3WeightedChart.likelihood f (fun _ ↦ 0) w
  let D (p : P) (x : E) : E →L[ℝ] ℝ :=
    ∑ i, ((w i : ℝ) * AE5Weighted.score f p (x i)) • ContinuousLinearMap.proj i
  let T : Set (Unit × E) := {z | 0 < u z.2 + b}
  let B (x : E) := -(N : ℝ) * log (u x + b)
  let G (x : E) : E →L[ℝ] ℝ := (-(N : ℝ) / (u x + b)) • u
  have ξc : Continuous ξ := continuous_iff_continuousAt.mpr (fun p ↦ (hξ p trivial).continuousAt)
  have sc : Continuous s := continuous_iff_continuousAt.mpr (fun p ↦ (hs p trivial).continuousAt)
  have hU : IsOpen U := (isOpen_lt continuous_const (sc.comp continuous_fst)).inter
    ((isOpen_ne : IsOpen ({u : ℝ | u ≠ 0} : Set ℝ)).preimage (ξc.comp continuous_fst))
  have hf : AnalyticOnNhd ℝ f U := chart_analytic ξ m s hξ hm hs
  have hg : AnalyticOnNhd ℝ (fun z ↦ AE5Weighted.score f z.1 z.2) U := by
    intro z hz
    exact ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : P × ℝ)).analyticAt _).comp
      (hf.fderiv_of_isOpen hU z hz)
  let ev (i : Fin n) (z : P × E) := (z.1, z.2 i)
  have ce (i : Fin n) : Continuous (ev i) := by unfold ev; fun_prop
  have me (i : Fin n) : MapsTo (ev i) A U := fun _ hz ↦ hz i
  have hA : IsOpen A := by
    rw [show A = ⋂ i, ev i ⁻¹' U by ext z; simp [A, AE3WeightedChart.domain, ev]]
    exact isOpen_iInter_of_finite fun i ↦ hU.preimage (ce i)
  have hL : ContinuousOn (fun z : P × E ↦ L z.1 z.2) A := by
    simp only [L, AE3WeightedChart.likelihood, zero_add]
    exact continuousOn_finsetSum _ fun i _ ↦
      continuousOn_const.mul (hf.continuousOn.comp (ce i).continuousOn (me i))
  have hD : ContinuousOn (fun z : P × E ↦ D z.1 z.2) A := by
    unfold D
    exact continuousOn_finsetSum _ fun i _ ↦
      (continuousOn_const.mul (hg.continuousOn.comp (ce i).continuousOn (me i))).smul
        continuousOn_const
  have fd (p : P) (x : E) (hp : (p,x) ∈ A) : HasFDerivAt (L p) (D p x) x := by
    unfold L D AE3WeightedChart.likelihood
    apply HasFDerivAt.fun_sum
    intro i _
    have h : HasDerivAt (fun t ↦ f (p,t)) (AE5Weighted.score f p (x i)) (x i) :=
      (hf _ (hp i)).differentiableAt.hasFDerivAt.comp_hasDerivAt (x i)
        ((hasDerivAt_const (x i) p).prodMk (hasDerivAt_id (x i)))
    let e : E →L[ℝ] ℝ := ContinuousLinearMap.proj i
    have H := ((h.const_add 0).const_mul (w i : ℝ)).comp_hasFDerivAt x (e.hasFDerivAt (x := x))
    exact H
  have cu : Continuous (fun z : Unit × E ↦ u z.2 + b) :=
    (u.continuous.comp continuous_snd).add continuous_const
  have hT : IsOpen T := isOpen_lt continuous_const cu
  have hB : ContinuousOn (fun z : Unit × E ↦ B z.2) T :=
    continuousOn_const.mul (cu.continuousOn.log (fun z hz ↦ (show 0 < u z.2 + b from hz).ne'))
  have hG : ContinuousOn (fun z : Unit × E ↦ G z.2) T :=
    (continuousOn_const.div cu.continuousOn (fun z hz ↦ (show 0 < u z.2 + b from hz).ne')).smul
      continuousOn_const
  have bd (x : E) (hx : 0 < u x+b) : HasFDerivAt B (G x) x := by
    have h := ((u.hasFDerivAt (x := x)).add_const b).log hx.ne'
    convert h.const_mul (-(N : ℝ)) using 1
    simp only [G, div_eq_mul_inv, mul_smul]
  have h := AE6Compete.ae_cross_derivative (μ := volume) (K := fun _ : Unit ↦ B)
    (G := fun _ : Unit ↦ G) hA hT hL hB hD hG fd (fun _ x hx ↦ bd x hx)
  filter_upwards [h] with x H hx p hp hmp hi he
  obtain ⟨q,hq,hq',hqP⟩ := hsurj p hp
  have height_eq (r : P) (hr : 0 < s r) :
      SkewLSBhatt.likelihood (AE5Lomax.expanded w x) (max (ξ r) 0) (m r) (s r) =
        exp (L r x) := by
    rw [product_eq w x (m r) (le_max_right (ξ r) 0) hr]
    congr 1
    simp only [L, f, AE3WeightedChart.likelihood, zero_add, chartKernel,
      AE4Bhatt.logLik, mass_eq _ (le_max_right _ _) hr]
  have wq : UniqueAE.Winner A L x q := by
    refine ⟨fun _ ↦ ⟨hq,hq'⟩, fun r hr ↦ ?_⟩
    have hr' := hr ⟨0,hn⟩
    apply exp_le_exp.mp
    rw [← height_eq r hr'.1, ← height_eq q hq]
    rw [← hqP] at hmp
    exact hmp (hmap r hr'.1 hr'.2)
  have eq : L q x = B x := by
    have hEq : (1 / (u x + b)) ^ N = exp (L q x) := by
      rw [he, ← hqP]
      exact height_eq q hq
    rw [← exp_log (pow_pos (one_div_pos.mpr hx) N)] at hEq
    rw [← exp_injective hEq]
    change log ((1 / (u x+b)) ^ N) = -(N : ℝ) * log (u x+b)
    rw [log_pow, one_div, log_inv]
    ring
  have HH := H q () wq ⟨hx,fun _ _ ↦ le_rfl⟩ eq
  obtain ⟨i, hi, hi'⟩ := hi
  have hEval : D q x (Pi.single i 1) = (w i : ℝ) * AE5Weighted.score f q (x i) := by
    simp only [D, sum_apply, smul_apply, smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · change _ * (Pi.single i (1 : ℝ) : E) i = _
      simp
    · intro j _ hji
      change _ * (Pi.single i (1 : ℝ) : E) j = _
      simp [Pi.single_eq_of_ne hji]
    · simp
  have Z := congrArg (fun d : E →L[ℝ] ℝ ↦ d (Pi.single i 1)) HH
  rw [hEval] at Z
  have hz : G x (Pi.single i 1) = 0 := by simp [G, hi]
  rw [hz] at Z
  have hw' : (w i : ℝ) ≠ 0 := by exact_mod_cast (hw i).ne'
  have KD : HasDerivAt (fun t ↦ f (q,t)) (AE5Weighted.score f q (x i)) (x i) :=
    (hf _ ⟨hq,hq'⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt (x i)
      ((hasDerivAt_const (x i) q).prodMk (hasDerivAt_id (x i)))
  have Q := KD.unique (log_dens_derivative (m q) (s := s q) (a := max (ξ q) 0)
    hq (le_max_right _ _) (x i))
  rw [Q] at Z
  have eqM := (score_centre_iff (m q) (x i) hq (le_max_right _ _)).mp
    ((mul_eq_zero.mp Z).resolve_left hw')
  exact hi' (eqM.trans (congrArg (fun p : ℝ × ℝ × ℝ ↦ p.2.1) hqP))

private theorem continuous_coordinate {d : ℕ} (i : Fin d) :
    AnalyticOnNhd ℝ (fun p : Fin d → ℝ ↦ p i) univ :=
  fun p _ ↦ (ContinuousLinearMap.proj i : (Fin d → ℝ) →L[ℝ] ℝ).analyticAt p

private def liftWidth (a : ℝ) := if a = 0 then -1 else a

private theorem liftWidth_ne (a : ℝ) : liftWidth a ≠ 0 := by
  unfold liftWidth
  split <;> simp_all

private theorem liftWidth_decode {a : ℝ} (ha : 0 ≤ a) : max (liftWidth a) 0 = a := by
  unfold liftWidth
  split
  · rename_i h
    rw [h]
    norm_num
  · exact max_eq_left ha

private theorem noncontact {n : ℕ} (hn : 3 < n) {x : Fin n → ℝ}
    (hx : Function.Injective x) (i j : Fin n) (m : ℝ) :
    ∃ k, k ≠ i ∧ k ≠ j ∧ x k ≠ m := by
  classical
  by_contra! H
  let S := Finset.univ.filter (fun k : Fin n ↦ x k = m)
  have hs : S.card ≤ 1 := Finset.card_le_one_iff.mpr fun h₁ h₂ ↦
    hx ((Finset.mem_filter.mp h₁).2.trans (Finset.mem_filter.mp h₂).2.symm)
  let T := insert i (insert j S)
  have ht : T.card ≤ 3 := by
    unfold T
    have h₁ := Finset.card_insert_le i (insert j S)
    have h₂ := Finset.card_insert_le j S
    omega
  have ha : (Finset.univ : Finset (Fin n)) ⊆ T := by
    intro k _
    by_cases e₁ : k = i
    · simp [T,e₁]
    by_cases e₂ : k = j
    · simp [T,e₂]
    have h := H k e₁ e₂
    simp [T, S, h]
  have := Finset.card_le_card ha
  simp only [Finset.card_univ, Fintype.card_fin] at this
  omega

/-- A finite all-free winner is a.e. unique on fixed-count strata of seven
or more levels. The exact uniform comparison includes constant collapse
and equality with the excluded height. -/
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let z := AE5Lomax.expanded w
    let S := Ici (0 : ℝ) ×ˢ Normal.domain
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) ↦
      SkewLSBhatt.likelihood (z x) p.1 p.2.1 p.2.2
    (∀ x, ∀ i j, (∀ k, z x i ≤ z x k) → (∀ k, z x k ≤ z x j) →
      let r := (z x j - z x i) / 2
      let B := (1 / (2 * r)) ^ Fintype.card (Σ i, Fin (w i))
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔
        0 < r ∧ ∃ a ≥ 0, ∃ m s : ℝ, 0 < s ∧ RBBhatt.ConditionalCandidate (z x) univ a m s ∧
          B ≤ SkewLSBhatt.likelihood (z x) a m s) ∧
      ((¬ ∃ p ∈ S, IsMaxOn (L x) S p) ↔
        (r = 0 ∧ ¬ BddAbove (L x '' S)) ∨
        (0 < r ∧ (∀ p ∈ S, L x p < B) ∧ IsLUB (L x '' S) B))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (((∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ↔ ∃ p ∈ S, IsMaxOn (L x) S p) ∧
        (Function.Injective x → ∀ i j, (∀ k, x i ≤ x k) → (∀ k, x k ≤ x j) →
          ∀ p ∈ S, IsMaxOn (L x) S p →
            (1 / (x j - x i)) ^ Fintype.card (Σ i, Fin (w i)) < L x p))) := by
  intro z S L
  let N := Fintype.card (Σ i, Fin (w i))
  have hN := AE6Counts.expanded_card_pos hw hn
  have criterion (x) (i j) (hi : ∀ k, z x i ≤ z x k) (hj : ∀ k, z x k ≤ z x j) :=
    RBBhatt.all_free_comparison hN (z x) i j hi hj
  refine ⟨criterion, ?_⟩
  intro h
  let ξ (p : Fin 3 → ℝ) := p 0
  let m (p : Fin 3 → ℝ) := p 1
  let s (p : Fin 3 → ℝ) := p 2
  have hmap (p) (hp : 0 < s p) (_ : ξ p ≠ 0) : decode ξ m s p ∈ S :=
    ⟨le_max_right _ _, trivial, hp⟩
  have hsurj (p) (hp : p ∈ S) : ∃ q, 0 < s q ∧ ξ q ≠ 0 ∧ decode ξ m s q = p := by
    obtain ⟨a,m',s'⟩ := p
    exact ⟨![liftWidth a,m',s'], hp.2.2, liftWidth_ne a,
      Prod.ext (liftWidth_decode hp.1) rfl⟩
  have H := chart_winner (d := 3) (by omega : 3 + 3 < n) ξ m s
    (continuous_coordinate 0) (continuous_coordinate 1) (continuous_coordinate 2) w hw S hmap hsurj
  let u (i j : Fin n) : (Fin n → ℝ) →L[ℝ] ℝ :=
    (ContinuousLinearMap.proj j : (Fin n → ℝ) →L[ℝ] ℝ) - ContinuousLinearMap.proj i
  have faces (i j : Fin n) := chart_face_ne ξ m s
    (continuous_coordinate 0) (continuous_coordinate 1) (continuous_coordinate 2) w hw hn S hmap hsurj
    (u i j) 0
  have F := ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (faces i)
  filter_upwards [H,F] with x H F
  refine ⟨AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦ H p hp.1 q hq.1 hp.2 hq.2), ?_⟩
  intro hx i j hi hj p hp hm
  obtain ⟨k,hki,hkj,hkm⟩ := noncontact (by omega : 3 < n) hx i j p.2.1
  have hlt : x i < x j := by
    obtain ⟨l,_,_,hl⟩ := noncontact (by omega : 3 < n) hx i j (x i)
    exact (lt_of_le_of_ne (hi l) (Ne.symm hl)).trans_le (hj l)
  have hne : (1 / (x j - x i)) ^ N ≠ L x p := by
    have Z := F i j (show 0 < u i j x + 0 by simpa [u] using sub_pos.mpr hlt) p hp hm
      ⟨k,by simp [u,Ne.symm hki,Ne.symm hkj],hkm⟩
    simpa [u,N,L,z] using Z
  obtain ⟨i', ei⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).mpr ⟨i,rfl⟩
  obtain ⟨j', ej⟩ := (AE6Counts.exists_expanded_iff hw x (· = x j)).mpr ⟨j,rfl⟩
  obtain ⟨_,a,ha,m',s',hs,_,H⟩ := (criterion x i' j'
    (fun k ↦ by rw [show z x i' = x i from ei]; exact hi _)
    (fun k ↦ by rw [show z x j' = x j from ej]; exact hj _)).1.mp ⟨p,hp,hm⟩
  have hb : (1 / (x j - x i)) ^ N ≤ L x (a,m',s') := by
    change (1 / (2 * ((z x j' - z x i') / 2))) ^ N ≤ L x (a,m',s') at H
    rwa [show z x j' = x j from ej, show z x i' = x i from ei,
      show 2 * ((x j - x i) / 2) = x j - x i by ring] at H
  exact lt_of_le_of_ne (hb.trans (hm (show (a,m',s') ∈ S from ⟨ha,trivial,hs⟩))) hne

/-- The held-center finite comparison includes the normal seam and the
optimized covering uniform, with a.e. finite uniqueness at five levels. -/
theorem held_mu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) (m : ℝ) :
    let z := AE5Lomax.expanded w
    let S := Ici (0 : ℝ) ×ˢ ({m} ×ˢ Ioi 0)
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) ↦
      SkewLSBhatt.likelihood (z x) p.1 p.2.1 p.2.2
    (∀ x, ∀ i, (∀ j, |z x j - m| ≤ |z x i - m|) →
      let r := |z x i - m|
      let B := (1 / (2 * r)) ^ Fintype.card (Σ i, Fin (w i))
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔
        0 < r ∧ ∃ a ≥ 0, ∃ s > 0, RBBhatt.ConditionalCandidate (z x) {m} a m s ∧
          B ≤ SkewLSBhatt.likelihood (z x) a m s) ∧
      ((¬ ∃ p ∈ S, IsMaxOn (L x) S p) ↔
        (r = 0 ∧ ¬ BddAbove (L x '' S)) ∨
        (0 < r ∧ (∀ p ∈ S, L x p < B) ∧ IsLUB (L x '' S) B))) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (((∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ↔ ∃ p ∈ S, IsMaxOn (L x) S p) ∧
        (Function.Injective x → ∀ i, (∀ j, |x j-m| ≤ |x i-m|) →
          ∀ p ∈ S, IsMaxOn (L x) S p →
            (1 / (2 * |x i-m|)) ^ Fintype.card (Σ i, Fin (w i)) < L x p))) := by
  intro z S L
  let N := Fintype.card (Σ i, Fin (w i))
  have hN := AE6Counts.expanded_card_pos hw hn
  have criterion (x) (i) (hi : ∀ j, |z x j - m| ≤ |z x i - m|) :=
    RBBhatt.held_centre_comparison hN (z x) m i hi
  refine ⟨criterion, ?_⟩
  intro h
  let ξ (p : Fin 2 → ℝ) := p 0
  let s (p : Fin 2 → ℝ) := p 1
  let M (_ : Fin 2 → ℝ) := m
  have hmap (p) (hp : 0 < s p) (_ : ξ p ≠ 0) : decode ξ M s p ∈ S :=
    ⟨le_max_right _ _, mem_singleton _, hp⟩
  have hsurj (p) (hp : p ∈ S) : ∃ q, 0 < s q ∧ ξ q ≠ 0 ∧ decode ξ M s q = p := by
    obtain ⟨a,u,s'⟩ := p
    have E : u = m := hp.2.1
    subst u
    exact ⟨![liftWidth a,s'], hp.2.2, liftWidth_ne a,
      Prod.ext (liftWidth_decode hp.1) rfl⟩
  have H := chart_winner (d := 2) (by omega : 2 + 2 < n) ξ M s
    (continuous_coordinate 0) (fun _ _ ↦ analyticAt_const) (continuous_coordinate 1) w hw S hmap hsurj
  let k (e : Bool) : ℝ := if e then 2 else -2
  let u (e : Bool) (i : Fin n) : (Fin n → ℝ) →L[ℝ] ℝ := k e • ContinuousLinearMap.proj i
  have faces (e : Bool) (i : Fin n) := chart_face_ne ξ M s
    (continuous_coordinate 0) (fun _ _ ↦ analyticAt_const) (continuous_coordinate 1) w hw hn S hmap hsurj
    (u e i) (-k e * m)
  have F := ae_all_iff.mpr fun e ↦ ae_all_iff.mpr (faces e)
  filter_upwards [H,F] with x H F
  refine ⟨AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦ H p hp.1 q hq.1 hp.2 hq.2), ?_⟩
  intro hx i hi p hp hm
  obtain ⟨j,hji,_,hjm⟩ := noncontact (by omega : 3 < n) hx i i m
  have hc : p.2.1 = m := hp.2.1
  have hr : 0 < |x i - m| :=
    (abs_pos.mpr (sub_ne_zero.mpr hjm)).trans_le (hi j)
  let e := decide (m ≤ x i)
  have Eq : u e i x + (-k e * m) = 2 * |x i-m| := by
    by_cases E : m ≤ x i
    · simp [u, k, e, E, abs_of_nonneg (sub_nonneg.mpr E)]
      ring
    · simp [u, k, e, E, abs_of_nonpos (sub_nonpos.mpr (le_of_not_ge E))]
      ring
  have hne : (1 / (2 * |x i - m|)) ^ N ≠ L x p := by
    have Z := F e i (show 0 < u e i x + (-k e * m) by rw [Eq]; positivity) p hp hm
      ⟨j,by simp [u,Ne.symm hji],by simpa [hc] using hjm⟩
    rw [Eq] at Z
    exact Z
  obtain ⟨i', ei⟩ := (AE6Counts.exists_expanded_iff hw x (· = x i)).mpr ⟨i,rfl⟩
  obtain ⟨_,a,ha,s',hs,_,H⟩ := (criterion x i'
    (fun k ↦ by rw [show z x i' = x i from ei]; exact hi _)).1.mp ⟨p,hp,hm⟩
  have hb : (1 / (2 * |x i-m|)) ^ N ≤ L x (a,m,s') := by
    change (1 / (2 * |z x i' - m|)) ^ N ≤ L x (a,m,s') at H
    rwa [show z x i' = x i from ei] at H
  exact lt_of_le_of_ne (hb.trans (hm (show (a,m,s') ∈ S from ⟨ha,mem_singleton _,hs⟩))) hne

/-- At held scale, finite attainment holds everywhere and a.e. uniqueness
at five levels includes comparison of the normal to positive widths. -/
theorem held_sigma {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {s : ℝ} (hs : 0 < s) :
    let S := Ici (0 : ℝ) ×ˢ (univ ×ˢ ({s} : Set ℝ))
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) ↦
      SkewLSBhatt.likelihood (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
    (∀ x, ∃ p ∈ S, IsMaxOn (L x) S p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∃! p, p ∈ S ∧ IsMaxOn (L x) S p) := by
  intro S L
  have hex (x : Fin n → ℝ) : ∃ p ∈ S, IsMaxOn (L x) S p := by
    obtain ⟨⟨a,m⟩, hp, hm⟩ := SkewLSBhatt.held_scale_attainment
      (AE6Counts.expanded_card_pos hw hn) (AE5Lomax.expanded w x) hs
    refine ⟨(a,m,s), ⟨hp.1,trivial,mem_singleton _⟩, ?_⟩
    intro ⟨b,u,t⟩ hq
    have E : t = s := hq.2.2
    subst t
    exact hm (show (b,u) ∈ Ici 0 ×ˢ univ from ⟨hq.1,trivial⟩)
  refine ⟨hex, fun h ↦ ?_⟩
  have H := chart_winner (d := 2) (by omega : 2 + 2 < n)
    (fun p ↦ p 0) (fun p ↦ p 1) (fun _ ↦ s)
    (continuous_coordinate 0) (continuous_coordinate 1) (fun _ _ ↦ analyticAt_const) w hw S
    (fun _ _ _ ↦ ⟨le_max_right _ _, trivial, mem_singleton _⟩) (by
      intro ⟨a,m,t⟩ hp
      have E : t = s := hp.2.2
      subst t
      exact ⟨![liftWidth a,m], hs, liftWidth_ne a,
        Prod.ext (liftWidth_decode hp.1) rfl⟩)
  filter_upwards [H] with x H
  exact (AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦ H p hp.1 q hq.1 hp.2 hq.2)).mpr (hex x)

/-- At held center and scale, arbitrary pinned observations contribute only
a parameter offset. The all-center sample has a pointwise singleton. -/
theorem held_mu_sigma {n k : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let W := Fin.append v w
    let z := fun x ↦ AE5Lomax.expanded W (Fin.append y x)
    let S := Ici (0 : ℝ)
    let L := fun (x : Fin n → ℝ) (a : ℝ) ↦ SkewLSBhatt.likelihood (z x) a m s
    (∀ x, ∃ a ∈ S, IsMaxOn (L x) S a) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∃ i, x i ≠ m) → ∃! a, a ∈ S ∧ IsMaxOn (L x) S a) ∧
    (∀ x, (∀ j, z x j = m) → {a ∈ S | IsMaxOn (L x) S a} = {0}) := by
  intro W z S L
  have hN : 0 < Fintype.card (Σ i, Fin (W i)) := by
    let i : Fin n := ⟨0, hn⟩
    exact Fintype.card_pos_iff.mpr ⟨⟨Fin.natAdd k i, ⟨0, by simpa [W] using hw i⟩⟩⟩
  have hex (x : Fin n → ℝ) : ∃ a ∈ S, IsMaxOn (L x) S a :=
    SkewLSBhatt.held_scale_centre_attainment hN (z x) m hs
  have log_products (x : Fin n → ℝ) (a : ℝ) (ha : a ∈ S) :
      log (L x a) = ∑ j, log (dens a (z x j - m) s) := by
    change log (∏ j, dens a (z x j - m) s) = _
    exact Real.log_prod (fun _ _ ↦ (dens_pos ha hs).ne')
  have prod_pos (x : Fin n → ℝ) (a : ℝ) (ha : a ∈ S) : 0 < L x a :=
    Finset.prod_pos (fun _ _ ↦ dens_pos ha hs)
  refine ⟨hex, ?_, ?_⟩
  · let ξ (p : Fin 1 → ℝ) := p 0
    let U := chartDomain ξ (fun _ ↦ s)
    let F := chartKernel ξ (fun _ ↦ m) (fun _ ↦ s)
    let C (p : Fin 1 → ℝ) := max (ξ p) 0
    let M : ℝ := ∑ i, (w i : ℝ)
    have hM : 0 < M := Finset.sum_pos' (fun i _ ↦ by positivity)
      ⟨⟨0,hn⟩, Finset.mem_univ _, by exact_mod_cast hw ⟨0,hn⟩⟩
    let c (p : Fin 1 → ℝ) := (∑ j, (v j : ℝ) * F (p,y j)) / M
    have hf : AnalyticOnNhd ℝ F U := chart_analytic _ _ _ (continuous_coordinate 0)
      (fun _ _ ↦ analyticAt_const) (fun _ _ ↦ analyticAt_const)
    have hU : IsOpen U := by
      have H : U = (fun p : (Fin 1 → ℝ) × ℝ ↦ p.1 0) ⁻¹' {u : ℝ | u ≠ 0} := by
        ext p
        simp [U, ξ, chartDomain, hs]
      rw [H]
      exact isOpen_ne.preimage (by fun_prop)
    have hc : ContinuousOn (fun q : (Fin 1 → ℝ) × ℝ ↦ c q.1) U := by
      unfold c
      apply ContinuousOn.div_const
      apply continuousOn_finsetSum
      intro j _
      have hp : Continuous (fun z : (Fin 1 → ℝ) × ℝ ↦ (z.1,y j)) := by fun_prop
      exact ((hf.continuousOn.comp hp.continuousOn (fun z hz ↦ hz))).const_mul (v j : ℝ)
    have deriv_eq (p t) (hp : (p,t) ∈ U) :
        deriv (fun u ↦ F (p,u)) t = physicalScore m s (C p) t :=
      (log_dens_derivative m (s := s) (a := C p) hs (le_max_right _ _) t).deriv
    have H := AE3WeightedChart.ae_winning_class_analytic hU hf hc w hw C
      (fun x ↦ ∃ i, x i ≠ m) (by
        filter_upwards [] with x hx p q hp hq he
        obtain ⟨i, hi⟩ := hx
        have h := he i
        rw [deriv_eq p (x i) (hp.1 i), deriv_eq q (x i) (hq.1 i)] at h
        exact fixed_score_inj hs (le_max_right _ _) (le_max_right _ _) hi h)
    filter_upwards [H] with x H hx
    apply (AE6Counts.existsUnique_iff_exists ?_).mpr (hex x)
    let K := AE3WeightedChart.likelihood F c w
    have E (p : Fin 1 → ℝ) : K p x = log (L x (C p)) := by
      rw [log_products x _ (le_max_right _ _)]
      change _ = ∑ j, (fun t ↦ log (dens (C p) (t-m) s))
        (AE5Lomax.expanded W (Fin.append y x) j)
      rw [AE6Counts.sum_expanded W _ (fun t ↦ log (dens (C p) (t-m) s)), Fin.sum_univ_add]
      simp only [W, Fin.append_left, Fin.append_right]
      unfold K AE3WeightedChart.likelihood
      simp only [mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
      have E : M * c p = ∑ j, (v j : ℝ) * F (p,y j) := by
        unfold c
        field_simp [hM.ne']
      change M * c p + _ = _
      rw [E]
      rfl
    have win (a : ℝ) (ha : a ∈ S) (hm : IsMaxOn (L x) S a) :
        UniqueAE.Winner (AE3WeightedChart.domain U) K x (fun _ ↦ liftWidth a) := by
      refine ⟨fun _ ↦ ⟨hs, liftWidth_ne a⟩, fun q _ ↦ ?_⟩
      rw [E,E]
      have e : C (fun _ ↦ liftWidth a) = a := liftWidth_decode ha
      rw [e]
      have hb : C q ∈ S := le_max_right _ _
      exact log_le_log (prod_pos x _ hb) (hm hb)
    intro a b ha hb
    have e := H hx _ _ (win a ha.1 ha.2) (win b hb.1 hb.2)
    exact (liftWidth_decode ha.1).symm.trans (e.trans (liftWidth_decode hb.1))
  · intro x hx
    let N := Fintype.card (Σ i, Fin (W i))
    let _ : Nonempty (Fin N) := ⟨⟨0,hN⟩⟩
    have dh {a : ℝ} (ha : 0 < a) : dens a 0 s < dens 0 0 s := by
      have hφ : Continuous φ := continuous_iff_continuousAt.mpr
        (fun t ↦ (phi_hasDerivAt t).continuousAt)
      have hφle (z : ℝ) : φ z ≤ φ 0 := by
        rw [phi_formula, phi_formula]
        apply mul_le_mul_of_nonneg_left _ (by positivity)
        exact exp_le_exp.mpr (by nlinarith [sq_nonneg z])
      have hφlt {z : ℝ} (hz : z ≠ 0) : φ z < φ 0 := by
        rw [phi_formula, phi_formula]
        apply mul_lt_mul_of_pos_left _ (by positivity)
        exact exp_lt_exp.mpr (by nlinarith [sq_pos_of_ne_zero hz])
      rw [← mass_eq 0 ha.le hs, ← mass_eq 0 le_rfl hs]
      apply div_lt_div_of_pos_right _ (mul_pos two_pos hs)
      unfold AE4Bhatt.mass
      apply intervalIntegral.integral_lt_integral_of_continuousOn_of_le_of_exists_lt zero_lt_one
        (by fun_prop) (by fun_prop)
      · intro v _
        simp only [zero_mul, sub_zero, add_zero, zero_div]
        exact add_le_add (hφle _) (hφle _)
      · refine ⟨1, ⟨zero_le_one,le_rfl⟩, ?_⟩
        simp only [mul_one, sub_zero, add_zero, zero_add, zero_div]
        exact add_lt_add (hφlt (div_ne_zero (by linarith) hs.ne'))
          (hφlt (div_ne_zero ha.ne' hs.ne'))
    have strict {a : ℝ} (ha : 0 < a) : L x a < L x 0 := by
      change (∏ j : Fin N, dens a (z x j-m) s) < ∏ j : Fin N, dens 0 (z x j-m) s
      apply Finset.prod_lt_prod_of_nonempty₀ (fun _ _ ↦ dens_pos ha.le hs)
        (fun j _ ↦ by simpa [hx j] using (dh ha)) Finset.univ_nonempty
    ext a
    constructor
    · rintro ⟨ha,hm⟩
      rcases (show 0 ≤ a from ha).eq_or_lt with h | h
      · exact mem_singleton_iff.mpr h.symm
      · exact ((strict h).not_ge (hm (show 0 ∈ S from le_rfl))).elim
    · intro ha
      rw [mem_singleton_iff.mp ha]
      refine ⟨le_rfl,fun b hb ↦ ?_⟩
      rcases (show 0 ≤ b from hb).eq_or_lt with h | h
      · rw [← h]
        exact le_rfl
      · exact (strict h).le

end

end UnivariateML.AE9Bhatt

end
