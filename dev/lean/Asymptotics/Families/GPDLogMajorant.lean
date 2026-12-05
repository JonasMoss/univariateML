module

public import Asymptotics.Families.GPDPositiveJoint
import all Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Families.MovingSupportSlack
public import Asymptotics.Families.FrechetMajorantVector
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! A quadratic tangent extension of the log distance. Unlike a smooth
positive gap floor, its second derivative is bounded even for arbitrarily
negative trial distances. -/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix InnerProductSpace
open RealInnerProductSpace

namespace Asymptotics.Endpoint.GPDJoint

noncomputable def upperLogGap (h y : ℝ) : ℝ :=
  if h ≤ y then log y else log h + (y-h)/h - (y-h)^2/(2*h^2)

noncomputable def upperLogGapD (h y : ℝ) : ℝ :=
  if h ≤ y then y⁻¹ else h⁻¹ - (y-h)/h^2

noncomputable def upperLogGapDD (h y : ℝ) : ℝ :=
  if h ≤ y then -(y^2)⁻¹ else -(h^2)⁻¹

theorem upperLogGap_eq {h y : ℝ} (hy : h ≤ y) :
    upperLogGap h y = log y := by simp [upperLogGap,hy]

private theorem quadratic_deriv {h : ℝ} (hh : 0 < h) (y : ℝ) :
    HasDerivAt (fun t ↦ log h + (t-h)/h - (t-h)^2/(2*h^2))
      (h⁻¹-(y-h)/h^2) y := by
  convert (((hasDerivAt_id y).sub_const h).div_const h).const_add (log h) |>.sub
    ((((hasDerivAt_id y).sub_const h).pow 2).div_const (2*h^2)) using 1
  · funext t; simp
  · simp only [id_eq]
    field_simp [hh.ne']
    ring

theorem upperLogGap_deriv {h : ℝ} (hh : 0 < h) (y : ℝ) :
    HasDerivAt (upperLogGap h) (upperLogGapD h y) y := by
  rcases lt_trichotomy y h with hy|rfl|hy
  · rw [upperLogGapD,if_neg (not_le.mpr hy)]
    apply (quadratic_deriv hh y).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hy] with t ht
    simp [upperLogGap,not_le.mpr ht]
  · rw [upperLogGapD,if_pos le_rfl]
    rw [← hasDerivWithinAt_univ,← Iic_union_Ici (a := y)]
    apply HasDerivWithinAt.union
    · have hd : HasDerivAt (fun t ↦ log y + (t-y)/y - (t-y)^2/(2*y^2)) y⁻¹ y := by
        simpa using quadratic_deriv hh y
      apply hd.hasDerivWithinAt.congr
      · intro t ht
        rcases eq_or_lt_of_le ht with rfl|ht
        · simp [upperLogGap]
        · simp [upperLogGap,not_le.mpr ht]
      · simp [upperLogGap]
    · apply (hasDerivAt_log hh.ne').hasDerivWithinAt.congr
      · intro t ht; exact upperLogGap_eq (show y ≤ t from ht)
      · simp [upperLogGap]
  · rw [upperLogGapD,if_pos hy.le]
    apply (hasDerivAt_log (hh.trans hy).ne').congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hy] with t ht
    simp [upperLogGap,ht.le]

private theorem quadraticD_deriv {h : ℝ} (hh : 0 < h) (y : ℝ) :
    HasDerivAt (fun t ↦ h⁻¹-(t-h)/h^2) (-(h^2)⁻¹) y := by
  simpa [div_eq_mul_inv] using
    (((hasDerivAt_id y).sub_const h).div_const (h^2)).const_sub h⁻¹

theorem upperLogGapD_deriv {h : ℝ} (hh : 0 < h) (y : ℝ) :
    HasDerivAt (upperLogGapD h) (upperLogGapDD h y) y := by
  rcases lt_trichotomy y h with hy|rfl|hy
  · rw [upperLogGapDD,if_neg (not_le.mpr hy)]
    apply (quadraticD_deriv hh y).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hy] with t ht
    simp [upperLogGapD,not_le.mpr ht]
  · rw [upperLogGapDD,if_pos le_rfl]
    rw [← hasDerivWithinAt_univ,← Iic_union_Ici (a := y)]
    apply HasDerivWithinAt.union
    · apply (quadraticD_deriv hh y).hasDerivWithinAt.congr
      · intro t ht
        rcases eq_or_lt_of_le ht with rfl|ht
        · simp [upperLogGapD]
        · simp [upperLogGapD,not_le.mpr ht]
      · simp [upperLogGapD]
    · have hd : HasDerivAt (fun t : ℝ ↦ t⁻¹) (-(y^2)⁻¹) y := by
        simpa [div_eq_mul_inv, Pi.inv_def] using ((hasDerivAt_id y).inv hh.ne')
      apply hd.hasDerivWithinAt.congr
      · intro t ht; simp [upperLogGapD,show y ≤ t from ht]
      · simp [upperLogGapD]
  · rw [upperLogGapDD,if_pos hy.le]
    have hd : HasDerivAt (fun t : ℝ ↦ t⁻¹) (-(y^2)⁻¹) y := by
      simpa [div_eq_mul_inv, Pi.inv_def] using ((hasDerivAt_id y).inv (hh.trans hy).ne')
    apply hd.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hy] with t ht
    simp [upperLogGapD,ht.le]

/-- Log is below its quadratic left continuation. -/
theorem upperLogGap_majorizes {h y : ℝ} (hh : 0 < h) (hy : 0 < y) :
    log y ≤ upperLogGap h y := by
  by_cases hhy : h ≤ y
  · rw [upperLogGap_eq hhy]
  · have hyh : y < h := lt_of_not_ge hhy
    let F := fun t : ℝ ↦ log h + (t-h)/h - (t-h)^2/(2*h^2)-log t
    have hd (t : ℝ) (ht : 0 < t) :
        HasDerivAt F (h⁻¹-(t-h)/h^2-t⁻¹) t :=
      (quadratic_deriv hh t).sub (hasDerivAt_log ht.ne')
    have hanti : AntitoneOn F (Icc y h) := by
      apply antitoneOn_of_deriv_nonpos (convex_Icc _ _)
      · intro t ht; exact (hd t (hy.trans_le ht.1)).continuousAt.continuousWithinAt
      · intro t ht; exact (hd t (hy.trans_le (interior_subset ht).1)).differentiableAt.differentiableWithinAt
      · intro t ht
        have hp : 0 < t := hy.trans_le (interior_subset ht).1
        rw [(hd t hp).deriv]
        have he : h⁻¹-(t-h)/h^2-t⁻¹ = -(t-h)^2/(h^2*t) := by
          field_simp [hh.ne',hp.ne']; ring
        rw [he]
        exact div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sq_nonneg _)) (by positivity)
    have hineq := hanti ⟨le_rfl,hyh.le⟩ ⟨hyh.le,le_rfl⟩ hyh.le
    have hf : F h = 0 := by simp [F]
    rw [hf] at hineq
    rw [upperLogGap,if_neg hhy]
    dsimp [F] at hineq
    linarith

theorem upperLogGapDD_bound {h : ℝ} (hh : 0 < h) (y : ℝ) :
    |upperLogGapDD h y| ≤ (h^2)⁻¹ := by
  unfold upperLogGapDD
  split_ifs with hy
  · rw [abs_neg,abs_of_nonneg (inv_nonneg.mpr (sq_nonneg _))]
    exact inv_anti₀ (sq_pos_of_pos hh) (pow_le_pow_left₀ hh.le hy 2)
  · rw [abs_neg,abs_of_nonneg (inv_nonneg.mpr (sq_nonneg _))]

/-- The majorant log likelihood in endpoint/shape coordinates. -/
noncomputable def negativeUpper (a₀ x : ℝ) (p : ℝ × ℝ) : ℝ :=
  log p.2 - p.2*log p.1 + (p.2-1)*upperLogGap ((a₀-x)/2) (p.1-x)

theorem negativeUpper_majorizes {a₀ x a α : ℝ} (hx : 0 ≤ x) (hx₀ : x < a₀)
    (ha : 0 < a) (hα : 1 < α) (hf : x < a) :
    log (density x (a/α) (-1/α)) ≤ negativeUpper a₀ x (a,α) := by
  rw [density_chart ha hα hx hf, log_mul (by positivity) (by positivity),
    log_div (by positivity) ha.ne', log_rpow (div_pos (sub_pos.mpr hf) ha),
    log_div (sub_pos.mpr hf).ne' ha.ne']
  have h := mul_le_mul_of_nonneg_left
    (upperLogGap_majorizes (half_pos (sub_pos.mpr hx₀)) (sub_pos.mpr hf))
    (sub_nonneg.mpr hα.le)
  unfold negativeUpper
  dsimp
  linarith

theorem negativeUpper_eq {a₀ x a α : ℝ} (hx : 0 ≤ x) (hx₀ : x < a₀)
    (ha : 0 < a) (hα : 1 < α) (hclear : (a₀-x)/2 ≤ a-x) :
    negativeUpper a₀ x (a,α) = log (density x (a/α) (-1/α)) := by
  have hf : x < a := by linarith
  rw [density_chart ha hα hx hf, log_mul (by positivity) (by positivity),
    log_div (by positivity) ha.ne', log_rpow (div_pos (sub_pos.mpr hf) ha),
    log_div (sub_pos.mpr hf).ne' ha.ne']
  unfold negativeUpper
  dsimp
  rw [upperLogGap_eq hclear]
  ring

theorem upperLogGapDD_continuous {h : ℝ} (hh : 0 < h) :
    Continuous (upperLogGapDD h) := by
  have he : upperLogGapDD h = fun y ↦ -((max h y)^2)⁻¹ := by
    funext y
    by_cases hy : h ≤ y
    · simp [upperLogGapDD,hy,max_eq_right hy]
    · simp [upperLogGapDD,hy,max_eq_left (le_of_not_ge hy)]
  rw [he]
  exact ((continuous_const.max continuous_id).pow 2 |>.inv₀
    (fun y ↦ pow_ne_zero _ (hh.trans_le (le_max_left h y)).ne')).neg

theorem upperLogGapD_bound {h y : ℝ} (hh : 0 < h) (hh1 : h ≤ 1) (hy : -1 ≤ y) :
    |upperLogGapD h y| ≤ 3*(h^2)⁻¹ := by
  unfold upperLogGapD
  split_ifs with hhy
  · have hy' := hh.trans_le hhy
    rw [abs_of_nonneg (inv_nonneg.mpr hy'.le)]
    have h1 := inv_anti₀ hh hhy
    have h2 : h⁻¹ ≤ (h^2)⁻¹ := by
      apply inv_anti₀ (sq_pos_of_pos hh)
      nlinarith [mul_nonneg hh.le (sub_nonneg.mpr hh1)]
    linarith [inv_nonneg.mpr (sq_nonneg h)]
  · have hhy' : y ≤ h := le_of_not_ge hhy
    have hnon : 0 ≤ h⁻¹-(y-h)/h^2 := by
      exact sub_nonneg.mpr (le_trans (div_nonpos_of_nonpos_of_nonneg
        (sub_nonpos.mpr hhy') (sq_nonneg h)) (inv_nonneg.mpr hh.le))
    rw [abs_of_nonneg hnon]
    rw [← div_eq_mul_inv]
    apply (le_div_iff₀ (sq_pos_of_pos hh)).mpr
    have he : (h⁻¹-(y-h)/h^2)*h^2 = 2*h-y := by field_simp [hh.ne']; ring
    rw [he]
    linarith

/-- Directional score and Hessian of the upper extension in endpoint/shape
coordinates. The scalar majorant is used, so the edge contribution is
controlled by inverse square distance rather than inverse higher powers. -/
noncomputable def negativeUpperD (a₀ x : ℝ) (p v : ℝ × ℝ) : ℝ :=
  v.2/p.2-v.2*log p.1-p.2*v.1/p.1+
    v.2*upperLogGap ((a₀-x)/2) (p.1-x)+
    (p.2-1)*upperLogGapD ((a₀-x)/2) (p.1-x)*v.1

noncomputable def negativeUpperDD (a₀ x : ℝ) (p v : ℝ × ℝ) : ℝ :=
  -(v.2/p.2)^2-2*v.1*v.2/p.1+p.2*(v.1/p.1)^2+
    2*v.1*v.2*upperLogGapD ((a₀-x)/2) (p.1-x)+
    (p.2-1)*v.1^2*upperLogGapDD ((a₀-x)/2) (p.1-x)

theorem negativeUpper_line_deriv {a₀ x : ℝ} (hx : x < a₀)
    (p v : ℝ × ℝ) (t : ℝ) (ha : 0 < (p+t • v).1) (hα : 0 < (p+t • v).2) :
    HasDerivAt (fun u ↦ negativeUpper a₀ x (p+u • v))
      (negativeUpperD a₀ x (p+t • v) v) t := by
  let a (u : ℝ) := p.1+u*v.1
  let b (u : ℝ) := p.2+u*v.2
  have had : HasDerivAt a v.1 t := by
    simpa [a] using ((hasDerivAt_id t).mul_const v.1).const_add p.1
  have hbd : HasDerivAt b v.2 t := by
    simpa [b] using ((hasDerivAt_id t).mul_const v.2).const_add p.2
  have hgap := (upperLogGap_deriv (half_pos (sub_pos.mpr hx)) (a t-x)).comp t
    (had.sub_const x)
  have h := ((hbd.log hα.ne').sub (hbd.mul (had.log ha.ne'))).add
    ((hbd.sub_const 1).mul hgap)
  convert h using 1
  · funext u
    rfl
  · unfold negativeUpperD
    dsimp [a,b]
    ring

theorem negativeUpperD_line_deriv {a₀ x : ℝ} (hx : x < a₀)
    (p v : ℝ × ℝ) (t : ℝ) (ha : 0 < (p+t • v).1) (hα : 0 < (p+t • v).2) :
    HasDerivAt (fun u ↦ negativeUpperD a₀ x (p+u • v) v)
      (negativeUpperDD a₀ x (p+t • v) v) t := by
  let a (u : ℝ) := p.1+u*v.1
  let b (u : ℝ) := p.2+u*v.2
  have had : HasDerivAt a v.1 t := by
    simpa [a] using ((hasDerivAt_id t).mul_const v.1).const_add p.1
  have hbd : HasDerivAt b v.2 t := by
    simpa [b] using ((hasDerivAt_id t).mul_const v.2).const_add p.2
  have hgap := (upperLogGap_deriv (half_pos (sub_pos.mpr hx)) (a t-x)).comp t
    (had.sub_const x)
  have hgapD := (upperLogGapD_deriv (half_pos (sub_pos.mpr hx)) (a t-x)).comp t
    (had.sub_const x)
  have h := (((((hbd.inv hα.ne').const_mul v.2).sub
    ((had.log ha.ne').const_mul v.2)).sub
      ((hbd.mul_const v.1).div had ha.ne')).add (hgap.const_mul v.2)).add
    (((hbd.sub_const 1).mul hgapD).mul_const v.1)
  convert h using 1
  · funext u
    unfold negativeUpperD
    dsimp [a,b]
    ring
  · unfold negativeUpperDD
    change -(v.2/b t)^2-2*v.1*v.2/a t+b t*(v.1/a t)^2+
      2*v.1*v.2*upperLogGapD ((a₀-x)/2) (a t-x)+
      (b t-1)*v.1^2*upperLogGapDD ((a₀-x)/2) (a t-x) =
      v.2*(-v.2/(b t)^2)-v.2*(v.1/a t)-
      (v.2*v.1*a t-b t*v.1*v.1)/(a t)^2+
      v.2*(upperLogGapD ((a₀-x)/2) (a t-x)*v.1)+
      (v.2*upperLogGapD ((a₀-x)/2) (a t-x)+
        (b t-1)*(upperLogGapDD ((a₀-x)/2) (a t-x)*v.1))*v.1
    have ha' : a t ≠ 0 := ha.ne'
    have hb' : b t ≠ 0 := hα.ne'
    field_simp [ha',hb']
    <;> ring

theorem negativeUpperDD_continuousOn {a₀ x : ℝ} (hx : x < a₀) :
    ContinuousOn (fun z : (ℝ × ℝ) × (ℝ × ℝ) ↦ negativeUpperDD a₀ x z.1 z.2)
      {z | 0 < z.1.1 ∧ 0 < z.1.2} := by
  have hh := half_pos (sub_pos.mpr hx)
  have hD : Continuous (upperLogGapD ((a₀-x)/2)) :=
    continuous_iff_continuousAt.mpr fun y ↦ (upperLogGapD_deriv hh y).continuousAt
  have hDD := upperLogGapDD_continuous hh
  intro z hz
  apply ContinuousAt.continuousWithinAt
  have ha : z.1.1 ≠ 0 := hz.1.ne'
  have hb : z.1.2 ≠ 0 := hz.2.ne'
  have hDc : Continuous (fun w : (ℝ × ℝ) × (ℝ × ℝ) ↦
      upperLogGapD ((a₀-x)/2) (w.1.1-x)) :=
    hD.comp ((continuous_fst.comp continuous_fst).sub continuous_const)
  have hDDc : Continuous (fun w : (ℝ × ℝ) × (ℝ × ℝ) ↦
      upperLogGapDD ((a₀-x)/2) (w.1.1-x)) :=
    hDD.comp ((continuous_fst.comp continuous_fst).sub continuous_const)
  unfold negativeUpperDD
  fun_prop (disch := assumption)

theorem negativeUpperDD_measurable (a₀ : ℝ) (p v : ℝ × ℝ) :
    Measurable (fun x ↦ negativeUpperDD a₀ x p v) := by
  have hset : MeasurableSet {x : ℝ | (a₀-x)/2 ≤ p.1-x} :=
    measurableSet_le (by fun_prop) (by fun_prop)
  have hD : Measurable (fun x ↦ upperLogGapD ((a₀-x)/2) (p.1-x)) := by
    unfold upperLogGapD
    exact Measurable.ite hset (by fun_prop) (by fun_prop)
  have hDD : Measurable (fun x ↦ upperLogGapDD ((a₀-x)/2) (p.1-x)) := by
    unfold upperLogGapDD
    exact Measurable.ite hset (by fun_prop) (by fun_prop)
  unfold negativeUpperDD
  fun_prop

theorem negativeUpperDD_bound {x B : ℝ} (hx : 0 ≤ x) (hx1 : x < 1)
    {p v : ℝ × ℝ} (ha : 1/2 ≤ p.1) (ha' : p.1 ≤ 3/2)
    (hb : 1 ≤ p.2) (hb' : p.2 ≤ B) (hv1 : |v.1| ≤ 1) (hv2 : |v.2| ≤ 1) :
    |negativeUpperDD 1 x p v| ≤ (8+4*B)+(24+4*B)*((1-x)⁻¹)^2 := by
  let d := 1-x
  let c := d/2
  have hd : 0 < d := sub_pos.mpr hx1
  have hc : 0 < c := half_pos hd
  have hc1 : c ≤ 1 := by dsimp [c,d]; linarith
  have hD := upperLogGapD_bound hc hc1 (show -1 ≤ p.1-x by linarith)
  have hDD := upperLogGapDD_bound hc (p.1-x)
  have he : (c^2)⁻¹ = 4*(d⁻¹)^2 := by dsimp [c]; field_simp; ring
  rw [he] at hD hDD
  have hpa : 0 < p.1 := by linarith
  have hpb : 0 < p.2 := by linarith
  have hB : 0 ≤ B := by linarith
  have hv1sq : v.1^2 ≤ 1 := by
    nlinarith [sq_abs v.1, mul_nonneg (abs_nonneg v.1) (sub_nonneg.mpr hv1)]
  have hv2sq : v.2^2 ≤ 1 := by
    nlinarith [sq_abs v.2, mul_nonneg (abs_nonneg v.2) (sub_nonneg.mpr hv2)]
  have hquot1 : |v.1/p.1| ≤ 2 := by
    rw [abs_div,abs_of_pos hpa,div_le_iff₀ hpa]
    linarith
  have hquot2 : |v.2/p.2| ≤ 1 := by
    rw [abs_div,abs_of_pos hpb,div_le_iff₀ hpb]
    linarith
  have hq1 : |(v.1/p.1)^2| ≤ 4 := by
    rw [abs_pow]
    nlinarith [mul_nonneg (abs_nonneg (v.1/p.1)) (sub_nonneg.mpr hquot1)]
  have hq2 : |-(v.2/p.2)^2| ≤ 1 := by
    rw [abs_neg,abs_pow]
    nlinarith [mul_nonneg (abs_nonneg (v.2/p.2)) (sub_nonneg.mpr hquot2)]
  have hcross : |2*v.1*v.2/p.1| ≤ 4 := by
    rw [abs_div,abs_mul,abs_mul,abs_of_pos hpa,abs_of_nonneg (by norm_num : 0 ≤ (2:ℝ))]
    apply (div_le_iff₀ hpa).mpr
    nlinarith [mul_le_mul hv1 hv2 (abs_nonneg _) zero_le_one]
  have hscale : |p.2*(v.1/p.1)^2| ≤ 4*B := by
    rw [abs_mul,abs_of_pos hpb]
    nlinarith [mul_le_mul hb' hq1 (abs_nonneg _) hB]
  have hcrossD : |2*v.1*v.2*upperLogGapD c (p.1-x)| ≤ 24*(d⁻¹)^2 := by
    rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg (by norm_num : 0 ≤ (2:ℝ))]
    have hvv := mul_le_mul hv1 hv2 (abs_nonneg _) zero_le_one
    have hvv' : 2 * |v.1| * |v.2| ≤ 2 := by nlinarith
    have hh := mul_le_mul hvv' hD (abs_nonneg _) (by norm_num : 0 ≤ (2:ℝ))
    nlinarith
  have hdd : |(p.2-1)*v.1^2*upperLogGapDD c (p.1-x)| ≤ 4*B*(d⁻¹)^2 := by
    rw [abs_mul,abs_mul,abs_of_nonneg (sub_nonneg.mpr hb),abs_of_nonneg (sq_nonneg _)]
    have hh : (p.2-1)*v.1^2 ≤ B := by
      nlinarith [mul_le_mul (show p.2-1 ≤ B by linarith) hv1sq (sq_nonneg _) hB]
    nlinarith [mul_le_mul hh hDD (abs_nonneg _) hB]
  unfold negativeUpperDD
  change |-(v.2/p.2)^2-2*v.1*v.2/p.1+p.2*(v.1/p.1)^2+
    2*v.1*v.2*upperLogGapD c (p.1-x)+(p.2-1)*v.1^2*upperLogGapDD c (p.1-x)| ≤ _
  have h1 := abs_sub (-(v.2/p.2)^2) (2*v.1*v.2/p.1)
  have h2 := abs_add_le (-(v.2/p.2)^2-2*v.1*v.2/p.1) (p.2*(v.1/p.1)^2)
  have h3 := abs_add_le (-(v.2/p.2)^2-2*v.1*v.2/p.1+p.2*(v.1/p.1)^2)
    (2*v.1*v.2*upperLogGapD c (p.1-x))
  have h4 := abs_add_le (-(v.2/p.2)^2-2*v.1*v.2/p.1+p.2*(v.1/p.1)^2+
    2*v.1*v.2*upperLogGapD c (p.1-x)) ((p.2-1)*v.1^2*upperLogGapDD c (p.1-x))
  change _ ≤ (8+4*B)+(24+4*B)*(d⁻¹)^2
  linarith only [h1,h2,h3,h4,hq1,hq2,hcross,hscale,hcrossD,hdd]

theorem truth_inverse_square_integrable {α : ℝ} (hα : 2 < α) :
    Integrable (fun x ↦ ((1-x)⁻¹)^2) (powerBetaLaw α) := by
  have hi := Asymptotics.Endpoint.gaussian_inverse_integrable
    (show 1 < α by linarith) 2 (by simpa using hα)
  have he : scaledDistanceLaw α 1 = distanceLaw α := by
    unfold scaledDistanceLaw
    simp only [one_mul,Measure.map_id']
  rw [he,← reflected_distance_law] at hi
  rw [integrable_map_measure (by fun_prop) (by fun_prop)] at hi
  exact hi

theorem truth_inverse_square_mean {α : ℝ} (hα : 2 < α) :
    (∫ x, ((1-x)⁻¹)^2 ∂powerBetaLaw α) = α/(α-2) := by
  have hi := Asymptotics.Endpoint.gaussian_inverse_moment
    (show 1 < α by linarith) 2 (by simpa using hα)
  have he : scaledDistanceLaw α 1 = distanceLaw α := by
    unfold scaledDistanceLaw
    simp only [one_mul,Measure.map_id']
  rw [he,← reflected_distance_law,integral_map (by fun_prop) (by fun_prop)] at hi
  simpa using hi

/-- An integrable envelope for the entire normalized-endpoint box, including
trial parameters with endpoints inside the support. -/
theorem negativeUpper_integrable_envelope {α B : ℝ} (hα : 2 < α) :
    Integrable (fun x ↦ (8+4*B)+(24+4*B)*((1-x)⁻¹)^2) (powerBetaLaw α) := by
  letI := powerBetaLaw_probability (show 0 < α by linarith)
  exact (integrable_const _).add ((truth_inverse_square_integrable hα).const_mul _)

theorem truth_majorant_D {α x : ℝ} (hα : 2 < α) (hx : x < 1) (v : ℝ × ℝ) :
    negativeUpperD 1 x (1,α) v =
      v.1*((α-1)*(1-x)⁻¹-α)+v.2*(α⁻¹+log (1-x)) := by
  have h : (1-x)/2 ≤ 1-x := by linarith
  unfold negativeUpperD
  simp only [Prod.fst,Prod.snd,log_one,mul_zero,sub_zero,div_one,
    upperLogGap_eq h,upperLogGapD,if_pos h]
  ring

theorem truth_majorant_DD {α x : ℝ} (hx : x < 1) (v : ℝ × ℝ) :
    negativeUpperDD 1 x (1,α) v =
      (α-(α-1)*((1-x)⁻¹)^2)*v.1^2+
      2*((1-x)⁻¹-1)*v.1*v.2-(α⁻¹)^2*v.2^2 := by
  have h : (1-x)/2 ≤ 1-x := by linarith
  unfold negativeUpperDD
  simp only [Prod.fst,Prod.snd,div_one,upperLogGapD,upperLogGapDD,if_pos h,inv_pow]
  ring

theorem truth_majorant_mean_DD {α : ℝ} (hα : 2 < α) (v : ℝ × ℝ) :
    (∫ x, negativeUpperDD 1 x (1,α) v ∂powerBetaLaw α) =
      -(α/(α-2))*v.1^2+2/(α-1)*v.1*v.2-(α⁻¹)^2*v.2^2 := by
  letI := powerBetaLaw_probability (show 0 < α by linarith)
  have h1 := truth_inverse_integrable (show 1 < α by linarith)
  have h2 := truth_inverse_square_integrable hα
  have he : (fun x ↦ negativeUpperDD 1 x (1,α) v) =ᵐ[powerBetaLaw α]
      fun x ↦ (α-(α-1)*((1-x)⁻¹)^2)*v.1^2+
      2*((1-x)⁻¹-1)*v.1*v.2-(α⁻¹)^2*v.2^2 := by
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact truth_majorant_DD hx.2 v
  rw [integral_congr_ae he, integral_sub, integral_add,
    integral_mul_const,integral_sub (integrable_const _) (h2.const_mul _),
    integral_const_mul,truth_inverse_square_mean hα,integral_const,
    integral_mul_const,integral_mul_const,integral_const_mul,
    integral_sub h1 (integrable_const _),truth_inverse_mean (show 1 < α by linarith)]
  · simp
    field_simp [show α-1 ≠ 0 by linarith,show α-2 ≠ 0 by linarith]
    ring
  · exact ((integrable_const _).sub (h2.const_mul _)).mul_const _
  · exact (((h1.sub (integrable_const _)).const_mul _).mul_const _).mul_const _
  · exact (((integrable_const _).sub (h2.const_mul _)).mul_const _).add
      (((h1.sub (integrable_const _)).const_mul _).mul_const _ |>.mul_const _)
  · exact integrable_const _

/-- The inverse-distance/log-distance mixed moment is the first moment of an
exponential with its rate decreased by one. -/
theorem truth_inverse_log_mean {α : ℝ} (hα : 2 < α) :
    (∫ x, (1-x)⁻¹ * (-log (1-x)) ∂powerBetaLaw α) = α/(α-1)^2 := by
  have ha : 0 < α := by linarith
  have hb : 0 < α-1 := by linarith
  unfold powerBetaLaw distanceLaw
  rw [integral_map (by fun_prop) (by fun_prop),integral_map (by fun_prop) (by fun_prop)]
  simp only [Function.comp_apply,sub_sub_cancel,log_exp,neg_neg,exp_neg,inv_inv,log_inv,log_exp,neg_neg]
  change (∫ t, exp t*t ∂expMeasure α) = _
  have hpdf (r : ℝ) : expMeasure r = volume.withDensity (exponentialPDF r) := rfl
  have hm (r : ℝ) : Measurable (exponentialPDF r) :=
    (measurable_exponentialPDFReal r).ennreal_ofReal
  have ht (r : ℝ) : ∀ᵐ x ∂(volume : Measure ℝ), exponentialPDF r x < ∞ :=
    ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  rw [hpdf,integral_withDensity_eq_integral_toReal_smul (hm α) (ht α)]
  have he : (fun t ↦ (exponentialPDF α t).toReal • (exp t*t)) =
      fun t ↦ (α/(α-1))*((exponentialPDF (α-1) t).toReal • t) := by
    funext t
    by_cases ht : 0 ≤ t
    · rw [exponentialPDF_of_nonneg ht,exponentialPDF_of_nonneg ht,
        ENNReal.toReal_ofReal (by positivity),ENNReal.toReal_ofReal (by positivity)]
      simp only [smul_eq_mul]
      have hexp : exp (-(α*t))*exp t = exp (-((α-1)*t)) := by rw [← exp_add]; congr 1; ring
      rw [← mul_assoc, mul_assoc α,hexp]
      field_simp [hb.ne']
    · rw [exponentialPDF_of_neg (lt_of_not_ge ht),exponentialPDF_of_neg (lt_of_not_ge ht)]
      simp
  rw [he,integral_const_mul,← integral_withDensity_eq_integral_toReal_smul
    (hm (α-1)) (ht (α-1)),← hpdf,
    (Threshold.exponential_moments hb).2.1]
  field_simp [hb.ne']

noncomputable def negativeScore (α x : ℝ) : V :=
  !₂[(α-1)*(1-x)⁻¹-α, α⁻¹+log (1-x)]

noncomputable def negativeInformation (α : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![α/(α-2), -1/(α-1); -1/(α-1), (α⁻¹)^2]

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

theorem negativeScore_measurable (α : ℝ) : Measurable (negativeScore α) := by
  unfold negativeScore
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> simp <;> fun_prop

theorem negativeScore_inner (α x : ℝ) (v : V) :
    ⟪negativeScore α x,v⟫_ℝ =
      v 0*((α-1)*(1-x)⁻¹-α)+v 1*(α⁻¹+log (1-x)) := by
  simp [negativeScore,PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two]

theorem negativeInformation_quadratic (α : ℝ) (v : V) :
    ⟪op (negativeInformation α) v,v⟫_ℝ =
      α/(α-2)*(v 0)^2-2/(α-1)*v 0*v 1+(α⁻¹)^2*(v 1)^2 := by
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  simp [negativeInformation,Matrix.mulVec,dotProduct,Fin.sum_univ_two]
  ring

theorem negativeScore_projection_moments {α : ℝ} (hα : 2 < α) (v : V) :
    MemLp (fun x ↦ ⟪negativeScore α x,v⟫_ℝ) 2 (powerBetaLaw α) ∧
    (∫ x, ⟪negativeScore α x,v⟫_ℝ ∂powerBetaLaw α) = 0 ∧
    Var[fun x ↦ ⟪negativeScore α x,v⟫_ℝ;powerBetaLaw α] =
      ⟪op (negativeInformation α) v,v⟫_ℝ := by
  letI := powerBetaLaw_probability (show 0 < α by linarith)
  let U (x : ℝ) := (1-x)⁻¹
  let T (x : ℝ) := -log (1-x)
  have hU : MemLp U 2 (powerBetaLaw α) :=
    (memLp_two_iff_integrable_sq (by dsimp [U]; fun_prop)).mpr
      (truth_inverse_square_integrable hα)
  obtain ⟨hT,hTm,hTv⟩ := logDistance_moments (show 0 < α by linarith)
  have hUm : ∫ x,U x ∂powerBetaLaw α = α/(α-1) := truth_inverse_mean (by linarith)
  have hUv : Var[U;powerBetaLaw α] = α/(α-2)-(α/(α-1))^2 := by
    rw [variance_eq_sub hU,hUm]
    exact congrArg (fun z : ℝ ↦ z-(α/(α-1))^2) (truth_inverse_square_mean hα)
  have hcov : cov[U,T;powerBetaLaw α] = α/(α-1)^2-α/(α-1)*α⁻¹ := by
    rw [covariance_eq_sub hU hT,hUm]
    change (∫ x, (1-x)⁻¹ * (-log (1-x)) ∂powerBetaLaw α) -
      α/(α-1)*(∫ x, -log (1-x) ∂powerBetaLaw α) = _
    rw [truth_inverse_log_mean hα,hTm]
  let A := v 0*(α-1)
  let B := -v 1
  let C := -(v 0)*α+v 1*α⁻¹
  let f (x : ℝ) := A*U x+B*T x+C
  have he : (fun x ↦ ⟪negativeScore α x,v⟫_ℝ) = f := by
    funext x
    rw [negativeScore_inner]
    dsimp [f,A,B,C,U,T]
    ring
  have hA : MemLp (fun x ↦ A*U x) 2 (powerBetaLaw α) := hU.const_mul A
  have hB : MemLp (fun x ↦ B*T x) 2 (powerBetaLaw α) := hT.const_mul B
  have hf : MemLp f 2 (powerBetaLaw α) := (hA.add hB).add (memLp_const C)
  rw [he]
  refine ⟨hf,?_,?_⟩
  · change (∫ x, ((fun z ↦ A*U z)+(fun z ↦ B*T z)) x+C ∂powerBetaLaw α) = 0
    rw [integral_add ((hA.add hB).integrable (by norm_num)) (integrable_const _)]
    simp only [Pi.add_apply]
    rw [integral_add (hA.integrable (by norm_num)) (hB.integrable (by norm_num)),
      integral_const_mul,integral_const_mul,hUm,integral_const]
    simp only [probReal_univ,one_smul]
    change A*(α/(α-1))+B*(∫ x, -log (1-x) ∂powerBetaLaw α)+C = 0
    rw [hTm]
    dsimp [A,B,C]
    field_simp [show α-1 ≠ 0 by linarith,show α ≠ 0 by linarith]
    <;> ring
  · change Var[fun x ↦ ((fun z ↦ A*U z)+(fun z ↦ B*T z)) x+C;powerBetaLaw α] = _
    rw [variance_add_const (hA.add hB).aestronglyMeasurable,variance_add hA hB,
      variance_const_mul,variance_const_mul,hUv,covariance_const_mul_left,
      covariance_const_mul_right,hcov,negativeInformation_quadratic]
    change A^2*(α/(α-2)-(α/(α-1))^2)+
      2*(A*(B*(α/(α-1)^2-α/(α-1)*α⁻¹)))+B^2*Var[T;powerBetaLaw α] = _
    rw [show Var[T;powerBetaLaw α] = (α^2)⁻¹ from hTv]
    dsimp [A,B]
    field_simp [show α-1 ≠ 0 by linarith,show α-2 ≠ 0 by linarith,show α ≠ 0 by linarith]
    <;> ring

/-- The two score coordinates are independent modulo constants: differentiating
on the distance support gives a linear polynomial in the distance. -/
theorem negativeScore_constant {α : ℝ} (hα : 2 < α) (v : V) (c : ℝ)
    (h : (fun x ↦ ⟪negativeScore α x,v⟫_ℝ) =ᵐ[powerBetaLaw α] fun _ ↦ c) :
    v=0 := by
  have hm : Measurable (fun x ↦ ⟪negativeScore α x,v⟫_ℝ) := by
    simp_rw [negativeScore_inner]
    fun_prop
  have hae := truth_ae_eq_reflected (show 1 < α by linarith) hm measurable_const h
  let F (d : ℝ) := v 0*((α-1)*d⁻¹-α)+v 1*(α⁻¹+log d)
  have he : (fun d ↦ ⟪negativeScore α (1-d),v⟫_ℝ) = F := by
    funext d
    rw [negativeScore_inner,sub_sub_cancel]
  rw [he] at hae
  have hD (d : ℝ) (hd : 0 < d) :
      HasDerivAt F (-v 0*(α-1)/d^2+v 1/d) d := by
    have hh := (((((hasDerivAt_id d).inv hd.ne').const_mul (α-1)).sub_const α).const_mul (v 0)).add
      (((hasDerivAt_log hd.ne').const_add α⁻¹).const_mul (v 1))
    convert hh using 1
    · funext t; rfl
    · simp [div_eq_mul_inv]
      ring
  have hc : ContinuousOn F (Ioc (0:ℝ) 1) := fun d hd ↦
    (hD d hd.1).continuousAt.continuousWithinAt
  have heq := Measure.eqOn_Ioc_of_ae_eq volume hae hc continuousOn_const
  have hzero (d : ℝ) (hd : d∈Ioo (0:ℝ) 1) : -v 0*(α-1)+v 1*d=0 := by
    have hconst : F =ᶠ[𝓝 d] fun _ ↦ c := by
      filter_upwards [Ioo_mem_nhds hd.1 hd.2] with z hz
      exact heq ⟨hz.1,hz.2.le⟩
    have hh := (hD d hd.1).congr_of_eventuallyEq hconst.symm
    have hz : -v 0*(α-1)/d^2+v 1/d = 0 := hh.unique (hasDerivAt_const d c)
    field_simp [hd.1.ne'] at hz
    linarith
  have h1 := hzero (1/2) (by norm_num : (1/2:ℝ)∈Ioo 0 1)
  have h2 := hzero (1/3) (by norm_num : (1/3:ℝ)∈Ioo 0 1)
  have hv1 : v 1=0 := by linarith
  have hv0 : v 0=0 := by
    rw [hv1,zero_mul,add_zero] at h1
    exact neg_eq_zero.mp ((mul_eq_zero.mp h1).resolve_right (by linarith))
  ext i
  fin_cases i
  · exact hv0
  · exact hv1

theorem negativeInformation_posDef {α : ℝ} (hα : 2 < α) :
    (negativeInformation α).PosDef := by
  letI := powerBetaLaw_probability (show 0 < α by linarith)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    fin_cases i <;> fin_cases j <;> simp [negativeInformation,Matrix.conjTranspose_apply]
  intro x hx
  let v : V := WithLp.toLp 2 x
  obtain ⟨hl,_,hv⟩ := negativeScore_projection_moments hα v
  suffices hpos : 0 < Var[fun y ↦ ⟪negativeScore α y,v⟫_ℝ;powerBetaLaw α] by
    rw [hv,real_inner_comm,Matrix.inner_toEuclideanCLM] at hpos
    simpa [v] using hpos
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hh := ae_eq_integral_of_variance_eq_zero hl hzero
  exact hx (congrArg WithLp.ofLp (negativeScore_constant hα v _ hh))

theorem negativeScoreMoments {α : ℝ} (hα : 2 < α) :
    ScoreMoments (powerBetaLaw α) (negativeScore α) (negativeInformation α) :=
  ⟨negativeInformation_posDef hα,negativeScore_measurable α,
    fun v ↦ (negativeScore_projection_moments hα v).1,
    fun v ↦ (negativeScore_projection_moments hα v).2.1,
    fun v ↦ (negativeScore_projection_moments hα v).2.2⟩

noncomputable def negativeVH (p : V) (x : ℝ) (q h : V) : ℝ :=
  if x<1 then negativeUpperDD 1 x (Lomax.toPair q) (Lomax.toPair h) else 0

noncomputable def negativeVUpper (p : V) (x : ℝ) (q : V) : ℝ :=
  negativeUpper 1 x (Lomax.toPair q)

def negativeVectorDomain : Set V := {p | 0<p 0 ∧ 1<p 1}

theorem negativeVH_smul (p : V) (x : ℝ) (q h : V) (t : ℝ) :
    negativeVH p x q (t • h)=t^2*negativeVH p x q h := by
  unfold negativeVH
  split_ifs
  · unfold negativeUpperDD Lomax.toPair
    simp only [Prod.fst,Prod.snd,PiLp.smul_apply,smul_eq_mul]
    ring
  · ring

theorem negativeVH_continuousOn (p : V) (x : ℝ) :
    ContinuousOn (fun v : V × V ↦ negativeVH p x v.1 v.2)
      (negativeVectorDomain ×ˢ (univ : Set V)) := by
  by_cases hx : x<1
  · let f (v : V × V) := (Lomax.toPair v.1,Lomax.toPair v.2)
    have hc : Continuous (Lomax.toPair : V → ℝ × ℝ) :=
      (PiLp.continuous_apply 2 _ 0).prodMk (PiLp.continuous_apply 2 _ 1)
    have hf : Continuous f := (hc.comp continuous_fst).prodMk (hc.comp continuous_snd)
    have hmaps : MapsTo f (negativeVectorDomain ×ˢ (univ : Set V))
        {z : (ℝ × ℝ) × (ℝ × ℝ) | 0<z.1.1 ∧ 0<z.1.2} := by
      intro z hz
      exact ⟨hz.1.1,zero_lt_one.trans hz.1.2⟩
    have hh := (negativeUpperDD_continuousOn hx).comp hf.continuousOn hmaps
    simpa only [negativeVH,if_pos hx,f,Function.comp_def] using hh
  · simp only [negativeVH,if_neg hx]
    exact continuousOn_const

theorem negativeVH_measurable (p q h : V) :
    Measurable (fun x ↦ negativeVH p x q h) := by
  exact (negativeUpperDD_measurable 1 (Lomax.toPair q) (Lomax.toPair h)).ite
    measurableSet_Iio measurable_const

theorem negativeVH_mean {p : V} (hp : p 0=1 ∧ 2<p 1) (h : V) :
    (∫ x, negativeVH p x p h ∂powerBetaLaw (p 1)) =
      -⟪op (negativeInformation (p 1)) h,h⟫_ℝ := by
  have he : (fun x ↦ negativeVH p x p h) =ᵐ[powerBetaLaw (p 1)]
      fun x ↦ negativeUpperDD 1 x (1,p 1) (Lomax.toPair h) := by
    filter_upwards [powerBetaLaw_support (show 0<p 1 by linarith [hp.2])] with x hx
    simp [negativeVH,hx.2,Lomax.toPair,hp.1]
  rw [integral_congr_ae he,truth_majorant_mean_DD hp.2,negativeInformation_quadratic]
  unfold Lomax.toPair
  dsimp
  ring

theorem negativeVH_local_envelope {p : V} (hp : p 0=1 ∧ 2<p 1) :
    ∃ ρ>0, Metric.closedBall p ρ ⊆ negativeVectorDomain ∧
      ∃ E : ℝ → ℝ, Integrable E (powerBetaLaw (p 1)) ∧
        ∀ᵐ x ∂powerBetaLaw (p 1), ∀ q∈Metric.closedBall p ρ, ∀ h : V, ‖h‖≤1 →
          ‖negativeVH p x q h‖≤E x := by
  let ρ := min (1/2:ℝ) ((p 1-1)/2)
  let B := p 1+1
  have hρ : 0<ρ := lt_min (by norm_num) (by linarith [hp.2])
  have hbox (q : V) (hq : q∈Metric.closedBall p ρ) :
      1/2≤q 0 ∧ q 0≤3/2 ∧ 1<q 1 ∧ q 1≤B := by
    have hh (i : Fin 2) : |q i-p i|≤ρ :=
      (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    have h0 := abs_le.mp (hh 0)
    have h1 := abs_le.mp (hh 1)
    have hr0 : ρ≤1/2 := min_le_left _ _
    have hr1 : ρ≤(p 1-1)/2 := min_le_right _ _
    dsimp [B]
    refine ⟨?_,?_,?_,?_⟩ <;> linarith [hp.1,hp.2,h0.1,h0.2,h1.1,h1.2]
  refine ⟨ρ,hρ,fun q hq ↦ ⟨by linarith [(hbox q hq).1],(hbox q hq).2.2.1⟩,
    _,negativeUpper_integrable_envelope (B:=B) hp.2,?_⟩
  filter_upwards [powerBetaLaw_support (show 0<p 1 by linarith [hp.2])] with x hx
  intro q hq h hh
  obtain ⟨ha,ha',hb,hb'⟩ := hbox q hq
  have hv (i : Fin 2) : |h i|≤1 := (PiLp.norm_apply_le h i).trans hh
  rw [Real.norm_eq_abs,negativeVH,if_pos hx.2]
  exact negativeUpperDD_bound hx.1.le hx.2 ha ha' hb.le hb' (hv 0) (hv 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem negative_vector_curvature_lln {p : V} (hp : p 0=1 ∧ 2<p 1)
    (s : IIDSample P (powerBetaLaw (p 1))) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Metric.closedBall p r ⊆ negativeVectorDomain ∧
      ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈Metric.closedBall p r, ∀ h : V,
        |empiricalMean s (fun k ↦ negativeVH p k q h) n w +
          ⟪op (negativeInformation (p 1)) h,h⟫_ℝ| ≤ ε*‖h‖^2 := by
  let := powerBetaLaw_probability (show 0<p 1 by linarith [hp.2])
  obtain ⟨ρ,hρ,hKD,E,hi,hbound⟩ := negativeVH_local_envelope hp
  let K := Metric.closedBall p ρ
  let S := K ×ˢ Metric.closedBall (0:V) 1
  have hS : IsCompact S := (isCompact_closedBall _ _).prod (isCompact_closedBall _ _)
  let : CompactSpace S := isCompact_iff_compactSpace.mp hS
  let : Nonempty S := ⟨⟨(p,0),⟨Metric.mem_closedBall_self hρ.le,Metric.mem_closedBall_self zero_le_one⟩⟩⟩
  let f (k : ℝ) (v : S) := negativeVH p k v.1.1 v.1.2
  have hSD : S ⊆ negativeVectorDomain ×ˢ (univ : Set V) := fun _ hv ↦ ⟨hKD hv.1,mem_univ _⟩
  have hfc : ∀ k, Continuous (f k) := fun k ↦ ((negativeVH_continuousOn p k).mono hSD).domRestrict
  have hfm : ∀ v, Measurable (fun k ↦ f k v) := fun v ↦ negativeVH_measurable p v.1.1 v.1.2
  have hb : ∀ᵐ k ∂powerBetaLaw (p 1), ∀ v : S, ‖f k v‖≤E k := by
    filter_upwards [hbound] with x hx
    intro v
    exact hx v.1.1 v.2.1 v.1.2 (by simpa [Metric.mem_closedBall,dist_zero_right] using v.2.2)
  let M (v : S) := ∫ k,f k v ∂powerBetaLaw (p 1)
  have hMc : Continuous M := continuous_of_dominated (bound:=E)
    (fun v ↦ (hfm v).aestronglyMeasurable) (fun v ↦ hb.mono fun x hx ↦ hx v)
    hi (ae_of_all _ hfc)
  obtain ⟨d,hd,hclose⟩ := Metric.uniformContinuous_iff.mp (CompactSpace.uniformContinuous_of_continuous hMc) (ε/2) (by positivity)
  let r := min ρ (d/2)
  have hr : 0<r := lt_min hρ (by positivity)
  have hrsub : Metric.closedBall p r ⊆ K := Metric.closedBall_subset_closedBall (min_le_left _ _)
  let A (k : ℝ) : C(S,ℝ) := ⟨f k,hfc k⟩
  let B : C(S,ℝ) := ⟨M,hMc⟩
  let D (n : ℕ) (w : Ω) := empiricalMean s A n w-B
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ ‖D n w‖<ε/2}
  have hm : Measurable A := ContinuousMap.measurable_iff_eval.mpr hfm
  have hA : Integrable A (powerBetaLaw (p 1)) := hi.mono' hm.aestronglyMeasurable
    (hb.mono fun x hx ↦ (ContinuousMap.norm_le _ ((norm_nonneg _).trans (hx (Classical.choice inferInstance)))).mpr hx)
  have heval (n : ℕ) (w : Ω) (v : S) :
      D n w v=empiricalMean s (fun k ↦ f k v) n w-M v := by
    let ev : C(S,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ v
    change ev (D n w)=_
    simp only [D,empiricalMean,map_sub,map_sum,map_smul]
    rfl
  refine ⟨r,hr,hrsub.trans hKD,G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0<n
      · have hD : AEMeasurable (D n) P :=
          ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
            (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹).sub_const B
        simpa [G,hn,← Set.ofPred_and] using nullMeasurableSet_lt hD.norm aemeasurable_const
      · simp [G,hn]
    · have hmean : (∫ k,A k ∂powerBetaLaw (p 1))=B := by
        ext v
        let ev : C(S,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ v
        exact (ev.integral_comp_comm hA).symm
      filter_upwards [s.empiricalMean_tendsto_ae hm hA] with w hw
      rw [hmean] at hw
      filter_upwards [eventually_gt_atTop (0:ℕ),Metric.tendsto_nhds.mp hw (ε/2) (by positivity)] with n hn hn'
      exact ⟨hn,by simpa [D,dist_eq_norm] using hn'⟩
  · intro n w hw
    refine ⟨hw.1,?_⟩
    intro q hq h
    have hqK := hrsub hq
    have hqD := hKD hqK
    have hu (u : V) (hu : ‖u‖≤1) :
        |empiricalMean s (fun k ↦ negativeVH p k q u) n w+
          ⟪op (negativeInformation (p 1)) u,u⟫_ℝ| ≤ ε := by
      let v : S := ⟨(q,u),⟨hqK,by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      let v₀ : S := ⟨(p,u),⟨Metric.mem_closedBall_self hρ.le,
        by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      have hd' : dist v v₀<d := by
        change dist (q,u) (p,u)<d
        rw [Prod.dist_eq,dist_self,max_eq_left (dist_nonneg)]
        exact (Metric.mem_closedBall.mp hq).trans_lt ((min_le_right _ _).trans_lt (by linarith))
      have hm' := hclose hd'
      have hM : M v₀ = -⟪op (negativeInformation (p 1)) u,u⟫_ℝ := negativeVH_mean hp u
      have hD := ContinuousMap.norm_coe_le_norm (D n w) v
      rw [heval] at hD
      change |empiricalMean s (fun k ↦ negativeVH p k q u) n w-M v|≤‖D n w‖ at hD
      rw [Real.dist_eq,hM] at hm'
      rw [sub_neg_eq_add] at hm'
      have htri := abs_add_le (empiricalMean s (fun k ↦ negativeVH p k q u) n w-M v)
        (M v+⟪op (negativeInformation (p 1)) u,u⟫_ℝ)
      have hh := hw.2
      rw [show empiricalMean s (fun k ↦ negativeVH p k q u) n w-M v+
        (M v+⟪op (negativeInformation (p 1)) u,u⟫_ℝ)=empiricalMean s (fun k ↦ negativeVH p k q u) n w+⟪op (negativeInformation (p 1)) u,u⟫_ℝ by ring] at htri
      linarith
    by_cases hh : h=0
    · subst h
      have hz (k : ℝ) : negativeVH p k q 0=0 := by
        simpa using negativeVH_smul p k q (0:V) 0
      simp [hz,empiricalMean]
    · let u := ‖h‖⁻¹ • h
      have hn : 0<‖h‖ := norm_pos_iff.mpr hh
      have hu' : ‖u‖≤1 := by
        unfold u
        rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hn.le),inv_mul_cancel₀ hn.ne']
      have he : h=‖h‖ • u := by unfold u; rw [smul_smul,mul_inv_cancel₀ hn.ne',one_smul]
      have hb' := hu u hu'
      have hmean : empiricalMean s (fun k ↦ negativeVH p k q h) n w =
          ‖h‖^2*empiricalMean s (fun k ↦ negativeVH p k q u) n w := by
        unfold empiricalMean
        rw [show (fun k ↦ negativeVH p k q h) = fun k ↦ ‖h‖^2*negativeVH p k q u by
          funext k; conv_lhs => rw [he]; rw [negativeVH_smul p k q]]
        rw [← Finset.mul_sum]
        simp [smul_eq_mul]
        ring
      have hi : ⟪op (negativeInformation (p 1)) h,h⟫_ℝ =
          ‖h‖^2*⟪op (negativeInformation (p 1)) u,u⟫_ℝ := by
        conv_lhs => rw [he]
        rw [map_smul,real_inner_smul_left,real_inner_smul_right]
        ring
      rw [hmean,hi,← mul_add,abs_mul,abs_of_nonneg (sq_nonneg _)]
      nlinarith [mul_le_mul_of_nonneg_left hb' (sq_nonneg ‖h‖)]

theorem negative_vector_relative_expansion {p : V} (hp : p 0=1 ∧ 2<p 1)
    (s : IIDSample P (powerBetaLaw (p 1))) {r ε : ℝ} (hr : 0<r) (hε : 0≤ε)
    (hsub : Metric.closedBall p r ⊆ negativeVectorDomain)
    {n : ℕ} (hn : 0<n) (w : Ω)
    (hobs : ∀ i∈Finset.range n, s.obs i w<1)
    (hcurv : ∀ q∈Metric.closedBall p r, ∀ h : V,
      |empiricalMean s (fun k ↦ negativeVH p k q h) n w+
        ⟪op (negativeInformation (p 1)) h,h⟫_ℝ|≤ε*‖h‖^2)
    (θ : V) (hθ : θ∈Metric.closedBall p r) :
    let a := Real.sqrt (n:ℝ) • (θ-p)
    let u := normalizedScore s (negativeScore (p 1)) n w
    |(sampleLogLikelihood s (negativeVUpper p) n w p-sampleLogLikelihood s (negativeVUpper p) n w θ)-
      (⟪op (negativeInformation (p 1)) a,a⟫_ℝ/2-⟪u,a⟫_ℝ)|≤ε*‖a‖^2 := by
  dsimp only
  let h := θ-p
  let f (t : ℝ) := empiricalMean s (fun k ↦ negativeVUpper p k (p+t • h)) n w
  let g (t : ℝ) := empiricalMean s (fun x ↦ negativeUpperD 1 x (Lomax.toPair (p+t • h)) (Lomax.toPair h)) n w
  let H (t : ℝ) := empiricalMean s (fun k ↦ negativeVH p k (p+t • h) h) n w
  let c := -⟪op (negativeInformation (p 1)) h,h⟫_ℝ
  have htmem (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : p+t • h∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left,norm_smul,Real.norm_of_nonneg ht.1]
    have hθ' : ‖h‖≤r := by simpa [h,dist_eq_norm] using Metric.mem_closedBall.mp hθ
    exact (mul_le_of_le_one_left (norm_nonneg _) ht.2).trans hθ'
  have hf (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt f (g t) t := by
    unfold f g empiricalMean
    have hD (i : ℕ) (hi : i∈Finset.range n) :
        HasDerivAt (fun u : ℝ ↦ negativeVUpper p (s.obs i w) (p+u • h))
          (negativeUpperD 1 (s.obs i w) (Lomax.toPair (p+t • h)) (Lomax.toPair h)) t := by
      have hp' := hsub (htmem t ht)
      exact negativeUpper_line_deriv (hobs i hi)
        (Lomax.toPair p) (Lomax.toPair h) t hp'.1 (zero_lt_one.trans hp'.2)
    exact (HasDerivAt.fun_sum hD).const_mul (n:ℝ)⁻¹
  have hg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt g (H t) t := by
    unfold g H empiricalMean
    have hD (i : ℕ) (hi : i∈Finset.range n) :
        HasDerivAt (fun u : ℝ ↦ negativeUpperD 1 (s.obs i w) (Lomax.toPair (p+u • h)) (Lomax.toPair h))
          (negativeVH p (s.obs i w) (p+t • h) h) t := by
      rw [negativeVH,ite_eq_left (hobs i hi)]
      have hp' := hsub (htmem t ht)
      exact negativeUpperD_line_deriv (hobs i hi)
        (Lomax.toPair p) (Lomax.toPair h) t hp'.1 (zero_lt_one.trans hp'.2)
    exact (HasDerivAt.fun_sum hD).const_mul (n:ℝ)⁻¹
  have hb (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : |H t-c|≤ε*‖h‖^2 := by
    simpa [H,c,sub_neg_eq_add] using hcurv (p+t • h) (htmem t ht) h
  have hrem := MovingSupport.scalar_segment_remainder (mul_nonneg hε (sq_nonneg _)) hf hg hb
  have hf1 : f 1=empiricalMean s (fun k ↦ negativeVUpper p k θ) n w := by
    unfold f h
    rw [one_smul,add_sub_cancel]
  have hf0 : f 0=empiricalMean s (fun k ↦ negativeVUpper p k p) n w := by simp [f]
  have hg0 : g 0=(n:ℝ)⁻¹*⟪∑ i∈Finset.range n,negativeScore (p 1) (s.obs i w),h⟫_ℝ := by
    unfold g empiricalMean
    simp only [zero_smul,add_zero]
    rw [sum_inner,smul_eq_mul]
    congr 1
    apply Finset.sum_congr rfl
    intro i hi
    have he : Lomax.toPair p = (1,p 1) := by simp [Lomax.toPair,hp.1]
    rw [he,truth_majorant_D hp.2 (hobs i hi),negativeScore_inner]
    rfl
  rw [hf1,hf0,hg0] at hrem
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hnR
  have hs2 := Real.sq_sqrt hnR.le
  have hscaled := mul_le_mul_of_nonneg_left hrem hnR.le
  have hscaled' : |(n:ℝ)*(empiricalMean s (fun k ↦ negativeVUpper p k θ) n w-empiricalMean s (fun k ↦ negativeVUpper p k p) n w-(n:ℝ)⁻¹*⟪∑ i∈Finset.range n,negativeScore (p 1) (s.obs i w),h⟫_ℝ-c/2)| ≤ (n:ℝ)*(ε*‖h‖^2) := by
    rw [abs_mul,abs_of_nonneg hnR.le]
    exact hscaled
  have he : (n:ℝ)*(empiricalMean s (fun k ↦ negativeVUpper p k θ) n w-
      empiricalMean s (fun k ↦ negativeVUpper p k p) n w-
      (n:ℝ)⁻¹*⟪∑ i∈Finset.range n,negativeScore (p 1) (s.obs i w),h⟫_ℝ-c/2) =
      -(sampleLogLikelihood s (negativeVUpper p) n w p-sampleLogLikelihood s (negativeVUpper p) n w θ-
        (⟪op (negativeInformation (p 1)) (Real.sqrt (n:ℝ) • h),Real.sqrt (n:ℝ) • h⟫_ℝ/2-
          ⟪normalizedScore s (negativeScore (p 1)) n w,Real.sqrt (n:ℝ) • h⟫_ℝ)) := by
    unfold empiricalMean sampleLogLikelihood normalizedScore c
    rw [map_smul,real_inner_smul_left,real_inner_smul_right,
      real_inner_smul_left,real_inner_smul_right]
    simp only [smul_eq_mul]
    field_simp [hnR.ne',hs.ne']
    rw [hs2]
    ring
  rw [he,abs_neg] at hscaled'
  rw [norm_smul,Real.norm_of_nonneg hs.le]
  have he' : (Real.sqrt (n:ℝ)*‖h‖)^2=n*‖h‖^2 := by rw [mul_pow,hs2]
  rw [he']
  exact hscaled'.trans_eq (by ring)

noncomputable def negativeVectorDensity (x : ℝ) (q : V) : ℝ :=
  density x (q 0/q 1) (-1/q 1)

theorem negativeVectorDensity_pos {x : ℝ} {q : V}
    (hq : q∈negativeVectorDomain) (hx : 0≤x) (hclear : x<q 0) :
    0<negativeVectorDensity x q := by
  unfold negativeVectorDensity
  rw [density_chart hq.1 hq.2 hx hclear]
  exact mul_pos (div_pos (zero_lt_one.trans hq.2) hq.1) (Real.rpow_pos_of_pos (div_pos (sub_pos.mpr hclear) hq.1) _)

theorem negativeVectorDensity_feasible {x : ℝ} {q : V}
    (hq : q∈negativeVectorDomain) (h : 0<negativeVectorDensity x q) :
    x<q 0 := by
  by_contra! hx
  have ha : 0<q 0 := hq.1
  have hb : 0<q 1 := zero_lt_one.trans hq.2
  have hξ : -1 < -1/q 1 := by
    apply (lt_div_iff₀ hb).mpr
    linarith [hq.2]
  have he : 1+(-1/q 1)*x/(q 0/q 1)=(q 0-x)/q 0 := by
    field_simp [ha.ne',hb.ne']; ring
  have hh : ¬0<1+(-1/q 1)*x/(q 0/q 1) := by
    rw [he]
    exact not_lt.mpr (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hx) ha.le)
  have hz : -1/q 1 ≠ 0 := div_ne_zero (by norm_num) hb.ne'
  have hcontact : ¬(-1/q 1 = -1 ∧ x=q 0/q 1) := fun h ↦ hξ.ne' h.1
  unfold negativeVectorDensity density at h
  split_ifs at h with hd <;> simp_all

theorem negative_oracle_clearance {α : ℝ} (hα : 2<α)
    (s : IIDSample P (powerBetaLaw α)) {b : ℕ → Ω → V}
    (hb : BoundedInProbability P b) :
    Tendsto (fun n : ℕ ↦ P {w | ¬∀ i : Fin n,
      (1-s.obs i w)/2 ≤ 1+(Real.sqrt (n:ℝ))⁻¹*b n w 0-s.obs i w}) atTop (𝓝 0) := by
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have hη' : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hb (η/2) hη'
  have hF := Asymptotics.Endpoint.regular_feasibility hα s (-(2*R+1))
  have hF' : Tendsto (fun n : ℕ ↦ P {w | ¬∀ i : Fin n,
      s.obs i w < 1+(-(2*R+1))/Real.sqrt (n:ℝ)}) atTop (𝓝 0) := by
    have hh := ENNReal.continuous_ofReal.continuousAt.tendsto.comp hF
    simpa [Asymptotics.Endpoint.regularRate,Function.comp_def,measureReal_def,
      ENNReal.ofReal_toReal (measure_ne_top _ _)] using hh
  filter_upwards [hRt,hF'.eventually (Iio_mem_nhds hη'),eventually_gt_atTop (0:ℕ)] with n hn hf hnpos
  have hsub : {w | ¬∀ i : Fin n,
      (1-s.obs i w)/2 ≤ 1+(Real.sqrt (n:ℝ))⁻¹*b n w 0-s.obs i w} ⊆
      {w | R<‖b n w‖} ∪ {w | ¬∀ i : Fin n,
        s.obs i w < 1+(-(2*R+1))/Real.sqrt (n:ℝ)} := by
    intro w hw
    by_contra h
    have hnorm : ‖b n w‖≤R := le_of_not_gt fun hh ↦ h (Or.inl hh)
    have hobs : ∀ i : Fin n, s.obs i w<1+(-(2*R+1))/Real.sqrt (n:ℝ) :=
      not_not.mp fun hh ↦ h (Or.inr hh)
    apply hw
    intro i
    have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hnpos)
    have hh : -R ≤ b n w 0 := by
      have hh := (PiLp.norm_apply_le (b n w) 0).trans hnorm
      exact (abs_le.mp hh).1
    have h₁ := mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr hs.le)
    have h₂ := hobs i
    rw [div_eq_inv_mul] at h₂
    have h₃ := inv_pos.mpr hs
    nlinarith
  calc
    _ ≤ P ({w | R<‖b n w‖} ∪ {w | ¬∀ i : Fin n,
          s.obs i w < 1+(-(2*R+1))/Real.sqrt (n:ℝ)}) := measure_mono hsub
    _ ≤ P {w | R<‖b n w‖}+P {w | ¬∀ i : Fin n,
          s.obs i w < 1+(-(2*R+1))/Real.sqrt (n:ℝ)} := measure_union_le _ _
    _ < η := by simpa [ENNReal.add_halves] using ENNReal.add_lt_add hn hf

private theorem negative_good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n∩H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

/-- Chart likelihood on all positive endpoints and powers above one. -/
noncomputable def negativeChartLikelihood {n : ℕ} (x : Fin n → ℝ) (q : V) :=
  ∏ i, negativeVectorDensity (x i) q

def NegativeChartFits {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω V) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ negativeVectorDomain ∧
    IsMaxOn (negativeChartLikelihood (fun i : Fin n ↦ s.obs i ω))
      negativeVectorDomain (m.estimate n ω))}) atTop (𝓝 0)

/-- Negative-shape regular joint Gaussian limit in the unit endpoint chart.
The maximum need not have root-n clearance; only the quadratic oracle does. -/
theorem negative_chart_mle_limit {p : V} (hp : p 0=1 ∧ 2<p 1)
    (s : IIDSample P (powerBetaLaw (p 1))) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate p) (hm : NegativeChartFits s m) :
    Efficient P m.estimate p (negativeInformation (p 1)) := by
  let I := negativeInformation (p 1)
  have M := negativeScoreMoments hp.2
  let u := normalizedScore s (negativeScore (p 1))
  let a := rootNError m.estimate p
  let b (n : ℕ) (w : Ω) := op I⁻¹ (u n w)
  have hCLT : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    M.inverse_information_clt s
  have hsym (x y : V) : ⟪op I x,y⟫_ℝ=⟪op I y,x⟫_ℝ :=
    (information_inner_comm M.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪op I x,x⟫_ℝ := by
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simpa using M.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp x≠0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))
  obtain ⟨k,hk,hbound⟩ := exists_quadratic_lower_bound (op I) hpos
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp M.posDef.isUnit
  have hmid (n : ℕ) (w : Ω) : op I (b n w)=u n w := by
    unfold b
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I hunit,map_one]
    rfl
  let θb (n : ℕ) (w : Ω) := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
  let C (n : ℕ) (w : Ω) (z : V) :=
    sampleLogLikelihood s (negativeVUpper p) n w p-sampleLogLikelihood s (negativeVUpper p) n w z
  let q (n : ℕ) (w : Ω) (v : V) := ⟪op I v,v⟫_ℝ/2-⟪u n w,v⟫_ℝ
  refine ⟨M.posDef,(MovingSupport.limit_of_local_comparison
    (a:=a) (b:=b) (fun n ↦ (((m.measurable_estimate n).sub_const p).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) hCLT hk
    (qa:=fun n w ↦ q n w (a n w)) (qb:=fun n w ↦ q n w (b n w))
    (Aa:=fun n w ↦ C n w (m.estimate n w)) (Ab:=fun n w ↦ C n w (θb n w)) ?_).2⟩
  intro ε hε
  obtain ⟨r,hr,hrsub,G,hG,hcurv⟩ := negative_vector_curvature_lln hp s hε
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) p<r}
  let J (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*r}
  let K (n : ℕ) : Set Ω := {w | m.estimate n w∈negativeVectorDomain ∧
    IsMaxOn (negativeChartLikelihood (fun i : Fin n ↦ s.obs i w))
      negativeVectorDomain (m.estimate n w)}
  let T : Set Ω := {w | ∀ i : ℕ, 0<s.obs i w ∧ s.obs i w<1}
  let L (n : ℕ) : Set Ω := {w | ∀ i : Fin n,
    (1-s.obs i w)/2 ≤ 1+(Real.sqrt (n:ℝ))⁻¹*b n w 0-s.obs i w}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hc) r hr
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    simpa only [J,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window
      (boundedInProbability_of_limit hCLT) (r:=fun _ ↦ r)
      ((Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).atTop_mul_const hr)
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := hm
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    have ht : ∀ᵐ w ∂P, w∈T := ae_all_iff.mpr fun i ↦
      ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0<x ∧ x<1) (by fun_prop)).mpr
        (powerBetaLaw_support (show 0<p 1 by linarith [hp.2]))
    rw [show P Tᶜ=0 from mem_ae_iff.mp ht]
    exact tendsto_const_nhds
  have hL : Tendsto (fun n ↦ P (L n)ᶜ) atTop (𝓝 0) :=
    negative_oracle_clearance hp.2 s (boundedInProbability_of_limit hCLT)
  refine ⟨fun n ↦ ((((G n∩H n)∩J n)∩K n)∩T)∩L n,
    negative_good_inter (negative_good_inter (negative_good_inter
      (negative_good_inter (negative_good_inter hG hH) hJ) hK) hT) hL,?_⟩
  intro n w hw
  obtain ⟨⟨⟨⟨⟨hwG,hwH⟩,hwJ⟩,hwK⟩,hwT⟩,hwL⟩ := hw
  obtain ⟨hn,hcurv'⟩ := hcurv n w hwG
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hθb : θb n w∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,show θb n w-p=(Real.sqrt (n:ℝ))⁻¹ • b n w by
      unfold θb; abel,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    exact (div_le_iff₀ hs).mpr (by rw [mul_comm]; exact hwJ.le)
  have hθa : m.estimate n w∈Metric.closedBall p r := Metric.mem_closedBall.mpr hwH.le
  have hbscale : Real.sqrt (n:ℝ) • (θb n w-p)=b n w := by
    unfold θb
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  have hobs : ∀ i∈Finset.range n, s.obs i w<1 := fun i _ ↦ (hwT i).2
  have haexp := negative_vector_relative_expansion hp s hr hε.le hrsub hn w hobs hcurv' _ hθa
  have hbexp := negative_vector_relative_expansion hp s hr hε.le hrsub hn w hobs hcurv' _ hθb
  dsimp only at haexp hbexp
  rw [hbscale] at hbexp
  refine ⟨quadratic_growth (op I) hsym hbound (hmid n w) (a n w),?_,?_,?_⟩
  · exact haexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · exact hbexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · have hclear (i : Fin n) : (1-s.obs i w)/2≤θb n w 0-s.obs i w := by
      have hh := hwL i
      simpa [θb,hp.1,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul] using hh
    have hbp (i : Fin n) : 0<negativeVectorDensity (s.obs i w) (θb n w) :=
      negativeVectorDensity_pos (hrsub hθb) (hwT i).1.le (by linarith [hclear i,(hwT i).2])
    have hprod := hwK.2 (hrsub hθb)
    change negativeChartLikelihood _ (θb n w) ≤ negativeChartLikelihood _ (m.estimate n w) at hprod
    have hprodpos := (Finset.prod_pos (fun i _ ↦ hbp i)).trans_le hprod
    have hap (i : Fin n) : 0<negativeVectorDensity (s.obs i w) (m.estimate n w) := by
      have hnz : negativeVectorDensity (s.obs i w) (m.estimate n w)≠0 :=
        fun he ↦ hprodpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) he)
      exact lt_of_le_of_ne (density_nonneg _ _ _) (Ne.symm hnz)
    have hlog := log_le_log (Finset.prod_pos (fun i _ ↦ hbp i)) hprod
    unfold negativeChartLikelihood at hlog
    rw [log_prod (fun i _ ↦ (hbp i).ne'),log_prod (fun i _ ↦ (hap i).ne')] at hlog
    have hB (i : Fin n) : negativeVUpper p (s.obs i w) (θb n w) =
        log (negativeVectorDensity (s.obs i w) (θb n w)) :=
      negativeUpper_eq (hwT i).1.le (hwT i).2 (hrsub hθb).1 (hrsub hθb).2 (hclear i)
    have hA (i : Fin n) : log (negativeVectorDensity (s.obs i w) (m.estimate n w)) ≤
        negativeVUpper p (s.obs i w) (m.estimate n w) :=
      negativeUpper_majorizes (hwT i).1.le (hwT i).2 (hrsub hθa).1 (hrsub hθa).2
        (negativeVectorDensity_feasible (hrsub hθa) (hap i))
    have hh := hlog.trans (Finset.sum_le_sum (fun i _ ↦ hA i))
    simp_rw [← hB] at hh
    unfold C sampleLogLikelihood
    rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
    linarith

/-- Globally invertible chart with a separate zero-shape convention. -/
noncomputable def toNegative (c : ℝ) (p : ℝ × ℝ) : V :=
  if p.2=0 then Lomax.report p else Lomax.report (-(p.1)/(c*p.2),-1/p.2)

noncomputable def fromNegative (c : ℝ) (q : V) : V :=
  if q 1=0 then q else Lomax.report (c*q 0/q 1,-1/q 1)

theorem toNegative_measurable (c : ℝ) : Measurable (toNegative c) := by
  unfold toNegative
  exact Lomax.continuous_report.measurable.ite
    (measurableSet_eq_fun measurable_snd measurable_const)
    (Lomax.continuous_report.measurable.comp (by fun_prop))

theorem fromNegative_measurable (c : ℝ) : Measurable (fromNegative c) := by
  unfold fromNegative
  exact measurable_id.ite (measurableSet_eq_fun
    (PiLp.continuous_apply 2 _ 1).measurable measurable_const)
    (Lomax.continuous_report.measurable.comp (by fun_prop))

theorem from_toNegative {c : ℝ} (hc : 0<c) (p : ℝ × ℝ) :
    fromNegative c (toNegative c p)=Lomax.report p := by
  by_cases hz : p.2=0
  · simp [toNegative,fromNegative,hz,Lomax.report]
  · rw [toNegative,if_neg hz,fromNegative,if_neg]
    · congr 1
      change (c*(-p.1/(c*p.2))/(-1/p.2),-1/(-1/p.2))=p
      apply Prod.ext
      · simp only [Prod.fst]; field_simp [hc.ne',hz]
      · simp
    · change -1/p.2≠0
      exact div_ne_zero (by norm_num) hz

theorem toNegative_truth {c α : ℝ} (hc : 0<c) (hα : 2<α) :
    toNegative c (unchart c α)=Lomax.report (1,α) := by
  have ha : α≠0 := by linarith
  unfold toNegative unchart
  rw [if_neg (div_ne_zero (by norm_num) ha)]
  congr 1
  apply Prod.ext
  · simp only [Prod.fst]; field_simp [hc.ne',ha]
  · simp

theorem toNegative_continuousAt {c : ℝ} {p : ℝ × ℝ} (hp : p.2≠0) (hc : c≠0) :
    ContinuousAt (toNegative c) p := by
  have H : ContinuousAt (fun q : ℝ × ℝ ↦ Lomax.report (-q.1/(c*q.2),-1/q.2)) p :=
    Lomax.continuous_report.continuousAt.comp
      ((continuous_fst.continuousAt.neg.div (continuous_const.mul continuous_snd).continuousAt
        (mul_ne_zero hc hp)).prodMk (continuousAt_const.div continuous_snd.continuousAt hp))
  apply H.congr_of_eventuallyEq
  filter_upwards [continuous_snd.continuousAt.eventually_ne hp] with q hq
  simp [toNegative,hq]

private theorem negative_consistent_map {E F : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [NormedAddCommGroup F] [NormedSpace ℝ F]
    {X : ℕ → Ω → E} {t : E} {f : E → F}
    (h : Consistent P X t) (hf : ContinuousAt f t) :
    Consistent P (fun n w ↦ f (X n w)) (f t) := by
  rw [Consistent,tendstoInMeasure_iff_dist] at h ⊢
  intro ε hε
  obtain ⟨δ,hδ,hδf⟩ := Metric.continuousAt_iff.mp hf ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h δ hδ)
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
    change δ ≤ dist (X n w) t
    by_contra! hh
    exact (not_lt_of_ge hw) (hδf hh))

theorem negative_chart_fits_transfer {c α : ℝ} (hc : 0<c) (hα : 2<α)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (he : scaledTruthLaw c α=fittedLaw (unchart c α))
    (hm : ProductFitsInProbability (⟨s.obs,s.independent,fun i ↦ he ▸ s.law i⟩ :
      IIDSample P (fittedLaw (unchart c α))) fitDomain m)
    (hcons : Consistent P (fun n w ↦ toNegative c (m.estimate n w)) (Lomax.report (1,α))) :
    NegativeChartFits (normalizeSample hc s)
      ⟨fun n w ↦ toNegative c (m.estimate n w),fun n ↦ (toNegative_measurable c).comp (m.measurable_estimate n)⟩ := by
  let p := Lomax.report (1,α)
  let a (n : ℕ) (w : Ω) := toNegative c (m.estimate n w)
  have hp : p∈negativeVectorDomain := ⟨by norm_num [p,Lomax.report],by simpa [p,Lomax.report] using (show 1<α by linarith)⟩
  let r := min (1/2:ℝ) ((α-1)/2)
  have hr : 0<r := lt_min (by norm_num) (by linarith)
  have hdom (z : V) (hz : dist z p<r) : z∈negativeVectorDomain := by
    have h0 := (PiLp.norm_apply_le (z-p) 0).trans_lt (by simpa [dist_eq_norm] using hz)
    have h1 := (PiLp.norm_apply_le (z-p) 1).trans_lt (by simpa [dist_eq_norm] using hz)
    change |z 0-1|<r at h0
    change |z 1-α|<r at h1
    exact ⟨by linarith [(abs_lt.mp h0).1,min_le_left (1/2:ℝ) ((α-1)/2)],
      by linarith [(abs_lt.mp h1).1,min_le_right (1/2:ℝ) ((α-1)/2)]⟩
  have hbad : Tendsto (fun n ↦ P {w | a n w∉negativeVectorDomain}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_dist.mp hcons) r hr) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ le_of_not_gt fun h ↦ hw (hdom _ h))
  unfold NegativeChartFits ProductFitsInProbability at *
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using hm.add hbad) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t :=
    {w | ¬ (m.estimate n w∈fitDomain ∧ IsMaxOn
      (fitLikelihood (fun i : Fin n ↦ s.obs i w)) fitDomain (m.estimate n w))} ∪
    {w | a n w∉negativeVectorDomain}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hh
  simp only [mem_union,mem_ofPred_eq,not_or,not_not] at hh
  apply hw
  refine ⟨hh.2,?_⟩
  intro z hz
  let x (i : Fin n) := s.obs i w/c
  let q := a n w
  have hq : q∈negativeVectorDomain := hh.2
  let R := unchart (c*z 0) (z 1)
  have hR := unchart_mem (mul_pos hc hz.1) hz.2
  have hfit := hh.1.2 hR
  have hqmap : unchart (c*q 0) (q 1)=m.estimate n w := by
    have ht := from_toNegative hc (m.estimate n w)
    change fromNegative c q=Lomax.report (m.estimate n w) at ht
    rw [fromNegative,if_neg (zero_lt_one.trans hq.2).ne'] at ht
    exact congrArg Lomax.toPair ht
  have hobs : (fun i : Fin n ↦ c*x i)=fun i : Fin n ↦ s.obs i w := by
    funext i; dsimp [x]; field_simp
  change fitLikelihood (fun i : Fin n ↦ s.obs i w) R ≤
    fitLikelihood (fun i : Fin n ↦ s.obs i w) (m.estimate n w) at hfit
  rw [← hqmap,← hobs] at hfit
  change fitLikelihood (fun i ↦ c*x i) (c*z 0/z 1,-1/z 1) ≤
    fitLikelihood (fun i ↦ c*x i) (c*q 0/q 1,-1/q 1) at hfit
  rw [mul_div_assoc,mul_div_assoc,likelihood_scale_equiv x hc (z 0/z 1,-1/z 1),
    likelihood_scale_equiv x hc (q 0/q 1,-1/q 1)] at hfit
  change fitLikelihood x (z 0/z 1,-1/z 1) ≤ fitLikelihood x (q 0/q 1,-1/q 1)
  exact (div_le_div_iff_of_pos_right (pow_pos hc n)).mp hfit

noncomputable def negativeJacobian (c : ℝ) (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![c/q 1,-c*q 0/(q 1)^2;0,1/(q 1)^2]

private theorem negative_op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : V) (i : Fin 2) :
    (op A v) i = ∑ j : Fin 2, A i j*v j := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rfl

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)

theorem fromNegative_deriv {c : ℝ} {q : V} (hq : q 1≠0) :
    HasFDerivAt (fromNegative c) (op (negativeJacobian c q)) q := by
  have hF : HasFDerivAt (fun z : V ↦ Lomax.report (c*z 0/z 1,-1/z 1))
      (op (negativeJacobian c q)) q := by
    rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
    intro i
    apply HasFDerivAt.hasFDerivWithinAt
    fin_cases i
    · change HasFDerivAt (fun z : V ↦ c*z 0/z 1) _ q
      have hf := (((pr 0).hasFDerivAt (x:=q)).const_mul c).mul
        ((hasDerivAt_inv hq).comp_hasFDerivAt q ((pr 1).hasFDerivAt (x:=q)))
      convert hf using 1
      · funext v; simp [div_eq_mul_inv]
      · ext v
        simp [negative_op_apply,negativeJacobian,Fin.sum_univ_two]
        field_simp
        ring
    · change HasFDerivAt (fun z : V ↦ -1/z 1) _ q
      have hf := ((hasDerivAt_inv hq).comp_hasFDerivAt q ((pr 1).hasFDerivAt (x:=q))).neg
      convert hf using 1
      · funext v; simp [div_eq_mul_inv]
      · ext v
        simp [negative_op_apply,negativeJacobian,Fin.sum_univ_two,div_eq_mul_inv]
  apply hF.congr_of_eventuallyEq
  filter_upwards [(PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually_ne hq] with z hz
  rw [fromNegative,if_neg hz]

theorem negativeJacobian_unit {c : ℝ} (hc : 0<c) {q : V} (hq : q 1≠0) :
    IsUnit (negativeJacobian c q) := by
  apply (Matrix.isUnit_iff_isUnit_det _).mpr
  rw [isUnit_iff_ne_zero,negativeJacobian,Matrix.det_fin_two]
  simp [hc.ne',hq]

theorem negative_targetInformation_eq {c α : ℝ} (hc : 0<c) (hα : 2<α) :
    Reparam.targetInformation (negativeJacobian c (Lomax.report (1,α)))
      (negativeInformation α)=reportedInformation (c/α) (-1/α) := by
  let A := negativeJacobian c (Lomax.report (1,α))
  let B : Matrix (Fin 2) (Fin 2) ℝ := !![α/c,α;0,α^2]
  have ha : α≠0 := by linarith
  have hA : IsUnit A := negativeJacobian_unit hc ha
  have hAB : A*B=1 := by
    ext i j
    fin_cases i <;> fin_cases j <;>
      simp [A,B,negativeJacobian,Lomax.report,Matrix.mul_apply,Fin.sum_univ_two] <;>
      field_simp [hc.ne',ha] <;> ring
  have hInv : A⁻¹=B := by
    calc
      A⁻¹ = A⁻¹*(A*B) := by rw [hAB,mul_one]
      _ = B := by rw [← mul_assoc,Matrix.nonsing_inv_mul _ ((Matrix.isUnit_iff_isUnit_det _).mp hA),one_mul]
  unfold Reparam.targetInformation
  change (A⁻¹)ᵀ*negativeInformation α*A⁻¹ = _
  rw [hInv]
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [B,negativeInformation,reportedInformation,Matrix.mul_apply,Fin.sum_univ_two] <;>
    field_simp [hc.ne',ha,show α-1≠0 by linarith,show α-2≠0 by linarith] <;> ring_nf <;> field_simp [show -2+α≠0 by linarith,show -1+α≠0 by linarith,show 2-α*3+α^2≠0 by
      have h := mul_pos (show 0<α-1 by linarith) (show 0<α-2 by linarith)
      nlinarith] <;> ring

/-- Joint regular GPD limit for negative truth shape, at any endpoint.
The fit is still over the whole scale/shape domain including zero and
positive shape, with consistency supplied by the global exclusions. -/
theorem negative_joint_mle_limit {c α : ℝ} (hc : 0<c) (hα : 2<α)
    (s : IIDSample P (fittedLaw (unchart c α))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ProductFitsInProbability s fitDomain m) :
    Consistent P m.estimate (unchart c α) ∧
      Efficient P (fun n w ↦ Lomax.report (m.estimate n w)) (Lomax.report (unchart c α))
        (reportedInformation (c/α) (-1/α)) := by
  have hp := unchart_mem hc (show 1<α by linarith)
  have hcons := fitted_consistent hp s m hm
  have ha : α≠0 := by linarith
  have hξ : (unchart c α).2≠0 := div_ne_zero (by norm_num) ha
  have hcons' := negative_consistent_map hcons (toNegative_continuousAt hξ hc.ne')
  rw [toNegative_truth hc hα] at hcons'
  have he : scaledTruthLaw c α=fittedLaw (unchart c α) := scaledTruthLaw_density hc (by linarith)
  let t : IIDSample P (scaledTruthLaw c α) := ⟨s.obs,s.independent,fun i ↦ he.symm ▸ s.law i⟩
  let z : EstimatorSequence Ω V := ⟨fun n w ↦ toNegative c (m.estimate n w),
    fun n ↦ (toNegative_measurable c).comp (m.measurable_estimate n)⟩
  have hfit : NegativeChartFits (normalizeSample hc t) z :=
    negative_chart_fits_transfer hc hα t m he hm hcons'
  let p := Lomax.report (1,α)
  have hpt : p 0=1 ∧ 2<p 1 := ⟨rfl,hα⟩
  have H := negative_chart_mle_limit hpt (normalizeSample hc t) z hcons' hfit
  have H' := Reparam.efficient_map (m:=z) (fromNegative_deriv (c:=c) (q:=p) ha)
    (fromNegative_measurable c) (negativeJacobian_unit hc (q:=p) ha) H
  have hmap : fromNegative c p=Lomax.report (unchart c α) := by
    change fromNegative c (Lomax.report (1,α)) = _
    rw [← toNegative_truth hc hα,from_toNegative hc]
  rw [hmap] at H'
  change Efficient P _ _ (Reparam.targetInformation (negativeJacobian c (Lomax.report (1,α))) (negativeInformation α)) at H'
  rw [negative_targetInformation_eq hc hα] at H'
  exact ⟨hcons,by simpa only [Function.comp_def,z,from_toNegative hc] using H'⟩

end Asymptotics.Endpoint.GPDJoint
