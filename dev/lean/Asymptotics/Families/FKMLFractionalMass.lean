module

public import Asymptotics.Families.FKMLFractionalMLE
import all Asymptotics.Confine.AffinityWindow
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Trial probability mass in the true FKML quantile coordinate

On the overlap of the two supports the derivative of the trial CDF
evaluated at the true quantile is the squared density root ratio.
Change of variables on the overlap gives a mass bound even when the
trial support extends beyond the true support.

## Deviations
The endpoint shapes and spans must be positive. There is no assertion
that the trial puts all its probability in the true support.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Real Asymptotics.AffinityWindow
namespace Asymptotics.FKMLFractional

variable {t r p u : ℝ} {q : Chart}

private theorem cdf_mono (t r : ℝ) : Monotone (cdfGap t r) :=
  fun _ _ h ↦ measureReal_mono (Iic_subset_Iic.mpr h)

theorem densityAt_measurable (t r : ℝ) (q : Chart) :
    Measurable (fun p ↦ densityAt t r p q) := by
  have hg := (measurable_gap t r).comp measurable_inside
  have hc := (cdf_mono q.2.1 q.2.2).measurable
  unfold densityAt endpointLog FKMLFractionalDensity.logDensity
  dsimp only
  apply Measurable.ite
  · exact (measurableSet_lt measurable_const (hg.add_const _)).inter
      (measurableSet_lt (hg.add_const _) measurable_const)
  · have hm := measurable_gap t r
    have hn := measurable_inside
    fun_prop
  · exact measurable_const

theorem rootRatio_measurable (t r : ℝ) (q : Chart) :
    Measurable (rootRatio (densityAt t r) (truth t r) q) :=
  ((densityAt_measurable t r q).div (densityAt_measurable t r (truth t r))).sqrt

private theorem density_formula {a b L d : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hL : 0 < L) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : gap a b u = (1 + a / b) * d / L) :
    exp (endpointLog a b L d 0) = (1+a/b)/L / jac a b u := by
  have h := hu.1
  have h' := sub_pos.mpr hu.2
  have hc : cdfGap a b (gap a b u) = u := gap_cdf_eq ha b hu
  unfold endpointLog FKMLFractionalDensity.logDensity jac
  rw [add_zero, add_zero, ← he, hc, exp_sub, exp_neg, exp_log (by positivity),
    exp_log (by positivity)]
  field_simp

private def trialArg (t r : ℝ) (q : Chart) (p : ℝ) :=
  (1+q.2.1/q.2.2)*(gap t r p+q.1.1)/spanUnits t r q

private def transport (t r : ℝ) (q : Chart) (p : ℝ) :=
  cdfGap q.2.1 q.2.2 (trialArg t r q p)

private def overlap (t r : ℝ) (q : Chart) :=
  {p | distance t r p q ∈ Ioo 0 (spanUnits t r q)}

private theorem overlap_mem (ha : 0 < q.2.1) (hb : 0 < q.2.2)
    (hL : 0 < spanUnits t r q) (hp : p ∈ Ioo (0 : ℝ) 1) (ho : p ∈ overlap t r q) :
    ∃ u ∈ Ioo (0 : ℝ) 1, gap q.2.1 q.2.2 u = trialArg t r q p := by
  apply solve_gap ha hb
  change distance t r p q ∈ Ioo _ _ at ho
  simp only [distance, inside, ite_eq_left hp] at ho
  unfold trialArg
  exact ⟨div_pos (mul_pos (by positivity) ho.1) hL, (div_lt_iff₀ hL).mpr
    (mul_lt_mul_of_pos_left ho.2 (by positivity))⟩

private theorem transport_deriv (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q)
    (hp : p ∈ Ioo (0 : ℝ) 1) (ho : p ∈ overlap t r q) :
    HasDerivAt (transport t r q) ((rootRatio (densityAt t r) (truth t r) q p)^2) p := by
  obtain ⟨u,hu,he⟩ := overlap_mem ha hb hL hp ho
  have hc : HasDerivAt (cdfGap q.2.1 q.2.2) (jac q.2.1 q.2.2 u)⁻¹ (trialArg t r q p) := by
    rw [← he]
    exact cdfGap_deriv ha _ hu
  have hd : HasDerivAt (trialArg t r q)
      ((1+q.2.1/q.2.2)*jac t r p/spanUnits t r q) p :=
    (((gap_deriv ht hp).add_const q.1.1).const_mul _).div_const _
  have h0 : 0 < 1+t/r := by positivity
  have hh := gap_inside ht hr hp
  have he0 : gap t r p = (1+t/r)*gap t r p/(1+t/r) := by field_simp
  have htruth : densityAt t r p (truth t r) = 1 / jac t r p := by
    simp only [densityAt, truth, spanUnits, inside, ite_eq_left hp, add_zero, mul_zero,
      ite_eq_left (And.intro hh.1 hh.2)]
    rw [density_formula ht hr h0 hp he0, div_self h0.ne']
  have htrial : densityAt t r p q = (1+q.2.1/q.2.2)/spanUnits t r q / jac q.2.1 q.2.2 u := by
    change distance t r p q ∈ Ioo _ _ at ho
    simp only [distance, inside, ite_eq_left hp] at ho
    simp only [densityAt, inside, ite_eq_left hp, ite_eq_left (And.intro ho.1 ho.2)]
    exact density_formula ha hb hL hu he
  convert hc.comp p hd using 1
  · rfl
  unfold rootRatio
  rw [sq_sqrt (div_nonneg (density_nonneg _ _ _ _) (truth_pos ht hr p).le), htruth, htrial]
  simp only [div_eq_mul_inv, one_mul, inv_inv]
  ring

private theorem transport_mono (ht : 0 < t) (ha : 0 < q.2.1)
    (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q) :
    MonotoneOn (transport t r q) (Ioo 0 1) := by
  intro x hx y hy h
  exact cdf_mono _ _ (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left
    (add_le_add_left ((gap_strictMonoOn ht r).monotoneOn hx hy h) _) (by positivity)) hL.le)

private theorem mass (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q)
    {s : Set ℝ} (hs : MeasurableSet s) (hs' : s ⊆ Ioo 0 1)
    {a b : ℝ} (hab : a ≤ b) (hsub : ∀ x ∈ s, transport t r q x ∈ Icc a b) :
    IntegrableOn (fun p ↦ (rootRatio (densityAt t r) (truth t r) q p)^2) s ∧
    (∫ p in s, (rootRatio (densityAt t r) (truth t r) q p)^2) ≤ b-a := by
  let f := fun p ↦ (rootRatio (densityAt t r) (truth t r) q p)^2
  have ho : MeasurableSet (overlap t r q) :=
    (((measurable_gap t r).comp measurable_inside).add_const q.1.1) measurableSet_Ioo
  have hzero (p : ℝ) (hp : p ∉ overlap t r q) : f p = 0 := by
    change ¬(0 < gap t r (inside p)+q.1.1 ∧ gap t r (inside p)+q.1.1 < spanUnits t r q) at hp
    simp [f, rootRatio, densityAt, hp]
  let A := overlap t r q ∩ s
  have hA : MeasurableSet A := ho.inter hs
  have hm := (transport_mono ht ha hb hL).mono
    (show A ⊆ Ioo 0 1 from inter_subset_right.trans hs')
  have hd : ∀ x ∈ A, HasDerivWithinAt (transport t r q) (f x) A x :=
    fun _ hx ↦ (transport_deriv ht hr ha hb hL (hs' hx.2) hx.1).hasDerivWithinAt
  have hi : transport t r q '' A ⊆ Icc a b := by
    rintro _ ⟨x,hx,rfl⟩
    exact hsub _ hx.2
  have hf : volume (transport t r q '' A) ≠ ⊤ :=
    (measure_mono hi |>.trans_lt measure_Icc_lt_top).ne
  constructor
  · have h : IntegrableOn f A := by
      simpa using (integrableOn_image_iff_integrableOn_deriv_smul_of_monotoneOn
        hA hd hm (fun _ ↦ (1 : ℝ))).mp (integrableOn_const hf)
    have hh : Function.support f ⊆ overlap t r q :=
      fun x hx ↦ by_contra fun hn ↦ hx (hzero x hn)
    change Integrable f (volume.restrict s)
    rw [← integrableOn_iff_integrable_of_support_subset hh, IntegrableOn,
      Measure.restrict_restrict ho]
    exact h
  · change ∫ p in s, f p ≤ b-a
    have he := integral_image_eq_integral_deriv_smul_of_monotoneOn hA hd hm (fun _ ↦ (1 : ℝ))
    simp only [setIntegral_const, smul_eq_mul, mul_one] at he
    rw [← setIntegral_eq_integral_of_forall_compl_eq_zero hzero,
      Measure.restrict_restrict ho, ← he]
    exact (measureReal_mono hi measure_Icc_lt_top.ne).trans (by
      rw [Real.volume_real_Icc, max_eq_left (sub_nonneg.mpr hab)])

private theorem transport_unit (t r : ℝ) (q : Chart) (x : ℝ) :
    transport t r q x ∈ Icc (0 : ℝ) 1 := by
  unfold transport cdfGap
  exact ⟨measureReal_nonneg, measureReal_le_one⟩

theorem rootRatio_sq_integrable (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q) :
    Integrable (fun p ↦ (rootRatio (densityAt t r) (truth t r) q p)^2) unitLaw :=
  (mass ht hr ha hb hL measurableSet_Ioo (Subset.refl _) zero_le_one
    (fun x _ ↦ transport_unit t r q x)).1

theorem rootRatio_sq_le_one (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q) :
    (∫ p, (rootRatio (densityAt t r) (truth t r) q p)^2 ∂unitLaw) ≤ 1 := by
  simpa only [unitLaw, sub_zero] using
    (mass ht hr ha hb hL measurableSet_Ioo (Subset.refl _) zero_le_one
      (fun x _ ↦ transport_unit t r q x)).2

theorem rootRatio_integrable (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q) :
    Integrable (rootRatio (densityAt t r) (truth t r) q) unitLaw := by
  apply ((rootRatio_sq_integrable ht hr ha hb hL).add (integrable_const (1:ℝ))).mono'
    (rootRatio_measurable t r q).aestronglyMeasurable
  filter_upwards with x
  simp only [Pi.add_apply, Real.norm_eq_abs]
  exact abs_le.mpr ⟨by nlinarith [sq_nonneg (rootRatio (densityAt t r) (truth t r) q x + 1/2)],
    by nlinarith [sq_nonneg (rootRatio (densityAt t r) (truth t r) q x - 1/2)]⟩

theorem rootRatio_sq_split (ht : 0 < t) (hr : 0 < r)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) (hL : 0 < spanUnits t r q)
    (p : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : gap q.2.1 q.2.2 u = (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q) :
    (∫ x in Ioo 0 p, (rootRatio (densityAt t r) (truth t r) q x)^2) ≤ u ∧
    (∫ x in Ioo p 1, (rootRatio (densityAt t r) (truth t r) q x)^2) ≤ 1-u := by
  have hm := transport_mono ht ha hb hL
  have he' : transport t r q p = u := by
    unfold transport trialArg
    rw [← he]
    exact gap_cdf_eq ha _ hu
  have hl : Ioo 0 p ⊆ Ioo (0 : ℝ) 1 := Ioo_subset_Ioo le_rfl hp.2.le
  have hg : Ioo p 1 ⊆ Ioo (0 : ℝ) 1 := Ioo_subset_Ioo hp.1.le le_rfl
  constructor
  · simpa only [sub_zero] using (mass ht hr ha hb hL measurableSet_Ioo hl hu.1.le
      (fun x hx ↦ ⟨(transport_unit t r q x).1, (hm (hl hx) hp hx.2.le).trans_eq he'⟩)).2
  · exact (mass ht hr ha hb hL measurableSet_Ioo hg hu.2.le
      (fun x hx ↦ ⟨he'.symm.trans_le (hm hp (hg hx) hx.1.le), (transport_unit t r q x).2⟩)).2

end Asymptotics.FKMLFractional
