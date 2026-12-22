module

public import UnivariateML.Family.AllFreeDGamma
public import UnivariateML.Generic.CX1Analytic

import Mathlib.Analysis.MellinTransform
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
import Mathlib.Topology.ContinuousMap.Compact
import Mathlib.Tactic

set_option linter.style.header false

/-! # Finite candidate list for the discretized gamma with free shape and rate

The model is `X = floor(T)` with `T` gamma distributed, shape `a > 0`, rate `r > 0`, both
fitted to counts `x : Fin n → ℕ`. Zeros and repeated counts are allowed. The likelihood is
`Discrete3DGamma.likelihood`, as in the existence theorem `AllFreeDGamma.all_free_exists_iff`.

Suppose two counts satisfy `x i + 1 < x j`, which is exactly the condition for a global
maximizer to exist. The argument has four steps.

1. At each shape there is one maximizing rate `rate x a`. It is the only positive zero of the
   rate score, and the score has strictly negative derivative there.
2. The cell probabilities are jointly analytic in shape and log rate. The distribution
   function at one is a Mellin transform, and the rest is a compact integral of an
   entire kernel. By the implicit function theorem the rate and the profile log
   likelihood are real analytic in the shape.
3. Every pair at least as good as `(1, 1)` has its shape in the explicit compact interval
   `shapeBox x i j`. Hence the profile is not constant.
4. The profile derivative therefore has finitely many zeros in that interval. They are the
   joint stationary points `candidates x i j`, and the global maximizers are the candidates
   of greatest likelihood (`finite_procedure`).

## Deviations

This gives a finite list and does not prove that the maximizer is unique. There is no bound on
the number of candidates. The computer-assisted uniqueness proof in
`dev/research/evaluations/2026-12-13-dgamma-uniqueness.md` is not formalized here.
The two scores are defined as derivatives of the log likelihood. The rate score is also
written out in `rateScore_formula`; the shape score is not. -/

@[expose] public section

open Set Filter MeasureTheory ProbabilityTheory Real
open scoped Topology ENNReal Interval

namespace UnivariateML.AE17DGamma

open Discrete3DGamma (cellProb likelihood)

noncomputable section

private theorem density_integrable {a : ℝ} (ha : 0 < a) : Integrable (gammaPDFReal a 1) := by
  refine ⟨(measurable_gammaPDFReal a 1).aestronglyMeasurable, ?_⟩
  change HasFiniteIntegral (gammaPDFReal a 1) volume
  rw [hasFiniteIntegral_iff_ofReal (ae_of_all _ (gammaPDFReal_nonneg ha one_pos))]
  change (∫⁻ y, gammaPDF a 1 y) < ∞
  rw [lintegral_gammaPDF_eq_one ha one_pos]
  simp

private theorem density_formula (a : ℝ) {y : ℝ} (hy : 0 < y) :
    gammaPDFReal a 1 y = y ^ (a-1) * exp (-y) / Gamma a := by
  simp [gammaPDFReal, hy.le]
  ring

private theorem cdf_eq_interval {a : ℝ} (ha : 0 < a) {z : ℝ} (hz : 0 ≤ z) :
    cdf (gammaMeasure a 1) z = ∫ y in (0:ℝ)..z, gammaPDFReal a 1 y := by
  rw [cdf_gammaMeasure_eq_integral ha one_pos, intervalIntegral.integral_of_le hz]
  change (∫ y in Iic z, gammaPDFReal a 1 y) = _
  have hs : Iic z = Iic (0:ℝ) ∪ Ioc 0 z := by ext y; simp; grind
  rw [hs, setIntegral_union (by rw [Set.disjoint_left]; grind) measurableSet_Ioc
    (density_integrable ha).integrableOn (density_integrable ha).integrableOn]
  have hzero : (∫ y in Iic (0:ℝ), gammaPDFReal a 1 y) = 0 := by
    rw [integral_Iic_eq_integral_Iio]
    apply setIntegral_eq_zero_of_forall_eq_zero
    intro y hy
    simp [gammaPDFReal, not_le.mpr (mem_Iio.mp hy)]
  rw [hzero, zero_add]

private theorem cdf_derivative {a z : ℝ} (ha : 0 < a) (hz : 0 < z) :
    HasDerivAt (cdf (gammaMeasure a 1)) (gammaPDFReal a 1 z) z := by
  have hc : ContinuousAt (gammaPDFReal a 1) z := by
    have hh : ContinuousAt (fun y : ℝ ↦ y^(a-1) * exp (-y) / Gamma a) z :=
      ((continuousAt_id.rpow_const (Or.inl hz.ne')).mul
        (continuous_exp.continuousAt.comp continuousAt_id.neg)).div_const _
    apply hh.congr
    filter_upwards [Ioi_mem_nhds hz] with y hy
    exact (density_formula a hy).symm
  have hh := intervalIntegral.integral_hasDerivAt_right (a := 0)
    (density_integrable ha).intervalIntegrable
    (stronglyMeasurable_gammaPDFReal a 1).stronglyMeasurableAtFilter hc
  apply hh.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hz] with y hy
  exact cdf_eq_interval ha (mem_Ioi.mp hy).le

private theorem cell_integral {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    cellProb a r k = ∫ y in Ioc ((k : ℝ)*r) ((k+1 : ℝ)*r), gammaPDFReal a 1 y := by
  have hl : 0 ≤ (k:ℝ)*r := by positivity
  have hh : (k:ℝ)*r ≤ (k+1:ℝ)*r := by nlinarith
  rw [cellProb, cdf_eq_interval ha (hl.trans hh), cdf_eq_interval ha hl,
    ← intervalIntegral.integral_add_adjacent_intervals
      (density_integrable ha).intervalIntegrable (density_integrable ha).intervalIntegrable,
    add_sub_cancel_left, intervalIntegral.integral_of_le hh]

private theorem int_pos {g : ℝ → ℝ} {l h : ℝ} (hlh : l < h)
    (hi : IntegrableOn g (Ioc l h)) (hg : ∀ y ∈ Ioo l h, 0 < g y) :
    0 < ∫ y in Ioc l h, g y := by
  rw [integral_Ioc_eq_integral_Ioo]
  rw [setIntegral_pos_iff_support_of_nonneg_ae
    ((ae_restrict_iff' measurableSet_Ioo).2 (ae_of_all _ fun y hy ↦ (hg y hy).le))
    (hi.mono_set Ioo_subset_Ioc_self)]
  have hsub : Ioo l h ⊆ Function.support g ∩ Ioo l h := fun _ hy ↦ ⟨(hg _ hy).ne', hy⟩
  exact lt_of_lt_of_le (by simp [Real.volume_Ioo, hlh]) (measure_mono hsub)

private theorem cell_pos {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    0 < cellProb a r k := by
  rw [cell_integral ha hr]
  apply int_pos (by nlinarith) (density_integrable ha).integrableOn
  intro y hy
  exact gammaPDFReal_pos ha one_pos (lt_of_le_of_lt (by positivity) hy.1)

private noncomputable def flux (a y : ℝ) := y^a * exp (-y) / Gamma a

private theorem flux_derivative {a y : ℝ} (hy : 0 < y) :
    HasDerivAt (flux a) ((a-y)*gammaPDFReal a 1 y) y := by
  have hp := Real.hasDerivAt_rpow_const (p := a) (x := y) (Or.inl hy.ne')
  have he := (Real.hasDerivAt_exp (-y)).comp y (hasDerivAt_id y).neg
  have hh := (hp.mul he).div_const (Gamma a)
  convert hh using 1
  · rfl
  rw [density_formula a hy]
  have hpow : y^a = y^(a-1)*y := by
    conv_lhs => rw [show a = (a-1)+1 by ring, Real.rpow_add hy, Real.rpow_one]
  rw [hpow]
  simp only [Function.comp_apply]
  ring

private theorem flux_continuousOn {a : ℝ} (ha : 0 < a) :
    ContinuousOn (flux a) (Ici 0) := by
  exact ((continuous_id.continuousOn.rpow_const fun _ _ ↦ Or.inr ha.le).mul
    (continuous_exp.comp continuous_neg).continuousOn).div_const _

private theorem flux_nonneg {a y : ℝ} (ha : 0 < a) (hy : 0 ≤ y) :
    0 ≤ flux a y := by unfold flux; positivity

private theorem flux_id {a y : ℝ} (hy : 0 < y) : flux a y = y*gammaPDFReal a 1 y := by
  rw [flux, density_formula a hy]
  have hh : y^a = y^(a-1)*y := by
    conv_lhs => rw [show a = (a-1)+1 by ring, Real.rpow_add hy, Real.rpow_one]
  rw [hh]
  ring

private theorem density_mul_integrable {a l h : ℝ} (ha : 0 < a) (_hlh : l ≤ h) (c d : ℝ) :
    IntegrableOn (fun y ↦ (c+d*y)*gammaPDFReal a 1 y) (Ioc l h) := by
  have hh : ContinuousOn (fun y : ℝ ↦ c+d*y) (Icc l h) := by fun_prop
  obtain ⟨M,hM⟩ := isCompact_Icc.exists_bound_of_continuousOn hh
  apply Integrable.bdd_mul (c := M) ((density_integrable ha).integrableOn (s := Ioc l h))
  · exact (hh.mono Ioc_subset_Icc_self).aestronglyMeasurable measurableSet_Ioc
  · exact (ae_restrict_iff' measurableSet_Ioc).2 <|
      ae_of_all _ (fun y hy ↦ hM y (Ioc_subset_Icc_self hy))

private theorem flux_difference {a l h : ℝ} (ha : 0 < a) (hl : 0 ≤ l) (hlh : l ≤ h) :
    ∫ y in Ioc l h, (a-y)*gammaPDFReal a 1 y = flux a h- flux a l := by
  have hi : IntegrableOn (fun y ↦ (a-y)*gammaPDFReal a 1 y) (Ioc l h) := by
    simpa [sub_eq_add_neg] using density_mul_integrable ha (l := l) (h := h) hlh a (-1)
  rw [← intervalIntegral.integral_of_le hlh]
  exact intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hlh
    ((flux_continuousOn ha).mono fun _ hy ↦ hl.trans hy.1)
    (fun _ hy ↦ flux_derivative (hl.trans_lt hy.1))
    ((intervalIntegrable_iff_integrableOn_Ioc_of_le hlh).2 hi)

private noncomputable def edge (m u : ℝ) := m*exp u

private theorem edge_derivative (m u : ℝ) : HasDerivAt (edge m) (edge m u) u := by
  exact (hasDerivAt_exp u).const_mul m

private theorem cdf_edge_derivative {a m : ℝ} (ha : 0 < a) (hm : 0 ≤ m) (u : ℝ) :
    HasDerivAt (fun v ↦ cdf (gammaMeasure a 1) (edge m v)) (flux a (edge m u)) u := by
  rcases hm.eq_or_lt with he | hp
  · subst m
    simpa [edge, flux, Real.zero_rpow ha.ne'] using
      (hasDerivAt_const u (cdf (gammaMeasure a 1) 0))
  · have he : 0 < edge m u := mul_pos hp (exp_pos _)
    rw [flux_id he, mul_comm]
    exact (cdf_derivative ha he).comp u (edge_derivative m u)

private theorem flux_edge_derivative {a m : ℝ} (ha : 0 < a) (hm : 0 ≤ m) (u : ℝ) :
    HasDerivAt (fun v ↦ flux a (edge m v))
      ((a-edge m u)*flux a (edge m u)) u := by
  rcases hm.eq_or_lt with he | hp
  · subst m
    simpa [edge, flux, Real.zero_rpow ha.ne'] using (hasDerivAt_const u (0:ℝ))
  · have he : 0 < edge m u := mul_pos hp (exp_pos _)
    convert (flux_derivative (a := a) he).comp u (edge_derivative m u) using 1
    · rfl
    rw [flux_id he]
    ring

private noncomputable def logRate (a : ℝ) (k : ℕ) (u : ℝ) := log (cellProb a (exp u) k)

private theorem logRate_derivative {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    HasDerivAt (logRate a k)
      ((flux a (edge (k+1) u) - flux a (edge k u))/cellProb a (exp u) k) u := by
  have hh := (cdf_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (cdf_edge_derivative (m := k) ha (by positivity) u)
  exact hh.log (cell_pos ha (exp_pos u) k).ne'

private theorem logRate_curvature {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    ∃ c < 0, HasDerivAt (deriv (logRate a k)) c u := by
  let l := edge k u
  let h := edge (k+1) u
  let p := cellProb a (exp u) k
  let d := flux a h - flux a l
  let m := d/p
  have hp : 0 < p := cell_pos ha (exp_pos u) k
  have hl : 0 ≤ l := by dsimp [l, edge]; positivity
  have hlh : l < h := by dsimp [l,h,edge]; nlinarith [exp_pos u]
  have hmass : (∫ y in Ioc l h, gammaPDFReal a 1 y) = p := (cell_integral ha (exp_pos u) k).symm
  have hflux : (∫ y in Ioc l h, (a-y)*gammaPDFReal a 1 y) = d :=
    flux_difference ha hl hlh.le
  have bounds : a-h < m ∧ m < a-l := by
    have hi : IntegrableOn (fun y ↦ (a-y)*gammaPDFReal a 1 y) (Ioc l h) := by
      simpa [sub_eq_add_neg] using density_mul_integrable ha hlh.le a (-1)
    have hs (c : ℝ) : IntegrableOn (fun y ↦ c*gammaPDFReal a 1 y) (Ioc l h) :=
      (density_integrable ha).integrableOn.const_mul c
    have hdiff (y : ℝ) :
        (h-y)*gammaPDFReal a 1 y = (a-y)*gammaPDFReal a 1 y - (a-h)*gammaPDFReal a 1 y := by ring
    have hdiff' (y : ℝ) :
        (y-l)*gammaPDFReal a 1 y = (a-l)*gammaPDFReal a 1 y - (a-y)*gammaPDFReal a 1 y := by ring
    have hlo : 0 < ∫ y in Ioc l h, (h-y)*gammaPDFReal a 1 y := by
      simp_rw [hdiff]
      apply int_pos hlh (hi.sub (hs _))
      intro y hy
      simp only [Pi.sub_apply]
      rw [← hdiff]
      exact mul_pos (sub_pos.mpr hy.2) (gammaPDFReal_pos ha one_pos (hl.trans_lt hy.1))
    have hhi : 0 < ∫ y in Ioc l h, (y-l)*gammaPDFReal a 1 y := by
      simp_rw [hdiff']
      apply int_pos hlh ((hs _).sub hi)
      intro y hy
      simp only [Pi.sub_apply]
      rw [← hdiff']
      exact mul_pos (sub_pos.mpr hy.1) (gammaPDFReal_pos ha one_pos (hl.trans_lt hy.1))
    change 0 < ∫ y in Ioc l h, (h-y)*gammaPDFReal a 1 y at hlo
    simp_rw [hdiff, integral_sub hi (hs _), integral_const_mul, hmass, hflux] at hlo
    simp_rw [hdiff', integral_sub (hs _) hi, integral_const_mul, hmass, hflux] at hhi
    exact ⟨(lt_div_iff₀ hp).2 (by linarith), (div_lt_iff₀ hp).2 (by linarith)⟩
  have hdd := (flux_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (flux_edge_derivative (m := k) ha (by positivity) u)
  have hdp := (cdf_edge_derivative (m := (k:ℝ)+1) ha (by positivity) u).sub
    (cdf_edge_derivative (m := k) ha (by positivity) u)
  have hder : HasDerivAt (deriv (logRate a k))
      ((((a-h)*flux a h-(a-l)*flux a l)*p - d*d)/p^2) u := by
    apply (hdd.div hdp hp.ne').congr_of_eventuallyEq
    exact Eventually.of_forall fun v ↦ (logRate_derivative ha k v).deriv
  refine ⟨_, ?_, hder⟩
  apply div_neg_of_neg_of_pos _ (sq_pos_of_pos hp)
  have hh : 0 < flux a h := by
    unfold flux
    exact div_pos (mul_pos (rpow_pos_of_pos (hl.trans_lt hlh) _) (exp_pos _)) (Gamma_pos_of_pos ha)
  have hc : ((a-h-m)*flux a h - (a-l-m)*flux a l) < 0 :=
    sub_neg.mpr ((mul_neg_of_neg_of_pos (sub_neg.mpr bounds.1) hh).trans_le
      (mul_nonneg (sub_nonneg.mpr bounds.2.le) (flux_nonneg ha hl)))
  calc
    _ = ((a-h-m)*flux a h - (a-l-m)*flux a l)*p := by
      have hm : m*p = d := div_mul_cancel₀ _ hp.ne'
      calc
        _ = ((a-h)*flux a h-(a-l)*flux a l)*p-d*(m*p) := by rw [hm]
        _ = _ := by dsimp only [d]; ring
    _ < 0 := mul_neg_of_neg_of_pos hc hp

private theorem gamma_integral {a : ℝ} (ha : 0 < a) :
    ∫ y, gammaPDFReal a 1 y = 1 := by
  rw [integral_eq_lintegral_of_nonneg_ae
    (ae_of_all _ (gammaPDFReal_nonneg ha one_pos))
    (measurable_gammaPDFReal a 1).aestronglyMeasurable]
  change (∫⁻ y, gammaPDF a 1 y).toReal = 1
  rw [lintegral_gammaPDF_eq_one ha one_pos, ENNReal.toReal_one]

private theorem shift_density {a : ℝ} (ha : 0 < a) :
    (fun y ↦ y * gammaPDFReal a 1 y) =ᵐ[volume]
      fun y ↦ a * gammaPDFReal (a + 1) 1 y := by
  have hzero : ∀ᵐ y ∂(volume : Measure ℝ), y ≠ 0 := by simp [ae_iff, measure_singleton]
  filter_upwards [hzero] with y hy
  rcases lt_or_gt_of_ne hy with hy | hy
  · simp [gammaPDFReal, not_le.mpr hy]
  · have hp := Gamma_pos_of_pos ha
    simp only [gammaPDFReal, ite_eq_left hy.le, one_rpow, one_mul, Real.Gamma_add_one ha.ne']
    rw [show a + 1 - 1 = a by ring, show a = a - 1 + 1 by ring, rpow_add hy, rpow_one]
    field_simp [ha.ne', hp.ne']
    ring_nf

private theorem central_square {a : ℝ} (ha : 0 < a) :
    Integrable (fun y ↦ (y - a)^2 * gammaPDFReal a 1 y) ∧
      ∫ y, (y - a)^2 * gammaPDFReal a 1 y = a := by
  have h1 := shift_density ha
  have h2 : (fun y ↦ y^2 * gammaPDFReal a 1 y) =ᵐ[volume]
      fun y ↦ (a * (a + 1)) * gammaPDFReal (a + 2) 1 y := by
    filter_upwards [h1, shift_density (show 0 < a + 1 by positivity)] with y hy hys
    change y * gammaPDFReal a 1 y = a * gammaPDFReal (a + 1) 1 y at hy
    calc
      _ = y * (y * gammaPDFReal a 1 y) := by ring
      _ = a * (y * gammaPDFReal (a + 1) 1 y) := by rw [hy]; ring
      _ = _ := by rw [hys, show a + 1 + 1 = a + 2 by ring]; ring
  have hi0 := density_integrable ha
  have hi1 := ((density_integrable (show 0 < a + 1 by positivity)).const_mul a).congr h1.symm
  have hi2 := ((density_integrable (show 0 < a + 2 by positivity)).const_mul (a * (a + 1))).congr
    h2.symm
  have he : (fun y ↦ (y - a)^2 * gammaPDFReal a 1 y) =
      fun y ↦ y^2 * gammaPDFReal a 1 y - (2 * a) * (y * gammaPDFReal a 1 y) +
        a^2 * gammaPDFReal a 1 y := by funext y; ring
  refine ⟨he ▸ ((hi2.sub (hi1.const_mul _)).add (hi0.const_mul _)), ?_⟩
  have hsum := integral_add (hi2.sub (hi1.const_mul (2 * a))) (hi0.const_mul (a^2))
  have hsub := integral_sub hi2 (hi1.const_mul (2 * a))
  rw [he]
  simp only [Pi.sub_apply] at hsum hsub
  rw [hsum, hsub, integral_const_mul, integral_const_mul,
    integral_congr_ae h2, integral_congr_ae h1, integral_const_mul, integral_const_mul,
    gamma_integral ha, gamma_integral (show 0 < a + 1 by positivity),
    gamma_integral (show 0 < a + 2 by positivity)]
  ring

private theorem density_formula_exp {a y : ℝ} (hy : 0 < y) :
    gammaPDFReal a 1 y = exp (-y) * y ^ (a - 1) / Gamma a := by
  simp [gammaPDFReal, hy.le]
  ring

private theorem cell_small_shape {a r : ℝ} (ha : 0 < a) (ha1 : a ≤ 1) (hr : 0 < r)
    {j : ℕ} (hj : 0 < j) :
    cellProb a r j ≤ a / ((j : ℝ) * Gamma (a + 1)) := by
  have hj' : 0 < (j : ℝ) := by exact_mod_cast hj
  have hg := Gamma_pos_of_pos ha
  have hG := Gamma_pos_of_pos (show 0 < a + 1 by positivity)
  let c := ((j : ℝ) * r * Gamma a)⁻¹
  rw [cell_integral ha hr]
  have hI : IntegrableOn (fun _ : ℝ ↦ c) (Ioc ((j : ℝ) * r) ((j + 1 : ℝ) * r)) :=
    integrableOn_const (by simp [Real.volume_Ioc])
  calc
    _ ≤ ∫ _ in Ioc ((j : ℝ) * r) ((j + 1 : ℝ) * r), c := by
      apply setIntegral_mono_on (density_integrable ha).integrableOn hI measurableSet_Ioc
        (fun y hy ↦ ?_)
      have hpos := (mul_pos hj' hr).trans hy.1
      have hyP : y ^ a ≤ 1 + y := by
        rcases le_or_gt y 1 with h | h
        · linarith [rpow_le_one hpos.le h ha.le]
        · linarith [rpow_le_self_of_one_le h.le ha1]
      have hYe : y ^ a * exp (-y) ≤ 1 := by
        rw [exp_neg, ← div_eq_mul_inv, div_le_one (exp_pos y)]
        exact hyP.trans (by linarith [add_one_le_exp y])
      have he : exp (-y) * y ^ (a - 1) / Gamma a =
          (y ^ a * exp (-y)) / (y * Gamma a) := by
        rw [rpow_sub hpos, rpow_one]
        ring
      rw [density_formula_exp hpos, he]
      calc
        _ ≤ 1 / (y * Gamma a) := div_le_div_of_nonneg_right hYe (by positivity)
        _ ≤ c := by
          rw [one_div]
          exact inv_anti₀ (by positivity) (mul_le_mul_of_nonneg_right hy.1.le hg.le)
    _ = _ := by
      rw [integral_const, measureReal_def]
      simp only [Measure.restrict_apply_univ, Real.volume_Ioc, smul_eq_mul]
      rw [show (j + 1 : ℝ) * r - j * r = r by ring, ENNReal.toReal_ofReal hr.le,
        Real.Gamma_add_one ha.ne']
      dsimp [c]
      field_simp

private theorem cell_variance_bound {a r e : ℝ} (ha : 0 < a) (hr : 0 < r) (he : 0 < e)
    (j : ℕ) (h : ∀ y ∈ Ioc ((j : ℝ) * r) ((j + 1 : ℝ) * r), (e * a) ^ 2 ≤ (y - a) ^ 2) :
    cellProb a r j ≤ (e^2 * a)⁻¹ := by
  rw [cell_integral ha hr]
  let S := Ioc ((j : ℝ) * r) ((j + 1 : ℝ) * r)
  let f := fun y ↦ (y - a)^2 * gammaPDFReal a 1 y
  have hf := central_square ha
  have hmon : (∫ y in S, gammaPDFReal a 1 y) ≤ ∫ y in S, ((e * a)^2)⁻¹ * f y := by
    apply setIntegral_mono_on (density_integrable ha).integrableOn (hf.1.const_mul _).integrableOn
      measurableSet_Ioc
    intro y hy
    apply (le_inv_mul_iff₀ (by positivity : 0 < (e * a)^2)).2
    exact mul_le_mul_of_nonneg_right (h y hy) (gammaPDFReal_nonneg ha one_pos y)
  have hfm : (∫ y in S, f y) ≤ a := by
    rw [← hf.2]
    exact setIntegral_le_integral hf.1 (ae_of_all _ fun y ↦ by
      dsimp [f]; positivity [gammaPDFReal_nonneg ha one_pos y])
  rw [integral_const_mul] at hmon
  calc
    _ ≤ ((e * a)^2)⁻¹ * a := hmon.trans (mul_le_mul_of_nonneg_left hfm (by positivity))
    _ = _ := by field_simp

private theorem cell_pair_large_shape {a r : ℝ} (ha : 0 < a) (hr : 0 < r)
    {j k : ℕ} (hjk : j + 1 < k) :
    let e := ((k : ℝ) - (j + 1)) / (k + (j + 1))
    min (cellProb a r j) (cellProb a r k) ≤ (e^2 * a)⁻¹ := by
  dsimp only
  have hjk' : (j : ℝ) + 1 < k := by exact_mod_cast hjk
  let e := ((k : ℝ) - (j + 1)) / (k + (j + 1))
  have he : 0 < e := div_pos (sub_pos.mpr hjk') (by positivity)
  change _ ≤ (e^2 * a)⁻¹
  have hsplit : ((j : ℝ) + 1) * r ≤ (1 - e) * a ∨ (1 + e) * a ≤ k * r := by
    by_contra! hn
    have hratio : (k : ℝ) * (1 - e) = (j + 1) * (1 + e) := by
      dsimp [e]
      field_simp
      ring
    have hpos : (0 : ℝ) < k := (by positivity : 0 < (j : ℝ) + 1).trans hjk'
    nlinarith only [mul_lt_mul_of_pos_left hn.1 hpos,
      mul_lt_mul_of_pos_left hn.2 (show 0 < (j : ℝ) + 1 by positivity),
      congrArg (fun z : ℝ ↦ z * a) hratio]
  rcases hsplit with hj | hk
  · apply (min_le_left _ _).trans (cell_variance_bound ha hr he j ?_)
    intro y hy
    have h : e * a ≤ a - y := by linarith only [hy.2, hj]
    calc
      _ ≤ (a-y)^2 := pow_le_pow_left₀ (mul_pos he ha).le h 2
      _ = _ := by ring
  · apply (min_le_right _ _).trans (cell_variance_bound ha hr he k ?_)
    intro y hy
    have h : e * a ≤ y - a := by linarith only [hy.1, hk]
    exact pow_le_pow_left₀ (mul_pos he ha).le h 2

private theorem cell_nonneg (a : ℝ) {r : ℝ} (hr : 0 < r) (j : ℕ) :
    0 ≤ cellProb a r j := by
  unfold cellProb
  exact sub_nonneg.mpr (monotone_cdf _ (by nlinarith))

private theorem likelihood_le_cell {n : ℕ} (x : Fin n → ℕ) {a r : ℝ} (hr : 0 < r)
    (i : Fin n) :
    likelihood x a r ≤ cellProb a r (x i) := by
  have hle (j : Fin n) : cellProb a r (x j) ≤ 1 := by
    unfold cellProb
    linarith [cdf_le_one (gammaMeasure a 1) (((x j : ℝ) + 1) * r),
      cdf_nonneg (gammaMeasure a 1) ((x j : ℝ) * r)]
  unfold likelihood
  classical
  rw [← Finset.mul_prod_erase _ _ (Finset.mem_univ i)]
  apply mul_le_of_le_one_right (cell_nonneg a hr _)
  exact Finset.prod_le_one₀ (fun j _ ↦ cell_nonneg a hr (x j)) (fun j _ ↦ hle j)

/-! ### Joint analyticity of the cell probabilities -/

private abbrev J := Icc (0 : ℝ) 1

private def clamp (t : ℝ) : J :=
  ⟨max 0 (min t 1), le_max_left _ _, max_le (by norm_num) (min_le_right _ _)⟩

private theorem continuous_clamp : Continuous clamp :=
  (continuous_const.max (continuous_id.min continuous_const)).subtype_mk _

private theorem clamp_eq {t : ℝ} (ht : t ∈ J) : clamp t = ⟨t, ht⟩ := by
  apply Subtype.ext
  exact (congrArg (max 0) (min_eq_left ht.2)).trans (max_eq_right ht.1)

private def integralMap : C(J, ℝ) →L[ℝ] ℝ := by
  have hm (f : C(J, ℝ)) : IntervalIntegrable (fun t ↦ f (clamp t)) volume 0 1 :=
    (f.continuous.comp continuous_clamp).intervalIntegrable _ _
  let L : C(J, ℝ) →ₗ[ℝ] ℝ :=
    { toFun := fun f ↦ ∫ t in (0 : ℝ)..1, f (clamp t)
      map_add' := fun f g ↦ intervalIntegral.integral_add (hm f) (hm g)
      map_smul' := fun a f ↦ intervalIntegral.integral_const_mul a _ }
  refine L.mkContinuous 1 (fun f ↦ ?_)
  change ‖∫ t in (0 : ℝ)..1, f (clamp t)‖ ≤ 1 * ‖f‖
  simpa using intervalIntegral.norm_integral_le_of_norm_le_const
    (f := fun t ↦ f (clamp t)) (a := 0) (b := 1) (C := ‖f‖)
    (fun t _ ↦ f.norm_coe_le_norm (clamp t))

private theorem integralMap_eq (f : C(J, ℝ)) (g : ℝ → ℝ) (h : ∀ t : J, f t = g t) :
    integralMap f = ∫ t in (0 : ℝ)..1, g t := by
  unfold integralMap
  apply intervalIntegral.integral_congr
  intro t ht
  have ht' : t ∈ J := by simpa [uIcc_of_le (by norm_num : (0 : ℝ) ≤ 1)] using ht
  change f (clamp t) = g t
  rw [clamp_eq ht']
  exact h ⟨t, ht'⟩

private theorem exp_eval (f : C(J, ℝ)) (t : J) : NormedSpace.exp f t = exp (f t) := by
  let ev : C(J, ℝ) →+* ℝ :=
    { toFun := fun f ↦ f t
      map_zero' := rfl
      map_one' := rfl
      map_add' := fun _ _ ↦ rfl
      map_mul' := fun _ _ ↦ rfl }
  rw [Real.exp_eq_exp_ℝ]
  exact NormedSpace.map_exp ev (ContinuousMap.evalCLM ℝ t).continuous _

private def coordinate : C(J, ℝ) := ⟨(↑), continuous_subtype_val⟩

/-- Rescaled primitive of the log-coordinate Gamma kernel from zero to `u`. -/
private def logPrimitive (z : ℝ × ℝ) : ℝ :=
  z.2 * ∫ t in (0 : ℝ)..1, exp (z.1 * (z.2 * t) - exp (z.2 * t))

private theorem logPrimitive_analytic (z : ℝ × ℝ) : AnalyticAt ℝ logPrimitive z := by
  have hw : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ p.2 • coordinate) z :=
    analyticAt_snd.smul analyticAt_const
  have he : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ NormedSpace.exp (p.2 • coordinate)) z :=
    (NormedSpace.exp_analytic (𝕂 := ℝ) _).comp (f := fun p : ℝ × ℝ ↦ p.2 • coordinate) hw
  have hk : AnalyticAt ℝ (fun p : ℝ × ℝ ↦
      NormedSpace.exp (p.1 • (p.2 • coordinate) - NormedSpace.exp (p.2 • coordinate))) z :=
    (NormedSpace.exp_analytic (𝕂 := ℝ) _).comp
      (f := fun p : ℝ × ℝ ↦ p.1 • (p.2 • coordinate) - NormedSpace.exp (p.2 • coordinate))
      ((analyticAt_fst.smul hw).sub he)
  have hi := (integralMap.analyticAt _).comp (f := fun p : ℝ × ℝ ↦
    NormedSpace.exp (p.1 • (p.2 • coordinate) - NormedSpace.exp (p.2 • coordinate))) hk
  have h := (analyticAt_snd (𝕜 := ℝ) (p := z)).mul hi
  apply h.congr
  refine Eventually.of_forall fun p ↦ ?_
  change p.2 * integralMap _ = _
  rw [logPrimitive, integralMap_eq _ (fun t ↦ exp (p.1 * (p.2 * t) - exp (p.2 * t)))]
  intro t
  rw [exp_eval, ContinuousMap.sub_apply, exp_eval]
  rfl

private def lowerOne (a : ℝ) : ℝ := ∫ y in Ioc (0 : ℝ) 1, exp (-y) * y ^ (a - 1)

private theorem lowerOne_analytic {a : ℝ} (ha : 0 < a) : AnalyticAt ℝ lowerOne a := by
  let f : ℝ → ℂ := (Ioc (0 : ℝ) 1).indicator fun y ↦ ((exp (-y) : ℝ) : ℂ)
  have hb (y : ℝ) (hy : 0 < y) : ‖f y‖ ≤ 1 := by
    by_cases h : y ∈ Ioc (0 : ℝ) 1
    · simp only [f, indicator_of_mem h, Complex.norm_real, Real.norm_eq_abs, abs_exp]
      exact exp_le_one_iff.mpr (by linarith)
    · simp [f, indicator_of_notMem h]
  have hm : Measurable f :=
    (Complex.measurable_ofReal.comp (measurable_id.neg.exp)).indicator measurableSet_Ioc
  have hloc : LocallyIntegrableOn f (Ioi 0) := by
    have hi : IntegrableOn f (Ioc 0 1) := by
      apply Measure.integrableOn_of_bounded (M := 1) (by simp) hm.aestronglyMeasurable
      filter_upwards [self_mem_ae_restrict measurableSet_Ioc] with y hy
      exact hb y hy.1
    have hi' : Integrable f := by
      rw [← integrable_indicator_iff measurableSet_Ioc] at hi
      simpa [f, indicator_indicator] using hi
    exact hi'.locallyIntegrable.locallyIntegrableOn _
  have hd (s : ℂ) (hs : 0 < s.re) : DifferentiableAt ℂ (mellin f) s := by
    apply mellin_differentiableAt_of_isBigO_rpow (a := s.re + 1) (b := 0) hloc _
      (by linarith) _ hs
    · apply Asymptotics.IsBigO.of_bound 0
      filter_upwards [eventually_gt_atTop (1 : ℝ)] with y hy
      have : y ∉ Ioc (0 : ℝ) 1 := fun h ↦ hy.not_ge h.2
      simp [f, indicator_of_notMem this]
    · apply Asymptotics.IsBigO.of_bound 1
      filter_upwards [self_mem_nhdsWithin] with y hy
      simpa using hb y hy
  have h : AnalyticAt ℂ (mellin f) (a : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    have hN : {z : ℂ | 0 < z.re} ∈ 𝓝 (a : ℂ) :=
      Complex.continuous_re.continuousAt (Ioi_mem_nhds (by simpa using ha))
    filter_upwards [hN] with z hz
    exact hd z hz
  have hr : AnalyticAt ℝ (fun b : ℝ ↦ (mellin f (b : ℂ)).re) a := h.re_ofReal
  apply hr.congr
  refine Eventually.of_forall fun b ↦ ?_
  have he : mellin f (b : ℂ) = ((lowerOne b : ℝ) : ℂ) := by
    unfold mellin lowerOne
    rw [← integral_complex_ofReal]
    have hsub : Ioc (0 : ℝ) 1 ⊆ Ioi 0 := fun _ h ↦ h.1
    have hfun : (fun t : ℝ ↦ (t : ℂ) ^ ((b : ℂ) - 1) • f t) =
        (Ioc (0 : ℝ) 1).indicator (fun t ↦ (t : ℂ) ^ ((b : ℂ) - 1) • ((exp (-t) : ℝ) : ℂ)) := by
      funext t
      by_cases ht : t ∈ Ioc (0 : ℝ) 1
      · simp only [f, indicator_of_mem ht]
      · simp only [f, indicator_of_notMem ht, smul_zero]
    rw [hfun, setIntegral_indicator measurableSet_Ioc, inter_eq_right.mpr hsub]
    apply setIntegral_congr_fun measurableSet_Ioc
    intro t ht
    change (t : ℂ) ^ ((b : ℂ) - 1) • ((exp (-t) : ℝ) : ℂ) = ((exp (-t) * t ^ (b - 1) : ℝ) : ℂ)
    rw [Complex.ofReal_mul, Complex.ofReal_cpow ht.1.le, smul_eq_mul, mul_comm]
    push_cast
    rfl
  change (mellin f (b : ℂ)).re = lowerOne b
  rw [he, Complex.ofReal_re]

private theorem gamma_analytic {a : ℝ} (ha : 0 < a) : AnalyticAt ℝ Gamma a := by
  have h : AnalyticAt ℂ Complex.Gamma (a : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    have hN : {z : ℂ | 0 < z.re} ∈ 𝓝 (a : ℂ) :=
      Complex.continuous_re.continuousAt (Ioi_mem_nhds (by simpa using ha))
    filter_upwards [hN] with z hz
    apply Complex.differentiableAt_Gamma
    intro k he
    simp [he] at hz
    linarith
  simpa [Complex.Gamma_ofReal] using h.re_ofReal

private theorem cdf_one {a : ℝ} (ha : 0 < a) :
    cdf (gammaMeasure a 1) 1 = lowerOne a / Gamma a := by
  rw [cdf_eq_interval ha zero_le_one, intervalIntegral.integral_of_le zero_le_one, lowerOne,
    ← integral_div]
  apply setIntegral_congr_fun measurableSet_Ioc
  intro y hy
  rw [density_formula a hy.1]
  ring

private theorem cdf_exp {a : ℝ} (ha : 0 < a) (u : ℝ) :
    cdf (gammaMeasure a 1) (exp u) = (lowerOne a + logPrimitive (a, u)) / Gamma a := by
  let f (v : ℝ) := exp (a * v - exp v)
  have hf : Continuous f := by dsimp [f]; fun_prop
  have hd (v : ℝ) : HasDerivAt (fun v ↦ cdf (gammaMeasure a 1) (exp v)) (f v / Gamma a) v := by
    have h := cdf_edge_derivative (m := 1) ha zero_le_one v
    simp only [edge, one_mul] at h
    have he : flux a (exp v) = f v / Gamma a := by
      simp only [flux, f]
      rw [← exp_mul, ← exp_add]
      congr 2
      ring
    exact he ▸ h
  have hF := intervalIntegral.integral_eq_sub_of_hasDerivAt (a := 0) (b := u)
    (fun v _ ↦ hd v) ((hf.div_const _).intervalIntegrable _ _)
  have hs := intervalIntegral.smul_integral_comp_mul_left f u (a := 0) (b := 1)
  simp only [mul_zero, mul_one, smul_eq_mul] at hs
  have hp : logPrimitive (a, u) = ∫ v in (0 : ℝ)..u, f v := hs
  rw [intervalIntegral.integral_div, ← hp, exp_zero, cdf_one ha] at hF
  rw [add_div]
  linarith

private theorem cell_analytic {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    AnalyticAt ℝ (fun p : ℝ × ℝ ↦ cellProb p.1 (exp p.2) k) (a, u) := by
  have hC (c : ℝ) : AnalyticAt ℝ (fun p : ℝ × ℝ ↦
      cdf (gammaMeasure p.1 1) (exp (p.2 + c))) (a, u) := by
    have h1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ lowerOne p.1) (a, u) :=
      AnalyticAt.comp (g := lowerOne) (f := Prod.fst) (x := (a, u)) (lowerOne_analytic ha)
        analyticAt_fst
    have h2 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ logPrimitive (p.1, p.2 + c)) (a, u) :=
      (logPrimitive_analytic _).comp (f := fun p : ℝ × ℝ ↦ (p.1, p.2 + c))
        (analyticAt_fst.prod (analyticAt_snd.add analyticAt_const))
    have h3 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ Gamma p.1) (a, u) :=
      AnalyticAt.comp (g := Gamma) (f := Prod.fst) (x := (a, u)) (gamma_analytic ha)
        analyticAt_fst
    apply ((h1.add h2).div h3 (Gamma_pos_of_pos ha).ne').congr
    filter_upwards [continuous_fst.continuousAt (Ioi_mem_nhds (show 0 < (a, u).1 from ha))]
      with p hp
    exact (cdf_exp (a := p.1) hp (p.2 + c)).symm
  have hexp (m v : ℝ) (hm : 0 < m) : m * exp v = exp (v + log m) := by
    rw [exp_add, exp_log hm, mul_comm]
  have hup : AnalyticAt ℝ (fun p : ℝ × ℝ ↦
      cdf (gammaMeasure p.1 1) (((k : ℝ) + 1) * exp p.2)) (a, u) := by
    simpa only [hexp _ _ (show (0 : ℝ) < k + 1 by positivity)] using hC (log (k + 1))
  have hlo : AnalyticAt ℝ (fun p : ℝ × ℝ ↦
      cdf (gammaMeasure p.1 1) ((k : ℝ) * exp p.2)) (a, u) := by
    rcases k.eq_zero_or_pos with rfl | hk
    · apply (analyticAt_const (v := (0 : ℝ))).congr
      filter_upwards [continuous_fst.continuousAt (Ioi_mem_nhds (show 0 < (a, u).1 from ha))]
        with p hp
      rw [Nat.cast_zero, zero_mul, cdf_eq_interval hp le_rfl, intervalIntegral.integral_same]
    · simpa only [hexp _ _ (show (0 : ℝ) < k by exact_mod_cast hk)] using hC (log k)
  exact hup.sub hlo

/-! ### Log likelihood in shape and log rate -/

variable {n : ℕ}

private def value (x : Fin n → ℕ) (p : ℝ × ℝ) : ℝ := ∑ i, logRate p.1 (x i) p.2

private theorem likelihood_pos (x : Fin n → ℕ) {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    0 < likelihood x a r := Finset.prod_pos fun _ _ ↦ cell_pos ha hr _

private theorem log_likelihood_exp (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) (u : ℝ) :
    log (likelihood x a (exp u)) = value x (a, u) :=
  log_prod fun _ _ ↦ (cell_pos ha (exp_pos u) _).ne'

private theorem log_likelihood (x : Fin n → ℕ) {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    log (likelihood x a r) = value x (a, log r) := by
  rw [← log_likelihood_exp x ha, exp_log hr]

private theorem value_analytic (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) (u : ℝ) :
    AnalyticAt ℝ (value x) (a, u) := by
  apply Finset.analyticAt_fun_sum
  intro i _
  have h := cell_analytic ha u (x i)
  have hp : 0 < (fun p : ℝ × ℝ ↦ cellProb p.1 (exp p.2) (x i)) (a, u) :=
    cell_pos ha (exp_pos u) (x i)
  exact AnalyticAt.comp (g := log) (f := fun p : ℝ × ℝ ↦ cellProb p.1 (exp p.2) (x i))
    (analyticAt_log hp) h

private def score (x : Fin n → ℕ) (p : ℝ × ℝ) : ℝ := fderiv ℝ (value x) p (0, 1)

private theorem score_analytic (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) (u : ℝ) :
    AnalyticAt ℝ (score x) (a, u) :=
  (ContinuousLinearMap.apply ℝ ℝ ((0, 1) : ℝ × ℝ)).analyticAt _ |>.comp
    (value_analytic x ha u).fderiv

private theorem score_derivative (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) (u : ℝ) :
    HasDerivAt (fun v ↦ value x (a, v)) (score x (a, u)) u :=
  (value_analytic x ha u).differentiableAt.hasFDerivAt.comp_hasDerivAt u
    ((hasDerivAt_const u a).prodMk (hasDerivAt_id u))

private theorem score_sum (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) (u : ℝ) :
    score x (a, u) = ∑ i, deriv (logRate a (x i)) u := by
  have h := HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ logRate_derivative ha (x i) u)
  rw [(score_derivative x ha u).unique h]
  exact Finset.sum_congr rfl fun i _ ↦ ((logRate_derivative ha (x i) u).deriv).symm

private theorem score_curvature (x : Fin n → ℕ) (i : Fin n) {a : ℝ} (ha : 0 < a) (u : ℝ) :
    ∃ c < 0, HasDerivAt (fun v ↦ score x (a, v)) c u := by
  choose c hc hd using fun j ↦ logRate_curvature ha (x j) u
  refine ⟨∑ j, c j, Finset.sum_neg (fun j _ ↦ hc j) ⟨i, Finset.mem_univ i⟩, ?_⟩
  have h := HasDerivAt.fun_sum (u := Finset.univ) (fun j _ ↦ hd j)
  exact h.congr_of_eventuallyEq (Eventually.of_forall fun v ↦ score_sum x ha v)

private theorem score_strictAnti (x : Fin n → ℕ) (i : Fin n) {a : ℝ} (ha : 0 < a) :
    StrictAnti fun v ↦ score x (a, v) := by
  apply strictAnti_of_deriv_neg
  intro u
  obtain ⟨c, hc, hd⟩ := score_curvature x i ha u
  rwa [hd.deriv]

/-! ### The two scores and the rate profile -/

/-- Shape score: the derivative of the log likelihood in the shape at a held rate. -/
def shapeScore (x : Fin n → ℕ) (a r : ℝ) : ℝ := deriv (fun b ↦ log (likelihood x b r)) a

/-- Rate score: the derivative of the log likelihood in the rate at a held shape. -/
def rateScore (x : Fin n → ℕ) (a r : ℝ) : ℝ := deriv (fun t ↦ log (likelihood x a t)) r

/-- The rate that maximizes the likelihood at the held shape `a`. -/
def rate (x : Fin n → ℕ) (a : ℝ) : ℝ :=
  Classical.epsilon fun r ↦ r ∈ Ioi 0 ∧ IsMaxOn (likelihood x a) (Ioi 0) r

/-- The profile log likelihood of the shape. -/
def profile (x : Fin n → ℕ) (a : ℝ) : ℝ := log (likelihood x a (rate x a))

private theorem rate_spec {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    0 < rate x a ∧ IsMaxOn (likelihood x a) (Ioi 0) (rate x a) :=
  Classical.epsilon_spec (p := fun r ↦ r ∈ Ioi 0 ∧ IsMaxOn (likelihood x a) (Ioi 0) r)
    (Discrete3DGamma.held_shape hx ha).exists

private theorem rateScore_derivative (x : Fin n → ℕ) {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    HasDerivAt (fun t ↦ log (likelihood x a t)) (score x (a, log r) / r) r := by
  have h := (score_derivative x ha (log r)).comp r (hasDerivAt_log hr.ne')
  rw [← div_eq_mul_inv] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hr] with t ht
  exact log_likelihood x ha ht

private theorem rateScore_eq (x : Fin n → ℕ) {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    rateScore x a r = score x (a, log r) / r := (rateScore_derivative x ha hr).deriv

/-- The rate score written out. With `k = x i`, each observation contributes the
difference of `m * density (m * r)` at `m = k + 1` and `m = k`, over the cell probability. -/
theorem rateScore_formula (x : Fin n → ℕ) {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    rateScore x a r = ∑ i, (((x i : ℝ) + 1) * gammaPDFReal a 1 (((x i : ℝ) + 1) * r) -
      (x i : ℝ) * gammaPDFReal a 1 ((x i : ℝ) * r)) / cellProb a r (x i) := by
  have hf (m : ℝ) (hm : 0 ≤ m) : flux a (m * r) / r = m * gammaPDFReal a 1 (m * r) := by
    rcases hm.eq_or_lt with rfl | hm
    · simp [flux, zero_rpow ha.ne']
    · rw [flux_id (mul_pos hm hr)]
      field_simp
  rw [rateScore_eq x ha hr, score_sum x ha, Finset.sum_div]
  apply Finset.sum_congr rfl
  intro i _
  rw [(logRate_derivative ha (x i) (log r)).deriv, edge, edge, exp_log hr,
    ← hf _ (by positivity), ← hf _ (by positivity)]
  ring

private theorem shapeScore_derivative (x : Fin n → ℕ) {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    HasDerivAt (fun b ↦ log (likelihood x b r)) (fderiv ℝ (value x) (a, log r) (1, 0)) a := by
  have hg : HasDerivAt (fun b : ℝ ↦ (b, log r)) ((1 : ℝ), (0 : ℝ)) a :=
    (hasDerivAt_id a).prodMk (hasDerivAt_const a (log r))
  have h := HasFDerivAt.comp_hasDerivAt (f := fun b : ℝ ↦ (b, log r)) a
    (value_analytic x ha (log r)).differentiableAt.hasFDerivAt hg
  apply h.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds ha] with b hb
  exact log_likelihood x hb hr

private theorem score_rate {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    score x (a, log (rate x a)) = 0 := by
  have hr := rate_spec hx ha
  have hm : IsLocalMax (fun t ↦ log (likelihood x a t)) (rate x a) := by
    filter_upwards [Ioi_mem_nhds hr.1] with t ht
    exact log_le_log (likelihood_pos x ha ht) (hr.2 ht)
  have h := hm.hasDerivAt_eq_zero (rateScore_derivative x ha hr.1)
  exact (div_eq_zero_iff.mp h).resolve_right hr.1.ne'

/-- At each shape the rate score has exactly one positive zero, the maximizing rate. -/
theorem rateScore_eq_zero_iff {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a r : ℝ}
    (ha : 0 < a) (hr : 0 < r) : rateScore x a r = 0 ↔ r = rate x a := by
  obtain ⟨i, _⟩ := id hx
  have hs := rate_spec hx ha
  rw [rateScore_eq x ha hr, div_eq_zero_iff, or_iff_left hr.ne', ← score_rate hx ha]
  constructor
  · intro h
    exact log_injOn_pos hr hs.1 ((score_strictAnti x i ha).injective h)
  · rintro rfl
    rfl

/-- At each shape the maximizing rate is positive and is the only maximizer. -/
theorem rate_isMaxOn_iff {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) (r : ℝ) :
    (0 < r ∧ IsMaxOn (likelihood x a) (Ioi 0) r) ↔ r = rate x a := by
  constructor
  · intro h
    exact (Discrete3DGamma.held_shape hx ha).unique h (rate_spec hx ha)
  · rintro rfl
    exact rate_spec hx ha

/-- The rate score crosses zero with strictly negative derivative. -/
theorem rateScore_crossing {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    deriv (rateScore x a) (rate x a) < 0 := by
  obtain ⟨i, _⟩ := id hx
  have hr := (rate_spec hx ha).1
  obtain ⟨c, hc, hd⟩ := score_curvature x i ha (log (rate x a))
  have h := (hd.comp (rate x a) (hasDerivAt_log hr.ne')).div (hasDerivAt_id (rate x a)) hr.ne'
  have he : rateScore x a =ᶠ[𝓝 (rate x a)]
      ((fun v ↦ score x (a, v)) ∘ log) / id := by
    filter_upwards [Ioi_mem_nhds hr] with t ht
    exact rateScore_eq x ha ht
  rw [(h.congr_of_eventuallyEq he).deriv]
  simp only [Function.comp_apply, id_eq, score_rate hx ha, zero_mul, sub_zero]
  have : c * (rate x a)⁻¹ * rate x a = c := inv_mul_cancel_right₀ hr.ne' c
  rw [this]
  exact div_neg_of_neg_of_pos hc (by positivity)

private theorem log_rate_analytic {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    AnalyticAt ℝ (fun b ↦ log (rate x b)) a := by
  obtain ⟨i, _⟩ := id hx
  obtain ⟨c, hc, hd⟩ := score_curvature x i ha (log (rate x a))
  obtain ⟨G, hG, _, hzero⟩ := CX1Analytic.implicit_second (score_analytic x ha _) hd hc.ne
  apply hG.congr
  filter_upwards [hzero, Ioi_mem_nhds ha] with b hb hb0
  rw [score_rate hx ha, ← score_rate hx hb0] at hb
  exact (score_strictAnti x i hb0).injective hb

/-- The maximizing rate is a real analytic function of the shape. -/
theorem rate_analytic {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) :
    AnalyticOnNhd ℝ (rate x) (Ioi 0) := by
  intro a ha
  apply (log_rate_analytic hx ha).rexp.congr
  filter_upwards [Ioi_mem_nhds (mem_Ioi.mp ha)] with b hb
  exact exp_log (rate_spec hx hb).1

/-- The profile log likelihood is real analytic on all positive shapes. -/
theorem profile_analytic {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) :
    AnalyticOnNhd ℝ (profile x) (Ioi 0) := by
  intro a ha
  have h := (value_analytic x ha (log (rate x a))).comp (f := fun b ↦ (b, log (rate x b)))
    (analyticAt_id.prod (log_rate_analytic hx ha))
  apply h.congr
  filter_upwards [Ioi_mem_nhds (mem_Ioi.mp ha)] with b hb
  exact (log_likelihood x hb (rate_spec hx hb).1).symm

/-- The profile derivative is the shape score at the maximizing rate. -/
theorem profile_derivative {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    deriv (profile x) a = shapeScore x a (rate x a) := by
  have hr := (rate_spec hx ha).1
  have hl := (log_rate_analytic hx ha).differentiableAt.hasDerivAt
  let d := deriv (fun b ↦ log (rate x b)) a
  have hg : HasDerivAt (fun b : ℝ ↦ (b, log (rate x b))) ((1 : ℝ), d) a :=
    (hasDerivAt_id a).prodMk hl
  have h := HasFDerivAt.comp_hasDerivAt (f := fun b : ℝ ↦ (b, log (rate x b))) a
    (value_analytic x ha (log (rate x a))).differentiableAt.hasFDerivAt hg
  have he : profile x =ᶠ[𝓝 a] value x ∘ fun b ↦ (b, log (rate x b)) := by
    filter_upwards [Ioi_mem_nhds ha] with b hb
    exact log_likelihood x hb (rate_spec hx hb).1
  rw [(h.congr_of_eventuallyEq he).deriv, shapeScore, (shapeScore_derivative x ha hr).deriv]
  have hv : ((1 : ℝ), d) = (1, 0) + d • ((0 : ℝ), (1 : ℝ)) := by ext <;> simp
  change fderiv ℝ (value x) (a, log (rate x a)) (1, d) = _
  rw [hv, map_add, map_smul]
  have hz : fderiv ℝ (value x) (a, log (rate x a)) (0, 1) = 0 := score_rate hx ha
  rw [hz, smul_zero, add_zero]

/-! ### The explicit shape interval -/

/-- An explicit compact shape interval, computed from the likelihood at `(1, 1)` and
two occupied cells `x i + 1 < x j`. -/
def shapeBox (x : Fin n → ℕ) (i j : Fin n) : Set ℝ :=
  Icc (min 1 ((x j : ℝ) * likelihood x 1 1 / 2))
    (((((x j : ℝ) - (x i + 1)) / (x j + (x i + 1))) ^ 2 * likelihood x 1 1)⁻¹)

private theorem gamma_half {a : ℝ} (ha : 0 < a) (ha1 : a ≤ 1) : 1 / 2 ≤ Gamma (a + 1) := by
  have hm := Gamma_strictMonoOn_Ici.monotoneOn (show (2 : ℝ) ∈ Ici 2 by simp)
    (show a + 1 + 1 ∈ Ici (2 : ℝ) by simp only [mem_Ici]; linarith) (by linarith)
  rw [Gamma_two, Gamma_add_one (by positivity)] at hm
  have hg := Gamma_pos_of_pos (show 0 < a + 1 by positivity)
  nlinarith

/-- Every parameter pair at least as good as `(1, 1)` has its shape in the interval. -/
theorem shape_mem_box {x : Fin n → ℕ} {i j : Fin n} (hij : x i + 1 < x j) {a r : ℝ}
    (ha : 0 < a) (hr : 0 < r) (h : likelihood x 1 1 ≤ likelihood x a r) :
    a ∈ shapeBox x i j := by
  have hV := likelihood_pos x one_pos one_pos
  have hj : 0 < x j := by omega
  have hj' : (0 : ℝ) < x j := by exact_mod_cast hj
  have hi := h.trans (likelihood_le_cell x hr i)
  have hJ := h.trans (likelihood_le_cell x hr j)
  constructor
  · rcases le_or_gt a 1 with h1 | h1
    · apply (min_le_right _ _).trans
      have hb := hJ.trans (cell_small_shape ha h1 hr hj)
      have hg := gamma_half ha h1
      rw [le_div_iff₀ (by positivity)] at hb
      nlinarith [mul_le_mul_of_nonneg_left hg (mul_pos hV hj').le]
    · exact (min_le_left _ _).trans h1.le
  · have hp := (le_min hi hJ).trans (cell_pair_large_shape ha hr hij)
    have he : 0 < ((x j : ℝ) - (x i + 1)) / (x j + (x i + 1)) := by
      apply div_pos _ (by positivity)
      apply sub_pos.mpr
      exact_mod_cast hij
    have h1 := (le_inv_mul_iff₀' (c := (((x j : ℝ) - (x i + 1)) / (x j + (x i + 1))) ^ 2 * a)
      (by positivity)).mp (by simpa using hp : _ ≤ _⁻¹ * (1 : ℝ))
    rw [← mul_one (_⁻¹)]
    apply (le_inv_mul_iff₀' (by positivity)).2
    linarith

private theorem box_pos {x : Fin n → ℕ} {i j : Fin n} (hij : x i + 1 < x j) :
    shapeBox x i j ⊆ Ioi 0 := by
  intro a ha
  have hj' : (0 : ℝ) < x j := by exact_mod_cast (show 0 < x j by omega)
  exact (lt_min one_pos (by positivity [likelihood_pos x one_pos one_pos])).trans_le ha.1

/-! ### The finite list -/

/-- Global maximizers of the likelihood over all positive shapes and rates. -/
def maximizers (x : Fin n → ℕ) : Set (ℝ × ℝ) :=
  {p | 0 < p.1 ∧ 0 < p.2 ∧ ∀ b > 0, ∀ t > 0, likelihood x b t ≤ likelihood x p.1 p.2}

/-- Joint stationary points with shape in the explicit interval. -/
def candidates (x : Fin n → ℕ) (i j : Fin n) : Set (ℝ × ℝ) :=
  {p | p.1 ∈ shapeBox x i j ∧ 0 < p.2 ∧ shapeScore x p.1 p.2 = 0 ∧ rateScore x p.1 p.2 = 0}

/-- The candidates are the profile's critical shapes in the interval, each with its rate. -/
theorem candidates_eq_image {x : Fin n → ℕ} {i j : Fin n} (hij : x i + 1 < x j) :
    candidates x i j =
      (fun a ↦ (a, rate x a)) '' {a ∈ shapeBox x i j | deriv (profile x) a = 0} := by
  have hx : ∃ k, 0 < x k := ⟨j, by omega⟩
  ext ⟨a, r⟩
  constructor
  · rintro ⟨hb, hr, hs, ht⟩
    have ha : 0 < a := box_pos hij hb
    have he : r = rate x a := (rateScore_eq_zero_iff hx ha hr).mp ht
    refine ⟨a, ⟨hb, ?_⟩, by rw [he]⟩
    rw [profile_derivative hx ha, ← he]
    exact hs
  · rintro ⟨b, ⟨hb, hd⟩, he⟩
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj he
    have ha : 0 < b := box_pos hij hb
    have hr := (rate_spec hx ha).1
    exact ⟨hb, hr, profile_derivative hx ha ▸ hd, (rateScore_eq_zero_iff hx ha hr).mpr rfl⟩

private theorem profile_nonconstant {x : Fin n → ℕ} {i j : Fin n} (hij : x i + 1 < x j) :
    ∃ a ∈ Ioi (0 : ℝ), deriv (profile x) a ≠ 0 := by
  have hx : ∃ k, 0 < x k := ⟨j, by omega⟩
  by_contra! h
  let l := min 1 ((x j : ℝ) * likelihood x 1 1 / 2)
  have hl : 0 < l := by
    have hj' : (0 : ℝ) < x j := by exact_mod_cast (show 0 < x j by omega)
    exact lt_min one_pos (by positivity [likelihood_pos x one_pos one_pos])
  have hl' : 0 < l / 2 := by positivity
  have hc : profile x (l / 2) = profile x 1 :=
    isOpen_Ioi.is_const_of_deriv_eq_zero (convex_Ioi (0 : ℝ)).isPreconnected
      (fun a ha ↦ (profile_analytic hx a ha).differentiableAt.differentiableWithinAt)
      h hl' (mem_Ioi.mpr one_pos)
  have hr := (rate_spec hx hl').1
  have h1 := rate_spec hx one_pos
  have he : likelihood x (l / 2) (rate x (l / 2)) = likelihood x 1 (rate x 1) :=
    log_injOn_pos (likelihood_pos x hl' hr) (likelihood_pos x one_pos h1.1) hc
  have hm := (shape_mem_box hij hl' hr (he ▸ h1.2 (mem_Ioi.mpr one_pos))).1
  change l ≤ l / 2 at hm
  linarith

/-- The candidate list is finite. -/
theorem candidates_finite {x : Fin n → ℕ} {i j : Fin n} (hij : x i + 1 < x j) :
    (candidates x i j).Finite := by
  have hx : ∃ k, 0 < x k := ⟨j, by omega⟩
  rw [candidates_eq_image hij]
  exact (CX1Analytic.finite_zeros (convex_Ioi (0 : ℝ)).isPreconnected isCompact_Icc
    (box_pos hij) (profile_analytic hx).deriv (profile_nonconstant hij)).image _

/-- Every global maximizer is on the candidate list. -/
theorem maximizers_subset_candidates {x : Fin n → ℕ} {i j : Fin n} (hij : x i + 1 < x j) :
    maximizers x ⊆ candidates x i j := by
  rintro ⟨a, r⟩ ⟨ha, hr, hm⟩
  refine ⟨shape_mem_box hij ha hr (hm 1 one_pos 1 one_pos), hr, ?_, ?_⟩
  · apply IsLocalMax.deriv_eq_zero
    filter_upwards [Ioi_mem_nhds ha] with b hb
    exact log_le_log (likelihood_pos x hb hr) (hm b hb r hr)
  · apply IsLocalMax.deriv_eq_zero
    filter_upwards [Ioi_mem_nhds hr] with t ht
    exact log_le_log (likelihood_pos x ha ht) (hm a ha t ht)

/-- Finite procedure for a sample with two occupied cells `x i + 1 < x j`. The joint
stationary points with shape in the explicit interval form a finite set, and the global
maximizers are exactly its members of greatest likelihood. At least one exists. -/
theorem finite_procedure {x : Fin n → ℕ} {i j : Fin n} (hij : x i + 1 < x j) :
    (candidates x i j).Finite ∧ (maximizers x).Nonempty ∧
      maximizers x = {p ∈ candidates x i j | ∀ q ∈ candidates x i j,
        likelihood x q.1 q.2 ≤ likelihood x p.1 p.2} := by
  obtain ⟨a, ha, r, hr, hm⟩ := AllFreeDGamma.separated_attains hij
  have hne : (a, r) ∈ maximizers x := ⟨ha, hr, hm⟩
  refine ⟨candidates_finite hij, ⟨_, hne⟩, ?_⟩
  ext p
  constructor
  · intro hp
    exact ⟨maximizers_subset_candidates hij hp, fun q hq ↦
      hp.2.2 q.1 (box_pos hij hq.1) q.2 hq.2.1⟩
  · rintro ⟨hp, hmax⟩
    have h1 : 0 < p.1 := box_pos hij hp.1
    have h2 : likelihood x a r ≤ likelihood x p.1 p.2 :=
      hmax (a, r) (maximizers_subset_candidates hij hne)
    exact ⟨h1, hp.2.1, fun b hb t ht ↦ (hm b hb t ht).trans h2⟩

/-- A nonempty sample has a global maximizer exactly when its counts have range at least two. -/
theorem maximizers_nonempty_iff (hn : 0 < n) (x : Fin n → ℕ) :
    (maximizers x).Nonempty ↔ ∃ i j, x i + 1 < x j := by
  rw [← AllFreeDGamma.all_free_exists_iff hn x]
  constructor
  · rintro ⟨p, ha, hr, hm⟩
    exact ⟨p.1, ha, p.2, hr, hm⟩
  · rintro ⟨a, ha, r, hr, hm⟩
    exact ⟨(a, r), ha, hr, hm⟩

/-- Every nonempty sample has finitely many global maximizers (possibly none). -/
theorem maximizers_finite (hn : 0 < n) (x : Fin n → ℕ) : (maximizers x).Finite := by
  rcases (maximizers x).eq_empty_or_nonempty with h | h
  · rw [h]
    exact finite_empty
  · obtain ⟨i, j, hij⟩ := (maximizers_nonempty_iff hn x).mp h
    exact (candidates_finite hij).subset (maximizers_subset_candidates hij)

end

end UnivariateML.AE17DGamma

end
