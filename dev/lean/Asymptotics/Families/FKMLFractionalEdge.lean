module

public import Asymptotics.Families.FKMLFractionalTail
public import Asymptotics.Edge.General
public import Asymptotics.Families.FKMLFractionalDensity
import all Asymptotics.Families.FKMLWindows
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The FKML normalized gap satisfies the power edge density hypotheses

Apply the one-dimensional change of variables on the preimage of each test set.
The probability argument is recovered by the gap CDF. The power CDF asymptotic
then gives the reciprocal Jacobian asymptotic for every opposite shape.

## Deviations
The PDF is needed only on an interval next to the active endpoint. Its
extension outside this interval has no asserted density interpretation.
-/

@[expose] public section
noncomputable section

open Real Filter MeasureTheory Set Topology Asymptotics.FKMLWindows
namespace Asymptotics.FKMLFractional

variable {t r : ℝ}

def jac (t r p : ℝ) := t * (p ^ (t - 1) + (1-p) ^ (r-1))

theorem jac_pos (ht : 0 < t) {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) : 0 < jac t r p :=
  (FKMLFractionalDensity.score_derivative ht hp).1

theorem gap_deriv (ht : 0 < t) {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (gap t r) (jac t r p) p :=
  (FKMLFractionalDensity.score_derivative ht hp).2.1

def pdf (t r : ℝ) (C : ℝ → ℝ) (d : ℝ) := |(jac t r (C d))⁻¹|

theorem density_limit {C : ℝ → ℝ} (ht : t ∈ Ioo (0 : ℝ) 1)
    (hc : Tendsto (fun d : ℝ ↦ C d / d ^ (1/t)) (𝓝[>] 0) (𝓝 1)) :
    Tendsto (fun d : ℝ ↦ pdf t r C d / (1 * (1/t) * d ^ (1/t-1))) (𝓝[>] 0) (𝓝 1) := by
  have ht0 := ht.1
  have ht1 := sub_pos.mpr ht.2
  have hd : Tendsto (fun d : ℝ ↦ d ^ (1/t)) (𝓝[>] 0) (𝓝 0) := by
    simpa only [Real.zero_rpow (show (1:ℝ)/t ≠ 0 by positivity)] using
      (Real.continuousAt_rpow_const 0 (1/t) (.inr (by positivity))).continuousWithinAt
        (s := Ioi (0:ℝ)) |>.tendsto
  have hC : Tendsto C (𝓝[>] 0) (𝓝 0) := by
    have aux := hc.mul hd
    rw [one_mul] at aux
    refine aux.congr' ?_
    filter_upwards [self_mem_nhdsWithin] with d (hd : 0 < d)
    exact div_mul_cancel₀ _ (Real.rpow_pos_of_pos hd _).ne'
  have hn := hc.rpow (tendsto_const_nhds (x := 1-t)) (Or.inl one_ne_zero)
  have hp := hC.rpow (tendsto_const_nhds (x := 1-t)) (.inr ht1)
  have hq := ((tendsto_const_nhds (x := (1:ℝ))).sub hC).rpow
    (tendsto_const_nhds (x := r-1)) (.inl (by simp))
  have hu := (tendsto_const_nhds (x := (1:ℝ))).add (hp.mul hq)
  simp only [Real.one_rpow, Real.zero_rpow ht1.ne', zero_mul, add_zero] at hn hu
  have hv := hn.div hu one_ne_zero
  rw [div_one] at hv
  refine hv.congr' ?_
  filter_upwards [self_mem_nhdsWithin, hc.eventually (lt_mem_nhds zero_lt_one),
    hC.eventually (gt_mem_nhds zero_lt_one)] with d (hd : 0 < d) hdp hlt
  have hpos := Real.rpow_pos_of_pos hd (1/t)
  have hc0 : 0 < C d := (div_pos_iff_of_pos_right hpos).mp hdp
  have hj := jac_pos (r := r) ht0 (show C d ∈ Ioo (0:ℝ) 1 from ⟨hc0,hlt⟩)
  simp only [Pi.div_apply, pdf,
    abs_of_pos (inv_pos.mpr hj), Real.div_rpow hc0.le hpos.le, ← Real.rpow_mul hd.le,
    show 1/t * (1-t) = 1/t-1 by field_simp]
  unfold jac
  rw [show t - 1 = -(1-t) by ring, Real.rpow_neg hc0.le]
  have h1 : 0 < 1-C d := sub_pos.mpr hlt
  field_simp

theorem small_image (ht : 0 < t) (r : ℝ) :
    Ioc 0 (gap t r (1/2)) ⊆ gap t r '' Ioo 0 1 := by
  have hz : gap t r 0 = 0 := by
    simp [gap, opposite, Real.zero_rpow ht.ne']
  have cont : ContinuousOn (gap t r) (Icc 0 (1/2)) := by
    intro p hp
    have h : 0 < 1-p := by linarith [hp.2]
    have hs : ContinuousAt (fun p : ℝ ↦ 1-p) p := by fun_prop
    apply ContinuousAt.continuousWithinAt
    apply (Real.continuousAt_rpow_const p t (.inr ht.le)).add
    apply continuousAt_const.mul
    unfold opposite
    by_cases h0 : r = 0
    · simp only [h0, ite_true]
      exact (hs.log h.ne').neg
    · simp only [ite_eq_right_of_eq_false, eq_false h0]
      exact (continuousAt_const.sub (hs.rpow_const (.inl h.ne'))).div_const _
  rintro d ⟨hd, hu⟩
  obtain ⟨p,hp,rfl⟩ := intermediate_value_Icc (by norm_num : (0:ℝ) ≤ 1/2)
    cont (show d ∈ Icc (gap t r 0) (gap t r (1/2)) from ⟨by rw [hz]; exact hd.le,hu⟩)
  refine ⟨p, ⟨lt_of_le_of_ne hp.1 ?_, by linarith [hp.2]⟩, rfl⟩
  rintro rfl
  exact hd.ne hz.symm

def cdfGap (t r d : ℝ) := (gapLaw t r).real (Iic d)

theorem gap_density (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1) 1) :
    Edge.EdgeDensity (gapLaw t r) 1 (1/t) (pdf t r (cdfGap t r)) := by
  refine ⟨?_, fun _ ↦ abs_nonneg _, ?_, density_limit ht (gap_tail ht hr)⟩
  · have hc : Monotone (cdfGap t r) := fun _ _ h ↦ measureReal_mono (Iic_subset_Iic.mpr h)
    have hm := hc.measurable
    unfold pdf jac
    fun_prop
  · have hδ : 0 < gap t r (1/2) := (Real.rpow_pos_of_pos (by norm_num : (0:ℝ)<1/2) t).trans_le
      (power_le_gap ht.1 hr (by constructor <;> norm_num))
    refine ⟨_, hδ, ?_⟩
    ext s hs
    let B := s ∩ Ioc 0 (gap t r (1/2))
    have hb : MeasurableSet B := hs.inter measurableSet_Ioc
    let A := gap t r ⁻¹' B ∩ Ioo 0 1
    have ha : MeasurableSet A := ((measurable_gap t r) hb).inter measurableSet_Ioo
    have he : gap t r '' A = B := by
      ext d
      constructor
      · rintro ⟨p,hp,rfl⟩
        exact hp.1
      · intro hd
        obtain ⟨p,hp,rfl⟩ := small_image ht.1 r hd.2
        exact ⟨p, ⟨hd,hp⟩, rfl⟩
    rw [Measure.restrict_apply hs, withDensity_apply _ hs, Measure.restrict_restrict hs,
      gapLaw, Measure.map_apply (measurable_gap t r) hb,
      Measure.restrict_apply ((measurable_gap t r) hb)]
    change volume A = ∫⁻ d in B, ENNReal.ofReal (pdf t r (cdfGap t r) d)
    conv_rhs => rw [← he, lintegral_image_eq_lintegral_abs_deriv_mul (f := gap t r) (f' := jac t r)
      ha (fun p hp ↦ (gap_deriv ht.1 hp.2).hasDerivWithinAt)
      ((gap_strictMonoOn ht.1 r).injOn.mono inter_subset_right)]
    rw [← setLIntegral_one A]
    apply lintegral_congr_ae
    filter_upwards [ae_restrict_mem ha] with p hp
    have hj := jac_pos (r := r) ht.1 hp.2
    simp [pdf, cdfGap, gap_cdf_eq ht.1 r hp.2, abs_of_pos hj, abs_of_pos (inv_pos.mpr hj),
      ← ENNReal.ofReal_mul hj.le, mul_inv_cancel₀ hj.ne']

theorem gap_edge (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1) 1) :
    Edge.EdgeLaw (gapLaw t r) 1 (1/t) :=
  ⟨one_div_pos.mpr ht.1, one_pos, gap_pos_ae ht.1 hr, gap_tail ht hr⟩

end Asymptotics.FKMLFractional
