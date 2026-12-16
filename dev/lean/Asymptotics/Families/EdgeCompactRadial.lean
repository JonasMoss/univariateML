module

public import Asymptotics.Families.EdgeHardContact
public import Asymptotics.Families.EdgeFamily
public import Asymptotics.Families.StudentNuisance

set_option linter.style.header false

/-! # A common radial tail condition for held-shape half laws

A lower bound on the loss by a logarithm with coefficient above one
half yields an integrable reference log likelihood and a radial upper
bound for two-piece trials. Both power and Student losses satisfy this
condition for every fixed positive shape.

## Deviations

The constants may depend on the fixed shape. The stated loss bounds
concern residuals in physical units at true broad scale one.
-/

@[expose] public section

open Set Real MeasureTheory
namespace Asymptotics.ThinEdge

structure RadialLoss (L φ : ℝ → ℝ) (c : ℝ) : Prop where
  peak : 0 < c
  probability : IsProbabilityMeasure (halfLaw L c)
  cont : Continuous φ
  zero : φ 0 = 0
  mono : MonotoneOn φ (Ici 0)
  rescale : ∀ x : ℝ, L (c * x) = φ x
  tail : ∃ a B : ℝ, 1 / 2 < a ∧ ∀ x : ℝ, 0 ≤ x → a * log (1 + x ^ 2 / 2) ≤ B + φ x

variable {v : ℝ}

theorem power_radial (hv : 0 < v) :
    RadialLoss (power (powerScale v) v) (powPhi v) (powerScale v) := by
  have hc := powerScale_pos hv
  refine ⟨hc,power_probability hv,continuous_rpow_const hv.le,zero_rpow hv.ne',
    (powPhi_strict hv).monotoneOn,fun x ↦ ?_,?_⟩
  · rw [power,powPhi,mul_div_cancel_left₀ _ hc.ne']
  let t := 2 / v
  have ht : 0 < t := by unfold t; positivity
  refine ⟨1,log 2 + |t * log t|,by norm_num,?_⟩
  intro x hx
  rw [one_mul,powPhi]
  rcases le_total x 1 with h|h
  · have hh : 1 + x ^ 2 / 2 ≤ 2 := by nlinarith
    exact (log_le_log (by positivity) hh).trans
      ((le_add_of_nonneg_right (abs_nonneg _)).trans (le_add_of_nonneg_right (rpow_nonneg hx _)))
  have hx' := zero_lt_one.trans_le h
  have hlog := log_le_log (by positivity : 0 < 1 + x ^ 2 / 2)
    (show 1 + x ^ 2 / 2 ≤ 2 * x ^ 2 by nlinarith)
  rw [log_mul (by norm_num) (by positivity),log_pow,Nat.cast_ofNat] at hlog
  have he := log_le_sub_one_of_pos (show 0 < x ^ v / t by positivity)
  rw [log_div (by positivity) ht.ne',log_rpow hx'] at he
  have hd := mul_le_mul_of_nonneg_left he ht.le
  rw [mul_sub,mul_sub,mul_div_cancel₀ _ ht.ne',← mul_assoc,
    show t * v = 2 by unfold t; field_simp] at hd
  linarith [le_abs_self (t * log t)]

theorem student_radial (hv : 0 < v) :
    RadialLoss (student (studentScale v) v) (stuPhi v) (studentScale v) := by
  have hc := studentScale_pos hv
  refine ⟨hc,student_probability hv,?_,?_,(stuPhi_strict hv).monotoneOn,fun x ↦ ?_,?_⟩
  · unfold stuPhi
    fun_prop (disch := intros; positivity)
  · simp [stuPhi]
  · rw [student,stuPhi,mul_div_cancel_left₀ _ hc.ne']
  refine ⟨(v + 1) / 2,(v + 1) / 2 * log (1 + v),by linarith,?_⟩
  intro x _
  rw [stuPhi,← mul_add,← log_mul (by positivity) (by positivity)]
  apply mul_le_mul_of_nonneg_left (log_le_log (by positivity) _) (by positivity)
  rw [add_mul,one_mul,mul_add,mul_div_cancel₀ _ hv.ne']
  nlinarith [sq_nonneg x,show 0 ≤ x ^ 2 / v by positivity]

variable {L φ : ℝ → ℝ} {c : ℝ}

theorem RadialLoss.nonneg (h : RadialLoss L φ c) {x : ℝ} (hx : 0 ≤ x) : 0 ≤ φ x :=
  h.zero.ge.trans (h.mono le_rfl hx hx)

theorem RadialLoss.density (h : RadialLoss L φ c) (x : ℝ) :
    halfDensity L c x = c * exp (-φ x) := by rw [halfDensity,h.rescale]

private theorem RadialLoss.density_measurable (h : RadialLoss L φ c) :
    Measurable (halfDensity L c) := by
  rw [funext h.density]
  exact (continuous_const.mul (Real.continuous_exp.comp h.cont.neg)).measurable

theorem RadialLoss.integrable (h : RadialLoss L φ c) : Integrable φ (halfLaw L c) := by
  obtain ⟨a,B,ha,hB⟩ := h.tail
  have hc := h.peak
  have ha' : 0 < a := by linarith
  obtain ⟨b,hb,hb'⟩ := exists_between ha
  let t := b / a
  have ht : 0 < t := div_pos (by linarith) ha'
  have ht' : 0 < 1 - t := sub_pos.mpr ((div_lt_one ha').mpr hb')
  have hta : t * a = b := div_mul_cancel₀ _ ha'.ne'
  have hi : Integrable (fun x : ℝ ↦ (1 + x ^ 2 / 2) ^ (-b)) := by
    simpa [div_eq_mul_inv,mul_comm] using
      (StudentCommon.kernel_integrable_shift (m := 0) (t := 1 / 2) hb (by norm_num))
  rw [halfLaw,integrable_withDensity_iff_integrable_smul' h.density_measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply (hi.restrict.const_mul (c * exp (t * B) / (1 - t))).mono'
    (h.density_measurable.ennreal_ofReal.ennreal_toReal.smul h.cont.measurable).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  have hn := h.nonneg (mem_Ioi.mp hx).le
  have hs := mul_le_mul_of_nonneg_left (hB x (mem_Ioi.mp hx).le) ht.le
  rw [← mul_assoc,hta] at hs
  have he := exp_le_exp.mpr (show -t * φ x ≤ t * B + log (1 + x ^ 2 / 2) * -b by linarith)
  rw [exp_add,← rpow_def_of_pos (by positivity)] at he
  change ‖(ENNReal.ofReal (halfDensity L c x)).toReal • φ x‖ ≤ _
  rw [h.density, ENNReal.toReal_ofReal (by positivity), smul_eq_mul,
    Real.norm_of_nonneg (by positivity)]
  calc
    _ = c * (exp (-φ x) * ((1 - t) * φ x)) / (1 - t) := by field_simp
    _ ≤ c * (exp (-φ x) * exp ((1 - t) * φ x)) / (1 - t) := by
      gcongr
      exact le_trans (le_add_of_nonneg_right zero_le_one) (add_one_le_exp _)
    _ = c * exp (-t * φ x) / (1 - t) := by rw [← exp_add]; ring_nf
    _ ≤ c * (exp (t * B) * (1 + x ^ 2 / 2) ^ (-b)) / (1 - t) := by gcongr
    _ = _ := by ring


theorem RadialLoss.interval_bound (h : RadialLoss L φ c) (m d : ℝ) (hd : 0 < d) :
    (halfLaw L c (Icc (m - 2 * d) (m + 2 * d))).toReal ≤ c * (4 * d) := by
  let S := Icc (m - 2 * d) (m + 2 * d)
  have hS : MeasurableSet S := measurableSet_Icc
  have hc := h.peak
  have hle : halfLaw L c S ≤ ENNReal.ofReal c * volume S := by
    rw [halfLaw,withDensity_apply _ hS,Measure.restrict_restrict hS]
    calc
      _ ≤ ∫⁻ _ in S ∩ Ioi (0 : ℝ), ENNReal.ofReal c := by
        apply lintegral_mono_ae
        filter_upwards [ae_restrict_mem (hS.inter measurableSet_Ioi)] with x hx
        rw [h.density]
        exact ENNReal.ofReal_le_ofReal (mul_le_of_le_one_right hc.le
          (Real.exp_le_one_iff.mpr (neg_nonpos.mpr (h.nonneg (mem_Ioi.mp hx.2).le))))
      _ = ENNReal.ofReal c * volume (S ∩ Ioi (0 : ℝ)) := by rw [setLIntegral_const]
      _ ≤ _ := mul_le_mul_right (measure_mono inter_subset_left) _
  have hm : volume S = ENNReal.ofReal (4 * d) := by
    unfold S
    rw [Real.volume_Icc]
    congr 1
    ring
  rw [hm,← ENNReal.ofReal_mul hc.le] at hle
  exact (ENNReal.toReal_mono ENNReal.ofReal_ne_top hle).trans_eq
    (ENNReal.toReal_ofReal (by positivity))

end Asymptotics.ThinEdge
