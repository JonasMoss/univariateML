module

public import Asymptotics.Families.GedSubunitMoments
public import Asymptotics.Families.SgedSubunitMoments
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false

public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Cusp

/-- A positive continuous density cannot remove a nonintegrable one-sided
power singularity. This applies even if the score is assigned a finite value
at the join itself. -/
theorem not_integrable_power_right {f S : ℝ → ℝ} {m w a k : ℝ}
    (hf : Measurable f) (hpos : ∀ x, 0 ≤ f x)
    (hc : ContinuousAt f m) (hm : 0 < f m)
    (hw : 0 < w) (ha : 0 < a) (hk : k ≤ -1)
    (hS : ∀ x > m, S x ^ 2 = a * ((x-m)/w)^k) :
    ¬ Integrable (fun x ↦ S x ^ 2)
      (volume.withDensity (fun x ↦ ENNReal.ofReal (f x))) := by
  intro hi
  have hi' := (integrable_withDensity_iff_integrable_smul' hf.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)).mp hi
  simp only [ENNReal.toReal_ofReal (hpos _), smul_eq_mul] at hi'
  have hn : ∀ᶠ x in 𝓝 m, f m / 2 < f x :=
    hc.eventually (lt_mem_nhds (by linarith : f m / 2 < f m))
  obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp hn
  have hI : IntegrableOn (fun x ↦ f x * S x ^ 2) (Ioo m (m+δ)) := hi'.integrableOn
  have hI' : IntervalIntegrable (fun x ↦ f x * S x ^ 2) volume m (m+δ) :=
    (intervalIntegrable_iff_integrableOn_Ioo_of_le (by linarith)).mpr hI
  have hshift := hI'.comp_add_left m
  rw [sub_self,add_sub_cancel_left] at hshift
  have hJ := (intervalIntegrable_iff_integrableOn_Ioo_of_le hδ.le).mp hshift
  let C := f m / 2 * a * (w⁻¹)^k
  have hC : 0 < C := by dsimp [C]; positivity
  have hpow : IntegrableOn (fun x : ℝ ↦ C*x^k) (Ioo 0 δ) := by
    apply hJ.mono'
    · exact (measurable_const.mul (show Measurable (fun x : ℝ ↦ x^k) by fun_prop)).aestronglyMeasurable
    · filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
      have hx0 : 0 < x := hx.1
      have hfx := hball (show m+x ∈ Metric.ball m δ by
        rw [Metric.mem_ball, Real.dist_eq,add_sub_cancel_left,abs_of_pos hx0]
        exact hx.2)
      have he := hS (m+x) (by linarith)
      rw [add_sub_cancel_left, div_eq_mul_inv, mul_rpow hx0.le (inv_nonneg.mpr hw.le)] at he
      simp only [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hC.le (rpow_nonneg hx0.le _))]
      rw [he]
      dsimp [C]
      calc
        _ = f m / 2 * (a * (x^k * (w⁻¹)^k)) := by ring
        _ ≤ f (m+x) * (a * (x^k * (w⁻¹)^k)) :=
          mul_le_mul_of_nonneg_right hfx.le (by positivity)
  have hpow' := hpow.const_mul C⁻¹
  simp only [← mul_assoc, inv_mul_cancel₀ hC.ne',one_mul] at hpow'
  exact (not_lt.mpr hk) ((intervalIntegral.integrableOn_Ioo_rpow_iff hδ).mp hpow')

end Asymptotics.Cusp

namespace Asymptotics.GedSubunit

theorem location_score_not_memLp {p : Parameter} (hp : p ∈ domain) (hv : p.2.2 ≤ 1/2) :
    ¬ MemLp (locationScore p) 2 (law p) := by
  intro h
  apply Cusp.not_integrable_power_right (f := density p) (S := locationScore p)
    (m := p.1) (w := p.2.1) (a := (p.2.2/p.2.1)^2) (k := 2*p.2.2-2)
    (measurable_density p) (fun x ↦ (exp_pos _).le)
    (continuous_exp.comp (continuous_logDensity_obs hp)).continuousAt
    (exp_pos _) hp.1 (sq_pos_of_pos (div_pos hp.2 hp.1)) (by linarith)
  · intro x hx
    rw [location_score_sq p hp hx.ne',abs_of_pos (sub_pos.mpr hx)]
  · exact h.integrable_sq

end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter density law density_measurable density_pos)

theorem join_score_not_memLp {p : Parameter} (hp : p ∈ domain) (hv : p.1 ≤ 1/2) :
    ¬ MemLp (joinScore p) 2 (law p) := by
  intro h
  have hc : Continuous (density p) := by
    unfold density SgedKernel.logDensity SgedKernel.loss
    apply continuous_exp.comp
    apply continuous_const.sub
    exact (((continuous_const.sub continuous_id).max continuous_const).div_const _ |>.rpow_const
      (fun _ ↦ Or.inr hp.1.le)).add
      (((continuous_id.sub continuous_const).max continuous_const).div_const _ |>.rpow_const
      (fun _ ↦ Or.inr hp.1.le))
  apply Cusp.not_integrable_power_right (f := density p) (S := joinScore p)
    (m := p.2.1) (w := p.2.2.2) (a := (p.1/p.2.2.2)^2) (k := 2*p.1-2)
    (density_measurable p) (fun x ↦ (density_pos p x).le) hc.continuousAt
    (density_pos p _) hp.2.2 (sq_pos_of_pos (div_pos hp.1 hp.2.2)) (by linarith)
  · intro x hx
    unfold joinScore
    rw [if_neg (not_lt.mpr hx.le),if_pos hx,mul_pow,
      ← rpow_natCast (((x-p.2.1)/p.2.2.2)^(p.1-1)) 2,← rpow_mul (div_nonneg (sub_nonneg.mpr hx.le) hp.2.2.le)]
    congr 2
    norm_num
    ring
  · exact h.integrable_sq

end Asymptotics.SgedSubunit
end
