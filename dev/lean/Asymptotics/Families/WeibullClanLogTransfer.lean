module

public import Asymptotics.Families.WeibullClanLargeShape

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.WeibullClan

/-- Exponential change of data variable for the two normalized densities. -/
theorem map_exp_density {L G : ℝ → ℝ} (hL : Integrable (fun y ↦ exp (L y)))
    (hG : IntegrableOn (fun x ↦ exp (G x)) (Ioi 0))
    (he : ∀ y,L y=G (exp y)+y) :
    (volume.withDensity (fun y ↦ ENNReal.ofReal (exp (L y)))).map exp=
      (volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (exp (G x))) := by
  ext S hS
  rw [Measure.map_apply measurable_exp hS,withDensity_apply _ (measurable_exp hS),
    withDensity_apply _ hS]
  rw [← ofReal_integral_eq_lintegral_ofReal hL.integrableOn
    (ae_of_all _ fun _ ↦ (exp_pos _).le),
    ← ofReal_integral_eq_lintegral_ofReal hG.integrableOn
    (ae_of_all _ fun _ ↦ (exp_pos _).le)]
  congr 1
  rw [← integral_indicator (measurable_exp hS), ← integral_indicator hS]
  have h := integral_comp_exp (S.indicator (fun x ↦ exp (G x)))
  simp only [smul_eq_mul] at h
  convert h using 1
  apply integral_congr_ae
  refine ae_of_all _ (fun y ↦ ?_)
  change (exp ⁻¹' S).indicator (fun y ↦ exp (L y)) y = exp y * S.indicator (fun x ↦ exp (G x)) (exp y)
  by_cases hy : exp y∈S
  · rw [indicator_of_mem (show y∈exp ⁻¹' S from hy),indicator_of_mem hy,he,exp_add,mul_comm]
  · rw [indicator_of_notMem (show y∉exp ⁻¹' S from hy),indicator_of_notMem hy,mul_zero]

theorem log_map_of_exp_map {ν μ : Measure ℝ} (h : ν.map exp=μ) : μ.map log=ν := by
  rw [← h,Measure.map_map measurable_log measurable_exp]
  have he : log ∘ exp=id := by funext x; simp
  rw [he,Measure.map_id]

end Asymptotics.WeibullClan

namespace Asymptotics.ExpWeibull

theorem log_law_map {p : Param} (hp : p∈domain) :
    (law p).map log=logChartLaw (p.1,log p.2.1,p.2.2) := by
  apply WeibullClan.log_map_of_exp_map
  apply WeibullClan.map_exp_density
  · exact logChartDensity_integrable hp.1 hp.2.2
  · exact Integrable.of_integral_ne_zero (by rw [density_integral hp]; norm_num)
  · exact logChartDensity_physical hp

end Asymptotics.ExpWeibull

namespace Asymptotics.PGW

theorem log_law_map {p : Param} (hp : p∈domain) :
    (law p).map log=logChartLaw (p.1,log p.2.1,p.2.2) := by
  apply WeibullClan.log_map_of_exp_map
  apply WeibullClan.map_exp_density
  · exact logChartDensity_integrable hp.1 hp.2.2
  · exact Integrable.of_integral_ne_zero (by rw [density_integral hp]; norm_num)
  · exact logChartDensity_physical hp

end Asymptotics.PGW
end
