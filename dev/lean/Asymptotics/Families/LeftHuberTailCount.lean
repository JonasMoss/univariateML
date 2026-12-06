module
public import Asymptotics.Families.LeftHuberTailConstant
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftHuberTailCount

noncomputable def tailMass (c : ℝ) := ∫ t in Ioi (0:ℝ),exp (-(c+t)^2/2)

noncomputable def profile (c u : ℝ) := exp (-u-u^2/(2*c^2))

theorem profile_limit :
    Tendsto (fun c : ℝ ↦ ∫ u in Ioi (0:ℝ),profile c u) atTop (𝓝 1) := by
  have hi := integrableOn_exp_mul_Ioi (a:=(-1:ℝ)) (by norm_num) 0
  simp only [neg_one_mul] at hi
  have H := tendsto_integral_filter_of_dominated_convergence (μ:=volume.restrict (Ioi (0:ℝ)))
    (fun u : ℝ ↦ exp (-u))
    (Eventually.of_forall fun c ↦ (show Continuous (profile c) by unfold profile; fun_prop).aestronglyMeasurable)
    (Eventually.of_forall fun c ↦ ae_of_all _ fun u ↦ by
      unfold profile
      rw [Real.norm_of_nonneg (exp_pos _).le]
      exact exp_le_exp.mpr (sub_le_self _ (by positivity)))
    hi (f:=fun u : ℝ ↦ exp (-u)) (ae_of_all _ fun u ↦ by
      have h := ((tendsto_inv_atTop_zero (𝕜:=ℝ)).pow 2).const_mul (u^2/2)
      simp only [zero_pow (by omega : 2≠0),mul_zero] at h
      have h' : Tendsto (fun c : ℝ ↦ u^2/(2*c^2)) atTop (𝓝 0) := by
        apply h.congr
        intro c
        simp only [div_eq_mul_inv,inv_pow]
        ring
      simpa [profile,Function.comp_def] using continuous_exp.continuousAt.tendsto.comp (h'.const_sub (-u)))
  have he : (∫ u in Ioi (0:ℝ),exp (-u))=1 := by
    simpa using integral_exp_mul_Ioi (a:=(-1:ℝ)) (by norm_num) 0
  rwa [he] at H

theorem tail_scaling {c : ℝ} (hc : 0<c) :
    tailMass c=exp (-c^2/2)/c*(∫ u in Ioi (0:ℝ),profile c u) := by
  have h := integral_comp_mul_left_Ioi (profile c) 0 hc
  simp only [mul_zero,smul_eq_mul] at h
  have he (t : ℝ) : exp (-(c+t)^2/2)=exp (-c^2/2)*profile c (c*t) := by
    unfold profile
    rw [← exp_add]
    congr 1
    field_simp [hc.ne']
    ring
  unfold tailMass
  simp_rw [he,integral_const_mul,h]
  ring

theorem tail_mass_limit :
    Tendsto (fun c : ℝ ↦ c*exp (c^2/2)*tailMass c) atTop (𝓝 1) := by
  apply profile_limit.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with c hc
  rw [tail_scaling hc]
  field_simp [hc.ne']
  rw [mul_assoc,← exp_add,show c^2/2+-(c^2/2)=0 by ring,exp_zero,mul_one]

/-- At the candidate normal-Hellinger scale, Gaussian tail occupancy
diverges. A bounded expected-count Poisson extreme experiment would
not describe this fixed-nuisance scale. -/
theorem growing_count (c : ℕ→ℝ) (hc : Tendsto c atTop atTop) {r : ℝ} (hr : 0<r)
    (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*tailMass (c n)) atTop atTop := by
  have h := hscale.mul (profile_limit.comp hc)
  rw [mul_one] at h
  have hpow : Tendsto (fun n ↦ (c n)^4) atTop atTop := (tendsto_pow_atTop (by norm_num : 4≠0)).comp hc
  apply (h.pos_mul_atTop hr hpow).congr'
  filter_upwards [hc.eventually (eventually_gt_atTop (0:ℝ))] with n hn
  simp only [Function.comp_apply]
  rw [tail_scaling hn]
  field_simp [hn.ne']

#print axioms growing_count
end Asymptotics.LeftHuberTailCount
