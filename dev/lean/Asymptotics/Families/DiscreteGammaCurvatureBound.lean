module

public import Asymptotics.Families.DiscreteGammaDirectional
import all Asymptotics.Families.DiscreteGammaRegular
import all Asymptotics.Families.DiscreteGammaDirectional

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

/-- On every positive unit cell, the gamma sufficient statistic oscillates
by at most the l1 norm of a direction. The bound is independent of count. -/
theorem cell_stat_oscillation (h : Param) {k : ℕ} (hk : 0 < k) {x : ℝ}
    (hx : x ∈ physicalCell k) :
    |Asymptotics.Gamma.directionStatistic h x-
      Asymptotics.Gamma.directionStatistic h (k:ℝ)| ≤ |h.1|+|h.2| := by
  have hkR : 0 < (k:ℝ) := Nat.cast_pos.mpr hk
  have hk1 : 1 ≤ (k:ℝ) := by exact_mod_cast hk
  have hx1 : (k:ℝ)<x := hx.1
  have hx2 : x≤(k:ℝ)+1 := hx.2
  have hx0 := hkR.trans hx1
  have hlog0 : 0≤Real.log x-Real.log (k:ℝ) := sub_nonneg.mpr (Real.log_le_log hkR hx1.le)
  have hlog : Real.log x-Real.log (k:ℝ)≤1 := by
    rw [← Real.log_div hx0.ne' hkR.ne']
    have hle : x/(k:ℝ)≤2 := by
      rw [div_le_iff₀ hkR]
      linarith
    linarith [Real.log_le_sub_one_of_pos (div_pos hx0 hkR)]
  have hd : 0≤x-(k:ℝ) := sub_nonneg.mpr hx1.le
  have hd1 : x-(k:ℝ)≤1 := by linarith
  unfold Asymptotics.Gamma.directionStatistic
  rw [show h.1*Real.log x-h.2*x-(h.1*Real.log (k:ℝ)-h.2*(k:ℝ)) =
    h.1*(Real.log x-Real.log (k:ℝ))-h.2*(x-(k:ℝ)) by ring]
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_mul,abs_of_nonneg hlog0,abs_of_nonneg hd]
  nlinarith [mul_le_mul_of_nonneg_left hlog (abs_nonneg h.1),
    mul_le_mul_of_nonneg_left hd1 (abs_nonneg h.2)]

/-- For positive count cells, conditional variance of every directional
statistic is bounded independently of both the fitted law and the count.
Only the zero cell needs a separate local log-moment bound. -/
theorem positive_cell_curvature_bound {p h : Param} (hp : p ∈ jointDomain)
    {k : ℕ} (hk : 0<k) :
    |iteratedDeriv 2 (fun t : ℝ ↦ jointLog k (p+t • h)) 0| ≤
      4*(|h.1|+|h.2|)^2 + Var[Asymptotics.Gamma.directionStatistic h;gammaMeasure p.1 p.2] := by
  let ν := gammaMeasure p.1 p.2
  let := isProbabilityMeasure_gammaMeasure hp.1 hp.2
  let := law_probability hp.1 hp.2
  let C := physicalPartition hp
  let ρ := ν.restrict (physicalCell k)
  let T := Asymptotics.Gamma.directionStatistic h
  let B := |h.1|+|h.2|
  let m := (∫ x,T x ∂ρ)/ρ.real univ
  have hB : 0≤B := add_nonneg (abs_nonneg _) (abs_nonneg _)
  have hmass : 0<ρ.real univ := by
    have he : ρ.real univ=ν.real (physicalCell k) := by simp [ρ,measureReal_def]
    rw [he]
    exact C.mass_real_pos k
  have hi := (Asymptotics.Gamma.directional_partition_moments hp h).1
  have hTi := hi.integrable (by norm_num : (1:ℝ≥0∞) ≤ 2)
  have hpoint : ∀ᵐ x ∂ρ, |T x-T (k:ℝ)|≤B := by
    apply (ae_restrict_iff' (show MeasurableSet (physicalCell k) from measurableSet_Ioc)).mpr
    exact ae_of_all _ fun x hx ↦ cell_stat_oscillation h hk hx
  have hl : ∀ᵐ x ∂ρ, T (k:ℝ)-B≤T x := hpoint.mono fun x hx ↦ by
    have hneg := (abs_le.mp hx).1
    linarith
  have hu : ∀ᵐ x ∂ρ, T x≤T (k:ℝ)+B := hpoint.mono fun x hx ↦ by
    have hpos := (abs_le.mp hx).2
    linarith
  have hlo := integral_mono_ae (integrable_const _) hTi.integrableOn hl
  have hhi := integral_mono_ae hTi.integrableOn (integrable_const _) hu
  rw [integral_const,smul_eq_mul] at hlo hhi
  have hm1 : T (k:ℝ)-B≤m := by
    unfold m
    exact (le_div_iff₀ hmass).mpr (by linarith)
  have hm2 : m≤T (k:ℝ)+B := by
    unfold m
    exact (div_le_iff₀ hmass).mpr (by linarith)
  have hbound : ∀ᵐ x ∂ρ, (T x-m)^2 ≤ 4*B^2 := by
    filter_upwards [hl,hu] with x h1 h2
    have h : |T x-m|≤2*B := abs_le.mpr ⟨by linarith,by linarith⟩
    have hh := pow_le_pow_left₀ (abs_nonneg _) h 2
    rw [sq_abs] at hh
    nlinarith
  have hmem : MemLp (fun x ↦ T x-m) 2 ν := hi.sub (memLp_const _)
  have hI : (∫ x,(T x-m)^2 ∂ρ) ≤ 4*B^2*ρ.real univ := by
    have hh := integral_mono_ae hmem.integrable_sq.integrableOn (integrable_const _) hbound
    rw [integral_const,smul_eq_mul] at hh
    linarith
  have hnn : 0 ≤ (∫ x,(T x-m)^2 ∂ρ)/ρ.real univ :=
    div_nonneg (integral_nonneg (fun _ ↦ sq_nonneg _)) hmass.le
  have hcond : (∫ x,(T x-m)^2 ∂ρ)/ρ.real univ ≤ 4*B^2 := (div_le_iff₀ hmass).mpr hI
  rw [(cell_directional_moments (p:=p) (h:=h) hp k).2]
  change |(∫ x,(T x-m)^2 ∂ρ)/ρ.real univ-Var[T;ν]| ≤ 4*B^2+Var[T;ν]
  exact (abs_sub _ _).trans (by rw [abs_of_nonneg hnn,abs_of_nonneg (variance_nonneg _ _)]; linarith)

end Asymptotics.DiscreteGamma

end
