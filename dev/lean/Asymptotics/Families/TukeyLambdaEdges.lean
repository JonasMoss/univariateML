module
public import Asymptotics.Families.TukeyLambdaBase
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.TLHeldScale (Q)

noncomputable def lowerEndpoint (p : V) : ℝ := p 0 - p 1 / p 2
noncomputable def upperEndpoint (p : V) : ℝ := p 0 + p 1 / p 2

theorem physical_zero {p : V} (hl : 0 < p 2) :
    physical p 0 = lowerEndpoint p := by
  simp [physical, lowerEndpoint, Q, UnivariateML.LocScaleTukeyLambda.quantile,
    hl.ne', Real.zero_rpow hl.ne']
  ring

theorem physical_one {p : V} (hl : 0 < p 2) :
    physical p 1 = upperEndpoint p := by
  simp [physical, upperEndpoint, Q, UnivariateML.LocScaleTukeyLambda.quantile,
    hl.ne', Real.zero_rpow hl.ne']
  ring

theorem edge_reflect {p : V} (hl : 0 < p 2) (u : ℝ) :
    upperEndpoint p - physical p (1-u) = physical p u - lowerEndpoint p := by
  simp [physical, lowerEndpoint, upperEndpoint, Q,
    UnivariateML.LocScaleTukeyLambda.quantile, hl.ne']
  ring

private theorem slope_pow (l : ℝ) :
    Tendsto (fun u : ℝ ↦ (1-(1-u)^l)/u) (𝓝[>] 0) (𝓝 l) := by
  have hd : HasDerivAt (fun t : ℝ ↦ 1-t) (-1) 0 := by
    simpa [Pi.sub_def, id] using (hasDerivAt_const (0:ℝ) (1:ℝ)).sub (hasDerivAt_id (0:ℝ))
  have hp : HasDerivAt (fun t : ℝ ↦ (1-t)^l) (-l) 0 := by
    have hpow : HasDerivAt (fun x : ℝ ↦ x^l) (l * 1^(l-1)) ((fun t : ℝ ↦ 1-t) 0) := by
      simpa using Real.hasDerivAt_rpow_const (x := (1:ℝ)) (p := l) (Or.inl one_ne_zero)
    have h := hpow.comp 0 hd
    simpa [Function.comp_def] using h
  have h := (hasDerivAt_const (0:ℝ) (1:ℝ)).sub hp
  have h' : HasDerivAt (fun t : ℝ ↦ 1-(1-t)^l) l 0 := by simpa [Pi.sub_def] using h
  simpa [smul_eq_mul, div_eq_mul_inv, mul_comm] using h'.tendsto_slope_zero_right

/-- The quantile has edge power lambda, giving CDF exponent 1/lambda. -/
theorem subuniform_edge {p : V} (hl : 0 < p 2) (hl1 : p 2 < 1) :
    Tendsto (fun u : ℝ ↦ (physical p u - lowerEndpoint p) / u^(p 2))
      (𝓝[>] 0) (𝓝 (p 1 / p 2)) := by
  have hu : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hz := hu.rpow_const_nhds_zero (show 0 < 1-p 2 by linarith)
  have h := (slope_pow (p 2)).mul hz
  have ht := (tendsto_const_nhds (x := (1:ℝ))).add h
  have hf := ht.const_mul (p 1/p 2)
  simp only [mul_zero, add_zero, mul_one] at hf
  refine hf.congr' ?_
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ))] with u hu
  have hupos : 0 < u := hu
  simp [physical, lowerEndpoint, Q, UnivariateML.LocScaleTukeyLambda.quantile, hl.ne']
  have he : u^(1-p 2) = u / u^(p 2) := by
    rw [Real.rpow_sub hupos, Real.rpow_one]
  rw [he]
  field_simp [hl.ne', hupos.ne', (Real.rpow_pos_of_pos hupos (p 2)).ne']
  ring

theorem subuniform_upper_edge {p : V} (hl : 0 < p 2) (hl1 : p 2 < 1) :
    Tendsto (fun u : ℝ ↦ (upperEndpoint p - physical p (1-u)) / u^(p 2))
      (𝓝[>] 0) (𝓝 (p 1 / p 2)) := by
  simpa only [edge_reflect hl] using subuniform_edge hl hl1

/-- Above the uniform shape the quantile has a finite nonzero
one-sided slope. Such shapes must be held, not fitted. -/
theorem superuniform_edge {p : V} (hl : 1 < p 2) :
    Tendsto (fun u : ℝ ↦ (physical p u - lowerEndpoint p) / u)
      (𝓝[>] 0) (𝓝 (p 1)) := by
  have hl0 : 0 < p 2 := by linarith
  have hu : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hz := hu.rpow_const_nhds_zero (show 0 < p 2-1 by linarith)
  have h := (hz.add (slope_pow (p 2))).const_mul (p 1/p 2)
  simp only [zero_add] at h
  have heq : (p 1/p 2) * p 2 = p 1 := by field_simp
  rw [heq] at h
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ))] with u hu
  have hupos : 0 < u := hu
  simp [physical, lowerEndpoint, Q, UnivariateML.LocScaleTukeyLambda.quantile, hl0.ne']
  rw [Real.rpow_sub hupos, Real.rpow_one]
  field_simp [hl0.ne', hupos.ne']
  ring

end Asymptotics.TukeyLambdaRegular
end
