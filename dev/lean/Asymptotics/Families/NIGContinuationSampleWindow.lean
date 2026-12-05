module

public import Asymptotics.Basic.Empirical
public import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology MeasureTheory
namespace Asymptotics.NIGContinuationSampleWindow

/-- A fourth-moment iid law has a sample maximum negligible on the
root-n scale, almost surely. This supplies the moving endpoint and
normal-denominator windows without a Poisson argument. -/
theorem maximum_rootN_small {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν)
    {f : X→ℝ} (hm : Measurable f) (hi : Integrable (fun x ↦ (f x)^4) ν)
    {ε : ℝ} (hε : 0<ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ i<n, |f (sample.obs i ω)|≤ε*sqrt (n:ℝ) := by
  filter_upwards [sample.empiricalMean_tendsto_ae (hm.pow_const 4) hi] with ω hw
  let M := 1+|∫ x,(f x)^4 ∂ν|
  have hM : 0<M := by unfold M; positivity
  have hbound := hw.eventually_lt_const (show (∫ x,(f x)^4 ∂ν)<M by
    unfold M; linarith [le_abs_self (∫ x,(f x)^4 ∂ν)])
  have hbig : ∀ᶠ n : ℕ in atTop,M/ε^4<(n:ℝ) :=
    tendsto_natCast_atTop_atTop.eventually_gt_atTop _
  filter_upwards [hbound,hbig,eventually_gt_atTop (0:ℕ)] with n hn hng hn0
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn0
  have hsum : (∑ i∈Finset.range n,(f (sample.obs i ω))^4)<(n:ℝ)*M := by
    change (n:ℝ)⁻¹ • (∑ i∈Finset.range n,(f (sample.obs i ω))^4)<M at hn
    rw [smul_eq_mul,←div_eq_inv_mul,div_lt_iff₀ hnR] at hn
    linarith
  intro i hi'
  have hle : (f (sample.obs i ω))^4≤∑ j∈Finset.range n,(f (sample.obs j ω))^4 :=
    Finset.single_le_sum (f:=fun j ↦ (f (sample.obs j ω))^4) (fun j _ ↦ by positivity) (Finset.mem_range.mpr hi')
  have hng' := (div_lt_iff₀ (pow_pos hε 4)).mp hng
  have hN : (sqrt (n:ℝ))^2=n := sq_sqrt hnR.le
  have hpow : (ε*sqrt (n:ℝ))^4=ε^4*(n:ℝ)^2 := by
    rw [mul_pow,show (sqrt (n:ℝ))^4=((sqrt (n:ℝ))^2)^2 by ring,hN]
  apply le_of_lt
  apply (pow_lt_pow_iff_left₀ (abs_nonneg _) (by positivity) (by decide : 4≠0)).mp
  have he : |f (sample.obs i ω)|^4=(f (sample.obs i ω))^4 := by
    rw [show (4:ℕ)=2*2 by decide,pow_mul,pow_mul,sq_abs]
  rw [he]
  rw [hpow]
  nlinarith only [hle,hsum,mul_lt_mul_of_pos_left hng' hnR]

#print axioms maximum_rootN_small
end Asymptotics.NIGContinuationSampleWindow
end
