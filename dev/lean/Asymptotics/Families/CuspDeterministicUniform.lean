module

public import Asymptotics.Families.CuspCriticalLinearization
import Mathlib.Analysis.MeanInequalitiesPow
import Mathlib.Topology.UniformSpace.HeineCantor

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory Metric
open scoped ENNReal NNReal
open Asymptotics.Singular.SkewNormal (expQuotient expQuotient_continuousAt expQuotient_identity)

namespace Asymptotics.Cusp

variable {T X : Type*} [MetricSpace T] [CompactSpace T] [MeasurableSpace X]
    {ν : Measure X}

/-- Compact uniform L² smallness from pointwise smallness and a uniform
L² modulus. This is deterministic, complementary to stochastic chaining. -/
theorem uniform_L2_small (F : ℕ→T→X→ℝ)
    (h2 : ∀ n t, MemLp (F n t) 2 ν)
    {q M : ℝ} (hq : 0<q) (hM : 0≤M)
    (hmod : ∀ᶠ n in atTop, ∀ s t, (∫ x,(F n s x-F n t x)^2 ∂ν)≤M*dist s t^q)
    (hpoint : ∀ t, Tendsto (fun n ↦ ∫ x,(F n t x)^2 ∂ν) atTop (𝓝 0)) :
    ∀ ε>0, ∀ᶠ n in atTop, ∀ t, (∫ x,(F n t x)^2 ∂ν)<ε := by
  classical
  intro ε hε
  let δ := (ε/(4*(M+1)))^q⁻¹
  have hδ : 0<δ := rpow_pos_of_pos (by positivity) _
  have hd : M*δ^q<ε/4 := by
    unfold δ
    rw [rpow_inv_rpow (by positivity) hq.ne']
    have hh : 0<4*(M+1) := by positivity
    rw [← mul_div_assoc]
    apply (div_lt_iff₀ hh).mpr
    nlinarith
  obtain ⟨S,hS,hcover⟩ := Metric.totallyBounded_iff.mp
    (isCompact_univ.totallyBounded : TotallyBounded (Set.univ : Set T)) δ hδ
  let s := hS.toFinset
  have hfin : ∀ᶠ n in atTop, ∀ t∈s, (∫ x,(F n t x)^2 ∂ν)<ε/4 := by
    apply (Filter.eventually_all_finset s).mpr
    intro t _
    exact (hpoint t).eventually (Iio_mem_nhds (by positivity))
  filter_upwards [hmod,hfin] with n hn hf t
  have H := hcover (mem_univ t)
  simp only [mem_iUnion] at H
  obtain ⟨u,hu,hut⟩ := H
  have hU := hf u (hS.mem_toFinset.mpr hu)
  have h1 := hn t u
  have hF := integral_mono (h2 n t).integrable_sq
    ((((h2 n t).sub (h2 n u)).integrable_sq.const_mul 2).add ((h2 n u).integrable_sq.const_mul 2))
    (fun x ↦ by
      change (F n t x)^2≤2*(F n t x-F n u x)^2+2*(F n u x)^2
      nlinarith [sq_nonneg (F n t x-2*F n u x)])
  have hI : (∫ x,(F n t x)^2 ∂ν)≤2*(∫ x,(F n t x-F n u x)^2 ∂ν)+
      2*(∫ x,(F n u x)^2 ∂ν) := by
    simp only [Pi.add_apply] at hF
    rw [integral_add (((h2 n t).sub (h2 n u)).integrable_sq.const_mul 2)
      ((h2 n u).integrable_sq.const_mul 2),integral_const_mul,integral_const_mul] at hF
    exact hF
  have hD := (mul_le_mul_of_nonneg_left (rpow_le_rpow dist_nonneg hut.le hq.le) hM).trans_lt hd
  linarith

/-- A deterministic uniform bound for the integrated exponential
remainder when each observation-level contrast is uniformly small. -/
theorem normalized_mean_uniform {ν : Measure X} [IsProbabilityMeasure ν]
    (D : ℕ→T→X→ℝ) (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (hnorm : ∀ n t, (∫ x,exp (D n t x) ∂ν)=1)
    (hsmall : ∀ ε>0, ∀ᶠ n in atTop, ∀ t x, |D n t x|<ε)
    {M : ℝ} (hM : 0≤M)
    (hbound : ∀ᶠ n : ℕ in atTop, ∀ t, (n:ℝ)*∫ x,(D n t x)^2 ∂ν≤M) :
    ∀ ε>0, ∀ᶠ n : ℕ in atTop, ∀ t,
      |(n:ℝ)*∫ x,D n t x ∂ν + (n:ℝ)/2*∫ x,(D n t x)^2 ∂ν|<ε := by
  intro ε hε
  let η := ε/(M+1)
  have hη : 0<η := by dsimp [η]; positivity
  obtain ⟨δ,hδ,hq⟩ := Metric.continuousAt_iff.mp expQuotient_continuousAt η hη
  filter_upwards [hsmall δ hδ,hbound] with n hn hb t
  let f := D n t
  have hf : MemLp f 2 ν := h2 n t
  have hE : Integrable (fun x ↦ exp (f x)) ν :=
    Integrable.of_integral_ne_zero ((hnorm n t).trans_ne one_ne_zero)
  have hFi := hf.integrable (by norm_num)
  have he (x : X) : (exp (f x)-1-f x)-f x^2/2=(expQuotient (f x)-1/2)*f x^2 := by
    rw [sub_mul,expQuotient_identity]
    ring
  have hpt (x : X) : |(exp (f x)-1-f x)-f x^2/2|≤η*f x^2 := by
    rw [he,abs_mul,abs_of_nonneg (sq_nonneg (f x))]
    have h := hq (show dist (f x) 0<δ by simpa [Real.dist_eq,f] using hn t x)
    have h' : |expQuotient (f x)-1/2|<η := by simpa [expQuotient,Real.dist_eq] using h
    exact mul_le_mul_of_nonneg_right h'.le (sq_nonneg _)
  have hI : Integrable (fun x ↦ exp (f x)-1-f x-f x^2/2) ν :=
    ((hE.sub (integrable_const _)).sub hFi).sub (hf.integrable_sq.div_const 2)
  have hInt : (∫ x,exp (f x)-1-f x-f x^2/2 ∂ν)=
    -(∫ x,f x ∂ν)-(∫ x,f x^2 ∂ν)/2 := by
    have h1 := integral_sub ((hE.sub (integrable_const (1:ℝ))).sub hFi) (hf.integrable_sq.div_const 2)
    have h2' := integral_sub (hE.sub (integrable_const (1:ℝ))) hFi
    have h3 := integral_sub hE (integrable_const (1:ℝ))
    simp only [Pi.sub_apply] at h1 h2' h3
    have hN : (∫ x,exp (f x) ∂ν)=1 := hnorm n t
    rw [h1,h2',h3,integral_const,hN,integral_div]
    simp
  have H := (abs_integral_le_integral_abs (f := fun x ↦ exp (f x)-1-f x-f x^2/2) (μ:=ν)).trans
    (integral_mono hI.abs (hf.integrable_sq.const_mul η) hpt)
  rw [hInt,integral_const_mul] at H
  have h' := mul_le_mul_of_nonneg_left H (Nat.cast_nonneg n)
  have hB := mul_le_mul_of_nonneg_left (hb t) hη.le
  have hηM : η*M<ε := by
    unfold η
    have h : 0<M+1 := by positivity
    rw [div_mul_eq_mul_div]
    apply (div_lt_iff₀ h).mpr
    nlinarith
  have heq : |(n:ℝ)*∫ x,f x ∂ν+(n:ℝ)/2*∫ x,f x^2 ∂ν| =
      (n:ℝ)*|-(∫ x,f x ∂ν)-(∫ x,f x^2 ∂ν)/2| := by
    calc
      _ = |-( (n:ℝ)*(-(∫ x,f x ∂ν)-(∫ x,f x^2 ∂ν)/2))| := by congr 1; ring
      _ = _ := by rw [abs_neg,abs_mul,abs_of_nonneg (Nat.cast_nonneg n)]
  change |(n:ℝ)*∫ x,f x ∂ν + (n:ℝ)/2*∫ x,f x^2 ∂ν|<ε
  rw [heq]
  nlinarith only [h',hB,hηM]

theorem integral_sq_diff_bound {A B : X→ℝ} (hA : MemLp A 2 ν) (hB : MemLp B 2 ν) :
    |(∫ x,(A x)^2 ∂ν)-(∫ x,(B x)^2 ∂ν)|≤
      sqrt (∫ x,(A x-B x)^2 ∂ν)*sqrt (∫ x,(A x+B x)^2 ∂ν) := by
  have h := integral_mul_le_Lp_mul_Lq_of_nonneg (μ:=ν)
    (p:=2) (q:=2) (f:=fun x ↦ |A x-B x|) (g:=fun x ↦ |A x+B x|)
    (by norm_num [Real.holderConjugate_iff])
    (ae_of_all _ fun _ ↦ abs_nonneg _) (ae_of_all _ fun _ ↦ abs_nonneg _)
    (by simpa [← Real.norm_eq_abs] using (hA.sub hB).norm)
    (by simpa [← Real.norm_eq_abs] using (hA.add hB).norm)
  rw [← integral_sub hA.integrable_sq hB.integrable_sq]
  have he : (fun x ↦ (A x)^2-(B x)^2) = fun x ↦ (A x-B x)*(A x+B x) := by ext x; ring
  rw [he]
  refine abs_integral_le_integral_abs.trans ?_
  simp_rw [abs_mul]
  simpa [Real.sqrt_eq_rpow,Real.rpow_natCast,sq_abs] using h

/-- Uniform convergence of squared norms, with no differentiability
assumption on the underlying local density path. -/
theorem uniform_sq_moment_limit (F : ℕ→T→X→ℝ) (g : T→ℝ)
    (h2 : ∀ n t, MemLp (F n t) 2 ν) (hg : Continuous g)
    {q M : ℝ} (hq : 0<q) (hM : 0≤M)
    (hmod : ∀ᶠ n in atTop, ∀ s t, (∫ x,(F n s x-F n t x)^2 ∂ν)≤M*dist s t^q)
    (hbound : ∀ᶠ n in atTop, ∀ t, (∫ x,(F n t x)^2 ∂ν)≤M)
    (hpoint : ∀ t, Tendsto (fun n ↦ ∫ x,(F n t x)^2 ∂ν) atTop (𝓝 (g t))) :
    ∀ ε>0, ∀ᶠ n in atTop, ∀ t, |(∫ x,(F n t x)^2 ∂ν)-g t|<ε := by
  classical
  intro ε hε
  let H (d : ℝ) := sqrt (M*d^q)*sqrt (4*M)
  have hH : Continuous H := continuous_sqrt.comp (continuous_const.mul (continuous_rpow_const hq.le)) |>.mul continuous_const
  have hH0 : H 0=0 := by simp [H,zero_rpow hq.ne']
  obtain ⟨r,hr,he⟩ := Metric.continuousAt_iff.mp (hH.continuousAt (x:=0)) (ε/3) (by positivity)
  have he' : ∀ d≥0, d<r → H d<ε/3 := by
    intro d hd hdr
    have h := he (show dist d 0<r by simpa [Real.dist_eq,abs_of_nonneg hd] using hdr)
    rw [hH0,Real.dist_eq,sub_zero,abs_of_nonneg (by dsimp [H]; positivity)] at h
    exact h
  obtain ⟨δ,hδ,hgδ⟩ := Metric.uniformContinuous_iff.mp (CompactSpace.uniformContinuous_of_continuous hg) (ε/3) (by positivity)
  let b := min (r/2) δ
  have hb : 0<b := lt_min (half_pos hr) hδ
  obtain ⟨S,hS,hcover⟩ := Metric.totallyBounded_iff.mp
    (isCompact_univ.totallyBounded : TotallyBounded (Set.univ : Set T)) b hb
  let s := hS.toFinset
  have hfin : ∀ᶠ n in atTop, ∀ t∈s, |(∫ x,(F n t x)^2 ∂ν)-g t|<ε/3 := by
    apply (Filter.eventually_all_finset s).mpr
    intro t _
    simpa [Real.dist_eq] using Metric.tendsto_nhds.mp (hpoint t) (ε/3) (by positivity)
  filter_upwards [hmod,hbound,hfin] with n hn hB hf t
  have Hc := hcover (mem_univ t)
  simp only [mem_iUnion] at Hc
  obtain ⟨u,hu,hut⟩ := Hc
  have hU := hf u (hS.mem_toFinset.mpr hu)
  have hd : dist t u<b := hut
  have hgU : |g t-g u|<ε/3 := by
    simpa [Real.dist_eq] using hgδ (hd.trans_le (min_le_right _ _))
  have hPlus := integral_mono ((h2 n t).add (h2 n u)).integrable_sq
    (((h2 n t).integrable_sq.const_mul 2).add ((h2 n u).integrable_sq.const_mul 2))
    (fun x ↦ by change (F n t x+F n u x)^2≤2*(F n t x)^2+2*(F n u x)^2;
                 nlinarith [sq_nonneg (F n t x-F n u x)])
  have hPlus' : (∫ x,(F n t x+F n u x)^2 ∂ν)≤4*M := by
    simp only [Pi.add_apply] at hPlus
    rw [integral_add ((h2 n t).integrable_sq.const_mul 2) ((h2 n u).integrable_sq.const_mul 2),
      integral_const_mul,integral_const_mul] at hPlus
    linarith [hB t,hB u]
  have hd' := hd.trans_le (min_le_left _ _)
  have hBound := integral_sq_diff_bound (h2 n t) (h2 n u)
  have hBound' : |(∫ x,(F n t x)^2 ∂ν)-(∫ x,(F n u x)^2 ∂ν)|≤H (dist t u) :=
    hBound.trans (mul_le_mul (sqrt_le_sqrt (hn t u)) (sqrt_le_sqrt hPlus') (sqrt_nonneg _) (sqrt_nonneg _))
  have htu := hBound'.trans_lt (he' (dist t u) dist_nonneg (hd'.trans (by linarith)))
  have e := abs_add_le ((∫ x,(F n t x)^2 ∂ν)-(∫ x,(F n u x)^2 ∂ν))
    ((∫ x,(F n u x)^2 ∂ν)-g t)
  have e' := abs_add_le ((∫ x,(F n u x)^2 ∂ν)-g u) (g u-g t)
  rw [show (∫ x,(F n t x)^2 ∂ν)-(∫ x,(F n u x)^2 ∂ν)+((∫ x,(F n u x)^2 ∂ν)-g t)=
    (∫ x,(F n t x)^2 ∂ν)-g t by ring] at e
  rw [show (∫ x,(F n u x)^2 ∂ν)-g u+(g u-g t)=(∫ x,(F n u x)^2 ∂ν)-g t by ring,
    abs_sub_comm (g u) (g t)] at e'
  linarith


end Asymptotics.Cusp
end
