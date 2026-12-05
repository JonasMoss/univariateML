module

public import Asymptotics.Families.CuspFamilyExperiment
public import Asymptotics.Families.CuspFiniteDimensional

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal


namespace Asymptotics.GedSubunit
open Cusp

noncomputable def locationSubcriticalCov (p : Parameter) (s t : ℝ) :=
    density p p.1*((|s|^(2*p.2.2+1)+|t|^(2*p.2.2+1)-|s-t|^(2*p.2.2+1))/2*
      ∫ x,(twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) (x+1)-
        twoPiecePower p.2.2 (p.2.1^(-p.2.2)) (p.2.1^(-p.2.2)) x)^2)

theorem location_subcritical_row_covariance {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2) (s t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,
      (logDensity x (p.1+subcriticalStep p.2.2 n*s,p.2.1,p.2.2)-logDensity x p)*
      (logDensity x (p.1+subcriticalStep p.2.2 n*t,p.2.1,p.2.2)-logDensity x p) ∂law p)
      atTop (𝓝 (locationSubcriticalCov p s t)) := by
  have H := (location_subcritical_covariance hp hv s t).comp (subcriticalStep_tendsto hp.2)
  apply H.congr'
  filter_upwards [subcriticalStep_normalization hp.2] with n hn
  dsimp only [Function.comp_apply]
  have hz : subcriticalStep p.2.2 n^(2*p.2.2+1)≠0 := by
    intro hz
    rw [hz,mul_zero] at hn
    norm_num at hn
  have he : (subcriticalStep p.2.2 n^(2*p.2.2+1))⁻¹=(n:ℝ) := by
    calc
      _ = ((n:ℝ)*subcriticalStep p.2.2 n^(2*p.2.2+1))*(subcriticalStep p.2.2 n^(2*p.2.2+1))⁻¹ := by rw [hn,one_mul]
      _ = _ := by field_simp
  rw [div_eq_mul_inv,he,mul_comm]

variable {Ω ι : Type*} [MeasurableSpace Ω] [Fintype ι] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Finite-dimensional local log-likelihood projections with the
fractional-Brownian covariance kernel. -/
theorem location_subcritical_finite_projection {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (τ a : ι→ℝ) {I : ℝ} (hI : 0<I)
    (hIC : I=∑ s,∑ t,a s*a t*locationSubcriticalCov p (τ s) (τ t))
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ t,a t*(∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1+subcriticalStep p.2.2 n*τ t,p.2.1,p.2.2)-logDensity (sample.obs i w) p)))
      atTop (fun z : ℝ ↦ z-(∑ t,a t*locationSubcriticalCov p (τ t) (τ t))/2)
      (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
  classical
  let := law_isProbabilityMeasure hp
  let D (n : ℕ) (t : ℝ) (x : ℝ) :=
    logDensity x (p.1+subcriticalStep p.2.2 n*t,p.2.1,p.2.2)-logDensity x p
  let B (n : ℕ) (t : ℝ) := (|subcriticalStep p.2.2 n*t|/p.2.1)^p.2.2
  have hm (n : ℕ) (t : ℝ) : Measurable (D n t) := (measurable_logDensity _).sub (measurable_logDensity _)
  have hb (n : ℕ) (t x : ℝ) : |D n t x|≤B n t := by
    have h := contrast_abs_bound hp (by linarith : p.2.2≤1) (p.1+subcriticalStep p.2.2 n*t) x
    simpa [D,B,show p.1+subcriticalStep p.2.2 n*t-p.1=subcriticalStep p.2.2 n*t by ring] using h
  have h2 (n : ℕ) (t : ℝ) : MemLp (D n t) 2 (law p) :=
    MemLp.of_bound (hm n t).aestronglyMeasurable (B n t) (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n t x)
  have hB (t : ℝ) : Tendsto (fun n ↦ B n t) atTop (𝓝 0) := by
    have hs : Tendsto (fun n ↦ subcriticalStep p.2.2 n*t) atTop (𝓝 0) := by
      simpa using ((subcriticalStep_tendsto hp.2).mono_right nhdsWithin_le_nhds).mul_const t
    have H := ((hs.abs.div_const p.2.1).rpow_const (Or.inr hp.2.le))
    simpa [B,zero_div,zero_rpow hp.2.ne'] using H
  let K (n : ℕ) := ∑ i : ι,B n (τ i)
  have hK : Tendsto K atTop (𝓝 0) := by
    simpa [K] using tendsto_finsetSum Finset.univ (fun i _ ↦ hB (τ i))
  have hKb : ∀ᶠ n in atTop, ∀ i : ι, ∀ x, |D n (τ i) x|≤K n := by
    apply Eventually.of_forall
    intro n i x
    exact (hb n (τ i) x).trans (Finset.single_le_sum (fun j _ ↦ show 0≤B n (τ j) from rpow_nonneg (div_nonneg (abs_nonneg _) hp.1.le) _) (Finset.mem_univ i))
  have hn (n : ℕ) (t : ℝ) : (∫ x,exp (D n t x) ∂law p)=1 :=
    exp_contrast_normalized (measurable_logDensity p)
      (integral_density (show (p.1+subcriticalStep p.2.2 n*t,p.2.1,p.2.2)∈domain from hp))
  exact finite_projection_gaussian sample (fun n i ↦ D n (τ i)) (fun n i ↦ hm n (τ i)) (fun n i ↦ h2 n (τ i))
    (fun s t ↦ locationSubcriticalCov p (τ s) (τ t))
    (fun s t ↦ location_subcritical_row_covariance hp hv (τ s) (τ t)) K hK hKb (fun n t ↦ hn n (τ t)) a hI hIC

end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open Cusp
open SgedKernel (Parameter width logDensity density law logDensity_measurable)

noncomputable def joinSubcriticalCov (p : Parameter) (s t : ℝ) :=
    density p p.2.1*((|s|^(2*p.1+1)+|t|^(2*p.1+1)-|s-t|^(2*p.1+1))/2*
      ∫ x,(twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) (x+1)-
        twoPiecePower p.1 (p.2.2.1^(-p.1)) (p.2.2.2^(-p.1)) x)^2)

theorem join_subcritical_row_covariance {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) (s t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,
      (logDensity x (p.1,p.2.1+subcriticalStep p.1 n*s,p.2.2.1,p.2.2.2)-logDensity x p)*
      (logDensity x (p.1,p.2.1+subcriticalStep p.1 n*t,p.2.2.1,p.2.2.2)-logDensity x p) ∂law p)
      atTop (𝓝 (joinSubcriticalCov p s t)) := by
  have H := (join_subcritical_covariance hp hv s t).comp (subcriticalStep_tendsto hp.1)
  apply H.congr'
  filter_upwards [subcriticalStep_normalization hp.1] with n hn
  dsimp only [Function.comp_apply]
  have hz : subcriticalStep p.1 n^(2*p.1+1)≠0 := by
    intro hz
    rw [hz,mul_zero] at hn
    norm_num at hn
  have he : (subcriticalStep p.1 n^(2*p.1+1))⁻¹=(n:ℝ) := by
    calc
      _ = ((n:ℝ)*subcriticalStep p.1 n^(2*p.1+1))*(subcriticalStep p.1 n^(2*p.1+1))⁻¹ := by rw [hn,one_mul]
      _ = _ := by field_simp
  rw [div_eq_mul_inv,he,mul_comm]

variable {Ω ι : Type*} [MeasurableSpace Ω] [Fintype ι] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Finite-dimensional local log-likelihood projections with the
fractional-Brownian covariance kernel. -/
theorem join_subcritical_finite_projection {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (τ a : ι→ℝ) {I : ℝ} (hI : 0<I)
    (hIC : I=∑ s,∑ t,a s*a t*joinSubcriticalCov p (τ s) (τ t))
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (fun n w ↦ ∑ t,a t*(∑ i ∈ Finset.range n,
      (logDensity (sample.obs i w) (p.1,p.2.1+subcriticalStep p.1 n*τ t,p.2.2.1,p.2.2.2)-logDensity (sample.obs i w) p)))
      atTop (fun z : ℝ ↦ z-(∑ t,a t*joinSubcriticalCov p (τ t) (τ t))/2)
      (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
  classical
  let := probability hp
  let D (n : ℕ) (t : ℝ) (x : ℝ) :=
    logDensity x (p.1,p.2.1+subcriticalStep p.1 n*t,p.2.2.1,p.2.2.2)-logDensity x p
  let B (n : ℕ) (t : ℝ) := (|subcriticalStep p.1 n*t|/p.2.2.1)^p.1+(|subcriticalStep p.1 n*t|/p.2.2.2)^p.1
  have hm (n : ℕ) (t : ℝ) : Measurable (D n t) := (logDensity_measurable _).sub (logDensity_measurable _)
  have hb (n : ℕ) (t x : ℝ) : |D n t x|≤B n t := by
    have h := contrast_bound hp (by linarith : p.1≤1) (p.2.1+subcriticalStep p.1 n*t) x
    simpa [D,B,shift,shiftBound,show p.2.1+subcriticalStep p.1 n*t-p.2.1=subcriticalStep p.1 n*t by ring] using h
  have h2 (n : ℕ) (t : ℝ) : MemLp (D n t) 2 (law p) :=
    MemLp.of_bound (hm n t).aestronglyMeasurable (B n t) (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n t x)
  have hB (t : ℝ) : Tendsto (fun n ↦ B n t) atTop (𝓝 0) := by
    have hs : Tendsto (fun n ↦ subcriticalStep p.1 n*t) atTop (𝓝 0) := by
      simpa using ((subcriticalStep_tendsto hp.1).mono_right nhdsWithin_le_nhds).mul_const t
    have H₁ := ((hs.abs.div_const p.2.2.1).rpow_const (Or.inr hp.1.le))
    have H₂ := ((hs.abs.div_const p.2.2.2).rpow_const (Or.inr hp.1.le))
    simpa [B,zero_div,zero_rpow hp.1.ne'] using H₁.add H₂
  let K (n : ℕ) := ∑ i : ι,B n (τ i)
  have hK : Tendsto K atTop (𝓝 0) := by
    simpa [K] using tendsto_finsetSum Finset.univ (fun i _ ↦ hB (τ i))
  have hKb : ∀ᶠ n in atTop, ∀ i : ι, ∀ x, |D n (τ i) x|≤K n := by
    apply Eventually.of_forall
    intro n i x
    exact (hb n (τ i) x).trans (Finset.single_le_sum (fun j _ ↦ show 0≤B n (τ j) from add_nonneg (rpow_nonneg (div_nonneg (abs_nonneg _) hp.2.1.le) _) (rpow_nonneg (div_nonneg (abs_nonneg _) hp.2.2.le) _)) (Finset.mem_univ i))
  have hn (n : ℕ) (t : ℝ) : (∫ x,exp (D n t x) ∂law p)=1 :=
    exp_contrast_normalized (logDensity_measurable p)
      (integral_density (show (p.1,p.2.1+subcriticalStep p.1 n*t,p.2.2.1,p.2.2.2)∈domain from hp))
  exact finite_projection_gaussian sample (fun n i ↦ D n (τ i)) (fun n i ↦ hm n (τ i)) (fun n i ↦ h2 n (τ i))
    (fun s t ↦ joinSubcriticalCov p (τ s) (τ t))
    (fun s t ↦ join_subcritical_row_covariance hp hv (τ s) (τ t)) K hK hKb (fun n t ↦ hn n (τ t)) a hI hIC

end Asymptotics.SgedSubunit

end
