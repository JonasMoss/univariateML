module

public import Asymptotics.Families.SgedSubunitMoments
public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Leakage

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.SgedSubunit

open SgedKernel (Parameter width density law density_pos right_kernel_integral)

private theorem left_integral_shift (f : ℝ → ℝ) (m : ℝ) :
    (∫ x in Iio m, f (x-m)) = ∫ x in Iio (0:ℝ), f x := by
  rw [← integral_indicator measurableSet_Iio,← integral_indicator measurableSet_Iio]
  let g := (Iio (0:ℝ)).indicator f
  have he : (Iio m).indicator (fun x ↦ f (x-m)) = fun x ↦ g (x-m) := by
    funext x
    by_cases h : x<m
    · rw [indicator_of_mem h]
      exact (indicator_of_mem (show x-m∈Iio (0:ℝ) from sub_neg.mpr h) f).symm
    · rw [indicator_of_notMem (show x∉Iio m from h)]
      exact (indicator_of_notMem (show x-m∉Iio (0:ℝ) from not_lt_of_ge (sub_nonneg.mpr (le_of_not_gt h))) f).symm
  rw [he,integral_sub_right_eq_self]

/-- Exact leakage gives a Poisson approximation on either half-line. -/
private theorem local_escape_tv {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {S : Set ℝ} (hS : MeasurableSet S) (n : ℕ) (hn : 0<n)
    (h : ℝ≥0) (hl : ν.real Sᶜ=(h:ℝ)/n) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n,Lattice.escapeMark S (s.obs i ω)))
      (poissonMeasure h) ((h:ℝ)^2/n) := by
  have he : (Lattice.leakage ν S : ℝ)=(h:ℝ)/n := by
    unfold Lattice.leakage
    exact hl
  have ht := Lattice.escapeCount_tv s hS n h
  rw [he,mul_comm (n:ℝ) ((h:ℝ)/n),div_mul_cancel₀ _ (by exact_mod_cast hn.ne')] at ht
  simp only [sub_self,abs_zero,add_zero] at ht
  convert ht using 1
  field_simp


/-- Exact probability of the vanishing half of the kernel, independently of
the shape. This is the relevant leakage coordinate, not the public skew. -/
theorem left_side_mass {q : Parameter} (hq : q∈domain) :
    (law q).real (Iio q.2.1)=q.2.2.1/width q := by
  have hv : 0<q.1 := hq.1
  have hg := Gamma_pos_of_pos (show 0<1+1/q.1 by positivity)
  have hi := Integrable.of_integral_ne_zero ((integral_density hq).trans_ne one_ne_zero)
  rw [measureReal_def,law,withDensity_apply _ measurableSet_Iio,
    ← ofReal_integral_eq_lintegral_ofReal hi.integrableOn
      (ae_of_all _ fun x ↦ (density_pos q x).le)]
  have he (x : ℝ) (hx : x∈Iio q.2.1) :
      density q x=(width q*Gamma (1+1/q.1))⁻¹*
        exp (-((q.2.1-x)/q.2.2.1)^q.1) := by
    rw [density_eq hq,loss_left hq (le_of_lt hx)]
  have he' : (∫ x in Iio q.2.1,density q x)=q.2.2.1/width q := by
    rw [setIntegral_congr_fun measurableSet_Iio he,integral_const_mul]
    simp_rw [show ∀ x : ℝ, q.2.1-x=-(x-q.2.1) from fun x ↦ by ring]
    rw [left_integral_shift (fun x ↦ exp (-((-x)/q.2.2.1)^q.1)) q.2.1]
    have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ exp (-((-x)/q.2.2.1)^q.1))
    have hl : (∫ x in Iio (0:ℝ),exp (-((-x)/q.2.2.1)^q.1)) =
        q.2.2.1*Gamma (1+1/q.1) := by
      rw [← integral_Iic_eq_integral_Iio,← right_kernel_integral hv hq.2.1]
      simpa using h.symm
    rw [hl]
    field_simp [(width_pos hq).ne',hg.ne']
  rw [he',ENNReal.toReal_ofReal (div_nonneg hq.2.1.le (width_pos hq).le)]

theorem right_side_mass {q : Parameter} (hq : q∈domain) :
    (law q).real (Ici q.2.1)=q.2.2.2/width q := by
  let := probability hq
  rw [← compl_Iio,probReal_compl_eq_one_sub measurableSet_Iio,left_side_mass hq]
  unfold width
  field_simp [(add_pos hq.2.1 hq.2.2).ne']
  <;> ring

/-- In the fixed-join local alternative with leakage h/n, wrong-side
counts have the Poisson law in total variation up to h²/n. -/
theorem left_side_poisson {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {q : Parameter} (hq : q∈domain)
    (s : IIDSample P (law q)) (n : ℕ) (hn : 0<n) (h : ℝ≥0)
    (hl : q.2.2.1/width q=(h:ℝ)/n) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n,
      Lattice.escapeMark (Ici q.2.1) (s.obs i ω))) (poissonMeasure h) ((h:ℝ)^2/n) := by
  let := probability hq
  apply local_escape_tv s measurableSet_Ici n hn h
  rw [compl_Ici,left_side_mass hq,hl]

/-- The reflected half-face has the corresponding right-side leakage. -/
theorem right_side_poisson {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {q : Parameter} (hq : q∈domain)
    (s : IIDSample P (law q)) (n : ℕ) (hn : 0<n) (h : ℝ≥0)
    (hl : q.2.2.2/width q=(h:ℝ)/n) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n,
      Lattice.escapeMark (Iio q.2.1) (s.obs i ω))) (poissonMeasure h) ((h:ℝ)^2/n) := by
  let := probability hq
  apply local_escape_tv s measurableSet_Iio n hn h
  rw [compl_Iio,right_side_mass hq,hl]

end Asymptotics.SgedSubunit
