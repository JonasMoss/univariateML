module

public import Asymptotics.Families.SupportLogConcaveExclusion
public import Asymptotics.Families.BurrSeamConfine

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.SupportEmpiricalIntervals
open TauCeti.Probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} [IsProbabilityMeasure ν]

theorem gc_ae (s : IIDSample P ν) :
    ∀ᵐ w ∂P,Tendsto (fun n ↦ kolmogorovSmirnovDist (empiricalMeasure (fun i ↦ s.obs i w) n) ν)
      atTop (𝓝 0) := by
  let t : IIDSample P ν := {
    obs i := (s.law i).aemeasurable.mk (s.obs i)
    independent := s.independent.congr (fun i ↦ (s.law i).aemeasurable.ae_eq_mk)
    law i := (s.law i).congr (s.law i).aemeasurable.ae_eq_mk.symm }
  have h := tendsto_kolmogorovSmirnovDist_empiricalMeasure_ae
    (X:=t.obs) (fun i ↦ (s.law i).aemeasurable.measurable_mk)
    (fun i ↦ (t.law i).map_eq) (fun _ _ hij ↦ t.independent.indepFun hij)
  filter_upwards [h,ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk] with w hw heq
  have he : (fun i ↦ s.obs i w)=(fun i ↦ t.obs i w) := funext heq
  rwa [he]

theorem integrable_empirical (x : ℕ→ℝ) (n : ℕ) {f : ℝ→ℝ} (hf : Measurable f) :
    Integrable f (empiricalMeasure x n : Measure ℝ) := by
  obtain ⟨A,hA⟩ := exists_finset_ae_mem_empiricalMeasure x n
  apply (integrable_const (∑ a∈A,|f a|)).mono' hf.aestronglyMeasurable
  filter_upwards [hA] with z hz
  rw [Real.norm_eq_abs]
  exact Finset.single_le_sum (fun i _ ↦ abs_nonneg (f i)) hz

theorem positive_empirical (x : ℕ→ℝ) (n : ℕ) (hx : ∀ i,0<x i) :
    ∀ᵐ z ∂(empiricalMeasure x n : Measure ℝ),0<z := by
  rw [ae_iff]
  change (empiricalMeasure x n : Measure ℝ) (Ioi 0)ᶜ=0
  rw [empiricalMeasure_apply measurableSet_Ioi.compl]
  have H (i : ℕ) : (Ioi (0:ℝ))ᶜ.indicator (1:ℝ→ℝ≥0∞) (x i)=0 :=
    indicator_of_notMem (show x i∉(Ioi (0:ℝ))ᶜ from not_not.mpr (hx i)) _
  simp_rw [H]
  simp

theorem integral_empirical_eq (s : IIDSample P ν) (w : Ω) (n : ℕ) {f : ℝ→ℝ} (hf : Measurable f) :
    (∫ x,f x ∂(empiricalMeasure (fun i ↦ s.obs i w) n : Measure ℝ))=
      empiricalMean s f (n+1) w := by
  exact integral_empiricalMeasure hf.stronglyMeasurable

/-- Two separated positive windows control the mean absolute deviation
uniformly over all possible modes. -/
theorem positive_deviation {n : ℕ} (y : Fin n→ℝ) {η : ℝ} (hη : 0<η)
    (h1 : η≤(∑ i,BurrSeamConfine.window 1 2 (y i))/n)
    (h2 : η≤(∑ i,BurrSeamConfine.window 4 5 (y i))/n) :
    ∀ m : ℝ, η/4*(1+|m|)≤(∑ i,|y i-m|)/n := by
  intro m
  have hbound {a b : ℝ} (H : ∀ x∈Ioo a b,(1+|m|)/4≤|x-m|)
      (h : η≤(∑ i,BurrSeamConfine.window a b (y i))/n) :
      η/4*(1+|m|)≤(∑ i,|y i-m|)/n := by
    have hp (i : Fin n) : (1+|m|)/4*BurrSeamConfine.window a b (y i)≤|y i-m| := by
      by_cases hi : y i∈Ioo a b
      · rw [BurrSeamConfine.window,indicator_of_mem hi,mul_one]
        exact H _ hi
      · simp [BurrSeamConfine.window,indicator_of_notMem hi,abs_nonneg]
    have HH := div_le_div_of_nonneg_right (Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hp i)) (Nat.cast_nonneg n)
    rw [← Finset.mul_sum, mul_div_assoc] at HH
    have H' := mul_le_mul_of_nonneg_left h (show 0≤(1+|m|)/4 by positivity)
    linarith
  by_cases hm : 3≤m
  · apply hbound (a:=1) (b:=2) _ h1
    intro x hx
    rw [abs_of_nonneg (by linarith),abs_of_neg (by linarith [hx.2])]
    linarith [hx.2]
  · apply hbound (a:=4) (b:=5) _ h2
    intro x hx
    rw [abs_of_pos (show 0<x-m by linarith [hx.1])]
    rcases le_or_gt 0 m with h|h
    · rw [abs_of_nonneg h]
      linarith [hx.1]
    · rw [abs_of_neg h]
      linarith [hx.1]

end Asymptotics.SupportEmpiricalIntervals
