module
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Rate2UniformTailProbability
open Threshold

noncomputable def tail (n : ℕ) (M R x : ℝ) :=
  (Ioi (M/(n:ℝ))).indicator (fun y ↦ exp (-(n:ℝ)/R*y)) x

theorem tail_nonneg (n : ℕ) (M R x : ℝ) : 0≤tail n M R x := by
  unfold tail
  exact indicator_nonneg (fun _ _ ↦ (exp_pos _).le) _

theorem uniform_tail_integrable {n : ℕ} (hn : 0<n) {R : ℝ} (hR : 0<R) (M : ℝ) :
    Integrable (tail n M R) (uniformLaw 0 1) := by
  have he : uniformLaw 0 1=volume.restrict (Ioo (0:ℝ) 1) := by simp [uniformLaw]
  rw [he]
  unfold tail
  rw [integrable_indicator_iff measurableSet_Ioi]
  rw [IntegrableOn,Measure.restrict_restrict measurableSet_Ioi]
  apply (integrableOn_exp_mul_Ioi (a:= -(n:ℝ)/R)
    (div_neg_of_neg_of_pos (neg_lt_zero.mpr (Nat.cast_pos.mpr hn)) hR) (M/n)).mono_set
  exact inter_subset_left

/-- Explicit uniform in sample size expected exponential tail, beyond
a physical cutoff M. This is the stochastic envelope for truncating
both edge paths; no Poisson coupling is needed for this bound. -/
theorem uniform_tail_mean {n : ℕ} (hn : 0<n) {R : ℝ} (hR : 0<R) (M : ℝ) :
    (n:ℝ)*(∫ x,tail n M R x ∂uniformLaw 0 1)≤R*exp (-M/R) := by
  have hN : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hA : -(n:ℝ)/R<0 := div_neg_of_neg_of_pos (neg_lt_zero.mpr hN) hR
  have he : uniformLaw 0 1=volume.restrict (Ioo (0:ℝ) 1) := by simp [uniformLaw]
  rw [he]
  unfold tail
  rw [integral_indicator measurableSet_Ioi,Measure.restrict_restrict measurableSet_Ioi]
  have hh := setIntegral_mono_set
    (integrableOn_exp_mul_Ioi hA (M/(n:ℝ)))
    (ae_of_all _ fun _ ↦ (exp_pos _).le)
    (show Ioi (M/(n:ℝ))∩Ioo (0:ℝ) 1 ≤ᵐ[(volume:Measure ℝ)] Ioi (M/(n:ℝ)) from
      ae_of_all _ fun _ h ↦ h.1)
  apply (mul_le_mul_of_nonneg_left hh hN.le).trans
  rw [integral_exp_mul_Ioi hA]
  have hE : -(n:ℝ)/R*(M/(n:ℝ))= -M/R := by field_simp [hN.ne',hR.ne']
  rw [hE]
  field_simp [hN.ne',hR.ne'] <;> norm_num

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Markov bound for the whole discarded empirical edge sum. The
right edge follows by reflection of the uniform sample. -/
theorem sample_tail_probability (s : IIDSample P (uniformLaw 0 1))
    {n : ℕ} (hn : 0<n) {R ε : ℝ} (hR : 0<R) (hε : 0<ε) (M : ℝ) :
    P.real {ω | ε≤∑ i∈Finset.range n,tail n M R (s.obs i ω)}≤R*exp (-M/R)/ε := by
  let S (ω : Ω) := ∑ i∈Finset.range n,tail n M R (s.obs i ω)
  have hi := uniform_tail_integrable hn hR M
  have hI : Integrable S P := integrable_finsetSum _ (fun i _ ↦ (s.law i).integrable_comp hi)
  have hnon : ∀ᵐ ω ∂P,0≤S ω := ae_of_all _ fun ω ↦
    Finset.sum_nonneg (fun i _ ↦ tail_nonneg n M R (s.obs i ω))
  have h := mul_meas_ge_le_integral_of_nonneg hnon hI ε
  have he : ∫ ω,S ω ∂P=(n:ℝ)*(∫ x,tail n M R x ∂uniformLaw 0 1) := by
    unfold S
    rw [integral_finsetSum _ (fun i _ ↦ show Integrable (fun ω ↦ tail n M R (s.obs i ω)) P from (s.law i).integrable_comp hi)]
    have hrow (i : ℕ) : (∫ ω,tail n M R (s.obs i ω) ∂P)=
        ∫ x,tail n M R x ∂uniformLaw 0 1 := (s.law i).integral_comp hi.aestronglyMeasurable
    simp_rw [hrow,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  rw [he] at h
  apply (le_div_iff₀ hε).2
  rw [mul_comm]
  exact h.trans (uniform_tail_mean hn hR M)

#print axioms uniform_tail_mean
#print axioms sample_tail_probability
end Asymptotics.Rate2UniformTailProbability
