module

public import Asymptotics.Families.HypergeometricCells3
public import Asymptotics.Families.SingularDiscreteDesign

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
namespace Asymptotics.HyperBinaryFaceLimit
open HypergeometricCells

/-- Exact saturation of binary samples extends to any enlargement of the
integer urn family, provided one of the two one-draw orientations is
available. Such enlargements can contain all the population limits. -/
theorem binary_argmax {n : ℕ} (hn : 0<n) (x : Fin n→ℕ)
    (hx : ∀ i, x i=0∨x i=1) (D : Set (ProbabilityMeasure ℕ))
    (hD : (∀ N (hN : 0<N) (K : Fin (N+1)), law N K ⟨1,by omega⟩∈D) ∨
      (∀ N (hN : 0<N) (K : Fin (N+1)), law N ⟨1,by omega⟩ K∈D))
    (q : ProbabilityMeasure ℕ) (hq : IsMaxOn (Lattice.massLikelihood x) D q) :
    (q : Measure ℕ).real {1} = (∑ i : Fin n, (x i:ℝ))/(n:ℝ) := by
  obtain ⟨p,hp,K,hK,hK',_⟩ := binary_sample_fit hn x hx
  obtain ⟨p',hp',hsat⟩ := Lattice.pair_saturated_mle hn 0 1 (by decide) x hx
  have hEq : p=p' := by
    apply Subtype.ext
    apply mul_left_cancel₀ (Nat.cast_ne_zero.mpr hn.ne' : (n:ℝ)≠0)
    rw [hp,hp']
    congr 1
    apply Finset.sum_congr rfl
    intro i _
    rcases hx i with h|h <;> simp [h]
  have hmem : Lattice.pairLaw (0:ℕ) 1 p'∈D := by
    rw [← hEq]
    rcases hD with h|h
    · rw [← hK]; exact h n hn K
    · rw [← hK']; exact h n hn K
  have hmax := hq hmem
  have hsatq := hsat q
  have hq' := hsatq.2.mp (le_antisymm hsatq.1 hmax)
  rw [hq',Lattice.pairLaw_mass_b 0 1 (by decide),← hEq]
  apply (eq_div_iff (Nat.cast_ne_zero.mpr hn.ne')).mpr
  rw [mul_comm,hp,Nat.cast_sum]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Complete probability-quotient limit for the binary large-population
subcase, over the actual integer family or its closure. -/
theorem binary_mle_limit (p : I)
    (s : IIDSample P (Lattice.pairLaw (0:ℕ) 1 p : Measure ℕ))
    (D : Set (ProbabilityMeasure ℕ))
    (hD : (∀ N (hN : 0<N) (K : Fin (N+1)), law N K ⟨1,by omega⟩∈D) ∨
      (∀ N (hN : 0<N) (K : Fin (N+1)), law N ⟨1,by omega⟩ K∈D))
    (fit : ℕ → Ω → ProbabilityMeasure ℕ) (m : EstimatorSequence Ω ℝ)
    (hm : ∀ n w, m.estimate n w = (fit n w : Measure ℕ).real {1})
    (hfit : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
       (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate (p:ℝ) ∧
    TendstoInDistribution (rootNError m.estimate (p:ℝ)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
  let G (n : ℕ) (w : Ω) := (Real.sqrt (n:ℝ))⁻¹ *
    ((∑ i∈Finset.range n,(s.obs i w:ℝ))-(n:ℝ)*(p:ℝ))
  have hlim := binary_sample_clt p s
  have hs : ∀ᵐ w ∂P, ∀ i : ℕ, s.obs i w=0∨s.obs i w=1 := by
    apply ae_all_iff.mpr
    intro i
    have hL : HasLaw (s.obs i) (binomial 1 p) P := by
      rw [← pair_binary_law_eq p]; exact s.law i
    filter_upwards [ae_le_of_hasLaw_binomial hL] with w hw
    omega
  have herror : TendstoInMeasure P (fun n w ↦ rootNError m.estimate (p:ℝ) n w-G n w)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono_ae
    filter_upwards [hs] with w hw
    intro he hf
    have h := binary_argmax hn (fun i : Fin n ↦ s.obs i w) (fun i ↦ hw i) D hD (fit n w) hf
    rw [← hm] at h
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w:ℝ)) n] at h
    have hs' : Real.sqrt (n:ℝ) ≠ 0 := Real.sqrt_ne_zero'.mpr (by exact_mod_cast hn)
    have hEq : rootNError m.estimate (p:ℝ) n w=G n w := by
      unfold rootNError G
      rw [h,smul_eq_mul]
      field_simp [hs',show (n:ℝ)≠0 by exact_mod_cast hn.ne']
      rw [Real.sq_sqrt (by positivity)]
    rw [hEq,sub_self,sub_zero,norm_zero] at he
    exact hε.not_ge he
  have h := limit_of_sub_tendstoInMeasure (show TendstoInDistribution G atTop id (fun _ ↦ P)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) from hlim)
    (fun n ↦ by unfold rootNError; exact ((m.measurable_estimate n).sub_const _).const_mul _ |>.aemeasurable)
    herror
  exact ⟨consistent_of_rootN_limit h,h⟩

end Asymptotics.HyperBinaryFaceLimit
end
