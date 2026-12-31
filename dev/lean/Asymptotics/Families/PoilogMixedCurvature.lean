module

public import Asymptotics.Families.PoilogCurvature
import all Asymptotics.Families.PoilogCurvature
import UnivariateML.Family.PoilogFixed

set_option linter.style.header false

/-! # Coupled score derivatives near the Poisson member

Both log location and half-variance may vary. The same exponential count
envelope controls both derivatives of the score with respect to half-variance.

## Deviations

The uniform approximation holds in a neighborhood of a fixed Poisson
truth. The derivatives in half-variance are one-sided at zero.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Poilog
open scoped ENNReal NNReal

namespace Asymptotics.Poilog

noncomputable section

def locScore (u : ℝ) (k : ℕ) (t : ℝ) :=
  (k:ℝ) - (k+1:ℝ)*heat u (k+1) t / heat u k t

def mixed (u : ℝ) (k : ℕ) (t : ℝ) :=
  ((k+1:ℝ)*heat u (k+1) t / heat u k t) * (varScore u k t - varScore u (k+1) t)

theorem loc_deriv (u t : ℝ) (k : ℕ) :
    HasDerivAt (fun x ↦ Real.log (heat x k t)) (locScore u k t) u := by
  have hh := (deriv_mass (Real.sqrt (2*t)) u k).log (mass_pos _ _).ne'
  rw [sub_div,mul_div_cancel_right₀ _ (mass_pos _ _).ne'] at hh
  exact hh

theorem mixed_deriv (u : ℝ) (k : ℕ) {t : ℝ} (ht : 0 ≤ t) :
    HasDerivWithinAt (locScore u k) (mixed u k t) (Ici 0) t := by
  have h := (((heat_deriv u (k+1) ht).const_mul (k+1:ℝ)).div
    (heat_deriv u k ht) (heat_pos _ _ _).ne').const_sub (k:ℝ)
  convert h using 1
  all_goals first | rfl | (simp only [mixed,varScore]; field_simp
    [(heat_pos u k t).ne',(heat_pos u (k+1) t).ne']; ring)

theorem loc_zero (u : ℝ) (k : ℕ) : locScore u k 0 = (k:ℝ) - Real.exp u := by
  rw [locScore,heat_zero,heat_zero,pmf_succ,mul_div_cancel_right₀ _
    (UnivariateML.MixedPoisson.pmf_pos (Real.exp_pos _) k).ne']

theorem mixed_mean (μ : ℝ) : (∫ k, mixed μ k 0 ∂law (μ, 0)) = -Real.exp μ := by
  have he (k : ℕ) : mixed μ k 0 = -2*Real.exp μ*k + (2*(Real.exp μ)^2 - Real.exp μ) := by
    rw [mixed,heat_zero,heat_zero,pmf_succ,mul_div_cancel_right₀ _
      (UnivariateML.MixedPoisson.pmf_pos (Real.exp_pos _) k).ne',varScore_zero,varScore_zero,
      Nat.cast_succ]
    ring
  rw [law_zero_scale]
  let r := (Real.exp μ).toNNReal
  have h1 : Integrable (fun k : ℕ ↦ (k:ℝ)) (poissonMeasure r) := by
    simpa using Face.NBinom.integrable_power r 1
  simp_rw [he]
  rw [integral_add (h1.const_mul _) (integrable_const _),integral_const_mul,
    (Face.NBinom.poisson_raw_moments r).1,integral_const,probReal_univ,one_smul,
    show (r:ℝ) = Real.exp μ from Real.coe_toNNReal _ (Real.exp_pos _).le]
  ring

theorem mixed_bound (u : ℝ) (k : ℕ) {t : ℝ} (ht : t ≤ 1) :
    ‖mixed u k t‖ ≤ 32*(major u k)^4 := by
  have hb : 1 ≤ major u k := Real.one_le_exp (by positivity)
  have hp := heat_pos u k t
  have hs (i : ℕ) (hi : i ≤ k+2) : ‖varScore u i t‖ ≤ 4*(major u k)^2 := by
    have h₀ := operator_bound u k i hi ht (fun j ↦ heat u j t) (C := 1)
      zero_le_one (fun j _ ↦ by rw [one_mul,Real.norm_of_nonneg (heat_pos _ _ _).le])
    rw [mul_one] at h₀
    rw [varScore,norm_div,Real.norm_of_nonneg (heat_pos _ _ _).le,
      div_le_iff₀ (heat_pos _ _ _)]
    exact h₀
  have ht' := heat_pos u (k+1) t
  rw [mixed,norm_mul,Real.norm_of_nonneg (by positivity : 0 ≤ (k+1:ℝ)*heat u (k+1) t / heat u k t)]
  have hv := (div_le_iff₀ hp).mpr (adjacent u k (j := k) (by omega) ht)
  have hw := (norm_sub_le ..).trans (add_le_add (hs k (by omega)) (hs (k+1) (by omega)))
  apply (mul_le_mul hv hw (norm_nonneg _) (zero_le_one.trans hb)).trans
  nlinarith only [mul_le_mul_of_nonneg_left hb
    (pow_nonneg (zero_le_one.trans hb) 3),pow_nonneg (zero_le_one.trans hb) 4]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {μ : ℝ}

private theorem continuous_pair (k : ℕ) :
    Continuous (fun p : Parameter ↦ mixed p.1 k p.2) ∧
    Continuous (fun p : Parameter ↦ varCurvature p.1 k p.2) := by
  have hc (i : ℕ) : Continuous (fun p : Parameter ↦ heat p.1 i p.2) :=
    (continuous_mass i).comp (show Continuous (fun p : Parameter ↦
      (p.1,Real.sqrt (2*p.2))) by fun_prop)
  have hs (i : ℕ) : Continuous (fun p : Parameter ↦ shifted p.1 i p.2) := by
    unfold shifted operator
    fun_prop
  have hp (i : ℕ) (p : Parameter) := (heat_pos p.1 i p.2).ne'
  have hv (i : ℕ) : Continuous (fun p : Parameter ↦ varScore p.1 i p.2) :=
    (hs i).div (hc i) (hp i)
  have h2 : Continuous (fun p : Parameter ↦ operator k (fun j ↦ shifted p.1 j p.2)) := by
    unfold operator
    fun_prop
  exact ⟨((continuous_const.mul (hc (k+1))).div (hc k) (hp k)).mul
    ((hv k).sub (hv (k+1))), (h2.div (hc k) (hp k)).sub ((hv k).pow 2)⟩

theorem empirical_pair (sample : IIDSample P (law (μ, 0))) {ε : ℝ} (hε : 0 < ε) :
    ∃ ρ > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n ∧ ∀ u t, dist u μ ≤ ρ → 0 ≤ t → t ≤ ρ →
        |empiricalMean sample (fun k ↦ mixed u k t) n ω + Real.exp μ| ≤ ε ∧
        |empiricalMean sample (fun k ↦ varCurvature u k t) n ω + precision μ| ≤ ε := by
  let B (k : ℕ) := 32*(major μ k)^4 * (Real.exp 1)^4
  have hi : Integrable B (law (μ, 0)) := (major_integrable μ).mul_const _
  have hmajor (k : ℕ) (p : Parameter) (hp : p ∈ Metric.closedBall (μ,(0:ℝ)) 1) :
      p.2 ≤ 1 ∧ 32*(major p.1 k)^4 ≤ B k := by
    rw [Metric.mem_closedBall,Prod.dist_eq,Real.dist_eq,Real.dist_eq,sub_zero,max_le_iff] at hp
    refine ⟨(le_abs_self _).trans hp.2,?_⟩
    unfold B
    rw [mul_assoc,← mul_pow]
    apply mul_le_mul_of_nonneg_left _ (by norm_num)
    apply pow_le_pow_left₀ (Real.exp_pos _).le
    simp only [major,← Real.exp_add,Real.exp_le_exp]
    linarith [abs_sub_abs_le_abs_sub p.1 μ,hp.1]
  obtain ⟨a,ha,_,G,hG,h₁⟩ := EmpiricalTaylor.uniform_near sample (p := (μ,(0:ℝ)))
    (r := 1) one_pos (f := fun k p ↦ mixed p.1 k p.2)
    (fun k ↦ (continuous_pair k).1.continuousOn) (fun _ _ ↦ Measurable.of_discrete) hi
    (fun k p hp ↦ (mixed_bound _ _ (hmajor k p hp).1).trans (hmajor k p hp).2) hε
  obtain ⟨b,hb,_,F,hF,h₂⟩ := EmpiricalTaylor.uniform_near sample (p := (μ,(0:ℝ)))
    (r := 1) one_pos (f := fun k p ↦ varCurvature p.1 k p.2)
    (fun k ↦ (continuous_pair k).2.continuousOn) (fun _ _ ↦ Measurable.of_discrete) hi
    (fun k p hp ↦ (curvature_bound _ _ (hmajor k p hp).1).trans (hmajor k p hp).2) hε
  refine ⟨min a b,lt_min ha hb,fun n ↦ G n ∩ F n,?_,?_⟩
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (by simpa using hG.add hF) (fun _ ↦ bot_le) (fun n ↦ ?_)
    rw [compl_inter]
    exact measure_union_le _ _
  intro n ω hw
  refine ⟨(h₁ n ω hw.1).1,?_⟩
  intro u t hu ht ht'
  have hd : dist (u,t) (μ,(0:ℝ)) ≤ min a b := by
    rw [Prod.dist_eq,max_le_iff]
    exact ⟨hu,by simpa [Real.dist_eq,abs_of_nonneg ht] using ht'⟩
  have h₃ := (h₁ n ω hw.1).2 (u,t) (hd.trans (min_le_left _ _))
  have h₄ := (h₂ n ω hw.2).2 (u,t) (hd.trans (min_le_right _ _))
  simp only [mixed_mean,curvature_mean,sub_neg_eq_add,Real.norm_eq_abs] at h₃ h₄
  exact ⟨h₃,h₄⟩

end
end Asymptotics.Poilog
end
