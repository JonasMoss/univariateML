module

public import Asymptotics.Families.GQuantileNormal
import Mathlib.LinearAlgebra.Matrix.Notation

/-!
# Measurable normal MLEs for g-and-k and Tukey g-and-h

Construct measurable versions of the normal submodel fits from the sample
mean and root mean squared deviations. Independent Gaussian observations
are almost surely distinct, so the finite-sample formulas apply from n = 2.

## Deviations

The estimates are arbitrary on the probability-zero exceptional sets and
the claims concern both shapes held at zero.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Real Filter Topology
open UnivariateML.GQuantileNormal
open scoped Matrix

namespace Asymptotics.GQuantileMLE

open Asymptotics.GQuantileNormal

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => EuclideanSpace ℝ (Fin 2)

private theorem distinct {p : V} (hp : p ∈ domain)
    (s : IIDSample P (gaussianReal (p 0) (toNNReal ((p 1) ^ 2)))) :
    ∀ᵐ ω ∂P, s.obs 0 ω ≠ s.obs 1 ω := by
  have hv : 0 < (p 1) ^ 2 := sq_pos_of_pos (show 0 < p 1 from hp)
  have hn : toNNReal ((p 1) ^ 2) ≠ 0 := (toNNReal_pos.mpr hv).ne'
  have he : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
    (measurableSet_eq_fun measurable_fst measurable_snd).compl
  have hind := (s.independent.indepFun (show (0 : ℕ) ≠ 1 by decide)).map_prod_eq_prod_map_map
    (s.law 0).aemeasurable (s.law 1).aemeasurable
  rw [(s.law 0).map_eq, (s.law 1).map_eq] at hind
  rw [← ae_map_iff ((s.law 0).aemeasurable.prodMk (s.law 1).aemeasurable) he, hind]
  refine (Measure.ae_prod_iff_ae_ae he).2 (ae_of_all _ fun x ↦ ?_)
  rw [ae_iff]
  have hz := gaussianReal_absolutelyContinuous (p 0) hn (measure_singleton x)
  simpa [eq_comm] using hz

private def estimate {n : ℕ} (x : Fin n → ℝ) : V :=
  !₂[UnivariateML.Normal.mean x, UnivariateML.Normal.sd x (UnivariateML.Normal.mean x)]

private theorem eq_lik (F : Family) {n : ℕ} (x : Fin n → ℝ) (q : V) :
    finLogLikelihood (density F) x q = logLik F x (q 0) (q 1) := by
  simp only [finLogLikelihood, density, logLik]

private theorem transfer (L : ℝ → ℝ → ℝ) (f : V → ℝ)
    (he : ∀ q, f q = L (q 0) (q 1)) (p : ℝ × ℝ)
    (hp : p ∈ UnivariateML.Normal.domain)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ L q.1 q.2) UnivariateML.Normal.domain p) :
    (!₂[p.1, p.2] : V) ∈ domain ∧ IsMaxOn f domain (!₂[p.1, p.2] : V) := by
  refine ⟨hp.2, ?_⟩
  intro q hq
  change f q ≤ f (!₂[p.1,p.2] : V)
  rw [he, he]
  exact hm (show (q 0, q 1) ∈ UnivariateML.Normal.domain from ⟨mem_univ _, hq⟩)

private theorem best (F : Family) {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∃ i j, x i ≠ x j) :
    estimate x ∈ domain ∧ IsMaxOn (finLogLikelihood (density F) x) domain (estimate x) := by
  have hb := (joint_mle F hn hx _).mpr rfl
  exact transfer (logLik F x) (finLogLikelihood (density F) x) (eq_lik F x) _ hb.1 hb.2

/-- A measurable sequence attaining the maximum a.s. for each n ≥ 2,
with consistency and the Gaussian limit in the original scale. -/
theorem exists_mle (F : Family) {p : V} (hp : p ∈ domain)
    (s : IIDSample P (gaussianReal (p 0) (toNNReal ((p 1) ^ 2)))) :
    ∃ m : EstimatorSequence Ω V,
      (∀ n ≥ 2, ∀ᵐ ω ∂P, m.estimate n ω ∈ domain ∧
        IsMaxOn (sampleLogLikelihood s (density F) n ω) domain (m.estimate n ω)) ∧
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information (p 1)) := by
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  let data (n : ℕ) (ω : Ω) := fun i : Fin n ↦ obs i ω
  have hmle (n : ℕ) : Measurable (fun ω ↦ estimate (data n ω)) := by
    have hu : Measurable (fun ω ↦ UnivariateML.Normal.mean (data n ω)) :=
      (Finset.measurable_fun_sum Finset.univ (fun i : Fin n ↦ fun _ ↦ hm i)).div_const _
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact hu
    · exact ((Finset.measurable_fun_sum Finset.univ
        (fun i : Fin n ↦ fun _ ↦ ((hm i).sub hu).pow_const 2)).div_const _).sqrt
  let m : EstimatorSequence Ω V := ⟨fun n ω ↦ estimate (data n ω), hmle⟩
  have hbest (n : ℕ) (hn : 2 ≤ n) : ∀ᵐ ω ∂P, m.estimate n ω ∈ domain ∧
      IsMaxOn (sampleLogLikelihood s (density F) n ω) domain (m.estimate n ω) := by
    have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
      ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
    filter_upwards [he, distinct hp s] with ω hω h01
    have heq : sampleLogLikelihood s (density F) n ω =
        finLogLikelihood (density F) (data n ω) := by
      funext q
      rw [sampleLogLikelihood_eq_fin]
      exact congrArg (fun d ↦ finLogLikelihood (density F) d q)
        (funext fun i : Fin n ↦ hω i)
    rw [heq]
    apply best F (by omega) (x := data n ω)
    refine ⟨⟨0, by omega⟩, ⟨1, by omega⟩, ?_⟩
    change obs 0 ω ≠ obs 1 ω
    rwa [← hω, ← hω]
  refine ⟨m, hbest, mle_limit F hp s m (tendsto_const_nhds.congr' ?_)⟩
  filter_upwards [eventually_ge_atTop (2 : ℕ)] with n hn
  exact (ae_iff.mp (hbest n hn)).symm

local notation "V₁" => EuclideanSpace ℝ (Fin 1)

/-- The same measurable selection argument applies to each remaining free
coordinate when the other location-scale coordinate is held. -/
private theorem maximizer {p : V} (hp : p ∈ domain)
    (s : IIDSample P (gaussianReal (p 0) (toNNReal ((p 1) ^ 2))))
    (L : ℝ → V₁ → ℝ) (D : Set V₁)
    (fit : ∀ n, (Fin n → ℝ) → ℝ) (hm : ∀ n, Measurable (fit n))
    (hb : ∀ n, 0 < n → ∀ x : Fin n → ℝ, (∃ i j, x i ≠ x j) →
      (!₂[fit n x] : V₁) ∈ D ∧ IsMaxOn (finLogLikelihood L x) D (!₂[fit n x] : V₁)) :
    ∃ m : EstimatorSequence Ω V₁, MaximizesInProbability s L D m := by
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  let data (n : ℕ) (ω : Ω) := fun i : Fin n ↦ obs i ω
  have hmle (n : ℕ) : Measurable (fun ω ↦ (!₂[fit n (data n ω)] : V₁)) := by
    apply (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    exact (hm n).comp (Measurable.of_eval fun i : Fin n ↦ ho i)
  let m : EstimatorSequence Ω V₁ := ⟨fun n ω ↦ !₂[fit n (data n ω)], hmle⟩
  refine ⟨m, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop (2 : ℕ)] with n hn
  suffices he : ∀ᵐ ω ∂P, m.estimate n ω ∈ D ∧
      IsMaxOn (sampleLogLikelihood s L n ω) D (m.estimate n ω) from (ae_iff.mp he).symm
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he, distinct hp s] with ω hω h01
  have heq : sampleLogLikelihood s L n ω = finLogLikelihood L (data n ω) := by
    funext q
    rw [sampleLogLikelihood_eq_fin]
    exact congrArg (fun d ↦ finLogLikelihood L d q) (funext fun i : Fin n ↦ hω i)
  rw [heq]
  apply hb n (by omega) (data n ω)
  refine ⟨⟨0, by omega⟩, ⟨1, by omega⟩, ?_⟩
  change obs 0 ω ≠ obs 1 ω
  rwa [← hω, ← hω]

private theorem mean_max (F : Family) {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ : ℝ} (hs : 0 < σ) :
    IsMaxOn (finLogLikelihood (fun a (u : V₁) ↦ logDensity F a (u 0) σ) x)
      univ (!₂[UnivariateML.Normal.mean x] : V₁) := by
  have hb := (UnivariateML.GQuantileNormal.held_scale F hn x hs _).mpr rfl
  intro q _
  change finLogLikelihood (fun a (u : V₁) ↦ logDensity F a (u 0) σ) x q ≤
    finLogLikelihood (fun a (u : V₁) ↦ logDensity F a (u 0) σ) x
      (!₂[UnivariateML.Normal.mean x] : V₁)
  simp only [finLogLikelihood]
  exact hb (mem_univ _)

private theorem sd_max (F : Family) {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {μ : ℝ} (hx : ∃ i, x i ≠ μ) :
    0 < UnivariateML.Normal.sd x μ ∧
    IsMaxOn (finLogLikelihood (fun a (u : V₁) ↦ logDensity F a μ (u 0)) x)
      {u | 0 < u 0} (!₂[UnivariateML.Normal.sd x μ] : V₁) := by
  have hb := (UnivariateML.GQuantileNormal.held_median F hn hx _).mpr rfl
  refine ⟨hb.1, ?_⟩
  intro q hq
  change finLogLikelihood (fun a (u : V₁) ↦ logDensity F a μ (u 0)) x q ≤
    finLogLikelihood (fun a (u : V₁) ↦ logDensity F a μ (u 0)) x
      (!₂[UnivariateML.Normal.sd x μ] : V₁)
  simp only [finLogLikelihood]
  exact hb.2 (show q 0 ∈ Ioi 0 from hq)

/-- Nonvacuity of the maximizing sequence condition with scale held. -/
theorem exists_held_scale (F : Family) (c σ : ℝ) (hs : 0 < σ)
    (s : IIDSample P (gaussianReal c (toNNReal (σ ^ 2)))) :
    ∃ m : EstimatorSequence Ω V₁, MaximizesInProbability s
      (fun x u ↦ logDensity F x (u 0) σ) univ m := by
  apply maximizer (p := !₂[c,σ]) hs s _ _ (fun _ x ↦ UnivariateML.Normal.mean x)
  · intro n
    exact (Finset.measurable_fun_sum Finset.univ
      (fun i : Fin n ↦ fun _ ↦ measurable_pi_apply i)).div_const _
  · intro n hn x _
    exact ⟨mem_univ _, mean_max F hn x hs⟩

/-- Nonvacuity of the maximizing sequence condition with median held. -/
theorem exists_held_median (F : Family) (c σ : ℝ) (hs : 0 < σ)
    (s : IIDSample P (gaussianReal c (toNNReal (σ ^ 2)))) :
    ∃ m : EstimatorSequence Ω V₁, MaximizesInProbability s
      (fun x u ↦ logDensity F x c (u 0)) {u | 0 < u 0} m := by
  apply maximizer (p := !₂[c,σ]) hs s _ _ (fun _ x ↦ UnivariateML.Normal.sd x c)
  · intro n
    exact ((Finset.measurable_fun_sum Finset.univ
      (fun i : Fin n ↦ fun _ ↦ ((show Measurable (fun x : Fin n → ℝ ↦ x i)
        from measurable_pi_apply i).sub_const c).pow_const 2)).div_const _).sqrt
  · rintro n hn x ⟨i, j, hij⟩
    have hx : ∃ l, x l ≠ c := by
      by_contra! h
      exact hij ((h i).trans (h j).symm)
    exact ⟨(sd_max F hn x hx).1, (sd_max F hn x hx).2⟩

end
end Asymptotics.GQuantileMLE
end
