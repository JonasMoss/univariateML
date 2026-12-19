module

public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Atom

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped unitInterval NNReal ENNReal

namespace Asymptotics.Lattice

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Upper endpoint of the fixed-size binomial. -/
theorem binomial_one_atom (m : ℕ) :
    binomial m (1 : I) = Measure.dirac m := by
  let μ : ProbabilityMeasure ℕ := ⟨binomial m 1, inferInstance⟩
  exact (atom_mass_one_iff (a := m) μ).1 (by simp [μ])

noncomputable def closedAllBinomial : Set (ProbabilityMeasure ℕ) :=
  Set.range fun p : ℕ × I ↦ (⟨binomial p.1 p.2, inferInstance⟩ : ProbabilityMeasure ℕ)

omit [IsProbabilityMeasure P] in
/-- With unknown size, atom truth identifies the fitted law, not necessarily
the size or probability. In particular every size at probability zero agrees. -/
theorem allBinomial_atom_exact (m : ℕ) (p : I) (hp : p = 0 ∨ p = 1)
    {n : ℕ} (hn : 0 < n) (s : IIDSample P (binomial m p)) :
    ∀ᵐ ω ∂P,
      (∀ ν ∈ closedAllBinomial,
        IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) closedAllBinomial ν ↔
          (ν : Measure ℕ) = binomial m p) ∧
      2 * Real.log (sSup (massLikelihood (fun i : Fin n ↦ s.obs i ω) '' closedAllBinomial) /
        massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨binomial m p, inferInstance⟩) = 0 := by
  obtain ⟨a, ha⟩ : ∃ a : ℕ, binomial m p = Measure.dirac a := by
    rcases hp with rfl | rfl
    · exact ⟨0, binomial_zero_atom m⟩
    · exact ⟨m, binomial_one_atom m⟩
  let d : ProbabilityMeasure ℕ := ⟨binomial m p, inferInstance⟩
  let t : IIDSample P (Measure.dirac a) :=
    ⟨s.obs, s.independent, fun i ↦ ha ▸ s.law i⟩
  have h := atom_exact_experiment t hn closedAllBinomial d ha ⟨(m,p),rfl⟩
  filter_upwards [h] with ω hw
  refine ⟨fun ν hν ↦ ?_, hw.2⟩
  change IsMaxOn (massLikelihood (fun i : Fin n ↦ t.obs i ω)) closedAllBinomial ν ↔ _
  rw [hw.1 ν hν]
  exact ⟨fun e ↦ congrArg ProbabilityMeasure.toMeasure e,
    fun e ↦ ProbabilityMeasure.toMeasure_injective e⟩

omit [IsProbabilityMeasure P] in
/-- Fixed-size binomial atom experiment at either probability endpoint. -/
theorem fixedBinomial_atom_exact (m : ℕ) (p : I) (hp : p = 0 ∨ p = 1)
    {n : ℕ} (hn : 0 < n) (s : IIDSample P (binomial m p)) :
    ∀ᵐ ω ∂P,
      (∀ ν ∈ closedBinomial m,
        IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closedBinomial m) ν ↔
          (ν : Measure ℕ) = binomial m p) ∧
      2 * Real.log (sSup (massLikelihood (fun i : Fin n ↦ s.obs i ω) '' closedBinomial m) /
        massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨binomial m p, inferInstance⟩) = 0 := by
  obtain ⟨a, ha⟩ : ∃ a : ℕ, binomial m p = Measure.dirac a := by
    rcases hp with rfl | rfl
    · exact ⟨0, binomial_zero_atom m⟩
    · exact ⟨m, binomial_one_atom m⟩
  let d : ProbabilityMeasure ℕ := ⟨binomial m p, inferInstance⟩
  let t : IIDSample P (Measure.dirac a) :=
    ⟨s.obs, s.independent, fun i ↦ ha ▸ s.law i⟩
  have h := atom_exact_experiment t hn (closedBinomial m) d ha ⟨p,rfl⟩
  filter_upwards [h] with ω hw
  refine ⟨fun ν hν ↦ ?_, hw.2⟩
  change IsMaxOn (massLikelihood (fun i : Fin n ↦ t.obs i ω)) (closedBinomial m) ν ↔ _
  rw [hw.1 ν hν]
  exact ⟨fun e ↦ congrArg ProbabilityMeasure.toMeasure e,
    fun e ↦ ProbabilityMeasure.toMeasure_injective e⟩

/-- Every leakage value occurs on either atom chart when size is positive.
This gives genuine local alternatives at h/n, not only a conditional bound. -/
theorem binomial_atom_leakage_chart {m : ℕ} (hm : 0 < m) (q : I) :
    (∃ p : I, (binomial m p).real {0} = 1-(q : ℝ)) ∧
    (∃ p : I, (binomial m p).real {m} = 1-(q : ℝ)) := by
  have h : 1-(q : ℝ) ∈ Icc ((0:ℝ)^m) ((1:ℝ)^m) := by
    rw [zero_pow hm.ne', one_pow]
    exact ⟨sub_nonneg.mpr q.2.2, by linarith [q.2.1]⟩
  obtain ⟨r, hr, he⟩ := intermediate_value_Icc (a := (0:ℝ)) (b := 1)
    zero_le_one (continuous_id.pow m).continuousOn h
  refine ⟨⟨⟨1-r, sub_nonneg.mpr hr.2, by linarith [hr.1]⟩, ?_⟩,
    ⟨⟨r,hr⟩, ?_⟩⟩
  · rw [binomial_real_zero]
    change (1-(1-r))^m = 1-(q : ℝ)
    rw [sub_sub_cancel]
    exact he
  · rw [binomial_real_self]
    exact he

theorem poisson_zero_atom : poissonMeasure 0 = Measure.dirac 0 := by
  let μ : ProbabilityMeasure ℕ := ⟨poissonMeasure 0, inferInstance⟩
  exact (atom_mass_one_iff (a := 0) μ).1 (by simp [μ, poissonMeasure_real_singleton])

noncomputable def closedPoisson : Set (ProbabilityMeasure ℕ) :=
  Set.range fun r : ℝ≥0 ↦ (⟨poissonMeasure r, inferInstance⟩ : ProbabilityMeasure ℕ)

omit [IsProbabilityMeasure P] in
/-- The zero-rate Poisson truth is an exact law-level MLE and has zero LR. -/
theorem poisson_atom_exact {n : ℕ} (hn : 0 < n) (s : IIDSample P (poissonMeasure 0)) :
    ∀ᵐ ω ∂P,
      (∀ ν ∈ closedPoisson,
        IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) closedPoisson ν ↔
          (ν : Measure ℕ) = poissonMeasure 0) ∧
      2 * Real.log (sSup (massLikelihood (fun i : Fin n ↦ s.obs i ω) '' closedPoisson) /
        massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨poissonMeasure 0, inferInstance⟩) = 0 := by
  let d : ProbabilityMeasure ℕ := ⟨poissonMeasure 0, inferInstance⟩
  let t : IIDSample P (Measure.dirac 0) :=
    ⟨s.obs, s.independent, fun i ↦ poisson_zero_atom ▸ s.law i⟩
  have h := atom_exact_experiment t hn closedPoisson d poisson_zero_atom ⟨0,rfl⟩
  filter_upwards [h] with ω hw
  refine ⟨fun ν hν ↦ ?_, hw.2⟩
  change IsMaxOn (massLikelihood (fun i : Fin n ↦ t.obs i ω)) closedPoisson ν ↔ _
  rw [hw.1 ν hν]
  exact ⟨fun e ↦ congrArg ProbabilityMeasure.toMeasure e,
    fun e ↦ ProbabilityMeasure.toMeasure_injective e⟩

/-- Poisson totals, including a zero rate. -/
theorem poisson_total_law {r : ℝ≥0} (s : IIDSample P (poissonMeasure r)) (n : ℕ) :
    HasLaw (fun ω ↦ ∑ i ∈ Finset.range n, s.obs i ω) (poissonMeasure (n • r)) P := by
  induction n with
  | zero =>
    simp only [Finset.range_zero, Finset.sum_empty, zero_nsmul, poisson_zero_atom]
    exact ⟨aemeasurable_const, by simp⟩
  | succ n ih =>
    have hind := iIndepFun.indepFun_finset₀ (Finset.range n) {n}
      (by simp) s.independent (fun i ↦ (s.law i).aemeasurable)
    let j : ({n} : Finset ℕ) := ⟨n, by simp⟩
    have hj : Measurable (fun z : (({n} : Finset ℕ) → ℕ) ↦ z j) := measurable_pi_apply j
    have h := hind.comp (φ := fun z : (Finset.range n → ℕ) ↦ ∑ i, z i)
      (ψ := fun z : (({n} : Finset ℕ) → ℕ) ↦ z j) (by fun_prop) hj
    have hi : IndepFun (fun ω ↦ ∑ i ∈ Finset.range n, s.obs i ω) (s.obs n) P := by
      have he : (fun ω ↦ ∑ i : Finset.range n, s.obs i ω) =
          (fun ω ↦ ∑ i ∈ Finset.range n, s.obs i ω) := by
        funext ω
        exact Finset.sum_coe_sort _ (fun i : ℕ ↦ s.obs i ω)
      change IndepFun (fun ω ↦ ∑ i : Finset.range n, s.obs i ω) (s.obs n) P at h
      rw [he] at h
      exact h
    have hl := hi.hasLaw_add_poissonMeasure ih (s.law n)
    rw [succ_nsmul]
    convert hl using 1
    funext ω
    exact Finset.sum_range_succ _ _

/-- At the local rate h/n, the total has exactly the limiting law for every
positive sample size, uniformly in h. -/
theorem poisson_local_exact (n : ℕ) (hn : 0 < n) (h : ℝ≥0)
    (s : IIDSample P (poissonMeasure (h / n))) :
    HasLaw (fun ω ↦ ∑ i ∈ Finset.range n, s.obs i ω) (poissonMeasure h) P := by
  have ht := poisson_total_law s n
  rw [nsmul_eq_mul, mul_div_cancel₀ _ (by exact_mod_cast hn.ne')] at ht
  exact ht

end Asymptotics.Lattice
end
