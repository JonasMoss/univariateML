module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.Distributions.Binomial
import Mathlib.MeasureTheory.Measure.Dirac.Basic

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set
open scoped ENNReal unitInterval

namespace Asymptotics.Lattice

variable {A Ω : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
  [Countable A] [MeasurableSpace Ω] {P : Measure Ω} {a : A}

omit [Countable A] in
/-- The atomic sample is constant simultaneously at all observation indices. -/
theorem atom_sample (s : IIDSample P (Measure.dirac a)) :
    ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω = a := by
  rw [ae_all_iff]
  intro i
  rw [(s.law i).ae_iff (p := (· = a)) (by fun_prop)]
  exact ae_eq_dirac id

/-- Likelihood relative to counting measure. -/
noncomputable def massLikelihood {n : ℕ} (x : Fin n → A) (μ : ProbabilityMeasure A) : ℝ :=
  ∏ i, (μ : Measure A).real {x i}

theorem atom_mass_one_iff (μ : ProbabilityMeasure A) :
    (μ : Measure A).real {a} = 1 ↔ (μ : Measure A) = Measure.dirac a := by
  constructor
  · intro h
    have ha : (μ : Measure A) {a} = 1 := by
      rw [← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def, h]
      simp
    have hc : (μ : Measure A) ({a}ᶜ) = 0 := by
      rw [measure_compl (measurableSet_singleton a) (measure_ne_top _ _), ha, measure_univ, tsub_self]
    apply Measure.ext_of_singleton
    intro b
    by_cases hb : b = a
    · subst b
      simp [ha]
    · have hz : (μ : Measure A) {b} = 0 :=
        measure_mono_null (by simpa [eq_comm] using hb) hc
      simp [hz, Ne.symm hb, Set.indicator]
  · intro h
    simp [h]

/-- Exactly one maximizing law in any accessible closure containing the atom. -/
theorem atom_unique_max {n : ℕ} (hn : 0 < n) (C : Set (ProbabilityMeasure A))
    (d : ProbabilityMeasure A) (hd : (d : Measure A) = Measure.dirac a)
    (hC : d ∈ C) (μ : ProbabilityMeasure A) (_hμ : μ ∈ C) :
    IsMaxOn (massLikelihood (fun _ : Fin n ↦ a)) C μ ↔ μ = d := by
  have hd1 := (atom_mass_one_iff d).2 hd
  have he (ν : ProbabilityMeasure A) :
      massLikelihood (fun _ : Fin n ↦ a) ν = ((ν : Measure A).real {a}) ^ n := by
    simp [massLikelihood]
  have hle (ν : ProbabilityMeasure A) : (ν : Measure A).real {a} ≤ 1 :=
    (by simpa using (measureReal_mono (μ := (ν : Measure A)) (subset_univ {a})))
  constructor
  · intro h
    have hh := h hC
    change massLikelihood (fun _ : Fin n ↦ a) d ≤ massLikelihood (fun _ : Fin n ↦ a) μ at hh
    rw [he, he, hd1, one_pow] at hh
    have hm : (μ : Measure A).real {a} = 1 := by
      by_contra hne
      exact (not_lt_of_ge hh) (pow_lt_one₀ (measureReal_nonneg) (lt_of_le_of_ne (hle μ) hne) hn.ne')
    apply ProbabilityMeasure.toMeasure_injective
    rw [(atom_mass_one_iff μ).1 hm, hd]
  · rintro rfl ν hν
    change massLikelihood (fun _ : Fin n ↦ a) ν ≤ massLikelihood (fun _ : Fin n ↦ a) μ
    rw [he, he, hd1, one_pow]
    exact pow_le_one₀ measureReal_nonneg (hle ν)

omit [MeasurableSingletonClass A] [Countable A] in
theorem atom_lr_zero {n : ℕ} (C : Set (ProbabilityMeasure A))
    (d : ProbabilityMeasure A) (hd : (d : Measure A) = Measure.dirac a) (hC : d ∈ C) :
    2 * Real.log (sSup (massLikelihood (fun _ : Fin n ↦ a) '' C) /
      massLikelihood (fun _ : Fin n ↦ a) d) = 0 := by
  have hd1 : massLikelihood (fun _ : Fin n ↦ a) d = 1 := by
    simp [massLikelihood, hd]
  have hs : sSup (massLikelihood (fun _ : Fin n ↦ a) '' C) = 1 := by
    apply le_antisymm
    · apply csSup_le (show (massLikelihood (fun _ : Fin n ↦ a) '' C).Nonempty from ⟨_, ⟨d,hC,rfl⟩⟩)
      rintro _ ⟨ν, hν, rfl⟩
      simp only [massLikelihood, Finset.prod_const, Finset.card_univ, Fintype.card_fin]
      exact pow_le_one₀ measureReal_nonneg (by simpa using (measureReal_mono (μ := (ν : Measure A)) (subset_univ {a})))
    · apply le_csSup
      · exact ⟨1, by rintro _ ⟨ν,hν,rfl⟩; simp only [massLikelihood, Finset.prod_const, Finset.card_univ, Fintype.card_fin]; exact pow_le_one₀ measureReal_nonneg (by simpa using (measureReal_mono (μ := (ν : Measure A)) (subset_univ {a})))⟩
      · exact ⟨d,hC,hd1⟩
  simp [hs, hd1]

theorem binomial_zero_atom (m : ℕ) :
    binomial m (0 : I) = Measure.dirac 0 := by
  let μ : ProbabilityMeasure ℕ := ⟨binomial m 0, inferInstance⟩
  exact (atom_mass_one_iff (a := 0) μ).1 (by simp [μ])

/-- Simultaneously, the likelihood maximizer is the atom and the LR deviance
is zero, almost surely at atomic truth. -/
theorem atom_exact_experiment (s : IIDSample P (Measure.dirac a)) {n : ℕ} (hn : 0 < n)
    (C : Set (ProbabilityMeasure A)) (d : ProbabilityMeasure A)
    (hd : (d : Measure A) = Measure.dirac a) (hC : d ∈ C) :
    ∀ᵐ ω ∂P,
      (∀ μ ∈ C, IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) C μ ↔ μ = d) ∧
      2 * Real.log (sSup (massLikelihood (fun i : Fin n ↦ s.obs i ω) '' C) /
        massLikelihood (fun i : Fin n ↦ s.obs i ω) d) = 0 := by
  filter_upwards [atom_sample s] with ω hω
  have he : (fun i : Fin n ↦ s.obs i ω) = fun _ ↦ a := funext fun i ↦ hω i
  rw [he]
  exact ⟨fun μ hμ ↦ atom_unique_max hn C d hd hC μ hμ, atom_lr_zero C d hd hC⟩

/-- The fixed-size binomial closed family as a set of probability laws. -/
noncomputable def closedBinomial (m : ℕ) : Set (ProbabilityMeasure ℕ) :=
  Set.range fun p : I ↦ (⟨binomial m p, inferInstance⟩ : ProbabilityMeasure ℕ)

theorem binomial_atom_exact (m : ℕ) (s : IIDSample P (binomial m 0)) {n : ℕ}
    (hn : 0 < n) :
    ∀ᵐ ω ∂P,
      (∀ i : ℕ, s.obs i ω = 0) ∧
      (∀ μ ∈ closedBinomial m,
        IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closedBinomial m) μ ↔
          (μ : Measure ℕ) = Measure.dirac 0) ∧
      2 * Real.log (sSup (massLikelihood (fun i : Fin n ↦ s.obs i ω) '' closedBinomial m) /
        massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨binomial m 0, inferInstance⟩) = 0 := by
  let d : ProbabilityMeasure ℕ := ⟨binomial m 0, inferInstance⟩
  have hd : (d : Measure ℕ) = Measure.dirac 0 := binomial_zero_atom m
  have hC : d ∈ closedBinomial m := ⟨0,rfl⟩
  let s' : IIDSample P (Measure.dirac (0 : ℕ)) :=
    ⟨s.obs, s.independent, fun i ↦ hd ▸ s.law i⟩
  filter_upwards [atom_sample s', atom_exact_experiment s' hn (closedBinomial m) d hd hC] with ω hω h
  refine ⟨hω, ?_, h.2⟩
  intro μ hμ
  rw [show (fun i : Fin n ↦ s.obs i ω) = (fun i : Fin n ↦ s'.obs i ω) from rfl, h.1 μ hμ, ← hd]
  exact ⟨fun e ↦ congrArg ProbabilityMeasure.toMeasure e, fun e ↦ ProbabilityMeasure.toMeasure_injective e⟩

end Asymptotics.Lattice

end
