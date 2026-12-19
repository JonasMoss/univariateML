module

public import Asymptotics.Families.SkewTSymMeanChart
public import Asymptotics.Families.SkewTSymReport

set_option linter.style.header false

/-! # Affine reduction at arbitrary normal truth

The closure density transforms pointwise even at the two infinite
slants. Since the full and restricted products have the same positive
scale factor, standardization preserves all winners and all ties.

## Deviations

The true scale is strictly positive. Standardized location and scale
errors are given relative to this true scale.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (V)
open Singular.SkewNormal (truth truthAt normalTruthLaw sixthScale)
open SkewTFace (direct reported nullSet likelihood Choice Wins)
open HalfSkewStudentConfine (D density)
open SkewNormalInterior (law)

noncomputable section
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {μ σ : ℝ} {K : Set V} {s : IIDSample P (law (truthAt μ σ))} {m : EstimatorSequence Ω V}

theorem law_truthAt (μ : ℝ) (hσ : 0 < σ) :
    law (truthAt μ σ) = normalTruthLaw μ σ := by
  have hv : (⟨σ ^ 2, sq_nonneg σ⟩ : ℝ≥0) ≠ 0 := by
    intro h
    have hh : σ ^ 2 = 0 := congrArg NNReal.toReal h
    exact (sq_pos_of_pos hσ).ne' hh
  have he (x : ℝ) : Singular.SkewNormal.density x (truthAt μ σ) =
      gaussianPDFReal μ ⟨σ ^ 2, sq_nonneg σ⟩ x := by
    have h := Singular.SkewNormal.density_affine ((x - μ) / σ) μ σ hσ truth
    rw [Singular.SkewNormal.directDensity_truth, mul_div_cancel₀ _ hσ.ne', add_sub_cancel,
      UnivariateML.SkewLSGaussian.φ, div_eq_inv_mul (x - μ) σ,
      gaussianPDFReal_inv_mul hσ.ne',
      abs_of_pos hσ, mul_zero, mul_one, gaussianPDFReal_sub, zero_add,
      mul_div_cancel_left₀ _ hσ.ne'] at h
    simpa [truth, truthAt] using! h
  rw [SkewNormalInterior.law, normalTruthLaw, gaussianReal_of_var_ne_zero _ hv]
  simp_rw [he]
  rfl

def standardSample (hσ : 0 < σ) (s : IIDSample P (law (truthAt μ σ))) :
    IIDSample P (law truth) where
  obs i ω := (s.obs i ω - μ) / σ
  independent := s.independent.comp (fun _ x ↦ (x - μ) / σ) (fun _ ↦ by fun_prop)
  law i := by
    rw [law_truth]
    have ht : HasLaw (s.obs i) (normalTruthLaw μ σ) P := by
      rw [← law_truthAt μ hσ]
      exact s.law i
    have h := gaussianReal_div_const (gaussianReal_sub_const ht μ) σ
    let v : ℝ≥0 := ⟨σ ^ 2, sq_nonneg σ⟩
    have hv : v ≠ 0 := by
      intro he
      have hh : σ ^ 2 = 0 := congrArg NNReal.toReal he
      exact (sq_pos_of_pos hσ).ne' hh
    change HasLaw (fun ω ↦ (s.obs i ω - μ) / σ) (gaussianReal ((μ - μ) / σ) (v / v)) P at h
    rwa [sub_self, zero_div, div_self hv] at h

def standardParam (μ σ : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![(q 0 - μ) / σ, q 1 / σ, q 2, q 3]

def affineParam (μ σ : ℝ) (q : V) : V :=
  WithLp.toLp 2 ![μ + σ * q 0, σ * q 1, q 2, q 3]

theorem standard_affine (μ : ℝ) (hσ : 0 < σ) (q : V) :
    standardParam μ σ (affineParam μ σ q) = q := by
  ext i
  fin_cases i <;> simp [standardParam, affineParam, hσ.ne']

theorem affine_standard (μ : ℝ) (hσ : 0 < σ) (q : V) :
    affineParam μ σ (standardParam μ σ q) = q := by
  ext i
  fin_cases i <;> simp [standardParam, affineParam, mul_div_cancel₀ _ hσ.ne']

theorem standard_mem_iff (μ : ℝ) (hσ : 0 < σ) (hk : K = univ ∨ K = nullSet) (q : V) :
    standardParam μ σ q ∈ D ∩ K ↔ q ∈ D ∩ K := by
  rcases hk with rfl | rfl <;>
    simp [D, standardParam, nullSet, div_pos_iff_of_pos_right hσ]

theorem standard_density (μ : ℝ) (hσ : 0 < σ) (x : ℝ) {q : V} (hq : q ∈ D) :
    density ((x - μ) / σ) (standardParam μ σ q) = σ * density x q := by
  have hz : ((x - μ) / σ - (q 0 - μ) / σ) / (q 1 / σ) = (x - q 0) / q 1 := by
    field_simp [hq.1.ne']
    ring
  simp [density, standardParam, hz]
  field_simp [hq.1.ne']

theorem standard_likelihood (hσ : 0 < σ) (s : IIDSample P (law (truthAt μ σ)))
    (n : ℕ) (ω : Ω) {q : V} (hq : q ∈ D) :
    likelihood (standardSample hσ s) n ω (standardParam μ σ q) =
      σ ^ n * likelihood s n ω q := by
  unfold likelihood
  simp only [standardSample, standard_density μ hσ _ hq, Finset.prod_mul_distrib,
    Finset.prod_const, Finset.card_range]

theorem standard_wins_iff (hσ : 0 < σ) (hk : K = univ ∨ K = nullSet)
    (n : ℕ) (ω : Ω) (q : V) :
    Wins K (standardSample hσ s) n ω (standardParam μ σ q) ↔ Wins K s n ω q := by
  have hm := standard_mem_iff μ hσ hk
  constructor
  · intro h
    have hq := (hm q).mp h.1
    refine ⟨hq, isMaxOn_iff.mpr ?_⟩
    intro r hr
    have hh := h.2 ((hm r).mpr hr)
    change likelihood _ _ _ _ ≤ likelihood _ _ _ _ at hh
    rw [standard_likelihood hσ s n ω hr.1, standard_likelihood hσ s n ω hq.1] at hh
    exact le_of_mul_le_mul_left hh (pow_pos hσ n)
  intro h
  refine ⟨(hm q).mpr h.1, isMaxOn_iff.mpr ?_⟩
  intro r hr
  have ha : affineParam μ σ r ∈ D ∩ K := (hm _).mp (by rwa [standard_affine μ hσ])
  have hh := mul_le_mul_of_nonneg_left (show likelihood s n ω (affineParam μ σ r) ≤
    likelihood s n ω q from h.2 ha) (pow_pos hσ n).le
  rwa [← standard_likelihood hσ s n ω ha.1, ← standard_likelihood hσ s n ω h.1.1,
    standard_affine μ hσ] at hh

def standardFit (μ σ : ℝ) (m : EstimatorSequence Ω V) : EstimatorSequence Ω V where
  estimate n ω := standardParam μ σ (m.estimate n ω)
  measurable_estimate n :=
    (show Continuous (standardParam μ σ) by unfold standardParam; fun_prop).measurable.comp
      (m.measurable_estimate n)

theorem standard_choice (hσ : 0 < σ) (hk : K = univ ∨ K = nullSet) (hm : Choice K s m) :
    Choice K (standardSample hσ s) (standardFit μ σ m) :=
  hm.mono fun i hi ↦ (standard_wins_iff hσ hk i.1 i.2 _).mpr hi

theorem standard_last (μ σ : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :
    (standardFit μ σ m).estimate n ω 3 = m.estimate n ω 3 := rfl

theorem mixed_standard (μ σ : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :
    mixed (standardFit μ σ m) n ω =
      let q := (reported m).estimate n ω
      WithLp.toLp 2 ![sixthScale n * ((q 0 - μ) / σ), (n : ℝ) ^ (1 / 3 : ℝ) * (q 1 / σ - 1),
        sixthScale n * q 2, sqrt n * q 3] := rfl

end
end Asymptotics.SkewTSym
end
