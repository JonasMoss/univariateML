module

public import Asymptotics.Families.HalfTMinFinite
public import Asymptotics.Inference.Observed
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Uniform nuisance Hessian at finite half-t truth

The Student likelihood on the interior of the support has the same local
derivative bounds after folding. The nuisance block of the mean Hessian
is unchanged by folding, since the entries are even about the true
endpoint. One high-probability event controls the whole block, including
at the Cauchy boundary.

## Deviations

The local derivatives refer to the ambient Student kernel. The moving
support restriction and the global location of the fit are separate.
The location row and column need not have their full-Student means.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfTMin
open StudentCommon Threshold Matrix
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

variable {μ σ ν : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private noncomputable def entry (i j : Fin 3) : (V →L[ℝ] V) →L[ℝ] ℝ :=
  (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).comp
    (ContinuousLinearMap.apply ℝ V (EuclideanSpace.single j 1))

private theorem entry_op (A : Matrix (Fin 3) (Fin 3) ℝ) (i j : Fin 3) :
    entry i j (op A) = A i j := by
  let v : V := EuclideanSpace.single j 1
  change op A v i = A i j
  rw [show op A v i = (A *ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec, dotProduct, v]

private theorem entry_hessian (i j : Fin 3) (x : ℝ) (p : V) :
    entry i j (hessian x p) = hessEntry x p i j :=
  entry_op _ _ _

private theorem entry_norm (i j : Fin 3) (A : V →L[ℝ] V) : |entry i j A| ≤ ‖A‖ := by
  let v : V := EuclideanSpace.single j 1
  have hv : ‖v‖ = 1 := by simp [v]
  rw [← Real.norm_eq_abs]
  exact (PiLp.norm_apply_le (A v) i).trans (by simpa [hv] using A.le_opNorm v)

theorem nuisance_hessian_even (μ σ ν x : ℝ) (i j : Fin 2) :
    hessEntry (2 * μ - x) (finitePoint μ σ ν) i.succ j.succ =
      hessEntry x (finitePoint μ σ ν) i.succ j.succ := by
  have hr : residual (2 * μ - x) (finitePoint μ σ ν) = -residual x (finitePoint μ σ ν) := by
    unfold StudentCommon.residual
    rw [show finitePoint μ σ ν 0 = μ from rfl]
    ring
  have hd : denominator (2 * μ - x) (finitePoint μ σ ν) =
      denominator x (finitePoint μ σ ν) := by simp [denominator,hr]
  have hpow (z : ℝ) : (-z)^4 = z^4 := by ring
  fin_cases i <;> fin_cases j <;> simp [hessEntry, hr, hd, hpow]

/-- Fold the expected Hessian in exactly the symmetric nuisance directions. -/
theorem finite_mean_hessian (hσ : 0 < σ) (hν : 0 < ν) (μ : ℝ) (i j : Fin 2) :
    (∫ x, hessEntry x (finitePoint μ σ ν) i.succ j.succ ∂jumpLaw μ (htDensity μ σ ν)) =
      -finiteInfo μ σ ν i j := by
  let p := finitePoint μ σ ν
  have hp : p ∈ StudentSmallDf.posDomain := inv_pos.mpr hν
  let L := entry i.succ j.succ
  have hi := StudentSmallDf.hessian_integrable hp
  have hL : Integrable (fun x ↦ hessEntry x p i.succ j.succ) (law p) := by
    simpa only [Function.comp_def, L, entry_hessian] using L.integrable_comp hi
  rw [finite_even_integral hσ hν hL (fun x ↦ nuisance_hessian_even μ σ ν x i j)]
  have hmean := L.integral_comp_comm hi
  rw [StudentSmallDf.mean_hessian hp, map_neg] at hmean
  simp only [L, entry_hessian, entry_op] at hmean
  exact hmean

/-- The same neighborhood and derivative envelope work under the folded
law because the change of measure preserves integrability. -/
theorem finite_local_likelihood (hσ : 0 < σ) (hν : 0 < ν) (μ : ℝ) :
    Nonempty (LocalLikelihood (ν := jumpLaw μ (htDensity μ σ ν))
      (StudentSmallDf.parameter (finitePoint μ σ ν) (inv_pos.mpr hν))
      Face.StudentT.logDensity gradient hessian) := by
  obtain ⟨L⟩ := StudentSmallDf.localLikelihood
    (p := finitePoint μ σ ν) (inv_pos.mpr hν)
  exact ⟨{ L with integrable_envelope := finite_integrable hσ hν L.integrable_envelope }⟩

private theorem hessian_half_integrable (hσ : 0 < σ) (hν : 0 < ν) (μ : ℝ) :
    Integrable (fun x ↦ hessian x (finitePoint μ σ ν)) (jumpLaw μ (htDensity μ σ ν)) := by
  obtain ⟨L⟩ := finite_local_likelihood hσ hν μ
  have hp := Metric.mem_closedBall_self (x := finitePoint μ σ ν) L.radius_pos.le
  exact L.integrable_envelope.mono' (L.measurable_hessian _ hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ L.bound x _ hp)

/-- One event controls every entry of the nuisance block, uniformly
over a fixed ball whose radius depends on the requested precision. -/
theorem finite_hessian_block (hσ : 0 < σ) (hν : 0 < ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) {δ : ℝ} (hδ : 0 < δ) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ p : V, ‖p - finitePoint μ σ ν‖ ≤ r → ∀ i j : Fin 2,
        |empiricalMean s (fun x ↦ hessEntry x p i.succ j.succ) n ω +
          finiteInfo μ σ ν i j| ≤ δ := by
  let p₀ := finitePoint μ σ ν
  let J := -(∫ x, hessian x p₀ ∂jumpLaw μ (htDensity μ σ ν))
  obtain ⟨L⟩ := finite_local_likelihood hσ hν μ
  obtain ⟨r,hr,_,hu⟩ := L.uniform_hessian_near_truth s J (by unfold J; rw [neg_neg]; rfl) hδ
  let B (n : ℕ) (ω : Ω) (p : V) := empiricalMean s (fun x ↦ hessian x p) n ω + J
  let G (n : ℕ) := {ω | ∃ p ∈ Metric.closedBall p₀ r, δ ≤ ‖B n ω p‖}ᶜ
  refine ⟨r,hr,G,by simp only [G,compl_compl]; exact hu,?_⟩
  intro n ω hω p hp i j
  have hb : ‖B n ω p‖ ≤ δ := le_of_not_ge fun h ↦
    hω ⟨p, Metric.mem_closedBall.mpr (by rwa [dist_eq_norm]), h⟩
  have he := (entry_norm i.succ j.succ (B n ω p)).trans hb
  have hj : entry i.succ j.succ J = finiteInfo μ σ ν i j := by
    unfold J
    rw [map_neg, ← (entry i.succ j.succ).integral_comp_comm
      (hessian_half_integrable hσ hν μ)]
    simp only [entry_hessian, finite_mean_hessian hσ hν, neg_neg]
  simp only [B, map_add, hj, empiricalMean, map_smul, map_sum, entry_hessian] at he
  exact he

theorem finite_hessian_event (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (i : Fin 2)
    {δ : ℝ} (hδ : 0 < δ) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ p : V, ‖p - finitePoint μ σ ν‖ ≤ r → ∀ j : Fin 2,
        |empiricalMean s (fun x ↦ hessEntry x p i.succ j.succ) n ω +
          finiteInfo μ σ ν i j| ≤ δ := by
  obtain ⟨r,hr,G,hG,h⟩ := finite_hessian_block hσ (zero_lt_one.trans_le hν) s hδ
  exact ⟨r,hr,G,hG,fun n ω hω p hp ↦ h n ω hω p hp i⟩

end Asymptotics.HalfTMin
