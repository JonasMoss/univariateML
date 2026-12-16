module

public import Asymptotics.Reparam.Delta
public import Asymptotics.Families.FrechetFixedLaw

set_option linter.style.header false

/-!
# GEV location and scale with an arbitrary positive held shape

At fixed Fréchet shape k the reporting map on the two free coordinates
is linear. Its inverse carries every permitted GEV trial, including
support violations, to the Fréchet plane. This transports exact
maximization, uniqueness and the efficient Gaussian law together.

## Deviations

The sample law is expressed in Fréchet parameters. The GEV density
uses the reflected data convention of the endpoint library. Shape
is held at its true value and both remaining coordinates are free.
Maximization and uniqueness hold with probability tending to one
under each fixed truth.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped ENNReal Matrix

namespace Asymptotics.Frechet

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

section Transfer

variable {d : ℕ} {ν : Measure ℝ}

local notation "U" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Invertible linear reporting preserves the full extended-criterion result. -/
theorem ExtendedRegular.linear {s : IIDSample P ν} {L K : ℝ → U → EReal}
    {D B : Set U} {t : U} {I A : Matrix (Fin d) (Fin d) ℝ}
    (h : ExtendedRegular s L D t I) (hA : IsUnit A)
    (hd : ∀ x, x ∈ D ↔ op A x ∈ B)
    (he : ∀ y, ∀ x ∈ D, L y x = K y (op A x)) :
    ExtendedRegular s K B (op A t) (Reparam.targetInformation A I) := by
  let f := op A
  let g := op A⁻¹
  have fg (x : U) : f (g x) = x := by
    unfold f g
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv A ((Matrix.isUnit_iff_isUnit_det _).mp hA), map_one]
    rfl
  have gf (x : U) : g (f x) = x := by
    unfold f g
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.nonsing_inv_mul A ((Matrix.isUnit_iff_isUnit_det _).mp hA), map_one]
    rfl
  let ok (J : ℝ → U → EReal) (S : Set U) (n : ℕ) (w : Ω) (a : U) :=
    a ∈ S ∧ IsMaxOn (fun x ↦ ∑ i ∈ Finset.range n, J (s.obs i w) x) S a
  have hf (n : ℕ) (w : Ω) (a : U) : ok L D n w a ↔ ok K B n w (f a) := by
    have H (x : U) (hx : x ∈ D) :
        (∑ i ∈ Finset.range n, L (s.obs i w) x) =
          ∑ i ∈ Finset.range n, K (s.obs i w) (f x) :=
      Finset.sum_congr rfl fun i _ ↦ he _ x hx
    constructor
    · rintro ⟨ha, hm⟩
      refine ⟨(hd _).mp ha, ?_⟩
      intro y hy
      have hg : g y ∈ D := (hd _).mpr (show f (g y) ∈ B by rw [fg]; exact hy)
      have hle := hm hg
      simp only [Set.mem_ofPred_eq] at hle ⊢
      rwa [H _ ha, H _ hg, fg] at hle
    · rintro ⟨ha, hm⟩
      have hx := (hd _).mpr ha
      refine ⟨hx, ?_⟩
      intro y hy
      simp only [Set.mem_ofPred_eq]
      rw [H _ hx, H _ hy]
      exact hm ((hd _).mp hy)
  have hg (n : ℕ) (w : Ω) (b : U) : ok L D n w (g b) ↔ ok K B n w b := by
    rw [hf, fg]
  obtain ⟨⟨m, hm⟩, hu, hlim⟩ := h
  refine ⟨⟨⟨fun n ↦ f ∘ m.estimate n, fun n ↦ f.continuous.measurable.comp
    (m.measurable_estimate n)⟩, ?_⟩, ?_, ?_⟩
  · apply hm.congr
    intro n
    exact congrArg P (Set.ext fun w ↦ not_congr (hf n w (m.estimate n w)))
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw
    rintro ⟨a, ha, huniq⟩
    apply hw
    refine ⟨f a, (hf n w a).mp ha, ?_⟩
    intro b hb
    rw [← huniq (g b) ((hg _ _ b).mpr hb), fg]
  · intro r hr
    let u : EstimatorSequence Ω U := ⟨fun n ↦ g ∘ r.estimate n,
      fun n ↦ g.continuous.measurable.comp (r.measurable_estimate n)⟩
    have hfit : ExtendedMaximizes s L D u := by
      apply hr.congr
      intro n
      exact congrArg P (Set.ext fun w ↦ not_congr (hg n w (r.estimate n w)).symm)
    have hl := Reparam.efficient_map (m := u) f.hasFDerivAt f.continuous.measurable
      hA (hlim u hfit).2
    have hr' : (fun n ↦ f ∘ u.estimate n) = r.estimate := by
      funext n w
      exact fg _
    rw [hr'] at hl
    exact ⟨consistent_of_rootN_limit (m := r) hl.2, hl⟩

end Transfer

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "U" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Report Fréchet location and scale as GEV location and scale. -/
noncomputable def fixedGEVMatrix (k : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![1, 1; 0, k⁻¹]

theorem fixedGEVMatrix_unit {k : ℝ} (hk : 0 < k) : IsUnit (fixedGEVMatrix k) := by
  rw [Matrix.isUnit_iff_isUnit_det, fixedGEVMatrix, Matrix.det_fin_two, isUnit_iff_ne_zero]
  simp [hk.ne']

theorem fixedGEVMatrix_apply (k : ℝ) (a : U) :
    op (fixedGEVMatrix k) a = !₂[a 0 + a 1, a 1 / k] := by
  ext i
  rw [show (op (fixedGEVMatrix k) a) i = (fixedGEVMatrix k *ᵥ a.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  fin_cases i <;>
    simp [fixedGEVMatrix, Matrix.mulVec, dotProduct, Fin.sum_univ_two, div_eq_mul_inv, mul_comm]

/-- The actual GEV criterion with only the shape held. -/
noncomputable def fixedGEVLog (ξ x : ℝ) (a : U) : EReal :=
  Endpoint.GEV.logDensity (-x) (a 0, a 1, ξ)

/-- The fixed-positive-shape GEV law in the source Fréchet parameterization. -/
theorem gev_fixed_positive_law {p : V} (hp : p ∈ vectorAmbient)
    (s : IIDSample P (law (physicalV p))) :
    ExtendedRegular s (fixedGEVLog (p 0)⁻¹) {a : U | 0 < a 1}
      !₂[p 1 + p 2, p 2 / p 0] (Reparam.targetInformation (fixedGEVMatrix (p 0))
        ((information (p 0) (p 2)).submatrix freeLocationScale freeLocationScale)) := by
  let e := freeLocationScale
  let t := Held.freeTruth e p
  let f := Held.chart (Held.includeCoordinates e) p t
  have h : ExtendedRegular s (fun x a ↦ VLogE x (f a)) (f ⁻¹' vectorAmbient) t
      ((information (p 0) (p 2)).submatrix e e) := fixed_joint_law hp s
  have ht : op (fixedGEVMatrix (p 0)) t = !₂[p 1 + p 2, p 2 / p 0] := by
    rw [fixedGEVMatrix_apply]
    rfl
  have hk (a : U) : f a 0 = p 0 := Held.chart_held freeLocationScale p a (by decide)
  have hl (a : U) : f a 1 = a 0 := Held.chart_free freeLocationScale p a 0
  have hs (a : U) : f a 2 = a 1 := Held.chart_free freeLocationScale p a 1
  rw [← ht]
  apply h.linear (fixedGEVMatrix_unit hp.1)
  · intro a
    rw [fixedGEVMatrix_apply]
    change 0 < f a 0 ∧ 0 < f a 2 ↔ 0 < a 1 / p 0
    rw [hk, hs, and_iff_right hp.1, lt_div_iff₀ hp.1, zero_mul]
  · intro y a ha
    rw [VLogE, extended_logDensity_eq_gev_positive (p := physicalV (f a)) ha y,
      fixedGEVMatrix_apply]
    simp only [fixedGEVLog, toGEV, physicalV, hk, hl, hs]
    rfl

/-- For every held ξ > 0, including ξ > 1, maximize over the entire GEV
location and positive scale plane. The sample has Fréchet shape 1/ξ,
threshold m − σ/ξ and scale σ/ξ. The information is given in GEV coordinates. -/
theorem gev_fixed_shape_law {ξ σ : ℝ} (hξ : 0 < ξ) (m : ℝ) (hσ : 0 < σ)
    (s : IIDSample P (law (ξ⁻¹, m - σ / ξ, σ / ξ))) :
    ExtendedRegular s (fixedGEVLog ξ) {a : U | 0 < a 1} !₂[m, σ]
      (Reparam.targetInformation (fixedGEVMatrix ξ⁻¹)
        ((information ξ⁻¹ (σ / ξ)).submatrix freeLocationScale freeLocationScale)) := by
  let p : V := !₂[ξ⁻¹, m - σ / ξ, σ / ξ]
  have hp : p ∈ vectorAmbient := ⟨inv_pos.mpr hξ, div_pos hσ hξ⟩
  have h := gev_fixed_positive_law hp s
  have hξ' : (p 0)⁻¹ = ξ := inv_inv _
  have hm : p 1 + p 2 = m := sub_add_cancel _ _
  have hs : p 2 / p 0 = σ := by
    change σ / ξ / ξ⁻¹ = σ
    rw [div_inv_eq_mul, div_mul_cancel₀ _ hξ.ne']
  rw [hξ', hm, hs] at h
  exact h

end Asymptotics.Frechet
