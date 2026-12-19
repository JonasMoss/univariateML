module

public import Asymptotics.Families.GenBetaGammaGlobal
public import Asymptotics.Families.SkewTSymSelectionStep

set_option linter.style.header false

/-! # Exact selection along the squared-power coordinate

Each mask allows a pure power step. It differs from an efficient
step by a vector tangent to the gamma submodel. This permits using
the oblique chord criterion even with the upper shape held.

## Deviations

This module takes the scalar Gaussian limit and a chord bound as input.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open GenBetaGammaScore (V raw score information)
open GenBetaGammaFaceChart (correction)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

open GenBetaGammaScore (scoreMoments)
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) (information q r)

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "L" => ell q r
local notation "S" => score q r

local notation "Q" => multivariateGaussian 0 (information q r)
variable {s : IIDSample P (gammaMeasure q r)} {m a : EstimatorSequence Ω V} {held restricted : Bool}

local notation "F" => trialLog q r

open Face.ExactSelection
local notation "e₂" => EuclideanSpace.basisFun (Fin 3) ℝ 2
variable {w : V}

private theorem room {R : ℝ} (hR : 0 < R) (w : V) :
    ∃ d > (0:ℝ), ∀ x : V, dist x 0 < d → ∀ t : ℝ, |t| ≤ d →
      x + t • w ∈ Metric.closedBall (0 : V) R := by
  let d := R / (1 + ‖w‖)
  have hd : 0 < d := by unfold d; positivity
  refine ⟨d, hd, fun x hx t ht ↦ ?_⟩
  rw [dist_zero_right] at hx
  rw [Metric.mem_closedBall, dist_zero_right]
  apply (norm_add_le _ _).trans
  rw [norm_smul, Real.norm_eq_abs]
  refine (add_le_add hx.le (mul_le_mul_of_nonneg_right ht (norm_nonneg _))).trans ?_
  exact le_of_eq (by unfold d; field_simp)

theorem step_geometry {R ρ : ℝ} (hR : 0 < R) (hp : 0 < ρ)
    (hw : w 2 = 1) (hh : held = true → w 1 = 0) (hj : 0 < ⟪J w, w⟫)
    (ho : ∀ x : V, (held = true → x 1 = 0) → ⟪J w, x⟫ = ⟪J w, w⟫ * x 2) :
    ∃ d ∈ Ioc (0 : ℝ) ρ, Steps (window held false R) 0 (J w) e₂ d ∧
      ∀ x ∈ window held false R, dist x 0 < d → ∀ t ∈ Ioc (0:ℝ) d,
        x + t • w ∈ window held false R ∧ x + t • (e₂ - w) ∈ window held false R := by
  obtain ⟨a, ha, hA⟩ := room hR e₂
  obtain ⟨b, hb, hB⟩ := room hR w
  obtain ⟨c, hc, hC⟩ := room hR (e₂ - w)
  let d := min ρ (min a (min b c))
  have hd : 0 < d := by unfold d; positivity
  have da : d ≤ a := (min_le_right _ _).trans (min_le_left _ _)
  have db : d ≤ b := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have dc : d ≤ c := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))
  refine ⟨d, ⟨hd, min_le_left _ _⟩, ?_, ?_⟩
  · intro x hx hxd
    rw [sub_zero, ho x hx.2.2.1]
    refine ⟨mul_nonneg hj.le hx.2.1, fun t ht ↦ ⟨?_, ?_⟩⟩
    · refine ⟨hA x (hxd.trans_le da) t (by rw [abs_of_pos ht.1]; exact ht.2.trans da),
        ?_, fun h ↦ ?_, fun h ↦ by cases h⟩
      · simpa using add_nonneg hx.2.1 ht.1.le
      simp [hx.2.2.1 h]
    intro hpos
    have h₂ := pos_of_mul_pos_right hpos hj.le
    let u := min t (x 2)
    have hu : 0 < u := lt_min ht.1 h₂
    refine ⟨u, ⟨hu, min_le_left _ _⟩, ?_, ?_, fun h ↦ ?_, fun h ↦ by cases h⟩
    · rw [sub_eq_add_neg, ← neg_smul]
      exact hA x (hxd.trans_le da) (-u) (by
        rw [abs_neg, abs_of_pos hu]
        exact (min_le_left _ _).trans (ht.2.trans da))
    · simpa using sub_nonneg.mpr (show u ≤ x 2 from min_le_right _ _)
    simp [hx.2.2.1 h]
  intro x hx hxd t ht
  constructor
  · refine ⟨hB x (hxd.trans_le db) t (by rw [abs_of_pos ht.1]; exact ht.2.trans db),
      ?_, fun h ↦ ?_, fun h ↦ by cases h⟩
    · simpa [hw] using add_nonneg hx.2.1 ht.1.le
    simp [hx.2.2.1 h, hh h]
  refine ⟨hC x (hxd.trans_le dc) t (by rw [abs_of_pos ht.1]; exact ht.2.trans dc),
    ?_, fun h ↦ ?_, fun h ↦ by cases h⟩
  · simpa [hw] using hx.2.1
  simp [hx.2.2.1 h, hh h]


theorem selection_of_chord (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (hw : w 2 = 1) (hh : held = true → w 1 = 0) (hj : 0 < ⟪J w, w⟫)
    (ho : ∀ x : V, (held = true → x 1 = 0) → ⟪J w, x⟫ = ⟪J w, w⟫ * x 2)
    {ρ : ℝ} (hp : 0 < ρ) {B : ℝ → ℝ} (hmB : Measurable B) (hiB : Integrable B μ)
    (hc : Chord L space 0 e₂ e₂ ρ B)
    {v : ℝ≥0} (hv : v ≠ 0)
    (hs : TendstoInDistribution (fun n ω ↦ ⟪normalizedScore s S n ω, w⟫)
      atTop id (fun _ ↦ P) (gaussianReal 0 v))
    (hm : MaximizesInProbability s F (domain q r held false) m) :
    ∀ᶠ i in highProbability P, m.estimate i.1 i.2 2 = 0 ↔
      ⟪normalizedScore s S i.1 i.2, w⟫ ≤ 0 := by
  obtain ⟨R, hR, ht⟩ := small_ball hq hr
  let D := window held false R
  have hfit : MaximizesInProbability s L D m :=
    (window_iff hq hr h₁ hR (window_valid ht le_rfl)).mpr hm
  have hcons := consistent hq hr h₁ hm
  obtain ⟨d, hd, hstep, hside⟩ := step_geometry hR hp hw hh hj ho
  have orth : ⟪J w,e₂ - w⟫ = 0 := by
    rw [ho _ (fun he ↦ by simp [hh he])]
    simp [hw]
  have idw : w + (e₂ - w) = e₂ := by abel
  have ch : Chord L D 0 (J w) e₂ d B := by
    intro x hx hn hu a ha b hb hp' hn'
    rw [sub_zero, ho x hx.2.2.1] at hu
    apply hc x hx.2.1 (hn.trans_le hd.2) _ a ⟨ha.1, ha.2.trans hd.2⟩ b hb hp'.2.1 hn'.2.1
    rw [sub_zero, EuclideanSpace.basisFun_inner]
    exact pos_of_mul_pos_right hu hj.le
  let _ := nullSingletonClass_gaussianReal («μ» := 0) hv
  let H := Chaining.faceInformation (scoreMoments hq hr h₁).posDef
  have he := peeling hq hr h₁ s (window_space held false R)
  have hb := bounded_of_peeling (window_zero hR) H
    (boundedInProbability_of_limit ((scoreMoments hq hr h₁).clt s)) he m hfit hcons
  have hh' := oblique_chord_bridge H rfl hj (uniform_of_peeling he) hb hfit hcons hs
    (measure_singleton _) hd.1 (by rw [idw]; exact hstep) orth hside hmB hiB
    (by rw [idw]; exact ch)
  have hf : ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ D ∧
      IsMaxOn (sampleLogLikelihood s L i.1 i.2) D (m.estimate i.1 i.2) := hfit
  filter_upwards [hf, hh'] with i hi hi'
  simpa only [sub_zero, ho _ hi.1.2.2.1, mul_eq_zero, hj.ne', false_or] using hi'
end
end Asymptotics.GenBetaGamma
end
