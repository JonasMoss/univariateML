module

public import Asymptotics.Families.GenBetaGammaMean
public import Asymptotics.Families.GenBetaGammaEmpirical
public import Asymptotics.Families.FacePeelingJoint
public import Asymptotics.Families.NonsmoothFaceLimit

set_option linter.style.header false

/-! # Uniform expansion on the squared-power half-space

The sample mean of the score supplies the only first-order random
term. The error is small relative to squared distance even at scales
smaller than the parametric scale.

## Deviations

Upper shape different from one. The same neighborhood works for all
restrictions of the chart.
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

omit [IsProbabilityMeasure P] in
theorem average_identity (hq : 0 < q) (hr : 0 < r) (s : IIDSample P μ)
    {n : ℕ} (hn : 0 < n) (ω : Ω) (hu : h ∈ space) (hh : ‖h‖ ≤ 1) :
    sampleLogLikelihood s L n ω h / n =
      ⟪empiricalMean s S n ω,h⟫ +
      (empiricalMean s (fun y ↦ rem q y h) n ω - ∫ y, rem q y h ∂μ) - partition q r h := by
  have hn' : (n : ℝ) ≠ 0 := by positivity
  simp only [sampleLogLikelihood, ell, centered_eq hq hr hu hh, empiricalMean,
    Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range,
    nsmul_eq_mul, real_inner_smul_left, sum_inner, smul_eq_mul]
  field_simp

theorem expansion (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) (s : IIDSample P μ)
    (ε : ℝ) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ h ∈ space, ‖h‖ ≤ δ →
      |sampleLogLikelihood s L i.1 i.2 h / i.1 +
        criterion J (empiricalMean s S i.1 i.2) h| ≤ ε * ‖h‖ ^ 2 := by
  obtain ⟨a, ha, hs⟩ := stochastic hq hr s _ (half_pos he)
  obtain ⟨b, hb, hp⟩ := partition_expansion hq hr h₁ _ (half_pos he)
  refine ⟨min 1 (min a (b / 2)), by positivity, ?_⟩
  filter_upwards [hs, highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn h hu hh
  simp only [le_min_iff] at hh
  rw [average_identity hq hr s hn i.2 hu hh.1, criterion]
  have h₂ := hp h hu (hh.2.2.trans_lt (half_lt_self hb))
  rw [abs_le] at h₂
  have h₃ := abs_le.mp (hi h hu hh.2.1)
  rw [abs_le]
  constructor <;> linarith

omit [IsProbabilityMeasure P] in
theorem rescale (hq : 0 < q) (hr : 0 < r) (s : IIDSample P μ)
    {n : ℕ} (hn : 0 < n) (ω : Ω) (v : V) :
    let z := localMap 0 n v
    contrast s L 0 n ω v - criterion J (normalizedScore s S n ω) v =
      -(n : ℝ) * (sampleLogLikelihood s L n ω z / n + criterion J (empiricalMean s S n ω) z) := by
  dsimp only
  have hn' : (0:ℝ) < n := by positivity
  have hs := sqrt_pos.mpr hn'
  have hv : sampleLogLikelihood s L n ω 0 = 0 := by
    simp [sampleLogLikelihood, ell_zero hq hr]
  rw [contrast, hv]
  simp only [criterion, normalizedScore, empiricalMean, localMap_apply, zero_add, scale_eq hn,
    map_smul, real_inner_smul_left, real_inner_smul_right]
  field_simp
  ring_nf
  simp only [sq_sqrt hn'.le]
  ring

theorem peeling (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) (s : IIDSample P μ)
    {D : Set V} (hd : D ⊆ space) :
    RelativePeeling P (localDomain D 0) (contrast s L 0) J (normalizedScore s S) := by
  intro ε he η hη
  obtain ⟨δ, hδ, ha⟩ := expansion hq hr h₁ s ε he
  refine ⟨δ, hδ, ?_⟩
  filter_upwards [(highProbability_iff.mp ha).eventually (gt_mem_nhds hη),
    eventually_gt_atTop (0 : ℕ)] with n hn hn'
  refine lt_of_le_of_lt (measure_mono ?_) hn
  rintro ω ⟨v, hv, hvd, hbad⟩ hw
  have hs := scale_pos n
  have hvn : ‖localMap 0 n v‖ = ‖v‖ / scale n := by
    rw [localMap_apply, zero_add, norm_smul, Real.norm_of_nonneg (by positivity), div_eq_inv_mul]
  have hi := hw (localMap 0 n v) (hd hv) (by rw [hvn, div_le_iff₀ hs, mul_comm]; exact hvd)
  rw [rescale hq hr s hn' ω v, abs_mul, abs_neg, abs_of_nonneg (Nat.cast_nonneg _)] at hbad
  have h := hbad.trans_le (mul_le_mul_of_nonneg_left hi (Nat.cast_nonneg _))
  rw [hvn, div_pow, scale_eq hn', sq_sqrt (by positivity)] at h
  have hn0 : (0:ℝ) < n := by positivity
  field_simp at h
  linarith

end
end Asymptotics.GenBetaGamma
end
