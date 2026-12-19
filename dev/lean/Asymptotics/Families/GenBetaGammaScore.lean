module

public import Asymptotics.Basic.ScoreNorm
public import Asymptotics.Families.Gamma
import all Asymptotics.Families.Gamma
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Information at the generalized beta gamma face

For log-distance observations with a gamma law, the three coordinates
are adjusted rate, upper shape and squared power. The raw statistics
are linearly independent modulo constants, as seen at four geometric
points. A held upper shape restricts the directions to the plane with
zero second coordinate.

## Deviations

The shape and rate are positive. Full rank additionally requires upper
shape different from one. The score is centered by integration.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Set Topology
open scoped ENNReal
namespace Asymptotics.GenBetaGammaScore
noncomputable section

abbrev V := EuclideanSpace ℝ (Fin 3)

def raw (q y : ℝ) : V := WithLp.toLp 2 ![-y, Real.log y, (q - 1) / 24 * y ^ 2]

def score (q r y : ℝ) : V := raw q y - ∫ x, raw q x ∂gammaMeasure q r

def information (q r : ℝ) := scoreCovariance (gammaMeasure q r) (score q r)

variable {q r : ℝ}

theorem statistic_exp (hq : 0 < q) (hr : 0 < r) (h : ℝ × ℝ) :
    0 ∈ interior (integrableExpSet (Gamma.directionStatistic h) (gammaMeasure q r)) := by
  have hp : (q, r) ∈ UnivariateML.Gamma.domain := ⟨hq, hr⟩
  have hd : IsOpen UnivariateML.Gamma.domain := isOpen_Ioi.prod isOpen_Ioi
  have hc : Continuous (fun t : ℝ ↦ (q, r) + t • h) := by fun_prop
  have he : ∀ᶠ t : ℝ in 𝓝 0, (q, r) + t • h ∈ UnivariateML.Gamma.domain :=
    (hd.preimage hc).mem_nhds (by simpa using hp)
  exact mem_interior_iff_mem_nhds.mpr (he.mono fun t ht ↦ (Gamma.gamma_exponential_tilt hp ht).1)

theorem integrable_pow (hq : 0 < q) (hr : 0 < r) (k : ℕ) :
    Integrable (fun y ↦ y ^ k) (gammaMeasure q r) := by
  simpa [Gamma.directionStatistic] using
    integrable_pow_of_mem_interior_integrableExpSet (statistic_exp hq hr (0, -1)) k

theorem integrable_abs_log_pow (hq : 0 < q) (hr : 0 < r) (k : ℕ) :
    Integrable (fun y ↦ |Real.log y| ^ k) (gammaMeasure q r) := by
  simpa [Gamma.directionStatistic] using
    integrable_pow_abs_of_mem_interior_integrableExpSet (statistic_exp hq hr (1, 0)) k

theorem raw_measurable (q : ℝ) : Measurable (raw q) := by
  apply (EuclideanSpace.equiv (𝕜 := ℝ) (ι := Fin 3)).symm.continuous.measurable.comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact measurable_id.neg
  · exact Real.measurable_log
  · exact measurable_const.mul (measurable_id.pow_const 2)

theorem raw_memLp (hq : 0 < q) (hr : 0 < r) : MemLp (raw q) 2 (gammaMeasure q r) := by
  apply memLp_piLp_iff.mpr
  intro i
  fin_cases i
  · exact ((memLp_two_iff_integrable_sq measurable_id.aestronglyMeasurable).mpr
      (integrable_pow hq hr 2)).neg
  · exact (memLp_two_iff_integrable_sq Real.measurable_log.aestronglyMeasurable).mpr
      (by simpa only [sq_abs] using integrable_abs_log_pow hq hr 2)
  · have h : MemLp (fun y : ℝ ↦ y ^ 2) 2 (gammaMeasure q r) := by
      apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
      simp only [← pow_mul]
      exact integrable_pow hq hr 4
    exact h.const_mul ((q - 1) / 24)

theorem score_memLp (hq : 0 < q) (hr : 0 < r) : MemLp (score q r) 2 (gammaMeasure q r) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  exact (raw_memLp hq hr).sub (memLp_const _)

theorem integral_score (hq : 0 < q) (hr : 0 < r) :
    (∫ y, score q r y ∂gammaMeasure q r) = 0 := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  simp only [score, integral_sub ((raw_memLp hq hr).integrable (by norm_num))
    (integrable_const _), integral_const, probReal_univ, one_smul, sub_self]

theorem gamma_eq_of_ae (hq : 0 < q) (hr : 0 < r) {f : ℝ → ℝ} {c : ℝ}
    (hc : ContinuousOn f (Ioi 0)) (he : ∀ᵐ y ∂gammaMeasure q r, f y = c) :
    ∀ y, 0 < y → f y = c := by
  have hp : Measurable (gammaPDF q r) := (measurable_gammaPDFReal _ _).ennreal_ofReal
  have hae : ∀ᵐ y : ℝ ∂volume, 0 < y → f y = c :=
    ((ae_withDensity_iff hp).mp he).mono fun y hy hpos ↦ hy
      (ENNReal.ofReal_pos.mpr (gammaPDFReal_pos hq hr hpos)).ne'
  intro y hy
  by_contra hne
  let W := Ioi (0 : ℝ) ∩ f ⁻¹' ({c} : Set ℝ)ᶜ
  have ho : IsOpen W := hc.isOpen_inter_preimage isOpen_Ioi isClosed_singleton.isOpen_compl
  have hnull : volume W = 0 := by
    have havoid : ∀ᵐ x : ℝ ∂volume, x ∉ W :=
      hae.mono fun x hx (hw : x ∈ W) ↦ hw.2 (hx hw.1)
    simpa only [not_not, ofPred_mem_eq] using ae_iff.mp havoid
  exact (ho.measure_pos (μ := (volume : Measure ℝ)) ⟨y, hy, hne⟩).ne' hnull

theorem inner_raw (q y : ℝ) (v : V) :
    ⟪raw q y, v⟫ = -y * v 0 + Real.log y * v 1 + (q - 1) / 24 * y ^ 2 * v 2 := by
  simp [PiLp.inner_apply, Fin.sum_univ_three, raw]
  ring

theorem raw_rank (h : q ≠ 1) {v : V} {c : ℝ}
    (he : ∀ y, 0 < y → ⟪raw q y, v⟫ = c) : v = 0 := by
  have h₁ := he 1 one_pos
  have h₂ := he 2 (by norm_num)
  have h₄ := he (2 ^ 2) (by norm_num)
  have h₈ := he (2 ^ 3) (by norm_num)
  simp only [inner_raw, Real.log_pow, Real.log_one, Nat.cast_ofNat] at h₁ h₂ h₄ h₈
  have ht : (q - 1) * v 2 = 0 := by linarith only [h₁, h₂, h₄, h₈]
  have hu := (mul_eq_zero.mp ht).resolve_left (sub_ne_zero.mpr h)
  have hr : v 0 = 0 := by linarith only [h₁, h₂, h₄, ht]
  have hl : Real.log 2 * v 1 = 0 := by linarith only [h₁, h₂, hr, ht]
  have hs := (mul_eq_zero.mp hl).resolve_left (Real.log_pos (by norm_num : (1 : ℝ) < 2)).ne'
  ext i
  fin_cases i
  · exact hr
  · exact hs
  · exact hu

theorem score_rank (hq : 0 < q) (hr : 0 < r) (h : q ≠ 1) (v : V)
    (he : ∀ᵐ y ∂gammaMeasure q r, ⟪score q r y, v⟫ = 0) : v = 0 := by
  refine raw_rank h (c := ⟪∫ x, raw q x ∂gammaMeasure q r, v⟫) (gamma_eq_of_ae hq hr ?_ ?_)
  · simp only [inner_raw]
    have hl : ContinuousOn Real.log (Ioi 0) :=
      fun x hx ↦ (Real.continuousAt_log (show 0 < x from hx).ne').continuousWithinAt
    fun_prop
  filter_upwards [he] with y hy
  rwa [score, inner_sub_left, sub_eq_zero] at hy

theorem scoreMoments (hq : 0 < q) (hr : 0 < r) (h : q ≠ 1) :
    ScoreMoments (gammaMeasure q r) (score q r) (information q r) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  refine ScoreMoments.of_projections ((raw_measurable q).sub_const _)
    (fun v ↦ (score_memLp hq hr).inner_const v) ?_ (score_rank hq hr h)
  intro v
  simp only [real_inner_comm v, integral_inner ((score_memLp hq hr).integrable (by norm_num)),
    integral_score hq hr, inner_zero_right]

end
end Asymptotics.GenBetaGammaScore
end
