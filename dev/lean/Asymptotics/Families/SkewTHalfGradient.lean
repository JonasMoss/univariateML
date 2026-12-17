module

public import Asymptotics.Families.HalfTMinFiniteGradient
public import Asymptotics.Families.HalfTMinSelectLocal
public import Asymptotics.Families.SkewTHalfCenter
import all Asymptotics.Families.HalfTNormalInformation

set_option linter.style.header false

/-! # A common gradient expansion at the observed half-Student minimum

At any fixed true inverse degrees of freedom from zero to one, a single
event controls both nuisance equations at every nearby feasible trial
whose join equals the minimum. The scores use that same join so the
first-order term only involves the nuisance information matrix.

## Deviations

The observations are in standard scale. The radius and high-probability
event may depend on the fixed true inverse degrees of freedom. This is
a statement about the surviving Student likelihood at the hard join.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfGradient
open HalfTMin Threshold Face.StudentT
open HalfStudentFiniteTruth (Q)
open SkewTHalfCenter (centered)
open SkewTHalfMoments (info)
open HalfTNormalInformation (scaleScore shapeScore)

local notation "V" => EuclideanSpace ℝ (Fin 3)

noncomputable def θ (t : ℝ) : V := WithLp.toLp 2 ![0,0,t]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {t δ : ℝ}

private theorem center_normal (n : ℕ) (x : ℕ → ℝ) (p : V) (i : Fin 2) :
    centered 0 n x (p 0) i = gradSum n x (base p) i.succ / sqrt n := by
  simp only [centered, gradSum, PiLp.smul_apply, WithLp.ofLp_sum, Finset.sum_apply,
    smul_eq_mul, div_eq_inv_mul]
  congr 1
  apply Finset.sum_congr rfl
  intro j _
  have hg : gradientCoord (x j) (base p) i.succ = gradientCoord (x j - p 0) 0 i.succ := by
    fin_cases i <;> simp [gradientCoord, studentResidual, studentArg, base]
  rw [hg, gradientCoord_zero]
  fin_cases i <;> simp [SkewTHalfMoments.score, standardScore, score, scaleScore, shapeScore]

private theorem normal_row (s : IIDSample P HalfTNormalInformation.Q) (i : Fin 2)
    (hd : 0 < δ) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n → ∀ p : V, p ∈ domain → ‖p‖ ≤ r →
        p 0 = sampleMin s n ω →
        |gradSum n (fun j ↦ s.obs j ω) p i.succ / sqrt n -
          centered 0 n (fun j ↦ s.obs j ω) (sampleMin s n ω) i +
          (info 1 0 i 0 * (sqrt n * p 1) + info 1 0 i 1 * (sqrt n * (p 2 - 0)))| ≤
        δ * (sqrt n * ‖p‖) := by
  have hi : i.succ = 1 ∨ i.succ = 2 := by fin_cases i <;> simp
  obtain ⟨r, hr, _, G, hG, h⟩ := paired_gradient_event s i.succ hi (half_pos hd)
  refine ⟨r, hr, G, hG, ?_⟩
  intro n ω hω hn p hp hpr he
  have hb : ‖base p‖ ≤ ‖p‖ := by
    rw [show ‖base p‖ = |p 0| by
      simp [base, EuclideanSpace.norm_eq, Fin.sum_univ_three, Real.sqrt_sq_eq_abs],
      ← Real.norm_eq_abs]
    exact PiLp.norm_apply_le _ _
  have hq : base p ∈ domain := by simp [domain, base]
  have h₁ := h n ω hω p (base p) hp hq hpr (hb.trans hpr) rfl
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hk : 0 < sqrt n := sqrt_pos.mpr hn'
  have h₃ := mul_le_mul_of_nonneg_left h₁ hk.le
  rw [← abs_of_pos hk, ← abs_mul] at h₃
  rw [← he, center_normal]
  apply le_trans _ (show sqrt n * (δ / 2 * (‖p‖ + ‖base p‖)) ≤ δ * (sqrt n * ‖p‖) by
    nlinarith [mul_le_mul_of_nonneg_left hb (mul_pos hk hd).le])
  rw [abs_of_pos hk] at h₃
  refine le_trans (le_of_eq ?_) h₃
  have he₀ : info 1 0 i 0 = 2 := by fin_cases i <;> norm_num [info, standardInfo]
  have he₁ : info 1 0 i 1 = if i.succ = 1 then 2 else 7 / 2 := by
    fin_cases i <;> norm_num [info, standardInfo]
  congr 1
  simp only [he₀, he₁, empiricalMean, smul_eq_mul, gradSum, base, Matrix.cons_val_one,
    Matrix.cons_val_two, Matrix.cons_val_zero, Matrix.head_cons, Matrix.tail_cons, sub_zero]
  field_simp
  ring_nf
  rw [sq_sqrt hn'.le]

omit [IsProbabilityMeasure P] in
private theorem center_finite (ht : 0 < t)
    (s : IIDSample P (jumpLaw 0 (htDensity 0 1 t⁻¹))) (n : ℕ) (ω : Ω) :
    centered t n (fun j ↦ s.obs j ω) (sampleMin s n ω) = finiteSampleScore s n ω := by
  simp [centered, finiteSampleScore, normalizedScore, SkewTHalfMoments.score, ht.ne',
    nuisanceScore, finiteScore]

/-- Simultaneous relative gradient control in the two surviving coordinates. -/
theorem gradient_event (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q 1 t))
    (hd : 0 < δ) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n → ∀ p : V, p ∈ domain → ‖p - θ t‖ ≤ r →
        p 0 = sampleMin s n ω → ∀ i : Fin 2,
        |gradSum n (fun j ↦ s.obs j ω) p i.succ / sqrt n -
          centered t n (fun j ↦ s.obs j ω) (sampleMin s n ω) i +
          (info 1 t i 0 * (sqrt n * p 1) + info 1 t i 1 * (sqrt n * (p 2 - t)))| ≤
        δ * (sqrt n * ‖p - θ t‖) := by
  revert s
  rcases ht.1.eq_or_lt with h | h
  · subst t
    rw [show Q 1 0 = HalfTNormalInformation.Q from SkewTHalfMoments.Q_normal one_pos]
    intro s
    obtain ⟨r,hr,G,hG,hg⟩ := normal_row s 0 hd
    obtain ⟨u,hu,F,hF,hf⟩ := normal_row s 1 hd
    refine ⟨min r u, lt_min hr hu, fun n ↦ G n ∩ F n, ?_, ?_⟩
    · have hsum := hG.add hF
      rw [zero_add] at hsum
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
        (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall ?_)
      intro n
      rw [compl_inter]
      exact measure_union_le _ _
    intro n ω hω hn p hp hpr he i
    have h0 : θ 0 = 0 := by ext j; fin_cases j <;> rfl
    rw [h0, sub_zero p] at hpr ⊢
    fin_cases i
    · exact hg n ω hω.1 hn p hp (hpr.trans (min_le_left _ _)) he
    · exact hf n ω hω.2 hn p hp (hpr.trans (min_le_right _ _)) he
  · rw [SkewTHalfMoments.Q_finite one_pos h]
    intro s
    obtain ⟨r,hr,G,hG,hg⟩ := finite_paired_block one_pos (inv_pos.mpr h) s hd
    refine ⟨r,hr,G,hG,?_⟩
    intro n ω hω _ p hp hpr he i
    have hθ : finitePoint 0 1 t⁻¹ = θ t := by simp [finitePoint, θ]
    have hpr' : ‖p - finitePoint 0 1 t⁻¹‖ ≤ r := by rwa [hθ]
    rw [center_finite h]
    simpa only [info, ite_eq_right h.ne', log_one, sub_zero, inv_inv, hθ] using
      hg n ω hω p hp hpr' he i

end Asymptotics.SkewTHalfGradient
