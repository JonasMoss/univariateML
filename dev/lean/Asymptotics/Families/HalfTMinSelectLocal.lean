module

public import Asymptotics.Families.HalfTMinSelect
public import Asymptotics.Families.HalfTMinSelectGradient
import all Asymptotics.Families.HalfTNormalInformation

set_option linter.style.header false

/-! # From local consistency to the half-t projection law

The two gradient estimates are relative to the unknown distance of the fit
from truth. The KKT equations absorb these terms on a bounded-score event.

## Deviations

Global attainment and consistency in probability remain hypotheses.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfTMin
open Threshold HalfTNormalInformation Face.StudentT

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def base (p : V) : V := WithLp.toLp 2 ![p 0, 0, 0]

private theorem base_norm (p : V) : ‖base p‖ = |p 0| := by
  simp [base, EuclideanSpace.norm_eq, Fin.sum_univ_three, Real.sqrt_sq_eq_abs]

private theorem norm_sum (p : V) : ‖p‖ ≤ |p 0| + |p 1| + |p 2| := by
  rw [EuclideanSpace.norm_eq]
  simp only [Fin.sum_univ_three, Real.norm_eq_abs]
  apply Real.sqrt_le_iff.mpr
  refine ⟨by positivity, ?_⟩
  nlinarith [mul_nonneg (abs_nonneg (p 0)) (abs_nonneg (p 1)),
    mul_nonneg (abs_nonneg (p 0)) (abs_nonneg (p 2)),
    mul_nonneg (abs_nonneg (p 1)) (abs_nonneg (p 2))]

private theorem paired_score_event (s : IIDSample P Q) (i : Fin 3) (hi : i = 1 ∨ i = 2)
    {δ : ℝ} (hδ : 0 < δ) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n ω, ω ∈ G n → 0 < n → ∀ p : V, wins n (fun j ↦ s.obs j ω) p → ‖p‖ ≤ r →
      |gradSum n (fun j ↦ s.obs j ω) p i / sqrt n -
        minScore s n ω (if i = 1 then 0 else 1) + 2 * (sqrt n * p 1) +
        (if i = 1 then 2 else 7 / 2) * (sqrt n * p 2)| ≤ δ * (sqrt n * ‖p‖) := by
  obtain ⟨r, hr, _, G, hG, h⟩ := paired_gradient_event s i hi (half_pos hδ)
  refine ⟨r, hr, G, hG, ?_⟩
  intro n ω hω hn p hw hpr
  have hb : ‖base p‖ ≤ ‖p‖ := by
    rw [base_norm, ← Real.norm_eq_abs]
    exact PiLp.norm_apply_le _ _
  have hq : base p ∈ domain := by simp [domain, base]
  have h₁ := h n ω hω p (base p) hw.1.1 hq hpr (hb.trans hpr) rfl
  have h₂ : minScore s n ω (if i = 1 then 0 else 1) =
      (∑ j ∈ Finset.range n, gradientCoord (s.obs j ω) (base p) i) / sqrt n := by
    simp only [minScore, normalizedScore, PiLp.smul_apply, WithLp.ofLp_sum,
      Finset.sum_apply, smul_eq_mul, div_eq_inv_mul]
    congr 1
    apply Finset.sum_congr rfl
    intro j _
    have hg : gradientCoord (s.obs j ω) (base p) i =
        gradientCoord (s.obs j ω - p 0) 0 i := by
      rcases hi with rfl|rfl <;> simp [gradientCoord, studentResidual, studentArg, base]
    rw [hg, gradientCoord_zero, endpoint_wins s hn hw]
    rcases hi with rfl|rfl <;> simp [standardScore, score, shapeScore, scaleScore]
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hk : 0 < sqrt n := sqrt_pos.mpr hn'
  have h₃ := mul_le_mul_of_nonneg_left h₁ hk.le
  rw [← abs_of_pos hk, ← abs_mul] at h₃
  rw [h₂]
  apply le_trans _ (show sqrt n * (δ / 2 * (‖p‖ + ‖base p‖)) ≤ δ * (sqrt n * ‖p‖) by
    nlinarith [mul_le_mul_of_nonneg_left hb (mul_pos hk hδ).le])
  rw [abs_of_pos hk] at h₃
  refine le_trans (le_of_eq ?_) h₃
  congr 1
  simp only [empiricalMean, smul_eq_mul, gradSum, base, Matrix.cons_val_one, Matrix.cons_val_two,
    Matrix.cons_val_zero, Matrix.head_cons, Matrix.tail_cons, sub_zero]
  field_simp
  ring_nf
  rw [sq_sqrt hn'.le]

private theorem absorb {g v a z t q B D δ ε : ℝ}
    (ha : 0 ≤ a) (hi : 0 < a → g = 0)
    (hz : |z| ≤ B) (ht : |t| ≤ B) (hD : D ≤ B + |v| + |a|)
    (h1 : |0 - z + 2 * v + 2 * a| ≤ δ * D)
    (h2 : |g - t + 2 * v + 7 / 2 * a| ≤ δ * D)
    (hq : |q - (t - z)| ≤ ε / 2)
    (hd : 0 < δ) (hd' : δ ≤ 1 / 20) (hb : δ * (20 * B) ≤ ε / 2) :
    |0 - (z - 2 * v - 2 * a)| ≤ ε ∧ |g - 0 - (q - 3 * a / 2)| ≤ ε := by
  have hp := (abs_nonneg _).trans hz
  have he := (abs_nonneg _).trans h1
  have h1' := abs_le.mp h1
  have h2' := abs_le.mp h2
  have hq' := abs_le.mp hq
  have hz' := abs_le.mp hz
  have ht' := abs_le.mp ht
  have ha' : a ≤ 2 * B + 2 * (δ * D) := by
    rcases ha.eq_or_lt with h|h
    · linarith
    · linarith [hi h]
  have hv : |v| ≤ 3 * B + 3 * (δ * D) := abs_le.mpr ⟨by linarith, by linarith⟩
  rw [abs_of_nonneg ha] at hD
  have hb' : D ≤ 10 * B := by
    by_cases h : D ≤ 0
    · linarith
    · nlinarith [mul_le_mul_of_nonneg_right hd' (le_of_not_ge h)]
  have hh : δ * D ≤ ε / 4 := by nlinarith [mul_le_mul_of_nonneg_left hb' hd.le]
  constructor <;> apply abs_le.mpr <;> constructor <;> linarith

/-- Local consistency of an exact global choice, with arbitrary fallback
when no maximum exists. No rate or score approximation is required. -/
def consistentWin (s : IIDSample P Q) (m : EstimatorSequence Ω V) : Prop :=
  ∀ r : ℝ, 0 < r → Tendsto (fun n ↦ P {ω | ¬(
    wins n (fun j ↦ s.obs j ω) (m.estimate n ω) ∧ ‖m.estimate n ω‖ ≤ r)}) atTop (𝓝 0)

theorem consistentWin.local (s : IIDSample P Q) (m : EstimatorSequence Ω V)
    (hm : consistentWin s m) : localFit s m := by
  let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
  intro ε hε
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le zero_le, ?_⟩
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨B, hB, hb⟩ := boundedInProbability_of_limit (standard_joint s) _ hη'
  let δ := min (1 / 20) (ε / (40 * (B + 1)))
  have hd : 0 < δ := by unfold δ; positivity
  have hd' : δ ≤ 1 / 20 := min_le_left _ _
  have hdB : δ * (20 * B) ≤ ε / 2 := by
    have hh := (le_div_iff₀ (by positivity : 0 < 40 * (B + 1))).mp
      (show δ ≤ ε / (40 * (B + 1)) from min_le_right _ _)
    linarith
  obtain ⟨r1, hr1, G1, hG1, hg1⟩ := paired_score_event s 1 (Or.inl rfl) hd
  obtain ⟨r2, hr2, G2, hG2, hg2⟩ := paired_score_event s 2 (Or.inr rfl) hd
  let r := min (1 / 2) (min r1 r2)
  have hG := ((hm r (by unfold r; positivity)).add hG1).add hG2
  simp only [zero_add] at hG
  have hlarge : ∀ᶠ n : ℕ in atTop, 2 * B^2 / ε < sqrt n :=
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_gt_atTop _)
  filter_upwards [hb, hG.eventually (Iio_mem_nhds hη'), hlarge,
    eventually_gt_atTop (0 : ℕ)] with n htail hgood hlarge hn
  let F := {ω | ¬(wins n (fun j ↦ s.obs j ω) (m.estimate n ω) ∧ ‖m.estimate n ω‖ ≤ r)}
  let T := {ω | B < ‖((n : ℝ) * sampleMin s n ω, minScore s n ω)‖}
  have hG' : P ((F ∪ (G1 n)ᶜ) ∪ (G2 n)ᶜ) < η / 2 :=
    (measure_union_le _ _).trans_lt
      ((add_le_add_left (measure_union_le _ _) _).trans_lt hgood)
  have hT : P T < η / 2 := htail
  refine (measure_mono ?_).trans_lt ((measure_union_le _ _).trans_lt
    ((ENNReal.add_lt_add hG' hT).trans_eq (ENNReal.add_halves η)))
  intro ω hbad
  by_contra hnot
  simp only [mem_union, mem_compl_iff, not_or, not_not] at hnot
  have hh : wins n (fun j ↦ s.obs j ω) (m.estimate n ω) ∧ ‖m.estimate n ω‖ ≤ r :=
    not_not.mp hnot.1.1.1
  let p := m.estimate n ω
  have hw : wins n (fun j ↦ s.obs j ω) p := hh.1
  have hp : ‖p‖ ≤ 1 / 2 := hh.2.trans (min_le_left _ _)
  have ht : p 2 < 1 :=
    lt_of_le_of_lt ((le_abs_self _).trans ((PiLp.norm_apply_le p 2).trans hp)) (by norm_num)
  have he₁ := hg1 n ω hnot.1.1.2 hn p hw (hh.2.trans
    ((min_le_right _ _).trans (min_le_left _ _)))
  have he₂ := hg2 n ω hnot.1.2 hn p hw (hh.2.trans
    ((min_le_right _ _).trans (min_le_right _ _)))
  norm_num only [ite_true, show (2 : Fin 3) ≠ 1 by decide, ite_false] at he₁ he₂
  obtain ⟨hu, _, hi⟩ := optimal_signs hw ht
  rw [hu, zero_div] at he₁
  apply hbad
  refine ⟨hn, hw, ht, ?_⟩
  change accurate s n ω p ε
  unfold accurate
  rw [hu, zero_div]
  have htight : ‖((n : ℝ) * sampleMin s n ω, minScore s n ω)‖ ≤ B := le_of_not_gt hnot.2
  rw [Prod.norm_def, max_le_iff, norm_eq_abs] at htight
  have h0 : |minScore s n ω 0| ≤ B := (PiLp.norm_apply_le _ _).trans htight.2
  have h1 : |minScore s n ω 1| ≤ B := (PiLp.norm_apply_le _ _).trans htight.2
  have hn' : 1 ≤ (n : ℝ) := by exact_mod_cast hn
  have hs : 0 < sqrt n := sqrt_pos.mpr (by linarith)
  apply absorb (mul_nonneg hs.le hw.1.1.1)
    (fun ha ↦ by rw [hi (pos_of_mul_pos_right ha hs.le), zero_div])
    h0 h1 _ he₁ he₂ _ hd hd' hdB
  · have hloc : sqrt n * |p 0| ≤ B := by
      rw [endpoint_wins s hn hw]
      have hsn : sqrt n ≤ (n : ℝ) := by
        apply (sqrt_le_iff).mpr
        exact ⟨by positivity, by nlinarith⟩
      rw [abs_mul, abs_of_nonneg (Nat.cast_nonneg n)] at htight
      exact (mul_le_mul_of_nonneg_right hsn (abs_nonneg _)).trans htight.1
    rw [abs_mul, abs_mul, abs_of_pos hs]
    linarith [mul_le_mul_of_nonneg_left (norm_sum p) hs.le]
  · have hq : obsQuartic s n ω = minScore s n ω 1 - minScore s n ω 0 -
        3 / 4 * (sqrt n)⁻¹ * (minScore s n ω 0)^2 := quartic_identity n _
    rw [hq, sub_right_comm, sub_self, zero_sub, abs_neg, abs_of_nonneg (by positivity)]
    have hsq : (minScore s n ω 0)^2 ≤ B^2 := by
      simpa only [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h0 2
    field_simp
    nlinarith [(div_lt_iff₀ hε).mp hlarge]

/-- The joint estimator law, the exact RMS decision with probability
tending to one, and the limiting probability of an exact half-normal fit.
Only consistency and exact global maximization in the closed chart are inputs. -/
theorem consistentWin.normal_face (s : IIDSample P Q) (m : EstimatorSequence Ω V)
    (hm : consistentWin s m) :
    let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
    TendstoInDistribution (fun n ω ↦ scaled n (m.estimate n ω)) atTop
      (fun p : ℝ × E ↦ (p.1, projectedPair (p.2 0) (p.2 1 - p.2 0))) (fun _ ↦ P)
      ((expMeasure (sqrt (2 / Real.pi))).prod (multivariateGaussian 0 standardInfo)) ∧
    Tendsto (fun n ↦ P {ω |
      let y := fun i ↦ s.obs i ω - sampleMin s n ω
      ¬ ((m.estimate n ω) 2 = 0 ↔
        (∑ i ∈ Finset.range n, (y i / sqrt ((∑ j ∈ Finset.range n, (y j)^2) / n))^4)
          ≤ 3 * n)}) atTop (𝓝 0) ∧
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 0}) atTop (𝓝 (1 / 2)) := by
  have h := hm.local s m
  refine ⟨projected_limit s m h, ?_, normal_probability s m h⟩
  simpa only [obsQuartic, quartic_rms_iff] using decision s m h

#print axioms consistentWin.normal_face
end Asymptotics.HalfTMin
