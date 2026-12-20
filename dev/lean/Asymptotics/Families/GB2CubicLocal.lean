module

public import Asymptotics.Chaining.EnergySharp
public import Asymptotics.Families.GB2CubicLoss
public import Asymptotics.Families.GB2CubicShiftTail

set_option linter.style.header false

/-! # Joint localization at the double Pareto face

A single tight additive error bounds the likelihood gain plus a positive
multiple of n times the sum of squared regular displacement and cubed
width. The neighborhood and the loss coefficient are fixed before
choosing the failure probability.

## Deviations

This is uniform in a fixed neighborhood. Applying it to global fits
requires exclusion of competitors outside the neighborhood.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift LeftGB2DoubleParetoExperiment SgedSubunit
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ}

theorem sharp_upper (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ b k : ℝ, 0 < b ∧ 0 < k ∧ ∀ η : ℝ≥0∞, 0 < η →
      ∃ K : ℝ, 0 ≤ K ∧ ∀ᶠ n : ℕ in atTop,
        P {ω | ∃ q ∈ fixedRateDomain, ‖q-center‖^2 ≤ b ∧
          K - k*(n*‖q-center‖^2) ≤
          jointLog n (data s ω) 0 (regular A B q) - jointLog n (data s ω) 0 (0,A,B)} < η := by
  let p := sharpModel A B
  have hp := sharp_mem hA hB
  have hv : 1/2 < p.1 := by norm_num [p, sharpModel]
  let _ := SgedSubunit.probability hp
  let t : IIDSample P (SgedKernel.law p) :=
    ⟨s.obs, s.independent, fun i ↦ (sharp_law hA hB) ▸ s.law i⟩
  obtain ⟨H, _, _, hL, ht⟩ := fixed_shell_witness_with_tail hp hv le_rfl t
  obtain ⟨b,k,hb,hk,h⟩ := H.local_upper t hL ht
  refine ⟨b,k,hb,hk,?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨R,_,hr⟩ := exists_eventually_norm_tail ((sharp_score hA hB).clt s) hη'
  obtain ⟨K,hK,hb'⟩ := h R _ hη'
  refine ⟨K,hK,?_⟩
  filter_upwards [hr,hb'] with n hn hn'
  have hh := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hh
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hh
  rintro ω ⟨q,hq,hd,he⟩
  by_cases hs : R ≤ ‖normalizedScore s (score A B) n ω‖
  · exact Or.inl hs
  refine Or.inr ⟨(lt_of_not_ge hs).le,q,hd,?_⟩
  have ha (z : Triple) (hz : z ∈ fixedRateDomain) :
      jointLog n (data s ω) 0 (regular A B z) =
        sampleLogLikelihood t (fixedCriterion p) n ω z := by
    rw [jointLog_sharp]
    exact Finset.sum_congr rfl fun i _ ↦ sharp_criterion hA hB hz _
  rw [← regular_center,ha q hq,ha center (fixedTruth_mem p)] at he
  exact he

def energy (q : Triple) (t : ℝ) := ‖q-center‖^2 + t^3

omit [IsProbabilityMeasure P] in
private theorem gain_upper (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω)
    (m L R t : ℝ) {D : ℝ} (hd : |L + R| ≤ D) :
    gain s n ω m L R t ≤ n*meanGain A B m L R t + D*|fluctuation s n ω m t| := by
  have he : total s n ω m t = fluctuation s n ω m t + n * meanLayer A B m t := by
    simp [total, fluctuation, meanLayer, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_range, nsmul_eq_mul]
  have hh := neg_le_abs ((L+R)*fluctuation s n ω m t)
  rw [abs_mul] at hh
  unfold gain meanGain
  rw [he]
  linarith only [hh.trans (mul_le_mul_of_nonneg_right hd (abs_nonneg _))]

theorem joint_upper (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ b k : ℝ, 0 < b ∧ 0 < k ∧ ∀ η : ℝ≥0∞, 0 < η →
      ∃ K : ℝ, 0 ≤ K ∧ ∀ᶠ n : ℕ in atTop,
        P {ω | ∃ q ∈ fixedRateDomain, ∃ t : ℝ, 0 ≤ t ∧ energy q t ≤ b ∧
          K - k*(n*energy q t) ≤
          jointLog n (data s ω) t (regular A B q) - jointLog n (data s ω) 0 (0,A,B)} < η := by
  obtain ⟨a,d,ha,hd,hs⟩ := sharp_upper hA hB s
  obtain ⟨b,hb,hm⟩ := mixed_loss hA hB (half_pos hd)
  let k := min (d/2) (information A B/8)
  let D := A+B+2
  have hD : 0 < D := by unfold D; positivity
  have hj := information_pos hA hB
  have hk : 0 < k := by unfold k; positivity
  let c := k/(4*D)
  have hc : 0 < c := by unfold c; positivity
  refine ⟨min a (min b (1/2)),k/2,by positivity,by positivity,?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨K,hK,hsharp⟩ := hs _ hη'
  obtain ⟨M,hM,hlayer⟩ := layer_bound hA hB s hc hη'
  refine ⟨K+k/2*M,by positivity,?_⟩
  filter_upwards [hsharp,hlayer] with n hn hn'
  have hh := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hh
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hh
  rintro ω ⟨q,hq,t,ht,hqt,he⟩
  obtain ⟨h₁,h₂⟩ := le_min_iff.mp hqt
  obtain ⟨h₂,h₃⟩ := le_min_iff.mp h₂
  have hx : ‖q-center‖^2 ≤ energy q t := le_add_of_nonneg_right (by positivity)
  have ht' : t^3 ≤ energy q t := le_add_of_nonneg_left (sq_nonneg _)
  have hq0 : |q 0| ≤ ‖q-center‖ := by simpa [center] using PiLp.norm_apply_le (q-center) 0
  have hz : (q 0)^2 + t^3 ≤ energy q t := by
    unfold energy
    rw [← sq_abs (q 0)]
    gcongr
  refine or_iff_not_imp_left.mpr fun hgood ↦ ?_
  have hsh := lt_of_not_ge fun h ↦ hgood ⟨q,hq,hx.trans h₁,h⟩
  refine ⟨⟨q 0,t,ht⟩,hz.trans h₃,le_of_not_gt fun hfl ↦ ?_⟩
  obtain ⟨hl,hm'⟩ := hm q (hx.trans h₂) t ht (ht'.trans h₂)
  have hg := gain_upper s n ω (q 0) (A*q 1) (B*q 2) t hl
  have hu : D*|fluctuation s n ω (q 0) t| ≤ k/2*(M+n*energy q t) := by
    have hmax : max M (n*((q 0)^2+t^3)) ≤ M + n*energy q t :=
      max_le (le_add_of_nonneg_right (mul_nonneg (Nat.cast_nonneg _) ((sq_nonneg _).trans hx)))
        ((mul_le_mul_of_nonneg_left hz (Nat.cast_nonneg _)).trans (le_add_of_nonneg_left hM.le))
    refine (mul_le_mul_of_nonneg_left (hfl.le.trans
      (mul_le_mul_of_nonneg_left hmax (by positivity : 0 ≤ 2*c))) hD.le).trans_eq ?_
    unfold c
    field_simp
    norm_num
  have hloss : k*energy q t ≤ d/2*‖q-center‖^2 + information A B/8*t^3 := by
    rw [energy,mul_add]
    exact add_le_add (mul_le_mul_of_nonneg_right (min_le_left _ _) (sq_nonneg _))
      (mul_le_mul_of_nonneg_right (min_le_right _ _) (pow_nonneg ht _))
  rw [joint_gain] at he
  dsimp only [regular] at he hsh
  unfold D at hu
  linarith only [he,hsh,hg,hu,mul_le_mul_of_nonneg_left hm' (Nat.cast_nonneg n),
    mul_le_mul_of_nonneg_left hloss (Nat.cast_nonneg n)]

end
end Asymptotics.GB2Cubic
end
