module

public import Asymptotics.Families.GenBetaRidgeCompact
import Asymptotics.Families.GenBetaRidgeRank

set_option linter.style.header false

/-! # Uniform separation of score directions at bounded powers

The mean absolute directional score is continuous on the compact product
of the power interval with the unit sphere of the coefficient norm.
Full rank makes its minimum positive, including at the gamma endpoint.

## Deviations

The norm of the coefficient pair is the sum of absolute values. The lower
bound can depend on the upper power cutoff.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory TauCeti.Probability
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {a A : ℝ}
local notation "Q" => expMeasure 1

/-- Linear combination of the product rate and upper shape scores. -/
def direction (a u v y : ℝ) := u * (1-y) + v * compactScore a y

private theorem id_integrable : Integrable (fun y : ℝ ↦ y) Q := by
  simpa using integrable_pow_expMeasure (r := 1) one_pos 1

private theorem score_integrable (ha : 0 ≤ a) : Integrable (compactScore a) Q := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  exact (compactScore_memLp ha 1).integrable (by norm_num)

theorem direction_integrable (ha : 0 ≤ a) (u v : ℝ) :
    Integrable (direction a u v) Q := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  exact (((integrable_const 1).sub id_integrable).const_mul u).add
    ((score_integrable ha).const_mul v)

theorem direction_centered (ha : 0 ≤ a) (u v : ℝ) :
    (∫ y, direction a u v y ∂Q) = 0 := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hi : Integrable (fun y : ℝ ↦ 1-y) Q := (integrable_const 1).sub id_integrable
  unfold direction
  rw [integral_add (hi.const_mul u)
    ((score_integrable ha).const_mul v), integral_const_mul, integral_const_mul,
    integral_sub (integrable_const 1) id_integrable, integral_id_expMeasure one_pos,
    compactScore_centered ha]
  simp

private def unitDirections (A : ℝ) : Set (ℝ × ℝ × ℝ) :=
  (Icc 0 A ×ˢ Icc (-1) 1 ×ˢ Icc (-1) 1) ∩ {z | |z.2.1| + |z.2.2| = 1}

private theorem unit_compact (A : ℝ) : IsCompact (unitDirections A) :=
  (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).inter_right
    (isClosed_eq (by fun_prop) continuous_const)

private theorem unit_continuous (A : ℝ) :
    ContinuousOn (fun z : ℝ × ℝ × ℝ ↦ ∫ y, |direction z.1 z.2.1 z.2.2 y| ∂Q)
      (unitDirections A) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  refine continuousOn_of_dominated
    (s := unitDirections A) (F := fun z y ↦ |direction z.1 z.2.1 z.2.2 y|)
    (bound := fun y ↦ |1-y| + (|compactScore 0 y| + (y+1)*A))
    (fun z hz ↦ (direction_integrable hz.1.1.1 _ _).abs.aestronglyMeasurable) ?_ ?_ ?_
  · intro z hz
    filter_upwards [ae_pos_expMeasure 1] with y hy
    have hscore : |compactScore z.1 y| ≤ |compactScore 0 y| + (y+1)*A := by
      have h := compactScore_lip hz.1.1.1 le_rfl hy
      rw [sub_zero, abs_of_nonneg hz.1.1.1] at h
      calc
        _ = |compactScore 0 y + (compactScore z.1 y - compactScore 0 y)| := by ring_nf
        _ ≤ _ := (abs_add_le _ _).trans (add_le_add le_rfl
          (h.trans (mul_le_mul_of_nonneg_left hz.1.1.2 (by positivity))))
    rw [Real.norm_eq_abs, abs_abs, direction]
    refine (abs_add_le _ _).trans (add_le_add ?_ ?_)
    · rw [abs_mul]
      exact mul_le_of_le_one_left (abs_nonneg _) (abs_le.mpr hz.1.2.1)
    · rw [abs_mul]
      exact (mul_le_of_le_one_left (abs_nonneg _) (abs_le.mpr hz.1.2.2)).trans hscore
  · exact ((integrable_const 1).sub id_integrable).abs.add
      ((score_integrable le_rfl).abs.add ((id_integrable.add (integrable_const 1)).mul_const A))
  · filter_upwards [ae_pos_expMeasure 1] with y hy
    have hc : ContinuousOn (fun z : ℝ × ℝ × ℝ ↦ compactScore z.1 y)
        (unitDirections A) :=
      (compactScore_lipschitz hy).continuousOn.comp continuous_fst.continuousOn
        (fun _ hz ↦ hz.1.1.1)
    exact ((continuous_snd.fst.continuousOn.mul continuousOn_const).add
      (continuous_snd.snd.continuousOn.mul hc)).abs

theorem direction_lower (hA : 0 < A) :
    ∃ c > (0:ℝ), ∀ a ∈ Icc 0 A, ∀ u v : ℝ,
      c * (|u| + |v|) ≤ ∫ y, |direction a u v y| ∂Q := by
  have hne : (unitDirections A).Nonempty := by
    refine ⟨(0,1,0),?_⟩
    norm_num [unitDirections, hA.le]
  obtain ⟨z,hz,hmin⟩ := (unit_compact A).exists_isMinOn hne (unit_continuous A)
  refine ⟨∫ y, |direction z.1 z.2.1 z.2.2 y| ∂Q, ?_, ?_⟩
  · refine (integral_nonneg (fun _ ↦ abs_nonneg _)).lt_of_ne ?_
    intro he
    have hzero := (integral_eq_zero_iff_of_nonneg (fun _ ↦ abs_nonneg _)
      (direction_integrable hz.1.1.1 z.2.1 z.2.2).abs).mp he.symm
    have h := compact_rank (u := z.2.1) (v := z.2.2) hz.1.1.1 (by
      filter_upwards [hzero] with y hy
      exact abs_eq_zero.mp hy)
    have he' : |z.2.1| + |z.2.2| = 1 := hz.2
    simp [h.1,h.2] at he'
  intro a ha u v
  let d := |u| + |v|
  rcases (show 0 ≤ d from add_nonneg (abs_nonneg _) (abs_nonneg _)).eq_or_lt with hd|hd
  · change _ * d ≤ _
    rw [← hd, mul_zero]
    exact integral_nonneg (fun _ ↦ abs_nonneg _)
  have he : |u/d| + |v/d| = 1 := by
    rw [abs_div, abs_div, abs_of_pos hd, ← add_div]
    exact div_self hd.ne'
  have hu : u/d ∈ Icc (-1) 1 := abs_le.mp (by linarith [abs_nonneg (v/d)])
  have hv : v/d ∈ Icc (-1) 1 := abs_le.mp (by linarith [abs_nonneg (u/d)])
  have hw : (a,u/d,v/d) ∈ unitDirections A := ⟨⟨ha,hu,hv⟩,he⟩
  refine (mul_le_mul_of_nonneg_right (hmin hw) hd.le).trans_eq ?_
  rw [← integral_mul_const]
  apply integral_congr_ae
  filter_upwards with y
  change |direction a (u/d) (v/d) y| * d = |direction a u v y|
  have hdir : direction a (u/d) (v/d) y * d = direction a u v y := by
    unfold direction
    field_simp
  rw [← hdir, abs_mul, abs_of_pos hd]

end
end Asymptotics.GenBetaRidge
end
