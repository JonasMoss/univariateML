module

public import Asymptotics.Local.MovingSupport

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.MovingSupport
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
variable {d : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)

/-- Relative quadratic comparison allowing vanishing additive likelihood slack. -/
theorem relative_quadratic_comparison_slack {k R t : ℝ} (hk : 0 < k) (hR : 0 ≤ R) (ht : 0 < t) :
    ∃ ε > (0 : ℝ), ∀ (a b : (EuclideanSpace ℝ (Fin d))) (qa qb Aa Ab : ℝ),
      ‖b‖ ≤ R → (k/2)*‖a-b‖^2 ≤ qa-qb →
      |Aa-qa| ≤ ε*(‖a‖+‖a‖^2) → |Ab-qb| ≤ ε*(‖b‖+‖b‖^2) →
      Aa ≤ Ab + ε → ‖a-b‖ < t := by
  let D := 2 + 2*R + 3*R^2
  have hD : 0 < D := by dsimp [D]; positivity
  let ε := min (k/24) (k*t^2/(8*D))
  have hε : 0 < ε := lt_min (by positivity) (by positivity)
  refine ⟨ε, hε, ?_⟩
  intro a b qa qb Aa Ab hb hg ha hbb hmin
  by_contra hn
  have htn : t ≤ ‖a-b‖ := le_of_not_gt hn
  have htriangle : ‖a‖ ≤ ‖a-b‖ + R := by
    have h := norm_add_le (a-b) b
    rw [sub_add_cancel] at h
    linarith
  have hsq : ‖a‖^2 ≤ 2*‖a-b‖^2 + 2*R^2 := by
    have h := pow_le_pow_left₀ (norm_nonneg a) htriangle 2
    nlinarith [sq_nonneg (‖a-b‖-R)]
  have hbsq := pow_le_pow_left₀ (norm_nonneg b) hb 2
  have hd : ‖a-b‖ ≤ ‖a-b‖^2 + 1 := by nlinarith [sq_nonneg (‖a-b‖-1)]
  have hsum : ‖a‖+‖a‖^2+‖b‖+‖b‖^2 + 1 ≤ 3*‖a-b‖^2+D := by
    dsimp [D]; linarith
  have hgap : (k/2)*‖a-b‖^2 ≤ ε*(3*‖a-b‖^2+D) := by
    have h₁ := (abs_le.mp ha).1
    have h₂ := (abs_le.mp hbb).2
    have h₃ := mul_le_mul_of_nonneg_left hsum hε.le
    linarith
  have he₁ : ε ≤ k/24 := min_le_left _ _
  have he₂ : ε * D ≤ k*t^2/8 := by
    have h := (le_div_iff₀ (show 0 < 8*D by positivity)).mp (min_le_right (k/24) (k*t^2/(8*D)))
    change ε * (8*D) ≤ _ at h
    nlinarith
  have hsq' := pow_le_pow_left₀ ht.le htn 2
  have h₃ := mul_le_mul_of_nonneg_right he₁ (sq_nonneg ‖a-b‖)
  have h₄ := mul_le_mul_of_nonneg_left hsq' (show 0 ≤ k/8 by positivity)
  have hp : 0 < k*‖a-b‖^2 := mul_pos hk (sq_pos_of_pos (ht.trans_le htn))
  nlinarith only [hgap, he₂, h₃, h₄, hp]

theorem limit_of_local_comparison_slack [IsProbabilityMeasure P]
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {a b : ℕ → Ω → E} (ha : ∀ n, AEMeasurable (a n) P)
    (hb : TendstoInDistribution b atTop Z (fun _ ↦ P) Q)
    {k : ℝ} (hk : 0 < k)
    {qa qb Aa Ab : ℕ → Ω → ℝ}
    (hgood : ∀ ε > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n →
        (k/2)*‖a n w-b n w‖^2 ≤ qa n w-qb n w ∧
        |Aa n w-qa n w| ≤ ε*(‖a n w‖+‖a n w‖^2) ∧
        |Ab n w-qb n w| ≤ ε*(‖b n w‖+‖b n w‖^2) ∧ Aa n w ≤ Ab n w + ε) :
    TendstoInMeasure P (fun n w ↦ a n w-b n w) atTop (fun _ ↦ 0) ∧
      TendstoInDistribution a atTop Z (fun _ ↦ P) Q := by
  have hlin : TendstoInMeasure P (fun n w ↦ a n w-b n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro t ht
    refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
    intro η hη
    have hη' : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
    obtain ⟨R,hR,hRt⟩ := boundedInProbability_of_limit hb (η/2) hη'
    obtain ⟨ε,hε,hcmp⟩ := relative_quadratic_comparison_slack (d:=d) hk hR ht
    obtain ⟨G,hG,hG'⟩ := hgood ε hε
    filter_upwards [hRt,hG.eventually (Iio_mem_nhds hη')] with n hn hg
    have hsub : {w | t ≤ ‖(a n w-b n w)-0‖} ⊆ {w | R < ‖b n w‖} ∪ (G n)ᶜ := by
      intro w hw
      by_contra h
      have h1 : ‖b n w‖ ≤ R := le_of_not_gt (fun h' ↦ h (Or.inl h'))
      have h2 : w ∈ G n := by by_contra h'; exact h (Or.inr h')
      obtain ⟨hgap,hAa,hAb,hcomp⟩ := hG' n w h2
      exact (not_lt_of_ge (by simpa using hw)) (hcmp _ _ _ _ _ _ h1 hgap hAa hAb hcomp)
    calc
      _ ≤ P ({w | R < ‖b n w‖} ∪ (G n)ᶜ) := measure_mono hsub
      _ ≤ P {w | R < ‖b n w‖} + P (G n)ᶜ := measure_union_le _ _
      _ < η := by simpa [ENNReal.add_halves] using ENNReal.add_lt_add hn hg
  exact ⟨hlin,limit_of_sub_tendstoInMeasure hb ha hlin⟩


end Asymptotics.MovingSupport

end
