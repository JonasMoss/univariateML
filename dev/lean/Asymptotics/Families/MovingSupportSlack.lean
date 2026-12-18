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
    obtain ⟨ε,hε,hcmp⟩ := Chaining.relative_quadratic_comparison (d:=d) hk hR ht
    obtain ⟨G,hG,hG'⟩ := hgood ε hε
    filter_upwards [hRt,hG.eventually (Iio_mem_nhds hη')] with n hn hg
    have hsub : {w | t ≤ ‖(a n w-b n w)-0‖} ⊆ {w | R < ‖b n w‖} ∪ (G n)ᶜ := by
      intro w hw
      by_contra h
      have h1 : ‖b n w‖ ≤ R := le_of_not_gt (fun h' ↦ h (Or.inl h'))
      have h2 : w ∈ G n := by by_contra h'; exact h (Or.inr h')
      obtain ⟨hgap,hAa,hAb,hcomp⟩ := hG' n w h2
      exact (not_lt_of_ge (by simpa using hw)) (hcmp _ _ _ _ _ _ h1 hgap hAa hAb
        (by have := mul_nonneg hk.le (sq_nonneg t); linarith))
    calc
      _ ≤ P ({w | R < ‖b n w‖} ∪ (G n)ᶜ) := measure_mono hsub
      _ ≤ P {w | R < ‖b n w‖} + P (G n)ᶜ := measure_union_le _ _
      _ < η := by simpa [ENNReal.add_halves] using ENNReal.add_lt_add hn hg
  exact ⟨hlin,limit_of_sub_tendstoInMeasure hb ha hlin⟩


end Asymptotics.MovingSupport

end
