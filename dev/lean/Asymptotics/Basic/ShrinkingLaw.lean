module

public import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-!
# An empirical law on shrinking neighbourhoods with a sample envelope

On a good set the function varies uniformly little near the centre.
Off this set an integrable envelope controls the average error. Two
ordinary laws of large numbers suffice, even if the admissible parameters
depend on the data.

## Deviations

The conclusion only concerns parameters satisfying the envelope at every
observation of the current sample. The probability is an outer probability,
so no joint measurability over the parameter set is assumed.
-/

public section

open Filter Topology MeasureTheory Set

namespace Asymptotics

theorem shrinking_law {X Ω E : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    [NormedAddCommGroup E] {ν : Measure X} {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P ν) {f : X → E → ℝ} {p : E} {r : ℕ → ℝ}
    (hr : Tendsto r atTop (𝓝 0)) {h : X → ℝ}
    (hi : Integrable h ν) (hfi : Integrable (fun x ↦ f x p) ν)
    (hfm : Measurable (fun x ↦ f x p)) (hh : Measurable h)
    (hbound : ∀ᵐ x ∂ν, |f x p| ≤ h x)
    (hgood : ∀ ε > 0, ∃ A : Set X, MeasurableSet A ∧ (∫ x in Aᶜ, h x ∂ν) < ε ∧
      ∃ δ > 0, ∀ x ∈ A, ∀ q, ‖q - p‖ ≤ δ → |f x q - f x p| < ε) :
    ∀ ε > 0, Tendsto (fun n ↦ P {w | ∃ q, ‖q - p‖ ≤ r n ∧
      (∀ i : Fin n, |f (s.obs i w) q| ≤ h (s.obs i w)) ∧
      ε ≤ |empiricalMean s (fun x ↦ f x q) n w - ∫ x, f x p ∂ν|}) atTop (𝓝 0) := by
  intro ε hε
  have he : 0 < ε / 8 := by positivity
  obtain ⟨A, hA, hsmall, δ, hd, hlocal⟩ := hgood _ he
  let g := Aᶜ.indicator h
  have hg : (∫ x, g x ∂ν) < ε / 8 := by simpa only [g, integral_indicator hA.compl] using hsmall
  have hsample : ∀ᵐ w ∂P, ∀ i, |f (s.obs i w) p| ≤ h (s.obs i w) := by
    apply ae_all_iff.mpr
    intro i
    have h' := hbound
    rw [← (s.law i).map_eq] at h'
    exact ae_of_ae_map (s.law i).aemeasurable h'
  have hlln {u : X → ℝ} (hum : Measurable u) (hui : Integrable u ν) :
      Tendsto (fun n ↦ P {w | ε / 8 ≤ |empiricalMean s u n w - ∫ x, u x ∂ν|}) atTop (𝓝 0) := by
    have hconv : TendstoInMeasure P (empiricalMean s u) atTop (fun _ ↦ ∫ x, u x ∂ν) := by
      apply tendstoInMeasure_of_tendsto_ae _ (s.empiricalMean_tendsto_ae hum hui)
      intro n
      exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hum.comp_aemeasurable
        (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable
    simpa only [Real.dist_eq] using (tendstoInMeasure_iff_dist.mp hconv _ he)
  have hlim := (hlln hfm hfi).add (hlln (u := g) (hh.indicator hA.compl) (hi.indicator hA.compl))
  rw [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hr.eventually_lt_const hd, eventually_gt_atTop (0 : ℕ)] with n hn hn0
  refine le_trans (measure_mono_ae ?_) (measure_union_le _ _)
  filter_upwards [hsample] with w hw
  rintro ⟨q, hq, henv, hbad⟩
  by_contra hfail
  have hcentre : |empiricalMean s (fun x ↦ f x p) n w - ∫ x, f x p ∂ν| < ε / 8 :=
    lt_of_not_ge fun hc ↦ hfail (Or.inl hc)
  have htail : |empiricalMean s g n w - ∫ x, g x ∂ν| < ε / 8 :=
    lt_of_not_ge fun ht ↦ hfail (Or.inr ht)
  have hpoint (i : ℕ) (hi : i ∈ Finset.range n) :
      |f (s.obs i w) q - f (s.obs i w) p| ≤ ε / 8 + 2 * g (s.obs i w) := by
    by_cases ha : s.obs i w ∈ A
    · simp only [g, indicator_of_notMem (notMem_compl_iff.mpr ha), mul_zero, add_zero]
      exact (hlocal _ ha q (hq.trans hn.le)).le
    · rw [show g (s.obs i w) = h (s.obs i w) from indicator_of_mem (mem_compl ha) _]
      exact (abs_sub _ _).trans (by
        have heq : |f (s.obs i w) q| ≤ h (s.obs i w) := henv ⟨i, Finset.mem_range.mp hi⟩
        linarith [hw i])
  have havg : |empiricalMean s (fun x ↦ f x q) n w - empiricalMean s (fun x ↦ f x p) n w| ≤
      ε / 8 + 2 * empiricalMean s g n w := by
    have hn' : 0 < (n : ℝ) := by exact_mod_cast hn0
    simp only [empiricalMean, smul_eq_mul]
    rw [← mul_sub, ← Finset.sum_sub_distrib, abs_mul, abs_of_pos (inv_pos.mpr hn')]
    refine (mul_le_mul_of_nonneg_left ((Finset.abs_sum_le_sum_abs _ _).trans
      (Finset.sum_le_sum hpoint)) (inv_pos.mpr hn').le).trans_eq ?_
    rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul,
      ← Finset.mul_sum]
    field_simp
  exact hbad.not_gt ((abs_sub_le _ (empiricalMean s (fun x ↦ f x p) n w) _).trans_lt
    (by linarith [abs_lt.mp htail]))

end Asymptotics
end
