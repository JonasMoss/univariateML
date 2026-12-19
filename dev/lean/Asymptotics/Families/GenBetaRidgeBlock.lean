module

public import Asymptotics.Families.GenBetaRidgeArc
public import Asymptotics.Families.GenBetaRidgeCover
public import Asymptotics.Families.GenBetaRidgePacking
public import Asymptotics.Families.GenBetaRidgeLevel
public import Asymptotics.Basic.BlockAsymptotics
public import Asymptotics.Basic.BlockError
public import Asymptotics.Basic.BlockSqueeze

set_option linter.style.header false

/-! # Sharp signed excursion asymptotics on growing blocks

A dense grid on a long block has the same leading high excursion
probability per sign as a cosine wave per unit time at the local
frequency. A sparse subgrid witnesses the lower bound, so arbitrary
additional points are harmless.

## Deviations

The block length tends to infinity and is eventually at most the sixth
power of the level. This estimates probabilities on finite grids, with
no assertion about the number of crossings of a sample path.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open BlockPacking

variable {J : ℕ → Type} [∀ n, Fintype (J n)] {S : Type*} [Fintype S]

theorem block_limit (t : ∀ n, J n → ℝ) (σ : S → ℝ)
    (hs : ∀ s, |σ s| = 1) (hi : Function.Injective σ)
    {u B : ℕ → ℝ} (hu : Tendsto u atTop atTop) (hb : Tendsto B atTop atTop)
    (hB : ∀ᶠ n in atTop, B n ≤ (u n) ^ 6)
    (ht : ∀ᶠ n in atTop, ∀ j, t n j ∈ Icc 0 (B n))
    (hm : ∀ᶠ n in atTop, ∀ x ∈ Icc 0 (B n), ∃ j, |x - t n j| ≤ 1 / (u n) ^ 2) :
    Tendsto (fun n ↦ exp ((u n) ^ 2 / 2) / B n * blockProb (t n) σ (u n))
      atTop (𝓝 (Fintype.card S * (frequency / (2 * π)))) := by
  let m : ℝ := Fintype.card S
  apply block_squeeze frequency_pos
  intro p q hp hpk hkq
  have hk : frequency ^ 2 = 2 * deriv psi 1 / info - 5 / 4 :=
    frequency_sq
  obtain ⟨d, hd, -, ha⟩ := arc_bounds.{0} hp (by nlinarith) (hp.trans (hpk.trans hkq))
    (by nlinarith)
  refine ⟨d, hd, ?_, ?_⟩
  · intro z hz
    have hδ := (tendsto_sqrt_atTop.comp hu).const_div_atTop 1
    filter_upwards [hu.eventually (eventually_gt_atTop 0), hb.eventually (eventually_gt_atTop 0),
      ht, hδ.eventually (gt_mem_nhds (half_pos pi_pos)),
      ((block_upper hu hb hd q).const_mul m).eventually (gt_mem_nhds hz)]
      with n hun hbn htn hδn hn
    refine lt_of_le_of_lt ?_ hn
    rw [mul_left_comm m]
    refine mul_le_mul_of_nonneg_left (blocks_upper (t n) σ hd htn ?_) (by positivity)
    intro U inst c hU s
    rw [hit_prob _ _ (hs s) _ c]
    have hh := (ha 0 d hd.le le_rfl (fun j : U ↦ t n j - c) hU (u n) hun.le).2
      (1 / sqrt (u n)) (by positivity) hδn
    simpa only [blockLaw, zero_add, ← mul_div_assoc, mul_one] using hh
  · intro g hg hgd z hz
    obtain ⟨ρ, ⟨hρ, hρ'⟩, hc⟩ := corr_gap hg
    have hl := ((block_main hu hb hd p g).const_mul m).sub
      ((block_error hu hb hB hd hρ.le hρ').const_mul (m ^ 2))
    rw [mul_zero, sub_zero] at hl
    have hh := (((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp hu).const_div_atTop
      1).const_mul 4
    rw [mul_zero] at hh
    have hh' := hh.const_mul p
    rw [mul_zero] at hh'
    filter_upwards [hu.eventually (eventually_gt_atTop 0), hb.eventually (eventually_gt_atTop 0),
      hm, hh.eventually (gt_mem_nhds (sub_pos.mpr hgd)),
      hh'.eventually (gt_mem_nhds (half_pos pi_pos)), hl.eventually (lt_mem_nhds hz)]
      with n hun hbn hmn hdn hpn hn
    have low := blocks_lower (t n) σ (h := 1 / (u n) ^ 2) hs hi hbn.le hg hgd
      (by positivity) hdn hmn hun.le hρ.le hc
      (lower := p * (d - g) / (2 * π) * exp (-((u n / cos (p * (4 * (1 / (u n) ^ 2)))) ^ 2) / 2))
      (by
        intro f c hf hmesh s
        rw [hit_prob _ _ (hs s) _ c]
        have h := (ha 0 (d - g) (by linarith) (by linarith)
          (fun j ↦ t n (f j) - c) hf (u n) hun.le).1
            (4 * (1 / (u n) ^ 2)) (by positivity) hpn hmesh
        simpa only [blockLaw, zero_add] using h)
    refine lt_of_lt_of_le hn (le_trans ?_ (mul_le_mul_of_nonneg_left low (by positivity)))
    dsimp only [m]
    exact le_of_eq (by ring)

end
end Asymptotics.GenBetaRidge
end
