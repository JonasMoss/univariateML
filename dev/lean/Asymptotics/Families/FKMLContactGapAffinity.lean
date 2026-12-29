module

public import Asymptotics.Families.FKMLContactGapAffinityCDF
public import Asymptotics.Families.FKMLContactDetect
import all Asymptotics.Families.FKMLFractionalAffinity
import Mathlib.Tactic

set_option linter.style.header false

/-! # Local quadratic affinity deficit at an FKML contact, issue #142

Any sequence violating the bound has a subsequence with a limiting
unit direction. Every interior CDF probe has zero derivative in that
direction, contradicting identification by the physical quantiles.
-/

public section
noncomputable section
open Set Filter Topology MeasureTheory Real Asymptotics.AffinityWindow
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

theorem affinity_deficit {t : ℝ} (ht : t ∈ Ico (-1:ℝ) 1) :
    ∃ c > (0:ℝ), ∀ᶠ q in 𝓝 (trueParam 1 t), q ∈ domain →
      (∫ x, rootRatio density (trueParam 1 t) q x ∂Strong.law (trueParam 1 t)) ≤
        1-c*‖q-trueParam 1 t‖^2 := by
  by_contra! h
  let p := trueParam 1 t
  have hp : p ∈ domain := ⟨one_pos,⟨by norm_num [p,trueParam],le_rfl⟩,ht.1,ht.2.le⟩
  let e := fun n : ℕ ↦ ((n : ℝ) + 1)⁻¹
  have he : Tendsto e atTop (𝓝 0) :=
    (tendsto_atTop_add_const_right _ 1 tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hz : 0 ≤ affinityLoss p p := by
    have hu := cdf_deficit hp hp 0
    rw [sub_self] at hu
    linarith
  have bad (n : ℕ) : ∃ q : Chart, dist q p < e n ∧ q ∈ domain ∧
      affinityLoss p q < (e n ^ 2 / 8) * ‖q - p‖ ^ 2 := by
    have hn : 0 < e n := by unfold e; positivity
    obtain ⟨q, ⟨hmem,hq⟩, hq'⟩ := ((h (e n ^ 2 / 8) (by positivity)).and_eventually
      (Metric.ball_mem_nhds p hn)).exists
    exact ⟨q,hq',hmem,by unfold affinityLoss p; linarith only [hq]⟩
  choose Q hQ hmem hbad using bad
  have hq : Tendsto Q atTop (𝓝 p) := by
    rw [Metric.tendsto_nhds]
    exact fun ε hε ↦ (he.eventually (gt_mem_nhds hε)).mono fun n hn ↦ (hQ n).trans hn
  let V (n : ℕ) := ‖Q n - p‖⁻¹ • (Q n - p)
  have hs (n) : V n ∈ Metric.sphere (0 : Chart) 1 := by
    have hn : Q n - p ≠ 0 := by
      intro hh
      have hh' := hbad n
      rw [hh, norm_zero, zero_pow (by decide : (2 : ℕ) ≠ 0), mul_zero, sub_eq_zero.mp hh] at hh'
      exact hz.not_gt hh'
    rw [Metric.mem_sphere, dist_zero_right]
    simpa using norm_smul_inv_norm (𝕜 := ℝ) hn
  obtain ⟨v, hv, φ, hφ, hlim⟩ := (isCompact_sphere (0 : Chart) 1).tendsto_subseq hs
  have hv0 : v = 0 := by
    apply physical_detect ht
    intro u hu
    have hd := physical_diff t hu
    have hh := vanish (cdfProbe_deriv hd hu) (hq.comp hφ.tendsto_atTop)
      hlim (he.comp hφ.tendsto_atTop)
    have heq : (jac 1 t u)⁻¹ * fderiv ℝ (fun q ↦ physical q u) p v = 0 := by
      apply hh
      filter_upwards [(hq.comp hφ.tendsto_atTop).eventually (cdfProbe_bound hp hd hu)] with n hn
      apply (hn (hmem _)).trans_lt
      simp only [Function.comp_apply]
      unfold p at *
      linarith only [hbad (φ n)]
    exact (mul_eq_zero.mp heq).resolve_left (inv_ne_zero (jac_pos one_pos hu).ne')
  simp [hv0] at hv

end Asymptotics.FKMLContact
