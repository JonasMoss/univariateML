module

public import Asymptotics.Families.NormalFaceDecision

set_option linter.style.header false

/-! # Attainment of a strict improvement over the normal fit

A fixed improvement gives a positive lower bound on the width of all
trials at least that good. A continuous likelihood on compact boxes away
from zero then attains the full optimum. If the normal wins strictly,
the trial lower bound identifies its value as the unattained supremum.

## Deviations

The compactness hypothesis concerns sets of likelihood values. The result
is deterministic and requires the normal comparison and localization.
-/

@[expose] public section
open Filter Topology Set Real

namespace Asymptotics.NormalFaceFit

variable {n k : ℕ} {x : Fin n → ℝ} {a r b C δ z : ℝ}
  {gain : ℝ → ℝ → ℝ → ℝ} {V : Set ℝ}

/-- At every positive cutoff, compactly cover the values of chart trials
above that cutoff by actual competitor values. -/
def CompactTrials (x : Fin n → ℝ) (a : ℝ) (V : Set ℝ)
    (gain : ℝ → ℝ → ℝ → ℝ) (δ : ℝ) : Prop :=
  ∀ l : ℝ, 0 < l → ∃ K : Set ℝ, IsCompact K ∧ K ⊆ V ∧
    ∀ m s t : ℝ, (a = first x ∨ (a = 0 ∧ m = 0)) → |m| ≤ δ → |s - 1| ≤ δ →
      l ≤ t → t ≤ δ → normal x m s + gain m s t ∈ K

namespace Comparison

variable (h : Comparison x a gain k b C r z δ)
  (hc : Chart x a V gain δ) (hk : 0 < k) (hd : 0 < δ)
include h hc hk hd

theorem approach (hy : Wins x a V) : IsLUB V (best x a) := by
  refine ⟨fun y hmem => (hy y hmem).le, ?_⟩
  intro y hu
  let f (t : ℝ) := t^k * (z - b * t^k) - 4 * C * δ * t^k * (4 * r + t^k)
  have hf : Tendsto f (𝓝[>] 0) (𝓝 0) := by
    have he : f 0 = 0 := by simp [f, zero_pow hk.ne']
    have hf₀ := (show Continuous f by unfold f; fun_prop).continuousWithinAt (x := 0)
      (s := Ioi 0) |>.tendsto
    rwa [he] at hf₀
  have hl : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t := self_mem_nhdsWithin
  have hr : ∀ᶠ t : ℝ in 𝓝[>] 0, t < δ := mem_nhdsWithin_of_mem_nhds (gt_mem_nhds hd)
  apply sub_nonneg.mp
  apply le_of_tendsto hf
  filter_upwards [hl,hr] with t ht ht'
  have H := hu (hc.trial _ _ h.normal_fit.1 ht ht'.le)
  apply (h.trial ht ht'.le).trans
  unfold excess best
  linarith

theorem attain (hK : CompactTrials x a V gain δ) (hy : ∃ y ∈ V, best x a < y) :
    ∃ y, IsGreatest V y := by
  obtain ⟨y,hy,hgt⟩ := hy
  obtain ⟨hv,he,ha,hs⟩ := h.normal_fit
  have hlo : normal x 0 1 ≤ best x a := by
    have h₀ := loss (m := 0) (h.center.imp_right fun ha => ⟨ha, rfl⟩) hv he one_pos
    unfold best
    nlinarith [sq_nonneg (0-a), sq_nonneg (1-scale x a)]
  let f (t : ℝ) := t^k * (z - b * t^k) + 4 * C * δ * t^k * (4 * r + 4 * δ + t^k)
  have hf : Continuous f := by unfold f; fun_prop
  have hzero : f 0 < y - best x a := by simpa [f, zero_pow hk.ne'] using sub_pos.mpr hgt
  obtain ⟨l,hl,hl'⟩ := Metric.eventually_nhds_iff.mp
    (hf.continuousAt.eventually (gt_mem_nhds hzero))
  obtain ⟨K, hcomp, hsub, hcover⟩ := hK l hl
  have hmem : ∀ w ∈ V, y ≤ w → w ∈ K := by
    intro w hw hyw
    obtain ⟨m,s,t,hm,h₁,h₂,ht,h₃,rfl⟩ :=
      hc.localize w hw (hlo.trans (hgt.le.trans hyw))
    refine hcover _ _ _ hm h₁ h₂ ?_ h₃
    by_contra! ht'
    have hf' := hl' (y := t) (by simpa [Real.dist_eq,abs_of_pos ht] using ht')
    have hsum : |m-a| + |s-scale x a| ≤ 4 * δ := by
      have hma := abs_sub m a
      linarith [abs_sub_le s 1 (scale x a),abs_sub_comm (scale x a) 1,h.small]
    have hC := h.constant_pos
    have H := h.upper hm h₁ h₂ ht h₃
    unfold BoundaryQuadratic.Upper excess at H
    unfold f best at hf'
    nlinarith only [hf', hyw, H, sq_nonneg (|m-a| + |s-scale x a|),
      mul_le_mul_of_nonneg_left hsum (show 0 ≤ 4 * C * δ * t^k by positivity)]
  have hy' := hmem y hy le_rfl
  obtain ⟨w,hw,hmax⟩ := hcomp.exists_isMaxOn ⟨y,hy'⟩ continuousOn_id
  refine ⟨w,hsub hw,?_⟩
  intro v hv'
  rcases le_total y v with H | H
  · exact hmax (hmem v hv' H)
  · exact H.trans (hmax hy')

end Comparison
end Asymptotics.NormalFaceFit
