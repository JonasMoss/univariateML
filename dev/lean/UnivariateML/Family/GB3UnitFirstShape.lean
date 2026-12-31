module

public import UnivariateML.Family.Endpoint2GeneralizedBeta
public import UnivariateML.Family.Kumaraswamy

import Mathlib.Tactic

/-!
# Held endpoint and unit first shape

## Deviations

The uniqueness assertion here covers the unit first shape. The general
positive first-shape case needs a stronger beta curvature estimate and is
`MC2GeneralizedBeta.held_scale_first_shape_unique`.
-/

@[expose] public section

open Set Real

namespace UnivariateML.GB3UnitFirstShape

open Endpoint2GeneralizedBeta (logLik unitData)

private theorem scaled_likelihood {n : ℕ} {x : Fin n → ℝ} {b q a : ℝ}
    (hx : ∀ i, x i ∈ Ioo (0 : ℝ) b) (hb : 0 < b) (hq : 0 < q) :
    logLik x b 1 q a =
      Kumaraswamy.logLik (fun i ↦ x i / b) a q - (n : ℝ) * log b := by
  let u := fun i ↦ x i / b
  have hu (i : Fin n) : u i ∈ Ioo (0 : ℝ) 1 :=
    ⟨div_pos (hx i).1 hb, (div_lt_one hb).mpr (hx i).2⟩
  have hβ : Beta.logBeta (1,q) = -log q := by
    unfold Beta.logBeta Beta.normalizer
    dsimp
    rw [Gamma_one, one_mul, add_comm, Gamma_add_one hq.ne',
      log_div (Gamma_pos_of_pos hq).ne' (mul_ne_zero hq.ne' (Gamma_pos_of_pos hq).ne'),
      log_mul hq.ne' (Gamma_pos_of_pos hq).ne']
    ring
  rw [Kumaraswamy.logLik_eq_sum u hu, ← show (∑ _ : Fin n, log b) = (n : ℝ) * log b by
    simp [nsmul_eq_mul], ← Finset.sum_sub_distrib]
  unfold logLik
  apply Finset.sum_congr rfl
  intro i _
  rw [hβ, unitData]
  change _ = log a + log q + (a-1)*log (u i) + (q-1)*log (1-u i ^ a) - log b
  rw [log_rpow (hu i).1]
  rw [show log (x i) = log (u i) + log b by
    dsimp [u]
    rw [log_div (hx i).1.ne' hb.ne']
    ring]
  ring

/-- On every nonconstant interior sample with unit first shape, the
entire maximizing set is a singleton in upper-shape and power order. -/
theorem held_scale_first_shape_one_unique {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    {b : ℝ} (hx : ∀ i, x i ∈ Ioo (0 : ℝ) b) (hne : ∃ i j, x i ≠ x j) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let F := fun v : ℝ × ℝ ↦ logLik x b 1 v.1 v.2
    ∃ v ∈ D, {w ∈ D | IsMaxOn F D w} = {v} := by
  intro D F
  let i₀ : Fin n := ⟨0,hn⟩
  have hb : 0 < b := (hx i₀).1.trans (hx i₀).2
  let u := fun i ↦ x i / b
  have hu (i : Fin n) : u i ∈ Ioo (0 : ℝ) 1 :=
    ⟨div_pos (hx i).1 hb, (div_lt_one hb).mpr (hx i).2⟩
  have hneq : ∃ i j, u i ≠ u j := by
    obtain ⟨i,j,hij⟩ := hne
    exact ⟨i,j,fun hj ↦ hij ((div_left_inj₀ hb.ne').mp hj)⟩
  let G := fun w : ℝ × ℝ ↦ Kumaraswamy.logLik u w.1 w.2
  obtain ⟨v,⟨hv,hvmax⟩,huniq⟩ := Kumaraswamy.existsUnique_joint hn hu hneq
  have hswap (w : ℝ × ℝ) (hw : w ∈ D) : w.swap ∈ D := ⟨hw.2,hw.1⟩
  have htransfer (w : ℝ × ℝ) (hw : w ∈ D) :
      IsMaxOn F D w ↔ IsMaxOn G D w.swap := by
    constructor
    · intro hm z hz
      have h := hm (hswap z hz)
      change F z.swap ≤ F w at h
      simpa [F, scaled_likelihood hx hb hz.2, scaled_likelihood hx hb hw.1, G,
        sub_le_sub_iff_right] using h
    · intro hm z hz
      have h := hm (hswap z hz)
      change G z.swap ≤ G w.swap at h
      change F z ≤ F w
      rwa [show F z = G z.swap - (n : ℝ) * log b from scaled_likelihood hx hb hz.1,
        show F w = G w.swap - (n : ℝ) * log b from scaled_likelihood hx hb hw.1,
        sub_le_sub_iff_right]
  refine ⟨v.swap, hswap v hv, Set.ext fun w ↦ ?_⟩
  constructor
  · rintro ⟨hw,hm⟩
    change w = v.swap
    have he := huniq w.swap ⟨hswap w hw,(htransfer w hw).mp hm⟩
    simpa using congrArg Prod.swap he
  · intro hw
    change w = v.swap at hw
    subst w
    exact ⟨hswap v hv, (htransfer v.swap (hswap v hv)).mpr (by rw [Prod.swap_swap]; exact hvmax)⟩

end UnivariateML.GB3UnitFirstShape

end
