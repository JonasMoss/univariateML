module

public import UnivariateML.Family.Base7bDGamma

import Mathlib.Tactic

set_option linter.style.header false

/-!
## Deviations

The finite-list characterization below assumes analyticity and compact
confinement of stationary shapes. The conditional maximization and the
constant and adjacent-cell exclusion use the discretized gamma likelihood.
-/

@[expose] public section

namespace UnivariateML.D7DGamma

open Set Filter Real Discrete3DGamma
open scoped Topology

/-- In the attained branch, an analytic profile with confined stationary
shapes gives a finite list. Retain every highest candidate and restore
its uniquely fitted rate. -/
theorem all_free_maximizers_of_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (R : ℝ → ℝ)
    (hR : (∃ i j, x i + 1 < x j) → ∀ a > 0,
      R a ∈ Ioi 0 ∧ IsMaxOn (likelihood x a) (Ioi 0) (R a))
    (hscore : (∃ i j, x i + 1 < x j) →
      let P := fun a ↦ likelihood x a (R a)
      AnalyticOnNhd ℝ (deriv P) (Ioi 0) ∧
        (∃ t > 0, deriv P t ≠ 0) ∧
        ∃ l > 0, ∃ u, ∀ t > 0, deriv P t = 0 → t ∈ Icc l u) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ likelihood x q.1 q.2
    let P := fun a ↦ likelihood x a (R a)
    (¬ (∃ i j, x i + 1 < x j) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∃ i j, x i + 1 < x j) →
      ∃ C : Set ℝ, C.Finite ∧
        ∀ q, (q ∈ D ∧ IsMaxOn L D q) ↔
          q.1 ∈ C ∧ q.2 = R q.1 ∧ IsMaxOn P C q.1) := by
  intro D L P
  have H := AllFreeDGamma.all_free_exists_iff hn x
  refine ⟨?_, ?_⟩
  · rintro h ⟨⟨a,r⟩,ha,hm⟩
    exact h (H.mp ⟨a,ha.1,r,ha.2,fun b hb t ht ↦ hm (a := (b,t)) (show (b,t) ∈ D from ⟨hb,ht⟩)⟩)
  · intro h
    obtain ⟨a,ha,r,hr,hm⟩ := H.mpr h
    obtain ⟨han,hne,l,hl,u,hcut⟩ := hscore h
    have hprof (b : ℝ) (hb : 0 < b) := hR h b hb
    have hpos : ∃ i, 0 < x i := by
      obtain ⟨i,j,hij⟩ := h
      exact ⟨j,by omega⟩
    have hfit : ∃ b ∈ Ioi 0, IsMaxOn P (Ioi 0) b := by
      refine ⟨a,ha,fun b hb ↦ ?_⟩
      exact (hm b hb (R b) (hprof b hb).1).trans ((hprof a ha).2 hr)
    have hC := Base7DGamma.finite_profile_candidates P hl han hne hcut hfit
    refine ⟨_,hC.1,fun q ↦ ⟨?_,?_⟩⟩
    · rintro ⟨hq,hqmax⟩
      have hs : IsMaxOn (likelihood x q.1) (Ioi 0) q.2 :=
        fun t ht ↦ hqmax (a := (q.1,t)) (show (q.1,t) ∈ D from ⟨hq.1,ht⟩)
      obtain ⟨t,_,hu⟩ := held_shape hpos hq.1
      have he := (hu q.2 ⟨hq.2,hs⟩).trans (hu (R q.1) (hprof q.1 hq.1)).symm
      have hp : IsMaxOn P (Ioi 0) q.1 := by
        intro b hb
        have hh := hqmax (a := (b,R b)) (show (b,R b) ∈ D from ⟨hb,(hprof b hb).1⟩)
        simpa [L,P,he] using hh
      exact ⟨((hC.2 q.1).mp ⟨hq.1,hp⟩).1,he,((hC.2 q.1).mp ⟨hq.1,hp⟩).2⟩
    · rintro ⟨hc,he,hcm⟩
      obtain ⟨hq,hqmax⟩ := (hC.2 q.1).mpr ⟨hc,hcm⟩
      have hr' : q.2 ∈ Ioi (0 : ℝ) := by rw [he]; exact (hprof q.1 hq).1
      refine ⟨⟨hq,hr'⟩,fun t ht ↦ ?_⟩
      change likelihood x t.1 t.2 ≤ likelihood x q.1 q.2
      rw [he]
      exact ((hprof t.1 ht.1).2 ht.2).trans (hqmax ht.1)

/-- For each fixed strictly interior zero fraction, the proposed
two-cell trace bound tends to that fraction as the positive cell diverges,
and is therefore eventually below one. This is an arithmetic bound. -/
theorem two_cell_trace_limit {w : ℝ} (hw : w ∈ Ioo 0 1) :
    let m := fun K : ℕ ↦ (1 - w) * (K : ℝ)
    let δ := fun K ↦ log (w + m K) - (1 - w) * log (K : ℝ)
    let A := fun K ↦ 1 / δ K
    let B := fun K : ℕ ↦ max |1 / (K : ℝ) - 1 / (m K + 1)|
      |1 / ((K : ℝ) + 1) - 1 / m K|
    let G := fun K ↦ (1 + (1 + A K)⁻¹ ^ 2) / 2
    let T := fun K ↦ (w + (A K ^ 2 / 4) * (1 - w) * B K ^ 2) / G K +
      A K / (4 * m K ^ 2)
    Tendsto T atTop (𝓝 w) ∧ ∀ᶠ K in atTop, T K < 1 := by
  intro m δ A B G T
  have hw' : 0 < 1-w := sub_pos.mpr hw.2
  have hK : Tendsto (fun k : ℕ ↦ (k : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  have hm : Tendsto m atTop atTop := hK.const_mul_atTop hw'
  have hδ : Tendsto δ atTop atTop := by
    apply tendsto_atTop_mono' atTop ?_
      (((tendsto_log_atTop.comp hK).const_mul_atTop hw.1).atTop_add
        (tendsto_const_nhds (x := log (1-w))))
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with k hk
    have hk' : 0 < (k : ℝ) := Nat.cast_pos.mpr hk
    have hlog := log_le_log (mul_pos hw' hk')
      (show (1-w)*(k : ℝ) ≤ w+m k from le_add_of_nonneg_left hw.1.le)
    rw [log_mul hw'.ne' hk'.ne'] at hlog
    dsimp [δ]
    linarith
  have hA : Tendsto A atTop (𝓝 0) := by
    simpa [A, one_div, Function.comp_def] using tendsto_inv_atTop_zero.comp hδ
  have hK' : Tendsto (fun k : ℕ ↦ (k : ℝ)+1) atTop atTop :=
    hK.atTop_add (tendsto_const_nhds (x := (1 : ℝ)))
  have hm' : Tendsto (fun k ↦ m k+1) atTop atTop :=
    hm.atTop_add (tendsto_const_nhds (x := (1 : ℝ)))
  have hB : Tendsto B atTop (𝓝 0) := by
    have h₁ := ((tendsto_inv_atTop_zero.comp hK).sub (tendsto_inv_atTop_zero.comp hm')).abs
    have h₂ := ((tendsto_inv_atTop_zero.comp hK').sub (tendsto_inv_atTop_zero.comp hm)).abs
    simpa [B,one_div] using h₁.max h₂
  have hG : Tendsto G atTop (𝓝 1) := by
    have h₁ := ((hA.const_add (1 : ℝ)).inv₀ (by norm_num)).pow 2
    simpa [G] using (h₁.const_add 1).div_const 2
  have hI : Tendsto (fun k ↦ (m k)⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero.comp hm
  have hleft := ((((hA.pow 2).div_const 4).mul_const (1-w)).mul (hB.pow 2)).const_add w
  have hright := (hA.mul ((hI.pow 2).div_const 4))
  have hT : Tendsto T atTop (𝓝 w) := by
    have H := (hleft.div hG one_ne_zero).add hright
    convert H using 1
    · ext k
      simp [T, inv_pow]
      ring
    · simp
  exact ⟨hT,hT.eventually_lt tendsto_const_nhds hw.2⟩

end UnivariateML.D7DGamma
end
