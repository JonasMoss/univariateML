module

public import UnivariateML.Family.J4GPD

set_option linter.style.header false

/-! The held-shape failure and attainment criterion for generalized Pareto. -/

@[expose] public section

namespace UnivariateML.MC3GPD

open Set Filter Real GPD LocScaleGPD
open scoped Topology

private theorem reference_path {n : ℕ} (x : Fin n → ℝ) {j : Fin n}
    (hj : ∀ k, x k ≤ x j) {m ξ : ℝ} (hm : ∀ k, m < x k) (hξ : ξ < -1) :
    let s := fun t : ℝ ↦ -ξ * (x j - m) + exp (-t)
    (∀ t, s t ∈ scaleDomain (fun k ↦ x k - m) ξ) ∧
    Tendsto s atTop (𝓝 (-ξ * (x j - m))) ∧
    Tendsto (fun t ↦ m - s t / ξ) atTop (𝓝 (x j)) ∧
    Tendsto (fun t ↦ logLik (fun k ↦ x k - m) (s t) ξ) atTop atTop := by
  intro s
  let c := -ξ * (x j - m)
  let p := 1 + 1 / ξ
  have hc : 0 < c := mul_pos (by linarith) (sub_pos.mpr (hm j))
  have hξ₀ : ξ ≠ 0 := by linarith
  have hξ₁ : ξ ≠ -1 := by linarith
  have hp : 0 < p := by
    have h : -1 < 1 / ξ := (lt_div_iff_of_neg (by linarith : ξ < 0)).mpr (by linarith)
    dsimp [p]
    linarith
  have hs (t : ℝ) : 0 < s t := hc.trans_le (le_add_of_nonneg_right (exp_pos _).le)
  have hsupport (t : ℝ) (k : Fin n) : 0 < s t + ξ * (x k - m) := by
    have h := mul_le_mul_of_nonpos_left (sub_le_sub_right (hj k) m) (by linarith : ξ ≤ 0)
    dsimp [s]
    linarith [exp_pos (-t)]
  have hscale : Tendsto s atTop (𝓝 c) := by
    simpa [s, c] using tendsto_exp_neg_atTop_nhds_zero.const_add c
  refine ⟨fun t ↦ ⟨hs t, fun k ↦ ⟨sub_nonneg.mpr (hm k).le,
    by simpa only [ite_eq_right hξ₁] using hsupport t k⟩⟩, hscale, ?_, ?_⟩
  · have he : m - c / ξ = x j := by dsimp [c]; field_simp; ring
    rw [← he]
    exact tendsto_const_nhds.sub (hscale.div_const ξ)
  · have hsrc : Tendsto (fun t : ℝ ↦ p * t +
        (p * log c - (n : ℝ) * log (c + 1))) atTop atTop :=
      tendsto_atTop_add_const_right _ _ (Filter.Tendsto.const_mul_atTop hp tendsto_id)
    refine tendsto_atTop_mono' _ ?_ hsrc
    filter_upwards [eventually_ge_atTop (0 : ℝ)] with t ht
    have hloglo := log_le_log hc (show c ≤ s t from le_add_of_nonneg_right (exp_pos _).le)
    have hloghi := log_le_log (hs t) (show s t ≤ c + 1 from
      add_le_add_right (exp_le_one_iff.mpr (neg_nonpos.mpr ht)) c)
    have he (k : Fin n) :
        1 + ξ * ((x k - m) / s t) = (s t + ξ * (x k - m)) / s t := by
      field_simp [(hs t).ne']
    have hLL : logLik (fun k ↦ x k - m) (s t) ξ =
        (n : ℝ) * (-log (s t)) +
          ∑ k, -(p * log (1 + ξ * ((x k - m) / s t))) := by
      simp only [logLik, logDensity, logRatio, ite_eq_right hξ₀, sub_eq_add_neg,
        Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
        nsmul_eq_mul, p]
      congr 1
      apply Finset.sum_congr rfl
      intro k _
      field_simp [(hs t).ne']
      ring
    classical
    rw [hLL, ← Finset.sum_erase_add _ _ (Finset.mem_univ j), he j,
      show s t + ξ * (x j - m) = exp (-t) by dsimp [s]; ring,
      log_div (exp_ne_zero _) (hs t).ne', log_exp]
    have hrest : 0 ≤ ∑ k ∈ Finset.univ.erase j,
        -(p * log (1 + ξ * ((x k - m) / s t))) := by
      apply Finset.sum_nonneg
      intro k _
      apply neg_nonneg.mpr
      apply mul_nonpos_of_nonneg_of_nonpos hp.le
      apply log_nonpos
      · rw [he]
        exact (div_pos (hsupport t k) (hs t)).le
      · have h := mul_nonpos_of_nonpos_of_nonneg (by linarith : ξ ≤ 0)
          (div_nonneg (sub_nonneg.mpr (hm k).le) (hs t).le)
        linarith
    have hn' : (0 : ℝ) ≤ n := by positivity
    nlinarith only [hrest, mul_le_mul_of_nonneg_left hloglo hp.le,
      mul_le_mul_of_nonneg_left hloghi hn']

/-- The three fitted-branch collapse cases, the subuniform interior
divergence at any strictly lower threshold, and the exact converse. -/
theorem held_shape_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {i j : Fin n}
    (hi : ∀ k, x i ≤ x k) (hj : ∀ k, x k ≤ x j) (ξ : ℝ) :
    let y := fun k ↦ x k - x i
    let D := {z : ℝ × ℝ | z.2 ∈ scaleDomain (fun k ↦ x k - z.1) ξ}
    let L := fun z : ℝ × ℝ ↦ logLik (fun k ↦ x k - z.1) z.2 ξ
    let A := collapseExponent y ξ
    let H := ∑ k, if y k = 0 then (0 : ℝ) else -(1 + 1 / ξ) * log (ξ * y k)
    ((∀ k, x k = x i) → (∀ s > 0, (x i, s) ∈ D) ∧
      Tendsto (fun s ↦ L (x i, s)) (𝓝[>] 0) atTop) ∧
    (0 < ξ → A < 0 → (∀ s > 0, (x i, s) ∈ D) ∧
      Tendsto (fun s ↦ L (x i, s)) (𝓝[>] 0) atTop) ∧
    (x i < x j → 0 < ξ → A = 0 → IsLUB (L '' D) H ∧
      (∀ z ∈ D, L z < H) ∧ Tendsto (fun s ↦ L (x i, s)) (𝓝[>] 0) (𝓝 H)) ∧
    (ξ < -1 → ∀ m < x i,
      let s := fun t : ℝ ↦ -ξ * (x j - m) + exp (-t)
      (∀ t, (m, s t) ∈ D) ∧ Tendsto s atTop (𝓝 (-ξ * (x j - m))) ∧
      Tendsto (fun t ↦ m - s t / ξ) atTop (𝓝 (x j)) ∧
      Tendsto (fun t ↦ L (m, s t)) atTop atTop) ∧
    ((¬ ∃ z ∈ D, IsMaxOn L D z) ↔
      ξ < -1 ∨ x i = x j ∨ (0 < ξ ∧ A ≤ 0)) := by
  intro y D L A H
  obtain ⟨hc, hd, hz, _⟩ := J4GPD.held_shape hn x hi ξ
  refine ⟨fun h ↦ ⟨?_, hc h⟩, fun hξ hA ↦ ⟨?_, hd hξ hA⟩,
    fun hspan hξ hA ↦ ?_, fun hξ m hm ↦ reference_path x hj (fun k ↦ hm.trans_le (hi k)) hξ,
    ?_⟩
  · intro s hs
    change s ∈ scaleDomain y ξ
    rw [show y = fun _ ↦ 0 from funext fun k ↦ sub_eq_zero.mpr (h k)]
    exact (constant_fixed_shape_collapse hn ξ).1 s hs
  · intro s hs
    exact ⟨hs, fun k ↦ ⟨sub_nonneg.mpr (hi k), by
      rw [ite_eq_right (by linarith : ξ ≠ -1)]
      exact add_pos_of_pos_of_nonneg hs (mul_nonneg hξ.le (sub_nonneg.mpr (hi k)))⟩⟩
  · obtain ⟨hb, ht, hl⟩ := hz ⟨j, hspan⟩ hξ hA
    have he : L '' D = {v | ∃ m s, s ∈ scaleDomain (fun k ↦ x k - m) ξ ∧
        v = logLik (fun k ↦ x k - m) s ξ} := by
      ext v
      exact ⟨fun ⟨z, hs, hv⟩ ↦ ⟨z.1, z.2, hs, hv.symm⟩,
        fun ⟨m, s, hs, hv⟩ ↦ ⟨(m,s), hs, hv.symm⟩⟩
    exact ⟨by rwa [he], fun z hz ↦ ht _ ⟨z.1, z.2, hz, rfl⟩, hl⟩
  · have hfit : (∃ z ∈ D, IsMaxOn L D z) ↔
        -1 ≤ ξ ∧ x i < x j ∧ (ξ ≤ 0 ∨ 0 < A) := by
      rw [← (held_shape_finite_criterion hn x hi hj ξ).1]
      exact ⟨fun ⟨z, hz, h⟩ ↦ ⟨z, hz, fun m s hs ↦ h (show (m,s) ∈ D from hs)⟩,
        fun ⟨z, hz, h⟩ ↦ ⟨z, hz, fun w hw ↦ h w.1 w.2 hw⟩⟩
    rw [hfit]
    constructor
    · intro hnfit
      by_cases hξ : ξ < -1
      · exact Or.inl hξ
      by_cases hspan : x i = x j
      · exact Or.inr (Or.inl hspan)
      have hlt := lt_of_le_of_ne (hi j) hspan
      have hp : 0 < ξ := lt_of_not_ge (fun h ↦ hnfit ⟨le_of_not_gt hξ, hlt, Or.inl h⟩)
      have hA : A ≤ 0 := le_of_not_gt (fun h ↦ hnfit ⟨le_of_not_gt hξ, hlt, Or.inr h⟩)
      exact Or.inr (Or.inr ⟨hp, hA⟩)
    · rintro (hξ | hspan | ⟨hξ, hA⟩) ⟨hξ', hspan', hgood⟩
      · exact hξ.not_ge hξ'
      · exact hspan'.ne hspan
      · exact hgood.elim hξ.not_ge hA.not_gt

end UnivariateML.MC3GPD
end
