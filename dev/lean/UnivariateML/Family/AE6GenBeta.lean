module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.AE3GenBeta
public import UnivariateML.Family.Endpoint2GeneralizedBetaJoint

set_option linter.style.header false

/-! Held second-shape generalized beta on the physical endpoint chart.

## Deviations

The subunit spike, constant collapse, full unit ridge and strict-chart
almost-everywhere singleton are joined here. The necessary and sufficient
stationary height comparison against the optimized shifted gamma and
moving power is `GB3HeldScaleShape2.held_shape2_criterion`. The corresponding
off-null face comparisons remain open.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.AE6GenBeta

noncomputable section

variable {n : ℕ}

private def coords : (Fin 3 → ℝ) ≃ (ℝ × ℝ × ℝ) where
  toFun p := (p 2, p 0, p 1)
  invFun p := ![p.2.1, p.2.2, p.1]
  left_inv p := by funext i; fin_cases i <;> rfl
  right_inv _ := rfl

private theorem logLik_eq {w : Fin n → ℕ} {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {b p q c : ℝ} (hb : 0 < b) :
    AE3WeightedChart.likelihood (AE3GenBeta.movingDensity q) (fun _ ↦ 0) w
      (coords.symm (b,p,c)) x = Endpoint2GeneralizedBeta.logLik (expanded w x) b p q c := by
  let f (t : ℝ) := AE3GenBeta.movingDensity q (coords.symm (b,p,c), t)
  rw [AE3WeightedChart.likelihood]
  simp only [zero_add]
  rw [← AE6Counts.sum_expanded w x f]
  unfold Endpoint2GeneralizedBeta.logLik
  apply Finset.sum_congr rfl
  intro j _
  let y := expanded w x j
  have hy : 0 < y := hx _
  have hr := div_pos hy hb
  change f y = log c - log y - Beta.logBeta (p,q) + p * log ((y / b) ^ c) +
    (q - 1) * log (1 - (y / b) ^ c)
  simp only [f, AE3GenBeta.movingDensity, ExpSumSeparation.genbetaKernel]
  have h0 : coords.symm (b,p,c) 0 = p := rfl
  have h1 : coords.symm (b,p,c) 1 = c := rfl
  have h2 : coords.symm (b,p,c) 2 = b := rfl
  simp only [h0, h1, h2]
  rw [rpow_def_of_pos hr, mul_comm (log (y / b)) c, log_exp, log_div hy.ne' hb.ne']
  ring

private theorem winner {w : Fin n → ℕ} {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {M q : ℝ} (hq : 1 < q) (hle : ∀ i, x i ≤ M) (htop : ∃ i, x i = M)
    (v : ℝ × ℝ × ℝ) :
    let D := Ioi M ×ˢ Beta.domain
    let L := fun a : ℝ × ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik (expanded w x) a.1 a.2.1 q a.2.2
    UniqueAE.Winner (AE3WeightedChart.domain (AE3GenBeta.movingSupport q))
      (AE3WeightedChart.likelihood (AE3GenBeta.movingDensity q) (fun _ ↦ 0) w) x (coords.symm v) ↔
      v ∈ D ∧ IsMaxOn L D v := by
  intro D L
  obtain ⟨i, hi⟩ := htop
  apply AE6Counts.winner_equiv coords id strictMono_id _ _ v
  · intro a
    change (∀ j, 0 < a.2.1 ∧ 0 < a.2.2 ∧ 0 < x j ∧ x j < a.1 ∧ 1 < q) ↔ _
    exact ⟨fun h ↦ ⟨hi ▸ (h i).2.2.2.1, (h i).1, (h i).2.1⟩,
      fun h j ↦ ⟨h.2.1, h.2.2, hx j, (hle j).trans_lt h.1, hq⟩⟩
  · intro a ha
    exact logLik_eq hx ((hx i).trans_le ((hle i).trans ha.1.le))

/-- With upper beta shape fixed, subunit shape gives an unbounded endpoint
spike and unit shape gives the entire included endpoint ridge. At
superunit shape, finite maxima on the strict physical chart are unique
almost everywhere at seven free levels. -/
theorem held_shape2 (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {q : ℝ}
    (_hq : 0 < q) :
    (∀ x : Fin n → ℝ, (∀ i, 0 < x i) → ∀ M, (∀ i, x i ≤ M) → (∃ i, x i = M) →
      let z := expanded w x
      let L := fun v : ℝ × ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik z v.1 v.2.1 q v.2.2
      (q < 1 → ¬ BddAbove (L '' (Ioi M ×ˢ Beta.domain))) ∧
      ((∀ i, x i = M) → ¬ BddAbove (L '' (Ioi M ×ˢ Beta.domain))) ∧
      (q = 1 → (∃ i, x i < M) → ∀ p ∈ Ici M ×ˢ Beta.domain,
        IsMaxOn L (Ici M ×ˢ Beta.domain) p ↔ p.1 = M ∧
          p.2.1 * p.2.2 = (Fintype.card (Σ i, Fin (w i)) : ℝ) /
            Endpoint2GeneralizedBeta.logDistanceSum z M) ∧
      (1 < q → (∃ i, x i < M) → ∀ p > 0,
        let D := Ioi (0 : ℝ) ×ˢ Ioi M
        let K := fun u : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik z u.2 p q u.1
        ∃! u, u ∈ D ∧ IsMaxOn K D u)) ∧
    (1 < q → 7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (∀ i, 0 < x i) → ∀ M, (∀ i, x i ≤ M) → (∃ i, x i = M) →
      let z := expanded w x
      let D := Ioi M ×ˢ Beta.domain
      let L := fun v : ℝ × ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik z v.1 v.2.1 q v.2.2
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ ∃ p ∈ D, IsMaxOn L D p) ∧
    (∀ p ∈ Ici (1 : ℝ) ×ˢ Beta.domain,
      let x : Fin 2 → ℝ := ![1/2, 1]
      IsMaxOn (fun v : ℝ × ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x v.1 v.2.1 1 v.2.2)
        (Ici 1 ×ˢ Beta.domain) p ↔ p.1 = 1 ∧ p.2.1 * p.2.2 = 2 / log 2) := by
  refine ⟨?_, ?_, Endpoint2GeneralizedBeta.free_endpoint_two_point_ridge⟩
  · intro x hx M hle htop z L
    have hN := AE6Counts.expanded_card_pos hw hn
    have hp (i) : 0 < z i := hx _
    have hze : ∃ i, z i = M := (AE6Counts.exists_expanded_iff hw x (· = M)).mpr htop
    have hzle (i) : z i ≤ M := hle _
    have hM : 0 < M := (hx ⟨0, hn⟩).trans_le (hle ⟨0, hn⟩)
    refine ⟨?_, ?_, ?_, ?_⟩
    · intro hq ⟨A, hA⟩
      have ht := Endpoint2GeneralizedBeta.endpoint_spike hp hzle hze
        (p := 1) hq (c := 1) one_pos
      have hwin : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t ∧ t < 1 :=
        (show ∀ᶠ t : ℝ in 𝓝[>] 0, t ∈ Ioi 0 from self_mem_nhdsWithin).and
          (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one))
      obtain ⟨t, ⟨htpos, htlt⟩, hgt⟩ :=
        (hwin.and (ht.eventually (eventually_gt_atTop A))).exists
      have hb : M < M / (1-t) := by
        apply (lt_div_iff₀ (sub_pos.mpr htlt)).mpr
        nlinarith [mul_pos hM htpos]
      have hg : A < L (M / (1-t), 1, 1) := by simpa only [inv_one, rpow_one] using hgt
      exact hg.not_ge (hA (mem_image_of_mem L (show (_, _, _) ∈ Ioi M ×ˢ Beta.domain from
        ⟨hb, one_pos, one_pos⟩)))
    · intro he ⟨A, hA⟩
      have hz : z = fun _ ↦ M := funext fun _ ↦ he _
      have ht := Endpoint2GeneralizedBeta.constant_sample_free_power_path hN hM 1 q
      obtain ⟨c, hc, hgt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
        (ht.eventually (eventually_gt_atTop A))).exists
      have hb : M < M * exp c⁻¹ := by
        simpa only [mul_one] using
          mul_lt_mul_of_pos_left (one_lt_exp_iff.mpr (inv_pos.mpr hc)) hM
      have hf : A < L (M * exp c⁻¹, 1, c) := by simpa only [L, hz] using hgt
      exact hf.not_ge (hA (mem_image_of_mem L (show (_, _, _) ∈ Ioi M ×ˢ Beta.domain from
        ⟨hb, one_pos, hc⟩)))
    · rintro rfl hne p hp'
      exact Endpoint2GeneralizedBeta.free_endpoint_ridge hN hp hzle
        ((AE6Counts.exists_expanded_iff hw x (· < M)).mpr hne) p hp'
    · intro hq hne p hp'
      exact Endpoint2GeneralizedBetaJoint.fixed_shapes_joint_regular hN hp hzle hze
        ((AE6Counts.exists_expanded_iff hw x (· < M)).mpr hne) hp' hq
  · intro hq hseven
    filter_upwards [AE3GenBeta.held_shape2_ae_unique q hseven w hw] with x hu hx M hle htop z D L
    have ht := winner (w := w) hx hq hle htop
    exact AE6Counts.existsUnique_iff_exists fun p r hp hr ↦
      coords.symm.injective (hu _ _ ((ht p).mpr hp) ((ht r).mpr hr))

end

end UnivariateML.AE6GenBeta

end
