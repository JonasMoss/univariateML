module

public import UnivariateML.Family.AE3GB2
public import UnivariateML.Family.JoinsBurr
public import UnivariateML.Family.JoinsBurrTransfers
public import UnivariateML.Generic.AE6Counts

set_option linter.style.header false

/-!
# Fixed-count unrestricted Burr-type likelihoods

## Deviations

The joins retain the exact weak face comparisons. Off-null separation from
the face heights is open. The exact replicated finite/finite crossing is in
`BW1Joined.burr_all_free`, `BW1Joined.invburr_all_free` and
`BW1Joined.pareto4_held_min`.
-/

@[expose] public section

namespace UnivariateML.AE9BurrFree

open Set MeasureTheory Real UnivariateML.BurrFree

noncomputable section

variable {n : ℕ}

private def chart (v : ℝ × ℝ × ℝ) : AE3GB2.Parameters := (v.1, v.2.1, 1, v.2.2)

private def invChart (v : ℝ × ℝ × ℝ) : AE3GB2.Parameters := (1, v.2.1, v.1, v.2.2)

private theorem beta_one {k : ℝ} (hk : 0 < k) : Beta.logBeta (k, 1) = -log k := by
  unfold Beta.logBeta Beta.normalizer
  change log (Gamma k * Gamma 1 / Gamma (k + 1)) = -log k
  rw [Gamma_one, mul_one, Gamma_add_one hk.ne', log_div (Gamma_pos_of_pos hk).ne'
    (mul_pos hk (Gamma_pos_of_pos hk)).ne', log_mul hk.ne' (Gamma_pos_of_pos hk).ne']
  ring

private theorem beta_one_left {k : ℝ} (hk : 0 < k) : Beta.logBeta (1, k) = -log k := by
  rw [← beta_one hk]
  unfold Beta.logBeta Beta.normalizer
  simp only [mul_comm (Gamma 1), add_comm (1 : ℝ)]

private theorem burrHeight (w : Fin n → ℕ) (x : Fin n → ℝ) (m : ℝ)
    (v : ℝ × ℝ × ℝ) (hv : v ∈ physicalDomain) (hx : ∀ i, m < x i) :
    AE3GB2.likelihood m chart w v x =
      ShapeFacesParetoIV.logLik (AE5Lomax.expanded w x) m v.1 v.2.1 v.2.2 := by
  rw [ShapeFacesParetoIV.logLik_excess]
  unfold Transfer.Burr.logLik
  change _ = ∑ i, Transfer.Burr.logDensity v.2.1 v.1 v.2.2
    (AE5Lomax.expanded w x i - m)
  rw [AE6Counts.sum_expanded w x (fun t ↦ Transfer.Burr.logDensity v.2.1 v.1 v.2.2 (t-m))]
  unfold AE3GB2.likelihood
  apply Finset.sum_congr rfl
  intro i _
  have ht := sub_pos.mpr (hx i)
  have hs := hv.2.2
  simp only [ExpSumSeparation.gb2Kernel, Transfer.Burr.logDensity, beta_one_left hv.1]
  rw [rpow_def_of_pos (div_pos ht hs), log_div ht.ne' (ne_of_gt hs),
    log_div (ne_of_gt hs) ht.ne', ← exp_add]
  rw [show -v.2.1 * log v.2.2 + v.2.1 * log (x i-m) =
      (log (x i-m) - log v.2.2) * v.2.1 by ring]
  ring

private theorem invHeight (w : Fin n → ℕ) (x : Fin n → ℝ)
    (v : ℝ × ℝ × ℝ) (hv : v ∈ physicalDomain) (hx : ∀ i, 0 < x i) :
    AE3GB2.likelihood 0 invChart w v x =
      ShapeFacesInverseBurr.logLik (AE5Lomax.expanded w x) v.1 v.2.1 v.2.2 := by
  unfold ShapeFacesInverseBurr.logLik
  rw [AE6Counts.sum_expanded w x (ShapeFacesInverseBurr.logDensity v.1 v.2.1 v.2.2)]
  unfold AE3GB2.likelihood
  apply Finset.sum_congr rfl
  intro i _
  have ht := hx i
  have hs := hv.2.2
  let q := v.2.1 * (log (x i) - log v.2.2)
  have H : log (1 + exp (-q)) = log (1 + exp q) - q := by
    have E : 1 + exp (-q) = exp (-q) * (1 + exp q) := by
      rw [mul_add, mul_one, ← exp_add, neg_add_cancel, exp_zero, add_comm]
    rw [E, log_mul (exp_pos _).ne' (by positivity), log_exp]
    ring
  simp only [ExpSumSeparation.gb2Kernel, ShapeFacesInverseBurr.logDensity, sub_zero,
    beta_one hv.1]
  rw [rpow_def_of_pos (div_pos hs ht), log_div (ne_of_gt hs) ht.ne', ← exp_add,
    show (log v.2.2 - log (x i)) * v.2.1 = -q by dsimp [q]; ring,
    show -v.2.1 * log v.2.2 + v.2.1 * log (x i) = q by dsimp [q]; ring,
    H]
  dsimp [q]
  ring

private theorem meanHeight (w : Fin n → ℕ) (x : Fin n → ℝ)
    (hw : ∀ i, 0 < w i) (hn : 0 < n) (v : ℝ × ℝ × ℝ)
    (hv : v ∈ physicalDomain) (hx : ∀ i, 0 < x i) :
    AE3GB2.likelihood 0 chart w v x =
      (Fintype.card (Σ i, Fin (w i)) : ℝ) *
        BurrHeld.logLik (AE5Lomax.expanded w x) v.1 v.2.1 v.2.2 := by
  rw [burrHeight w x 0 v hv hx, ShapeFacesParetoIV.logLik_excess]
  unfold BurrHeld.logLik BurrHeld.avg Transfer.Burr.logLik
  rw [mul_div_cancel₀ _ (by exact_mod_cast (AE6Counts.expanded_card_pos hw hn).ne')]
  apply Finset.sum_congr rfl
  intro i _
  have hp : 0 < AE5Lomax.expanded w x i := hx _
  unfold ShapeFacesParetoIV.excess Transfer.Burr.logDensity BurrHeld.logDensity BurrHeld.softplus
  simp only [sub_zero]
  rw [rpow_def_of_pos (div_pos hp hv.2.2), log_div (ne_of_gt hv.2.2) hp.ne']
  simp only [log_div hp.ne' (ne_of_gt hv.2.2)]
  rw [show (log (AE5Lomax.expanded w x i) - log v.2.2) * v.2.1 =
      v.2.1 * (log (AE5Lomax.expanded w x i) - log v.2.2) by ring]
  ring

/-- Pointwise comparison to the two optimized escape faces and fixed-count
almost-everywhere finite uniqueness on strata with at least four levels. -/
theorem burr_all_free_shapes (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let z := AE5Lomax.expanded w
    let S := physicalDomain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ × ℝ) ↦ BurrHeld.logLik (z x) v.1 v.2.1 v.2.2
    (∀ x, (∀ i, 0 < x i) → ∀ j, (∀ i, z x j ≤ z x i) →
      let y := logExcess (z x) j
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔
        (∃ i k, z x i ≠ z x k) ∧
        ∃ c > 0, ∃ b, (∀ d > 0, ∀ t, weibullLik y d t ≤ weibullLik y c b) ∧
          ∃ v ∈ S, max (paretoValue y) (weibullLik y c b) -
            (BurrHeld.avg (fun i ↦ log (z x i))) ≤ L x v)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      ((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v)) := by
  intro z S L
  constructor
  · intro x hx j hj
    exact JoinsBurr.all_free_criterion (x := z x) (fun _ ↦ hx _) j hj
  · filter_upwards [AE3GB2.burr_all_free_ae_unique w hw] with x H hx hlevels
    apply AE6Counts.existsUnique_iff_exists
    have hN : 0 < (Fintype.card (Σ i, Fin (w i)) : ℝ) := by
      exact_mod_cast AE6Counts.expanded_card_pos hw hn
    have W (v : ℝ × ℝ × ℝ) (hv : v ∈ S) (hm : IsMaxOn (L x) S v) :
        UniqueAE.Winner (AE3GB2.domain 0 chart) (AE3GB2.likelihood 0 chart w) x v := by
      have F (q : ℝ × ℝ × ℝ) : (q, x) ∈ AE3GB2.domain 0 chart ↔ q ∈ S :=
        ⟨fun h ↦ ⟨h.1, h.2.1, h.2.2.2.1⟩,
          fun h ↦ ⟨h.1, h.2.1, zero_lt_one, h.2.2, hx⟩⟩
      refine ⟨(F v).mpr hv, fun q hq ↦ ?_⟩
      rw [meanHeight w x hw hn q ((F q).mp hq) hx, meanHeight w x hw hn v hv hx]
      exact mul_le_mul_of_nonneg_left (hm ((F q).mp hq)) hN.le
    exact fun p q hp hq ↦ H hlevels p q (W p hp.1 hp.2) (W q hq.1 hq.2)

/-- Pointwise comparison to the two optimized escape faces and fixed-count
almost-everywhere finite uniqueness on strata with at least four levels. -/
theorem invburr_all_free_shapes (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    let z := AE5Lomax.expanded w
    let S := physicalDomain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ × ℝ) ↦ ShapeFacesInverseBurr.logLik (z x) v.1 v.2.1 v.2.2
    (∀ x, (∀ i, 0 < x i) → ∀ j, (∀ i, z x i ≤ z x j) →
      let y := logExcess (Transfer.reciprocal (z x)) j
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔
        (∃ i k, z x i ≠ z x k) ∧
        ∃ c > 0, ∃ b, (∀ d > 0, ∀ t, weibullLik y d t ≤ weibullLik y c b) ∧
          ∃ v ∈ S, (Fintype.card (Σ i, Fin (w i)) : ℝ) * max (paretoValue y) (weibullLik y c b) -
            (∑ i, log (z x i)) ≤ L x v)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → 4 ≤ (Finset.univ.image x).card →
      ((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v)) := by
  intro z S L
  constructor
  · intro x hx j hj
    exact (JoinsBurrTransfers.inverse_burr_criterion (x := z x) (fun _ ↦ hx _) j hj).2
  · filter_upwards [AE3GB2.invburr_all_free_ae_unique w hw] with x H hx hlevels
    apply AE6Counts.existsUnique_iff_exists
    have W (v : ℝ × ℝ × ℝ) (hv : v ∈ S) (hm : IsMaxOn (L x) S v) :
        UniqueAE.Winner (AE3GB2.domain 0 invChart) (AE3GB2.likelihood 0 invChart w) x v := by
      have F (q : ℝ × ℝ × ℝ) : (q, x) ∈ AE3GB2.domain 0 invChart ↔ q ∈ S :=
        ⟨fun h ↦ ⟨h.2.2.1, h.2.1, h.2.2.2.1⟩,
          fun h ↦ ⟨zero_lt_one, h.2.1, h.1, h.2.2, hx⟩⟩
      refine ⟨(F v).mpr hv, fun q hq ↦ ?_⟩
      rw [invHeight w x q ((F q).mp hq) hx, invHeight w x v hv hx]
      exact hm ((F q).mp hq)
    exact fun p q hp hq ↦ H hlevels p q (W p hp.1 hp.2) (W q hq.1 hq.2)

/-- Pointwise comparison to the two optimized escape faces and fixed-count
almost-everywhere finite uniqueness on strata with at least four levels. -/
theorem pareto4_all_free_shapes (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (m : ℝ) :
    let z := AE5Lomax.expanded w
    let S := physicalDomain
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ × ℝ) ↦ ShapeFacesParetoIV.logLik (z x) m v.1 v.2.1 v.2.2
    (∀ x, (∀ i, m < x i) → ∀ j, (∀ i, z x j ≤ z x i) →
      let y := logExcess (ShapeFacesParetoIV.excess (z x) m) j
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔
        (∃ i k, z x i ≠ z x k) ∧
        ∃ c > 0, ∃ b, (∀ d > 0, ∀ t, weibullLik y d t ≤ weibullLik y c b) ∧
          ∃ v ∈ S, (Fintype.card (Σ i, Fin (w i)) : ℝ) * max (paretoValue y) (weibullLik y c b) -
            (∑ i, log (ShapeFacesParetoIV.excess (z x) m i)) ≤ L x v)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → 4 ≤ (Finset.univ.image x).card →
      ((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v)) := by
  intro z S L
  constructor
  · intro x hx j hj
    exact (JoinsBurrTransfers.paretoIV_held_threshold_criterion (x := z x) (fun _ ↦ hx _) j hj).2
  · filter_upwards [AE3GB2.pareto4_held_min_ae_unique m w hw] with x H hx hlevels
    apply AE6Counts.existsUnique_iff_exists
    have W (v : ℝ × ℝ × ℝ) (hv : v ∈ S) (hm : IsMaxOn (L x) S v) :
        UniqueAE.Winner (AE3GB2.domain m chart) (AE3GB2.likelihood m chart w) x v := by
      have F (q : ℝ × ℝ × ℝ) : (q, x) ∈ AE3GB2.domain m chart ↔ q ∈ S :=
        ⟨fun h ↦ ⟨h.1, h.2.1, h.2.2.2.1⟩,
          fun h ↦ ⟨h.1, h.2.1, zero_lt_one, h.2.2, hx⟩⟩
      refine ⟨(F v).mpr hv, fun q hq ↦ ?_⟩
      rw [burrHeight w x m q ((F q).mp hq) hx, burrHeight w x m v hv hx]
      exact hm ((F q).mp hq)
    exact fun p q hp hq ↦ H hlevels p q (W p hp.1 hp.2) (W q hq.1 hq.2)

end

end UnivariateML.AE9BurrFree

end
