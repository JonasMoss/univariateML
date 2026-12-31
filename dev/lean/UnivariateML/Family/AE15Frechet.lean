module

public import UnivariateML.Family.AE6Frechet
public import UnivariateML.Family.W1Frechet
public import UnivariateML.Generic.AE11Occupied
public import UnivariateML.Generic.W1Crossing

set_option linter.style.header false

/-!
# Compact height comparison along the held-scale Fréchet witness path

Deviations: the location and large-shape exclusions and the continuity
of the compact branch heights are checked here. The two endpoint orderings
and the strict separator comparison are in `CX1Frechet.held_sigma_crossing`.
-/

@[expose] public section

open Real Set MeasureTheory Filter
open scoped Topology

namespace UnivariateML.AE15Frechet

noncomputable section

private def gapBox : Set ℝ := Icc (1/16) 1

private theorem nonnegative {r : ℝ} (hr : r ∈ Icc (39 : ℝ) 40) (i : Fin 8) :
    0 ≤ W1Frechet.sample r i := by
  unfold W1Frechet.sample
  split_ifs
  · exact le_rfl
  · norm_num
  · exact (by norm_num : (0 : ℝ) ≤ 39).trans hr.1

private theorem location_deriv {r k d : ℝ} (hr : r ∈ Icc (39 : ℝ) 40) (hd : 0 < d) :
    let g := W1Frechet.sample r
    HasDerivAt (fun e ↦ Frechet.logLik g k e 1)
      (∑ i, (k * (g i+d)^(-k) - (1+k))/(g i+d)) d := by
  intro g
  unfold Frechet.logLik
  apply HasDerivAt.fun_sum
  intro i _
  have h := (hasDerivAt_id d).const_add (g i)
  have hp : 0 < g i + d := add_pos_of_nonneg_of_pos (nonnegative hr i) hd
  have hQ := ((hasDerivAt_rpow_const (p := -k) (Or.inl hp.ne')).comp d h)
  have hL := (h.log hp.ne').const_mul (1+k)
  unfold Frechet.logDensity
  simp only [div_one, log_one, sub_zero]
  convert ((hasDerivAt_const d (log k)).sub hL).sub hQ using 1
  · rfl
  · simp only [zero_sub, mul_one, div_eq_mul_inv, id_eq]
    have he : (g i + d)^(-k-1) = (g i + d)^(-k) * (g i + d)⁻¹ := by
      rw [sub_eq_add_neg, rpow_add hp, rpow_neg_one]
    rw [he]
    ring

private theorem location_upper_deriv {r k d : ℝ} (hr : r ∈ Icc (39 : ℝ) 40)
    (hk : 1 ≤ k) (hd : 1 ≤ d) :
    deriv (fun e ↦ Frechet.logLik (W1Frechet.sample r) k e 1) d < 0 := by
  have hp := zero_lt_one.trans_le hd
  rw [(location_deriv (k := k) hr hp).deriv]
  apply Finset.sum_neg _ Finset.univ_nonempty
  intro i _
  have hZ : 1 ≤ W1Frechet.sample r i + d := hd.trans (le_add_of_nonneg_left (nonnegative hr i))
  have hk' := zero_lt_one.trans_le hk
  have hQ : (W1Frechet.sample r i+d)^(-k) ≤ 1 := rpow_le_one_of_one_le_of_nonpos hZ (neg_nonpos.mpr hk'.le)
  exact div_neg_of_neg_of_pos (by linarith [mul_le_mul_of_nonneg_left hQ hk'.le])
    (zero_lt_one.trans_le hZ)

private theorem location_lower_deriv {r k d : ℝ} (hr : r ∈ Icc (39 : ℝ) 40)
    (hk : 1 ≤ k) (hD : d ∈ Ioo (0 : ℝ) (1/16)) :
    deriv (fun e ↦ Frechet.logLik (W1Frechet.sample r) k e 1) d > 0 := by
  let g := W1Frechet.sample r
  let f := fun i : Fin 8 ↦ (k * (g i+d)^(-k) - (1+k))/(g i+d)
  have hk' := zero_lt_one.trans_le hk
  have h₀ : g 0 = 0 := by norm_num [g,W1Frechet.sample]
  have hPos (i : Fin 8) : 0 < g i + d :=
    add_pos_of_nonneg_of_pos (nonnegative hr i) hD.1
  have hneg (i : Fin 8) : -(1+k)/d ≤ f i := by
    calc
      _ ≤ -(1+k)/(g i+d) := by
        have h := div_le_div_of_nonneg_left (by positivity : 0 ≤ 1+k) hD.1
          (le_add_of_nonneg_left (nonnegative hr i))
        simpa only [neg_div] using neg_le_neg h
      _ ≤ _ := div_le_div_of_nonneg_right (by
        have h := mul_nonneg hk'.le (rpow_nonneg (hPos i).le (-k))
        linarith) (hPos i).le
  have hPow : 16 < d^(-k) := by
    rw [rpow_neg hD.1.le]
    have hI : 16 < d⁻¹ := by
      rw [← one_div]
      exact (lt_div_iff₀ hD.1).mpr (by linarith [hD.2])
    have hq : d ≤ 1 := hD.2.le.trans (by norm_num)
    have hh : d^k ≤ d := by
      simpa only [rpow_one] using rpow_le_rpow_of_exponent_ge' hD.1.le hq zero_le_one hk
    exact hI.trans_le ((inv_le_inv₀ hD.1 (rpow_pos_of_pos hD.1 _)).2 hh)
  have hFirst : (7*(1+k))/d < f 0 := by
    unfold f
    rw [h₀, zero_add, div_lt_div_iff_of_pos_right hD.1]
    nlinarith [mul_lt_mul_of_pos_left hPow hk']
  rw [(location_deriv (k := k) hr hD.1).deriv]
  change 0 < ∑ i, f i
  rw [Fin.sum_univ_succ]
  have hrest : 7 * (-(1+k)/d) ≤ ∑ i : Fin 7, f i.succ := by
    simpa only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, Nat.cast_ofNat]
      using Finset.sum_le_sum (s := Finset.univ) (fun (i : Fin 7) _ ↦ hneg i.succ)
  rw [neg_div, mul_neg] at hrest
  rw [mul_div_assoc] at hFirst
  linarith

private theorem outside_gap_loses {r k d : ℝ} (hr : r ∈ Icc (39 : ℝ) 40) (hk : 1 ≤ k)
    (hd : 0 < d) (h : d ∉ gapBox) :
    ∃ e ∈ gapBox, Frechet.logLik (W1Frechet.sample r) k d 1 <
      Frechet.logLik (W1Frechet.sample r) k e 1 := by
  let f := fun e ↦ Frechet.logLik (W1Frechet.sample r) k e 1
  have hc (u v : ℝ) (hu : 0 < u) : ContinuousOn f (Icc u v) := fun t ht ↦
    (location_deriv (k := k) hr (hu.trans_le ht.1)).continuousAt.continuousWithinAt
  change ¬ ((1/16 : ℝ) ≤ d ∧ d ≤ 1) at h
  rw [not_and_or] at h
  rcases h with h | h
  · have h' : d < 1/16 := lt_of_not_ge h
    have hg : StrictMonoOn f (Icc d (1/16)) := by
      apply strictMonoOn_of_deriv_pos (convex_Icc _ _) (hc _ _ hd)
      intro t ht
      rw [interior_Icc] at ht
      exact location_lower_deriv hr hk ⟨hd.trans ht.1,ht.2⟩
    exact ⟨1/16, ⟨le_rfl,by norm_num⟩, hg ⟨le_rfl,h'.le⟩ ⟨h'.le,le_rfl⟩ h'⟩
  · have h' : 1 < d := lt_of_not_ge h
    have hg : StrictAntiOn f (Icc 1 d) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _) (hc _ _ one_pos)
      intro t ht
      rw [interior_Icc] at ht
      exact location_upper_deriv hr hk ht.1.le
    exact ⟨1, ⟨by norm_num,le_rfl⟩, hg ⟨le_rfl,h'.le⟩ ⟨h'.le,le_rfl⟩ h'⟩

private theorem joint_continuous :
    ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ Frechet.logLik (W1Frechet.sample p.1) p.2.1 p.2.2 1)
      (Icc 39 40 ×ˢ (Ici 1 ×ˢ Ioi 0)) := by
  let D : Set (ℝ × ℝ × ℝ) := Icc 39 40 ×ˢ (Ici 1 ×ˢ Ioi 0)
  unfold Frechet.logLik
  apply continuousOn_finsetSum
  intro i _
  have hg : Continuous (fun r : ℝ ↦ W1Frechet.sample r i) := by
    unfold W1Frechet.sample
    split_ifs <;> fun_prop
  have hz : ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ W1Frechet.sample p.1 i + p.2.2) D :=
    (hg.comp continuous_fst).continuousOn.add (continuous_snd.comp continuous_snd).continuousOn
  have hk : ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ p.2.1) D :=
    (continuous_fst.comp continuous_snd).continuousOn
  have hZ (p : ℝ × ℝ × ℝ) (hp : p ∈ D) : 0 < W1Frechet.sample p.1 i + p.2.2 :=
    add_pos_of_nonneg_of_pos (nonnegative hp.1 i) hp.2.2
  unfold Frechet.logDensity
  simp only [div_one, log_one, sub_zero]
  exact ((hk.log (fun p hp ↦ (zero_lt_one.trans_le hp.2.1).ne')).sub
    ((continuousOn_const.add hk).mul (hz.log (fun p hp ↦ (hZ p hp).ne')))).sub
      (hz.rpow hk.neg (fun p hp ↦ Or.inl (hZ p hp).ne'))


private theorem compact_height_continuous :
    ContinuousOn (fun p : ℝ × ℝ ↦ sSup ((fun d ↦
      Frechet.logLik (W1Frechet.sample p.1) p.2 d 1) '' gapBox))
      (Icc 39 40 ×ˢ Ici 1) := by
  let A : Set (ℝ × ℝ) := Icc 39 40 ×ˢ Ici 1
  let h := fun (p : A) (d : gapBox) ↦ Frechet.logLik (W1Frechet.sample p.val.1) p.val.2 d 1
  let : CompactSpace gapBox := isCompact_iff_compactSpace.mp isCompact_Icc
  have hC : Continuous (fun s : A × gapBox ↦ h s.1 s.2) := by
    have hP : Continuous (fun s : A × gapBox ↦ (s.1.val.1,s.1.val.2,s.2.val)) := by fun_prop
    exact joint_continuous.comp_continuous hP fun s ↦
      ⟨s.1.property.1,s.1.property.2,(by norm_num : (0 : ℝ) < 1/16).trans_le s.2.property.1⟩
  rw [continuousOn_iff_continuous_domRestrict]
  convert (isCompact_univ (X := gapBox)).continuous_sSup
    (f := h) hC using 1
  ext p
  apply congrArg sSup
  ext v
  constructor
  · rintro ⟨d, hd, rfl⟩
    exact ⟨⟨d,hd⟩,mem_univ _,rfl⟩
  · rintro ⟨d, _, rfl⟩
    exact ⟨d,d.property,rfl⟩

private theorem compact_height_attains {r k : ℝ} (hr : r ∈ Icc (39 : ℝ) 40) (hk : 1 ≤ k) :
    let L := fun d : ℝ ↦ Frechet.logLik (W1Frechet.sample r) k d 1
    ∃ e ∈ gapBox, L e = sSup (L '' gapBox) ∧ IsMaxOn L (Ioi 0) e := by
  intro L
  have hp (d : ℝ) (hd : d ∈ gapBox) : 0 < d := (by norm_num : (0 : ℝ) < 1/16).trans_le hd.1
  have hC : ContinuousOn L gapBox := fun d hd ↦
    (location_deriv (k := k) hr (hp d hd)).continuousAt.continuousWithinAt
  have hne : gapBox.Nonempty := ⟨1,by norm_num [gapBox]⟩
  obtain ⟨e,he,hm⟩ := (show IsCompact gapBox from isCompact_Icc).exists_isMaxOn hne hC
  refine ⟨e,he,((hm.isLUB he).csSup_eq (hne.image _)).symm,?_⟩
  intro d hd
  by_cases H : d ∈ gapBox
  · exact hm H
  · obtain ⟨u,hu,hU⟩ := outside_gap_loses hr hk hd H
    exact hU.le.trans (hm hu)

/-- At held scale, the five-level a.e. singleton is joined to the exact
location confinement and shape-tail exclusion on the named outlier path.
The optimized height of that path is jointly continuous in data and shape. -/
theorem held_sigma {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) {s : ℝ} (hs : 0 < s) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let L := fun (x : Fin n → ℝ) (m : ℝ) (p : ℝ × ℝ) ↦
      Frechet.logLik (AE5Lomax.expanded w (fun i ↦ x i-m)) p.1 p.2 s
    let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
    (∀ (x : Fin n → ℝ) m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      ((∃ p ∈ D, IsMaxOn (L x m) D p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) → Tendsto (fun k ↦ L x m (k,s)) atTop atTop) ∧
      ((∃ i, m < x i) → ∀ v, IsCompact (D ∩ L x m ⁻¹' Ici v)) ∧
      ∀ k ≥ 1, ∃! d, d ∈ Ioi 0 ∧ IsMaxOn (fun e ↦ L x m (k,e)) (Ioi 0) d) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      ((∃! p, p ∈ D ∧ IsMaxOn (L x m) D p) ↔ ∃ i, m < x i)) ∧
    (let G := fun r k d ↦ Frechet.logLik (W1Frechet.sample r) k d 1
     let F := fun r k ↦ sSup (G r k '' Icc (1/16) 1)
     ContinuousOn (fun p : ℝ × ℝ ↦ F p.1 p.2) (Icc 39 40 ×ˢ Ici 1) ∧
     (∀ r ∈ Icc 39 40, ∀ k ≥ 1, ∃ e ∈ Icc (1/16) 1,
       G r k e = F r k ∧ IsMaxOn (G r k) (Ioi 0) e) ∧
     ∀ r ∈ Icc 39 40, ∀ k ≥ 10, F r k < F r 1) := by
  intro n w L D
  refine ⟨(AE6Frechet.held_sigma w (AE11Occupied.counts_pos counts) hn hs).1,
    (AE6Frechet.held_sigma w (AE11Occupied.counts_pos counts) hn hs).2,
    compact_height_continuous, fun r hr k hk ↦ compact_height_attains hr hk,?_⟩
  intro r hr k hk
  obtain ⟨e, he, hE, _⟩ := compact_height_attains hr ((by norm_num : (1 : ℝ) ≤ 10).trans hk)
  obtain ⟨d, hd, hD, hm⟩ := compact_height_attains hr (k := 1) le_rfl
  change sSup ((fun e ↦ Frechet.logLik (W1Frechet.sample r) k e 1) '' gapBox) <
    sSup ((fun e ↦ Frechet.logLik (W1Frechet.sample r) 1 e 1) '' gapBox)
  rw [← hE, ← hD]
  exact (W1Frechet.held_sigma_tail hr hk
    ((by norm_num : (0 : ℝ) < 1/16).trans_le he.1)).trans_le (hm one_pos)


end

end UnivariateML.AE15Frechet

end
