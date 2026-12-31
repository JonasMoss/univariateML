module

public import UnivariateML.Generic.AEContactBase
public import Mathlib.Analysis.Calculus.Deriv.Comp
public import Mathlib.Analysis.Calculus.Deriv.Mul
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Equal directional scores at competing maxima

A rational linear tilt between unequal derivatives would give a strict minimum
along one coordinate. Testing two sequences of translations suffices, so only
measurability of strict superlevel sets is needed, even at support contacts.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter
open scoped Topology Pointwise

namespace UnivariateML.AEContact

variable {n : ℕ}

private def step (k : ℕ) : ℝ := 1 / ((k : ℝ) + 1)

private theorem step_lim : Tendsto step atTop (𝓝 0) :=
  tendsto_one_div_add_atTop_nhds_zero_nat

private theorem ae_no_min (i : Fin n) (H : ℚ → Set (Sample n))
    (hm : ∀ r, MeasurableSet (H r)) (hd : Antitone H) :
    ∀ᵐ x ∂volume, ¬ ∀ᶠ k in atTop,
      (∃ r, x ∉ H r ∧ move i x (step k) ∈ H r) ∧
      (∃ r, x ∉ H r ∧ move i x (-step k) ∈ H r) := by
  let A (t : ℝ) := {x | ∃ r, x ∉ H r ∧ move i x t ∈ H r}
  have ma (t) : MeasurableSet (A t) := by
    unfold A
    rw [ofPred_exists]
    exact MeasurableSet.iUnion fun r ↦ (hm r).compl.inter
      ((show Continuous (fun x ↦ move i x t) from continuous_id.add continuous_const).measurable
        (hm r))
  let B (N : ℕ) := {x | ∀ k ≥ N, x ∈ A (step k) ∩ A (-step k)}
  have mb (N) : MeasurableSet (B N) := by
    unfold B
    simp only [ofPred_forall]
    exact MeasurableSet.iInter fun k ↦ MeasurableSet.iInter fun _ ↦
      (ma _).inter (ma _)
  have null (N) : ∀ᵐ x ∂volume, x ∉ B N := by
    rw [ae_iff]
    simp only [not_not, ofPred_mem_eq]
    by_contra h
    have hn := Measure.sub_mem_nhds_zero_of_addHaar_pos volume (B N) (mb N)
      (pos_of_ne_zero h)
    have ht : Tendsto (fun k ↦ step k • Pi.single i (1 : ℝ)) atTop (𝓝 0) := by
      simpa using step_lim.smul_const (Pi.single i (1 : ℝ))
    obtain ⟨k, hk, hk'⟩ := ((eventually_ge_atTop N).and (ht.eventually hn)).exists
    obtain ⟨x, hx, y, hy, he⟩ := Set.mem_sub.mp hk'
    obtain ⟨r, hr, hr'⟩ := (hx k hk).2
    obtain ⟨s, hs, hs'⟩ := (hy k hk).1
    unfold move at hr' hs'
    rw [neg_smul, ← he, show x + -(x - y) = y by abel] at hr'
    rw [← he, show y + (x - y) = x by abel] at hs'
    rcases le_total r s with h' | h'
    · exact hr (hd h' hs')
    · exact hs (hd h' hr')
  filter_upwards [ae_all_iff.mpr null] with x hx h
  obtain ⟨N,hN⟩ := eventually_atTop.1 h
  exact hx N hN


variable {P : Type} {f : ℝ → P → ℝ} {D : Set P} {w : Fin n → ℕ}

private theorem along {x : Sample n} {p : P} {i : Fin n} {s : ℝ}
    (hp : Valid f D x p) (hpos : ∀ᶠ y in 𝓝 (x i), 0 < f y p)
    (hs : HasDerivAt (fun y ↦ Real.log (f y p)) s (x i)) (a : ℝ) :
    (∀ᶠ t in 𝓝 (0 : ℝ), Valid f D (move i x t) p) ∧
    HasDerivAt (fun t ↦ total f w (move i x t) p - a * move i x t i)
      ((w i : ℝ) * s - a) 0 := by
  have hi (t) : move i x t i = x i + t := by simp [move]
  have hj (t) (j) (h : j ≠ i) : move i x t j = x j := by simp [move, h]
  have ht : HasDerivAt (fun t : ℝ ↦ x i + t) 1 0 :=
    (hasDerivAt_id' _).const_add _
  constructor
  · have hlim : Tendsto (fun t : ℝ ↦ x i + t) (𝓝 0) (𝓝 (x i)) := by
      simpa using ht.continuousAt.tendsto
    filter_upwards [hlim.eventually hpos] with t h
    refine ⟨hp.1, fun j ↦ ?_⟩
    by_cases e : j = i
    · subst j
      rwa [hi]
    · rw [hj t j e]
      exact hp.2 j
  · simp_rw [total, ← Finset.add_sum_erase _ _ (Finset.mem_univ i), hi]
    have he : ∀ t, ∑ j ∈ Finset.univ.erase i,
        (w j : ℝ) * Real.log (f (move i x t j) p) =
        ∑ j ∈ Finset.univ.erase i, (w j : ℝ) * Real.log (f (x j) p) :=
      fun t ↦ Finset.sum_congr rfl fun j h ↦ by rw [hj t j (Finset.mem_erase.mp h).1]
    simp_rw [he]
    have h := (show HasDerivAt (fun y ↦ Real.log (f y p)) s (x i + 0) by simpa).comp 0 ht
    simpa [Function.comp_def, Pi.sub_def] using (((h.const_mul (w i : ℝ)).add_const
      (∑ j ∈ Finset.univ.erase i, (w j : ℝ) * Real.log (f (x j) p))).sub (ht.const_mul a))

private theorem improve {x : Sample n} {p : P} {i : Fin n} {s a : ℝ}
    (hp : Wins f D w x p) (hpos : ∀ᶠ y in 𝓝 (x i), 0 < f y p)
    (hs : HasDerivAt (fun y ↦ Real.log (f y p)) s (x i))
    {b : ℕ → ℝ} (hb : Tendsto b atTop (𝓝 0))
    (hb' : (a < w i * s ∧ ∀ k, 0 < b k) ∨ (w i * s < a ∧ ∀ k, b k < 0)) :
    ∀ᶠ k in atTop, ∃ r : ℚ,
      x ∉ {z | ∃ q, Valid f D z q ∧ (r : ℝ) + a * z i < total f w z q} ∧
      move i x (b k) ∈ {z | ∃ q, Valid f D z q ∧ (r : ℝ) + a * z i < total f w z q} := by
  obtain ⟨hv, hd⟩ := along (w := w) hp.1 hpos hs a
  let F (t) := total f w (move i x t) p - a * move i x t i
  have hb0 : Tendsto b atTop (𝓝[≠] 0) := tendsto_nhdsWithin_iff.mpr
    ⟨hb, Eventually.of_forall fun k ↦ hb'.elim (fun h ↦ (h.2 k).ne') (fun h ↦ (h.2 k).ne)⟩
  have hh : Tendsto (fun k ↦ (b k)⁻¹ * (F (b k) - F 0)) atTop (𝓝 (w i * s - a)) := by
    simpa only [Function.comp_def, zero_add, smul_eq_mul] using hd.tendsto_slope_zero.comp hb0
  have hgt : ∀ᶠ k in atTop, F 0 < F (b k) := by
    rcases hb' with h | h
    · filter_upwards [hh.eventually (eventually_gt_nhds (sub_pos.mpr h.1))] with k hk
      exact sub_pos.mp (pos_of_mul_pos_right hk (inv_pos.mpr (h.2 k)).le)
    · filter_upwards [hh.eventually (eventually_lt_nhds (sub_neg.mpr h.1))] with k hk
      by_contra! hle
      exact (not_lt_of_ge (mul_nonneg_of_nonpos_of_nonpos
        (inv_nonpos.mpr (h.2 k).le) (sub_nonpos.mpr hle))) hk
  filter_upwards [hb.eventually hv, hgt] with k hk hk'
  obtain ⟨r, hr, hr'⟩ := exists_rat_btwn hk'
  simp only [F, show move i x 0 = x by simp [move]] at hr hr'
  refine ⟨r, ?_, p, hk, by linarith⟩
  rintro ⟨q, hq, hq'⟩
  linarith [hp.2 q hq]

/-- Only the observation being moved has to be in the open support. -/
theorem ae_scores (hw : ∀ i, 0 < w i)
    (hm : ∀ g : Sample n → ℝ, Continuous g →
      MeasurableSet {x | ∃ p, Valid f D x p ∧ g x < total f w x p}) :
    ∀ᵐ x ∂volume, ∀ i p q s t, Wins f D w x p → Wins f D w x q →
      (∀ᶠ y in 𝓝 (x i), 0 < f y p) → (∀ᶠ y in 𝓝 (x i), 0 < f y q) →
      HasDerivAt (fun y ↦ Real.log (f y p)) s (x i) →
      HasDerivAt (fun y ↦ Real.log (f y q)) t (x i) → s = t := by
  apply ae_all_iff.mpr
  intro i
  let H (a r : ℚ) := {z | ∃ q, Valid f D z q ∧ (r : ℝ) + a * z i < total f w z q}
  have hM (a r) : MeasurableSet (H a r) := hm _ (by fun_prop)
  have hD (a) : Antitone (H a) := by
    rintro r s h z ⟨q,hq,hq'⟩
    exact ⟨q,hq,lt_of_le_of_lt (add_le_add_left (by exact_mod_cast h) _) hq'⟩
  filter_upwards [ae_all_iff.mpr fun a ↦ ae_no_min i (H a) (hM a) (hD a)]
    with x hx p q s t hp hq hp' hq' hs ht
  have hstep (k) : 0 < step k := by unfold step; positivity
  have hi : 0 < (w i : ℝ) := by exact_mod_cast hw i
  rcases lt_trichotomy s t with h | h | h
  · obtain ⟨a, ha, ha'⟩ := exists_rat_btwn (mul_lt_mul_of_pos_left h hi)
    exact False.elim (hx a ((improve hq hq' ht step_lim (.inl ⟨ha', hstep⟩)).and
      (improve hp hp' hs (show Tendsto (fun k ↦ -step k) atTop (𝓝 0) by
        simpa using step_lim.neg) (.inr ⟨ha, fun k ↦ neg_neg_of_pos (hstep k)⟩))))
  · exact h
  · obtain ⟨a, ha, ha'⟩ := exists_rat_btwn (mul_lt_mul_of_pos_left h hi)
    exact False.elim (hx a ((improve hp hp' hs step_lim (.inl ⟨ha', hstep⟩)).and
      (improve hq hq' ht (show Tendsto (fun k ↦ -step k) atTop (𝓝 0) by
        simpa using step_lim.neg) (.inr ⟨ha, fun k ↦ neg_neg_of_pos (hstep k)⟩))))

end UnivariateML.AEContact
