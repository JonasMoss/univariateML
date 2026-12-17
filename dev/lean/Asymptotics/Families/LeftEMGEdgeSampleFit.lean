module

public import Asymptotics.Families.LeftEMGEdgeSampleLaw
import Mathlib.Analysis.Complex.ExponentialBounds

set_option linter.style.header false

/-!
# Finite-sample attainment on the EMG chart

The single observation at the minimum excludes vanishing positive
widths. At very large widths each of the n penalties tends to log 2,
whereas the total unpenalized gain is at most 11 n / 400.
This makes the positive-width competitors a compact optimization problem.

## Deviations

Attainment holds for the clamped criterion for every nonempty sample.
The likelihood interpretation requires the empirical mean excess in
true rate units to be at least 19/20. The chart still restricts the
inward displacement to n / 40.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGEdgeSample
open Twopiece4GedProfilePath LeftEMGEdgeRace LeftEMGEdgeRecovery LeftEMGEdgeWindow

variable {n : ℕ}

private theorem excess_bound (hn : 0 < n) {m : ℝ} (hm : 19 / 20 ≤ m) {p : Point}
    (hp : p ∈ chart n) : 10 / 11 ≤ m - p.1 / n := by
  have hN : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have h : p.1 / n ≤ 1 / 40 := (div_le_iff₀ hN).mpr (by linarith only [hp.2])
  linarith

theorem competitors (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) :
    ∃ K : Set Point, IsCompact K ∧ K ⊆ chart n ∧
      ∀ p ∈ chart n, 0 ≤ objective c hn y p → p ∈ K := by
  let d (i : Fin n) := (n : ℝ) * c * (y i - first hn y)
  let m := max (19 / 20) (mean c hn y)
  have hN : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hm : 19 / 20 ≤ m := le_max_left _ _
  have hL : (1 : ℝ) / 10 < loss 0 := by rw [loss_zero]; linarith only [log_two_gt_d9]
  have hT : ∀ᶠ t : ℝ in atTop, ∀ i, 1 / 10 ≤ loss (d i / t) := by
    apply eventually_all.mpr
    intro i
    exact ((loss_continuous.tendsto 0).comp
      ((tendsto_const_nhds (x := d i)).div_atTop tendsto_id)).eventually (le_mem_nhds hL)
  obtain ⟨T,hT⟩ := eventually_atTop.mp hT
  obtain ⟨ε, hε, hgap⟩ := loss_gap (by norm_num : (0 : ℝ) < 11 / 10)
    (by norm_num : (0 : ℝ) < 11 / 10)
  refine ⟨Icc (0 : ℝ) (n / 40) ×ˢ Icc ε T, isCompact_Icc.prod isCompact_Icc,
    fun _ h ↦ ⟨hε.trans_le h.2.1, h.1.2⟩, ?_⟩
  intro p hp hg
  have ht := hp.1
  rw [objective, ite_eq_left ht, trial, sub_nonneg] at hg
  let P (i : Fin n) := loss ((d i - p.1) / p.2)
  change ∑ i, P i ≤ gain n m p.1 p.2 at hg
  have hl := excess_bound hn hm hp
  have hu : 0 < m - p.1 / n := by linarith
  have hg' := gain_le (t := p.2) hN (by linarith only [hm] : 0 < m) hu
  have hP : loss (-p.1 / p.2) ≤ ∑ i, P i := by
    obtain ⟨j,hj⟩ := first_witness hn y
    have h : P j ≤ ∑ i, P i :=
      Finset.single_le_sum (f := P) (fun i _ ↦ loss_nonneg _) (Finset.mem_univ j)
    simpa only [P, d, hj, sub_self, mul_zero, zero_sub] using h
  have hx : 0 ≤ p.1 := by
    have h := (loss_pos _).trans_le (hP.trans (hg.trans hg'))
    exact nonneg_of_mul_nonneg_right h.le (inv_pos.mpr hu)
  have hb : gain n m p.1 p.2 ≤ 11 / 10 * p.1 := by
    apply hg'.trans
    apply mul_le_mul_of_nonneg_right _ hx
    rw [inv_le_iff_one_le_mul₀ hu]
    linarith only [hl]
  refine ⟨⟨hx,hp.2⟩, ?_, ?_⟩
  · by_contra! he
    have h := hgap (R := 0) ht he le_rfl le_rfl hb (by positivity) hP
    linarith only [h, hg]
  · by_contra! he
    have hB (i : Fin n) : 1 / 10 ≤ P i := (hT p.2 he.le i).trans
      (loss_antitone (div_le_div_of_nonneg_right (sub_le_self _ hx) ht.le))
    have h := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hB i
    rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at h
    linarith only [h, hg, hb, hN, hp.2]

theorem objective_attains (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) :
    ∃ p ∈ insert (0 : Point) (chart n), IsMaxOn (objective c hn y) (insert 0 (chart n)) p := by
  obtain ⟨K,hK,hs,hc⟩ := competitors c hn y
  have h0 : objective c hn y 0 = 0 := by simp [objective]
  by_cases hp : ∃ p ∈ chart n, 0 < objective c hn y p
  · obtain ⟨p,hp,ht⟩ := hp
    have hf : ContinuousOn (objective c hn y) K := by
      have h := (trial_continuous c hn).comp
        ((continuous_const.prodMk continuous_id : Continuous (fun p : Point ↦ (y,p))).continuousOn)
        (show MapsTo (fun p : Point ↦ (y,p)) K (univ ×ˢ chart n) from
          fun _ hz ↦ ⟨mem_univ _,hs hz⟩)
      exact h.congr fun z hz ↦ by rw [objective, ite_eq_left (hs hz).1]; rfl
    have hpK := hc p hp ht.le
    obtain ⟨q,hq,hm⟩ := hK.exists_isMaxOn ⟨p,hpK⟩ hf
    refine ⟨q, Or.inr (hs hq), ?_⟩
    have hq0 := ht.le.trans (hm hpK)
    rintro z (rfl|hz)
    · exact h0.le.trans hq0
    · exact (le_total (objective c hn y z) 0).elim (fun h ↦ h.trans hq0)
        (fun h ↦ hm (hc z hz h))
  · refine ⟨0, Or.inl rfl, ?_⟩
    rintro z (rfl|hz)
    · exact le_rfl
    · exact (le_of_not_gt fun h ↦ hp ⟨z,hz,h⟩).trans h0.ge

theorem fit_max (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) :
    IsMaxOn (objective c hn y) (insert 0 (chart n)) (fit c n y) ∧
    (fit c n y = 0 ↔ IsMaxOn (objective c hn y) (insert 0 (chart n)) 0) :=
  (fit_spec c hn y).2 (objective_attains c hn y)

open LeftEMGEdge EMGRegular

/-- The last coordinate is the positive rate ratio. At width zero,
the translated exponential endpoint can lie anywhere at or below the minimum. -/
def rawChart (n : ℕ) : Set (Point × ℝ) :=
  {q | 0 < q.2 ∧ (q.1 ∈ chart n ∨ (q.1.2 = 0 ∧ q.1.1 ≤ 0))}

noncomputable def raw (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) (q : Point × ℝ) :=
  let M := first hn y
  if 0 < q.1.2 then
    ∑ i, logDensity (y i) (edgeParam M (c * q.2)
      (q.1.1 - q.2 * q.1.2 ^ 2 / n) q.1.2 ((n : ℝ) * c))
  else ∑ i, (log (c * q.2) - c * q.2 * (y i - (M + q.1.1 / (n * c))))

noncomputable def liftPoint (n : ℕ) (m : ℝ) (p : Point) : Point × ℝ :=
  (p, rate (m - p.1 / n) (p.2 / n))

variable {c : ℝ} {y : Fin n → ℝ}

private theorem mean_sum (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) :
    (∑ i, c * (y i - first hn y)) = (n : ℝ) * mean c hn y := by
  rw [mean, mul_div_cancel₀ _ (Nat.cast_pos.mpr hn).ne']

theorem raw_profile (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y)
    {p : Point} (hp : p ∈ insert 0 (chart n)) :
    liftPoint n (mean c hn y) p ∈ rawChart n ∧
    raw c hn y (liftPoint n (mean c hn y) p) =
      n * (log c + bulk (mean c hn y) 0 (mean c hn y)⁻¹) + objective c hn y p := by
  have h0 : 0 < mean c hn y := by linarith
  rcases hp with rfl | hp
  · have he : liftPoint n (mean c hn y) 0 = (0, (mean c hn y)⁻¹) := by
      simp [liftPoint, rate_zero h0]
    rw [he]
    refine ⟨⟨inv_pos.mpr h0, Or.inr ⟨rfl,le_rfl⟩⟩, ?_⟩
    simpa [raw, objective] using
      sharp_sample y (first hn y) hc (inv_pos.mpr h0) (mean_sum c hn y)
  · have hu : 0 < mean c hn y - p.1 / n :=
      lt_of_lt_of_le (by norm_num) (excess_bound hn hm hp)
    refine ⟨⟨rate_pos hu _, Or.inl hp⟩, ?_⟩
    have h := sample_profile (t := p.2) hn y hc hp.1 hu (mean_sum c hn y)
    unfold liftPoint
    simp only [raw, objective, ite_eq_left hp.1, trial, max_eq_right hm,
      loss, Finset.sum_neg_distrib, sub_neg_eq_add]
    unfold offset at h
    linarith only [h]

/-- Exact likelihood maximality over the chart in the original sample,
including the whole sharp branch and all positive candidate rates. -/
theorem raw_max (hc : 0 < c) (hn : 0 < n) (hm : 19 / 20 ≤ mean c hn y) :
    let q := liftPoint n (mean c hn y) (fit c n y)
    q ∈ rawChart n ∧ IsMaxOn (raw c hn y) (rawChart n) q := by
  obtain ⟨hq,he⟩ := raw_profile hc hn hm (fit_spec c hn y).1
  refine ⟨hq, ?_⟩
  rintro ⟨p,a⟩ ⟨ha,hp|⟨ht,hx⟩⟩
  · change 0 < a at ha
    change p ∈ chart n at hp
    have hu : 0 < mean c hn y - p.1 / n :=
      lt_of_lt_of_le (by norm_num) (excess_bound hn hm hp)
    refine le_trans (b := raw c hn y (liftPoint n (mean c hn y) p)) ?_ ?_
    · by_cases h : a = rate (mean c hn y - p.1 / n) (p.2 / n)
      · rw [h, liftPoint]
      unfold liftPoint
      simp only [raw, ite_eq_left hp.1]
      exact (sample_profile_strict hn y hc hp.1 hu (mean_sum c hn y) ha h).le
    · rw [he, (raw_profile hc hn hm (p := p) (Or.inr hp)).2]
      exact add_le_add_right ((fit_max c hn y).1 (Or.inr hp)) _
  · change 0 < a at ha
    change p.2 = 0 at ht
    change p.1 ≤ 0 at hx
    have hL : first hn y + p.1 / (n * c) ≤ first hn y :=
      add_le_of_nonpos_right (div_nonpos_of_nonpos_of_nonneg hx (by positivity))
    have h := (sharp_max hn y hc (by linarith : 0 < mean c hn y)
      (mean_sum c hn y) ha hL).1
    have hq0 : 0 ≤ objective c hn y (fit c n y) := by
      have h0 : objective c hn y 0 = 0 := by simp [objective]
      exact h0.ge.trans ((fit_max c hn y).1 (Or.inl rfl))
    change raw c hn y (p,a) ≤ raw c hn y (liftPoint n (mean c hn y) (fit c n y))
    rw [he]
    simp only [raw, ht, lt_self_iff_false, ite_false]
    exact h.trans (le_add_of_nonneg_right hq0)

theorem raw_ae (e : ℝ) (hc : 0 < c) :
    ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, ∀ hn : 0 < n,
      let y := obs e c n x
      let q := liftPoint n (centered x n) (fit c n y)
      q ∈ rawChart n ∧ IsMaxOn (raw c hn y) (rawChart n) q := by
  filter_upwards [Twopiece4GedPathLaw.raw_positive, centered_ae] with x hx hm
  filter_upwards [hm.eventually (le_mem_nhds (by norm_num : (19 : ℝ) / 20 < 1))] with n hn'
  intro hn
  dsimp only
  rw [← mean_obs e hc hn hx]
  exact raw_max hc hn (by rw [mean_obs e hc hn hx]; exact hn')

#print axioms fit_max
#print axioms raw_max
#print axioms raw_ae

end Asymptotics.LeftEMGEdgeSample
