module

public import Asymptotics.Families.EdgeBothFlat
public import Asymptotics.Families.EdgeBothContact
import all Asymptotics.Families.EdgeMomentMargin

set_option linter.style.header false

/-! # Hard comparison for a constrained fit with free shape

Compare to the hard trial at the first observation. Both shape and log
broad width change to respect the moment constraints. The uniform slope
bound pays for this change using a fraction of the margin from the
join shift and thin-width normalization.

## Deviations

The deterministic inequalities require bounds on a shifted empirical
envelope and the two broad slopes. They apply to sufficiently large
sample sizes on a bounded window.
-/

public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

variable {L φ : ℝ → ℝ → ℝ} {N H : ℝ → ℝ} {ρ c v k K d e m ε : ℝ}
    {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}

private theorem bulk_gap {n : ℕ} {x : Fin n → ℝ} {D A Y : ℝ} {z w : JointParam}
    (hc : 0 < c) (hk : 0 < k) (hn : 0 < n)
    (henv : JoinEnvelope (φ (z 1)) ρ H) (hcon : JoinControl c ρ K H x)
    (hjoin : JoinSlope (φ (z 1)) k d x) (hscale : BothSlope N φ v ε e x)
    (hy : IsLeast (range fun i ↦ c * n * x i) Y)
    (hD : |D / (n * c)| ≤ d) (hY : |Y / (n * c)| ≤ min d e)
    (ht : |z 0| ≤ d) (hz : dist z (jointPoint v).truth ≤ e)
    (hw : dist w (jointPoint v).truth ≤ e) (hb : 1 / 2 ≤ exp (z 0))
    (hs : n * ε * dist z w ≤ A / 8 + k / (2 * c) * |D - Y|) :
    (∑ i, jointGain N φ v (x i) (D / (n * c)) z) - A / 8 -
      (∑ i, jointGain N φ v (x i) (Y / (n * c)) w) + k / (2 * c) * max (Y - D) 0 ≤
      (K + k / (2 * c)) * max (D - Y) 0 := by
  have hs' := (le_abs_self _).trans ((hscale _ (le_min_iff.mp hY).2 z w hz hw).trans hs)
  have heq :
      (∑ i, jointGain N φ v (x i) (D / (n * c)) z) -
        (∑ i, jointGain N φ v (x i) (Y / (n * c)) w) =
      ((∑ i, broadGain (φ (z 1)) (x i) (D / (n * c)) (z 0)) -
        (∑ i, broadGain (φ (z 1)) (x i) (Y / (n * c)) (z 0))) +
      ((∑ i, jointLog N φ (x i - Y / (n * c)) z) -
        (∑ i, jointLog N φ (x i - Y / (n * c)) w)) := by
    simp only [← Finset.sum_sub_distrib, ← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    unfold broadGain jointLog jointGain
    ring
  have hn' : 0 < (n : ℝ) := by positivity
  rcases le_total D Y with hd|hd
  · have hlo := hjoin _ _ _ hD (le_min_iff.mp hY).1 ht
      (div_le_div_of_nonneg_right hd (by positivity))
    rw [show k * n * (Y / (n * c) - D / (n * c)) =
      2 * (k / (2 * c)) * (Y - D) by field_simp] at hlo
    rw [max_eq_left (sub_nonneg.mpr hd), max_eq_right (sub_nonpos.mpr hd)]
    rw [abs_sub_comm, abs_of_nonneg (sub_nonneg.mpr hd)] at hs'
    linarith only [hlo, hs', heq]
  · obtain ⟨i, hi⟩ := hy.1
    have hnon : 0 ≤ Y := hi ▸ mul_nonneg (mul_nonneg hc.le hn'.le) (hcon.1 i).le
    have hup := henv.bound hn hc hcon.1 hnon hb (hcon.2.2 Y hy) hcon.2.1 D
    rw [min_eq_right hd, max_eq_left (sub_nonneg.mpr hd)] at hup
    rw [max_eq_right (sub_nonpos.mpr hd), max_eq_left (sub_nonneg.mpr hd)]
    rw [abs_of_nonneg (sub_nonneg.mpr hd)] at hs'
    linarith only [hup, hs', heq]

theorem Family.both_gap (h : Family L c v) (hv : m < v) (hc : BothChart v S G)
    (hpos : ∀ t > 0, 0 < L v t) (hk : 0 < k) (hd : 0 < d) :
    ∃ ε > 0, ∀ e > (0 : ℝ), ∀ ρ H,
      (∀ u ∈ Icc (v / 2) (2 * v), JoinEnvelope (φ u) ρ H) →
      ∀ K > (0 : ℝ), ∀ B > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop, ∀ x : Fin n → ℝ,
        JoinControl c ρ K H x → (∀ u, |u - v| ≤ d → JoinSlope (φ u) k d x) →
        BothSlope N φ v ε e x →
        ∀ D A r Y, LineExact L N φ v c m S x D A r →
          IsLeast (range fun i ↦ c * n * x i) Y → |D| ≤ B → ‖r‖ ≤ B →
          |Y| ≤ B → A ≤ δ → A = 0 ∧ D = Y := by
  have hp := h.peak
  have hμ : 0 < k / (2 * c) := by positivity
  obtain ⟨ε, hε, hcost⟩ := hc.contact_cost hp hμ hv h.shape
  refine ⟨ε, hε, ?_⟩
  intro e he ρ H henv K hK B hB
  obtain ⟨δ, hδ, hgap⟩ := h.first_gap hpos (add_pos hK hμ) (B + B)
  have hde := lt_min hd he
  have hlim := lt_min (lt_min hde hδ) (half_pos h.shape)
  refine ⟨min δ B, lt_min hδ hB, ?_⟩
  filter_upwards [eventually_gt_atTop 0, mean_contact_near hp one_pos hde B,
    small_log_window hδ hde B, hcost e he B hB, small_log_window hδ (half_pos hlim) B]
    with n hn hnear hwin hcost' hshape x hcon hjoin hscale D A r Y hm hy hD hr hY ha
  obtain ⟨t, ht, htpos, htS, hrnear, htnear, hshift⟩ :=
    hcost' D A Y r hD hm.1.1 (ha.trans (min_le_right ..)) hY hr hm.2.2.1
  have hz : Admissible (fun i ↦ c * n * x i) Y 0 :=
    ⟨le_rfl, fun _ i ↦ hy.2 (mem_range_self i)⟩
  have hfit := hm.2.2.2 Y 0 t hz ht (by rw [zero_div]; exact htS)
  unfold freeGain at hfit
  let u := jointTrial v n r 1
  have hu : |u - v| < min (min (min d e) δ) (v / 2) := by
    unfold u
    rw [jointTrial_one, add_sub_cancel_left]
    exact (hshape _ ((PiLp.norm_apply_le r 1).trans hr)).1.trans_lt (half_lt_self hlim)
  obtain ⟨hu', huv⟩ := lt_min_iff.mp hu
  obtain ⟨hu', huδ⟩ := lt_min_iff.mp hu'
  obtain ⟨hud, _⟩ := lt_min_iff.mp hu'
  have huv' : u ∈ Icc (v / 2) (2 * v) := by
    constructor <;> linarith only [(abs_lt.mp huv).1, (abs_lt.mp huv).2, h.shape]
  have hu0 := h.zero u ((half_pos h.shape).trans_le huv'.1)
  obtain ⟨hr', hb, hbδ⟩ := hwin _ ((PiLp.norm_apply_le r 0).trans hr)
  rw [← jointTrial_zero v] at hr' hb hbδ
  have hbulk := bulk_gap hp hk hn (henv u huv') hcon (hjoin u hud.le) hscale
    hy (le_min_iff.mp (hnear D hD).1).1 (hnear Y hY).1 (le_min_iff.mp hr').1 hrnear htnear hb hshift
  rw [sampleGain_zero (h.zero _ htpos)] at hfit
  rcases hm.1.1.eq_or_lt with ha₀|ha₀
  · refine ⟨ha₀.symm, ?_⟩
    obtain ⟨i, hi⟩ := hy.1
    have hle : D ≤ Y := (hm.1.2 ha₀.symm i).trans_eq hi
    rw [← ha₀, sampleGain_zero hu0] at hfit
    rw [← ha₀, max_eq_left (sub_nonneg.mpr hle), max_eq_right (sub_nonpos.mpr hle)] at hbulk
    apply hle.eq_or_lt.resolve_right
    intro hlt
    have hlt' := mul_pos hμ (sub_pos.mpr hlt)
    linarith only [hbulk, hfit, hlt']
  · have hM : D - Y ≤ B + B := by linarith [(abs_le.mp hD).2, (abs_le.mp hY).1]
    have ha' := ha.trans (min_le_left δ B)
    have hA := ha'.trans (le_mul_of_one_le_right hδ.le (Nat.one_le_cast.mpr hn))
    have hbase := le_trans (le_add_of_nonneg_right
      (mul_nonneg hμ.le (le_max_right (Y - D) 0))) hbulk
    have hbad := (hgap hy huδ (Or.inr ⟨hM, ha'⟩) (exp_pos _) hbδ ha₀ hA hbase).2
    rw [sampleGain_zero hu0, sampleGain] at hbad
    rw [sampleGain] at hfit
    exfalso
    linarith only [ha₀, hfit, hbad]
end Asymptotics.ThinEdge
