module

public import Asymptotics.Families.SgedMean
import all Asymptotics.Families.GedWinnerContact
import all UnivariateML.Family.TwoPieceGED

set_option linter.style.header false

/-! # Which SGED side vanishes at a held-mean uniform limit?

The side touching the best centred uniform must lose its width fraction
if the positive total temperature tends to zero. Otherwise its first mark
alone would cost more than the possible gain over that uniform.

## Deviations

This is pathwise along converging fits with eventually positive total
temperature. The limiting first depths must differ.
-/

@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment Rate2EndpointCriterion Twopiece3SgedUniformChart
open SgedFree (Trial width score height covers cost)

variable {w : Path} {x : Trial} {n : ℕ} {b : Bool}

private noncomputable def share (b : Bool) (x : Trial) := if b then x.2.1 else 1 - x.2.1
private noncomputable def disp (b : Bool) (x : Trial) := if b then x.1.1 else x.1.2

private theorem centred_uniform (hn : 0 < n) (hx : fits w n x)
    (hb : start false w n b ≤ start false w n (!b))
    (hR : 0 < 1 - 2 * start false w n b / n) :
    -(n : ℝ) * log (1 - 2 * start false w n b / n) ≤ score w n x := by
  let e := start false w n b
  let y : Trial := ((-e,-e),0,0)
  have hw : width n y = 1 - 2 * e / n := by
    simp only [width, totalWidth, y]
    ring
  have he (c : Bool) : 0 ≤ start false w n c + -e := by
    rw [← sub_eq_add_neg, sub_nonneg]
    cases b <;> cases c <;> first | exact le_rfl | exact hb
  have hy : y ∈ domain w n := by
    refine ⟨⟨⟨le_rfl, zero_le_one⟩, ⟨le_rfl, Nat.cast_nonneg _⟩,
      hw.symm ▸ hR, fun _ ↦ he true, fun _ ↦ he false⟩, ?_⟩
    simpa [mean, y, SgedFreeMoments.out_zero (show (0 : ℝ) * 0 = 0 by simp),
      SgedFreeMoments.out_zero (show (1 : ℝ) * 0 = 0 by simp)] using
      SgedFreeMoments.out_mean hn le_rfl (-e) (-e) 0
  have hs : score w n y = -(n : ℝ) * log (1 - 2 * start false w n b / n) := by
    simp [score, height, y, drift, cost, Twopiece4GedProfilePath.gammaTerm, e, two_mul]
  rw [← hs]
  exact hx.2 hy

private theorem mean_bound (hx : x ∈ domain w n)
    (hh : |halfExt (x.2.2 / n) - 1 / 2| ≤ x.2.2 / n) (b : Bool) :
    1 + 2 * disp b x / n - width n x ≤ 2 * (x.2.2 / n) * width n x := by
  have hr := hx.1.1
  have he := mul_le_of_le_one_right (abs_nonneg (halfExt (x.2.2 / n) - 1 / 2))
    (show |1 - 2 * x.2.1| ≤ 1 by rw [abs_le]; constructor <;> linarith [hr.1,hr.2])
  rw [← abs_mul, abs_le] at he
  have hl := mul_le_mul_of_nonneg_right (he.2.trans hh) hx.1.2.2.1.le
  have hu := mul_le_mul_of_nonneg_right ((neg_le_neg hh).trans he.1) hx.1.2.2.1.le
  have hm := hx.2
  rw [mean, SgedFreeMoments.mean, Rate2EndpointCriterion.join] at hm
  have hw : width n x = 1 + (x.1.1 + x.1.2) / n := rfl
  simp only [width, div_eq_mul_inv] at hl hu hm hw ⊢
  cases b <;> simp only [disp, Bool.false_eq_true, ↓reduceIte] <;>
    linarith only [hl,hu,hm,hw]

private theorem contact_log {R W a e d t : ℝ}
    (hn : 0 < (n : ℝ)) (hW : 0 < W) (ha : 0 < a)
    (hR : 0 < R) (hE : R = 1 - 2 * e / n)
    (hm : 1 + 2 * d / n - W ≤ 2 * (t / n) * W) :
    log R - log W ≤ 2 * a * (max (1 - (e + d) / (n * (a * W))) 0 - 1) + 2 * (t / n) := by
  rw [← log_div hR.ne' hW.ne']
  apply (log_le_sub_one_of_pos (div_pos hR hW)).trans
  apply le_trans _ (add_le_add_left (mul_le_mul_of_nonneg_left
    (sub_le_sub (le_max_left _ (0 : ℝ)) (le_refl 1)) (by positivity : 0 ≤ 2 * a)) _)
  rw [hE]
  field_simp at hm ⊢
  linarith only [hm]

private theorem contact_cost (hw : Good w) (hf : BhattSigns.first w.1 b < n)
    (hx : fits w n x) (ht : 0 < x.2.2) (ha : 0 < share b x)
    (hb : start false w n b ≤ start false w n (!b))
    (hR : 0 < 1 - 2 * start false w n b / n)
    (hh : |halfExt (x.2.2 / n) - 1 / 2| ≤ x.2.2 / n) :
    ∃ s : ℝ, 0 ≤ s ∧ s ^ ((n : ℝ) / x.2.2) ≤
      x.2.2 * (3 + 2 * share b x * (((n : ℝ) / x.2.2) * (s - 1))) := by
  have hn := Nat.zero_le _ |>.trans_lt hf
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hW := hx.1.1.2.2.1
  let s := max (1 - (start false w n b + disp b x) / (n * (share b x * width n x))) 0
  refine ⟨s, le_max_right _ _, ?_⟩
  have hp : s ^ ((n : ℝ) / x.2.2) ≤ cost w b n (share b x) (width n x) (disp b x) x.2.2 := by
    change edgePower n (share b x * width n x) (disp b x) x.2.2 (start false w n b) ≤ _
    rw [cost, ite_eq_right (mul_pos ha ht).ne', GedMoving.sample, ← GedMoving.first_mark hw n b]
    exact Finset.single_le_sum (fun _ _ ↦ GedMoving.power_nonneg _ _ _ _ _)
      (Finset.mem_range.mpr hf)
  have hs : score w n x ≤ height n x - s ^ ((n : ℝ) / x.2.2) := by
    apply sub_le_sub_left
    cases b
    · exact hp.trans (le_add_of_nonneg_left (SgedFree.nonneg _ _ _ _ _ _ _))
    · exact hp.trans (le_add_of_nonneg_right (SgedFree.nonneg _ _ _ _ _ _ _))
  have hc := (centred_uniform hn hx hb hR).trans hs
  have hh' : height n x = -(n : ℝ) * log (width n x) -
      n * log (Gamma (1 + x.2.2 / n)) := by
    rw [height, drift, width, totalWidth, Twopiece4GedProfilePath.gammaTerm,
      sub_zero, neg_div, sub_neg_eq_add, neg_mul _ (log (Gamma _)), sub_eq_add_neg]
  rw [hh'] at hc
  have hlog := contact_log hn' hW ha hR rfl (mean_bound hx.1 hh b)
  have hg : -(x.2.2 / n) ≤ log (Gamma (1 + x.2.2 / n)) := by
    apply le_trans _ (UnivariateML.TwoPieceGED.logGamma_tangent (div_pos ht hn'))
    linarith only [mul_le_mul_of_nonneg_right (show eulerMascheroniConstant ≤ 1 by
      linarith [eulerMascheroniConstant_lt_two_thirds]) (div_pos ht hn').le]
  rw [show x.2.2 * (3 + 2 * share b x * (((n : ℝ) / x.2.2) * (s - 1))) =
      n * (2 * share b x * (s - 1) + 2 * (x.2.2 / n) + x.2.2 / n) by field_simp; ring]
  unfold s at *
  linarith only [hc, mul_le_mul_of_nonneg_left hlog hn'.le, mul_le_mul_of_nonneg_left hg hn'.le]

private theorem exclusion {δ : ℝ} (hδ : 0 < δ) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ᶠ v : ℝ in atTop, ∀ s t a : ℝ,
      0 ≤ s → 0 < t → t < ε → a ∈ Icc δ 1 →
      t * (3 + 2 * a * (v * (s - 1))) < s ^ v := by
  obtain ⟨ε,hε,h₁⟩ := GedWinnerContact.exclusion hδ
  obtain ⟨η,hη,h₂⟩ := GedWinnerContact.exclusion one_pos
  refine ⟨min ε η, by positivity, ?_⟩
  filter_upwards [h₁,h₂,eventually_ge_atTop 0] with v hL hR hv
  intro s t a hs ht h ha
  rcases le_total s 1 with hl | hr
  · refine lt_of_le_of_lt ?_ (hL s t hs ht (lt_min_iff.mp h).1)
    have hneg := mul_nonpos_of_nonneg_of_nonpos hv (sub_nonpos.mpr hl)
    exact mul_le_mul_of_nonneg_left (add_le_add_right
      (mul_le_mul_of_nonpos_right (mul_le_mul_of_nonneg_left ha.1 two_pos.le) hneg) _) ht.le
  · refine lt_of_le_of_lt ?_ (hR s t hs ht (lt_min_iff.mp h).2)
    have hpos := mul_nonneg hv (sub_nonneg.mpr hr)
    exact mul_le_mul_of_nonneg_left (add_le_add_right
      (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left ha.2 two_pos.le) hpos) _) ht.le

variable {u : ℕ → ℕ} {z : ℕ → Trial}

private theorem share_zero (hw : Good w) (hb : base false w b < base false w (!b))
    (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (hx : ∀ᶠ j in atTop, fits w (u j) (z j)) (ht : ∀ᶠ j in atTop, 0 < (z j).2.2)
    (hzero : x.2.2 = 0) : share b x = 0 := by
  have ha : Tendsto (fun j ↦ share b (z j)) atTop (𝓝 (share b x)) := by
    cases b
    · exact hz.snd_nhds.fst_nhds.const_sub 1
    · exact hz.snd_nhds.fst_nhds
  have hI : ∀ᶠ j in atTop, share b (z j) ∈ Icc (0 : ℝ) 1 := by
    filter_upwards [hx] with j hj
    have hr := hj.1.1.1
    cases b
    · exact ⟨sub_nonneg.mpr hr.2, sub_le_self _ hr.1⟩
    · exact hr
  by_contra hne
  have hpos := lt_of_le_of_ne (isClosed_Icc.mem_of_tendsto ha hI).1 (Ne.symm hne)
  obtain ⟨ε,hε,hgap⟩ := exclusion (half_pos hpos)
  have ht0 := hz.snd_nhds.snd_nhds
  rw [hzero] at ht0
  have hn : Tendsto (fun j ↦ (u j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hu
  have hv : Tendsto (fun j ↦ (u j : ℝ) / (z j).2.2) atTop atTop := by
    apply tendsto_atTop_mono' _ _ hn
    filter_upwards [ht, ht0.eventually (gt_mem_nhds zero_lt_one)] with j hj htj
    exact (le_div_iff₀ hj).mpr (mul_le_of_le_one_right (Nat.cast_nonneg _) htj.le)
  have hR : Tendsto (fun j ↦ 1 - 2 * start false w (u j) b / (u j : ℝ)) atTop (𝓝 1) := by
    simpa only [sub_zero] using!
      ((((start_limit hw false b).comp hu).const_mul 2).div_atTop hn).const_sub 1
  have hi := ((start_limit hw false b).comp hu).eventually_lt
    ((start_limit hw false (!b)).comp hu) hb
  suffices ∀ᶠ _j : ℕ in atTop, False from this.exists.choose_spec
  filter_upwards [hx, ht, hI, hi, hu.eventually (eventually_gt_atTop (BhattSigns.first w.1 b)),
      hR.eventually (lt_mem_nhds zero_lt_one), ha.eventually (lt_mem_nhds (half_lt_self hpos)),
      ht0.eventually (gt_mem_nhds hε), hv.eventually GedWinnerContact.half_bound,
      hv.eventually hgap] with j hj htj hIj hij hfj hRj haj hεj hh hg
  simp only [one_div, inv_div] at hh
  obtain ⟨s,hs,hc⟩ := contact_cost hw hfj hj htj ((half_pos hpos).trans haj) hij.le hRj
    (by simpa only [one_div] using hh)
  exact hc.not_gt (hg s _ _ hs htj hεj ⟨haj.le,hIj.2⟩)

/-- A convergent sequence of positive-temperature fits recovers the left
width fraction even at a two-sided hard limit. -/
theorem fraction_eq (hw : Good w) (hne : base false w true ≠ base false w false)
    (hu : Tendsto u atTop atTop) (hz : Tendsto z atTop (𝓝 x))
    (hx : ∀ᶠ j in atTop, fits w (u j) (z j)) (ht : ∀ᶠ j in atTop, 0 < (z j).2.2) :
    x.2.1 = fraction w (point x) := by
  have hsum : (point x).2.1 + (point x).2.2 = x.2.2 := by
    simp only [point, SgedFree.temps]
    ring
  rw [fraction, hsum]
  split
  next hzero =>
    rcases lt_or_gt_of_ne hne with h | h
    · rw [ite_eq_left h]
      exact share_zero (b := true) hw h hu hz hx ht hzero
    · rw [ite_eq_right h.not_gt]
      exact (sub_eq_zero.mp (show 1 - x.2.1 = 0 from
        share_zero (b := false) hw h hu hz hx ht hzero)).symm
  next hzero =>
    exact (mul_div_cancel_right₀ x.2.1 hzero).symm

end Asymptotics.SgedMean
