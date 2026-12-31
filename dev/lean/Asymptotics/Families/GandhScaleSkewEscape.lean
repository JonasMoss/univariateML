module

public import Asymptotics.Families.GandhScaleSkewModel
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Excluding unbounded skew for Tukey scale and skew fits

For v positive let r be the scale divided by v. The zero-ratio limit
pays a Gaussian penalty on the negative side. Near a positive limiting
ratio c, a point at −c can gain at most log v with an arbitrarily large
subtraction, while points above −c lose at least log v up to a constant.
The subtraction matters when the two multiplicities are equal.

## Deviations

This file considers one orientation at a time. Its conclusion is uniform
in all positive scales and concerns nonempty samples with h positive.
-/

@[expose] public section

open Real Set Filter Topology UnivariateML GQuantile
open UnivariateML.Gandh UnivariateML.GandhTail UnivariateML.GandhSkew

namespace Asymptotics.GandhScaleSkew

noncomputable section

variable {n : ℕ} {h v y σ z r c : ℝ}

local notation "B" => ℝ × ℝ

def positive (y : ℝ) : ℝ := if 0 ≤ y then 1 else 0
def contact (c y : ℝ) : ℝ := if y = -c then 1 else 0

def nearZero (h y : ℝ) : ℝ :=
  if y = 0 then 0 else if y < 0 then -log |y| - h * log (h*|y|) else -h * log y

theorem low (hh : 0 < h) (y : ℝ) :
    ∀ᶠ p : B in atTop ×ˢ 𝓝 0, 0 < p.2 →
      h * L h y p.1 (p.1 * p.2) ≤ nearZero h y + central h y * (-log p.2) -
        h * positive y * log p.1 := by
  have hv : Tendsto (fun p : B ↦ p.1) (atTop ×ˢ 𝓝 0) atTop := tendsto_fst
  have hr : Tendsto (fun p : B ↦ p.2) (atTop ×ˢ 𝓝 0) (𝓝 0) := tendsto_snd
  rcases lt_trichotomy y 0 with hy|hy|hy
  · have ha := abs_pos.mpr hy.ne
    have hd : Tendsto (fun p : B ↦ p.2 * W h 1) (atTop ×ˢ 𝓝 0) (𝓝 0) := by
      simpa using hr.mul_const (W h 1)
    filter_upwards [hv.eventually (eventually_gt_atTop 0), hd.eventually (gt_mem_nhds ha)]
      with p hp he hr'
    have hs := mul_pos hp hr'
    let z := Z h y p.1 (p.1 * p.2)
    have hz : F h p.1 (p.1 * p.2) z = y := evaluate hh hs _ _
    have h1 := gap hh hp hr' hz hy one_pos he.le
    have hj := (le_mul_of_one_le_right (mul_pos hh ha).le h1.le).trans (jtail hs hz)
    have hl := log_le_log ha (cover hp hr' hz hy).le
    rw [log_mul hr'.ne' (wpos h z).ne', W, log_exp] at hl
    rw [log_at hh hs hz]
    simp only [nearZero, central, positive, hy.ne, hy, not_le.mpr hy, ↓reduceIte]
    linarith [mul_le_mul_of_nonneg_left (log_le_log (mul_pos hh ha) hj) hh.le]
  · subst y
    filter_upwards [hv.eventually (eventually_gt_atTop 0)] with p hp hr'
    rw [center hh (mul_pos hp hr'), log_mul hp.ne' hr'.ne']
    simp [nearZero, central, positive]
    linarith
  filter_upwards [hv.eventually (eventually_gt_atTop 0)] with p hp hr'
  have hs := mul_pos hp hr'
  let z := Z h y p.1 (p.1 * p.2)
  have hz : F h p.1 (p.1 * p.2) z = y := evaluate hh hs _ _
  have hj := (le_add_of_nonneg_left hs.le).trans (jbound hh hs hz)
  have hl := log_le_log (mul_pos hp hy) hj
  rw [log_mul hp.ne' hy.ne'] at hl
  rw [log_at hh hs hz]
  simp only [nearZero, central, positive, hy.ne', hy.le, not_lt.mpr hy.le, ↓reduceIte]
  linarith [mul_le_mul_of_nonneg_left hl hh.le, mul_nonneg hh.le (sq_nonneg z)]

theorem low_sum {x : Fin n → ℝ} (hn : 0 < n) (hh : 0 < h) (hp : Pass h x) (b : ℝ) :
    ∀ᶠ p : B in atTop ×ˢ 𝓝 0, 0 < p.2 → total h x p.1 (p.1 * p.2) < b := by
  have hv : Tendsto (fun p : B ↦ log p.1) (atTop ×ˢ 𝓝 0) atTop :=
    Real.tendsto_log_atTop.comp tendsto_fst
  have hr : Tendsto (fun p : B ↦ p.2) (atTop ×ˢ 𝓝 0) (𝓝 0) := tendsto_snd
  obtain ⟨j, hj⟩ := hp.side hn
  have hm : 0 < ∑ i, positive (x i) := by
    refine Finset.sum_pos' (fun i _ ↦ ?_) ⟨j, Finset.mem_univ _, by simp [positive, hj]⟩
    unfold positive
    split <;> norm_num
  have ht := hv.eventually (eventually_gt_atTop
    (((∑ i, nearZero h (x i)) - h*b) / (h * ∑ i, positive (x i))))
  filter_upwards [ht, hr.eventually (gt_mem_nhds one_pos),
    eventually_all.mpr fun i ↦ low hh (x i)] with p hl hr' hi hs
  have hu := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hi i hs
  simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum,
    ← Finset.sum_mul] at hu
  apply (mul_lt_mul_iff_right₀ hh).mp
  unfold total
  apply hu.trans_lt
  have he := mul_nonpos_of_nonpos_of_nonneg hp.median
    (neg_nonneg.mpr (Real.log_nonpos hs.le hr'.le))
  linarith [(div_lt_iff₀ (mul_pos hh hm)).mp hl]

theorem squeeze (hh : 0 < h) (hc : 0 < c) (M : ℝ) :
    ∀ᶠ p : B in atTop ×ˢ 𝓝 c, 0 < p.2 →
      L h (-c) p.1 (p.1 * p.2) ≤ log p.1 - M := by
  let T := exp M / (h*c)
  have ht : h*c*T = exp M := mul_div_cancel₀ _ (mul_pos hh hc).ne'
  have hv : Tendsto (fun p : B ↦ p.1) (atTop ×ˢ 𝓝 c) atTop := tendsto_fst
  have hr : Tendsto (fun p : B ↦ p.2) (atTop ×ˢ 𝓝 c) (𝓝 c) := tendsto_snd
  filter_upwards [hv.eventually (eventually_gt_atTop 1),
    hv.eventually (eventually_gt_atTop (exp M / (c/2 * exp (-T)))),
    hr.eventually (lt_mem_nhds (half_lt_self hc))] with p hp hu hr' hr''
  have hp' : 0 < p.1 := by linarith
  have hs := mul_pos hp' hr''
  let z := Z h (-c) p.1 (p.1 * p.2)
  have hz : F h p.1 (p.1 * p.2) z = -c := evaluate hh hs _ _
  have hJ := jpos hh hs p.1 z
  have hj : exp M ≤ p.1 * J h p.1 (p.1 * p.2) z := by
    rcases le_total T (p.1 * |z|) with hl|hl
    · have ht' := jtail hs hz
      rw [abs_neg, abs_of_pos hc] at ht'
      linarith [mul_le_mul_of_nonneg_left hl (mul_pos hh hc).le,
        mul_le_mul_of_nonneg_left ht' hp'.le]
    have h₁ : exp (-T) ≤ exp (p.1*z) := exp_le_exp.mpr (by
      linarith [mul_le_mul_of_nonneg_left (neg_le_abs z) hp'.le])
    have h₂ : p.1 * (c/2 * exp (-T)) ≤ J h p.1 (p.1 * p.2) z := by
      apply le_trans _ (jac_floor _ _ hs hh.le)
      change _ ≤ p.1 * p.2 * W h z * exp (p.1*z)
      rw [← mul_assoc]
      exact mul_le_mul ((mul_le_mul_of_nonneg_left hr'.le hp'.le).trans
        (le_mul_of_one_le_right hs.le (wge hh z))) h₁ (exp_pos _).le
        (mul_pos hs (wpos h z)).le
    exact ((div_lt_iff₀ (by positivity)).mp hu).le.trans
      (h₂.trans (le_mul_of_one_le_left hJ.le hp.le))
  have hl := log_le_log (exp_pos _) hj
  rw [log_exp, log_mul hp'.ne' hJ.ne'] at hl
  rw [log_at hh hs hz]
  linarith [sq_nonneg z]

theorem radial (hh : 0 < h) (hc : 0 < c) (y : ℝ) :
    ∃ C : ℝ, ∀ M : ℝ, ∀ᶠ p : B in atTop ×ˢ 𝓝 c, 0 < p.2 →
      L h y p.1 (p.1 * p.2) ≤ C + edge c y * log p.1 - contact c y * M := by
  have hv : Tendsto (fun p : B ↦ p.1) (atTop ×ˢ 𝓝 c) atTop := tendsto_fst
  have hr : Tendsto (fun p : B ↦ p.2) (atTop ×ˢ 𝓝 c) (𝓝 c) := tendsto_snd
  rcases lt_trichotomy y (-c) with hy|hy|hy
  · have hn : y < 0 := by linarith
    have hy' : c < |y| := by rw [abs_of_neg hn]; linarith
    have hw : Tendsto (fun t ↦ c * W h t) (𝓝[>] 0) (𝓝 c) := by
      have hcon : Continuous (fun t ↦ c * W h t) := by unfold W; fun_prop
      simpa [W] using (hcon.tendsto 0).mono_left nhdsWithin_le_nhds
    have ht : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t := self_mem_nhdsWithin
    obtain ⟨d, hd, hd'⟩ := (ht.and (hw.eventually (gt_mem_nhds hy'))).exists
    change 0 < d at hd
    refine ⟨-log (h * |y| * d), fun M ↦ ?_⟩
    filter_upwards [hv.eventually (eventually_gt_atTop 0),
      (hr.mul_const (W h d)).eventually (gt_mem_nhds hd')] with p hp he hr'
    have hs := mul_pos hp hr'
    let z := Z h y p.1 (p.1 * p.2)
    have hz : F h p.1 (p.1 * p.2) z = y := evaluate hh hs _ _
    have h1 := gap hh hp hr' hz hn hd he.le
    have ha := abs_pos.mpr hn.ne
    have hl := log_le_log (mul_pos (mul_pos hh ha) hd)
      ((mul_le_mul_of_nonneg_left h1.le (mul_pos hh ha).le).trans (jtail hs hz))
    rw [log_at hh hs hz]
    simp only [edge, contact, hy.ne, not_lt.mpr hy.le, ↓reduceIte]
    linarith [sq_nonneg z]
  · subst y
    refine ⟨0, fun M ↦ ?_⟩
    simpa [edge, contact] using squeeze hh hc M
  have hd : 0 < (c + y)/2 := by linarith
  refine ⟨-log ((c + y)/2), fun M ↦ ?_⟩
  filter_upwards [hv.eventually (eventually_gt_atTop 0),
    (hr.add_const y).eventually (lt_mem_nhds (half_lt_self (by linarith : 0 < c+y)))]
    with p hp he hr'
  have hs := mul_pos hp hr'
  let z := Z h y p.1 (p.1 * p.2)
  have hz : F h p.1 (p.1 * p.2) z = y := evaluate hh hs _ _
  have hj := jbound hh hs hz
  rw [← mul_add] at hj
  have hl := log_le_log (mul_pos hp hd) ((mul_le_mul_of_nonneg_left he.le hp.le).trans hj)
  rw [log_mul hp.ne' hd.ne'] at hl
  rw [log_at hh hs hz]
  simp only [edge, contact, hy.ne', hy, ↓reduceIte]
  linarith [sq_nonneg z]

theorem radial_sum {x : Fin n → ℝ} (hn : 0 < n) (hh : 0 < h) (hp : Pass h x)
    (b : ℝ) (hc : 0 < c) :
    ∀ᶠ p : B in atTop ×ˢ 𝓝 c, 0 < p.2 → total h x p.1 (p.1 * p.2) < b := by
  choose C hC using fun i ↦ radial hh hc (x i)
  have hv : Tendsto (fun p : B ↦ log p.1) (atTop ×ˢ 𝓝 c) atTop :=
    Real.tendsto_log_atTop.comp tendsto_fst
  obtain ⟨j, hj⟩ := hp.side hn
  have ha : 0 < ∑ i, (contact c (x i) - edge c (x i)) := by
    refine Finset.sum_pos' (fun i _ ↦ ?_) ⟨j, Finset.mem_univ _, ?_⟩
    · unfold contact edge
      split_ifs <;> norm_num
    · have hl : -c < x j := by linarith
      simp [contact, edge, hl.ne', hl]
  let M := ((∑ i, C i) - b) / ∑ i, (contact c (x i) - edge c (x i))
  have hl : (∑ i, C i) - b = M * ∑ i, (contact c (x i) - edge c (x i)) :=
    (div_mul_cancel₀ _ ha.ne').symm
  rw [Finset.sum_sub_distrib] at hl
  filter_upwards [hv.eventually (eventually_gt_atTop (M+1)),
    eventually_all.mpr fun i ↦ hC i (M+1)] with p hv' hi hs
  have hu := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hi i hs
  simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.sum_mul] at hu
  unfold total
  apply hu.trans_lt
  rw [Finset.sum_sub_distrib] at ha
  have he := mul_le_mul_of_nonpos_left hv'.le (hp.spike c hc)
  linarith

theorem Pass.escape {x : Fin n → ℝ} (hp : Pass h x) (hn : 0 < n) (hh : 0 < h)
    (b : ℝ) : ∀ᶠ v in atTop, ∀ σ : ℝ, 0 < σ → total h x v σ < b := by
  let R := 1 + ∑ i, |x i|
  let K := Icc (0 : ℝ) R
  have hk : IsCompact K := isCompact_Icc
  have hu : ∀ᶠ p : B in atTop ×ˢ 𝓝ˢ K, 0 < p.2 → total h x p.1 (p.1 * p.2) < b := by
    rw [hk.prod_nhdsSet_eq_biSup]
    refine eventually_iSup.mpr fun c ↦ eventually_iSup.mpr fun hc ↦ ?_
    rcases hc.1.eq_or_lt with he|he
    · subst c
      exact low_sum hn hh hp b
    exact radial_sum hn hh hp b he
  have ht : ∀ᶠ v : ℝ in atTop, ∀ r ∈ K, 0 < r → total h x v (v * r) < b :=
    hu.curry.mono fun _ hu ↦ hu.self_of_nhdsSet
  have hn' : (0 : ℝ) < n := by positivity
  filter_upwards [ht, eventually_gt_atTop 0,
    Real.tendsto_log_atTop.eventually (eventually_gt_atTop (-b/n))] with v ht' hv hl σ hs
  have hr := div_pos hs hv
  by_cases he : σ/v ≤ R
  · simpa only [mul_div_cancel₀ _ hv.ne'] using ht' _ ⟨hr.le, he⟩ hr
  have hb := (lt_div_iff₀ hv).mp (lt_of_not_ge he)
  have hi (i : Fin n) : L h (x i) v σ ≤ -log v := by
    let z := Z h (x i) v σ
    have hz : F h v σ z = x i := evaluate hh hs v (x i)
    have hR : 1 - x i ≤ R := by
      unfold R
      linarith [Finset.single_le_sum (f := fun j ↦ |x j|) (fun _ _ ↦ abs_nonneg _)
        (Finset.mem_univ i), neg_le_abs (x i)]
    have hj : v ≤ J h v σ z := by
      linarith [mul_le_mul_of_nonneg_right hR hv.le, jbound hh hs hz]
    rw [log_at hh hs hz]
    linarith [log_le_log hv hj, sq_nonneg z]
  have hs' := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hi i
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hs'
  exact hs'.trans_lt (by linarith [(div_lt_iff₀ hn').mp hl])

end
end Asymptotics.GandhScaleSkew
end
