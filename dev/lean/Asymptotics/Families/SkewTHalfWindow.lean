module

public import Asymptotics.Families.SkewTHalfPenalty
public import Asymptotics.Families.HalfSkewStudentConfine
public import Asymptotics.Families.LeftEMGEdgeUnique
import Mathlib.Analysis.Complex.ExponentialBounds

set_option linter.style.header false

/-! # A common window for skew-t edge comparisons

The Student CDF need not be log concave on the negative half-line.
Pairing opposite ranks still works. If their arguments sum to at most
zero, symmetry bounds the sum of their probabilities by one and their
product by a quarter. The actual skew-t residual transformation preserves
this pairing because it is odd and increasing.

## Deviations

The finite window requires a bound on the bulk gain, sufficiently many
early ranks below an affine envelope and a lower bound on the bulk scale
in spacing units. The limiting experiment needs only the good path event.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfWindow
open SkewTHalfPenalty SkewStudentCDF HalfSkewStudentConfine
open LeftEMGEdgeWindow (Point smooth)
open LeftEMGEdgeUnique (good)
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw

noncomputable def limit (t : ℝ) (x : ℕ → ℝ) (p : Point) :=
  if 0 < p.2 then p.1 - penalty t x p.1 p.2 else 0

variable {k a R : ℝ}

/-- At R = 0 total division gives the unmodified limiting argument. -/
noncomputable def arg (k R a z : ℝ) := (z/a) / sqrt (1 + k*(z/R)^2)

theorem arg_neg (k R a z : ℝ) : arg k R a (-z) = -arg k R a z := by
  simp [arg, neg_div]

private theorem arg_le (hk : 0 ≤ k) (ha : 0 < a) {x y : ℝ} (hx : 0 ≤ x) (h : x ≤ y) :
    arg k R a x ≤ arg k R a y := by
  have hy := hx.trans h
  have hp (z : ℝ) : 0 < 1 + k*(z/R)^2 := by positivity
  unfold arg
  rw [div_right_comm, div_right_comm y, div_le_div_iff_of_pos_right ha,
    div_le_div_iff₀ (sqrt_pos.mpr (hp x)) (sqrt_pos.mpr (hp y))]
  apply (sq_le_sq₀ (by positivity) (by positivity)).mp
  rw [mul_pow, mul_pow, sq_sqrt (hp y).le, sq_sqrt (hp x).le, div_pow, div_pow]
  have he : x^2 * (k * (y^2/R^2)) = y^2 * (k * (x^2/R^2)) := by ring
  linarith only [he, pow_le_pow_left₀ hx h 2]

theorem arg_mono (hk : 0 ≤ k) (R : ℝ) (ha : 0 < a) : Monotone (arg k R a) := by
  intro x y h
  rcases le_total 0 x with hx|hx
  · exact arg_le hk ha hx h
  rcases le_total y 0 with hy|hy
  · have he := arg_le (R := R) hk ha (neg_nonneg.mpr hy) (neg_le_neg h)
    rwa [arg_neg, arg_neg, neg_le_neg_iff] at he
  exact (div_nonpos_of_nonpos_of_nonneg (div_nonpos_of_nonpos_of_nonneg hx ha.le)
    (sqrt_nonneg _)).trans (by unfold arg; positivity)

theorem pair (hk : k ∈ Icc (0 : ℝ) 1) (R : ℝ) (ha : 0 < a)
    (z w : ℝ) (h : z + w ≤ 0) :
    log 2 + log 2 ≤ loss k (arg k R a z) + loss k (arg k R a w) := by
  have hm := (cdf_strictMono hk).monotone ((arg_mono hk.1 R ha)
    (show z ≤ -w by linarith only [h]))
  rw [arg_neg, cdf_reflect hk.1] at hm
  have hp := cdfInv_pos hk.1 (arg k R a z)
  have hq := cdfInv_pos hk.1 (arg k R a w)
  have hh : cdfInv k (arg k R a z) * cdfInv k (arg k R a w) ≤ (2*2:ℝ)⁻¹ := by
    nlinarith [mul_le_mul_of_nonneg_right hm hq.le,
      sq_nonneg (cdfInv k (arg k R a w) - 1/2)]
  have hl := log_le_log (mul_pos hp hq) hh
  rw [log_mul hp.ne' hq.ne', log_inv, log_mul two_ne_zero two_ne_zero] at hl
  unfold loss
  linarith only [hl]

private theorem loss_cont (z : ℝ) :
    ContinuousOn (fun k ↦ loss k z) (Icc (0 : ℝ) 1) := by
  have h := cdfInv_continuousOn.comp
    (continuous_id.prodMk (continuous_const (y := z))).continuousOn
    (show MapsTo (fun k ↦ (k,z)) (Icc (0 : ℝ) 1) cdfDomain from fun _ h ↦ h.1)
  exact (h.log (fun k hk ↦ (cdfInv_pos hk.1 z).ne')).neg

private theorem tail (M : ℝ) :
    ∃ L : ℝ, 0 < L ∧ ∀ k ∈ Icc (0 : ℝ) 1, M < loss k (-L) := by
  have hn : (Icc (0 : ℝ) 1).Nonempty := ⟨0,le_rfl,zero_le_one⟩
  choose f hf hm using fun L : ℝ ↦ isCompact_Icc.exists_isMinOn hn (loss_cont (-L))
  have ht := cdf_atBot_moving (t := f) (Eventually.of_forall hf)
    (tendsto_neg_atTop_atBot (G := ℝ))
  obtain ⟨L, hL, h⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    (ht.eventually (gt_mem_nhds (exp_pos (-M))))).exists
  refine ⟨L,hL,fun k hk ↦ lt_of_lt_of_le ?_ (hm L hk)⟩
  unfold loss
  rw [lt_neg, log_lt_iff_lt_exp (cdfInv_pos (hf L).1 _)]
  exact h

private theorem near_bound :
    ∃ η : ℝ, 0 < η ∧ ∀ k ∈ Icc (0 : ℝ) 1, ∀ R a : ℝ, 0 < a →
      ∀ z ≤ a, η ≤ loss k (arg k R a z) := by
  obtain ⟨u,hu,hm⟩ := isCompact_Icc.exists_isMinOn
    (show (Icc (0 : ℝ) 1).Nonempty from ⟨0,le_rfl,zero_le_one⟩) (loss_cont 1)
  refine ⟨_,loss_pos hu 1,fun t ht r w hw z hz ↦ (hm ht).trans (loss_antitone ht ?_)⟩
  apply (arg_mono ht.1 r hw hz).trans
  have h : 1 ≤ sqrt (1 + t*(w/r)^2) := by
    rw [one_le_sqrt]
    exact le_add_of_nonneg_right (by positivity [ht.1])
  unfold arg
  rw [div_self hw.ne']
  exact (div_le_one (by linarith)).mpr h

private theorem away_from_zero (M : ℝ) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ k ∈ Icc (0 : ℝ) 1, ∀ R : ℝ, R = 0 ∨ 1 ≤ R →
      ∀ d a : ℝ, 0 < a → 0 ≤ d → d ≤ M →
      loss k (arg k R a (-d)) ≤ 11/10*d → ε ≤ a := by
  obtain ⟨L,hL,h⟩ := tail (11/10*M)
  refine ⟨1/4/L, by positivity, ?_⟩
  intro t ht r hr d w hw hd hdm hwin
  have hsmall : 1/2 ≤ d := by
    have h₀ := pair ht r hw (-d) (-d) (by linarith)
    linarith only [log_two_gt_d9, hwin, h₀]
  have hr' : (1/2 : ℝ)/r ∈ Icc (0 : ℝ) 1 := by
    rcases hr with rfl | hr
    · norm_num
    exact ⟨by positivity, (div_le_one (by linarith)).mpr (by linarith)⟩
  have hden : sqrt (1+t*((1/2)/r)^2) ≤ 2 := by
    have hsq := pow_le_pow_left₀ hr'.1 hr'.2 2
    have := mul_le_mul_of_nonneg_right ht.2 (sq_nonneg ((1/2)/r))
    rw [sqrt_le_iff]
    constructor <;> nlinarith
  by_contra! hlt
  have ha : L ≤ arg t r w d := by
    apply le_trans _ (arg_mono ht.1 r hw hsmall)
    unfold arg
    rw [le_div_iff₀ (by positivity [ht.1]), le_div_iff₀ hw]
    have hwL := (lt_div_iff₀ hL).mp hlt
    nlinarith [mul_le_mul_of_nonneg_left hden (mul_pos hL hw).le]
  rw [arg_neg] at hwin
  have hl := loss_antitone ht (neg_le_neg ha)
  linarith only [h t ht,hl,hwin,hdm]

/-- The first observation bounds the width from below and the early
ranks bound displacement and width from above, uniformly in inverse df. -/
theorem window {B : ℝ} (hB : 0 ≤ B) :
    ∃ J : ℕ, ∃ ε M : ℝ, 0 < ε ∧
      ∀ {N : ℕ} {y : ℕ → ℝ} {t r d w : ℝ}, t ∈ Icc (0 : ℝ) 1 → r = 0 ∨ 1 ≤ r →
      J ≤ N → 0 < w → 2*d ≤ 6/5*N → (∀ i < N, y i ≤ B + 6/5*i) →
      (∀ m ≤ N, loss t (arg t r w (-d)) +
        ∑ i ∈ Finset.range m, loss t (arg t r w (y i-d)) ≤ 11/10 * max d 0) →
      (d,w) ∈ Icc (0 : ℝ) M ×ˢ Icc ε M := by
  obtain ⟨η,hη,hn⟩ := near_bound
  obtain ⟨J,M,_,hw⟩ := SmoothingGap.paired_window
    (show 0 < log 2 by linarith [log_two_gt_d9]) hη hB
    (by norm_num : (0 : ℝ)<6/5) (by norm_num : (0 : ℝ)<11/10)
    (by linarith [log_two_gt_d9])
  obtain ⟨ε,hε,hgap⟩ := away_from_zero M
  refine ⟨J,ε,M,hε,?_⟩
  intro N y t r d w ht hr hJ hw' hN hy h
  have hl := loss_pos ht (arg t r w (-d))
  have hf := h 0 (Nat.zero_le N)
  rw [Finset.range_zero, Finset.sum_empty, add_zero] at hf
  have hd : 0 ≤ d := by
    by_contra! hd
    rw [max_eq_right hd.le] at hf
    linarith
  simp only [max_eq_left hd] at h hf
  obtain ⟨_,hdM,hwM⟩ := hw hJ hN hy (pair ht r hw') (hn t ht r w hw')
    (fun m hm ↦ (le_add_of_nonneg_left hl.le).trans (h m hm))
  exact ⟨⟨hd,hdM⟩,hgap t ht r hr d w hw' hd hdM hf,hwM⟩

theorem confined {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) {x : ℕ → ℝ} (hx : x ∈ good) :
    ∃ K : Set Point, IsCompact K ∧ K ⊆ smooth ∧
      ∀ p ∈ smooth, 0 ≤ limit t x p → p ∈ K := by
  obtain ⟨hp,hg,B,hB,hu⟩ := hx
  obtain ⟨J,ε,M,hε,hw⟩ := window hB
  refine ⟨Icc (0 : ℝ) M ×ˢ Icc ε M,isCompact_Icc.prod isCompact_Icc, ?_, ?_⟩
  · exact fun _ h ↦ hε.trans_le h.2.1
  rintro ⟨d,a⟩ ha h
  change 0 < a at ha
  simp only [limit, ite_eq_left ha, sub_nonneg, penalty] at h
  obtain ⟨N,hN⟩ := exists_nat_gt (2*d)
  have hn : 2*d ≤ 6/5*((max J N : ℕ) : ℝ) := by
    have hn' : (N:ℝ) ≤ (max J N : ℕ) := Nat.cast_le.mpr (le_max_right _ _)
    linarith [Nat.cast_nonneg (α := ℝ) N]
  refine hw (y := gap x) ht (Or.inl rfl) (le_max_left J N) ha hn ?_ ?_
  · intro i _
    linarith [hu i,Nat.cast_nonneg (α := ℝ) i]
  intro m _
  simp only [arg, div_zero, ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow,
    mul_zero, add_zero, sqrt_one, div_one]
  have hs := (penalty_summable ht hp hg d ha).sum_le_tsum
    (Finset.range m) (fun _ _ ↦ loss_nonneg ht _)
  apply (add_le_add_right hs _).trans
  exact h.trans (by linarith [le_max_left d 0,le_max_right d 0])

theorem attained {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) {x : ℕ → ℝ} (hx : x ∈ good) :
    ∃ p ∈ insert (0 : Point) smooth, IsMaxOn (limit t x) (insert 0 smooth) p := by
  obtain ⟨K,hK,hS,hconf⟩ := confined ht hx
  have hz : limit t x 0 = 0 := by simp [limit]
  by_cases hp : ∃ p ∈ smooth, 0 < limit t x p
  · obtain ⟨p,hp,hpos⟩ := hp
    have hc : ContinuousOn (limit t x) K := by
      have h := penalty_continuous ht hx.1 hx.2.1
      exact (continuous_fst.continuousOn.sub (h.mono hS)).congr
        (fun z hz ↦ ite_eq_left (show 0 < z.2 from hS hz))
    obtain ⟨p',hp',hm⟩ := hK.exists_isMaxOn ⟨p,hconf p hp hpos.le⟩ hc
    refine ⟨p', Or.inr (hS hp'), ?_⟩
    have hge := hpos.le.trans (hm (hconf p hp hpos.le))
    rintro q (rfl|hq)
    · exact hz.le.trans hge
    exact (le_total (limit t x q) 0).elim (fun h ↦ h.trans hge) (fun h ↦ hm (hconf q hq h))
  · refine ⟨0,Or.inl rfl,?_⟩
    rintro q (rfl|hq)
    · exact le_rfl
    exact (le_of_not_gt fun h ↦ hp ⟨q,hq,h⟩).trans hz.ge

end Asymptotics.SkewTHalfWindow
