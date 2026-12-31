module

public import Asymptotics.Families.GandhLocationSkewBounds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainment for the Tukey median and skew with scale and tail fixed

For each orientation and each possible center in the data, compare
twice its multiplicity with the count on the right plus the count
on the left divided by h. If every comparison passes, the likelihood
vanishes uniformly as the skew diverges. Equality is included because
the peak has a strict loss relative to v².

## Deviations

Only h > 0 is considered here. The case h = 0 has unbounded
likelihood on every nonempty sample.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GandhScaleSkew

namespace Asymptotics.GandhLocationSkew

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {σ h v m t y z d : ℝ}

def gain (h y : ℝ) : ℝ := if y = 0 then 2 else if y < 0 then -(1/h) else -1

def check (h : ℝ) (x : Fin n → ℝ) :=
  ∀ j, ∑ i, gain h (x i - x j) ≤ 0

def passes (h : ℝ) (x : Fin n → ℝ) := check h x ∧ check h (-x)

def fit (h σ : ℝ) (x : Fin n → ℝ) (m v : ℝ) := total h (fun i ↦ x i - m) v σ

theorem reflect (hh : 0 < h) (hs : 0 < σ) (x : Fin n → ℝ) (m v : ℝ) :
    fit h σ (-x) (-m) (-v) = fit h σ x m v := by
  simpa only [fit,Pi.neg_def,neg_sub_neg,neg_sub] using total_flip hh hs v (fun i ↦ x i - m)

def cost (h σ y : ℝ) := if y = 0 then 0 else loss h σ (|y|/2)

theorem one (hh : 0 < h) (hs : 0 < σ) (y t R : ℝ) :
    ∀ᶠ v : ℝ in atTop, ∀ m, |t-m| ≤ |y-m| →
      L h (y-m) v σ ≤ cost h σ (y-t) + gain h (y-t)*log v - (if y = t then R else 0) := by
  by_cases he : y = t
  · subst y
    filter_upwards [peak hh hs R] with v hv m _
    simpa [cost,gain] using hv (t-m)
  have hd := half_pos (abs_pos.mpr (sub_ne_zero.mpr he))
  filter_upwards [left hh hs hd,eventually_gt_atTop 0] with v h₁ hv m hm
  rw [cost,gain,ite_eq_right (sub_ne_zero.mpr he),
    ite_eq_right (sub_ne_zero.mpr he),ite_eq_right he,sub_zero]
  split
  next h =>
    have h' : y-m ≤ -(|y-t|/2) := by
      rw [abs_of_neg h]
      rcases le_total 0 (y-m) with ha|ha
      · rw [abs_of_nonneg ha] at hm
        linarith [le_abs_self (t-m)]
      rw [abs_of_nonpos ha] at hm
      linarith [le_abs_self (t-m)]
    convert h₁ _ h' using 1
    ring
  next h =>
    have h' : |y-t|/2 ≤ y-m := by
      rw [abs_of_nonneg (not_lt.mp h)]
      rcases le_total 0 (y-m) with ha|ha
      · rw [abs_of_nonneg ha] at hm
        linarith [neg_le_abs (t-m)]
      rw [abs_of_nonpos ha] at hm
      exact (he (by linarith [neg_le_abs (t-m)])).elim
    convert right hh hs hv hd h' using 1
    ring

theorem at_center (hh : 0 < h) (hs : 0 < σ) (hc : check h x) (j : Fin n) (B : ℝ) :
    ∀ᶠ v : ℝ in atTop, ∀ m, (∀ i, |x j - m| ≤ |x i - m|) → fit h σ x m v < B := by
  obtain ⟨R,hR⟩ := exists_gt (max 0 ((∑ i, cost h σ (x i - x j)) - B))
  have hr := (max_lt_iff.mp hR).1
  have h := eventually_all.mpr fun i ↦ one hh hs (x i) (x j) R
  filter_upwards [h,eventually_ge_atTop 1] with v hv hv' m hm
  have hb := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hv i m (hm i)
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.sum_mul] at hb
  have he : R ≤ ∑ i, if x i = x j then R else 0 := by
    apply le_trans _ (Finset.single_le_sum
      (f := fun i ↦ if x i = x j then R else 0)
      (fun i _ ↦ by split <;> simp [hr.le]) (Finset.mem_univ j))
    simp
  unfold fit total
  linarith only [hb,he,(max_lt_iff.mp hR).2,
    mul_nonpos_of_nonpos_of_nonneg (hc j) (log_nonneg hv')]

theorem away (hn : 0 < n) (hh : 0 < h) (hs : 0 < σ) (hc : check h x) (B : ℝ) :
    ∀ᶠ v : ℝ in atTop, ∀ m, fit h σ x m v < B := by
  have h := eventually_all.mpr fun j ↦ at_center hh hs hc j B
  filter_upwards [h] with v hv m
  let _ : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  obtain ⟨j,_,he⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |x i - m|) Finset.univ_nonempty
  exact hv j m fun i ↦ he i (Finset.mem_univ i)

theorem remote (hh : 0 < h) (hs : 0 < σ) (B V : ℝ) :
    ∃ D : ℝ, 0 < D ∧ ∀ y v, D ≤ |y| → |v| ≤ V → L h y v σ < B := by
  let D := exp ((2*V+2)^2/2 - B + 1)
  refine ⟨D,exp_pos _,?_⟩
  intro y v hy hv
  have hz := evaluate hh hs v y
  have hu := UnivariateML.GandhTail.score_separated hs hh.le
    (show forward (Gandh.shape v) 0 σ h (Z h y v σ) = y from hz)
    (show 0 < D from exp_pos _) (by simpa only [sub_zero] using hy)
  dsimp [D] at hu
  rw [log_exp] at hu
  have h' : (2*|v|+2)^2 ≤ (2*V+2)^2 := by gcongr
  unfold L
  linarith [abs_nonneg (Z h y v σ)]

theorem fit_cont (hh : 0 < h) (hs : 0 < σ) (x : Fin n → ℝ) :
    Continuous (fun p : ℝ × ℝ ↦ fit h σ x p.1 p.2) := by
  unfold fit total
  apply continuous_finsetSum
  intro i _
  have he : (fun p : ℝ × ℝ ↦ L h (x i - p.1) p.2 σ) =
      fun p ↦ log (GandhSkew.f (x i) (((p.1,σ),h),p.2)) := by
    ext p
    rw [log_density hh hs,log_exp]
  rw [he]
  apply Continuous.log _ (fun p ↦ by rw [log_density hh hs]; positivity)
  exact GandhSkew.joint.comp_continuous
    (f := fun p : ℝ × ℝ ↦ (x i,(((p.1,σ),h),p.2))) (by fun_prop)
    (fun _ ↦ ⟨trivial,hs,hh.le⟩)

theorem far_fit (hn : 0 < n) (hh : 0 < h) (hs : 0 < σ) (x : Fin n → ℝ) (B V : ℝ) :
    ∃ M : ℝ, 0 ≤ M ∧ ∀ a b, |b| ≤ V → M < |a| → fit h σ x a b ≤ B := by
  obtain ⟨D,hD,hd⟩ := remote hh hs (B / n) V
  obtain ⟨M,hM⟩ := eventually_atTop.1 ((eventually_all.mpr
    (fun i ↦ eventually_ge_atTop (D + |x i|))).and (eventually_ge_atTop 0))
  obtain ⟨he,hm⟩ := hM M le_rfl
  refine ⟨M,hm,?_⟩
  intro a b hg ha
  have h (i : Fin n) : L h (x i - a) b σ ≤ B / n := by
    refine (hd (x i - a) b ?_ hg).le
    linarith only [ha,he i,abs_sub_abs_le_abs_sub a (x i),abs_sub_comm (x i) a]
  unfold fit total
  refine (Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ h i).trans_eq ?_
  rw [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    mul_div_cancel₀ _ (by positivity : (n : ℝ) ≠ 0)]

theorem cutoff (hn : 0 < n) (hh : 0 < h) (hs : 0 < σ) (hc : passes h x) (B : ℝ) :
    ∃ V : ℝ, 0 ≤ V ∧ ∀ a b, V < |b| → fit h σ x a b ≤ B := by
  obtain ⟨V,hV⟩ := eventually_atTop.1 (((away hn hh hs hc.1 B).and
    (away hn hh hs hc.2 B)).and (eventually_ge_atTop 0))
  refine ⟨V,(hV V le_rfl).2,?_⟩
  intro a b hg
  rcases le_total 0 b with hu|hu
  · rw [abs_of_nonneg hu] at hg
    exact ((hV b hg.le).1.1 a).le
  rw [abs_of_nonpos hu] at hg
  exact (reflect hh hs x a b).symm.le.trans ((hV (-b) hg.le).1.2 (-a)).le

theorem attain (hn : 0 < n) (hh : 0 < h) (hs : 0 < σ) (hc : passes h x) :
    ∃ m v, ∀ m' v', fit h σ x m' v' ≤ fit h σ x m v := by
  let B := fit h σ x 0 0
  obtain ⟨V,hv,hV⟩ := cutoff hn hh hs hc B
  obtain ⟨M,hm,he⟩ := far_fit hn hh hs x B V
  let A := Icc (-M) M ×ˢ Icc (-V) V
  have h₀ : ((0,0) : ℝ × ℝ) ∈ A := ⟨⟨neg_nonpos.mpr hm,hm⟩,neg_nonpos.mpr hv,hv⟩
  have hA : IsCompact A := isCompact_Icc.prod isCompact_Icc
  obtain ⟨⟨m,v⟩,_,hw⟩ := hA.exists_isMaxOn
    ⟨_,h₀⟩ (fit_cont hh hs x).continuousOn
  refine ⟨m,v,?_⟩
  intro a b
  change ∀ ⦃p : ℝ × ℝ⦄, p ∈ A → fit h σ x p.1 p.2 ≤ fit h σ x m v at hw
  have hb : B ≤ fit h σ x m v := @hw (0,0) h₀
  rcases lt_or_ge V |b| with hg|hg
  · exact (hV a b hg).trans hb
  rcases lt_or_ge M |a| with ha|ha
  · exact (he a b hg ha).trans hb
  exact @hw (a,b) ⟨abs_le.mp ha,abs_le.mp hg⟩

end
end Asymptotics.GandhLocationSkew
end
