module

public import Asymptotics.Families.GandhScaleSkewAttainment
public import Asymptotics.Families.GandhSkewShapes
import all Asymptotics.Families.GandhScaleSkewAttainment
import all Asymptotics.Families.GandhTailConsistency
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A moving window controls Tukey scale and skew

At absolute skew v at least one, only observations near the opposite
level −σ / v can profit from the possible log v spike. Positive observations
pay at least log v up to an integrable logarithm at zero. Away from the
moving level the Jacobian admits a uniform positive lower bound, even
if the ratio escapes to zero or infinity.

## Deviations

The bounds are for a fixed positive tail h. They exclude exact median
observations, which have probability zero under the model.
-/

@[expose] public section

open Real Set Filter Topology UnivariateML GQuantile
open UnivariateML.Gandh UnivariateML.GandhTail UnivariateML.GandhSkew

namespace Asymptotics.GandhScaleSkew

noncomputable section

variable {n : ℕ} {h v y σ z r c : ℝ}

variable {d : ℝ}

def baseCost (h d : ℝ) := max (max 1 (-log h)) (max (-log d) (-log (h*d)))

theorem side_cost (hh : 0 < h) (hv : 1 ≤ v) (hs : 0 < σ) (hy : 0 < y) :
    L h y v σ ≤ -log |y| - log v := by
  have hv' := one_pos.trans_le hv
  let z := Z h y v σ
  have hz : F h v σ z = y := evaluate hh hs _ _
  have hl := log_le_log (mul_pos hv' hy)
    ((le_add_of_nonneg_left hs.le).trans (jbound hh hs hz))
  rw [log_mul hv'.ne' hy.ne'] at hl
  rw [log_at hh hs hz, abs_of_pos hy]
  linarith [sq_nonneg z]

theorem global_cost (hh : 0 < h) (hv : 1 ≤ v) (hr : 0 < r) (hy : y ≠ 0) :
    L h y v (v * r) ≤ max 1 (-log h) - log |y| + log v := by
  have hv' := one_pos.trans_le hv
  have hs := mul_pos hv' hr
  rcases lt_or_gt_of_ne hy with hn|hn
  · let z := Z h y v (v * r)
    have hz : F h v (v * r) z = y := evaluate hh hs _ _
    have hj := jpos hh hs v z
    have ha := abs_pos.mpr hy
    rw [log_at hh hs hz]
    rcases le_total 1 (v * |z|) with ht|ht
    · have h1 : h * |y| ≤ v * J h v (v * r) z := by
        linarith [mul_le_mul_of_nonneg_left (jtail hs hz) hv'.le,
          le_mul_of_one_le_right (mul_pos hh ha).le ht]
      have hl := log_le_log (mul_pos hh ha) h1
      rw [log_mul hh.ne' ha.ne', log_mul hv'.ne' hj.ne'] at hl
      linarith [sq_nonneg z, le_max_right (1:ℝ) (-log h)]
    have h2 : |y| * exp (-1) ≤ J h v (v * r) z := by
      apply le_trans _ (jac_floor _ _ hs hh.le)
      change _ ≤ v * r * W h z * exp (v*z)
      rw [mul_assoc v r]
      apply mul_le_mul
      · exact (cover hv' hr hz hn).le.trans (le_mul_of_one_le_left
          (mul_pos hr (wpos _ _)).le hv)
      · rw [exp_le_exp]
        linarith [mul_le_mul_of_nonneg_left (neg_le_abs z) hv'.le]
      · exact (exp_pos _).le
      · exact (mul_pos hv' (mul_pos hr (wpos _ _))).le
    have hl := log_le_log (mul_pos ha (exp_pos _)) h2
    rw [log_mul ha.ne' (exp_pos _).ne', log_exp] at hl
    linarith [le_max_left (1:ℝ) (-log h), sq_nonneg z, Real.log_nonneg hv]
  linarith [side_cost hh hv hs hn, Real.log_nonneg hv, le_max_left (1:ℝ) (-log h)]

theorem outside_cost (hh : 0 < h) (hv : 1 ≤ v) (hr : 0 < r)
    (hd : 0 < d) (he : d ≤ |y + r|) :
    L h y v (v * r) ≤ max (-log d) (-log (h*d)) := by
  have hv' := one_pos.trans_le hv
  have hs := mul_pos hv' hr
  let z := Z h y v (v * r)
  have hz : F h v (v * r) z = y := evaluate hh hs _ _
  rw [log_at hh hs hz]
  rcases le_total 0 (y+r) with hl|hl
  · rw [abs_of_nonneg hl] at he
    have hj : d ≤ J h v (v * r) z := by
      linarith [jbound hh hs hz, le_mul_of_one_le_left hl hv]
    exact le_trans (by linarith [log_le_log hd hj, sq_nonneg z]) (le_max_left _ _)
  rw [abs_of_nonpos hl] at he
  have hy : y < 0 := by linarith
  have ha : d ≤ |y| := by rw [abs_of_neg hy]; linarith
  have hj : d ≤ J h v (v * r) z ∨ h*d ≤ J h v (v * r) z := by
    rcases le_total 1 |z| with ht|ht
    · exact Or.inr (((mul_le_mul_of_nonneg_left ha hh.le).trans
        (le_mul_of_one_le_right (mul_pos hh (abs_pos.mpr hy.ne)).le ht)).trans (jtail hs hz))
    left
    apply le_trans _ (jtail hs hz)
    have hu := cover hv' hr hz hy
    have h1 : |y| * exp (-(h*(z^2/2))) ≤ r := by
      rw [exp_neg, ← div_eq_mul_inv, div_le_iff₀ (exp_pos _)]
      exact hu.le
    have h2 := mul_le_mul_of_nonneg_left (add_one_le_exp (-(h*(z^2/2)))) (abs_nonneg y)
    have h3 : d ≤ h * |y| * (z^2/2) := by
      linarith [show d ≤ |y| - r by rw [abs_of_neg hy]; linarith]
    have h4 : z^2/2 ≤ |z| := by nlinarith [abs_nonneg z, sq_abs z]
    linarith [mul_le_mul_of_nonneg_left h4 (mul_pos hh (abs_pos.mpr hy.ne)).le]
  rcases hj with hj|hj
  · exact le_trans (by linarith [log_le_log hd hj, sq_nonneg z]) (le_max_left _ _)
  exact le_trans (by linarith [log_le_log (mul_pos hh hd) hj, sq_nonneg z]) (le_max_right _ _)

open Asymptotics.GandhSkew

def nearMedian (m x : ℝ) :=
  (Icc (-1 + m) (1 + m)).indicator (fun y ↦ |log (y - m)|) x

def envelope (h m x : ℝ) := (h + 3/4) * nearMedian m x

theorem dip_nn (m x : ℝ) : 0 ≤ nearMedian m x := by
  unfold nearMedian
  by_cases he : x ∈ Icc (-1 + m) (1 + m)
  · rw [indicator_of_mem he]
    exact abs_nonneg _
  rw [indicator_of_notMem he]

theorem inside (hh : 0 < h) (hv : 1 ≤ v) (hr : 0 < r) (hd : 0 < d)
    {m x : ℝ} {U E : Set ℝ} (hx : x ≠ m) (hy : |y| = |x - m|)
    (hu : x ∈ U → 0 < y) (he : x ∉ E → d ≤ |y + r|) :
    h * L h y v (v * r) ≤ envelope h m x + h * baseCost h d +
      h * log v * (mark E x - mark U x) := by
  have hY : y ≠ 0 := abs_pos.mp (hy.trans_gt (abs_pos.mpr (sub_ne_zero.mpr hx)))
  have hn := dip_nn m x
  have ht : 0 ≤ envelope h m x := mul_nonneg (by positivity) hn
  have ht' : -h * log |y| ≤ envelope h m x := by
    have hu' : -log |x - m| ≤ nearMedian m x := GandhTail.dip_upper _ _
    rw [hy]
    unfold envelope
    linarith [mul_le_mul_of_nonneg_left hu' hh.le]
  have hl := mul_nonneg hh.le (Real.log_nonneg hv)
  have hc : 0 ≤ h * baseCost h d := mul_nonneg hh.le
    ((zero_le_one.trans (le_max_left _ _)).trans (le_max_left _ _))
  by_cases hw : x ∈ U
  · have h₁ := mul_le_mul_of_nonneg_left
      (side_cost hh hv (mul_pos (one_pos.trans_le hv) hr) (hu hw)) hh.le
    rw [mark, mark, indicator_of_mem hw]
    by_cases hE : x ∈ E
    · rw [indicator_of_mem hE, Pi.one_apply]
      linarith
    rw [indicator_of_notMem hE, Pi.one_apply]
    linarith
  rw [mark, mark, indicator_of_notMem hw]
  by_cases hE : x ∈ E
  · rw [indicator_of_mem hE, Pi.one_apply]
    have h₁ := mul_le_mul_of_nonneg_left (global_cost hh hv hr hY) hh.le
    have hb : max 1 (-log h) ≤ baseCost h d := le_max_left _ _
    linarith [mul_le_mul_of_nonneg_left hb hh.le]
  rw [indicator_of_notMem hE]
  have h₁ := (outside_cost hh hv hr hd (he hE)).trans (le_max_right (max 1 (-log h)) _)
  unfold baseCost
  linarith [mul_le_mul_of_nonneg_left h₁ hh.le]

theorem moving_cost (hh : 0 < h) (hv : 1 ≤ |v|) (hs : 0 < σ) (hd : 0 < d)
    {m x : ℝ} {U E : Set ℝ} (hx : x ≠ m)
    (hu : x ∈ U → 0 < v * (x - m)) (he : x ∉ E → d ≤ |x - (m - σ / v)|) :
    h * L h (x - m) v σ ≤ envelope h m x + h * baseCost h d +
      h * log |v| * (mark E x - mark U x) := by
  rcases le_total 0 v with h'|h'
  · rw [abs_of_nonneg h'] at hv ⊢
    have hv' := one_pos.trans_le hv
    have ht := inside hh hv (div_pos hs hv') hd hx (y := x - m) (U := U) (E := E) rfl
      (fun h ↦ pos_of_mul_pos_right (hu h) h') (fun h ↦ by
        rw [show x - m + σ / v = x - (m - σ / v) by ring]
        exact he h)
    rwa [mul_div_cancel₀ _ hv'.ne'] at ht
  rw [abs_of_nonpos h'] at hv ⊢
  have hv' := one_pos.trans_le hv
  have ht := inside hh hv (div_pos hs hv') hd hx (y := -(x - m)) (U := U) (E := E)
    (abs_neg _) (fun h ↦ by
      apply pos_of_mul_pos_right _ hv'.le
      rw [neg_mul_neg]
      exact hu h) (fun h ↦ by
      rw [show -(x - m) + σ/(-v) = -(x - (m - σ / v)) by ring, abs_neg]
      exact he h)
  rwa [mul_div_cancel₀ _ hv'.ne', flip hh hs] at ht

def shiftCost (h G : ℝ) := 2*(h*(2*G+1) + (3/4)*(G+1))^2 / h

theorem small_cost (hh : 0 < h) {G m x : ℝ} (hv : |v| ≤ G) (hs : 0 < σ)
    (hx : x ≠ m) :
    h * L h (x - m) v σ ≤ envelope h m x + shiftCost h G + (3/4) * log σ := by
  let T := h*(2*G+1) + (3/4)*(G+1)
  let z := Z h (x - m) v σ
  have hz : F h v σ z = x - m := evaluate hh hs v _
  obtain ⟨ha, hb⟩ := penalty hh (sub_ne_zero.mpr hx) hv hs hz
  have ht : T * |z| ≤ 2*T^2/h + h*z^2/8 := by
    have he := sq_nonneg (h*|z| - 4*T)
    rw [sub_sq, mul_pow, sq_abs] at he
    apply (mul_le_mul_iff_right₀ hh).mp
    rw [mul_add, mul_div_cancel₀ _ hh.ne']
    linarith
  have hu : -log |x - m| ≤ nearMedian m x := GandhTail.dip_upper _ _
  rw [log_at hh hs hz, envelope, shiftCost]
  unfold T at ht
  linarith only [ha, ht, mul_le_mul_of_nonneg_left hb hh.le,
    mul_le_mul_of_nonneg_left hu (by positivity : 0 ≤ h + 3/4)]

def margin (h m x v σ : ℝ) := h * L h (x - m) v σ - envelope h m x

def Competitive (h m B : ℝ) (x : Fin n → ℝ) (v σ : ℝ) :=
  n * (-B) ≤ ∑ i, margin h m (x i) v σ

variable {x : Fin n → ℝ} {m a B G : ℝ}

theorem Competitive.scale (hc : Competitive h m B x v σ) (hn : 0 < n)
    (hh : 0 < h) (hv : |v| ≤ G) (hs : 0 < σ) (hx : ∀ i, x i ≠ m) :
    exp ((-B - shiftCost h G) * (4/3)) ≤ σ ∧
      σ ≤ exp ((G+1)^2/2 + B/h) := by
  have hn' : (0 : ℝ) < n := by positivity
  have bound (C : ℝ) (hu : ∀ i, margin h m (x i) v σ ≤ C) : -B ≤ C := by
    have he := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hu i
    rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at he
    exact (mul_le_mul_iff_right₀ hn').mp (le_trans hc he)
  constructor
  · have ht : -B ≤ shiftCost h G + (3/4)*log σ := by
      apply bound
      intro i
      unfold margin
      linarith [small_cost hh hv hs (hx i)]
    rw [← Real.le_log_iff_exp_le hs]
    linarith
  have ht : -B ≤ h * (-log σ + (G+1)^2/2) := by
    apply bound
    intro i
    have he := score_scale hs hh.le hs le_rfl v (Z h (x i - m) v σ)
    have hG : (|v|+1)^2 ≤ (G+1)^2 := by gcongr
    have hL : L h (x i - m) v σ ≤ -log σ + (G+1)^2/2 := by
      unfold L
      linarith [abs_nonneg (Z h (x i - m) v σ)]
    unfold margin envelope
    exact (sub_le_self _ (mul_nonneg (by positivity) (dip_nn _ _))).trans
      (mul_le_mul_of_nonneg_left hL hh.le)
  rw [← Real.log_le_iff_le_exp hs, ← sub_le_iff_le_add', le_div_iff₀ hh]
  linarith

def bound (B h d a : ℝ) := max 1 (exp ((B + h * baseCost h d)/(h * (a / 2))))

theorem Competitive.skew (hc : Competitive h m B x v σ) (hn : 0 < n)
    (hh : 0 < h) (ha : 0 < a) (hd : 0 < d) (hs : 0 < σ) (hx : ∀ i, x i ≠ m)
    {U E : Set ℝ} (hu : ∀ y ∈ U, 0 < v * (y - m))
    (he : ∀ y, y ∉ E → d ≤ |y - (m - σ / v)|)
    (hu' : n * a ≤ ∑ i, mark U (x i)) (he' : ∑ i, mark E (x i) < n * (a / 2)) :
    |v| ≤ bound B h d a := by
  rcases le_total |v| 1 with hv|hv
  · exact hv.trans (le_max_left _ _)
  have hn' : (0 : ℝ) < n := by positivity
  have hL (i : Fin n) : margin h m (x i) v σ ≤
      h * baseCost h d + h * log |v| * (mark E (x i) - mark U (x i)) := by
    unfold margin
    linarith [moving_cost hh hv hs hd (hx i) (hu (x i)) (he (x i))]
  have he := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hL i
  simp only [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum, Finset.sum_sub_distrib] at he
  have hdiff : (∑ i, mark E (x i)) - ∑ i, mark U (x i) ≤ -(n * (a / 2)) := by
    linarith
  have hbound := mul_le_mul_of_nonneg_left hdiff (mul_nonneg hh.le (Real.log_nonneg hv))
  have ht : h * (a / 2) * log |v| ≤ B + h * baseCost h d := by
    apply (mul_le_mul_iff_right₀ hn').mp
    unfold Competitive at hc
    linarith only [hc, he, hbound]
  refine le_trans ?_ (le_max_right _ _)
  rw [← Real.log_le_iff_le_exp (one_pos.trans_le hv), le_div_iff₀ (by positivity)]
  linarith

end
end Asymptotics.GandhScaleSkew
end
