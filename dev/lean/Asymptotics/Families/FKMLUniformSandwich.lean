module

public import Asymptotics.Families.FKMLUniformCosts
import all Asymptotics.Families.FKMLUniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Centered one-shape likelihood bounds

The upper bound charges both excess radii. For the lower bound we
touch the held side and leave a positive clearance on the free side.

## Deviations
Only positive fitted shapes are needed locally at uniform truth.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform

def single (b : Bool) (m : ℝ) := centered m (fun j ↦ j == b)
def shape (b : Bool) (q : Chart) := if b then q.2.2 else q.2.1
def reach (b : Bool) (q : Chart) := q.1.2 / shape b q

variable {m S s L : ℝ} {b : Bool} {q : Chart}

private theorem feasible (b : Bool) (m : ℝ) (hs : 0 < s) (hL : s ≤ L) :
    fit b m s L ∈ single b m := by
  have h := tilt_mem b m hs (div_pos hs (hs.trans_le hL)) ((div_le_one (hs.trans_le hL)).mpr hL)
  refine ⟨h,⟨rfl,trivial⟩,?_⟩
  cases b <;> simp [mask,allowed,fit,tilt]

theorem represent (hq : q ∈ single b m) (ha : 0 < shape b q) :
    q.1.2 ≤ reach b q ∧ q = fit b m q.1.2 (reach b q) := by
  have hs := hq.1.1
  have h : shape b q ≤ 1 := by
    cases b
    · exact hq.1.2.1.2
    exact hq.1.2.2.2
  refine ⟨(le_div_iff₀ ha).mpr (mul_le_of_le_one_right hs.le h),?_⟩
  have he : q.1.2 / reach b q = shape b q := by unfold reach; field_simp
  unfold fit
  rw [he]
  refine Prod.ext (Prod.ext (show q.1.1 = m from hq.2.1.1) rfl) ?_
  cases b
  · exact Prod.ext rfl (by simpa [mask,allowed,tilt] using hq.2.2.2)
  exact Prod.ext (by simpa [mask,allowed,tilt] using hq.2.2.1) rfl

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  (y : IIDSample P ν) {n : ℕ} {w : Ω}

def gain (S : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  log (∏ i : Fin n, density (y.obs i w) q) + (n:ℝ) * log (2 * S)

def Positive (n : ℕ) (w : Ω) (q : Chart) := ∀ i : Fin n, 0 < density (y.obs i w) q

theorem compare_gain (hq : q ∈ single b m)
    (hm : IsMaxOn (extendedTotal y logE n w) (single b m) q)
    {p : Chart} (hp : p ∈ single b m) (h : Positive y n w p) :
    Positive y n w q ∧ gain y S n w p ≤ gain y S n w q := by
  have he : extendedTotal y logE n w = fun z ↦ ∑ i : Fin n, logE (y.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) z) n).symm
  rw [he,max_log_iff (show single b m ⊆ domain from inter_subset_left) hq] at hm
  have hle := isMaxOn_iff.mp hm p hp
  have ht := Finset.prod_pos (s := Finset.univ) fun i _ ↦ h i
  refine ⟨?_,add_le_add_left (log_le_log ht hle) _⟩
  intro i
  exact (density_pos_iff hq.1).mpr ((product_pos_iff (fun j : Fin n ↦ y.obs j w)
    hq.1).mp (ht.trans_le hle) i)

theorem radii (hn : 0 < n) (hq : q ∈ single b m) (ha : 0 < shape b q)
    (hp : Positive y n w q) :
    radius y m (!b) n w ≤ q.1.2 ∧
    max (radius y m b n w) (radius y m (!b) n w) ≤ reach b q := by
  have hi (j : Bool) :
      radius y m j n w ≤ q.1.2 / shape j q := by
    obtain ⟨i,he⟩ := (radius_spec y j m hn w).2
    have h := (density_pos_iff hq.1).mp (hp i)
    have hc : q.1.1 = m := hq.2.1.1
    cases b <;> cases j <;>
      simp [shape,orient,side,hc] at ha h he ⊢ <;>
      have hl := hq.2.2.1 <;> have hr := hq.2.2.2 <;>
      simp [mask,allowed] at hl hr <;> grind
  have h1 : shape (!b) q = 1 := by
    cases b
    · simpa [mask,allowed,shape] using hq.2.2.2
    simpa [mask,allowed,shape] using hq.2.2.1
  have h := hi (!b)
  rw [h1,div_one] at h
  exact ⟨h,max_le (hi b) (h.trans (represent hq ha).1)⟩

def perturb (S s L : ℝ) := (|L - S| + |s - S|) / (L + s)

private theorem sum_mean (hn : 0 < n) (g : ℝ → ℝ) :
    ∑ i : Fin n, g (y.obs i w) = (n:ℝ) * empiricalMean y g n w := by
  rw [empiricalMean,smul_eq_mul,← Fin.sum_univ_eq_sum_range,mul_inv_cancel_left₀ (by positivity)]

theorem upper (hn : 0 < n) (hS : 0 < S) (hs : 0 < s) (hL : s ≤ L)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S)) (hp : Positive y n w (fit b m s L)) :
    gain y S n w (fit b m s L) ≤
      (n:ℝ) * (S - s) / s - (empiricalMean y (depth b m S) n w -
        empiricalMean y (err b m S (perturb S s L)) n w) / (2 * L) * ((n:ℝ) * (L - s)) := by
  have h0 := hs.trans_le hL
  have h (i : Fin n) := point_upper hs hL hS (hx i)
    (show 0 ≤ perturb S s L by unfold perturb; positivity)
    (by unfold perturb; rw [div_mul_cancel₀ _ (by positivity)]) (hp i)
  have hb := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ h i
  rw [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_sub_distrib,
    sum_mean y hn,sum_mean y hn] at hb
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hb
  rw [gain,log_prod (fun i _ ↦ (hp i).ne')]
  have hh := log_le_sub_one_of_pos (show 0 < 2 * S / (2 * s) by positivity)
  rw [log_div (by positivity) (by positivity),show 2*S/(2*s)-1 = (S-s)/s by field_simp] at hh
  simp only [div_eq_mul_inv] at hb hh ⊢
  linarith [mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg n)]

def widen (S s L c : ℝ) := perturb S s L * (1 + perturb S s L / c)

theorem lower {c : ℝ} (hn : 0 < n) (hS : 0 < S) (hs : 0 < s) (hL : s ≤ L)
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S)) (hc : 0 < c)
    (hl : radius y m b n w + c * (L + s) ≤ L) (hu : radius y m (!b) n w ≤ s)
    (hq : q ∈ single b m) (hm : IsMaxOn (extendedTotal y logE n w) (single b m) q) :
    (n:ℝ) * (S - s) / S - (exp (penalty s L c) / (2 * s)) * ((n:ℝ) * (L - s)) *
      (empiricalMean y (depth b m S) n w +
        empiricalMean y (err b m S (widen S s L c)) n w) ≤ gain y S n w q := by
  have h0 := hs.trans_le hL
  have hlo (i : Fin n) : c * (L + s) ≤ orient b m (y.obs i w) + L := by
    linarith [(radius_spec y b m hn w).1 i]
  have hup (i : Fin n) : orient b m (y.obs i w) ≤ s := by
    have h := ((radius_spec y (!b) m hn w).1 i).trans hu
    cases b <;> simpa [orient] using h
  have h (i : Fin n) := point_lower hs hL hS (hx i)
    (show 0 ≤ perturb S s L by unfold perturb; positivity) hc
    (by unfold perturb; rw [div_mul_cancel₀ _ (by positivity)])
    (le_refl (widen S s L c)) (hlo i) (hup i)
  apply le_trans _ (compare_gain y hq hm (feasible b m hs hL) (fun i ↦ (h i).1)).2
  have hb := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ (h i).2
  rw [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_add_distrib,
    sum_mean y hn,sum_mean y hn] at hb
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hb
  rw [gain,log_prod (fun i _ ↦ (h i).1.ne')]
  have hh := log_le_sub_one_of_pos (show 0 < 2 * s / (2 * S) by positivity)
  rw [log_div (by positivity) (by positivity),show 2*s/(2*S)-1 = (s-S)/S by field_simp] at hh
  simp only [div_eq_mul_inv] at hb hh ⊢
  linarith [mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg n)]

end Asymptotics.FKMLGlobal.Uniform
