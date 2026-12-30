module

public import Asymptotics.Families.GandhLocationSkewFit
import UnivariateML.Family.GandhSkewEnvelope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A diverging path for a failed Tukey median and skew comparison

Send the skew to exp b and place each tied observation at latent
coordinate −2 b exp(−b). Its log density grows as 2 b up to a
logarithmic loss. On the two sides we bound the losses by b and b/h,
respectively, again up to logarithmic errors.

## Deviations

The construction is for positive h and fixed positive scale.
Reflection accounts for both orientations.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GandhScaleSkew

namespace Asymptotics.GandhLocationSkew

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {σ h v m t y z d : ℝ}

variable {b D : ℝ}

def tip (b : ℝ) := -(2*b)/exp b
def shift (h σ b : ℝ) := F h (exp b) σ (tip b)

theorem wle (hh : 0 < h) (hz : |z| ≤ D) : W h z ≤ W h D := by
  unfold W
  rw [← sq_abs z]
  gcongr

theorem move (hh : 0 < h) (hs : 0 < σ) :
    Tendsto (shift h σ) atTop (𝓝 0) := by
  have ht : Tendsto (fun b : ℝ ↦ σ * W h 2 / exp b) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_exp_atTop
  refine squeeze_zero_norm' ?_ ht
  filter_upwards [eventually_ge_atTop (0:ℝ)] with b hb
  have hz : |tip b| ≤ 2 := by
    rw [tip,abs_div,abs_neg,abs_of_nonneg (by positivity : 0 ≤ 2*b),
      abs_of_pos (exp_pos b),div_le_iff₀ (exp_pos _)]
    linarith [add_one_le_exp b]
  have he : exp b * tip b = -(2*b) := mul_div_cancel₀ _ (exp_pos _).ne'
  rw [Real.norm_eq_abs,le_div_iff₀ (exp_pos _),mul_comm]
  have hu := UnivariateML.GandhSkew.skew_mul hs
    (show forward (Gandh.shape (exp b)) 0 σ h (tip b) = shift h σ b from rfl)
    (by rw [he]; linarith)
  rw [abs_of_pos (exp_pos _),sub_zero] at hu
  exact hu.trans (mul_le_mul_of_nonneg_left (wle hh hz) hs.le)

theorem exps (b : ℝ) : exp b * exp b * exp (-(2*b)) = 1 := by
  rw [← exp_add,← exp_add,show b+b+-(2*b) = 0 by ring,exp_zero]

def peakCost (h σ : ℝ) := σ * W h 2 * (1+2*h)

theorem lower_peak (hh : 0 < h) (hs : 0 < σ) (hb : 1 ≤ b) :
    2*b - log b - (2 + log (peakCost h σ)) ≤ L h (shift h σ b) (exp b) σ := by
  have hb' : 0 < b := by linarith
  let z := tip b
  let y := shift h σ b
  have hz : F h (exp b) σ z = y := rfl
  have ht : |z| ≤ 2 := by
    rw [show z = tip b from rfl,tip,abs_div,abs_neg,abs_of_nonneg (by positivity : 0 ≤ 2*b),
      abs_of_pos (exp_pos b),div_le_iff₀ (exp_pos _)]
    linarith [add_one_le_exp b]
  have he : exp b * z = -(2*b) := mul_div_cancel₀ _ (exp_pos _).ne'
  have hy : -(exp b*y) ≤ σ * W h 2 := by
    linarith [identity hz,mul_le_mul_of_nonneg_left (wle hh ht) hs.le,
      mul_pos (mul_pos hs (wpos h z)) (exp_pos (exp b*z))]
  have hc : 0 < peakCost h σ := by unfold peakCost W; positivity
  have hu : exp b * exp b * J h (exp b) σ z ≤ peakCost h σ * b := by
    rw [jacobian hz,he,mul_add,
      show exp b * exp b * (σ*W h z * exp (-(2*b))) = σ*W h z by
        linear_combination σ * W h z * exps b,
      show exp b * exp b * (h*z*y) = h*(exp b*z)*(exp b*y) by ring,he,peakCost]
    linarith only [mul_le_mul_of_nonneg_left (wle hh ht) hs.le,
      mul_le_mul_of_nonneg_left hy (show 0 ≤ h*b by positivity),
      le_mul_of_one_le_right (mul_pos hs (wpos h 2)).le hb]
  have hj := jpos hh hs (exp b) z
  have hl := log_le_log (by positivity) hu
  rw [log_mul (by positivity) hj.ne',log_mul (exp_pos _).ne' (exp_pos _).ne',
    log_mul hc.ne' hb'.ne',log_exp] at hl
  rw [log_at hh hs hz]
  linarith [sq_abs z,pow_le_pow_left₀ (abs_nonneg _) ht 2]

theorem lower_right (hh : 0 < h) (hs : 0 < σ) (hD : 0 < D) :
    ∃ C : ℝ, ∀ b ≥ (1:ℝ), ∀ y ∈ Ioc 0 D,
      -b - log b - C ≤ L h y (exp b) σ := by
  let A := D / σ
  let K := σ*W h A + D + h*A*D
  have hk : 0 < K := by unfold K A W; positivity
  refine ⟨A^2/2 + log K,?_⟩
  intro b hb y hy
  let z := Z h y (exp b) σ
  have hz : F h (exp b) σ z = y := evaluate hh hs _ _
  have hp := pos_side hh hs hz hy.1
  have ht : z ≤ A := by
    rw [show A = D / σ from rfl, le_div_iff₀ hs]
    apply le_trans _ hy.2
    apply le_of_mul_le_mul_left _ (exp_pos b)
    linarith only [identity hz,mul_le_mul_of_nonneg_left
      (add_one_le_exp (exp b * z)) (mul_pos hs (wpos h z)).le,
      mul_le_mul_of_nonneg_left (wge hh z) (show 0 ≤ exp b*z*σ by positivity)]
  have h₀ : σ*W h z + h*z*y ≤ σ*W h A + h*A*D := by
    have hw := wle hh (show |z| ≤ A by rwa [abs_of_pos hp])
    have ha := hy.1
    have hd := hy.2
    gcongr
  have hu : J h (exp b) σ z ≤ exp b*K := by
    rw [jacobian hz,identity hz]
    unfold K
    have ha : 0 ≤ σ*W h z + h*z*y :=
      add_nonneg (mul_pos hs (wpos _ _)).le (mul_pos (mul_pos hh hp) hy.1).le
    linarith only [mul_le_mul_of_nonneg_left hy.2 (exp_pos b).le,
      ha,h₀,le_mul_of_one_le_right (ha.trans h₀)
        (one_le_exp_iff.mpr (show 0 ≤ b by linarith))]
  have hl := log_le_log (jpos hh hs _ _) hu
  rw [log_mul (exp_pos _).ne' hk.ne',log_exp] at hl
  rw [log_at hh hs hz]
  linarith [log_nonneg hb,pow_le_pow_left₀ hp.le ht 2]

theorem negative (hh : 0 < h) (hs : 0 < σ) (hd : 0 < d) :
    ∀ᶠ b : ℝ in atTop, ∀ y ≤ -d, ∀ z, F h (exp b) σ z = y →
      W h z * σ ≤ 2*exp b*|y| ∧ σ * W h z * exp (exp b*z) ≤ 2*|y| := by
  filter_upwards [(tendsto_exp_atTop.eventually (eventually_ge_atTop (σ*W h 1 / d))),
    eventually_ge_atTop 0] with b hb hb' y hy z hz
  have he := identity hz
  have hp := exp_pos b
  have ha : y < 0 := by linarith
  have hu : z < -1 := by
    by_contra! hn
    have hw := wle hh (show |z| ≤ 1 by rw [abs_of_neg (neg_side hh hs hz ha)]; linarith)
    linarith [mul_le_mul_of_nonneg_left hw hs.le,(div_le_iff₀ hd).mp hb,
      mul_le_mul_of_nonneg_left hy hp.le,mul_pos (mul_pos hs (wpos h z)) (exp_pos (exp b*z))]
  have h₁ : exp (exp b*z) ≤ 1/2 := by
    rw [← neg_neg (exp b*z),exp_neg,inv_eq_one_div]
    exact one_div_le_one_div_of_le (by norm_num) (by
      linarith [add_one_le_exp (-(exp b*z)),one_le_exp_iff.mpr hb',
        mul_lt_mul_of_pos_left hu hp])
  have h₂ : exp b * exp (exp b*z) ≤ 1 := by
    rw [← exp_add,exp_le_one_iff]
    linarith [add_one_le_exp b,mul_lt_mul_of_pos_left hu hp]
  have h₃ : W h z * σ ≤ 2*exp b*|y| := by
    rw [abs_of_neg ha]
    linarith [mul_le_mul_of_nonneg_left h₁ (mul_pos hs (wpos h z)).le]
  exact ⟨h₃,by linarith only [mul_le_mul_of_nonneg_right h₃ (exp_pos (exp b*z)).le,
    mul_le_mul_of_nonneg_left h₂ (abs_nonneg y)]⟩

theorem lower_left (hh : 0 < h) (hs : 0 < σ) (hd : 0 < d) (hD : 0 < D) :
    ∃ C : ℝ, ∀ᶠ b : ℝ in atTop, ∀ y ∈ Icc (-D) (-d),
      -(1/h)*b - log b - C ≤ L h y (exp b) σ := by
  let A := (log (2*D) - log σ)/h
  let K := 2*D + h * (|A|+1+1/h) * D
  have hk : 0 < K := by unfold K; positivity
  refine ⟨A + log K,?_⟩
  filter_upwards [negative hh hs hd,eventually_ge_atTop 1] with b hb hb' y hy
  have hp : 0 < b := by linarith
  let z := Z h y (exp b) σ
  have hz : F h (exp b) σ z = y := evaluate hh hs _ _
  obtain ⟨ha,he⟩ := hb y hy.2 z hz
  have hy' : |y| ≤ D := abs_le.mpr ⟨hy.1,by linarith [hy.2]⟩
  have hw : W h z * σ ≤ (2*D)*exp b := by
    linarith only [ha,mul_le_mul_of_nonneg_left hy' (exp_pos b).le]
  have hl := log_le_log (mul_pos (wpos _ _) hs) hw
  rw [log_mul (wpos _ _).ne' hs.ne',log_mul (by positivity) (exp_pos _).ne',
    W,log_exp,log_exp] at hl
  have hq : z^2/2 ≤ A + (1/h)*b := by unfold A; field_simp; linarith
  have ht : |z| ≤ (|A|+1+1/h)*b := by
    linarith only [hq,sq_nonneg (|z|-1),sq_abs z,
      le_mul_of_one_le_right (show 0 ≤ |A|+1 by positivity) hb',le_abs_self A]
  have hu : J h (exp b) σ z ≤ K*b := by
    rw [jacobian hz]
    have ht' : h*z*y ≤ h*|z| * |y| := by
      rw [mul_assoc,mul_assoc,← abs_mul]
      exact mul_le_mul_of_nonneg_left (le_abs_self _) hh.le
    unfold K
    have ht'' : h*|z| * |y| ≤ h*((|A|+1+1/h)*b)*D := by gcongr
    linarith only [he,hy',ht',ht'',le_mul_of_one_le_right hD.le hb']
  have hj := log_le_log (jpos hh hs _ _) hu
  rw [log_mul hk.ne' hp.ne'] at hj
  rw [log_at hh hs hz]
  linarith only [hj,hq]

theorem along (hh : 0 < h) (hs : 0 < σ) (y t : ℝ) :
    ∃ C : ℝ, ∀ᶠ b : ℝ in atTop,
      gain h (y-t)*b - log b - C ≤ L h (y-(t-shift h σ b)) (exp b) σ := by
  have hm : Tendsto (fun b ↦ y-(t-shift h σ b)) atTop (𝓝 (y-t)) := by
    simpa using (tendsto_const_nhds (x := y)).sub
      ((tendsto_const_nhds (x := t)).sub (move hh hs))
  rw [gain]
  split
  next h₀ =>
    obtain rfl := sub_eq_zero.mp h₀
    refine ⟨2 + log (peakCost h σ),?_⟩
    filter_upwards [eventually_ge_atTop 1] with b hb
    simpa using lower_peak hh hs hb
  next h₀ =>
    split
    next hy =>
      obtain ⟨C,hC⟩ := lower_left hh hs (half_pos (neg_pos.mpr hy))
        (show 0 < -(y-t)+1 by linarith)
      refine ⟨C,?_⟩
      filter_upwards [hC,hm.eventually (Icc_mem_nhds (by linarith :
        -(-(y-t)+1) < y-t) (by linarith : y-t < -(-(y-t)/2)))] with b hb hb'
      exact hb _ hb'
    next hy =>
      obtain ⟨C,hC⟩ := lower_right hh hs (show 0 < y-t+1 by linarith)
      refine ⟨C,?_⟩
      have hu : 0 < y-t := lt_of_le_of_ne (not_lt.mp hy) (Ne.symm h₀)
      filter_upwards [eventually_ge_atTop 1,
        hm.eventually (Ioc_mem_nhds hu (by linarith : y-t < y-t+1))] with b hb hb'
      simpa using hC b hb _ hb'

theorem diverge (hh : 0 < h) (hs : 0 < σ) (hc : ¬check h x) (R : ℝ) :
    ∃ m v, R < fit h σ x m v := by
  unfold check at hc
  push Not at hc
  obtain ⟨j,hj⟩ := hc
  let A := ∑ i, gain h (x i - x j)
  have ha : 0 < A := hj
  have hn : 0 < (n:ℝ) := by exact_mod_cast (Nat.zero_le j.val).trans_lt j.isLt
  let a := A / (2*n)
  have he : 0 < a := by unfold a; positivity
  have hna : n*a = A/2 := by unfold a; field_simp
  choose C hC using fun i ↦ along hh hs (x i) (x j)
  obtain ⟨b,hb,hb',hb''⟩ := ((eventually_all.mpr hC).and ((eventually_gt_atTop 0).and
    (eventually_gt_atTop ((R + ∑ i, C i - n*log a)/(A/2))))).exists
  have hl := log_le_sub_one_of_pos (mul_pos he hb')
  rw [log_mul he.ne' hb'.ne'] at hl
  have hu := (div_lt_iff₀ (half_pos ha)).mp hb''
  have hd := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hb i
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,← Finset.sum_mul,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hd
  refine ⟨x j-shift h σ b,exp b,lt_of_lt_of_le ?_ hd⟩
  change R < A*b - n*log b - ∑ i, C i
  linarith only [hu,mul_le_mul_of_nonneg_left hl hn.le,congrArg (· * b) hna,hn]

theorem unbounded (hh : 0 < h) (hs : 0 < σ) (hc : ¬passes h x) (R : ℝ) :
    ∃ m v, R < fit h σ x m v := by
  by_cases hp : check h x
  · obtain ⟨m,v,he⟩ := diverge hh hs (fun h ↦ hc ⟨hp,h⟩) R
    exact ⟨-m,-v,by simpa using (he.trans_eq (reflect hh hs (-x) m v).symm)⟩
  exact diverge hh hs hp R

theorem exists_iff (hn : 0 < n) (hh : 0 < h) (hs : 0 < σ) :
    (∃ m v, ∀ m' v', fit h σ x m' v' ≤ fit h σ x m v) ↔ passes h x := by
  refine ⟨?_,attain hn hh hs⟩
  rintro ⟨m,v,hb⟩
  by_contra hc
  obtain ⟨a,b,he⟩ := unbounded hh hs hc (fit h σ x m v)
  exact he.not_ge (hb a b)

end
end Asymptotics.GandhLocationSkew
end
