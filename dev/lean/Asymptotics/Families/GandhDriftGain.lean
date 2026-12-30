module

public import Asymptotics.Families.GandhDrift
import all Asymptotics.Families.GandhConsistency
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scale collapse toward a tie at nonzero skew

At scale exp (−h b²/2), every noncentral latent variable has absolute
value between b/2 and 2b for large b. An observation on the side
g (x − t) > 0 gives a gain of order b after removing the leading
polynomial term. All other losses are at most logarithmic in b.

## Deviations

This argument holds the two shapes fixed with h > 0. It gives a
lower bound along the path with median exactly at the tie.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GQuantileAttainment
open Asymptotics.GandhSections

namespace Asymptotics.GandhCritical

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {g h t y z : ℝ}

open GandhSymmetric (r δ)

def scale (h b : ℝ) := exp (-(h*(b^2/2)))

theorem spos (h b : ℝ) : 0 < scale h b := exp_pos _

theorem window (g : ℝ) (hh : 0 < h) (hy : y ≠ 0) :
    ∀ᶠ b : ℝ in atTop, ∀ z, W g h z = y / scale h b →
      1 ≤ |z| ∧ b/2 ≤ |z| ∧ |z| ≤ 2*b := by
  let c := |log (abs y)| + |log (d g)| + (1 + |g|)
  filter_upwards [eventually_gt_atTop (2:ℝ),eventually_gt_atTop (4*c/h)] with b hb hk z hz
  have hb' : 0 < b := by linarith
  have hc : 4*c*b < b*h*b := mul_lt_mul_of_pos_right ((div_lt_iff₀ hh).mp hk) hb'
  have hz' : z ≠ 0 := by
    rintro rfl
    have he : W g h 0 = 0 := by simp [W_eq,Gandh.base]
    exact div_ne_zero hy (spos h b).ne' (hz.symm.trans he)
  have he := W_log g h hz'
  rw [hz,abs_div,abs_of_pos (spos h b),log_div (abs_pos.mpr hy).ne' (spos h b).ne',
    scale,log_exp] at he
  have hc₁ : 4 * |log (abs y)| + 4*(1+|g|)*b < b*h*b := by
    apply lt_of_le_of_lt _ hc
    unfold c
    linarith [le_mul_of_one_le_right (abs_nonneg (log |y|)) (show 1 ≤ b by linarith),
      mul_nonneg (abs_nonneg (log (d g))) hb'.le]
  have hlo : b/2 ≤ |z| := by
    by_contra! hl
    have ha := log_le_log (abs_pos.mpr (base_ne g hz')) (GandhConsistency.B_bound g z)
    rw [log_exp] at ha
    have hs : z^2 ≤ (b/2)^2 := by rw [← sq_abs]; gcongr
    linarith [show 0 < h*b^2 by positivity, show 0 < (1+|g|)*b by positivity,
      neg_le_abs (log |y|),mul_le_mul_of_nonneg_left hs hh.le,
      mul_le_mul_of_nonneg_left hl.le (show 0 ≤ 1+|g| by positivity)]
  have hz₁ : 1 ≤ |z| := by linarith
  refine ⟨hz₁,hlo,?_⟩
  by_contra! hu
  have hc₂ : |log (abs y)| + |log (d g)| < b*h*b := by
    apply lt_of_le_of_lt _ hc
    have h' : 0 ≤ c := by unfold c; positivity
    have hh' := le_mul_of_one_le_right h' (show 1 ≤ b by linarith)
    unfold c at *
    linarith [abs_nonneg g]
  have hs : (2*b)^2 ≤ z^2 := by rw [← sq_abs z]; gcongr
  linarith [le_abs_self (log |y|),neg_le_abs (log (d g)),log_le_log (dpos g) (d_le g hz₁),
    mul_le_mul_of_nonneg_left hs hh.le,mul_pos (mul_pos hb' hh) hb']

def gain (g h y : ℝ) : ℝ := if 0 < g*y then |g|/(2*h) else 0

def A (g : ℝ) := min (log (d g)) (-log ((d g)⁻¹+|g|))

def D₁ (g h : ℝ) := ((d g)⁻¹ + |g| + h) * 2

def offset (g h y : ℝ) : ℝ :=
  if y = 0 then 0 else A g / h - log (D₁ g h) - r h * log |y|

theorem lower (g : ℝ) (hh : 0 < h) (y t : ℝ) :
    ∀ᶠ b : ℝ in atTop, gain g h (y-t) * b - log b + offset g h (y-t) +
      δ y t h * log (scale h b) ≤ L (ℓ g h) y !₂[t,scale h b] := by
  by_cases e : y = t
  · have hz : ℓ g h 0 = 0 := by
      have hb := (GandhConsistency.transport g hh).base_eq 0
      simpa [ℓ,score,jac,forward,Gandh.shape,Gandh.base] using hb
    filter_upwards [eventually_ge_atTop (1:ℝ)] with b hb
    change _ ≤ ℓ g h ((y-t)/scale h b) - log (scale h b)
    simpa [e,δ,gain,offset,hz] using log_nonneg hb
  have ht := sub_ne_zero.mpr e
  have hd := dpos g
  have hD : 0 < D₁ g h := by unfold D₁; positivity
  filter_upwards [eventually_gt_atTop (0:ℝ),window g hh ht] with b hb hw
  obtain ⟨z,hz⟩ := (GandhConsistency.transport g hh).onto ((y-t)/scale h b)
  change W g h z = _ at hz
  obtain ⟨hz₁,hz₂,hz₃⟩ := hw z hz
  have hz₀ := abs_pos.mp (zero_lt_one.trans_le hz₁)
  have hlo : gain g h (y-t) * b + A g / h ≤ log |Gandh.base g z| / h := by
    unfold gain
    split
    next hs =>
      have hu : 0 < g * W g h z := by
        rw [hz,← mul_div_assoc]
        exact div_pos hs (spos h b)
      field_simp
      linarith [positive_gain hz₁ hu,show A g ≤ -log ((d g)⁻¹+|g|) from min_le_right _ _,
        mul_le_mul_of_nonneg_left hz₂ (abs_nonneg g)]
    next =>
      rw [zero_mul,zero_add]
      exact div_le_div_of_nonneg_right ((min_le_left _ _).trans
        (log_le_log hd (d_le g hz₁))) hh.le
  have hup : log (den g h z) ≤ log (D₁ g h) + log b := by
    rw [← log_mul hD.ne' hb.ne']
    apply log_le_log (den_pos g hh hz₀)
    unfold D₁
    rw [mul_assoc]
    exact (den_bound g hh hz₁).trans (mul_le_mul_of_nonneg_left hz₃ (by positivity))
  rw [decompose g hh (q := !₂[t,scale h b]) (spos h b) e,δ,ite_eq_right e,offset,ite_eq_right ht]
  change _ ≤ drift g h ((y-t)/scale h b) - r h * log |y-t| + (1/h) * log (scale h b)
  rw [← hz,drift_eq _ hh hz₀]
  linarith

theorem linear_gain {a b c : ℝ} (ha : 0 < a) (hb : 0 < b) (B : ℝ) :
    ∀ᶠ u : ℝ in atTop, B < a*u - b * log u + c := by
  have ht := isLittleO_log_id_atTop.tendsto_div_nhds_zero
  filter_upwards [eventually_gt_atTop (0:ℝ),eventually_gt_atTop (2*(B-c)/a),
    ht.eventually (gt_mem_nhds (show 0 < a/(2*b) by positivity))] with u hu h₁ h₂
  change log u / u < a/(2*b) at h₂
  linarith [(div_lt_div_iff₀ hu (by positivity)).mp h₂,(div_lt_iff₀ ha).mp h₁]

/-- One observation in the direction of the skew suffices for divergence. -/
theorem unbounded (hh : 0 < h) (he : atMedian x t * h = n - atMedian x t)
    {j : Fin n} (hj : 0 < g * (x j - t)) :
    ¬ BddAbove (values Gandh.shape x fun m _ a b ↦ a = g ∧ b = h ∧ m = t) := by
  rintro ⟨B,hB⟩
  have hn : 0 < (n:ℝ) := by exact_mod_cast Nat.zero_lt_of_lt j.isLt
  have hg : g ≠ 0 := left_ne_zero_of_mul hj.ne'
  have ha : 0 < ∑ i, gain g h (x i-t) := by
    apply Finset.sum_pos'
    · intro i _
      unfold gain
      split <;> positivity
    exact ⟨j,Finset.mem_univ _,by rw [gain,ite_eq_left hj]; positivity⟩
  obtain ⟨b,hb,hi⟩ := ((linear_gain (c := ∑ i, offset g h (x i-t)) ha hn B).and
    (eventually_all.mpr fun i ↦ lower g hh (x i) t)).exists
  have hi' := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hi i
  rw [Finset.sum_add_distrib,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    ← Finset.sum_mul,← Finset.sum_mul,GandhSymmetric.cancellation hh he,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,zero_mul,add_zero] at hi'
  let q : V := !₂[t,scale h b]
  have hs : q ∈ D := spos h b
  have tr := GandhConsistency.transport g hh
  choose z hz using fun i ↦ tr.surj hs (x i)
  apply (hb.trans_le hi').not_ge
  refine hB ⟨t,scale h b,g,h,z,⟨rfl,rfl,rfl⟩,hs,hh.le,hz,
    fun _ ↦ tr.reg.positive hs hh.le _,Finset.sum_congr rfl ?_⟩
  intro i _
  rw [← hz i]
  exact (tr.score_eq hs (z i)).symm

end
end Asymptotics.GandhCritical
end
