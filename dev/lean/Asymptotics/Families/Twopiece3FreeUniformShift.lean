module
public import Asymptotics.Families.Twopiece2MovingUniformPeel
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Twopiece3FreeUniformShift
open Twopiece2MovingUniformPeel

noncomputable def trunc (right : Bool) (μ ρ v x : ℝ) :=
  if 9/10 ≤ sideRadial right μ ρ x then (sideRadial right μ ρ x)^v else 0

/-- Removing the central part of each one-sided radial sum costs at
most n*(0.9)^v; this is negligible relative to n/v at high shape. -/
theorem trunc_sum_bound {n : ℕ} (x : Fin n → ℝ) {μ ρ v : ℝ}
    (_hρ : 0<ρ) (hv : 0<v) (right : Bool) :
    (∑ i,(sideRadial right μ ρ (x i))^v) ≤
      (∑ i,trunc right μ ρ v (x i))+(n:ℝ)*(9/10:ℝ)^v := by
  calc
    _ ≤ ∑ i,(trunc right μ ρ v (x i)+(9/10:ℝ)^v) := by
      apply Finset.sum_le_sum
      intro i _
      unfold trunc
      split
      · exact le_add_of_nonneg_right (rpow_nonneg (by norm_num) _)
      · rw [zero_add]
        exact rpow_le_rpow (side_nonneg right μ ρ _) (le_of_not_ge ‹¬ _›) hv.le
    _ = _ := by simp [Finset.sum_add_distrib,nsmul_eq_mul]

theorem central_negligible :
    ∃ V≥20,∀ v≥V, v*(9/10:ℝ)^v≤1/50 := by
  have h := tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 1
    (-log (9/10:ℝ)) (neg_pos.mpr (log_neg (by norm_num) (by norm_num)))
  obtain ⟨V,hV⟩ := eventually_atTop.mp (h.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1/50)))
  refine ⟨max 20 V,le_max_left _ _,fun v hv ↦ ?_⟩
  have hh := hV v ((le_max_right _ _).trans hv)
  change v^(1:ℝ)*exp (-(-log (9/10:ℝ))*v)<1/50 at hh
  rw [rpow_one,neg_neg,exp_mul,exp_log (by norm_num : (0:ℝ)<9/10)] at hh
  exact hh.le

/-- Weighted convexity gives a uniform lower bound on the sum of
the two side factors, even when the centre is shifted arbitrarily. -/
theorem factor_sum {v d : ℝ} (hv : 1≤v) (hd : 0≤d) :
    19/10≤(1+d)^v+(max (1-d/(9/10)) 0)^v := by
  let a := (10/19:ℝ)
  let b := (9/19:ℝ)
  let y := max (1-d/(9/10)) 0
  have ha : 0≤a := by dsimp [a]; norm_num
  have hb : 0≤b := by dsimp [b]; norm_num
  have hab : a+b=1 := by dsimp [a,b]; norm_num
  have hy : 0≤y := le_max_right _ _
  have hbase : 1≤a*(1+d)+b*y := by
    have h := le_max_left (1-d/(9/10)) (0:ℝ)
    dsimp [a,b,y]
    linarith
  have hc := (convexOn_rpow hv).2 (show 1+d∈Ici (0:ℝ) by simp; linarith)
    (show y∈Ici (0:ℝ) from hy) ha hb hab
  simp only [smul_eq_mul] at hc
  have h := (rpow_le_rpow zero_le_one hbase (by linarith : 0≤v)).trans hc
  rw [one_rpow] at h
  have h1 := mul_le_mul_of_nonneg_right (show b≤a by dsimp [a,b]; norm_num) (rpow_nonneg hy v)
  dsimp [a,b] at h h1
  change 19/10≤(1+d)^v+y^v
  linarith

/-- A pointwise lower bound for both edge terms at any displaced centre.
The far-side coefficient multiplies the truncated radius by 1+d,
the near-side coefficient by max(1-d/0.9,0). -/
theorem point_shift {μ ρ m x v : ℝ} (hρ : 0<ρ) (hv : 0<v)
    (hx : x∈Ioo (μ-ρ) (μ+ρ)) (right : Bool)
    (hm : if right then m≤μ else μ≤m) :
    let d := |m-μ|/ρ
    (1+d)^v*trunc right μ ρ v x+
        (max (1-d/(9/10)) 0)^v*trunc (!right) μ ρ v x≤(|x-m|/ρ)^v := by
  let d := |m-μ|/ρ
  let r := sideRadial right μ ρ x
  let t := sideRadial (!right) μ ρ x
  have hr := side_nonneg right μ ρ x
  have ht := side_nonneg (!right) μ ρ x
  have hr1 := side_le_one right hρ hx
  have ht1 := side_le_one (!right) hρ hx
  have hd : 0≤d := by dsimp [d]; positivity
  have hdisjoint : r=0 ∨ t=0 := by
    have hL (h : μ≤x) : sideRadial false μ ρ x=0 :=
      max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h) hρ.le)
    have hR (h : x≤μ) : sideRadial true μ ρ x=0 :=
      max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h) hρ.le)
    rcases le_total x μ with h|h
    · cases right
      · exact Or.inr (hR h)
      · exact Or.inl (hR h)
    · cases right
      · exact Or.inl (hL h)
      · exact Or.inr (hL h)
  have hfar : 9/10≤r → r*(1+d)≤|x-m|/ρ := by
    intro h
    have hrp : 0<r := (by norm_num : (0:ℝ)<9/10).trans_le h
    have hsum : r+d≤|x-m|/ρ := by
      cases right
      · change μ≤m at hm
        have he : 0<(μ-x)/ρ := by
          dsimp [r,sideRadial] at hrp
          exact lt_of_not_ge (fun hh ↦ by rw [max_eq_right hh] at hrp; exact (lt_irrefl _ hrp))
        have hr' : r=(μ-x)/ρ := max_eq_left he.le
        rw [hr']
        dsimp [d]
        rw [abs_of_nonneg (sub_nonneg.mpr hm),← add_div]
        exact div_le_div_of_nonneg_right (by linarith [neg_abs_le (x-m)]) hρ.le
      · change m≤μ at hm
        have he : 0<(x-μ)/ρ := by
          dsimp [r,sideRadial] at hrp
          exact lt_of_not_ge (fun hh ↦ by rw [max_eq_right hh] at hrp; exact (lt_irrefl _ hrp))
        have hr' : r=(x-μ)/ρ := max_eq_left he.le
        rw [hr']
        dsimp [d]
        rw [abs_of_nonpos (sub_nonpos.mpr hm),← add_div]
        exact div_le_div_of_nonneg_right (by linarith [le_abs_self (x-m)]) hρ.le
    calc
      _ = r+r*d := by ring
      _ ≤ r+d := by linarith [mul_le_of_le_one_left hd hr1]
      _ ≤ _ := hsum
  have hnear : 9/10≤t → t*max (1-d/(9/10)) 0≤|x-m|/ρ := by
    intro h
    have htp : 0<t := (by norm_num : (0:ℝ)<9/10).trans_le h
    have hdiff : t-d≤|x-m|/ρ := by
      cases right
      · change μ≤m at hm
        have he : 0<(x-μ)/ρ := by
          dsimp [t,sideRadial] at htp
          exact lt_of_not_ge (fun hh ↦ by rw [max_eq_right hh] at htp; exact (lt_irrefl _ htp))
        have ht' : t=(x-μ)/ρ := max_eq_left he.le
        rw [ht']
        dsimp [d]
        rw [abs_of_nonneg (sub_nonneg.mpr hm),← sub_div]
        exact div_le_div_of_nonneg_right (by linarith [le_abs_self (x-m)]) hρ.le
      · change m≤μ at hm
        have he : 0<(μ-x)/ρ := by
          dsimp [t,sideRadial] at htp
          exact lt_of_not_ge (fun hh ↦ by rw [max_eq_right hh] at htp; exact (lt_irrefl _ htp))
        have ht' : t=(μ-x)/ρ := max_eq_left he.le
        rw [ht']
        dsimp [d]
        rw [abs_of_nonpos (sub_nonpos.mpr hm),← sub_div]
        exact div_le_div_of_nonneg_right (by linarith [neg_abs_le (x-m)]) hρ.le
    rw [max_def]
    split
    · rw [mul_zero]; positivity
    · have hh := mul_le_mul_of_nonneg_right h (show 0≤d/(9/10) by positivity)
      have he : (9/10:ℝ)*(d/(9/10))=d := by ring
      rw [he] at hh
      linarith only [hdiff,hh,show t*(1-d/(9/10))=t-t*(d/(9/10)) by ring]
  change (1+d)^v*trunc right μ ρ v x+
    (max (1-d/(9/10)) 0)^v*trunc (!right) μ ρ v x≤_
  unfold trunc
  change (1+d)^v*(if 9/10≤r then r^v else 0)+
    (max (1-d/(9/10)) 0)^v*(if 9/10≤t then t^v else 0)≤_
  by_cases H : 9/10≤r
  · have ht0 : t=0 := hdisjoint.resolve_left (by linarith)
    rw [ite_eq_left H,ht0,ite_eq_right (by norm_num : ¬ (9/10:ℝ)≤0),mul_zero,add_zero,
      ← mul_rpow (by positivity) hr]
    exact rpow_le_rpow (by positivity) (by simpa [mul_comm] using hfar H) hv.le
  · rw [ite_eq_right H,mul_zero,zero_add]
    by_cases J : 9/10≤t
    · rw [ite_eq_left J,← mul_rpow (le_max_right _ _) ht]
      exact rpow_le_rpow (by positivity) (by simpa [mul_comm] using hnear J) hv.le
    · rw [ite_eq_right J,mul_zero]
      positivity

/-- If both truncated edge sums retain at least two fifths of n/v,
every trial location incurs a radial cost above three quarters of n/v. -/
theorem all_location_lower {n : ℕ} (hn : 0<n) (x : Fin n → ℝ) {μ ρ v : ℝ}
    (hρ : 0<ρ) (hv : 1≤v) (hx : ∀ i,x i∈Ioo (μ-ρ) (μ+ρ))
    (hside : ∀ right : Bool, 2/5*((n:ℝ)/v)≤∑ i,trunc right μ ρ v (x i))
    (m : ℝ) :
    3/4*((n:ℝ)/v)<∑ i,(|x i-m|/ρ)^v := by
  have hvp : 0<v := zero_lt_one.trans_le hv
  let k := (n:ℝ)/v
  have hk : 0<k := div_pos (Nat.cast_pos.mpr hn) hvp
  let d := |m-μ|/ρ
  have hd : 0≤d := by dsimp [d]; positivity
  let right := decide (m≤μ)
  have hm : if right then m≤μ else μ≤m := by
    dsimp [right]
    by_cases h : m≤μ
    · simp [h]
    · simp [h,le_of_not_ge h]
  have h := Finset.sum_le_sum (fun (i : Fin n) (_ : i∈Finset.univ) ↦ point_shift hρ hvp (hx i) right hm)
  change (∑ i,((1+d)^v*trunc right μ ρ v (x i)+
      (max (1-d/(9/10)) 0)^v*trunc (!right) μ ρ v (x i)))≤_ at h
  rw [Finset.sum_add_distrib,← Finset.mul_sum,← Finset.mul_sum] at h
  have hL := mul_le_mul_of_nonneg_left (hside right) (rpow_nonneg (show 0≤1+d by linarith) v)
  have hR := mul_le_mul_of_nonneg_left (hside (!right)) (rpow_nonneg (le_max_right (1-d/(9/10)) (0:ℝ)) v)
  have hF := mul_le_mul_of_nonneg_right (factor_sum hv hd) (show 0≤2/5*k by positivity)
  change 3/4*k<_
  have h1 : (19/10:ℝ)*(2/5*k)≤(1+d)^v*(2/5*k)+(max (1-d/(9/10)) 0)^v*(2/5*k) := by
    rw [← add_mul]
    exact hF
  change (1+d)^v*(2/5*k)≤_ at hL
  change (max (1-d/(9/10)) 0)^v*(2/5*k)≤_ at hR
  linarith only [hk,h,hL,hR,h1]

end Asymptotics.Twopiece3FreeUniformShift
