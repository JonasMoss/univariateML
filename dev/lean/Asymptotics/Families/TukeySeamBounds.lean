module

public import Asymptotics.Families.TukeySeamScore

set_option linter.style.header false

/-! # Tukey score and flux bounds through the logistic shape

The shorter tail to the power `1-λ` bounds the reciprocal quantile
slope. For negative shapes this compensates exactly for the additional
power in the bound on the quantile and its shape derivative.

## Deviations

Bounds are pointwise on the open probability interval. The constants
may depend on both the parameter and the direction.
-/

@[expose] public section

open Real Set
open UnivariateML.TLHeldScale (Q)
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {u l : ℝ} {p : V}

theorem slope_inv_bound (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) :
    (jac l u)⁻¹ ≤ (min u (1-u))^(1-l) := by
  have hm : 0 < min u (1-u) := lt_min hu.1 (sub_pos.mpr hu.2)
  rw [show 1-l = -(l-1) by ring,rpow_neg hm.le]
  apply inv_anti₀ (by positivity)
  unfold jac
  rcases min_choice u (1-u) with h|h
  · rw [h]
    exact le_add_of_nonneg_right (rpow_nonneg (sub_nonneg.mpr hu.2.le) _)
  · rw [h]
    exact le_add_of_nonneg_left (rpow_nonneg hu.1.le _)

private theorem slope_log_bound (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) :
    |jacL l u / jac l u| ≤ |log u| + |log (1-u)| := by
  have h₁ := rpow_pos_of_pos hu.1 (l-1)
  have h₂ := rpow_pos_of_pos (sub_pos.mpr hu.2) (l-1)
  rw [abs_div,abs_of_pos (jac_pos hu),div_le_iff₀ (jac_pos hu)]
  unfold jacL jac
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul,abs_of_pos h₁,abs_of_pos h₂]
  nlinarith only [mul_nonneg h₁.le (abs_nonneg (log (1-u))),
    mul_nonneg h₂.le (abs_nonneg (log u))]

private theorem slope_prob_bound (hu : u ∈ Ioo (0 : ℝ) 1) (l : ℝ) :
    |jacU l u / jac l u| ≤ |l-1| / min u (1-u) := by
  let m := min u (1-u)
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have h₁ := rpow_pos_of_pos hu.1 (l-2)
  have h₂ := rpow_pos_of_pos (sub_pos.mpr hu.2) (l-2)
  have h (t : ℝ) (ht : m ≤ t) : t^(l-2)*m ≤ t^(l-1) := by
    have ht' := hm.trans_le ht
    calc
      _ ≤ t^(l-2)*t := by gcongr
      _ = t^(l-1) := by rw [←rpow_add_one ht'.ne',show l-2+1 = l-1 by ring]
  rw [abs_div,abs_of_pos (jac_pos hu),div_le_div_iff₀ (jac_pos hu) hm,jacU,abs_mul,mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
  apply (mul_le_mul_of_nonneg_right (abs_sub _ _) hm.le).trans
  rw [abs_of_pos h₁,abs_of_pos h₂,add_mul]
  exact add_le_add (h _ (min_le_left _ _)) (h _ (min_le_right _ _))

private theorem tangent_bound (p v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    |tangent p v u| ≤ (|v 0| + |v 1| + |p 1 * v 2|) *
      ((min u (1-u))^(-max (-p 2) 0) * (1 + (|log u| + |log (1-u)|)^2)) := by
  let m := min u (1-u)
  let L := |log u| + |log (1-u)|
  let B := max (-p 2) 0
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hm' : m ≤ 1 := (min_le_left _ _).trans hu.2.le
  have hB : 0 ≤ B := le_max_right _ _
  have hpow : 1 ≤ m^(-B) := one_le_rpow_of_pos_of_le_one_of_nonpos hm hm' (neg_nonpos.mpr hB)
  have hL : 1 ≤ 1 + L^2 := le_add_of_nonneg_right (sq_nonneg _)
  have hj (j : ℕ) := jet_bound hu hB (show -B ≤ p 2 by unfold B; linarith [le_max_left (-p 2) 0]) j
  have hQ : |Q (p 2) u| ≤ m^(-B) * (1+L^2) := by
    rw [←jet_zero hu]
    apply (hj 0).trans
    rw [Nat.zero_add,pow_one]
    exact mul_le_mul_of_nonneg_left (show L ≤ 1+L^2 by nlinarith [sq_nonneg (L-1)])
      (by positivity)
  have hJ : |jet 1 (p 2) u| ≤ m^(-B) * (1+L^2) :=
    (hj 1).trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left zero_le_one) (by positivity))
  unfold tangent
  apply (abs_add_le _ _).trans
  rw [add_mul,add_mul,abs_mul (p 1 * v 2)]
  apply add_le_add _ (mul_le_mul_of_nonneg_left hJ (abs_nonneg _))
  apply (abs_add_le _ _).trans
  rw [abs_mul]
  exact add_le_add (le_mul_of_one_le_right (abs_nonneg _) (one_le_mul_of_one_le_of_one_le hpow hL))
    (mul_le_mul_of_nonneg_left hQ (abs_nonneg _))


noncomputable def fluxConstant (p v : V) :=
  (|v 0| + |v 1| + |p 1 * v 2|) / p 1

noncomputable def scoreConstant (p v : V) :=
  |v 1 / p 1| + |v 2| + |p 2 - 1| * fluxConstant p v

theorem flux_bound_explicit (hs : 0 < p 1) (v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    |flux p v u| ≤ fluxConstant p v * (min u (1-u))^(1-max (p 2) 0) *
      (1 + (|log u| + |log (1-u)|)^2) := by
  unfold fluxConstant
  let D := |v 0| + |v 1| + |p 1 * v 2|
  have hD : 0 ≤ D := by unfold D; positivity
  let m := min u (1-u)
  let L := |log u| + |log (1-u)|
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hJ := jac_pos (l:=p 2) hu
  have he : 1-max (p 2) 0 = -max (-p 2) 0 + (1-p 2) := by
    rcases le_total 0 (p 2) with h|h
    · rw [max_eq_left h,max_eq_right (neg_nonpos.mpr h)]; ring
    · rw [max_eq_right h,max_eq_left (neg_nonneg.mpr h)]; ring
  calc
    _ = |tangent p v u| / p 1 * (jac (p 2) u)⁻¹ := by
      rw [flux,abs_div,abs_mul,abs_of_pos hs,abs_of_pos hJ,←div_eq_mul_inv,div_div]
    _ ≤ (D * (m^(-max (-p 2) 0) * (1+L^2))) / p 1 * m^(1-p 2) := by
      exact mul_le_mul (div_le_div_of_nonneg_right (tangent_bound p v hu) hs.le)
        (slope_inv_bound hu _) (by positivity) (by positivity)
    _ = _ := by rw [he,rpow_add hm]; dsimp [L,m]; ring

/-- The flux loses at most the positive part of the shape from a full
power of the shorter tail. -/
theorem flux_bound (hs : 0 < p 1) (v : V) :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ u ∈ Ioo (0 : ℝ) 1, |flux p v u| ≤
      C * (min u (1-u))^(1-max (p 2) 0) * (1 + (|log u| + |log (1-u)|)^2) := by
  exact ⟨fluxConstant p v,by unfold fluxConstant; positivity,fun _ ↦ flux_bound_explicit hs v⟩

theorem score_bound_explicit (hs : 0 < p 1) (v : V) (hu : u ∈ Ioo (0 : ℝ) 1) :
    |score p v u| ≤ scoreConstant p v * (min u (1-u))^(-max (p 2) 0) *
      (1 + (|log u| + |log (1-u)|)^2) := by
  unfold scoreConstant
  let D := fluxConstant p v
  let m := min u (1-u)
  let L := |log u| + |log (1-u)|
  let a := max (p 2) 0
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hm' : m ≤ 1 := (min_le_left _ _).trans hu.2.le
  have hpow : 1 ≤ m^(-a) :=
    one_le_rpow_of_pos_of_le_one_of_nonpos hm hm' (neg_nonpos.mpr (le_max_right _ _))
  have hL : 1 ≤ 1+L^2 := le_add_of_nonneg_right (sq_nonneg _)
  have h1 := one_le_mul_of_one_le_of_one_le hpow hL
  have h2 : L ≤ m^(-a) * (1+L^2) :=
    (show L ≤ 1+L^2 by nlinarith [sq_nonneg (L-1)]).trans (le_mul_of_one_le_left
      (by positivity) hpow)
  have he : jacU (p 2) u / jac (p 2) u ^ 2 * (tangent p v u / p 1) =
      jacU (p 2) u / jac (p 2) u * flux p v u := by
    unfold flux
    ring
  rw [score,he,mul_assoc,add_mul,add_mul]
  apply (abs_add_le _ _).trans
  rw [abs_neg,abs_mul]
  apply add_le_add
  · apply (abs_add_le _ _).trans
    rw [abs_mul]
    exact add_le_add (le_mul_of_one_le_right (abs_nonneg _) h1)
      (mul_le_mul_of_nonneg_left ((slope_log_bound hu _).trans h2) (abs_nonneg _))
  calc
    _ ≤ |p 2 - 1| / m * (D * m^(1-a) * (1+L^2)) :=
      mul_le_mul (slope_prob_bound hu _) (flux_bound_explicit hs v hu)
        (abs_nonneg _) (by positivity)
    _ = _ := by
      rw [sub_eq_add_neg 1 a,rpow_add hm,rpow_one]
      dsimp [L,m,a,D] at *
      field_simp

/-- The score has at most logarithmic growth for nonpositive shapes,
and loses one power of the shorter tail relative to the flux. -/
theorem score_bound (hs : 0 < p 1) (v : V) :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ u ∈ Ioo (0 : ℝ) 1, |score p v u| ≤
      C * (min u (1-u))^(-max (p 2) 0) * (1 + (|log u| + |log (1-u)|)^2) := by
  exact ⟨scoreConstant p v,by unfold scoreConstant fluxConstant; positivity,
    fun _ ↦ score_bound_explicit hs v⟩

end Asymptotics.TukeyLambdaRegular.Seam
