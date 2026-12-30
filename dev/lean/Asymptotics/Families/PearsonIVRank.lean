module

public import Asymptotics.Families.PearsonIVScore
import Mathlib.Analysis.SpecialFunctions.Trigonometric.ArctanDeriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Full rank of the Pearson IV score

After multiplication by the standardized quadratic, the directional
score is the sum of a quadratic, a log term and an arctangent term.
Its odd and even parts at zero, one and two separate the four directions.

## Deviations

Rank is pointwise throughout the proper domain. No lower bound on the
smallest eigenvalue is claimed near its boundary.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

private theorem separate {a b c d C m v : ℝ} (hm : 0 < m)
    (he : ∀ y : ℝ, (2*m*y+v)*(a+y*b) =
      (1+y^2)*(C + log (1+y^2)*c + arctan y*d)) :
    a = 0 ∧ b = 0 ∧ c = 0 ∧ d = 0 := by
  have h0 := he 0
  have h1 := he 1
  have h2 := he 2
  have h3 := he (-1)
  have h4 := he (-2)
  norm_num [arctan_neg, arctan_one] at h0 h1 h2 h3 h4
  have ha : 4 * (π/4) < 5 * arctan 2 := by
    have h := arctan_strictMono (show (1:ℝ) < 2 by norm_num)
    rw [arctan_one] at h
    linarith [pi_pos]
  have hl : 8 * log 2 < 5 * log 5 := by
    have h := log_lt_log (by norm_num : (0:ℝ) < 2^2) (by norm_num : (2:ℝ)^2 < 5)
    rw [log_pow, Nat.cast_ofNat] at h
    linarith [log_pos (by norm_num : (1:ℝ) < 2)]
  have hd : d = 0 := (mul_eq_zero.mp
    (show (4 * (π/4) - 5 * arctan 2) * d = 0 by linarith)).resolve_left
      (sub_ne_zero.mpr ha.ne)
  have hc : c = 0 := (mul_eq_zero.mp
    (show (8 * log 2 - 5 * log 5) * c = 0 by linarith)).resolve_left
      (sub_ne_zero.mpr hl.ne)
  subst d c
  have hu : 2*m*a + v*b = 0 := by linarith
  have hw : 2*m*b - v*a = 0 := by linarith
  have hh : (4*m^2+v^2)*a = 0 := by linear_combination 2*m*hu - v*hw
  have haz := (mul_eq_zero.mp hh).resolve_left (by positivity)
  exact ⟨haz, (mul_eq_zero.mp (show 2*m*b = 0 by rw [haz] at hw; linarith)).resolve_left
    (by positivity), rfl, rfl⟩

private def constant (p : V) := log (p 1) + log (normalizer (p 2) (p 3))

private theorem directional {p : V} (hp : p ∈ proper) (v : V) (y : ℝ)
    (h : ⟪score (p 0 + p 1 * y) p, v⟫_ℝ = 0) :
    (2*p 2*y+p 3)*(v 0/p 1+y*(v 1/p 1)) =
      (1+y^2)*(fderiv ℝ constant p v + log (1+y^2)*v 2 + arctan y*v 3) := by
  let x := p 0 + p 1*y
  let u (t : ℝ) := p + t • v
  have hu : HasDerivAt u v 0 := by
    simpa only [one_smul] using (((hasDerivAt_id' (0:ℝ)).smul_const v).const_add p)
  have he : u 0 = p := by simp [u]
  have hd (j : Fin 4) : HasDerivAt (fun t ↦ u t j) (v j) 0 :=
    (EuclideanSpace.proj j : V →L[ℝ] ℝ).hasFDerivAt.comp_hasDerivAt 0 hu
  have hs := hp.1
  have hy : (x - u 0 0) / u 0 1 = y := by
    dsimp [x]
    rw [he, add_sub_cancel_left, mul_div_cancel_left₀ _ hs.ne']
  have hz : HasDerivAt (fun t ↦ (x - u t 0) / u t 1)
      (-(v 0/p 1+y*(v 1/p 1))) 0 := by
    convert ((hd 0).const_sub x).div (hd 1) (by rw [he]; exact hs.ne') using 1
    dsimp [x]
    rw [he]
    field_simp
    ring
  have ht := ((((((hz.pow 2).const_add 1).log (by dsimp; positivity)).neg.mul (hd 2))).sub
    (hz.arctan.mul (hd 3)))
  have hc : DifferentiableAt ℝ constant p :=
    (((EuclideanSpace.proj 1 : V →L[ℝ] ℝ).differentiableAt).log hs.ne').add
      (((partition_smooth hp.2).differentiableAt (by norm_num)).log (normalizer_pos hp.2 _).ne')
  have hc' : HasDerivAt (fun t ↦ constant (u t)) (fderiv ℝ constant p v) 0 :=
    (show HasFDerivAt constant (fderiv ℝ constant p) (u 0) by rw [he]; exact hc.hasFDerivAt)
      |>.comp_hasDerivAt 0 hu
  have hl : HasDerivAt (fun t ↦ L x (u t)) 0 0 := by
    have h' : HasDerivAt (fun t ↦ L x (u t)) ⟪score x p, v⟫_ℝ 0 :=
      (show HasFDerivAt (L x) (innerSL ℝ (score x p)) (u 0) by
        rw [he]; exact has_score hp x) |>.comp_hasDerivAt 0 hu
    change ⟪score x p, v⟫_ℝ = 0 at h
    rwa [h] at h'
  have hh := (ht.sub hc').unique hl
  simp only [Nat.cast_ofNat, Nat.reduceSub, pow_one, Pi.pow_apply, Pi.neg_apply] at hh
  rw [hy, he] at hh
  have h1 : 0 < 1 + y^2 := by positivity
  field_simp at hh ⊢
  linarith

theorem score_rank {p : V} (hp : p ∈ proper) (v : V)
    (h : ∀ x, ⟪score x p, v⟫_ℝ = 0) : v = 0 := by
  obtain ⟨ha,hb,hc,hd⟩ := separate (show 0 < p 2 by linarith [hp.2])
    (fun y ↦ directional hp v y (h _))
  ext j
  fin_cases j
  · exact (div_eq_zero_iff.mp ha).resolve_right hp.1.ne'
  · exact (div_eq_zero_iff.mp hb).resolve_right hp.1.ne'
  · exact hc
  · exact hd

end
end Asymptotics.PearsonIV.Mixed
end
