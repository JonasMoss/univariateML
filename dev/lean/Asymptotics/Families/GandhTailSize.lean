module

public import Asymptotics.Families.GandhTailSmooth
import all UnivariateML.Family.GandhZero

/-!
# Comparing observation size to its normal coordinate

Up to linear errors in |z|, log(1+|x|) equals h z²/2. A compact
interior parameter set bounds both h and its reciprocal, so any fixed
positive power of 1+|x| absorbs an exponential linear in |z|.

## Deviations

All constants may depend on skew and the compact set.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

variable {K : Set E} {u : E} {M : ℝ}

structure BoxBound (M : ℝ) (u : E) : Prop where
  median : |u 0| ≤ M
  scale : u 1 ≤ M
  tail : u 2 ≤ M
  logScale : |log (u 1)| ≤ M
  invTail : (u 2)⁻¹ ≤ M

theorem box_bound (hc : IsCompact K) (hs : K ⊆ O) :
    ∃ M : ℝ, 0 < M ∧ ∀ u ∈ K, BoxBound M u := by
  let f := fun u : E ↦ |u 0| + u 1 + u 2 + |log (u 1)| + (u 2)⁻¹
  have hf : ContinuousOn f K := by
    have ht := (pr 2).continuous.continuousOn (s := K)
    have hσ := (pr 1).continuous.continuousOn (s := K)
    exact (((((pr 0).continuous.abs.continuousOn.add hσ).add ht).add
      (hσ.log (fun _ h ↦ (hs h).1.ne')).abs).add (ht.inv₀ (fun _ h ↦ (hs h).2.ne')))
  obtain ⟨N,hN⟩ := hc.exists_bound_of_continuousOn hf
  refine ⟨|N|+1,by positivity,fun u hu ↦ ?_⟩
  have hm := (le_abs_self (f u)).trans ((hN u hu).trans (le_abs_self N))
  unfold f at hm
  have hσ := (hs hu).1
  have ht := (hs hu).2
  constructor <;> linarith [abs_nonneg (u 0),abs_nonneg (log (u 1)),inv_pos.mpr ht]

def R (x : ℝ) := log (1+|x|)

theorem size_upper (hu : u ∈ O) (hm : BoxBound M u) (g x : ℝ) :
    R x ≤ (1+2*M) + u 2 * ((Z g x u)^2/2) + (1+|g|)*|Z g x u| := by
  let z := Z g x u
  let t := u 2 * (z^2/2)
  let w := (1+|g|)*|z|
  have hq : u 0 + u 1 * exp t * B g z = x := at_Z hu g x
  have he : 1 ≤ exp (t+w) := one_le_exp_iff.mpr (add_nonneg
    (mul_nonneg hu.2.le (by positivity)) (by unfold w; positivity))
  have hl : |x-u 0| ≤ u 1 * exp (t+w) := by
    rw [← hq,add_sub_cancel_left,abs_mul,abs_of_pos (mul_pos hu.1 (exp_pos _)),
      exp_add,← mul_assoc]
    exact mul_le_mul_of_nonneg_left (GandhZero.growth _ _) (mul_pos hu.1 (exp_pos _)).le
  rw [R,log_le_iff_le_exp (by positivity),add_assoc,exp_add]
  have hb := mul_le_mul_of_nonneg_right (add_one_le_exp (1+2*M)) (exp_pos (t+w)).le
  have ha := mul_le_mul_of_nonneg_right hm.scale (exp_pos (t+w)).le
  have hm0 := (abs_nonneg _).trans hm.median
  have hx := abs_add_le (x-u 0) (u 0)
  rw [sub_add_cancel] at hx
  change _ ≤ exp (1+2*M) * exp (t+w)
  linarith [hm.median,mul_le_mul_of_nonneg_left he hm0]

theorem size_lower (g : ℝ) (hM : 0 < M) :
    ∃ C : ℝ, ∀ u ∈ O, BoxBound M u → ∀ x : ℝ,
      u 2 * ((Z g x u)^2/2) ≤ R x + C := by
  let d := min (-(B g (-1))) (B g 1)
  have hd : 0 < d := lt_min (neg_pos.mpr (Gandh.regular g).left) (Gandh.regular g).right
  have hb : StrictMono (B g) := by
    apply strictMono_of_deriv_pos
    intro z
    have he : HasDerivAt (B g) (exp (g*z)) z := Gandh.deriv_B g z
    rw [he.deriv]
    exact exp_pos _
  refine ⟨max M (log (1+M) + M - log d),fun u hu hm x ↦ ?_⟩
  let z := Z g x u
  have ht := hu.2
  by_cases hz : |z| ≤ 1
  · have hsq := pow_le_pow_left₀ (abs_nonneg z) hz 2
    rw [sq_abs] at hsq
    have hR : 0 ≤ R x := log_nonneg (le_add_of_nonneg_right (abs_nonneg _))
    change u 2 * (z^2/2) ≤ _
    linarith [le_max_left M (log (1+M)+M-log d),hm.tail,mul_le_mul_of_nonneg_left hsq ht.le]
  have hdz : d ≤ |B g z| := by
    rcases lt_or_ge z (-1) with h|h
    · exact (min_le_left _ _).trans ((neg_le_neg (hb.monotone h.le)).trans (neg_le_abs _))
    have h1 : 1 ≤ z := le_of_not_ge (fun ha ↦ hz (abs_le.mpr ⟨h,ha⟩))
    exact (min_le_right _ _).trans ((hb.monotone h1).trans (le_abs_self _))
  have hq : u 0 + u 1 * exp (u 2 * (z^2/2)) * B g z = x := at_Z hu g x
  have hl : u 1 * exp (u 2 * (z^2/2)) * d ≤ (1+M)*(1+|x|) := by
    have hx := abs_sub x (u 0)
    have he : |x-u 0| = u 1 * exp (u 2 * (z^2/2)) * |B g z| := by
      rw [← hq,add_sub_cancel_left,abs_mul,abs_of_pos (mul_pos hu.1 (exp_pos _))]
    rw [he] at hx
    linarith [mul_nonneg hM.le (abs_nonneg x),hm.median,
      mul_le_mul_of_nonneg_left hdz (mul_pos hu.1 (exp_pos (u 2 * (z^2/2)))).le]
  have h := log_le_log (mul_pos (mul_pos hu.1 (exp_pos _)) hd) hl
  rw [log_mul (mul_pos hu.1 (exp_pos _)).ne' hd.ne',
    log_mul hu.1.ne' (exp_pos _).ne',log_exp,log_mul (by positivity) (by positivity)] at h
  change u 2 * (z^2/2) ≤ log (1+|x|) + _
  linarith [le_max_right M (log (1+M)+M-log d),hm.logScale,neg_le_abs (log (u 1))]

theorem log_pdf_upper (hu : u ∈ O) (hm : BoxBound M u) (g x : ℝ) :
    ell g x u ≤ -(Z g x u)^2/2 - u 2 * ((Z g x u)^2/2) + M + |g| * |Z g x u| := by
  have hlo : exp (g * Z g x u) ≤ J g (u 2) (Z g x u) :=
    le_add_of_nonneg_right (mul_nonneg hu.2.le ((Gandh.regular g).monoP _))
  have h := log_le_log (exp_pos _) hlo
  rw [log_exp] at h
  have h' := neg_le_abs (g*Z g x u)
  rw [abs_mul] at h'
  rw [ell_eq hu]
  linarith [hm.logScale,neg_le_abs (log (u 1))]

end
end Asymptotics.GandhTail
end
