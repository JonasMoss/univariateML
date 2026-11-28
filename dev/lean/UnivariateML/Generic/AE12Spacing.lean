module

public import Mathlib.Analysis.Calculus.Deriv.MeanValue
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic

set_option linter.style.header false

/-! # The spacing equation for three balanced skew Student levels

This is an algebraic ingredient of the three-level comparison. The
likelihood stationarity and the exclusion of a join contact are separate.
-/

@[expose] public section

open Set

namespace UnivariateML.AE12Spacing

private def denominator (k u : ℝ) : ℝ := 4*u^2 + (3+2*k)*u + k

/-- For a join strictly between the first two levels, the normalized
spacing equation determines at most one normalized displacement. Here
`k` is one minus the fraction of the right-side score at the middle
level. -/
theorem spacing_strictMono {k : ℝ} (hk : 0 < k) :
    StrictMonoOn (fun u : ℝ ↦ u+(2*u+1)*(u+k)^2/(4*u^2+(3+2*k)*u+k)) (Ioi 0) := by
  let N (u : ℝ) := (2*u+1)*(u+k)^2
  have hD (u : ℝ) (hu : 0 < u) : 0 < denominator k u := by
    unfold denominator
    positivity
  have hd (u : ℝ) (hu : 0 < u) :
      HasDerivAt (fun z : ℝ ↦ z+N z/denominator k z)
        (1+(u+k)*(8*u^3+12*u^2+3*u-k)/(denominator k u)^2) u := by
    have h1 := hasDerivAt_id u
    have hN := (((h1.const_mul 2).add_const 1).mul ((h1.add_const k).pow 2))
    have hA := (((h1.pow 2).const_mul 4).add (h1.const_mul (3+2*k))).add_const k
    convert h1.add (hN.div hA (hD u hu).ne') using 1
    · rfl
    · dsimp [denominator]
      ring
  change StrictMonoOn (fun u ↦ u+N u/denominator k u) (Ioi 0)
  apply strictMonoOn_of_deriv_pos (convex_Ioi (0 : ℝ))
  · intro u hu
    exact (hd u hu).continuousAt.continuousWithinAt
  · intro u hu
    rw [interior_Ioi] at hu
    rw [(hd u hu).deriv]
    have hu' : 0 < u := hu
    have hB : 0 < u+k := add_pos hu' hk
    have hAB : u+k < denominator k u := by
      unfold denominator
      nlinarith [mul_pos hk hu', sq_pos_of_pos hu']
    have hK : k ≤ u+k := le_add_of_nonneg_left hu'.le
    have hC : -k ≤ 8*u^3+12*u^2+3*u-k := by
      nlinarith [pow_nonneg hu'.le 3, sq_nonneg u]
    have hlow := mul_le_mul_of_nonneg_left hC hB.le
    have hsq : (u+k)*k < (denominator k u)^2 := by
      calc
        _ ≤ (u+k)*(u+k) := mul_le_mul_of_nonneg_left hK hB.le
        _ < _ := by
          have hprod := mul_pos (sub_pos.mpr hAB) (add_pos (hD u hu') hB)
          nlinarith only [hprod]
    have hpos : 0 < (denominator k u)^2 := sq_pos_of_pos (hD u hu')
    have hl : -1 < (u+k)*(8*u^3+12*u^2+3*u-k)/(denominator k u)^2 := by
      apply (lt_div_iff₀ hpos).mpr
      linarith
    linarith


/-- The common score equations for a split of one level on the left
and two on the right reduce to the normalized spacing formula. The two
right levels have gap one. The left level is distance `d` from the join,
and the middle level is distance `u` from it. `A` and `B` are the squared
normalized widths. The right level scores have fractions `1-k` and
`k` of the left score magnitude. -/
theorem stationary_spacing {d u k A B P : ℝ} (hd : 0 < d) (hu : 0 < u)
    (hk : 0 < k) (hk' : k < 1)
    (hleft : A+d^2 = P*d)
    (hmiddle : (1-k)*(B+u^2) = P*u)
    (hright : k*(B+(u+1)^2) = P*(u+1))
    (hwidth : A*(u+k)^2 = B*d^2) :
    d+u = u+(2*u+1)*(u+k)^2/(4*u^2+(3+2*k)*u+k) := by
  let D := (1-k)+(1-2*k)*u
  have hP : D*P = (2*u+1)*k*(1-k) := by
    dsimp [D]
    linear_combination k*hmiddle-(1-k)*hright
  have hB : D*B = u*(u+1)*(k+(2*k-1)*u) := by
    dsimp [D]
    linear_combination (u+1)*hmiddle-u*hright
  have hL : P*(u+k)^2 = d*((u+k)^2+B) := by
    apply mul_left_cancel₀ hd.ne'
    linear_combination -(u+k)^2*hleft+hwidth
  have hden : D*(u+k)^2+u*(u+1)*(k+(2*k-1)*u) =
      k*(1-k)*(4*u^2+(3+2*k)*u+k) := by
    dsimp [D]
    ring
  have he : (2*u+1)*(u+k)^2 = d*(4*u^2+(3+2*k)*u+k) := by
    apply mul_left_cancel₀ (mul_pos hk (sub_pos.mpr hk')).ne'
    linear_combination -(u+k)^2*hP + D*hL + d*hB + d*hden
  have hp : 0 < 4*u^2+(3+2*k)*u+k := by positivity
  exact (add_comm d u).trans (congrArg (u+·) ((eq_div_iff hp.ne').mpr he.symm))



/-- If the join is at the middle of three balanced levels, the location
and width equations force equal standardized outer distances and fix
their square. Here `h` is the common outer score magnitude. -/
theorem contact_square {q a b l r h : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    (hl : 0 < l) (hr : 0 < r) (hh : 0 < h)
    (hleft : 3*a/(a+b) = h*l) (hright : 3*b/(a+b) = h*r)
    (hscoreL : h = (q+1)*l/(a^2+l^2))
    (hscoreR : h = (q+1)*r/(b^2+r^2)) :
    l/a = r/b ∧ (l/a)^2 = 3/(2*q-1) ∧ l = r := by
  have hab := add_pos ha hb
  have h1 := (div_eq_iff hab.ne').mp hleft
  have h2 := (div_eq_iff hab.ne').mp hright
  have hcross : l*b = r*a := by
    apply mul_left_cancel₀ (mul_pos hh hab).ne'
    linear_combination a*h2 - b*h1
  have hz := (div_eq_div_iff ha.ne' hb.ne').mpr hcross
  have h3 : 3 = h*(l+r) := by
    apply mul_right_cancel₀ hab.ne'
    linear_combination h1 + h2
  have hterm (z w : ℝ) (hw : 0 < w) (hs : h = (q+1)*z/(w^2+z^2)) :
      h*z = (q+1)*(z/w)^2/(1+(z/w)^2) := by
    rw [hs, div_pow]
    have hq₀ : 0 < w^2+z^2 := by positivity
    have hd : 0 < 1+z^2/w^2 := by positivity
    field_simp <;> ring
  have hmag := (hterm l a ha hscoreL).trans ((by rw [hz] :
    (q+1)*(l/a)^2/(1+(l/a)^2) = (q+1)*(r/b)^2/(1+(r/b)^2)).trans
      (hterm r b hb hscoreR).symm)
  have h4 := (eq_div_iff (by positivity : a^2+l^2 ≠ 0)).mp hscoreL
  have h5 : (2*q-1)*l^2 = 3*a^2 := by
    have hs : 2*(h*l) = 3 := by linarith
    linear_combination -2*l*h4 + (a^2+l^2)*hs
  refine ⟨hz,?_,mul_left_cancel₀ hh.ne' hmag⟩
  rw [div_pow]
  apply (div_eq_div_iff (pow_ne_zero 2 ha.ne') (show 2*q-1 ≠ 0 by linarith)).mpr
  linear_combination h5


/-- Once the normalized displacement is fixed, the same score equations
determine both widths and the shape coefficient. -/
theorem stationary_coefficients {d u k A B P A' B' P' : ℝ}
    (hu : 0 < u) (hk : 0 < k) (hk' : k < 1)
    (hleft : A+d^2 = P*d) (hleft' : A'+d^2 = P'*d)
    (hmiddle : (1-k)*(B+u^2) = P*u) (hmiddle' : (1-k)*(B'+u^2) = P'*u)
    (hright : k*(B+(u+1)^2) = P*(u+1))
    (hright' : k*(B'+(u+1)^2) = P'*(u+1)) :
    A = A' ∧ B = B' ∧ P = P' := by
  let D := (1-k)+(1-2*k)*u
  have h1 : D*P = (2*u+1)*k*(1-k) := by
    dsimp [D]
    linear_combination k*hmiddle-(1-k)*hright
  have h2 : D*P' = (2*u+1)*k*(1-k) := by
    dsimp [D]
    linear_combination k*hmiddle'-(1-k)*hright'
  have hD : D ≠ 0 := by
    intro h
    rw [h,zero_mul] at h1
    exact (mul_pos (mul_pos (by positivity) hk) (sub_pos.mpr hk')).ne' h1.symm
  have hP := mul_left_cancel₀ hD (h1.trans h2.symm)
  refine ⟨?_,?_,hP⟩
  · rw [hP] at hleft
    linarith
  · apply mul_left_cancel₀ (sub_pos.mpr hk').ne'
    rw [hP] at hmiddle
    linarith

private theorem log_trapezoid {z : ℝ} (hz : 0 < z) :
    Real.log (1+z) < z*(z+2)/(2*(z+1)) := by
  let g (x : ℝ) := x*(x+2)/(2*(x+1))-Real.log (1+x)
  have hd (x : ℝ) (hx : 0 ≤ x) :
      HasDerivAt g (x^2/(2*(x+1)^2)) x := by
    have hi := hasDerivAt_id x
    have h1 : 0 < x+1 := by linarith
    have h2 : 0 < 1+x := by linarith
    have h := ((hi.mul (hi.add_const 2)).div ((hi.add_const 1).const_mul 2)
      (mul_pos (by norm_num) h1).ne').sub ((hi.const_add 1).log h2.ne')
    convert h using 1
    · rfl
    · simp only [id_eq, Pi.mul_apply, mul_one, one_mul]
      field_simp <;> ring
  have hm : StrictMonoOn g (Ici 0) := by
    apply strictMonoOn_of_deriv_pos (convex_Ici (0 : ℝ))
    · intro x hx
      exact (hd x hx).continuousAt.continuousWithinAt
    · intro x hx
      rw [interior_Ici] at hx
      rw [(hd x (le_of_lt hx)).deriv]
      have hx' : 0 < x := hx
      positivity
  have h := hm (show (0:ℝ) ∈ Ici 0 from le_rfl) hz.le hz
  have h0 : g 0 = 0 := by norm_num [g]
  rw [h0] at h
  exact sub_pos.mp h

/-- At a balanced three-level join contact, the log-penalty term
in the shape score is strictly below the reciprocal-shape bound
for the log-normalizer derivative. -/
theorem contact_log_gap {q : ℝ} (hq : 2 < q) :
    (2:ℝ)/3 * Real.log (1+3/(2*q-1)) < 1/q := by
  have hq' : 0 < q := by linarith
  have hden : 0 < 2*q-1 := by linarith
  let z := 3/(2*q-1)
  have hz : 0 < z := div_pos (by norm_num) hden
  have h := mul_lt_mul_of_pos_left (log_trapezoid hz) (by norm_num : 0 < (2:ℝ)/3)
  apply h.trans
  rw [show (2:ℝ)/3 * (z*(z+2)/(2*(z+1))) = (4*q+1)/((2*q-1)*(2*q+2)) by
    dsimp [z]
    have he : 2*q+2 ≠ 0 := by linarith
    have he' : 3/(2*q-1)+1 ≠ 0 := (add_pos hz (by norm_num)).ne'
    field_simp
    ring]
  apply (div_lt_div_iff₀ (mul_pos hden (by linarith)) hq').mpr
  nlinarith

end UnivariateML.AE12Spacing

end
