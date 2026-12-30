module

public import Asymptotics.Families.GQuantilePointwise
import all Asymptotics.Families.GandhConsistency

/-!
# When ties destroy a g-and-h likelihood maximum

For a datum of multiplicity m, shrink the scale proportionally to
`exp (-h t²/2)`. All normal coordinates then lie in [-t,t] for a suitable
fixed multiplier. The m observations at the chosen median gain h t²/2
each and the others lose at most t²/2 plus a linear error. Combined with
the compactness theorem this decides both strict sides of the threshold.

## Deviations

This concerns fixed g and h > 0. The equality case m h = n - m is left open.
-/

@[expose] public section

open Set Real UnivariateML UnivariateML.GQuantile
open Asymptotics.GQuantileAttainment Asymptotics.GQuantilePointwise
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald

namespace Asymptotics.GandhTies

noncomputable section

variable {n : ℕ} {h : ℝ}

private theorem window (x : Fin n → ℝ) (j : Fin n) (g : ℝ) (hh : 0 < h) :
    ∃ C > 0, ∀ t : ℝ, 1 ≤ t → ∀ i, ∃ z, |z| ≤ t ∧
      forward (Gandh.shape g) (x j) (C * exp (-(h*(t^2/2)))) h z = x i := by
  let B := Gandh.base g
  let d := min (-(B (-1))) (B 1)
  have hd : 0 < d := lt_min (neg_pos.mpr (Gandh.regular g).left) (Gandh.regular g).right
  have hb : StrictMono B := by
    apply strictMono_of_deriv_pos
    intro z
    have he : HasDerivAt B (exp (g*z)) z := Gandh.deriv_B g z
    rw [he.deriv]
    exact exp_pos _
  obtain ⟨l,_,hl⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |x i - x j|)
    ⟨j,Finset.mem_univ _⟩
  let C := (1 + |x l - x j|) / d
  have hc : 0 < C := by unfold C; positivity
  refine ⟨C,hc,fun t ht i ↦ ?_⟩
  let σ := C * exp (-(h*(t^2/2)))
  have hs : 0 < σ := by unfold σ; positivity
  let F := forward (Gandh.shape g) (x j) σ h
  have hi : StrictMono F := Gandh.increasing g _ hs hh.le
  have h1 : F (-t) = x j + C * B (-t) := by
    dsimp only [F,σ,forward,Gandh.shape,B]
    rw [neg_sq,mul_assoc C,← exp_add,neg_add_cancel,exp_zero,mul_one]
  have h2 : F t = x j + C * B t := by
    dsimp only [F,σ,forward,Gandh.shape,B]
    rw [mul_assoc C,← exp_add,neg_add_cancel,exp_zero,mul_one]
  have he : |x i - x j| ≤ C * d := by
    rw [show C * d = 1 + |x l - x j| from div_mul_cancel₀ _ hd.ne']
    linarith [hl i (Finset.mem_univ _)]
  obtain ⟨z,hz⟩ := (GandhConsistency.transport g hh).surj
    (p := !₂[x j,σ]) hs (x i)
  change F z = x i at hz
  refine ⟨z,abs_le.mpr ⟨hi.le_iff_le.mp ?_,hi.le_iff_le.mp ?_⟩,hz⟩
  · rw [hz,h1]
    have ha : B (-t) ≤ -d := (hb.monotone (neg_le_neg ht)).trans
      (le_neg.mpr (min_le_left _ _))
    linarith [mul_le_mul_of_nonneg_left ha hc.le,(abs_le.mp he).1]
  · rw [hz,h2]
    have ha : d ≤ B t := (min_le_right _ _).trans (hb.monotone ht)
    linarith [mul_le_mul_of_nonneg_left ha hc.le,(abs_le.mp he).2]

private theorem loss (g : ℝ) (hh : 0 < h) {C t z : ℝ} (hc : 0 < C) (ht : 1 ≤ t)
    (hz : |z| ≤ t) :
    -(t^2/2) - (|log C| + log (1+h) + (2+|g|)) * t ≤
      score (Gandh.shape g) (C * exp (-(h*(t^2/2)))) h z := by
  let σ := C * exp (-(h*(t^2/2)))
  have hs : 0 < σ := by unfold σ; positivity
  have hj : jac (Gandh.shape g) σ h z = σ * jac (Gandh.shape g) 1 h z := by
    unfold jac
    ring
  change _ ≤ score _ σ _ _
  rw [score,hj,log_mul hs.ne' ((Gandh.regular g).positive zero_lt_one hh.le z).ne']
  have he : log σ = log C + -(h * (t^2 / 2)) := by
    unfold σ
    rw [log_mul hc.ne' (exp_pos _).ne',log_exp]
  have hz2 : z^2 ≤ t^2 := by nlinarith [sq_abs z,abs_nonneg z]
  have hl := log_nonneg (by linarith : 1 ≤ 1+h)
  linarith [GandhConsistency.high g z hh, mul_le_mul_of_nonneg_left hz2 hh.le,
    mul_le_mul_of_nonneg_left hz (show 0 ≤ 2+|g| by positivity),
    le_mul_of_one_le_right (add_nonneg (abs_nonneg (log C)) hl) ht, le_abs_self (log C)]

/-- Even holding the median at a sufficiently frequent data point leaves
the likelihood unbounded, with both shapes fixed. -/
theorem unbounded_at (x : Fin n → ℝ) (j : Fin n) (g : ℝ) (hh : 0 < h)
    (hm : n - mult x j < mult x j * h) :
    ¬ BddAbove (values Gandh.shape x fun μ _ a b ↦ a = g ∧ b = h ∧ μ = x j) := by
  obtain ⟨C,hc,hw⟩ := window x j g hh
  let K := |log C| + log (1+h) + (2+|g|)
  let A := ((h+1)*mult x j - n) / 2
  have ha : 0 < A := by unfold A; linarith
  rintro ⟨U,hU⟩
  obtain ⟨t,ht⟩ := exists_gt (max 1 ((|U| + n*K) / A))
  obtain ⟨ht1,ht2⟩ := max_lt_iff.mp ht
  have ht0 : 0 < t := by linarith
  have hl := mul_lt_mul_of_pos_right ((div_lt_iff₀ ha).mp ht2) ht0
  let σ := C * exp (-(h*(t^2/2)))
  have hs : 0 < σ := by unfold σ; positivity
  choose z hz hwz using hw t ht1.le
  let v := fun i ↦ score (Gandh.shape g) σ h (z i)
  have hval : ∑ i, v i ≤ U := hU
    ⟨x j,σ,g,h,z,⟨rfl,rfl,rfl⟩,hs,hh.le,hwz,
      fun i ↦ (Gandh.regular g).positive hs hh.le _,rfl⟩
  have hi (i : Fin n) : ((if x i = x j then (1:ℝ) else 0) * (h+1) - 1) * (t^2/2) -
      K * t ≤ v i := by
    by_cases he : x i = x j
    · have hz0 : z i = 0 := by
        apply (Gandh.increasing g (x j) hs hh.le).injective
        rw [show forward _ _ σ _ _ = x i from hwz i,he]
        simp [forward,(Gandh.regular g).center]
      rw [ite_eq_left he]
      unfold v
      rw [hz0,score,jac,(Gandh.regular g).zero,(Gandh.regular g).center,
        (Gandh.regular g).slope]
      simp only [zero_pow (by decide : 2 ≠ 0), neg_zero, zero_div, mul_zero,exp_zero,
        mul_one,add_zero,zero_sub]
      unfold σ K
      rw [log_mul hc.ne' (exp_pos _).ne',log_exp]
      have hlog := log_nonneg (by linarith : 1 ≤ 1+h)
      linarith [le_mul_of_one_le_right (abs_nonneg (log C)) ht1.le, le_abs_self (log C),
        mul_nonneg hlog ht0.le,mul_nonneg (abs_nonneg g) ht0.le]
    · rw [ite_eq_right he,zero_mul,zero_sub,neg_mul,one_mul]
      exact loss g hh hc ht1.le (hz i)
  have hsum := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hi i
  rw [Finset.sum_sub_distrib,← Finset.sum_mul,Finset.sum_sub_distrib,← Finset.sum_mul,
    Finset.sum_const,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    nsmul_eq_mul] at hsum
  unfold A mult at hl
  linarith [le_abs_self U, le_mul_of_one_le_right (abs_nonneg U) ht1.le]

theorem unbounded (x : Fin n → ℝ) (j : Fin n) (g : ℝ) (hh : 0 < h)
    (hm : n - mult x j < mult x j * h) :
    ¬ BddAbove (values Gandh.shape x fun _ _ a b ↦ a = g ∧ b = h) :=
  fun hb ↦ unbounded_at x j g hh hm
    (hb.mono (values_mono Gandh.shape x (fun _ _ _ _ hp ↦ ⟨hp.1,hp.2.1⟩)))

/-- Sharp existence criterion away from equality. The domain is the original
feasible graph with all normal coordinates explicitly finite. -/
theorem attained_iff (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) (hh : 0 < h)
    (hnc : ∀ j, mult x j * h ≠ n - mult x j) :
    (∃ v, IsGreatest (values Gandh.shape x fun _ _ a b ↦ a = g ∧ b = h) v) ↔
      ∀ j, mult x j * h < n - mult x j := by
  constructor
  · rintro ⟨v,hv⟩ j
    exact lt_of_le_of_ne (le_of_not_gt (fun hb ↦ unbounded x j g hh hb ⟨v,hv.2⟩)) (hnc j)
  · intro hm
    rw [graph_values Gandh.shape g h (GandhConsistency.transport g hh) x]
    obtain ⟨p,hp,hmax⟩ := gandh_attained hn x g hh hm
    refine ⟨_,⟨p,hp,rfl⟩,?_⟩
    rintro _ ⟨q,hq,rfl⟩
    exact hmax hq

end
end Asymptotics.GandhTies
end
