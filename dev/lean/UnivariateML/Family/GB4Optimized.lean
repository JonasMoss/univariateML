module

public import UnivariateML.Family.GB4Criterion
public import UnivariateML.Family.GB4FaceHeights

set_option linter.style.header false

/-! Separately optimized heights in the joint GB2 face comparison. -/

@[expose] public section

open Real Set

namespace UnivariateML.GB4Optimized

open GB4Failure GB4Criterion GB4FaceHeights GB4Gamma

noncomputable section

/-- `reflected = true` uses the inverse transformed-gamma orientation. -/
def gammaFace (reflected : Bool) (m a p : ℝ) : Face :=
  if reflected then .inverseGamma m a p else .gamma m a p

private theorem gamma_supported {n : ℕ} (y : Fin n → ℝ) (reflected : Bool)
    (m : ℝ) {a p : ℝ} (ha : 0 < a) (hp : 0 < p) :
    (gammaFace reflected m a p).supported y := by
  have hI : 0 < gammaIntegral a p :=
    mul_pos (div_pos (exp_pos _) ha) (Gamma_pos_of_pos hp)
  cases reflected
  · exact ⟨⟨ha, hp⟩, fun _ ↦ div_pos (exp_pos _) hI⟩
  · exact ⟨⟨ha, hp⟩, fun _ ↦ div_pos (exp_pos _) hI⟩

/-- The gamma face height uses the log transformed-gamma density with
mode `m` and shape `p`, in either orientation. -/
theorem gamma_height_formula {n : ℕ} (y : Fin n → ℝ) (reflected : Bool)
    (m : ℝ) {a p : ℝ} (ha : 0 < a) (hp : 0 < p) :
    (gammaFace reflected m a p).height y =
      (∑ i, let d := if reflected then m - y i else y i - m
            log a + p * log p - log (Real.Gamma p) + p * a * d - p * exp (a * d)) / n := by
  have hG := Gamma_pos_of_pos hp
  have hI : 0 < gammaIntegral a p :=
    mul_pos (div_pos (exp_pos _) ha) hG
  have hlog (d : ℝ) :
      log (exp (-gammaLoss a p d) / gammaIntegral a p) =
        log a + p * log p - log (Real.Gamma p) + p * a * d - p * exp (a * d) := by
    rw [log_div (exp_pos _).ne' hI.ne', log_exp, gammaIntegral,
      log_mul (div_pos (exp_pos _) ha).ne' hG.ne', log_div (exp_pos _).ne' ha.ne',
      log_exp, gammaLoss]
    ring
  unfold Face.height
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  cases reflected
  · exact hlog (y i - m)
  · change log (exp (-gammaLoss a p (-(y i - m))) / gammaIntegral a p) = _
    rw [neg_sub]
    exact hlog (m - y i)

def gammaHeights {n : ℕ} (y : Fin n → ℝ) (reflected : Bool) : Set ℝ :=
  {h | ∃ m a p : ℝ, 0 < a ∧ 0 < p ∧ (gammaFace reflected m a p).height y = h}

/-- The greatest boundary height is the maximum of the fitted normal
height, both optimized log transformed-gamma heights, and the fitted
exponential height from a sample knot. -/
theorem greatest_height_formula {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {B : ℝ} (hB : GreatestFaceHeight y B) :
    let μ := Normal.mean y
    let N := (Face.normal μ (Normal.sd y μ ^ 2)⁻¹).height y
    ∃ i, B = max N (max (sSup (gammaHeights y false))
      (max (sSup (gammaHeights y true)) (-1 - 2 * log (exponentialCost y (y i))))) := by
  intro μ N
  obtain ⟨i, u, w, hE, hEval, hEmax⟩ := exponential_face_optimum hn y hne
  let E := -1 - 2 * log (exponentialCost y (y i))
  obtain ⟨hN, hNmax⟩ := normal_face_optimum hn y hne
  have hbdd (b : Bool) : BddAbove (gammaHeights y b) := by
    refine ⟨B, ?_⟩
    rintro _ ⟨m, a, p, ha, hp, rfl⟩
    exact hB.2 _ (gamma_supported y b m ha hp)
  have hgamma (b : Bool) : sSup (gammaHeights y b) ≤ B := by
    have hnonempty : (gammaHeights y b).Nonempty :=
      ⟨(gammaFace b 0 1 1).height y, 0, 1, 1, zero_lt_one, zero_lt_one, rfl⟩
    apply csSup_le hnonempty
    rintro _ ⟨m, a, p, ha, hp, rfl⟩
    exact hB.2 _ (gamma_supported y b m ha hp)
  have hEbound : E ≤ B := by
    change -1 - 2 * log (exponentialCost y (y i)) ≤ B
    rw [← hEval]
    exact hB.2 _ hE
  have hupper : max N (max (sSup (gammaHeights y false))
      (max (sSup (gammaHeights y true)) E)) ≤ B :=
    max_le (hB.2 _ hN) (max_le (hgamma false) (max_le (hgamma true) hEbound))
  obtain ⟨f, hf, rfl⟩ := hB.1
  refine ⟨i, le_antisymm ?_ hupper⟩
  cases f with
  | normal m C =>
    exact (hNmax m C hf.1).trans (le_max_left _ _)
  | gamma m a p =>
    exact (le_csSup (hbdd false) ⟨m, a, p, hf.1.1, hf.1.2, rfl⟩).trans
      ((le_max_left _ _).trans (le_max_right _ _))
  | inverseGamma m a p =>
    exact (le_csSup (hbdd true) ⟨m, a, p, hf.1.1, hf.1.2, rfl⟩).trans
      ((le_max_left _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))
  | exponential m u w =>
    exact (hEmax m u w hf).trans
      ((le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))

end
end UnivariateML.GB4Optimized
end
