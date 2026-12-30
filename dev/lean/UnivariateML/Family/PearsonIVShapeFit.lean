module

public import UnivariateML.Family.PearsonIVShape
import Mathlib.Analysis.SpecialFunctions.Trigonometric.ArctanDeriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Existence and nonexistence for held location and scale in Pearson IV

On constant data, adding the tilt with its unique mode at the observation
strictly improves the objective. On nonconstant data the compactness
criterion applies directly.

## Deviations

These are existence tests on the natural parameter domain. They do not
require uniqueness of the maximizer or a certified numerical search.
-/

@[expose] public section

open Real Set MeasureTheory Filter Topology

namespace UnivariateML.PearsonIV.Shape

noncomputable section

variable {n : ℕ} {μ σ : ℝ}
local notation "Q" => ℝ × ℝ

private theorem mode (a z : ℝ) (hz : z ≠ a) : tilt 1 (-2*a) z < tilt 1 (-2*a) a := by
  have hd (y : ℝ) : deriv (tilt 1 (-2*a)) y = 2 * (a-y) / (1+y^2) := by
    have h := (((((hasDerivAt_id' y).pow 2).const_add 1).log
      (by dsimp; positivity)).neg.mul_const 1).sub ((hasDerivAt_arctan y).mul_const (-2*a))
    exact h.deriv.trans (by dsimp; ring)
  have hc : Continuous (tilt 1 (-2*a)) := by
    unfold tilt
    fun_prop (disch := intro y; positivity)
  rcases lt_or_gt_of_ne hz with h | h
  · have hmono : StrictMonoOn (tilt 1 (-2*a)) (Iic a) := by
      apply strictMonoOn_of_deriv_pos (convex_Iic a) hc.continuousOn
      rw [interior_Iic]
      intro y hy
      rw [hd]
      exact div_pos (mul_pos (by norm_num) (sub_pos.mpr hy)) (by positivity)
    exact hmono h.le le_rfl h
  · have hanti : StrictAntiOn (tilt 1 (-2*a)) (Ici a) := by
      apply strictAntiOn_of_deriv_neg (convex_Ici a) hc.continuousOn
      rw [interior_Ici]
      intro y hy
      rw [hd]
      exact div_neg_of_neg_of_pos (mul_neg_of_pos_of_neg (by norm_num) (sub_neg.mpr hy))
        (by positivity)
    exact hanti le_rfl h.le h

private theorem integral_term (x : Fin n → ℝ) {p : Q} (hp : 1 / 2 < p.1) :
    Integrable (fun z ↦ exp (gap x p z)) := by
  have he : (fun z ↦ exp (gap x p z)) =
      (fun z ↦ kernel p.1 p.2 z * exp (-average x p)) := by
    ext z
    rw [gap, sub_eq_add_neg, exp_add, kernel]
  rw [he]
  exact (kernel_integrable hp _).mul_const _

theorem improves (hn : 0 < n) (x : Fin n → ℝ) {a : ℝ} (hx : ∀ j, x j = a)
    {p : Q} (hp : 1 / 2 < p.1) :
    objective x (p.1 + 1,p.2 - 2*a) < objective x p := by
  let q := (p.1 + 1,p.2 - 2*a)
  have hq : 1 / 2 < q.1 := by dsimp [q]; linarith
  have hg (z : ℝ) :
      gap x q z = gap x p z + (tilt 1 (-2*a) z - tilt 1 (-2*a) a) := by
    have ha : ∀ r : Q, average x r = tilt r.1 r.2 a := by
      intro r
      simp only [average,hx,Finset.sum_const, Finset.card_univ, Fintype.card_fin,
        nsmul_eq_mul, mul_div_cancel_left₀ _ (by positivity : (n:ℝ) ≠ 0)]
    rw [gap, gap, ha, ha]
    unfold q tilt
    dsimp
    ring
  let F := fun z ↦ exp (gap x p z) - exp (gap x q z)
  have hcont : Continuous F := by unfold F gap tilt; fun_prop (disch := intro z; positivity)
  have hpos (z : ℝ) (hz : z ≠ a) : 0 < F z := by
    apply sub_pos.mpr
    rw [exp_lt_exp, hg]
    linarith [mode a z hz]
  have hnn : 0 ≤ F := by
    intro z
    by_cases he : z = a
    · subst z
      simp [F, hg]
    · exact (hpos z he).le
  have hi := integral_term x hp
  have hj := integral_term x hq
  have hh := integral_pos_of_integrable_nonneg_ne_zero hcont (hi.sub hj) hnn
    (hpos (a+1) (by linarith)).ne'
  unfold F at hh
  rw [integral_sub hi hj] at hh
  change objective x q < objective x p
  unfold objective term
  rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun _ ↦ (exp_pos _).le),
    ← ofReal_integral_eq_lintegral_ofReal hj (ae_of_all _ fun _ ↦ (exp_pos _).le)]
  exact (ENNReal.ofReal_lt_ofReal_iff
    ((integral_nonneg fun _ ↦ (exp_pos _).le).trans_lt (sub_pos.mp hh))).mpr (sub_pos.mp hh)

theorem both_iff (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) (hs : 0 < σ) :
    (∃ p, Fit x μ σ univ p) ↔ ∃ i j, x i ≠ x j := by
  constructor
  · rintro ⟨p,_,hp,hmax⟩
    by_contra! he
    let i : Fin n := ⟨0,hn⟩
    let a := (x i - μ) / σ
    have hx (j) : standardized x μ σ j = a := by rw [standardized,he j i]
    let q := (p.1 + 1,p.2 - 2*a)
    have hq : 1 / 2 < q.1 := by dsimp [q]; linarith
    exact (improves hn _ hx hp).not_ge ((ordered hn x μ σ hp hq).mpr (hmax q (mem_univ _) hq))
  · rintro ⟨i,j,hij⟩
    apply exists_fit hn x μ σ isClosed_univ _ (q := (1,0)) (mem_univ _) (by norm_num)
    refine Or.inl ⟨i,j,fun he ↦ hij ?_⟩
    exact sub_left_inj.mp ((div_left_inj₀ hs.ne').mp he)

theorem power_iff (hn : 0 < n) (x : Fin n → ℝ) (μ ν : ℝ) (hs : 0 < σ) :
    (∃ p, Fit x μ σ {q | q.2 = ν} p) ↔ ∃ i, x i ≠ μ := by
  constructor
  · rintro ⟨p,hν,hp,hmax⟩
    by_contra! he
    have hx (j) : standardized x μ σ j = 0 := by simp [standardized, he]
    let q := (p.1 + 1,p.2 - 2*0)
    have hq : 1 / 2 < q.1 := by dsimp [q]; linarith
    have hv : q.2 = ν := by simpa [q] using (show p.2 = ν from hν)
    exact (improves hn _ hx hp).not_ge ((ordered hn x μ σ hp hq).mpr (hmax q hv hq))
  · rintro ⟨i,hi⟩
    apply exists_fit hn x μ σ (isClosed_eq continuous_snd continuous_const) _
      (q := (1,ν)) rfl (by norm_num)
    exact Or.inr (Or.inr ⟨⟨ν,fun _ h ↦ h⟩,i,
      div_ne_zero (sub_ne_zero.mpr hi) hs.ne'⟩)

theorem skew_exists (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) (_hs : 0 < σ)
    {m : ℝ} (hm : 1 / 2 < m) : ∃ p, Fit x μ σ {q | q.1 = m} p := by
  exact exists_fit hn x μ σ (isClosed_eq continuous_fst continuous_const)
    (Or.inr (Or.inl ⟨m,fun _ h ↦ h⟩)) (q := (m,0)) rfl hm

end
end UnivariateML.PearsonIV.Shape
end
