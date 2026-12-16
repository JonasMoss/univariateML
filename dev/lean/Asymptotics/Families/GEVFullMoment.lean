module

public import Asymptotics.Families.GEVFullInfo
public import Asymptotics.Families.GEVFullDefs
import all Asymptotics.Endpoint.GEVScore
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Power mean expansion at the true GEV endpoint

The first empirical moment gives the scale intercept exactly. Its
exponent derivative converges uniformly near one to the mixed moment
that enters the efficient exponent score.

## Deviations

The endpoint stays fixed in this expansion. The exponent approaches
one from above.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a : ℝ}

theorem base_moment (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) (n : ℕ)
    (hn : 0 < n) (w : Ω) :
    sqrt n * (moment (fun i : Fin n ↦ s.obs i w) a 0 1 - 1) = base s n w / a := by
  have hN : 0 < sqrt (n : ℝ) := by positivity
  rw [base_eq ha]
  simp only [moment, normalizedScore, PiLp.smul_apply, smul_eq_mul, WithLp.ofLp_sum,
    Finset.sum_apply, ← Fin.sum_univ_eq_sum_range, add_zero, rpow_one]
  have he (d : ℝ) : nuisanceScore a 1 d 0 = 1/a * (d/a - 1) := by simp [nuisanceScore]
  simp only [he, ← Finset.mul_sum, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
  field_simp
  rw [sq_sqrt (by positivity : (0 : ℝ) ≤ n)]

private theorem moment_bound {d b : ℝ} (ha : 0 < a) (hd : 0 < d) (hb : 1 ≤ b) (hb' : b ≤ 2) :
    |(d/a)^b * log (d/a)| ≤ 8 + 2 * (d/a)^4 := by
  let x := d/a
  have hx : 0 < x := div_pos hd ha
  change |x^b * log x| ≤ 8 + 2 * x^4
  rw [abs_mul, abs_of_pos (rpow_pos_of_pos hx b)]
  rcases le_total x 1 with h | h
  · have hl := log_le_sub_one_of_pos (inv_pos.mpr hx)
    rw [log_inv] at hl
    have hp := rpow_le_rpow_of_exponent_ge hx h hb
    rw [rpow_one] at hp
    have hu : |log x| ≤ x⁻¹ := by rw [abs_of_nonpos (log_nonpos hx.le h)]; linarith
    have H := mul_le_mul hp hu (abs_nonneg _) hx.le
    rw [mul_inv_cancel₀ hx.ne'] at H
    linarith [pow_nonneg hx.le 4]
  have hl : |log x| ≤ x^2 := by
    rw [abs_of_nonneg (log_nonneg h)]
    nlinarith [log_le_sub_one_of_pos hx]
  have hp := rpow_le_rpow_of_exponent_le h hb'
  rw [rpow_two] at hp
  nlinarith only [mul_le_mul hp hl (abs_nonneg _) (sq_nonneg x), pow_nonneg hx.le 4]

theorem uniform_moment [IsProbabilityMeasure P] (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) :
    ∀ δ > (0 : ℝ), ∃ η > (0 : ℝ), ∀ᶠ nw in highProbability P,
      let D := fun i : Fin nw.1 ↦ s.obs i nw.2
      ∀ b : ℝ, 1 ≤ b → b < 1 + η → ∃ v : ℝ, |v - cross a| ≤ δ ∧
        moment D a 0 b = moment D a 0 1 + (b-1)*v := by
  intro δ hδ
  let H := fun d b : ℝ ↦ (d/a)^b * log (d/a)
  have hc (d : ℝ) (hd : 0 < d) : Continuous (fun b : Icc (1 : ℝ) 2 ↦ H d b) := by
    unfold H
    fun_prop (disch := positivity)
  obtain ⟨η,hη,hu⟩ := UnitScale.uniform_curvature_of ha s (J := cross a) (H := H)
    hc (fun b ↦ by unfold H; fun_prop) (moment_bound ha) (by simp [H,cross]) hδ
  have hs : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (p := fun x ↦ 0 < x) (by fun_prop)).mpr (edgeLaw ha one_pos).distance_pos
  refine ⟨η,hη,?_⟩
  filter_upwards [hu, highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_of_ae (P := P) (Q := fun nw ↦ ∀ i, 0 < s.obs i nw.2)
      (Eventually.of_forall fun _ ↦ hs)] with nw h hn hd
  intro D b hb hb'
  rcases hb.eq_or_lt with rfl | hb
  · exact ⟨cross a, by simpa using hδ.le, by simp⟩
  let V := fun x : ℝ ↦ (∑ i, H (D i) x) / nw.1
  have hder (x : ℝ) : HasDerivAt (moment D a 0) (V x) x := by
    have hi (i : Fin nw.1) : HasDerivAt (fun y : ℝ ↦ (D i/a)^y) (H (D i) x) x := by
      simpa only [H, one_mul, mul_one, mul_comm, D] using
        (hasDerivAt_id' x).const_rpow (div_pos (hd i) ha)
    unfold moment
    simpa only [add_zero, V] using
      (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ hi i)).div_const (nw.1 : ℝ)
  obtain ⟨x,hx,he⟩ := exists_hasDerivAt_eq_slope (f := moment D a 0) (f' := V) hb
    (fun x _ ↦ (hder x).continuousAt.continuousWithinAt) (fun x _ ↦ hder x)
  refine ⟨V x, ?_, ?_⟩
  · have hn' : 0 < (nw.1 : ℝ) := by positivity
    apply le_of_mul_le_mul_left _ hn'
    rw [← abs_of_pos hn', ← abs_mul, abs_of_pos hn', mul_sub]
    unfold V
    rw [mul_div_cancel₀ _ hn'.ne']
    exact h x hx.1.le (hx.2.trans hb')
  linarith only [(eq_div_iff (sub_pos.mpr hb).ne').mp he]

end Asymptotics.Endpoint.GEV.UnitFull

end
