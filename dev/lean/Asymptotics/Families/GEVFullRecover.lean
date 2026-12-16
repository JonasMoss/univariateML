module

public import Asymptotics.Families.GEVFullDefs
public import Asymptotics.Families.GEVFullInfo
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Recovering the GEV distance scale after profiling

The fitted power mean is close to the reference distance scale a.
The mean value theorem in the exponent controls the difference between
a ratio and its fitted power, with an error proportional to the depth.

## Deviations

This is a deterministic implication. The endpoint displacement is
bounded at rate n and the moment expansion is supplied separately.
-/

@[expose] public section

open Real Set Filter Topology

namespace Asymptotics.Endpoint.GEV.UnitFull

noncomputable def widthError {Ω : Type*} [MeasurableSpace Ω] (a : ℝ)
    (M : EstimatorSequence Ω Param) (n : ℕ) (w : Ω) :=
  sqrt n * ((chart (M.estimate n w)).2.1 - a)

private theorem ratio_power {x b : ℝ} (hx : 0 < x) (hx' : x ≤ 2)
    (hb : 1 ≤ b) (hb' : b ≤ 2) : |x - x^b| ≤ 4 * |log x| * (b-1) := by
  rcases hb.eq_or_lt with rfl | hb
  · simp
  have hd (t : ℝ) : HasDerivAt (fun u : ℝ ↦ x^u) (x^t * log x) t := by
    simpa only [one_mul, mul_one, mul_comm] using (hasDerivAt_id' t).const_rpow hx
  obtain ⟨t,ht,he⟩ := exists_hasDerivAt_eq_slope (f := fun u : ℝ ↦ x^u)
    (f' := fun u ↦ x^u * log x) hb
    (fun u _ ↦ (hd u).continuousAt.continuousWithinAt) (fun u _ ↦ hd u)
  have ht' : 0 ≤ t := by linarith [ht.1]
  have h4 : x^t ≤ 4 := by
    calc
      _ ≤ (2 : ℝ)^t := rpow_le_rpow hx.le hx' ht'
      _ ≤ (2 : ℝ)^(2 : ℝ) := rpow_le_rpow_of_exponent_le (by norm_num) (ht.2.le.trans hb')
      _ = 4 := by norm_num
  rw [rpow_one] at he
  rw [abs_sub_comm, ← (eq_div_iff (sub_pos.mpr hb).ne').mp he, abs_mul, abs_mul,
    abs_of_pos (sub_pos.mpr hb), abs_of_pos (rpow_pos_of_pos hx _)]
  exact mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right h4 (abs_nonneg _)) (sub_nonneg.mpr hb.le)

theorem recover_scale {a C δ : ℝ} (ha : 0 < a) (_hC : 0 < C) (hδ : 0 < δ) :
    ∃ η > (0 : ℝ), ∀ (n : ℕ) (r b u v B p p₀ : ℝ), 0 < n → 1 ≤ b → b ≤ 2 →
      |r-a| < η → |v-cross a| ≤ η → (n : ℝ) * |u| ≤ C → C / sqrt n < η →
      (r/a)^b = p → |p-p₀| ≤ (4/a)*|u| → sqrt n * (p₀-1) = B/a + sqrt n * (b-1) * v →
      |sqrt n*(r-a) - (B + a*cross a*(sqrt n*(b-1)))| ≤ δ*(1+sqrt n*(b-1)) := by
  let ε := δ / (5*a)
  have hε : 0 < ε := by unfold ε; positivity
  have hc : ContinuousAt (fun r : ℝ ↦ |log (r/a)|) a := by fun_prop (disch := positivity)
  obtain ⟨ρ,hρ,hlog⟩ := Metric.mem_nhds_iff.mp
    (hc (Iio_mem_nhds (show |log (a/a)| < ε by simpa [ha.ne'] using hε)))
  let η := min (min ρ a) (min ε (δ/4))
  refine ⟨η, by unfold η; positivity, ?_⟩
  intro n r b u v B p p₀ hn hb hb' hr hv hu hC' hp hp' hB
  have hr' : |r-a| < min ρ a := hr.trans_le (min_le_left _ _)
  have hη : η ≤ min ε (δ/4) := min_le_right _ _
  have h1 := abs_lt.mp (lt_min_iff.mp hr').2
  have h2 : |log (r/a)| < ε :=
    hlog (by rw [Metric.mem_ball, Real.dist_eq]; exact (lt_min_iff.mp hr').1)
  have hx : 0 < r/a := div_pos (by linarith [h1.1]) ha
  have hx' : r/a ≤ 2 := (div_le_iff₀ ha).mpr (by linarith [h1.2])
  have hpow : |r/a - p| ≤ 4 * ε * (b-1) := by
    rw [← hp]
    exact (ratio_power hx hx' hb hb').trans
      (mul_le_mul_of_nonneg_right (by linarith) (sub_nonneg.mpr hb))
  have hv' := hv.trans (hη.trans (min_le_left _ _))
  have hn' : 0 < sqrt (n : ℝ) := by positivity
  have hu' : sqrt n * |u| ≤ δ/4 := by
    refine le_trans ?_ (hC'.le.trans (hη.trans (min_le_right _ _)))
    apply (le_div_iff₀ hn').mpr
    rw [mul_right_comm, ← sq, sq_sqrt (by positivity : 0 ≤ (n : ℝ))]
    exact hu
  have hshift : |a * sqrt n * (p-p₀)| ≤ δ := by
    rw [abs_mul, abs_of_pos (mul_pos ha hn')]
    refine (mul_le_mul_of_nonneg_left hp' (mul_pos ha hn').le).trans ?_
    rw [show a * sqrt n * (4/a*|u|) = 4*(sqrt n * |u|) by field_simp]
    linarith
  have hmain : |a * sqrt n * ((r/a-p) + (b-1)*(v-cross a))| ≤ δ*(sqrt n*(b-1)) := by
    rw [abs_mul, abs_of_pos (mul_pos ha hn')]
    have hvol : |(b-1)*(v-cross a)| ≤ (b-1)*ε := by
      rw [abs_mul, abs_of_nonneg (sub_nonneg.mpr hb)]
      exact mul_le_mul_of_nonneg_left hv' (sub_nonneg.mpr hb)
    refine (mul_le_mul_of_nonneg_left
      ((abs_add_le _ _).trans (add_le_add hpow hvol)) (mul_pos ha hn').le).trans_eq ?_
    unfold ε
    field_simp
    ring
  have he : sqrt n*(r-a) - (B + a*cross a*(sqrt n*(b-1))) =
      a * sqrt n * ((r/a-p) + (b-1)*(v-cross a)) + a * sqrt n * (p-p₀) := by
    have h := congrArg (a * ·) hB
    rw [mul_add a (B/a), mul_div_cancel₀ _ ha.ne'] at h
    rw [show a * sqrt n * ((r/a-p) + (b-1)*(v-cross a)) =
      sqrt n*r + a*sqrt n*(-p+(b-1)*(v-cross a)) by field_simp; ring]
    linarith only [h]
  rw [he]
  exact (abs_add_le _ _).trans (by linarith only [hmain,hshift])

end Asymptotics.Endpoint.GEV.UnitFull

end
