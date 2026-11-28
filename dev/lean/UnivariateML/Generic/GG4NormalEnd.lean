module

public import UnivariateML.Generic.GG4ScoreGap
public import Mathlib.Analysis.Analytic.Order

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # The lower power collar for a centered finite sample. -/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.GG4NormalEnd

noncomputable section

variable {n : ℕ}

private def moment (u : Fin n → ℝ) (j : ℕ) : ℝ :=
  Gamma.avg (fun i ↦ u i ^ j)

/-- Exponential moments of the finite sample. -/
def E (u : Fin n → ℝ) (j : ℕ) (t : ℝ) : ℝ :=
  Gamma.avg (fun i ↦ u i ^ j * exp (t * u i))

theorem E_hasDeriv (u : Fin n → ℝ) (j : ℕ) (t : ℝ) :
    HasDerivAt (E u j) (E u (j + 1) t) t := by
  have h (i : Fin n) :
      HasDerivAt (fun p ↦ u i ^ j * exp (p * u i)) (u i ^ (j + 1) * exp (t * u i)) t := by
    refine (((hasDerivAt_id t).mul_const (u i)).exp.const_mul (u i ^ j)).congr_deriv ?_
    simp only [id_eq, one_mul, pow_succ]
    ring
  exact (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ h i)).div_const (n : ℝ)

private theorem E_analytic (u : Fin n → ℝ) (j : ℕ) (t : ℝ) :
    AnalyticAt ℝ (E u j) t := by
  unfold E Gamma.avg
  apply AnalyticAt.div_const
  refine Finset.analyticAt_fun_sum _ fun i _ ↦ ?_
  exact analyticAt_const.mul ((analyticAt_id.mul analyticAt_const).rexp')

private theorem E_jet (u : Fin n → ℝ) (j m : ℕ) :
    ∃ R : ℝ → ℝ, AnalyticAt ℝ R 0 ∧ ∀ t,
      E u j t = (∑ k ∈ Finset.range m, t ^ k / (k.factorial : ℝ) * moment u (j + k)) +
        t ^ m * R t := by
  have hd (k : ℕ) : ∀ j, iteratedDeriv k (E u j) = E u (j + k) := by
    induction k with
    | zero => simp
    | succ k ih =>
      intro j
      rw [iteratedDeriv_succ, ih]
      funext t
      exact (E_hasDeriv u (j + k) t).deriv
  obtain ⟨R, hR, he⟩ := (E_analytic u j 0).exists_eq_sum_add_pow_mul m
  refine ⟨R, hR, fun t ↦ ?_⟩
  simpa only [hd, smul_eq_mul, E, mul_zero, zero_mul, exp_zero, mul_one, moment] using he t

private theorem log_jet :
    ∃ L : ℝ → ℝ, AnalyticAt ℝ L 0 ∧ ∀ r,
      (1 + r)^2 * log (1 + r) = r + 3 * r^2 / 2 + r^3 / 3 + r^4 * L r := by
  let f : ℝ → ℝ := fun r ↦ (1 + r)^2 * log (1 + r)
  let f₁ : ℝ → ℝ := fun r ↦ 2 * (1 + r) * log (1 + r) + (1 + r)
  let f₂ : ℝ → ℝ := fun r ↦ 2 * log (1 + r) + 3
  let f₃ : ℝ → ℝ := fun r ↦ 2 / (1 + r)
  have h1 {r : ℝ} (hr : 0 < 1 + r) : HasDerivAt f (f₁ r) r := by
    have hi := (hasDerivAt_id r).const_add 1
    have hd : HasDerivAt f _ r := (hi.pow 2).fun_mul (hi.log hr.ne')
    refine hd.congr_deriv ?_
    change (2 : ℝ) * (1 + r)^1 * 1 * log (1 + r) + (1 + r)^2 * (1 / (1 + r)) = _
    dsimp [f₁]
    field_simp
  have h2 {r : ℝ} (hr : 0 < 1 + r) : HasDerivAt f₁ (f₂ r) r := by
    have hi := (hasDerivAt_id r).const_add 1
    have hd : HasDerivAt f₁ _ r := ((hi.const_mul 2).fun_mul (hi.log hr.ne')).fun_add hi
    refine hd.congr_deriv ?_
    change 2 * 1 * log (1 + r) + 2 * (1 + r) * (1 / (1 + r)) + 1 = _
    dsimp [f₂]
    field_simp
    ring
  have h3 {r : ℝ} (hr : 0 < 1 + r) : HasDerivAt f₂ (f₃ r) r := by
    have hi := (hasDerivAt_id r).const_add 1
    simpa [f₂, f₃, add_comm, div_eq_mul_inv] using ((hi.log hr.ne').const_mul 2).add_const 3
  have hN : ∀ᶠ r : ℝ in 𝓝 0, 0 < 1 + r := by
    filter_upwards [Ioi_mem_nhds (show (-1 : ℝ) < 0 by norm_num)] with r hr
    linarith only [show -1 < r from hr]
  have d1 : iteratedDeriv 1 f =ᶠ[𝓝 0] f₁ := by
    rw [iteratedDeriv_one]
    exact hN.mono fun r hr ↦ (h1 hr).deriv
  have d2 : iteratedDeriv 2 f =ᶠ[𝓝 0] f₂ := by
    rw [show (2 : ℕ) = 1 + 1 by decide, iteratedDeriv_succ]
    exact d1.deriv.trans (hN.mono fun r hr ↦ (h2 hr).deriv)
  have d3 : iteratedDeriv 3 f =ᶠ[𝓝 0] f₃ := by
    rw [show (3 : ℕ) = 2 + 1 by decide, iteratedDeriv_succ]
    exact d2.deriv.trans (hN.mono fun r hr ↦ (h3 hr).deriv)
  have a : AnalyticAt ℝ f 0 := by
    have h : AnalyticAt ℝ (fun r : ℝ ↦ 1 + r) 0 := analyticAt_const.add analyticAt_id
    exact (h.pow 2).mul ((analyticAt_log (by norm_num : 0 < 1 + (0 : ℝ))).comp h)
  obtain ⟨L, hL, he⟩ := a.exists_eq_sum_add_pow_mul 4
  refine ⟨L, hL, fun r ↦ ?_⟩
  have e0 : iteratedDeriv 0 f 0 = 0 := by simp [f]
  have e1 : iteratedDeriv 1 f 0 = 1 := by simpa [f₁] using d1.self_of_nhds
  have e2 : iteratedDeriv 2 f 0 = 3 := by simpa [f₂] using d2.self_of_nhds
  have e3 : iteratedDeriv 3 f 0 = 2 := by simpa [f₃] using d3.self_of_nhds
  change f r = _
  rw [he]
  simp only [Finset.sum_range_succ, Finset.sum_range_zero, e0, e1, e2, e3, smul_eq_mul]
  norm_num [Nat.factorial]
  ring

private theorem moments (hn : 0 < n) {u : Fin n → ℝ} (hu : ∃ i, u i ≠ 0) :
    0 < moment u 2 ∧ (moment u 2)^2 ≤ moment u 4 ∧
      ((moment u 2)^2 = moment u 4 → moment u 5 = moment u 2 ^ 2 * moment u 1 ∧
        moment u 6 = (moment u 2)^3) := by
  let v := moment u 2
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  obtain ⟨i, hi⟩ := hu
  have hv : 0 < v := div_pos
    (Finset.sum_pos' (fun j _ ↦ sq_nonneg (u j)) ⟨i, Finset.mem_univ _, sq_pos_of_ne_zero hi⟩) hnR
  have hsum : (∑ i, u i ^ 2) = (n : ℝ) * v := by
    dsimp [v, moment, Gamma.avg]
    field_simp
  have hvar : Gamma.avg (fun i ↦ (u i ^ 2 - v)^2) = moment u 4 - v ^ 2 := by
    simp only [Gamma.avg, moment, show ∀ i, (u i ^ 2 - v)^2 =
        u i ^ 4 - (2*v) * u i ^ 2 + v ^ 2 by intro i; ring,
      Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum, hsum,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    field_simp
    ring
  have hnonneg : 0 ≤ Gamma.avg (fun i ↦ (u i ^ 2 - v)^2) :=
    div_nonneg (Finset.sum_nonneg fun i _ ↦ sq_nonneg _) hnR.le
  refine ⟨hv, sub_nonneg.mp (hvar ▸ hnonneg), fun he ↦ ?_⟩
  have hlevel (j : Fin n) : u j ^ 2 = v := by
    by_contra hj
    have hp := div_pos
      (Finset.sum_pos' (fun i _ ↦ sq_nonneg (u i ^ 2 - v))
        ⟨j, Finset.mem_univ _, sq_pos_of_ne_zero (sub_ne_zero.mpr hj)⟩) hnR
    rw [show (∑ i, (u i ^ 2 - v)^2) / n = Gamma.avg (fun i ↦ (u i ^ 2 - v)^2) from rfl,
      hvar, ← he, sub_self] at hp
    exact (lt_irrefl 0) hp
  have h5 (i : Fin n) : u i ^ 5 = v ^ 2 * u i := by
    rw [show u i ^ 5 = (u i ^ 2)^2 * u i by ring, hlevel]
  have h6 (i : Fin n) : u i ^ 6 = v ^ 3 := by
    rw [show u i ^ 6 = (u i ^ 2)^3 by ring, hlevel]
  constructor
  · change (∑ i, u i^5) / n = v^2 * ((∑ i, u i^1) / n)
    simp only [h5, pow_one, ← Finset.mul_sum]
    ring
  · change (∑ i, u i^6) / n = v^3
    simp only [h6, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    field_simp

/-- Close to zero the analytic stationary comparison is nonzero for
every nonzero centered sample. Repeated observations enter through
their ordinary multiplicities in the exponential moments. -/
theorem eventually_comparison_ne (hn : 0 < n) {u : Fin n → ℝ}
    (hc : Gamma.avg u = 0) (hne : ∃ i, u i ≠ 0) :
    ∀ᶠ t : ℝ in 𝓝[>] 0,
      0 < t * E u 1 t / E u 0 t →
      log (E u 0 t) - Gamma.scoreGap (t * E u 1 t / E u 0 t)⁻¹ ≠ 0 := by
  let m := moment u
  have hm0 : m 0 = 1 := by
    have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast Nat.ne_of_gt hn
    simp [m, moment, Gamma.avg, nsmul_eq_mul, hnR]
  have hm1 : m 1 = 0 := by simpa [m, moment] using hc
  obtain ⟨hm2, hm4, hbalance⟩ := moments hn hne
  change 0 < m 2 at hm2
  change (m 2)^2 ≤ m 4 at hm4
  obtain ⟨R, hR, hA⟩ := E_jet u 0 7
  obtain ⟨S, hS, hB⟩ := E_jet u 1 6
  obtain ⟨L, hL, hlog⟩ := log_jet
  let A := E u 0
  let U (t : ℝ) := m 2 / 2 + t * (m 3 / 6 + t * (m 4 / 24 +
    t * (m 5 / 120 + t * (m 6 / 720 + t * R t))))
  let V (t : ℝ) := m 2 + t * (m 3 / 2 + t * (m 4 / 6 +
    t * (m 5 / 24 + t * (m 6 / 120 + t * S t))))
  let D (t : ℝ) := m 3 / 6 + t * (m 4 / 12 +
    t * (m 5 / 40 + t * (m 6 / 180 + t * (S t - 2 * R t))))
  have eA (t : ℝ) : A t = 1 + t^2 * U t := by
    rw [show A t = E u 0 t from rfl, hA]
    simp only [Finset.sum_range_succ, Finset.sum_range_zero, zero_add, ← show m = moment u from rfl,
      hm0, hm1]
    norm_num [U, Nat.factorial]
    ring
  have eB (t : ℝ) : t * E u 1 t = t^2 * V t := by
    rw [hB]
    simp only [Finset.sum_range_succ, Finset.sum_range_zero, ← show m = moment u from rfl, hm1]
    norm_num [V, Nat.factorial]
    ring
  have eD (t : ℝ) : V t = 2 * U t + t * D t := by dsimp [U, V, D]; ring
  have aN : ContinuousAt A 0 := (E_analytic u 0 0).continuousAt
  have a0 : A 0 = 1 := by rw [eA]; simp
  have hRc := hR.continuousAt
  have hSc := hS.continuousAt
  have hLc := hL.continuousAt
  have uN : ContinuousAt U 0 := by unfold U; fun_prop
  have vN : ContinuousAt V 0 := by unfold V; fun_prop
  have dN : ContinuousAt D 0 := by unfold D; fun_prop
  let W (t : ℝ) := t * E u 1 t / A t
  -- Multiplication by A² clears the denominator in the quadratic
  -- approximation without changing the sign of the comparison.
  let J (t : ℝ) := A t ^ 2 * (log (A t) - (W t / 2 + W t ^ 2 / 12))
  let H (t : ℝ) := U t ^ 4 * L (t ^ 2 * U t)
  let T (t : ℝ) := V t ^ 4 / (120 * A t ^ 2)
  have hN : ContinuousAt H 0 := by
    have ht : Tendsto (fun t : ℝ ↦ t ^ 2 * U t) (𝓝 0) (𝓝 0) := by
      have hcont : ContinuousAt (fun t : ℝ ↦ t ^ 2 * U t) 0 := by fun_prop
      simpa using hcont.tendsto
    have hcL : ContinuousAt (fun t ↦ L (t ^ 2 * U t)) 0 := by
      change Tendsto (fun t ↦ L (t ^ 2 * U t)) (𝓝 0) (𝓝 (L (0 ^ 2 * U 0)))
      simpa [Function.comp_def] using hLc.tendsto.comp ht
    exact (uN.pow 4).mul hcL
  have tN : ContinuousAt T 0 := by
    unfold T
    exact (vN.pow 4).div ((aN.pow 2).const_mul 120) (by norm_num [a0])
  have hApos (t : ℝ) : 0 < A t := by
    have hnR : (0 : ℝ) < n := by exact_mod_cast hn
    have hterm (i : Fin n) : 0 < u i ^ (0 : ℕ) * exp (t * u i) := by
      simpa only [pow_zero, one_mul] using exp_pos (t * u i)
    exact div_pos (Finset.sum_pos (fun i _ ↦ hterm i) ⟨⟨0, hn⟩, Finset.mem_univ _⟩) hnR
  have eJ (t : ℝ) : J t = -(t^3 * D t) / 2 +
      t^4 * (U t^2 / 6 - 5 * U t * (t * D t) / 6 - (t * D t)^2 / 12) +
      t^6 * U t^3 / 3 + t^8 * H t := by
    have hA0 := (hApos t).ne'
    have hw : W t = t^2 * V t / A t := by
      change (t * E u 1 t) / A t = _
      rw [eB]
    have hfirst : A t ^ 2 * (W t / 2) = A t * t^2 * V t / 2 := by
      rw [hw]
      field_simp
    have hsecond : A t ^ 2 * (W t ^ 2 / 12) = (t^2 * V t)^2 / 12 := by
      rw [hw]
      field_simp
    have he : A t ^ 2 * log (A t) =
        t^2 * U t + 3 * (t^2 * U t)^2 / 2 + (t^2 * U t)^3 / 3 +
          (t^2 * U t)^4 * L (t^2 * U t) := by
      rw [eA]
      exact hlog _
    unfold J H
    rw [mul_sub, mul_add, he, hfirst, hsecond, eA, eD]
    ring
  have eT (t : ℝ) : A t^2 * W t^4 / 120 = t^8 * T t := by
    rw [show W t = t^2 * V t / A t by
      change (t * E u 1 t) / A t = _
      rw [eB]]
    unfold T
    field_simp [(hApos t).ne']
  have conclude (k : ℕ) (c : ℝ) (hc : c ≠ 0) (F G : ℝ → ℝ)
      (hf : Tendsto F (𝓝[>] 0) (𝓝 c)) (hg : Tendsto G (𝓝[>] 0) (𝓝 c))
      (he : ∀ t, J t = t^k * F t)
      (he' : ∀ t, J t + t^8 * T t = t^k * G t) :
      ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < W t → log (A t) - Gamma.scoreGap (W t)⁻¹ ≠ 0 := by
    rcases lt_or_gt_of_ne hc with h | h
    · filter_upwards [hg.eventually (Iio_mem_nhds h), self_mem_nhdsWithin] with t ht ht0 hw
      have hb := (GG4ScoreGap.gap_bounds (inv_pos.mpr hw)).1
      rw [inv_inv] at hb
      have hh : A t^2 * (log (A t) - Gamma.scoreGap (W t)⁻¹) ≤ J t + t^8*T t := by
        rw [← eT]; unfold J
        nlinarith only [mul_le_mul_of_nonneg_left hb (sq_nonneg (A t))]
      rw [he'] at hh
      have hneg : t^k * G t < 0 := mul_neg_of_pos_of_neg (pow_pos (show 0 < t from ht0) _) ht
      exact fun hzero ↦ by rw [hzero, mul_zero] at hh; exact hneg.not_ge hh
    · filter_upwards [hf.eventually (Ioi_mem_nhds h), self_mem_nhdsWithin] with t ht ht0 hw
      have hb := (GG4ScoreGap.gap_bounds (inv_pos.mpr hw)).2
      rw [inv_inv] at hb
      have hh : J t ≤ A t^2 * (log (A t) - Gamma.scoreGap (W t)⁻¹) := by
        unfold J
        nlinarith only [mul_le_mul_of_nonneg_left hb (sq_nonneg (A t))]
      rw [he] at hh
      have hpos : 0 < t^k * F t := mul_pos (pow_pos (show 0 < t from ht0) _) ht
      exact fun hzero ↦ by rw [hzero, mul_zero] at hh; exact hpos.not_ge hh
  let Q (t : ℝ) := U t^2 / 6 - 5 * U t * (t * D t) / 6 - (t * D t)^2 / 12
  have qN : ContinuousAt Q 0 := by unfold Q; fun_prop
  have q0 : Q 0 = (m 2)^2 / 24 := by
    simp [Q, U]
    ring
  -- The first surviving coefficients occur at orders three, four,
  -- and six. The score-gap enclosure contributes only at order eight.
  by_cases h3 : m 3 = 0
  · let F (t : ℝ) := m 4 / 12 + t * (m 5 / 40 + t * (m 6 / 180 + t * (S t - 2 * R t)))
    have eF (t : ℝ) : D t = t * F t := by simp [D, F, h3]
    have fN : ContinuousAt F 0 := by unfold F; fun_prop
    by_cases h4 : (m 2)^2 = m 4
    · have ⟨h5, h6⟩ := hbalance h4
      change m 5 = (m 2)^2 * m 1 at h5
      change m 6 = (m 2)^3 at h6
      rw [hm1, mul_zero] at h5
      let G (t : ℝ) := m 6 / 180 + t * (S t - 2 * R t)
      let I (t : ℝ) := m 4 / 24 + t * (m 5 / 120 + t * (m 6 / 720 + t * R t))
      have eG (t : ℝ) : F t = m 4 / 12 + t^2 * G t := by simp [F, G, h5, pow_two, mul_assoc]
      have eI (t : ℝ) : U t = m 2 / 2 + t^2 * I t := by simp [U, I, h3, pow_two, mul_assoc]
      have gN : ContinuousAt G 0 := by unfold G; fun_prop
      have iN : ContinuousAt I 0 := by unfold I; fun_prop
      let Z (t : ℝ) := -(G t) / 2 + (U t + m 2 / 2) * I t / 6 -
        5 * U t * F t / 6 - t^2 * (F t)^2 / 12 + U t^3 / 3 + t^2 * H t
      have zN : ContinuousAt Z 0 := by unfold Z; fun_prop
      have z0 : Z 0 = (m 2)^3 / 90 := by
        simp [Z, U, I, G, F, ← h4, h6]
        ring
      have hz (t : ℝ) : J t = t ^ 6 * Z t := by
        rw [eJ, eF]
        dsimp [Z]
        have h4' : (m 2)^2 - m 4 = 0 := sub_eq_zero.mpr h4
        linear_combination - t^4 / 2 * eG t +
          (t^4 * (U t + m 2 / 2) / 6) * eI t +
          t^4 / 24 * h4'
      have zN' : ContinuousAt (fun t ↦ Z t + t^2 * T t) 0 := by fun_prop
      refine conclude 6 _ (by positivity : (m 2)^3 / 90 ≠ 0) Z
        (fun t ↦ Z t + t^2 * T t) ?_ ?_ hz ?_
      · simpa [z0] using zN.tendsto.mono_left nhdsWithin_le_nhds
      · simpa [z0] using zN'.tendsto.mono_left nhdsWithin_le_nhds
      · intro t; rw [hz]; ring
    · let Z (t : ℝ) := -F t / 2 + Q t + t^2 * U t^3 / 3 + t^4 * H t
      have zN : ContinuousAt Z 0 := by unfold Z; fun_prop
      have z0 : Z 0 = ((m 2)^2 - m 4) / 24 := by
        simp [Z, F, q0]
        ring
      have hz (t : ℝ) : J t = t^4 * Z t := by rw [eJ, eF]; unfold Z Q; rw [eF]; ring
      have zN' : ContinuousAt (fun t ↦ Z t + t^4 * T t) 0 := by fun_prop
      refine conclude 4 (((m 2)^2 - m 4) / 24) (div_ne_zero (sub_ne_zero.mpr h4) (by norm_num)) Z
        (fun t ↦ Z t + t^4 * T t) ?_ ?_ hz ?_
      · simpa [z0] using zN.tendsto.mono_left nhdsWithin_le_nhds
      · simpa [z0] using zN'.tendsto.mono_left nhdsWithin_le_nhds
      · intro t; rw [hz]; ring
  · let Z (t : ℝ) := -D t / 2 + t * Q t + t^3 * U t^3 / 3 + t^5 * H t
    have zN : ContinuousAt Z 0 := by unfold Z; fun_prop
    have z0 : Z 0 = -m 3 / 12 := by
      simp [Z, D]
      ring
    have hz (t : ℝ) : J t = t^3 * Z t := by rw [eJ]; unfold Z Q; ring
    have zN' : ContinuousAt (fun t ↦ Z t + t^5 * T t) 0 := by fun_prop
    refine conclude 3 (-m 3 / 12) (div_ne_zero (neg_ne_zero.mpr h3) (by norm_num)) Z
      (fun t ↦ Z t + t^5 * T t) ?_ ?_ hz ?_
    · simpa [z0] using zN.tendsto.mono_left nhdsWithin_le_nhds
    · simpa [z0] using zN'.tendsto.mono_left nhdsWithin_le_nhds
    · intro t; rw [hz]; ring

end
end UnivariateML.GG4NormalEnd
end
