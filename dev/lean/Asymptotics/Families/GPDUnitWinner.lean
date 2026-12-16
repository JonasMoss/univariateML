module

public import Asymptotics.Families.GPDUnitGain
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false

/-!
# Exact global GPD winners in the negative chart

The uniform fit maximizes over the entire uniform slice at the sample
maximum. An inward shape has a strict clearance and a zero endpoint
score. Both cases enter the same comparison to a feasible lower trial.

## Deviations

The winner must be in the negative chart. The smallness conditions
are ordinary consistency bounds and sample inequalities. No assumed
order for fitted errors or uniqueness is needed.
-/

@[expose] public section

open Real Set Asymptotics.Endpoint.UnitProfile

namespace Asymptotics.Endpoint.GPDJoint.Unit

variable {n : ℕ} {m h α a δ z ε : ℝ}

private theorem contact_value (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    (ha : 0 < a) (hle : ∀ i, x i ≤ a) :
    fitLikelihood x (unchart a 1) = exp (jointLog x a 1) := by
  have hv (i : Fin n) : density (x i) a (-1) = exp (-log a) := by
    rw [density_uniform ha (hx i), ite_eq_left (hle i), exp_neg, exp_log ha, one_div]
  simp only [fitLikelihood, unchart, div_one, hv, ← exp_sum, jointLog, logLik]
  congr 1
  simp

private theorem contact_unique (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 ≤ x i) {M : ℝ} (hM : 0 < M)
    (hmax : ∀ i, x i ≤ M) (hj : ∃ j, x j = M) (ha : 0 < a)
    (hw : IsMaxOn (fitLikelihood x) fitDomain (unchart a 1)) : a = M := by
  have h := hw (unchart_mem_one_le hM le_rfl)
  change fitLikelihood x (unchart M 1) ≤ fitLikelihood x (unchart a 1) at h
  rw [contact_value x hx hM hmax] at h
  rcases lt_or_ge a M with hlt | hle
  · obtain ⟨j, hj⟩ := hj
    have hz : fitLikelihood x (unchart a 1) = 0 := by
      refine Finset.prod_eq_zero (Finset.mem_univ j) ?_
      simp only [unchart, div_one, hj]
      rw [density_uniform ha hM.le, ite_eq_right (not_le.mpr hlt)]
    rw [hz] at h
    exact ((exp_pos _).not_ge h).elim
  rw [contact_value x hx ha (fun i ↦ (hmax i).trans hle), exp_le_exp] at h
  simp only [jointLog, logLik, log_one, mul_zero, sub_self, zero_mul, one_mul,
    zero_sub, zero_add, neg_le_neg_iff] at h
  apply le_antisymm _ hle
  apply (log_le_log_iff ha hM).mp
  exact le_of_mul_le_mul_left h (Nat.cast_pos.mpr hn)

private theorem at_winner (hn : 0 < n) (D : Fin n → ℝ) (hD : ∀ i, 0 < D i ∧ D i < 1)
    (hmin : ∀ i, m ≤ D i) (hj : ∃ j, D j = m) (ha : 0 < 1 - m + h)
    (hα : 1 ≤ α) (hw : IsMaxOn (fitLikelihood (fun i ↦ 1 - D i)) fitDomain
      (unchart (1 - m + h) α)) :
    fitLikelihood (fun i ↦ 1 - D i) (unchart (1 - m + h) α) =
        exp (jointLog (fun i ↦ 1 - D i) (1 - m + h) α) ∧
      ((h = 0 ∧ α = 1) ∨ (0 < h ∧
        (α - 1) * (∑ i, (D i - m + h)⁻¹) = n * (α / (1 - m + h)))) := by
  obtain ⟨j, hj⟩ := hj
  let x := fun i ↦ 1 - D i
  have hx (i) : 0 < x i ∧ x i < 1 := by unfold x; constructor <;> linarith [(hD i).1, (hD i).2]
  have hM : 0 < 1 - m := by linarith [(hD j).2]
  have hmax (i) : x i ≤ 1 - m := sub_le_sub_left (hmin i) _
  rcases hα.eq_or_lt with rfl | hi
  · have he := contact_unique hn x (fun i ↦ (hx i).1.le) hM hmax
      ⟨j, by simp [x, hj]⟩ ha hw
    exact ⟨contact_value x (fun i ↦ (hx i).1.le) ha (he.symm ▸ hmax),
      Or.inl ⟨by linarith, rfl⟩⟩
  obtain ⟨hf, he, hs⟩ := global_max_scores x ha hi (by norm_num : (1 : ℝ) < 2) hx hw
  have hh : 0 < h := by
    have ht := hf j
    unfold x at ht
    linarith
  refine ⟨fitLikelihood_chart x ha hi (fun i ↦ (hx i).1.le) hf, Or.inr ⟨hh, ?_⟩⟩
  have hid := (stationary_identities x ha hi hf he hs).1
  simp only [x, show ∀ i, 1 - m + h - (1 - D i) = D i - m + h from fun i ↦ by ring] at hid
  rw [hid]
  field_simp [sub_pos.mpr hi]

theorem winner (hn : 0 < n) (D : Fin n → ℝ) (hD : ∀ i, 0 < D i ∧ D i < 1)
    (hmin : ∀ i, m ≤ D i) (hj : ∃ j, D j = m) (hm' : m ≤ 1 / 2)
    (hz : z * sqrt n = n + ∑ i, log (D i)) (ha : 0 < 1 - m + h) (ha' : 1 - m + h ≤ 2)
    (hα : 1 ≤ α) (hw : IsMaxOn (fitLikelihood (fun i ↦ 1 - D i)) fitDomain
      (unchart (1 - m + h) α)) (hd : |α / (1 - m + h) - 1| ≤ δ)
    (hw' : α - 1 ≤ δ / 2) (hδ : 0 < δ) (hb : 4 * n * m ≤ δ * sqrt n)
    {ρ K : ℝ} (hr : ρ ^ 2 ≤ δ / 2) (hK : ∑ i, moment (D i) ≤ n * K)
    (hr' : 2 * h ^ (1 / 4 : ℝ) * K ≤ ρ)
    (he : 0 < ε) (he' : (2 * max z 0 + 8) * ε ≤ δ) (ht : max z 0 ≤ sqrt n)
    (hs : -ε ≤ logShift D m (ε / n)) :
    ScoreComparison (fun i ↦ D i - m) 1 z 0 0 α h 0 δ := by
  have hn' : 0 < (n : ℝ) := by positivity
  have hm : 0 < m := by obtain ⟨j,hj⟩ := hj; exact hj ▸ (hD j).1
  have hM : 0 < 1 - m := by linarith
  let x := fun i ↦ 1 - D i
  have hx (i) : 0 ≤ x i := sub_nonneg.mpr (hD i).2.le
  obtain ⟨hv, hscore⟩ := at_winner hn D hD hmin hj ha hα hw
  refine ⟨hα, ?_, ?_, ?_⟩
  · refine ⟨gain D m h α, ?_, ?_, ?_⟩
    · have hb' := hw (unchart_mem_one_le hM le_rfl)
      change fitLikelihood x (unchart (1 - m) 1) ≤
        fitLikelihood (fun i ↦ 1 - D i) (unchart (1 - m + h) α) at hb'
      rw [contact_value x hx hM (fun i ↦ sub_le_sub_left (hmin i) _), hv, exp_le_exp] at hb'
      have H : jointLog x (1 - m) 1 = -(n * log (1 - m)) := by simp [jointLog, logLik]
      rw [H] at hb'
      unfold gain
      linarith
    · let β := 1 + max z 0 / sqrt n
      have hβ : 1 ≤ β := le_add_of_nonneg_right (div_nonneg (le_max_right _ _) (sqrt_nonneg _))
      have hβ' : β ≤ 2 := by
        have := (div_le_one (sqrt_pos.mpr hn')).mpr ht
        unfold β
        linarith
      have hβt : sqrt n * (β - 1) = max z 0 := by
        rw [show β - 1 = max z 0 / sqrt n by unfold β; ring,
          mul_div_cancel₀ _ (sqrt_pos.mpr hn').ne']
      have hg := gain_lower D hn hm hm' hz he hβ hβ' hβt hs
      have hpos := add_pos hM (div_pos he hn')
      have hb' := hw (unchart_mem_one_le hpos hβ)
      change fitLikelihood x (unchart (1 - m + ε / n) β) ≤
        fitLikelihood (fun i ↦ 1 - D i) (unchart (1 - m + h) α) at hb'
      rw [fitLikelihood_chart_one_le x hpos hβ hx (fun i ↦
        lt_add_of_le_of_pos (sub_le_sub_left (hmin i) _) (div_pos he hn')), hv,
        exp_le_exp] at hb'
      unfold gain at hg ⊢
      unfold x at hb'
      linarith only [hg, hb', he']
    · rcases hscore with ⟨rfl, rfl⟩ | ⟨hh, _⟩
      · simp [gain, jointLog, logLik]
      exact gain_upper D hn hm hm' hz hh.le ha' hα hw' hδ hb hr
        (shift_upper D hn hm hmin hh hK hr')
  · exact hscore.imp_right fun q ↦ ⟨q.1, _, hd, by rw [div_one]; exact q.2⟩
  · simp only [zero_mul, add_zero, sub_zero, abs_zero]
    exact mul_nonneg hδ.le (add_nonneg zero_le_one
      (mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hα)))

end Asymptotics.Endpoint.GPDJoint.Unit

end
