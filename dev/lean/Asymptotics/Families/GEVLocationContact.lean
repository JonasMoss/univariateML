module

public import Asymptotics.Families.GEVLocationDrift
public import Asymptotics.Families.GEVUnitContact
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Families.GEVHeldChord

set_option linter.style.header false

/-!
# GEV endpoint score with reported location held

Changing the endpoint by u changes the distance scale from a to a + u.
This gives a regular derivative from both normalization and the power
term. The singular contribution still comes from the log distances.

## Deviations

The density at contact uses the closed convention at shape minus one.
The score equation requires strictly positive fitted gaps. The regular
derivative alone extends through contact.
-/

@[expose] public section

open Real Filter Topology Set

namespace Asymptotics.Endpoint.GEV.UnitLocation

variable {n : ℕ} {a b u : ℝ}

noncomputable def candidate (a u b : ℝ) : Param := (-a, (a + u) / b, -1 / b)

noncomputable def term (a d u b : ℝ) : ℝ :=
  log b - b * log (a + u) + (b - 1) * log (d + u) - (ratio a d u) ^ b

noncomputable def regular (D : Fin n → ℝ) (a u b : ℝ) : ℝ :=
  (n : ℝ) * b * log (a + u) + ∑ i, (ratio a (D i) u) ^ b

theorem candidate_mem (hau : 0 < a + u) (hb : 1 ≤ b) :
    candidate a u b ∈ heldLocationDomain a := by
  have hb' : 0 < b := by linarith
  refine ⟨⟨div_pos hau hb', (le_div_iff₀ hb').mpr ?_, (div_le_iff₀ hb').mpr ?_⟩, rfl⟩ <;>
    linarith

theorem candidate_chart {p : Param} (hp : p ∈ heldLocationDomain a) (hξ : p.2.2 < 0) :
    candidate a (chart p).1 (chart p).2.2 = p := by
  have hμ : p.1 = -a := hp.2
  refine Prod.ext hμ.symm (Prod.ext ?_ ?_)
  · simp only [candidate, chart, hμ]
    rw [show a + (-a - p.2.1 / p.2.2) = -(p.2.1 / p.2.2) by ring]
    field_simp
    exact mul_div_cancel_right₀ _ hξ.ne
  simp only [candidate, chart]
  field_simp

private theorem density_formula (hau : 0 < a + u) (hb : 1 ≤ b) (d : ℝ) :
    density d (candidate a u b) =
      if 0 < d + u ∨ (d + u = 0 ∧ b = 1) then exp (term a d u b) else 0 := by
  have hb' : 0 < b := by linarith
  have hs : candidate a u b = UnitScale.candidate ((a + u) / b) u b := by
    simp only [candidate, UnitScale.candidate, div_mul_cancel₀ _ hb'.ne']
    congr 1
    ring
  rw [hs, UnitScale.density_formula (div_pos hau hb') hb]
  split
  · rename_i h
    apply congrArg exp
    rw [term, ratio, UnitScale.term, div_mul_cancel₀ _ hb'.ne', log_div hau.ne' hb'.ne']
    rcases h with h | ⟨_,rfl⟩
    · rw [log_div h.ne' hau.ne']
      ring
    ring
  rfl

theorem log_product (D : Fin n → ℝ) (hau : 0 < a + u) (hb : 1 ≤ b) :
    0 < fitLikelihood D (candidate a u b) ↔
      ∀ i, 0 < D i + u ∨ (D i + u = 0 ∧ b = 1) := by
  constructor
  · intro hp i
    by_contra h
    apply hp.ne'
    apply Finset.prod_eq_zero (Finset.mem_univ i)
    rw [density_formula hau hb, ite_eq_right h]
  intro hs
  apply Finset.prod_pos
  intro i _
  rw [density_formula hau hb, ite_eq_left (hs i)]
  exact exp_pos _

theorem log_eq (D : Fin n → ℝ) (hau : 0 < a + u) (hb : 1 ≤ b)
    (hp : 0 < fitLikelihood D (candidate a u b)) :
    log (fitLikelihood D (candidate a u b)) = ∑ i, term a (D i) u b := by
  have hs := (log_product D hau hb).mp hp
  have he : fitLikelihood D (candidate a u b) = exp (∑ i, term a (D i) u b) := by
    rw [exp_sum]
    exact Finset.prod_congr rfl fun i _ ↦ (density_formula hau hb _).trans (ite_eq_left (hs i))
  rw [he, log_exp]

private theorem ratio_deriv (d : ℝ) (hau : 0 < a + u) :
    HasDerivAt (ratio a d) ((1 - ratio a d u) / (a + u)) u := by
  have h := ((hasDerivAt_id' u).const_add d).fun_div
    ((hasDerivAt_id' u).const_add a) hau.ne'
  convert h using 1
  · rfl
  unfold ratio
  field_simp

private theorem power_deriv (d : ℝ) (hau : 0 < a + u) (hb : 1 ≤ b) :
    HasDerivAt (fun x ↦ (ratio a d x) ^ b)
      (b / (a + u) * ((ratio a d u) ^ (b - 1) - (ratio a d u) ^ b)) u := by
  have he : ratio a d u ^ b = ratio a d u ^ (b - 1) * ratio a d u := by
    by_cases h : ratio a d u = 0
    · rw [h, mul_zero, zero_rpow (by linarith : b ≠ 0)]
    rw [← rpow_add_one h, sub_add_cancel]
  convert (ratio_deriv d hau).rpow_const (Or.inr hb) using 1
  rw [he]
  ring

theorem regular_deriv (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hau : 0 < a + u)
    (hb : 1 ≤ b) :
    HasDerivAt (fun x ↦ regular D a x b) (n / a * drift D a u b) u := by
  have hl := (((hasDerivAt_id' u).const_add a).log hau.ne').const_mul ((n : ℝ) * b)
  have hs := HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ power_deriv (D i) hau hb)
  convert hl.add hs using 1
  · rfl
  rw [← Finset.mul_sum, drift]
  field_simp

theorem sum_term (D : Fin n → ℝ) (a u b : ℝ) :
    ∑ i, term a (D i) u b =
      n * log b + (b - 1) * (∑ i, log (D i + u)) - regular D a u b := by
  simp only [term, regular, Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum]
  ring

theorem interior_score (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a) (hau : 0 < a + u)
    (hb : 1 ≤ b) (hs : ∀ i, 0 < D i + u)
    (hm : IsMaxOn (fitLikelihood D) (heldLocationDomain a) (candidate a u b)) :
    (b - 1) * (∑ i, (D i + u)⁻¹) = n / a * drift D a u b := by
  have hu := (log_product D hau hb).mpr (fun i ↦ Or.inl (hs i))
  have hloc : IsLocalMax (fun x ↦ n * log b + (b - 1) * (∑ i, log (D i + x)) -
      regular D a x b) u := by
    have ht (i) : ∀ᶠ x in 𝓝 u, 0 < D i + x :=
      (continuousAt_const.add continuousAt_id).eventually (Ioi_mem_nhds (hs i))
    have ht' : ∀ᶠ x in 𝓝 u, 0 < a + x :=
      (continuousAt_const.add continuousAt_id).eventually (Ioi_mem_nhds hau)
    filter_upwards [eventually_all.mpr ht, ht'] with x hx hx'
    have hp := (log_product D hx' hb).mpr (fun i ↦ Or.inl (hx i))
    rw [← sum_term, ← sum_term, ← log_eq D hx' hb hp, ← log_eq D hau hb hu]
    exact strictMonoOn_log.monotoneOn hp hu (hm (candidate_mem hx' hb))
  have hl (i) : HasDerivAt (fun x ↦ log (D i + x)) (D i + u)⁻¹ u := by
    simpa only [one_div] using (((hasDerivAt_id' u).const_add (D i)).log (hs i).ne')
  have hsum := HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ hl i)
  exact sub_eq_zero.mp (hloc.hasDerivAt_eq_zero (((hsum.const_mul (b - 1)).const_add
    (n * log b)).sub (regular_deriv D hn ha hau hb)))

end Asymptotics.Endpoint.GEV.UnitLocation

end
