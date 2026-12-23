module

public import Asymptotics.Families.FKMLFractionalResidual
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Localization and the two FKML likelihood equations

Use outward displacements in the two true gap units and the two shapes.
The same four coordinates determine both endpoint likelihood slices.
A local affinity deficit confines competitive fits to a log window.
A derivative bound and a nuisance comparison then give the joint limit.

## Deviations
The density envelopes, local affinity deficit and uniform score path
estimates are hypotheses. The estimator must be a competitive interior
fit in this neighborhood with both endpoint directions free.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.AffinityWindow Asymptotics.Endpoint

namespace Asymptotics.FKMLFractional

variable {t r C η D : ℝ}

/-- At fixed nuisance parameters integrate the power-corrected score along
the gap segment. Compare the nuisance parameters at the original gap. -/
def ScorePath (t r C η D g p h e : ℝ) : Prop :=
  let y := gap t r p
  let β := 1 / t - 1
  ∃ R : ℝ → ℝ, (∀ v ∈ uIcc (y + h) y, DifferentiableAt ℝ R v) ∧
    (∀ v ∈ uIcc (y + h) y, |deriv R v| ≤ (C * β * (1 - η)) * v ^ (η - 2)) ∧
    |e - (poleTerm t r p h + smoothTerm t r p) - (R (y + h) - R y)| ≤
      C * D * (g - β / y)

theorem path_bound {p h e g ρ : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hC : 0 < C) (hη : η ∈ Ioo (0 : ℝ) 1) (hh : |h| ≤ D)
    (hy : 0 < gap t r p) (hx : 0 < gap t r p + h)
    (hρ : 0 < ρ) (hu : ρ ≤ 1) (hp : ScorePath t r C η D g p h e) :
    |e - (poleTerm t r p h + smoothTerm t r p)| ≤
      C * ρ ^ η * |poleTerm t r p h - basePole t r p| +
      C * ρ ^ (η - 1) * D * g := by
  obtain ⟨R, hd, hb, he⟩ := hp
  let y := gap t r p
  let β := 1 / t - 1
  have hβ : 0 < β := sub_pos.mpr (exponent ht).1
  have hη' := sub_pos.mpr hη.2
  have hc := remainder_change (by positivity : 0 ≤ C * β * (1 - η))
    hη.1 hη.2 hρ hx hy hd hb
  rw [mul_div_cancel_right₀ _ hη'.ne', add_sub_cancel_left] at hc
  have he' := he.trans (le_mul_of_one_le_left ((abs_nonneg _).trans he)
    (Real.one_le_rpow_of_pos_of_le_one_of_nonpos hρ hu (sub_nonpos.mpr hη.2.le)))
  have hdiff : |poleTerm t r p h - basePole t r p| =
      β * |(y + h)⁻¹ - y⁻¹| := by
    unfold basePole poleTerm
    rw [add_zero, ← mul_sub, sub_sub_sub_cancel_right, abs_mul, abs_of_pos hβ]
  rw [hdiff]
  have h₀ := abs_add_le (e - (poleTerm t r p h + smoothTerm t r p) -
    (R (y + h) - R y)) (R (y + h) - R y)
  rw [sub_add_cancel] at h₀
  refine (h₀.trans (add_le_add he' hc)).trans ?_
  have hmul := div_le_div_of_nonneg_right
    (mul_le_mul_of_nonneg_left hh (show 0 ≤ C * β * ρ ^ (η - 1) by positivity)) hy.le
  unfold y β at *
  simp only [div_eq_mul_inv] at hmul ⊢
  linarith only [hmul]

abbrev Chart := (ℝ × ℝ) × ℝ × ℝ

def truth (t r : ℝ) : Chart := ((0, 0), t, r)

def flipSide (q : Chart) : Chart := (q.1.swap, q.2.swap)

def spanUnits (t r : ℝ) (q : Chart) := 1 + t / r + q.1.1 + t / r * q.1.2

def densityAt (t r p : ℝ) (q : Chart) :=
  let d := gap t r (inside p) + q.1.1
  let L := spanUnits t r q
  if 0 < d ∧ d < L then Real.exp (endpointLog q.2.1 q.2.2 L d 0) else 0

/-- A uniform, deterministic single-observation estimate on a neighborhood.
The scaling factor can match the fitted leading pole coefficient. -/
def PathEstimate (t r : ℝ) (S : Set Chart) :=
  ∃ C η : ℝ, 0 < C ∧ η ∈ Ioo (0 : ℝ) 1 ∧ ∃ G : ℝ → ℝ,
    Measurable G ∧ Integrable G unitLaw ∧ (∀ x, 0 ≤ G x) ∧
    ∀ q ∈ S, ∃ a : ℝ, ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      gap q.2.1 q.2.2 u =
        (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q →
      ScorePath t r C η ‖q - truth t r‖ (G p) p q.1.1 (endpointScore q.2.1 q.2.2 u * a)

def Slice (t r : ℝ) (p : ℕ → ℝ) (n : ℕ) (q : Chart) :=
  ∃ fit : Fit t r p n q.1.1, fit.a = q.2.1 ∧ fit.b = q.2.2 ∧ fit.L = spanUnits t r q

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {S : Set Chart}

theorem local_transfer (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) (hs : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hp : PathEstimate t r S) (Q : ℕ → Ω → Chart)
    {K : ℝ} (hK : 0 < K)
    (hl : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ S ∧
      ‖Q i.1 i.2 - truth t r‖ ≤ K * logWindow i.1 ∧
      Slice t r (fun j ↦ s.obs j i.2) i.1 (Q i.1 i.2)) :
    LocalFits t r s (fun n w ↦ (n : ℝ) ^ t * (Q n w).1.1) := by
  obtain ⟨C, η, hC, hη, G, hm, hi, hg, h⟩ := hp
  refine ⟨K, C, η, hK, hC, hη.1, G, hm, hi, hg, ?_⟩
  filter_upwards [hl, highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn
  obtain ⟨hq, hd, fit, ha, hb, hL⟩ := hi
  obtain ⟨a, he⟩ := h _ hq
  have hn' : (0 : ℝ) < i.1 := by exact_mod_cast hn
  rw [mul_div_cancel_left₀ _ (by positivity : (i.1 : ℝ) ^ t ≠ 0)]
  refine ⟨fit, a, ?_⟩
  intro j hj ρ hρ hu
  have hj' := fit.eqn j hj
  rw [ha, hb, hL] at hj'
  have hh : |(Q i.1 i.2).1.1| ≤ ‖Q i.1 i.2 - truth t r‖ := by
    simp [truth, Prod.norm_def, Real.norm_eq_abs]
  rw [ha, hb]
  refine (path_bound ht hC hη hh (fit.hi j hj).1 (fit.hi j hj).2 hρ hu
    (he _ (hs j i.2) _ (fit.hu j hj) hj')).trans ?_
  exact add_le_add le_rfl (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left hd (by positivity)) (hg _))

end Asymptotics.FKMLFractional
