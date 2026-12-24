module

public import Asymptotics.Families.FKMLJointGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform bound on the nonlinear FKML likelihood correction

Integrate the normalized score comparison on each of the two coordinate
segments. Monotonicity bounds all intermediate reciprocal changes by the
terminal one, without a deterministic lower bound on fitted clearance.

## Deviations
This is a deterministic bound at fixed shapes on the strict support.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory
namespace Asymptotics.FKMLFractional

variable {t r p h k ρ x : ℝ}

namespace Gain

/-- One set of constants works for all feasible displacements in the box
and every intermediate cutoff. -/
structure Control (t r : ℝ) where
  ε : ℝ
  C : ℝ
  η : ℝ
  G : ℝ → ℝ
  ε_pos : 0 < ε
  C_pos : 0 < C
  η_mem : η ∈ Ioo (0 : ℝ) 1
  measurable : Measurable G
  integrable : Integrable G unitLaw
  nonneg : ∀ p, 0 ≤ G p
  bound : ∀ {p h k ρ : ℝ}, p ∈ Ioo (0 : ℝ) 1 →
    0 < gap t r p + h → 0 < gap r t (1-p) + k →
    max |h| |k| < ε → ρ ∈ Ioc (0 : ℝ) 1 →
    |correction t r p k h| ≤
      (C * ρ ^ η * |poleTerm t r p h - basePole t r p| +
        C * ρ ^ (η-1) * max |h| |k| * G p) * |h|

private theorem segment (hy : 0 < gap t r p) (hh : 0 < gap t r p + h)
    (hx : x ∈ uIcc 0 h) :
    0 < gap t r p + x ∧ |x| ≤ |h| := by
  rcases le_total 0 h with h0 | h0
  · rw [uIcc_of_le h0] at hx
    rw [abs_of_nonneg h0,abs_of_nonneg hx.1]
    exact ⟨add_pos_of_pos_of_nonneg hy hx.1,hx.2⟩
  · rw [uIcc_of_ge h0] at hx
    rw [abs_of_nonpos h0,abs_of_nonpos hx.2]
    exact ⟨hh.trans_le (by linarith [hx.1]),neg_le_neg hx.1⟩

private theorem pole_mono (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hy : 0 < gap t r p) (hh : 0 < gap t r p + h) (hx : x ∈ uIcc 0 h) :
    |poleTerm t r p x - basePole t r p| ≤ |poleTerm t r p h - basePole t r p| := by
  have hx' := (segment hy hh hx).1
  have ha {a b : ℝ} (hab : a ≤ b) (ha : 0 < gap t r p + a) :
      poleTerm t r p b ≤ poleTerm t r p a :=
    mul_le_mul_of_nonneg_left (sub_le_sub (inv_anti₀ ha (by linarith)) le_rfl)
      (sub_nonneg.mpr (exponent ht).1.le)
  have h0 : 0 < gap t r p + 0 := by simpa
  unfold basePole
  rcases le_total 0 h with hs | hs
  · rw [uIcc_of_le hs] at hx
    rw [abs_of_nonpos (sub_nonpos.mpr (ha hx.1 h0)),abs_of_nonpos (sub_nonpos.mpr (ha hs h0))]
    linarith [ha hx.2 hx']
  · rw [uIcc_of_ge hs] at hx
    rw [abs_of_nonneg (sub_nonneg.mpr (ha hx.2 hx')),abs_of_nonneg (sub_nonneg.mpr (ha hs hh))]
    linarith [ha hx.1 hh]

theorem control_exists (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    Nonempty (Control t r) := by
  obtain ⟨a,ha,ε,hε,hS⟩ := Path.ball ht hr
  obtain ⟨C,η,hC,hη,G,hm,hi,hg,hs⟩ := Path.assembly_scaled ht hr ha hS
    (Path.path_compare_near ht hr ha) (Path.path_compare_far ht hr ha)
  refine ⟨⟨ε,C,η,G,hε,hC,hη,hm,hi,hg,?_⟩⟩
  intro p h k ρ hp hh hk hbox hρ
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hy := (gap_inside ht0 hr0 hp).1
  have hb := sub_pos.mpr (exponent ht).1
  have hρ0 := hρ.1
  let B := C * ρ ^ η * |poleTerm t r p h - basePole t r p| +
    C * ρ ^ (η-1) * max |h| |k| * G p
  have hd (x : ℝ) (hx : x ∈ uIcc 0 h) :
      DifferentiableAt ℝ (correction t r p k) x ∧ ‖deriv (correction t r p k) x‖ ≤ B := by
    obtain ⟨hx0,hx1⟩ := segment hy hh hx
    obtain ⟨u,hu,he⟩ := trial ht0 hr0 hx0 hk
    have hd := correction_deriv ht0 hr0 hp hx0 hk hu he
    refine ⟨hd.differentiableAt,?_⟩
    rw [hd.deriv,Real.norm_eq_abs]
    let q : Chart := ((x,k),t,r)
    have hnorm : ‖q - truth t r‖ = max |x| |k| := by
      simp [q,truth,Prod.norm_def,Real.norm_eq_abs]
    have hd' : ‖q - truth t r‖ ≤ max |h| |k| := by
      rw [hnorm]
      exact max_le_max hx1 le_rfl
    have hq : q ∈ Metric.ball (truth t r) ε := by
      rw [Metric.mem_ball,dist_eq_norm]
      exact hd'.trans_lt hbox
    have hl : spanUnits t r q = span t r k x := by
      simp only [spanUnits,q,span]
      ring
    have he' : gap q.2.1 q.2.2 u =
        (1 + q.2.1 / q.2.2) * (gap t r p + q.1.1) / spanUnits t r q := by
      rw [hl]
      exact he
    have hpath := hs q hq p hp u hu he'
    have heq : endpointScore q.2.1 q.2.2 u * ((1/t-1) / (spanUnits t r q * (1/q.2.1-1))) =
        endpointScore t r u / span t r k x := by
      rw [hl]
      change endpointScore t r u * ((1/t-1)/(span t r k x * (1/t-1))) = _
      rw [show (1/t-1)/(span t r k x * (1/t-1)) = (span t r k x)⁻¹ by
        rw [mul_comm,← div_div,div_self hb.ne',one_div],div_eq_mul_inv]
    rw [heq] at hpath
    have hm' : |x| ≤ ‖q - truth t r‖ := by rw [hnorm]; exact le_max_left _ _
    apply (path_bound ht hC hη hm' hy hx0 hρ.1 hρ.2 hpath).trans
    exact add_le_add
      (mul_le_mul_of_nonneg_left (pole_mono ht hy hh hx) (by positivity))
      (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hd' (by positivity)) (hg p))
  have hmv := (convex_uIcc (𝕜 := ℝ) 0 h).norm_image_sub_le_of_norm_deriv_le
    (fun x hx ↦ (hd x hx).1) (fun x hx ↦ (hd x hx).2) left_mem_uIcc right_mem_uIcc
  have hz : correction t r p k 0 = 0 := by simp [correction,centeredGain]
  rwa [hz,sub_zero,sub_zero,Real.norm_eq_abs,Real.norm_eq_abs] at hmv

def Control.cost (A : Control t r) (p h k ρ : ℝ) :=
  (A.C * ρ ^ A.η * |poleTerm t r p h - basePole t r p| +
    A.C * ρ ^ (A.η-1) * max |h| |k| * A.G p) * |h|

end Gain

/-- The interaction between endpoints enters the regular bound through
the larger absolute displacement. The two cutoffs can be chosen independently. -/
theorem gain_bound {σ : ℝ} (ht : 0 < t) (hr : 0 < r)
    (A : Gain.Control t r) (B : Gain.Control r t) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hh : 0 < gap t r p + h) (hk : 0 < gap r t (1 - p) + k)
    (hbox : max |h| |k| < min A.ε B.ε)
    (hρ : ρ ∈ Ioc (0 : ℝ) 1) (hσ : σ ∈ Ioc (0 : ℝ) 1) :
    |fixedGain t r p h k - (centeredGain t r p h + centeredGain r t (1-p) k) -
      (h * smoothTerm t r p + k * smoothTerm r t (1-p))| ≤
      A.cost p h 0 ρ + B.cost (1-p) k h σ := by
  have hp' : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩
  have hz : 0 < gap r t (1-p) + 0 := by simpa using (gap_inside hr ht hp').1
  have hbox' : max |h| |(0:ℝ)| < A.ε := by
    rw [abs_zero,max_eq_left (abs_nonneg _)]
    exact (le_max_left _ _).trans_lt (lt_min_iff.mp hbox).1
  have hbox'' : max |k| |h| < B.ε := by rw [max_comm]; exact (lt_min_iff.mp hbox).2
  have hy : 0 < gap t r (1-(1-p)) + h := by simpa using hh
  rw [gain_decomposition ht hr hp hh hk,add_assoc,add_sub_cancel_left,add_sub_cancel_left]
  exact (abs_add_le _ _).trans (add_le_add (A.bound hp hh hz hbox' hρ)
    (B.bound hp' hk hy hbox'' hσ))

end Asymptotics.FKMLFractional
