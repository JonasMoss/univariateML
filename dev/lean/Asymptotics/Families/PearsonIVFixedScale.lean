module

public import Asymptotics.Families.PearsonIVEnvelope
public import UnivariateML.Family.PearsonIVShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV attainment with a fixed positive scale

For a closed restriction at fixed scale, bounding the power on one
likelihood superlevel also bounds location and skew. The height controls
the width and the width controls the distance between the mode and the
location. Fatou's lemma excludes escape to the lower power threshold.

## Deviations

The reduction needs a nonempty sample and a feasible anchor. The power
bound is an explicit hypothesis here. It is immediate when power is
held and is proved for held skew and nonconstant data separately.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace FixedScale

variable {n : ℕ} {σ : ℝ} {p : V}

def value (x : Fin n → ℝ) (q : V) := ∑ i, L (x i) q

private def objective (x : Fin n → ℝ) (σ : ℝ) (q : V) :=
  Shape.objective (Shape.standardized x (q 0) σ) (q 2, q 3)

private theorem lower (x : Fin n → ℝ) (σ : ℝ) : LowerSemicontinuous (objective x σ) := by
  let T (u : V) (z : ℝ) := Shape.term (Shape.standardized x (u 0) σ) (u 2, u 3) z
  have hc (z : ℝ) : Continuous (fun u ↦ T u z) := by
    unfold T Shape.term Shape.gap Shape.average Shape.standardized tilt
    apply ENNReal.continuous_ofReal.comp
    fun_prop (disch := intro u; positivity)
  rw [lowerSemicontinuous_iff_isClosed_preimage]
  intro c
  apply IsSeqClosed.isClosed
  intro u v hu hv
  have he (z : ℝ) : liminf (fun j ↦ T (u j) z) atTop = T v z :=
    (((hc z).tendsto v).comp hv).liminf_eq
  change (∫⁻ z, T v z) ≤ c
  simp_rw [← he]
  refine (lintegral_liminf_le (f := fun j ↦ T (u j)) (fun j ↦
    Shape.term_measurable _ _)).trans ?_
  exact liminf_le_of_le (by isBoundedDefault) fun b hb ↦
    let ⟨j,hj⟩ := hb.exists
    hj.trans (hu j)

private theorem objective_eq (hn : 0 < n) (x : Fin n → ℝ) (hp : p ∈ proper)
    (hs : p 1 = σ) :
    objective x σ p = ENNReal.ofReal (exp (-(value x p / n) - log σ)) := by
  subst σ
  exact Shape.objective_log hn x (p 0) (p 1) (p := (p 2, p 3)) hp.2

private theorem ordered (hn : 0 < n) (x : Fin n → ℝ) (hp : p ∈ proper)
    (hs : p 1 = σ) {q : V} (hq : q ∈ proper) (ht : q 1 = σ) :
    objective x σ p ≤ objective x σ q ↔ value x q ≤ value x p := by
  rw [objective_eq hn x hp hs, objective_eq hn x hq ht,
    ENNReal.ofReal_le_ofReal_iff (exp_pos _).le, exp_le_exp, sub_le_sub_iff_right,
    neg_le_neg_iff, div_le_div_iff_of_pos_right (by positivity)]

private theorem level (hn : 0 < n) (x : Fin n → ℝ) {B : ℝ}
    (hp : p ∈ proper) (hb : B ≤ value x p) :
    width p ≤ exp (1 - B/n) ∧ |mode p| ≤ ‖x‖ + exp (-(B/n)) := by
  have hne : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  obtain ⟨i, _, hmax⟩ := Finset.exists_max_image Finset.univ (fun j ↦ L (x j) p)
    Finset.univ_nonempty
  have hle : B / n ≤ L (x i) p := by
    rw [div_le_iff₀' (by positivity)]
    refine hb.trans ?_
    simpa only [value, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] using
      (Finset.sum_le_sum hmax)
  have hw := width_pos hp
  constructor
  · rw [← log_le_iff_le_exp hw]
    linarith [height hp, peak hp (x i)]
  have hd : |x i - mode p| ≤ exp (-(B/n)) := by
    by_cases h : x i = mode p
    · rw [h, sub_self, abs_zero]
      exact (exp_pos _).le
    rw [← log_le_iff_le_exp (abs_pos.mpr (sub_ne_zero.mpr h))]
    linarith [distance hp h]
  have ht : |x i| ≤ ‖x‖ := by rw [← Real.norm_eq_abs]; exact norm_le_pi_norm x i
  convert (abs_add_le (x i) (-(x i - mode p))).trans (add_le_add ht
    ((abs_neg _).trans_le hd)) using 2
  ring

private theorem bounded (hn : 0 < n) (x : Fin n → ℝ) (B M : ℝ) (hs : 0 < σ) :
    ∃ R : ℝ, ∀ p ∈ proper, p 1 = σ → B ≤ value x p → p 2 ≤ M → ‖p‖ ≤ R := by
  let U := sqrt (2*M) * exp (1 - B/n)
  let R := ‖x‖ + exp (-(B/n)) + U
  let T := U * (2*M) / σ
  refine ⟨sqrt (R^2 + σ^2 + M^2 + T^2), fun p hp hs' hb hm ↦ ?_⟩
  obtain ⟨hw, ht⟩ := level hn x hp hb
  have hm' : 0 < p 2 := by linarith [hp.2]
  have hU : |mode p - p 0| ≤ U :=
    (loc_width hp).trans (mul_le_mul (sqrt_le_sqrt (by linarith)) hw
      (width_pos hp).le (sqrt_nonneg _))
  have hR : |p 0| ≤ R := by
    convert (abs_sub (mode p) (mode p - p 0)).trans (add_le_add ht hU) using 2
    ring
  have hT : |p 3| ≤ T := by
    have he : |mode p - p 0| = σ * |p 3| / (2*p 2) := by
      rw [mode, hs', sub_right_comm, sub_self, zero_sub, abs_neg, abs_div, abs_mul,
        abs_of_pos hs, abs_of_pos (by positivity : 0 < 2 * p 2)]
    rw [he, div_le_iff₀ (by positivity)] at hU
    unfold T
    rw [le_div_iff₀' hs]
    exact hU.trans (mul_le_mul_of_nonneg_left (by linarith) (by unfold U; positivity))
  apply le_sqrt_of_sq_le
  rw [EuclideanSpace.norm_sq_eq, Fin.sum_univ_four]
  simp only [Real.norm_eq_abs, sq_abs, hs']
  have hh := pow_le_pow_left₀ (abs_nonneg _) hR 2
  have hk := pow_le_pow_left₀ (abs_nonneg _) hT 2
  rw [sq_abs] at hh hk
  linarith [pow_le_pow_left₀ hm'.le hm 2]

/-- At fixed scale, it suffices to bound the power for fits no worse
than a single feasible point. This also covers closed side restrictions. -/
theorem attained (hn : 0 < n) (x : Fin n → ℝ) (hs : 0 < σ) {S : Set V}
    (hc : IsClosed S) (hf : ∀ q ∈ S, q 1 = σ) (hp : p ∈ proper ∩ S)
    {M : ℝ} (hm : ∀ q ∈ proper ∩ S, value x p ≤ value x q → q 2 ≤ M) :
    ∃ q ∈ proper ∩ S, IsMaxOn (value x) (proper ∩ S) q := by
  obtain ⟨R, hR⟩ := bounded hn x (value x p) M hs
  have he : objective x σ p < ∞ := by
    rw [objective_eq hn x hp.1 (hf p hp.2)]
    exact ENNReal.ofReal_lt_top
  let K := Metric.closedBall (0:V) R ∩ S
  have hK (q : V) (hq : q ∈ proper ∩ S) (h : value x p ≤ value x q) : q ∈ K := by
    refine ⟨?_, hq.2⟩
    rw [Metric.mem_closedBall, dist_zero_right]
    exact hR q hq.1 (hf q hq.2) h (hm q hq h)
  obtain ⟨q, hq, hmin⟩ := LowerSemicontinuousOn.exists_isMinOn ⟨p,hK p hp le_rfl⟩
    ((isCompact_closedBall _ _).inter_right hc) ((lower x σ).lowerSemicontinuousOn K)
  have hq' : q ∈ proper :=
    ⟨(hf q hq.2).symm ▸ hs, Shape.proper ((hmin (hK p hp le_rfl)).trans_lt he)⟩
  refine ⟨q, ⟨hq', hq.2⟩, fun z hz ↦ ?_⟩
  rcases le_total (value x p) (value x z) with h|h
  · exact (ordered hn x hq' (hf q hq.2) hz.1 (hf z hz.2)).mp (hmin (hK z hz h))
  exact h.trans ((ordered hn x hq' (hf q hq.2) hp.1 (hf p hp.2)).mp (hmin (hK p hp le_rfl)))

/-- Free location and skew, including constant samples. -/
theorem location_skew (hn : 0 < n) (x : Fin n → ℝ) (hs : 0 < σ)
    {m : ℝ} (hm : 1 / 2 < m) :
    ∃ q ∈ proper ∩ {q : V | q 1 = σ ∧ q 2 = m},
      IsMaxOn (value x) (proper ∩ {q : V | q 1 = σ ∧ q 2 = m}) q := by
  have hc (i : Fin 4) (a : ℝ) : IsClosed {q : V | q i = a} :=
    isClosed_eq (EuclideanSpace.proj i : V →L[ℝ] ℝ).continuous continuous_const
  exact attained hn x hs (p := !₂[0, σ, m, 0]) ((hc 1 σ).inter (hc 2 m))
    (fun _ h ↦ h.1) ⟨⟨hs,hm⟩,rfl,rfl⟩ (M := m) (fun _ h _ ↦ h.2.2.le)

/-- The same existence conclusion in scalar likelihood notation. -/
theorem location_skew_attained (hn : 0 < n) (x : Fin n → ℝ) (hs : 0 < σ)
    {m : ℝ} (hm : 1 / 2 < m) :
    ∃ μ ν, ∀ a b, logLik x a σ m b ≤ logLik x μ σ m ν := by
  obtain ⟨q, ⟨_, h1, h2⟩, hq⟩ := location_skew hn x hs hm
  refine ⟨q 0, q 3, fun a b ↦ ?_⟩
  have h := hq (show !₂[a, σ, m, b] ∈ proper ∩ {r : V | r 1 = σ ∧ r 2 = m} from
    ⟨⟨hs,hm⟩,rfl,rfl⟩)
  change logLik x a σ m b ≤ logLik x (q 0) (q 1) (q 2) (q 3) at h
  rwa [h1,h2] at h

end FixedScale

end
end Asymptotics.PearsonIV.Mixed
end
