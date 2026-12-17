module

public import Asymptotics.Families.SkewTHalfChart
public import Asymptotics.Families.SkewTHalfGain

set_option linter.style.header false

/-! # Standardized Student objective controlled by hard-face regret

At the standardized sample minimum, any nuisance trial in the closed
Student chart can be realized as a physical hard fit. The additive
likelihood constant cancels, so its objective improvement is bounded
by the regret against the optimal hard fit.

## Deviations

The comparison assumes a hard maximizer. The competing fit need only
belong to the model. The chart discards its location and slant.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics.SkewTHalfObjective

open HalfStudentFiniteTruth (Q)
open HalfSkewStudentConfine (D truth)
open TwoPieceStudentRegular (V)
open Threshold (sampleMin)
open SkewTHalfChart SkewTHalfWin SkewTHalfHard SkewTHalfGain SkewTHalfRegret

local notation "U" => EuclideanSpace ℝ (Fin 3)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

theorem realize (hb : 0 < b) (p : U) (hp : p ∈ Face.StudentT.domain) :
    ∃ v ∈ D, chart b (p 0) v = p := by
  let v : V := WithLp.toLp 2 ![b * p 0, b * exp (p 1), 1, p 2]
  have hv : v ∈ D := ⟨mul_pos hb (exp_pos _), by norm_num [v], hp⟩
  refine ⟨v, hv, ?_⟩
  have h : log (b * exp (p 1) / b) = p 1 := by rw [mul_div_cancel_left₀ _ hb.ne', log_exp]
  ext i
  fin_cases i <;> simp [chart, v, h]

theorem upper (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t))
    {n : ℕ} (hn : 0 < n) (ω : Ω) {q r : V} (hq : q ∈ D) (hr : hardFit s n ω r)
    (p : U) (hp : p ∈ Face.StudentT.domain) (he : p 0 = sampleMin (unit hb ht s) n ω) :
    let x := fun i ↦ (unit hb ht s).obs i ω
    HalfTMin.objective n x p -
      HalfTMin.objective n x (chart b (sampleMin (unit hb ht s) n ω) q) ≤
      regret n (data s n ω) q r := by
  obtain ⟨v,hv,hp'⟩ := realize hb p hp
  rw [he] at hp'
  have H := (hard_optimum s hn ω hr).2.2.2 v hv
  have hu := sub_le_sub H (le_refl (hardLog n (data s n ω) q))
  rw [hard_eq hb ht s hn ω hv, hp', hard_eq hb ht s hn ω hq, add_sub_add_right_eq_sub] at hu
  dsimp only
  rw [regret, hard_eq hb ht s hn ω hq]
  exact hu.trans (le_max_right _ _)

theorem chart_near (hb : 0 < b) (t : ℝ) {r : ℝ} (hr : 0 < r) :
    ∃ d > (0 : ℝ), ∀ (m : ℝ) (q : V), |m| ≤ d → dist q (truth b t) < d →
      ‖chart b m q - (WithLp.toLp 2 ![0,0,t] : U)‖ ≤ r := by
  have hc : ContinuousAt (fun z : ℝ × V ↦ chart b z.1 z.2) (0, truth b t) := by
    unfold chart
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
    apply continuousAt_pi.mpr
    intro i
    fin_cases i <;> fun_prop (disch := first | exact div_ne_zero hb.ne' hb.ne' | positivity)
  obtain ⟨δ,hδ,hd⟩ := Metric.continuousAt_iff.mp hc r hr
  refine ⟨δ/2, half_pos hδ, fun m q hm hq ↦ ?_⟩
  have hdist : dist (m,q) ((0 : ℝ),truth b t) < δ := by
    rw [Prod.dist_eq, Real.dist_eq, sub_zero]
    exact max_lt (hm.trans_lt (half_lt_self hδ)) (hq.trans (half_lt_self hδ))
  have h := hd hdist
  have he : chart b 0 (truth b t) = (WithLp.toLp 2 ![0,0,t] : U) := by
    simp [chart, truth, hb.ne']
  rw [← he, ← dist_eq_norm]
  exact h.le

end Asymptotics.SkewTHalfObjective
