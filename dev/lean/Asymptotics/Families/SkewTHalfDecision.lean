module

public import Asymptotics.Families.SkewTHalfApprox
public import Asymptotics.Families.SkewTHalfPin
public import Asymptotics.Families.SkewTHalfDecisionBound
public import Asymptotics.Families.SkewTHalfSign
public import Asymptotics.Families.SkewTHalfPinLaw

set_option linter.style.header false

/-! # Exact selection by the closed skew-Student likelihood

At either endpoint of the inverse-df interval the projected score gives
an exact contact decision away from a vanishing score margin. A small
cost of fixing the inverse degrees of freedom at the endpoint controls
the directional likelihood comparison even at arbitrarily small
nonzero distances from the endpoint.

## Deviations

The decision concerns an exact global maximizing sequence with
probability tending to one. The truth is on the half-Student face at
inverse degrees of freedom zero or one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfDecision
open HalfStudentFiniteTruth (Q)
open HalfSkewStudentConfine (D)
open TwoPieceStudentRegular (V)
open Threshold (sampleMin)
open Face (highProbability highProbability_atTop)
open SkewTHalfApprox SkewTHalfPin SkewTHalfDecisionBound
open SkewTHalfProxy SkewTHalfAttainment SkewTHalfChart
open SkewTHalfMidpoint (scale)
open SkewTHalfGradient (θ)
open SkewTHalfCone (proj)
open SkewTHalfWin (data)

local notation "U" => EuclideanSpace ℝ (Fin 3)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t δ : ℝ} {n : ℕ}

private theorem scaled_bound {B : ℝ} {p : U} {z : ℝ × ℝ}
    (hn : 0 < n) (hm : (n : ℝ) * |p 0| ≤ B) (hz : ‖z‖ ≤ B)
    (hp : ‖scale (sqrt n) t p - z‖ < 1) :
    sqrt n * ‖p - θ t‖ ≤ 3 * (B+1) := by
  have hn' : 1 ≤ (n : ℝ) := by exact_mod_cast hn
  have hs : sqrt n ≤ (n : ℝ) := sqrt_le_iff.mpr ⟨by positivity, by nlinarith⟩
  have hm' := (mul_le_mul_of_nonneg_right hs (abs_nonneg _)).trans hm
  have h : ‖scale (sqrt n) t p‖ ≤ B+1 :=
    (norm_le_norm_sub_add _ z).trans (by linarith)
  rw [Prod.norm_def, max_le_iff, norm_eq_abs, norm_eq_abs] at h
  simp only [scale,abs_mul,abs_of_nonneg (sqrt_nonneg _)] at h
  have h₀ : sqrt n * |p 0 - θ t 0| ≤ B+1 := by
    change sqrt n * |p 0 - 0| ≤ _
    rw [sub_zero]
    linarith
  have h₁ : sqrt n * |p 1 - θ t 1| ≤ B+1 := by
    change sqrt n * |p 1 - 0| ≤ _
    rw [sub_zero]
    exact h.1
  have h₂ : sqrt n * |p 2 - θ t 2| ≤ B+1 := h.2
  have hu := MidpointRegret.bound (p := p) (a := p) (θ := θ t)
    (left_mem_Icc.mpr zero_le_one) (sqrt_nonneg _) rfl h₀ h₁ h₂
  simpa only [zero_smul, add_zero, sub_self, mul_zero, abs_zero] using hu

/-- In standardized coordinates the hard log likelihood improvement has
exactly the same units as the product of cost and scaled displacement. -/
theorem pin_bound (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t))
    (hn : 0 < n) (ω : Ω) {q : V} (hq : q ∈ D) (hc : ‖cost t n (data s n ω) q‖ < δ) :
    let x := fun i ↦ (unit hb ht s).obs i ω
    let p := chart b (sampleMin (unit hb ht s) n ω) q
    let a : U := WithLp.toLp 2 ![p 0,p 1,t]
    HalfTMin.objective n x a - HalfTMin.objective n x p ≤ δ * (sqrt n * |p 2-t|) := by
  let m := sampleMin (unit hb ht s) n ω
  change HalfTMin.objective n _ (chart b m (pin t q)) -
    HalfTMin.objective n _ (chart b m q) ≤ δ * (sqrt n * |q 3-t|)
  by_cases he : q 3 = t
  · have h : pin t q = q := by
      ext i
      fin_cases i <;> simp [pin, he]
    rw [h, he, sub_self, sub_self, abs_zero, mul_zero, mul_zero]
  have hd : 0 < sqrt n * |q 3 - t| := mul_pos (by positivity)
    (abs_pos.mpr (sub_ne_zero.mpr he))
  have hh := (div_lt_iff₀ hd).mp ((le_abs_self _).trans_lt
    (show |cost t n (data s n ω) q| < δ from hc))
  have h := (le_max_right _ _).trans hh.le
  rw [hard_eq hb ht s hn ω (pin_mem ht hq), hard_eq hb ht s hn ω hq,
    add_sub_add_right_eq_sub] at h
  exact h

variable [IsProbabilityMeasure P]

theorem agree_of_cost (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hface : t ∈ ({0,1} : Set ℝ)) (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (hc : TendstoInMeasure P (fun n ω ↦ cost t n (data s n ω) (m.estimate n ω))
      atTop (fun _ ↦ 0))
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ w in highProbability P, ε < |eff t (raw s w.1 w.2)| →
      (m.estimate w.1 w.2 3 = t ↔ contact t (raw s w.1 w.2)) := by
  apply truncate (tight hb ht s m hf)
  intro B hB
  obtain ⟨δ,hd,hctrl⟩ := decision hface (show 0 < 3 * (B+1) by positivity) hε
  obtain ⟨r,hr,hacc⟩ := accurate_event hb ht s hd
  have ha := small (approx hb ht s m hf) (lt_min hd zero_lt_one)
  filter_upwards [near hb ht s m hf hr, hacc, ha, small hc hd,
    highProbability_atTop P (eventually_gt_atTop 0)] with w hp hg hclose hcost hn
  intro htail he
  rw [Prod.norm_def, max_le_iff, norm_eq_abs, abs_mul, abs_of_nonneg (Nat.cast_nonneg _)] at htail
  let p := chart b (sampleMin (unit hb ht s) w.1 w.2) (m.estimate w.1 w.2)
  have hbound := scaled_bound (p := p) (t := t) hn htail.1 htail.2 (lt_min_iff.mp hclose).2
  exact hctrl (p := p) hn hp.1.2.2 hp.2 hbound hg (lt_min_iff.mp hclose).1.le he
    (pin_bound hb ht s hn w.2 hp.1 hcost)

theorem agree (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hface : t ∈ ({0,1} : Set ℝ)) (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    ∀ᶠ w in highProbability P, m.estimate w.1 w.2 3 = t ↔ contact t (raw s w.1 w.2) := by
  apply SkewTHalfSign.margin hb ht s m hf
    (fun n ω ↦ m.estimate n ω 3 = t ↔ contact t (raw s n ω))
  exact fun _ hε ↦ agree_of_cost hb ht hface s m hf
    (SkewTHalfPinLaw.vanishes hb ht hface s m hf) hε

end Asymptotics.SkewTHalfDecision
