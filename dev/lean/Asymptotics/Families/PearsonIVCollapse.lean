module

public import Asymptotics.Families.PearsonIVEnvelope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical scale limits in the Pearson IV family

At an observed center t the noncentral terms admit a continuous
expression through scale zero. The central term is maximized at
offset h = ν/(2m) when location is free and fixed at h = 0 when held.
Removing the log-scale slope leaves a finite attainable limit along
the corresponding linear path.

## Deviations

The analysis is at finite fixed shape parameters. A scale-zero
limit is only a comparison value outside the fitting domain.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Collapse

variable {n : ℕ} {x : Fin n → ℝ} {m ν t h μ σ y : ℝ}

def angle (d : ℝ) := if 0 < d then π/2 else -(π/2)

def central (m ν h : ℝ) := tilt m ν (-h) - log (normalizer m ν)

def remainder (t h m ν y μ σ : ℝ) :=
  if y ≠ t then
    -log (σ^2 + (y-μ)^2) * m - (angle (y-t) - arctan (σ / (y-μ))) * ν -
      log (normalizer m ν)
  else central m ν h

def smoothPart (x : Fin n → ℝ) (t h m ν μ σ : ℝ) :=
  ∑ i, remainder t h m ν (x i) μ σ

/-- Critical log likelihood at the excluded scale-zero point. -/
def face (x : Fin n → ℝ) (t h m ν : ℝ) := smoothPart x t h m ν t 0

theorem smooth_cont (x : Fin n → ℝ) (t h m ν : ℝ) :
    ContinuousAt (fun q : ℝ × ℝ ↦ smoothPart x t h m ν q.1 q.2) (t, 0) := by
  unfold smoothPart
  unfold ContinuousAt
  apply tendsto_finsetSum
  intro i _
  change ContinuousAt (fun q : ℝ × ℝ ↦ remainder t h m ν (x i) q.1 q.2) (t,0)
  by_cases he : x i = t
  · simp only [remainder, he, ne_eq, not_true_eq_false, ite_false]
    exact continuousAt_const
  have hne := sub_ne_zero.mpr he
  simp only [remainder, ite_eq_left he]
  fun_prop (disch := first | exact hne | positivity)

def near (x : Fin n → ℝ) (t μ : ℝ) :=
  ∀ i, x i ≠ t → 0 < (x i - t)*(x i - μ)

theorem eventually_near (x : Fin n → ℝ) (t : ℝ) :
    ∀ᶠ μ in 𝓝 t, near x t μ := by
  unfold near
  rw [eventually_all]
  intro i
  by_cases he : x i = t
  · exact .of_forall fun _ h ↦ (h he).elim
  have hc : Continuous (fun μ ↦ (x i - t)*(x i - μ)) := by fun_prop
  have hh := mul_self_pos.mpr (sub_ne_zero.mpr he)
  exact ((hc.tendsto t).eventually (eventually_gt_nhds hh)).mono fun _ h _ ↦ h

private theorem angle_eq (hs : 0 < σ) (ha : 0 < (y - t) * (y - μ)) :
    arctan ((y-μ)/σ) = angle (y-t) - arctan (σ/(y-μ)) := by
  rcases mul_pos_iff.mp ha with ⟨ht,hμ⟩|⟨ht,hμ⟩
  · have h := arctan_inv_of_pos (div_pos hs hμ)
    rwa [inv_div, ← show angle (y-t) = π/2 from ite_eq_left ht] at h
  have h := arctan_inv_of_neg (div_neg_of_pos_of_neg hs hμ)
  rwa [inv_div, ← show angle (y-t) = -(π/2) from ite_eq_right ht.not_gt] at h

theorem log_quadratic (hs : 0 < σ) (d : ℝ) :
    log (1 + (d/σ)^2) = log (σ^2 + d^2) - 2 * log σ := by
  rw [show 1 + (d/σ)^2 = (σ^2 + d^2)/σ^2 by field_simp, log_div (by positivity)
    (by positivity), log_pow, Nat.cast_ofNat]

private theorem split (hs : 0 < σ) (ha : y ≠ t → 0 < (y - t) * (y - μ)) :
    logDensity μ σ m ν y = remainder t ((μ - t) / σ) m ν y μ σ +
      (if y ≠ t then (1:ℝ) else 0) * (2*m*log σ) - log σ := by
  by_cases he : y = t
  · subst y
    simp only [logDensity, remainder, central, ne_eq, not_true_eq_false,
      ite_false, zero_mul, add_zero, ← neg_div, neg_sub]
    ring
  rw [logDensity, tilt, remainder, ite_eq_left he, ite_eq_left he,
    log_quadratic hs, angle_eq hs (ha he)]
  ring

theorem decompose (hs : 0 < σ) (ha : near x t μ) (m ν : ℝ) :
    logLik x μ σ m ν = smoothPart x t ((μ - t) / σ) m ν μ σ + margin x t m * log σ := by
  unfold logLik
  rw [Finset.sum_congr rfl (fun i _ ↦ split (m := m) (ν := ν) hs (ha i))]
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.sum_mul,
    Finset.sum_boole, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  unfold smoothPart margin
  ring

theorem central_max (hm : 1 / 2 < m) (ν h : ℝ) :
    central m ν h ≤ central m ν (ν/(2*m)) := by
  let q : V := !₂[0, 1, m, ν]
  have hq : q ∈ proper := ⟨one_pos, hm⟩
  simpa [central, H, L, mode, q, logDensity] using peak hq (-h)

theorem upper (hs : 0 < σ) (ha : near x t μ)
    (hc : central m ν ((μ - t) / σ) ≤ central m ν h) :
    logLik x μ σ m ν ≤ smoothPart x t h m ν μ σ + margin x t m * log σ := by
  rw [decompose hs ha]
  apply add_le_add_left
  apply Finset.sum_le_sum
  intro i _
  by_cases hi : x i = t
  · simpa [remainder, hi] using hc
  simp [remainder, hi]

theorem path_limit (he : margin x t m = 0) (h ν : ℝ) :
    Tendsto (fun σ ↦ logLik x (t + σ*h) σ m ν) (𝓝[>] 0)
      (𝓝 (face x t h m ν)) := by
  have ht : Tendsto (fun σ ↦ t + σ*h) (𝓝[>] 0) (𝓝 t) := by
    simpa using (show Continuous (fun σ ↦ t + σ*h) by fun_prop).continuousWithinAt
      (x := 0) (s := Ioi 0) |>.tendsto
  apply ((smooth_cont x t h m ν).tendsto.comp
    (ht.prodMk_nhds nhdsWithin_le_nhds)).congr'
  filter_upwards [self_mem_nhdsWithin, ht.eventually (eventually_near x t)] with σ hs ha
  have hs' : 0 < σ := hs
  rw [decompose hs' ha, he, zero_mul, add_zero, add_sub_cancel_left, mul_div_cancel_left₀ _ hs'.ne']
  rfl

end Collapse

end
end Asymptotics.PearsonIV.Mixed
end
