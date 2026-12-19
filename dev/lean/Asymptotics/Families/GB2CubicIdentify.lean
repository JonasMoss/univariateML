module

public import Asymptotics.Families.GB2CubicSigmoid
public import Asymptotics.Families.GB2CubicSharpGlobal
public import Asymptotics.Families.GB2NormalConfine
import all Asymptotics.Families.GB2NormalSlopeLimit
import all Asymptotics.Families.GB2NormalConfine
import all Asymptotics.Families.GB2PowerConfine

set_option linter.style.header false

/-! # Recovering the double Pareto corner from finite GB2 trials

Pointwise convergence of concave log densities gives slope convergence
away from the join. In reciprocal power and tail rate coordinates the
negative slope is a sigmoid. Its step limit forces convergence of all
four coordinates, including for sequences with unbounded shapes.

## Deviations

The observations are centered log excesses. The two rates are relative
to the strictly positive true rates.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Cubic
open GB2DoubleParetoEnvelope SgedSubunit LogConcaveFit
noncomputable section

variable {A B t : ℝ} {q : Triple}

def model (A B : ℝ) (q : Triple) (t y : ℝ) :=
  limitLog (A*q 1) (B*q 2) (q 0) y + ratio (A*q 1) (B*q 2) t (y-q 0)

theorem model_sum (A B : ℝ) (q : Triple) (t : ℝ) (n : ℕ) (x : ℕ → ℝ) :
    ∑ j ∈ Finset.range n, model A B q t (x j) = jointLog n x t (regular A B q) := rfl

@[simp] theorem model_zero (A B : ℝ) (q : Triple) :
    model A B q 0 = limitLog (A*q 1) (B*q 2) (q 0) := by
  ext y
  simp [model]

@[simp] theorem model_truth (A B : ℝ) : model A B center 0 = limitLog A B 0 := by
  rw [model_zero]
  simp [center]

theorem model_eq (hA : 0 < A) (hB : 0 < B) (hq : q ∈ fixedRateDomain) (ht : 0 < t) :
    model A B q t = GB2LogLaw.logDensity (q 0) t⁻¹ (A*q 1*t) (B*q 2*t) := by
  ext y
  have h := jointLog_smooth 1 (fun _ ↦ y) ht (p := regular A B q)
    ⟨mul_pos hA hq.1,mul_pos hB hq.2⟩
  rw [← model_sum] at h
  simpa [regular] using h

theorem model_closed (hA : 0 < A) (hB : 0 < B) (hq : q ∈ fixedRateDomain) (ht : 0 ≤ t) :
    GB2Normal.ClosedTrial univ (model A B q t) := by
  rcases ht.eq_or_lt with rfl|ht
  · rw [model_zero]
    exact Or.inr (Or.inl ⟨_,_,_,mul_pos hA hq.1,mul_pos hB hq.2,rfl,rfl⟩)
  let p : GB2.Parameter := !₂[t⁻¹,A*q 1*t,B*q 2*t,exp (q 0)]
  have hp : p ∈ GB2.domain := ⟨inv_pos.mpr ht,mul_pos (mul_pos hA hq.1) ht,
    mul_pos (mul_pos hB hq.2) ht,exp_pos _⟩
  rw [model_eq hA hB hq ht]
  have he : (fun y ↦ GB2.logDensity y p) =
      GB2LogLaw.logDensity (q 0) t⁻¹ (A*q 1*t) (B*q 2*t) := by
    change GB2LogLaw.logDensity (log (exp (q 0))) _ _ _ = _
    rw [log_exp]
    rfl
  exact he ▸ GB2Normal.closed_finite p hp

theorem closed_density {D : Set ℝ} {g : ℝ → ℝ} (hg : GB2Normal.ClosedTrial D g) :
    Density D g := by
  rcases hg with ⟨rfl,p,hp,rfl⟩|he
  · exact GB2Normal.trial_density hp
  obtain ⟨h₁,h₂,h₃,h₄,h₅⟩ := GB2Normal.escape_valid he
  exact ⟨h₁,h₂,h₃,h₄,h₅⟩

private theorem model_deriv (hA : 0 < A) (hB : 0 < B) (hq : q ∈ fixedRateDomain)
    (ht : 0 < t) (y : ℝ) :
    HasDerivAt (model A B q t) (-transition (q 0) t (A*q 1) (B*q 2) y) y := by
  rw [model_eq hA hB hq ht]
  convert LeftGB2ModeJets.jet1_spec (q 0) t⁻¹ (A*q 1*t) (B*q 2*t) y using 1
  unfold transition LeftGB2ModeJets.jet1 LeftGB2ModeJets.u
  rw [← div_eq_inv_mul]
  field_simp
  ring

theorem model_identified (hA : 0 < A) (hB : 0 < B) {q : ℕ → Triple} {t : ℕ → ℝ}
    (hq : ∀ n, q n ∈ fixedRateDomain) (ht : ∀ n, 0 < t n)
    (hl : ∀ y, Tendsto (fun n ↦ model A B (q n) (t n) y) atTop (𝓝 (limitLog A B 0 y))) :
    Tendsto q atTop (𝓝 center) ∧ Tendsto t atTop (𝓝 0) := by
  have hs (y b : ℝ) (hd : HasDerivAt (limitLog A B 0) b y) :=
    (GB2Normal.concave_slope_limit
      (fun n ↦ (closed_density (model_closed hA hB (hq n) (ht n).le)).concave)
      (fun n ↦ model_deriv hA hB (hq n) (ht n) y) hl hd).neg
  have h₁ (y : ℝ) (hy : y < 0) : HasDerivAt (limitLog A B 0) A y := by
    have he : limitLog A B 0 =ᶠ[𝓝 y] fun z ↦ log (A*B/(A+B)) + A*z := by
      filter_upwards [gt_mem_nhds hy] with z hz
      simp [limitLog,max_eq_right hz.le,max_eq_left (neg_nonneg.mpr hz.le)]
    exact (((hasDerivAt_id' y).const_mul A).const_add _ |>.congr_of_eventuallyEq he) |>.congr_deriv
      (by simp)
  have h₂ (y : ℝ) (hy : 0 < y) : HasDerivAt (limitLog A B 0) (-B) y := by
    have he : limitLog A B 0 =ᶠ[𝓝 y] fun z ↦ log (A*B/(A+B)) - B*z := by
      filter_upwards [lt_mem_nhds hy] with z hz
      simp [limitLog,max_eq_left hz.le,max_eq_right (neg_nonpos.mpr hz.le)]
    simpa using (((hasDerivAt_id' y).const_mul B).const_sub _).congr_of_eventuallyEq he
  obtain ⟨hL,hR,hm,hu⟩ := transition_limit (m := fun i ↦ q i 0) (add_pos hA hB)
    (fun i ↦ add_pos (mul_pos hA (hq i).1) (mul_pos hB (hq i).2)) ht
    (fun y hy ↦ by simpa using hs y _ (h₁ y hy))
    (fun y hy ↦ by simpa using hs y _ (h₂ y hy))
  refine ⟨?_,hu⟩
  have hπ : Tendsto (fun i ↦ (q i).ofLp) atTop (𝓝 center.ofLp) := by
    apply tendsto_pi_nhds.mpr
    intro i
    fin_cases i
    · exact hm
    · simpa [center,hA.ne'] using hL.div_const A
    · simpa [center,hB.ne'] using hR.div_const B
  exact ((PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).tendsto _).comp hπ

end
end Asymptotics.GB2Cubic
end
