module

public import Asymptotics.Families.GenBetaGammaDensity
public import Asymptotics.Families.GenBetaGammaExist
public import Asymptotics.Families.GenBetaMovingConsistency

set_option linter.style.header false

/-! # Approaching gamma trials by finite generalized beta parameters

Hold the gamma shape and the adjusted rate fixed while taking the
squared power to zero. Continuity of the normalized local likelihood
at this gamma law yields one sequence for every positive observation.

## Deviations

The assertion is pointwise on the positive half-line. The chart origin
can differ from the gamma law being approximated.
-/

@[expose] public section
open Real Set Filter Topology ProbabilityTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open GenBetaGammaScore (V)
open GenBetaPowerLocal (positiveDomain)
open GenBetaMoving (logKernel)

theorem gamma_approx_shape (q r : ℝ) {s t : ℝ} (hs : 0 < s) (ht : 0 < t) :
    ∃ v : ℕ → V, (∀ n, v n ∈ positiveDomain) ∧ (∀ n, v n 2 = s) ∧
      Tendsto (fun n ↦ fromFinite q r (v n)) atTop (𝓝 (fromGamma q r s t)) ∧
      ∀ y > 0, Tendsto (fun n ↦ logKernel (v n) y) atTop (𝓝 (log (gammaPDFReal s t y))) := by
  obtain ⟨R, hR, hc⟩ := ell_continuous_local hs ht
  obtain ⟨ρ, hρ, hd⟩ := small_ball hs ht
  let e := EuclideanSpace.basisFun (Fin 3) ℝ 2
  let u (n : ℕ) : ℝ := min R ρ * (1 / ((n : ℝ) + 1))
  let h (n : ℕ) : V := u n • e
  have hu (n : ℕ) : 0 < u n := by unfold u; positivity
  have huu (n : ℕ) : u n ≤ min R ρ := by
    exact mul_le_of_le_one_right (by positivity) ((div_le_one (by positivity)).mpr (by simp))
  have hh (n : ℕ) : 0 < h n 2 := by simpa [h, e] using hu n
  have hnorm (n : ℕ) : ‖h n‖ ≤ min R ρ := by
    simpa [h, e, norm_smul, abs_of_pos (hu n)] using huu n
  have hmem (n : ℕ) : h n ∈ trialDomain s t :=
    hd ⟨by simpa using (hnorm n).trans (min_le_right _ _), (hh n).le⟩
  have hlocal (n : ℕ) : h n ∈ Metric.closedBall 0 R ∩ space :=
    ⟨by simpa using (hnorm n).trans (min_le_left _ _), (hh n).le⟩
  have hu0 : Tendsto u atTop (𝓝 0) := by
    simpa [u] using (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).const_mul (min R ρ)
  have hh0 : Tendsto h atTop (𝓝 0) := by simpa [h] using hu0.smul_const e
  let v (n : ℕ) := trialParam s t (h n)
  have hv (n : ℕ) : v n ∈ positiveDomain :=
    trialParam_mem (hh n) (hmem n).2.1 (hmem n).2.2
  refine ⟨v, hv, fun n ↦ by simp [v, trialParam, h, e], ?_, ?_⟩
  · have he (n : ℕ) : fromFinite q r (v n) = fromGamma q r s t + h n := by
      have ha := fromFinite_trialParam s t (hh n)
      change fromFinite s t (v n) = h n at ha
      rw [← ha]
      ext i
      fin_cases i <;> simp [fromGamma, fromFinite]
    simp_rw [he]
    simpa using hh0.const_add (fromGamma q r s t)
  intro y hy
  have hz : (0 : V) ∈ Metric.closedBall 0 R ∩ space :=
    ⟨Metric.mem_closedBall_self hR.le, by simp [space]⟩
  have hl := (hc y 0 hz).tendsto.comp
    (tendsto_nhdsWithin_iff.mpr ⟨hh0, Eventually.of_forall hlocal⟩)
  rw [ell_zero hs ht] at hl
  have ha := hl.add_const (log (gammaPDFReal s t y))
  rw [zero_add] at ha
  refine ha.congr (fun n ↦ ?_)
  simp only [Function.comp_apply, ell_eq hs ht (hmem n).1 (hmem n).2.1 (hmem n).2.2 hy,
    sub_add_cancel, trialLog, ite_eq_right (hh n).ne', GenBetaSuperunitShape.physicalLog_eq _ hy]
  rfl

theorem gamma_approx (q r : ℝ) {s t : ℝ} (hs : 0 < s) (ht : 0 < t) :
    ∃ v : ℕ → V, (∀ n, v n ∈ positiveDomain) ∧
      Tendsto (fun n ↦ fromFinite q r (v n)) atTop (𝓝 (fromGamma q r s t)) ∧
      ∀ y > 0, Tendsto (fun n ↦ logKernel (v n) y) atTop (𝓝 (log (gammaPDFReal s t y))) := by
  obtain ⟨v, hv, _, hh, hl⟩ := gamma_approx_shape q r hs ht
  exact ⟨v, hv, hh, hl⟩

end
end Asymptotics.GenBetaGamma
end
