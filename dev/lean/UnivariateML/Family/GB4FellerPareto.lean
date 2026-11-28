module

public import UnivariateML.Family.GB4Criterion
public import UnivariateML.Family.GT3FellerPareto

set_option linter.style.header false

/-! Held-threshold Feller–Pareto with all remaining parameters free. -/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.GB4FellerPareto

open GB4Failure

noncomputable section

def logExcess {n : ℕ} (x : Fin n → ℝ) (threshold : ℝ) : Fin n → ℝ :=
  fun i ↦ log (x i - threshold)

def jacobian {n : ℕ} (x : Fin n → ℝ) (threshold : ℝ) : ℝ :=
  (∑ i, logExcess x threshold i) / n

def physicalObjective {n : ℕ} (x : Fin n → ℝ) (threshold : ℝ) (z : Param) : ℝ :=
  ShapeFacesFellerPareto.logLikelihood x threshold z.2.1 (exp z.1) (z.2.2.1, z.2.2.2) / n

/-- Mean physical log likelihood is the GB2 log-excess objective shifted
by a constant common to all parameters. -/
theorem physical_chart {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (z : Param) :
    physicalObjective x threshold z = objective (logExcess x threshold) z - jacobian x threshold := by
  have h := GT3FellerPareto.likelihood_chart hx z.1 z.2.1 z.2.2.1 z.2.2.2
  exact eq_sub_iff_add_eq.mpr (by simpa only [physicalObjective, jacobian, objective,
    logDensity, logExcess, add_div] using congrArg (fun t : ℝ ↦ t / n) h)

private theorem nonconstant_log_excess {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (hne : ∃ i j, x i ≠ x j) :
    ∃ i j, logExcess x threshold i ≠ logExcess x threshold j := by
  obtain ⟨i, j, hij⟩ := hne
  refine ⟨i, j, fun h ↦ hij ?_⟩
  have he := congrArg exp h
  simp only [logExcess, exp_log (sub_pos.mpr (hx i)), exp_log (sub_pos.mpr (hx j))] at he
  linarith only [he]

/-- Constant positive excesses concentrate with unbounded physical
likelihood. Every positive nonconstant escape has a supported log-excess
face trace. The joint physical height includes the sample Jacobian and
the full face height can be reached at all ties. -/
theorem min_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (hx : ∀ i, threshold < x i) :
    let y := logExcess x threshold
    let F := physicalObjective x threshold
    let J := jacobian x threshold
    ((∀ i, x i = x ⟨0, hn⟩) →
      (∀ c, ∃ z ∈ Domain, c < F z) ∧
      ∀ z : ℕ → Param, (∀ j, z j ∈ Domain) →
        Tendsto (fun j ↦ F (z j)) atTop atTop → Concentrates z (y ⟨0, hn⟩)) ∧
    ((∃ i j, x i ≠ x j) → ∀ c (z : ℕ → Param), (∀ j, z j ∈ Domain) →
      (∀ j, c ≤ F (z j)) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ b ∈ Domain, Tendsto (z ∘ φ) atTop (𝓝 b)) ∨
         ∃ f : Face, f.supported y ∧ ∃ θ, f.contactFactor θ ∧
            (∀ i, 0 < f.trace θ (y i) ∧
              Tendsto (fun j ↦ exp (logDensity (z (φ j)) (y i))) atTop
                (𝓝 (f.trace θ (y i)))) ∧
            ∃ h ≤ f.height y - J, Tendsto (fun j ↦ F (z (φ j))) atTop (𝓝 h))) ∧
    ∀ f : Face, f.supported y →
      ∃ z : ℕ → Param, (∀ j, z j ∈ Domain) ∧ Tendsto (escapeSize ∘ z) atTop atTop ∧
        (∀ i, Tendsto (fun j ↦ exp (logDensity (z j) (y i))) atTop
          (𝓝 (f.trace 1 (y i)))) ∧
        Tendsto (fun j ↦ F (z j)) atTop (𝓝 (f.height y - J)) := by
  intro y F J
  have he (z : Param) : F z = objective y z - J := physical_chart hx z
  have ht (z : ℕ → Param) {h : ℝ}
      (hl : Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 h)) :
      Tendsto (fun j ↦ F (z j)) atTop (𝓝 (h - J)) :=
    (hl.sub_const J).congr (fun j ↦ (he _).symm)
  refine ⟨?_, ?_, ?_⟩
  · intro hc
    have hy (i : Fin n) : y i = y ⟨0, hn⟩ := by simp [y, logExcess, hc i]
    constructor
    · intro c
      obtain ⟨z, hz, hl⟩ := constant_unbounded hn y _ hy (c + J)
      exact ⟨z, hz, by rw [he]; linarith only [hl]⟩
    · intro z hz hzL
      apply constant_concentration hn y _ hy z hz
      apply (tendsto_atTop_add_const_right atTop J hzL).congr
      intro j
      rw [he, sub_add_cancel]
  · intro hne c z hz hlevel
    have hlev (j : ℕ) : c + J ≤ objective y (z j) := by
      have h := hlevel j
      rw [he] at h
      linarith only [h]
    obtain ⟨φ, hφ, hcase⟩ :=
      superlevel_exhaustion hn y (nonconstant_log_excess hx hne) (c + J) z hz hlev
    refine ⟨φ, hφ, ?_⟩
    rcases hcase with h | ⟨f, hf, θ, hθ, hfL⟩
    · exact Or.inl h
    · obtain ⟨h, hh, hl⟩ := sample_trace_height hn y (z := z ∘ φ) hf hθ hfL
      exact Or.inr ⟨f, hf, θ, hθ, hfL, h - J, sub_le_sub_right hh _, ht (z ∘ φ) hl⟩
  · intro f hf
    obtain ⟨z, hz, hesc, htrace, hl⟩ := full_face_reachable y f hf
    exact ⟨z, hz, hesc, htrace, ht z hl⟩

/-- Attainment for held-threshold Feller–Pareto is equivalent to a finite
stationary physical likelihood at least as high as the greatest shifted
face height. Constants are unbounded. -/
theorem min_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (hx : ∀ i, threshold < x i) :
    let y := logExcess x threshold
    let F := physicalObjective x threshold
    let J := jacobian x threshold
    ((∀ i, x i = x ⟨0, hn⟩) → ∀ c, ∃ z ∈ Domain, c < F z) ∧
    ((∃ i j, x i ≠ x j) → ∃ B, GB4Criterion.GreatestFaceHeight y (B + J) ∧
      ((∃ z ∈ Domain, IsMaxOn F Domain z) ↔
        ∃ z ∈ Domain, fderiv ℝ F z = 0 ∧ B ≤ F z)) := by
  intro y F J
  have he (z : Param) : F z = objective y z - J := physical_chart hx z
  have heF : F = fun z ↦ objective y z - J := funext he
  have hd (z : Param) : fderiv ℝ F z = fderiv ℝ (objective y) z := by
    rw [heF, fderiv_sub_const]
  have hm (z : Param) : IsMaxOn F Domain z ↔ IsMaxOn (objective y) Domain z := by
    constructor
    · intro h w hw
      have hle : F w ≤ F z := h hw
      rw [he w, he z] at hle
      change objective y w ≤ objective y z
      linarith only [hle]
    · intro h w hw
      change F w ≤ F z
      rw [he w, he z]
      exact sub_le_sub_right (h hw) J
  refine ⟨fun hc ↦ ((min_failure hn x threshold hx).1 hc).1, fun hne ↦ ?_⟩
  have hy := nonconstant_log_excess hx hne
  obtain ⟨B, hB⟩ := GB4Criterion.greatest_face_height hn y hy
  have hcrit := GB4Criterion.stationary_criterion hn y hy hB
  refine ⟨B - J, by rwa [sub_add_cancel], ?_⟩
  constructor
  · rintro ⟨z, hz, hmax⟩
    obtain ⟨w, hw, hstat, hheight⟩ := hcrit.mp ⟨z, hz, (hm z).mp hmax⟩
    exact ⟨w, hw, (hd w).trans hstat, by rw [he w]; exact sub_le_sub_right hheight J⟩
  · rintro ⟨z, hz, hstat, hheight⟩
    rw [hd z] at hstat
    rw [he z] at hheight
    obtain ⟨w, hw, hmax⟩ := hcrit.mpr ⟨z, hz, hstat, by linarith only [hheight]⟩
    exact ⟨w, hw, (hm w).mpr hmax⟩

end
end UnivariateML.GB4FellerPareto
end
