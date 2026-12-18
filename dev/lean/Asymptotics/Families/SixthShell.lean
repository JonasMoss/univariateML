module

public import Asymptotics.Chaining.Shell
public import Asymptotics.Chaining.Equicontinuity
public import Asymptotics.Families.NearLocalAnyDim
public import Asymptotics.Chaining.NormalLocation
public import Mathlib.Analysis.InnerProductSpace.Calculus
public import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner

set_option linter.style.header false

public section

open Metric Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ}

structure ShellSixLocalLikelihood {X : Type*} [MeasurableSpace X] (ν : Measure X)
    (p : InteriorPoint (EuclideanSpace ℝ (Fin d))) (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ) (score : X → (EuclideanSpace ℝ (Fin d)))
    (J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))) where
  radius : ℝ
  radius_pos : 0 < radius
  ball_subset : Metric.closedBall p.truth radius ⊆ p.domain
  measurable_score : Measurable score
  score_lp : MemLp score 2 ν
  centered : ∀ v : (EuclideanSpace ℝ (Fin d)), (∫ x, ⟪score x, v⟫ ∂ν) = 0
  lipschitz : ℝ → ℝ≥0
  bounded : ∃ L : ℝ≥0, ∀ r, 0 < r → r ≤ radius → lipschitz r ≤ L
  vanishing : Tendsto lipschitz (𝓝[>] 0) (𝓝 0)
  measurable_shell : ∀ r, 0 < r → r ≤ radius → ∀ u, Measurable (shellClass ℓ score p.truth r u)
  lp_shell : ∀ r, 0 < r → r ≤ radius → ∀ u, MemLp (shellClass ℓ score p.truth r u) 6 ν
  continuous_shell : ∀ r, 0 < r → r ≤ radius → ∀ x,
    Continuous (fun u ↦ shellClass ℓ score p.truth r u x)
  lip_shell : ∀ r, 0 < r → r ≤ radius → ∀ s t,
    (∫ x, (shellClass ℓ score p.truth r s x - shellClass ℓ score p.truth r t x)^6 ∂ν) ≤
      (lipschitz r : ℝ)^6 * dist s t ^ 6
  mean_expansion : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ h : (EuclideanSpace ℝ (Fin d)),
    ‖h‖ ≤ radius → ‖h‖ < δ →
    |(∫ x, shellResidual ℓ score p.truth h x ∂ν) + ⟪J h,h⟫ / 2| ≤ ε * ‖h‖^2
  symmetric : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫
  positive : ∀ x, x ≠ 0 → 0 < ⟪J x,x⟫

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
    {p : InteriorPoint (EuclideanSpace ℝ (Fin d))} {ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ} {score : X → (EuclideanSpace ℝ (Fin d))} {J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))}

/-- A radius-independent sixth moment constant, with the vanishing shell
Lipschitz factor retained outside the geometric constant. -/
theorem ShellSixLocalLikelihood.shell_moment (H : ShellSixLocalLikelihood ν p ℓ score J)
    (hd : 0 < d) (hd6 : d < 6) (sample : IIDSample P ν) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ r, 0 < r → r ≤ H.radius → ∀ n,
    (∫⁻ w, ⨆ u : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1), ENNReal.ofReal |empiricalProcess sample
      (shellClass ℓ score p.truth r) n u w| ^ (6 : ℕ) ∂P)
      ≤ C * (H.lipschitz r : ℝ≥0∞)^6 := by
  obtain ⟨c,hc,hcov⟩ := compact_subtype_coveringExponent hd (isCompact_closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1)
  let β : ℝ≥0 := 1/8
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  have hd6' : (d : ℝ) < 6 := by exact_mod_cast hd6
  have hβ : 0 < β := by norm_num [β]
  have hβ' : (β : ℝ) < (6-d)/6 := by
    have hh : d ≤ 5 := by omega
    have hh' : (d : ℝ) ≤ 5 := by exact_mod_cast hh
    norm_num [β]
    linarith
  refine ⟨kolmogorovConst 6 * constL c d 6 6 β, ENNReal.mul_lt_top ENNReal.coe_lt_top
    (constL_lt_top hc.ne hd' (by norm_num) hd6' hβ'), ?_⟩
  intro r hr hrH n
  let f := shellClass ℓ score p.truth r
  let G := empiricalProcess sample f n
  let z : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1) := ⟨0, Metric.mem_closedBall_self zero_le_one⟩
  have hz (w : Ω) : G z w = 0 := by
    have hfz (x : X) : f z x = 0 := by
      change shellResidual ℓ score p.truth (r • (0 : (EuclideanSpace ℝ (Fin d)))) x / r = 0
      simp [shellResidual]
    simp [G, empiricalProcess, normalizedScore, hfz]
  have hdist (u : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1)) : edist u z ≤ (1 : ℝ≥0) := by
    rw [edist_dist]
    apply ENNReal.ofReal_le_iff_le_toReal (by simp) |>.mpr
    change dist (u : (EuclideanSpace ℝ (Fin d))) 0 ≤ 1
    exact u.property
  have hb := continuous_process_modulus_bound (p := 6) hcov hd' hd6' hβ
    (empiricalProcess_kolmogorov_pow (p := 6) (by decide) sample f (H.measurable_shell r hr hrH)
      (H.lp_shell r hr hrH) (H.lipschitz r) (H.lip_shell r hr hrH) n)
    (empiricalProcess_continuous (p := 6) (by decide) (by decide) sample f (H.lp_shell r hr hrH)
      (H.lipschitz r) (H.lip_shell r hr hrH) (H.continuous_shell r hr hrH) n) 1
  calc
    _ ≤ (∫⁻ w, ⨆ (s : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1)) (t : {t : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1) // edist s t ≤ (1 : ℝ≥0)}),
        edist (G s w) (G t w) ^ (6 : ℝ) ∂P) := by
      apply lintegral_mono
      intro w
      refine iSup_le fun u ↦ le_iSup_of_le u (le_iSup_of_le ⟨z, hdist u⟩ ?_)
      simp [hz, edist_dist, ENNReal.rpow_ofNat, G, f]
    _ ≤ _ := by
      convert hb using 1
      push_cast
      simp only [ENNReal.one_rpow, one_mul]
      ring


/-- Markov bound for the maximum on a fixed rescaled ball. -/
theorem ShellSixLocalLikelihood.shell_tail (H : ShellSixLocalLikelihood ν p ℓ score J)
    (hd : 0 < d) (hd6 : d < 6) (sample : IIDSample P ν) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ r, 0 < r → r ≤ H.radius → ∀ n (a : ℝ), 0 < a →
      P {w | ¬ ∀ u, |empiricalProcess sample (shellClass ℓ score p.truth r) n u w| < a}
        ≤ C * (H.lipschitz r : ℝ≥0∞)^6 / ENNReal.ofReal a ^ (6 : ℕ) := by
  obtain ⟨C,hC,hb⟩ := H.shell_moment hd hd6 sample
  refine ⟨C,hC,?_⟩
  intro r hr hrH n a ha
  let f := shellClass ℓ score p.truth r
  let G := empiricalProcess sample f n
  let K := Metric.closedBall (0 : EuclideanSpace ℝ (Fin d)) 1
  let z : K := ⟨0, Metric.mem_closedBall_self zero_le_one⟩
  have hz (w : Ω) : G z w = 0 := by
    have hfz (x : X) : f z x = 0 := by
      change shellResidual ℓ score p.truth (r • (0 : EuclideanSpace ℝ (Fin d))) x / r = 0
      simp [shellResidual]
    simp [G, empiricalProcess, normalizedScore, hfz]
  have hG := empiricalProcess_kolmogorov_pow (p := 6) (by decide) sample f (H.measurable_shell r hr hrH)
    (H.lp_shell r hr hrH) (H.lipschitz r) (H.lip_shell r hr hrH) n
  have hcont := empiricalProcess_continuous (p := 6) (by decide) (by decide) sample f (H.lp_shell r hr hrH)
    (H.lipschitz r) (H.lip_shell r hr hrH) (H.continuous_shell r hr hrH) n
  let B (w : Ω) := ⨆ u : K, ENNReal.ofReal |G u w| ^ (6 : ℕ)
  obtain ⟨D,hD,hdense⟩ := TopologicalSpace.exists_countable_dense K
  let : Countable D := hD
  let B' (w : Ω) := ⨆ u : D, edist (G u w) (G z w) ^ (6 : ℝ)
  have hm : AEMeasurable B' P := AEMeasurable.iSup fun u ↦ hG.aemeasurable_edist.pow_const _
  have he (w : Ω) : B w = B' w := by
    have hpoint (u : K) : ENNReal.ofReal |G u w| ^ (6 : ℕ) =
        edist (G u w) (G z w) ^ (6 : ℝ) := by
      simp [hz, edist_dist, ENNReal.rpow_ofNat]
    apply le_antisymm
    · let A : Set K := {u | edist (G u w) (G z w) ^ (6 : ℝ) ≤ B' w}
      have hclosed : IsClosed A := isClosed_le
        (ENNReal.continuous_rpow_const.comp (continuous_edist.comp ((hcont w).prodMk continuous_const)))
        continuous_const
      have hsub : D ⊆ A := fun u hu ↦ le_iSup (fun v : D ↦ edist (G v w) (G z w) ^ (6 : ℝ)) ⟨u,hu⟩
      have hcl := hclosed.closure_subset_iff.mpr hsub
      rw [hdense.closure_eq] at hcl
      exact iSup_le fun u ↦ (hpoint u).le.trans (hcl (mem_univ u))
    · exact iSup_le fun u ↦ (hpoint u).ge.trans (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ (6 : ℕ)) u)
  have hmB : AEMeasurable B P := hm.congr (ae_of_all _ fun w ↦ (he w).symm)
  calc
    _ ≤ P {w | ENNReal.ofReal a ^ (6 : ℕ) ≤ B w} := by
      apply measure_mono
      intro w hw
      push Not at hw
      obtain ⟨u,hu⟩ := hw
      exact (pow_le_pow_left' (ENNReal.ofReal_le_ofReal hu) 6).trans (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ (6 : ℕ)) u)
    _ ≤ (∫⁻ w, B w ∂P) / ENNReal.ofReal a ^ (6 : ℕ) :=
      meas_ge_le_lintegral_div hmB (by simp [ha]) (by finiteness)
    _ ≤ _ := ENNReal.div_le_div (hb r hr hrH n) le_rfl


/-- A single event controls all dyadic shells, including the innermost
ball of radius one on the root-n scale. The constant term in the bound
allows the innermost ball to be treated without dividing by its radius. -/
theorem ShellSixLocalLikelihood.peeling (H : ShellSixLocalLikelihood ν p ℓ score J)
    (hd : 0 < d) (hd6 : d < 6) (sample : IIDSample P ν)
    (ε : ℝ) (he : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > 0, δ ≤ H.radius ∧ ∀ n : ℕ, 0 < n →
      P {w | ¬ ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ →
        Real.sqrt (n : ℝ) * |empiricalProcess sample
          (shellResidual ℓ score p.truth) n h w| ≤
          ε * (1 + ‖Real.sqrt (n : ℝ) • h‖^2)} < η := by
  obtain ⟨C,hC,hbound⟩ := H.shell_tail hd hd6 sample
  let a := ε/4
  have ha : 0 < a := by dsimp [a]; positivity
  let τ := ENNReal.ofReal a ^ (6 : ℕ)
  have hτ : τ ≠ 0 := by simp [τ, ha]
  have hτ' : τ ≠ ∞ := by dsimp [τ]; finiteness
  let F (l : ℝ≥0) : ℝ≥0∞ := C * (l : ℝ≥0∞)^6 / τ
  have hFc : Continuous F := (ENNReal.continuous_div_const _ hτ).comp
    ((ENNReal.continuous_const_mul hC.ne).comp
      (by
        have h := ENNReal.continuous_coe.comp (continuous_pow 6 : Continuous (fun l : ℝ≥0 ↦ l^6))
        simpa only [Function.comp_def, ENNReal.coe_pow] using h))
  have hF0 : F 0 = 0 := by simp [F]
  -- Choose a smaller deterministic bound than η/2, so summing preserves strictness.
  obtain ⟨ζ,hζ,hζη⟩ : ∃ ζ : ℝ≥0∞, 0 < ζ ∧ ζ * 2 < η := by
    by_cases h : η = ∞
    · exact ⟨1, by norm_num, by simp [h]⟩
    · refine ⟨η/4, ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩, ?_⟩
      calc
        η/4*2 = η/2 := by rw [div_eq_mul_inv, mul_assoc]; congr 1; rw [← ENNReal.div_eq_inv_mul]; rw [← ENNReal.coe_inv_two, ← ENNReal.coe_ofNat 2, ← ENNReal.coe_ofNat 4, ← ENNReal.coe_div (by norm_num), ENNReal.coe_inj]; apply NNReal.eq; norm_num
        _ < η := ENNReal.half_lt_self hη.ne' h
  have hsmall2 : ∀ᶠ r in 𝓝[>] (0 : ℝ), F (H.lipschitz r) < ζ :=
    (hFc.continuousAt.tendsto.comp H.vanishing).eventually
      (by rw [hF0]; exact Iio_mem_nhds hζ)
  obtain ⟨ρ,hρ,hρsmall⟩ := Metric.mem_nhdsWithin_iff.mp hsmall2
  let δ := min H.radius (ρ/2)
  have hδ : 0 < δ := lt_min H.radius_pos (by positivity)
  have hδH : δ ≤ H.radius := min_le_left _ _
  have hsmall' (r : ℝ) (hr : 0 < r) (hrδ : r ≤ δ) : F (H.lipschitz r) < ζ :=
    hρsmall ⟨(by
      rw [Metric.mem_ball, Real.dist_eq, sub_zero, abs_of_pos hr]
      exact hrδ.trans_lt ((min_le_right _ _).trans_lt (by linarith))), hr⟩
  refine ⟨δ,hδ,hδH,?_⟩
  intro n hn
  let s := Real.sqrt (n : ℝ)
  have hs : 0 < s := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  let r (j : ℕ) := min δ ((2:ℝ)^j / s)
  have hr (j : ℕ) : 0 < r j := lt_min hδ (by positivity)
  have hrδ (j : ℕ) : r j ≤ δ := min_le_left _ _
  let Bad (j : ℕ) : Set Ω := {w | ¬ ∀ u,
    |empiricalProcess sample (shellClass ℓ score p.truth (r j)) n u w| < a * 2^j}
  have hBad (j : ℕ) : P (Bad j) ≤ ζ * (2⁻¹ : ℝ≥0∞)^j := by
    have hb := hbound (r j) (hr j) ((hrδ j).trans hδH) n (a*2^j) (by positivity)
    have heq : ENNReal.ofReal (a*2^j) ^ (6 : ℕ) =
        τ * ((2 : ℝ≥0∞)^j)^6 := by
      rw [ENNReal.ofReal_mul ha.le, ENNReal.ofReal_pow (by norm_num : (0:ℝ) ≤ 2), mul_pow]
      norm_num [τ]
    rw [heq, div_eq_mul_inv, ENNReal.mul_inv (by simp [hτ]) (by simp [hτ']) , ← mul_assoc, ← div_eq_mul_inv, ← div_eq_mul_inv] at hb
    change P (Bad j) ≤ F (H.lipschitz (r j)) / ((2 : ℝ≥0∞)^j)^6 at hb
    refine hb.trans ?_
    simp only [div_eq_mul_inv, ENNReal.inv_pow]
    apply mul_le_mul' (hsmall' _ (hr j) (hrδ j)).le
    rw [← pow_mul, pow_mul]
    have hle : (2⁻¹ : ℝ≥0∞)^6 ≤ 2⁻¹ := by
      rw [← ENNReal.coe_inv_two, ← ENNReal.coe_pow, ENNReal.coe_le_coe]
      exact_mod_cast (show (2:ℝ)⁻¹ ^6 ≤ 2⁻¹ by norm_num)
    rw [← pow_mul, mul_comm j, pow_mul]
    exact pow_le_pow_left' hle j
  have hunion : P (⋃ j, Bad j) < η := calc
    _ ≤ ∑' j, P (Bad j) := measure_iUnion_le _
    _ ≤ ∑' j, ζ * (2⁻¹ : ℝ≥0∞)^j := tsum_le_tsum hBad
    _ = ζ * 2 := by rw [ENNReal.tsum_mul_left, ENNReal.tsum_geometric_two]
    _ < η := hζη
  apply lt_of_le_of_lt (measure_mono ?_) hunion
  intro w hw
  by_contra hnot
  have hgood (j : ℕ) : ∀ u, |empiricalProcess sample
      (shellClass ℓ score p.truth (r j)) n u w| < a*2^j := by
    exact not_not.mp (fun hh ↦ hnot (mem_iUnion.mpr ⟨j,hh⟩))
  push Not at hw
  obtain ⟨h,hh,hfail⟩ := hw
  let v := s * ‖h‖
  have hv : 0 ≤ v := by dsimp [v]; positivity
  have hj : ∃ j : ℕ, v ≤ (2:ℝ)^j ∧ (2:ℝ)^j ≤ 2 * max 1 v := by
    by_cases hsmall : v ≤ 1
    · exact ⟨0, by simpa, by simp; linarith [le_max_left (1:ℝ) v]⟩
    · obtain ⟨j,hj,hj'⟩ := exists_nat_pow_near (le_of_not_ge hsmall) (by norm_num : (1:ℝ) < 2)
      refine ⟨j+1,hj'.le,?_⟩
      rw [pow_succ]
      linarith [hj.trans (le_max_right 1 v)]
  obtain ⟨j,hj,hj'⟩ := hj
  have hhr : ‖h‖ ≤ r j := le_min hh ((le_div_iff₀ hs).mpr (by simpa [v, mul_comm] using hj))
  let u : Metric.closedBall (0 : EuclideanSpace ℝ (Fin d)) 1 := ⟨(r j)⁻¹ • h, by
    rw [Metric.mem_closedBall, dist_zero_right, norm_smul, Real.norm_of_nonneg (by positivity),
      ← div_eq_inv_mul]
    exact (div_le_iff₀ (hr j)).mpr (by simpa using hhr)⟩
  have hu : r j • (u : EuclideanSpace ℝ (Fin d)) = h := by
    change r j • ((r j)⁻¹ • h) = h
    rw [smul_smul, mul_inv_cancel₀ (hr j).ne', one_smul]
  have hscale : empiricalProcess sample (shellClass ℓ score p.truth (r j)) n u w =
      empiricalProcess sample (shellResidual ℓ score p.truth) n h w / r j := by
    simp only [empiricalProcess, shellClass, hu, integral_div, normalizedScore, smul_eq_mul,
      ← sub_div, ← Finset.sum_div]
    ring
  have hg := hgood j u
  rw [hscale, abs_div, abs_of_pos (hr j)] at hg
  have hg' := (div_lt_iff₀ (hr j)).mp hg
  have hrj : s * r j ≤ (2:ℝ)^j := by
    rw [mul_comm]
    exact (le_div_iff₀ hs).mp (min_le_right _ _)
  have hst := mul_le_mul_of_nonneg_left hg'.le hs.le
  have hst' : s * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
      a * ((2:ℝ)^j)^2 := by
    calc
      _ ≤ s * (a*2^j * r j) := hst
      _ = (a*2^j) * (s*r j) := by ring
      _ ≤ (a*2^j) * 2^j := mul_le_mul_of_nonneg_left hrj (by positivity)
      _ = _ := by ring
  have hsq := pow_le_pow_left₀ (by positivity : 0 ≤ (2:ℝ)^j) hj' 2
  have hmax : (max 1 v)^2 ≤ 1 + v^2 := by
    by_cases hv' : v ≤ 1
    · rw [max_eq_left hv']; nlinarith
    · rw [max_eq_right (le_of_not_ge hv')]; linarith
  apply (not_lt_of_ge ?_) hfail
  rw [norm_smul, Real.norm_of_nonneg hs.le]
  change _ ≤ ε * (1 + v^2)
  calc
    _ ≤ a * ((2:ℝ)^j)^2 := hst'
    _ ≤ a * (2*max 1 v)^2 := mul_le_mul_of_nonneg_left hsq ha.le
    _ = ε * (max 1 v)^2 := by dsimp [a]; ring
    _ ≤ _ := mul_le_mul_of_nonneg_left hmax he.le

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Exact relative expansion of the negative likelihood difference in
root-n coordinates, with the empirical and population remainder terms
separated. -/
theorem ShellSixLocalLikelihood.relative_expansion (_H : ShellSixLocalLikelihood ν p ℓ score J)
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (w : Ω)
    (θ : EuclideanSpace ℝ (Fin d)) {ε : ℝ} (_hε : 0 ≤ ε)
    (hstoch : Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n (θ-p.truth) w| ≤ ε * (1 + ‖Real.sqrt (n : ℝ) • (θ-p.truth)‖^2))
    (hmean : |(∫ x, shellResidual ℓ score p.truth (θ-p.truth) x ∂ν) +
      ⟪J ((θ : (EuclideanSpace ℝ (Fin d))) - p.truth), (θ : (EuclideanSpace ℝ (Fin d))) - p.truth⟫ / 2| ≤ ε * ‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖^2) :
    let a := Real.sqrt (n : ℝ) • ((θ : (EuclideanSpace ℝ (Fin d)))-p.truth)
    let u := normalizedScore sample score n w
    |(sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ) -
      (⟪J a,a⟫/2 - ⟪u,a⟫)| ≤ (2*ε)*(1+‖a‖^2) := by
  dsimp only
  let h : (EuclideanSpace ℝ (Fin d)) := (θ : (EuclideanSpace ℝ (Fin d)))-p.truth
  let s := Real.sqrt (n : ℝ)
  let a := s • h
  let u := normalizedScore sample score n w
  let M := ∫ x, shellResidual ℓ score p.truth h x ∂ν
  let G := empiricalProcess sample (shellResidual ℓ score p.truth) n h w
  have hs : 0 < s := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hs2 : s^2 = n := Real.sq_sqrt (by positivity)
  have hsum : sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w p.truth =
      ⟪u,a⟫ + s*G + (n : ℝ)*M := by
    have he : sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w p.truth =
      ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) θ - ℓ (sample.obs i w) p.truth) := by
        simp [sampleLogLikelihood, Finset.sum_sub_distrib]
    rw [he]
    have hex (x : X) : ℓ x θ - ℓ x p.truth = ⟪score x,h⟫ + shellResidual ℓ score p.truth h x := by
      simp [shellResidual, h, sub_add_cancel, add_comm p.truth]
    simp only [hex, Finset.sum_add_distrib, ← sum_inner]
    dsimp [u, a, G, empiricalProcess, normalizedScore, h, M]
    change _ = ⟪s⁻¹ • (∑ i ∈ Finset.range n, score (sample.obs i w)), s • ((θ : (EuclideanSpace ℝ (Fin d)))-p.truth)⟫ + _ + _
    rw [real_inner_smul_left, real_inner_smul_right]
    simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    field_simp
    ring
  have hnorm : ‖a‖ = s*‖h‖ := by simp [a, norm_smul, Real.norm_of_nonneg hs.le]
  have hquad : ⟪J a,a⟫ = (n : ℝ)*⟪J h,h⟫ := by
    dsimp [a]
    rw [map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc, ← pow_two, hs2]
  change |(sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ) -
    (⟪J a,a⟫/2 - ⟪u,a⟫)| ≤ _
  have he : (sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ) -
      (⟪J a,a⟫/2 - ⟪u,a⟫) = -(s*G + (n : ℝ)*(M+⟪J h,h⟫/2)) := by
    rw [hquad]
    linarith [hsum]
  rw [he, abs_neg]
  calc
    _ ≤ |s*G| + |(n : ℝ)*(M+⟪J h,h⟫/2)| := abs_add_le _ _
    _ ≤ ε*(1+‖a‖^2) + (n : ℝ)*(ε*‖h‖^2) := by
      simp only [abs_mul]
      rw [abs_of_nonneg hs.le, abs_of_nonneg (show (0 : ℝ) ≤ n from Nat.cast_nonneg n)]
      exact add_le_add hstoch
        (mul_le_mul_of_nonneg_left hmean (Nat.cast_nonneg _))
    _ ≤ (2*ε)*(1+‖a‖^2) := by rw [hnorm, mul_pow, hs2]; nlinarith

theorem ShellSixLocalLikelihood.mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → (EuclideanSpace ℝ (Fin d))}
    (H : ShellSixLocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd6 : d < 6)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample score n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  let K := Metric.closedBall p.truth H.radius
  let a := rootNError m.estimate p.truth
  let b (n : ℕ) (w : Ω) := J.symm (normalizedScore sample score n w)
  let A (n : ℕ) (w : Ω) (θ : (EuclideanSpace ℝ (Fin d))) :=
    sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ
  let q (n : ℕ) (w : Ω) (v : (EuclideanSpace ℝ (Fin d))) :=
    ⟪J v,v⟫/2 - ⟪normalizedScore sample score n w,v⟫
  obtain ⟨k, hk, hpos⟩ := exists_quadratic_lower_bound (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) H.positive
  have hlin : TendstoInMeasure P (fun n w ↦ a n w - b n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro t ht
    refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le, ?_⟩
    intro η hη
    have hη' : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨R, hR, htail⟩ := exists_eventually_norm_tail hCLT hη'
    obtain ⟨ε, hε, hcmp⟩ := shell_quadratic_comparison (d := d) hk hR ht
    have he2 : 0 < ε/2 := by positivity
    obtain ⟨δ₁, hδ₁, hmean⟩ := H.mean_expansion (ε/2) he2
    obtain ⟨δ₂, hδ₂, hδ₂H, hstoch⟩ := H.peeling hd hd6 sample (ε/2) he2 (η/4) hη' 
    let r := min H.radius (min δ₁ δ₂)
    have hr : 0 < r := lt_min H.radius_pos (lt_min hδ₁ hδ₂)
    have hrH : r ≤ H.radius := min_le_left _ _
    have hr₁ : r ≤ δ₁ := (min_le_right _ _).trans (min_le_left _ _)
    have hr₂ : r ≤ δ₂ := (min_le_right _ _).trans (min_le_right _ _)
    have hnear := ((tendstoInMeasure_iff_dist.mp hcons) r hr).eventually (Iio_mem_nhds hη')
    have hm := hmax.tendsto_failure_isMaxOn.eventually (Iio_mem_nhds hη')
    have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    filter_upwards [htail, hnear, hm, hsqrt.eventually (eventually_gt_atTop (R/r)),
      eventually_gt_atTop (0 : ℕ)] with n hnR hnnear hnmax hnsqrt hn
    let B := {w | R ≤ ‖b n w‖}
    let C := {w | r ≤ dist (m.estimate n w) p.truth}
    let D := {w | ¬ IsMaxOn (sampleLogLikelihood sample ℓ n w) p.domain (m.estimate n w)}
    let F := {w | ¬ ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ₂ →
      Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
        (ε/2)*(1+‖Real.sqrt (n : ℝ) • h‖^2)}
    have hsub : {w | t ≤ ‖(a n w - b n w) - 0‖} ⊆ ((B ∪ C) ∪ D) ∪ F := by
      intro w hw
      by_contra hbad
      have hb : ‖b n w‖ < R := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
      have ha : dist (m.estimate n w) p.truth < r := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
      have hmaxw : IsMaxOn (sampleLogLikelihood sample ℓ n w) p.domain (m.estimate n w) :=
        not_not.mp fun h ↦ hbad (Or.inl (Or.inr h))
      have hstochw : ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ₂ →
          Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
          (ε/2)*(1+‖Real.sqrt (n : ℝ) • h‖^2) := not_not.mp fun h ↦ hbad (Or.inr h)
      let θb := p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w
      have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
      have hθb : dist θb p.truth < r := by
        rw [dist_eq_norm, show θb - p.truth = (Real.sqrt (n : ℝ))⁻¹ • b n w by dsimp [θb]; abel,
          norm_smul, Real.norm_of_nonneg (by positivity), ← div_eq_inv_mul]
        apply (div_lt_iff₀ hs).mpr
        exact hb.trans (by simpa [mul_comm] using (div_lt_iff₀ hr).mp hnsqrt)
      let θa' : K := ⟨m.estimate n w, Metric.mem_closedBall.mpr (ha.le.trans hrH)⟩
      let θb' : K := ⟨θb, Metric.mem_closedBall.mpr (hθb.le.trans hrH)⟩
      have hbscale : Real.sqrt (n : ℝ) • (θb-p.truth) = b n w := by
        dsimp [θb]
        rw [add_sub_cancel_left, smul_smul, mul_inv_cancel₀ hs.ne', one_smul]
      have han : ‖m.estimate n w - p.truth‖ < r := by simpa [dist_eq_norm] using ha
      have hbn : ‖θb - p.truth‖ < r := by simpa [dist_eq_norm] using hθb
      have haexp := H.relative_expansion sample hn w (m.estimate n w) he2.le
        (hstochw _ (han.le.trans hr₂)) (hmean _ (han.le.trans hrH) (han.trans_le hr₁))
      have hbexp := H.relative_expansion sample hn w θb he2.le
        (hstochw _ (hbn.le.trans hr₂)) (hmean _ (hbn.le.trans hrH) (hbn.trans_le hr₁))
      rw [show 2*(ε/2) = ε by ring] at haexp hbexp
      change |A n w (m.estimate n w) - q n w (a n w)| ≤ ε*(1+‖a n w‖^2) at haexp
      dsimp only at hbexp
      rw [hbscale] at hbexp
      change |A n w θb - q n w (b n w)| ≤ ε*(1+‖b n w‖^2) at hbexp
      have hgap : (k/2)*‖a n w-b n w‖^2 ≤ q n w (a n w)-q n w (b n w) :=
        quadratic_growth (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) H.symmetric hpos (J.apply_symm_apply _) _
      have hAa : A n w (m.estimate n w) ≤ A n w θb := by
        have hh := hmaxw (H.ball_subset θb'.property)
        change sampleLogLikelihood sample ℓ n w θb ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w) at hh
        dsimp [A]
        linarith
      exact (not_lt_of_ge (by simpa using hw)) (hcmp _ _ _ _ _ _ hb.le hgap haexp hbexp hAa)
    calc
      _ ≤ P (((B ∪ C) ∪ D) ∪ F) := measure_mono hsub
      _ ≤ P (B ∪ C ∪ D) + P F := measure_union_le _ _
      _ ≤ P (B ∪ C) + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ ≤ P B + P C + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ < η := by
        have h := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnmax) (hstoch n hn)
        have he : η/4 + η/4 + η/4 + η/4 = η := by
          simp only [div_eq_mul_inv, ← add_mul]
          rw [show η+η+η+η = η*4 by ring, mul_assoc,
            ENNReal.mul_inv_cancel (by norm_num) (by simp), mul_one]
        exact h.trans_le he.le
  refine ⟨hlin, hcons, ?_⟩
  exact limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (Real.sqrt (n : ℝ))).aemeasurable) hlin

/-- Gaussian efficiency in the library's common vocabulary. The score
moments supply the inverse-information CLT, and the global consistency
argument may be any route (e.g. block Wald). -/
theorem ShellSixLocalLikelihood.efficient_mle_limit
    (H : ShellSixLocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd6 : d < 6)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hI : (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I := by
  have hInv (x : EuclideanSpace ℝ (Fin d)) :
      J.symm x = Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x := by
    apply J.injective
    rw [J.apply_symm_apply]
    change x = (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d)))
      (Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x)
    rw [hI, ← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp moments.posDef.isUnit), map_one]
    rfl
  have hc : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹) := by
    simpa only [hInv] using moments.inverse_information_clt sample
  obtain ⟨he, hco, hl⟩ := H.mle_limit hd hd6 sample m hcons hmax hc
  exact ⟨by simpa only [hInv] using he, hco, moments.posDef, hl⟩


theorem ShellSixLocalLikelihood.near_mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → (EuclideanSpace ℝ (Fin d))}
    (H : ShellSixLocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd6 : d < 6)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : Asymptotics.NearLocal.NearMaximizes sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample score n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  let K := Metric.closedBall p.truth H.radius
  let a := rootNError m.estimate p.truth
  let b (n : ℕ) (w : Ω) := J.symm (normalizedScore sample score n w)
  let A (n : ℕ) (w : Ω) (θ : (EuclideanSpace ℝ (Fin d))) :=
    sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ
  let q (n : ℕ) (w : Ω) (v : (EuclideanSpace ℝ (Fin d))) :=
    ⟪J v,v⟫/2 - ⟪normalizedScore sample score n w,v⟫
  obtain ⟨k, hk, hpos⟩ := exists_quadratic_lower_bound (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) H.positive
  have hlin : TendstoInMeasure P (fun n w ↦ a n w - b n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro t ht
    refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le, ?_⟩
    intro η hη
    have hη' : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨R, hR, htail⟩ := exists_eventually_norm_tail hCLT hη'
    obtain ⟨ε, hε, hcmp⟩ := shell_quadratic_comparison (d := d) hk hR ht
    have he2 : 0 < ε/4 := by positivity
    obtain ⟨δ₁, hδ₁, hmean⟩ := H.mean_expansion (ε/4) he2
    obtain ⟨δ₂, hδ₂, hδ₂H, hstoch⟩ := H.peeling hd hd6 sample (ε/4) he2 (η/4) hη' 
    let r := min H.radius (min δ₁ δ₂)
    have hr : 0 < r := lt_min H.radius_pos (lt_min hδ₁ hδ₂)
    have hrH : r ≤ H.radius := min_le_left _ _
    have hr₁ : r ≤ δ₁ := (min_le_right _ _).trans (min_le_left _ _)
    have hr₂ : r ≤ δ₂ := (min_le_right _ _).trans (min_le_right _ _)
    have hnear := ((tendstoInMeasure_iff_dist.mp hcons) r hr).eventually (Iio_mem_nhds hη')
    have hm := (hmax (ε/2) (by positivity)).eventually (Iio_mem_nhds hη')
    have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    filter_upwards [htail, hnear, hm, hsqrt.eventually (eventually_gt_atTop (R/r)),
      eventually_gt_atTop (0 : ℕ)] with n hnR hnnear hnmax hnsqrt hn
    let B := {w | R ≤ ‖b n w‖}
    let C := {w | r ≤ dist (m.estimate n w) p.truth}
    let D := {w | ¬ (m.estimate n w ∈ p.domain ∧ ∀ q ∈ p.domain,
      sampleLogLikelihood sample ℓ n w q ≤
        sampleLogLikelihood sample ℓ n w (m.estimate n w) + ε/2)}
    let F := {w | ¬ ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ₂ →
      Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
        (ε/4)*(1+‖Real.sqrt (n : ℝ) • h‖^2)}
    have hsub : {w | t ≤ ‖(a n w - b n w) - 0‖} ⊆ ((B ∪ C) ∪ D) ∪ F := by
      intro w hw
      by_contra hbad
      have hb : ‖b n w‖ < R := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
      have ha : dist (m.estimate n w) p.truth < r := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
      have hmaxw : m.estimate n w ∈ p.domain ∧ ∀ q ∈ p.domain,
        sampleLogLikelihood sample ℓ n w q ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w) + ε/2 :=
        not_not.mp fun h ↦ hbad (Or.inl (Or.inr h))
      have hstochw : ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ₂ →
          Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
          (ε/4)*(1+‖Real.sqrt (n : ℝ) • h‖^2) := not_not.mp fun h ↦ hbad (Or.inr h)
      let θb := p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w
      have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
      have hθb : dist θb p.truth < r := by
        rw [dist_eq_norm, show θb - p.truth = (Real.sqrt (n : ℝ))⁻¹ • b n w by dsimp [θb]; abel,
          norm_smul, Real.norm_of_nonneg (by positivity), ← div_eq_inv_mul]
        apply (div_lt_iff₀ hs).mpr
        exact hb.trans (by simpa [mul_comm] using (div_lt_iff₀ hr).mp hnsqrt)
      let θa' : K := ⟨m.estimate n w, Metric.mem_closedBall.mpr (ha.le.trans hrH)⟩
      let θb' : K := ⟨θb, Metric.mem_closedBall.mpr (hθb.le.trans hrH)⟩
      have hbscale : Real.sqrt (n : ℝ) • (θb-p.truth) = b n w := by
        dsimp [θb]
        rw [add_sub_cancel_left, smul_smul, mul_inv_cancel₀ hs.ne', one_smul]
      have han : ‖m.estimate n w - p.truth‖ < r := by simpa [dist_eq_norm] using ha
      have hbn : ‖θb - p.truth‖ < r := by simpa [dist_eq_norm] using hθb
      have haexp := H.relative_expansion sample hn w (m.estimate n w) he2.le
        (hstochw _ (han.le.trans hr₂)) (hmean _ (han.le.trans hrH) (han.trans_le hr₁))
      have hbexp := H.relative_expansion sample hn w θb he2.le
        (hstochw _ (hbn.le.trans hr₂)) (hmean _ (hbn.le.trans hrH) (hbn.trans_le hr₁))
      rw [show 2*(ε/4) = ε/2 by ring] at haexp hbexp
      change |A n w (m.estimate n w) - q n w (a n w)| ≤ (ε/2)*(1+‖a n w‖^2) at haexp
      dsimp only at hbexp
      rw [hbscale] at hbexp
      change |A n w θb - q n w (b n w)| ≤ (ε/2)*(1+‖b n w‖^2) at hbexp
      have hgap : (k/2)*‖a n w-b n w‖^2 ≤ q n w (a n w)-q n w (b n w) :=
        quadratic_growth (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) H.symmetric hpos (J.apply_symm_apply _) _
      have hAa : A n w (m.estimate n w)-ε/2 ≤ A n w θb := by
        have hh := hmaxw.2 θb (H.ball_subset θb'.property)
        change sampleLogLikelihood sample ℓ n w θb ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w) + ε/2 at hh
        dsimp [A]
        linarith
      have haexp' : |(A n w (m.estimate n w)-ε/2)-q n w (a n w)| ≤ ε*(1+‖a n w‖^2) := by
        rw [show A n w (m.estimate n w)-ε/2-q n w (a n w) =
          (A n w (m.estimate n w)-q n w (a n w)) + (-ε/2) by ring]
        refine (abs_add_le _ _).trans ?_
        rw [abs_div,abs_neg,abs_of_pos hε,abs_of_pos (by norm_num : (0:ℝ)<2)]
        nlinarith [mul_nonneg hε.le (sq_nonneg ‖a n w‖)]
      have hbexp' := hbexp.trans (by nlinarith [mul_nonneg hε.le (sq_nonneg ‖b n w‖)] :
        (ε/2)*(1+‖b n w‖^2) ≤ ε*(1+‖b n w‖^2))
      exact (not_lt_of_ge (by simpa using hw)) (hcmp _ _ _ _ _ _ hb.le hgap haexp' hbexp' hAa)
    calc
      _ ≤ P (((B ∪ C) ∪ D) ∪ F) := measure_mono hsub
      _ ≤ P (B ∪ C ∪ D) + P F := measure_union_le _ _
      _ ≤ P (B ∪ C) + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ ≤ P B + P C + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ < η := by
        have h := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnmax) (hstoch n hn)
        have he : η/4 + η/4 + η/4 + η/4 = η := by
          simp only [div_eq_mul_inv, ← add_mul]
          rw [show η+η+η+η = η*4 by ring, mul_assoc,
            ENNReal.mul_inv_cancel (by norm_num) (by simp), mul_one]
        exact h.trans_le he.le
  refine ⟨hlin, hcons, ?_⟩
  exact limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (Real.sqrt (n : ℝ))).aemeasurable) hlin

/-- Gaussian efficiency in the library's common vocabulary. The score
moments supply the inverse-information CLT, and the global consistency
argument may be any route (e.g. block Wald). -/
theorem ShellSixLocalLikelihood.efficient_near_mle_limit
    (H : ShellSixLocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd6 : d < 6)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hI : (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : Asymptotics.NearLocal.NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I := by
  have hInv (x : EuclideanSpace ℝ (Fin d)) :
      J.symm x = Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x := by
    apply J.injective
    rw [J.apply_symm_apply]
    change x = (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d)))
      (Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x)
    rw [hI, ← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp moments.posDef.isUnit), map_one]
    rfl
  have hc : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹) := by
    simpa only [hInv] using moments.inverse_information_clt sample
  obtain ⟨he, hco, hl⟩ := H.near_mle_limit hd hd6 sample m hcons hmax hc
  exact ⟨by simpa only [hInv] using he, hco, moments.posDef, hl⟩


/-- Score continuity and an L6 envelope yield shell Lipschitz constants
tending to zero. Derivatives are only required within the convex ball. -/
theorem shell_fields_of_score_six {X : Type*} [MeasurableSpace X] {ν : Measure X}
    [IsProbabilityMeasure ν] {θ : EuclideanSpace ℝ (Fin d)} {ρ : ℝ} (hρ : 0 < ρ)
    (ℓ : X → EuclideanSpace ℝ (Fin d) → ℝ)
    (S : X → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d))
    (hℓ : ∀ z, Measurable (fun x ↦ ℓ x z))
    (hm : ∀ z, Measurable (fun x ↦ S x z))
    (hder : ∀ x z, z ∈ Metric.closedBall θ ρ →
      HasFDerivWithinAt (ℓ x) (innerSL ℝ (S x z)) (Metric.closedBall θ ρ) z)
    (hc : ∀ x, ContinuousOn (S x) (Metric.closedBall θ ρ))
    (B : X → ℝ) (hB : MemLp B 6 ν)
    (henv : ∀ x z, z ∈ Metric.closedBall θ ρ → ‖S x z‖ ≤ B x) :
    ∃ L : ℝ → ℝ≥0, (∃ M : ℝ≥0, ∀ r, 0 < r → r ≤ ρ → L r ≤ M) ∧
      Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      ∀ r, 0 < r → r ≤ ρ →
        (∀ u, Measurable (shellClass ℓ (fun x ↦ S x θ) θ r u)) ∧
        (∀ u, MemLp (shellClass ℓ (fun x ↦ S x θ) θ r u) 6 ν) ∧
        (∀ x, Continuous (fun u ↦ shellClass ℓ (fun x ↦ S x θ) θ r u x)) ∧
        (∀ s t, (∫ x, (shellClass ℓ (fun x ↦ S x θ) θ r s x -
          shellClass ℓ (fun x ↦ S x θ) θ r t x)^6 ∂ν) ≤ (L r : ℝ)^6 * dist s t ^ 6) := by
  let K := Metric.closedBall (0 : EuclideanSpace ℝ (Fin d)) 1
  have hθ : θ ∈ Metric.closedBall θ ρ := Metric.mem_closedBall_self hρ.le
  let z (r : ℝ) (u : K) := θ + r • (u : EuclideanSpace ℝ (Fin d))
  have hz (r : ℝ) (hr : 0 < r) (u : K) : z r u ∈ Metric.closedBall θ r := by
    rw [Metric.mem_closedBall, dist_eq_norm]
    dsimp [z]
    rw [add_sub_cancel_left, norm_smul, Real.norm_of_nonneg hr.le]
    have hu : ‖(u : EuclideanSpace ℝ (Fin d))‖ ≤ 1 := by
      have hu := Metric.mem_closedBall.mp u.property
      rwa [dist_zero_right] at hu
    simpa using mul_le_mul_of_nonneg_left hu hr.le
  have hzρ (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (u : K) :
      z r u ∈ Metric.closedBall θ ρ := Metric.closedBall_subset_closedBall hrρ (hz r hr u)
  let A (r : ℝ) (x : X) : ℝ≥0∞ := ⨆ u : K, ENNReal.ofReal ‖S x (z r u) - S x θ‖
  let Br (r : ℝ) (x : X) : ℝ := (A r x).toReal
  have hBnon (x : X) : 0 ≤ B x := (norm_nonneg _).trans (henv x θ hθ)
  have hA (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (x : X) :
      A r x ≤ ENNReal.ofReal (2*B x) := by
    apply iSup_le
    intro u
    apply ENNReal.ofReal_le_ofReal
    have hh := norm_sub_le (S x (z r u)) (S x θ)
    linarith [henv x (z r u) (hzρ r hr hrρ u), henv x θ hθ]
  have hAfin (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (x : X) : A r x ≠ ∞ :=
    ((hA r hr hrρ x).trans_lt ENNReal.ofReal_lt_top).ne
  have hBr (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (x : X) : Br r x ≤ 2*B x := by
    have hh := ENNReal.toReal_mono ENNReal.ofReal_ne_top (hA r hr hrρ x)
    rw [ENNReal.toReal_ofReal (mul_nonneg (by norm_num) (hBnon x))] at hh
    exact hh
  have hBr_point (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) (x : X) (q : EuclideanSpace ℝ (Fin d))
      (hq : q ∈ Metric.closedBall θ r) : ‖S x q - S x θ‖ ≤ Br r x := by
    let u : K := ⟨r⁻¹ • (q-θ), by
      rw [Metric.mem_closedBall, dist_zero_right, norm_smul, Real.norm_of_nonneg (by positivity),
        ← div_eq_inv_mul, div_le_iff₀ hr, one_mul]
      simpa [Metric.mem_closedBall, dist_eq_norm] using hq⟩
    have he : z r u = q := by
      change θ + r • (r⁻¹ • (q-θ)) = q
      rw [smul_smul, mul_inv_cancel₀ hr.ne', one_smul]
      abel
    have hle := le_iSup (fun u : K ↦ ENNReal.ofReal ‖S x (z r u) - S x θ‖) u
    rw [he] at hle
    simpa [Br] using ENNReal.toReal_mono (hAfin r hr hrρ x) hle
  have hzm (r : ℝ) : Continuous (z r) := continuous_const.add (continuous_subtype_val.const_smul r)
  have hBrm (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) : Measurable (Br r) := by
    apply Measurable.ennreal_toReal
    have he : A r = ⨆ u : K, (fun x ↦ ENNReal.ofReal ‖S x (z r u) - S x θ‖) := by
      funext x; simp [A, iSup_apply]
    rw [he]
    apply measurable_iSup_of_lowerSemicontinuous
    · intro u
      exact ((hm (z r u)).sub (hm θ)).norm.ennreal_ofReal
    · intro x
      exact (ENNReal.continuous_ofReal.comp (((hc x).comp_continuous (hzm r)
        (hzρ r hr hrρ)).sub continuous_const).norm).lowerSemicontinuous
  have hBrLp (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) : MemLp (Br r) 6 ν :=
    (hB.const_smul (2:ℝ)).mono' (hBrm r hr hrρ).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by
        change |Br r x| ≤ 2*B x
        rw [abs_of_nonneg ENNReal.toReal_nonneg]
        exact hBr r hr hrρ x)
  have hBr_lim (x : X) : Tendsto (fun r ↦ Br r x) (𝓝[>] 0) (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    have hcx := (hc x θ hθ).tendsto
    have hnear := hcx.eventually (Metric.ball_mem_nhds (S x θ) (show 0 < ε/2 by positivity))
    obtain ⟨δ,hδ,hδsub⟩ := Metric.mem_nhdsWithin_iff.mp hnear
    have hev : ∀ᶠ r : ℝ in 𝓝[>] 0, r ∈ Metric.ball 0 (min ρ δ) ∩ Ioi 0 :=
      Metric.mem_nhdsWithin_iff.mpr ⟨min ρ δ, lt_min hρ hδ, subset_rfl⟩
    filter_upwards [hev] with r hr
    have hrpos : 0 < r := hr.2
    have hrr : r < min ρ δ := by simpa [Real.dist_eq, abs_of_pos hrpos] using hr.1
    have hrρ : r ≤ ρ := hrr.le.trans (min_le_left _ _)
    have hrδ : r < δ := hrr.trans_le (min_le_right _ _)
    have hbnd : A r x ≤ ENNReal.ofReal (ε/2) := by
      apply iSup_le
      intro u
      apply ENNReal.ofReal_le_ofReal
      have hzu : z r u ∈ Metric.ball θ δ := (Metric.mem_ball.mpr
        ((Metric.mem_closedBall.mp (hz r hrpos u)).trans_lt hrδ))
      have h := hδsub ⟨hzu, hzρ r hrpos hrρ u⟩
      exact (show dist (S x (z r u)) (S x θ) < ε/2 from h).le
    have hreal := ENNReal.toReal_mono ENNReal.ofReal_ne_top hbnd
    rw [ENNReal.toReal_ofReal (by positivity : 0 ≤ ε/2)] at hreal
    rw [Real.dist_eq, sub_zero, abs_of_nonneg (ENNReal.toReal_nonneg (a := A r x))]
    exact hreal.trans_lt (by linarith)
  let M6 (r : ℝ) := ∫ x, Br r x ^ 6 ∂ν
  have hM6non (r : ℝ) : 0 ≤ M6 r := integral_nonneg fun x ↦ by positivity
  let L (r : ℝ) : ℝ≥0 := ⟨(M6 r)^(1/6:ℝ), Real.rpow_nonneg (hM6non r) _⟩
  have hL (r : ℝ) : (L r : ℝ)^6 = M6 r := by
    change ((M6 r)^(1/6:ℝ))^6 = M6 r
    rw [← Real.rpow_natCast, ← Real.rpow_mul (hM6non r)]
    norm_num
  have hB6 := integrable_pow_of_memLp (hB.const_smul (2:ℝ)) 6 (by norm_num)
  have hM6le (r : ℝ) (hr : 0 < r) (hrρ : r ≤ ρ) :
      M6 r ≤ ∫ x, (2*B x)^6 ∂ν := by
    apply integral_mono (integrable_pow_of_memLp (hBrLp r hr hrρ) 6 (by norm_num)) hB6
    intro x
    exact pow_le_pow_left₀ ENNReal.toReal_nonneg (hBr r hr hrρ x) 6
  have hevr : ∀ᶠ r : ℝ in 𝓝[>] 0, 0 < r ∧ r ≤ ρ := by
    apply Metric.mem_nhdsWithin_iff.mpr
    refine ⟨ρ,hρ,?_⟩
    intro r hr
    exact ⟨hr.2, (by simpa [Real.dist_eq, abs_of_pos (show 0 < r from hr.2)] using hr.1 : r < ρ).le⟩
  have hMlim : Tendsto M6 (𝓝[>] 0) (𝓝 0) := by
    have hh := tendsto_integral_filter_of_dominated_convergence (μ := ν)
      (F := fun r x ↦ Br r x ^ 6) (f := fun _ ↦ (0:ℝ)) (fun x ↦ (2*B x)^6)
      (hevr.mono fun r hr ↦ ((hBrm r hr.1 hr.2).pow_const 6).aestronglyMeasurable)
      (hevr.mono fun r hr ↦ ae_of_all _ fun x ↦ by
        rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
        exact pow_le_pow_left₀ ENNReal.toReal_nonneg (hBr r hr.1 hr.2 x) 6)
      hB6 (ae_of_all _ fun x ↦ by simpa using (hBr_lim x).pow 6)
    simpa [M6] using hh
  have hLlim : Tendsto L (𝓝[>] 0) (𝓝 0) := by
    apply NNReal.tendsto_coe.mp
    change Tendsto (fun r ↦ M6 r ^ (1/6:ℝ)) (𝓝[>] 0) (𝓝 (0:ℝ))
    have hc := (Real.continuous_rpow_const (by norm_num : (0:ℝ) ≤ 1/6)).continuousAt (x := (0:ℝ))
    simpa [L, Function.comp_def, Real.zero_rpow (by norm_num : (1/6:ℝ) ≠ 0)] using hc.tendsto.comp hMlim
  let M : ℝ≥0 := ⟨(∫ x, (2*B x)^6 ∂ν)^(1/6:ℝ), Real.rpow_nonneg
    (integral_nonneg fun x ↦ by positivity) _⟩
  have hM : (M:ℝ)^6 = ∫ x, (2*B x)^6 ∂ν := by
    change ((∫ x, (2*B x)^6 ∂ν)^(1/6:ℝ))^6 = _
    rw [← Real.rpow_natCast, ← Real.rpow_mul (integral_nonneg fun x ↦ by positivity)]
    norm_num
  refine ⟨L, ⟨M, fun r hr hrρ ↦ ?_⟩,hLlim,?_⟩
  · have hh : (L r : ℝ)^6 ≤ (M : ℝ)^6 := by rw [hL,hM]; exact hM6le r hr hrρ
    exact (pow_le_pow_iff_left₀ (L r).property M.property (by decide : (6:ℕ) ≠ 0)).mp hh
  intro r hr hrρ
  let f := shellClass ℓ (fun x ↦ S x θ) θ r
  have hf (u : K) : Measurable (f u) := by
    unfold f shellClass shellResidual
    exact (((hℓ _).sub (hℓ _)).sub ((hm θ).inner_const (𝕜 := ℝ) (c := r • (u : EuclideanSpace ℝ (Fin d))))).div_const _
  have hf0 (x : X) : f ⟨0, Metric.mem_closedBall_self zero_le_one⟩ x = 0 := by
    change shellResidual ℓ (fun x ↦ S x θ) θ (r • (0 : EuclideanSpace ℝ (Fin d))) x / r = 0
    simp [shellResidual]
  have hpt (s t : K) (x : X) : |f s x - f t x| ≤ Br r x * dist s t := by
    have h := (convex_closedBall θ r).norm_image_sub_le_of_norm_hasFDerivWithin_le'
      (fun q hq ↦ (hder x q (Metric.closedBall_subset_closedBall hrρ hq)).mono
        (Metric.closedBall_subset_closedBall hrρ)) (φ := innerSL ℝ (S x θ))
      (fun q hq ↦ by rw [← map_sub, innerSL_apply_norm]; exact hBr_point r hr hrρ x q hq)
      (hz r hr t) (hz r hr s)
    have he : f s x - f t x =
        (ℓ x (z r s) - ℓ x (z r t) - ⟪S x θ, z r s - z r t⟫) / r := by
      simp [f, shellClass, shellResidual, z, inner_sub_right, ← sub_div]
      ring
    rw [he, abs_div, abs_of_pos hr]
    apply (div_le_iff₀ hr).mpr
    rw [Real.norm_eq_abs, innerSL_apply_apply] at h
    have hdist : ‖z r s - z r t‖ = r * dist s t := by
      dsimp [z]
      rw [add_sub_add_left_eq_sub, ← smul_sub, norm_smul, Real.norm_of_nonneg hr.le]
      rfl
    rw [hdist] at h
    convert h using 1 <;> norm_num <;> ring
  have hLp (u : K) : MemLp (f u) 6 ν := by
    refine (hBrLp r hr hrρ).mono' (hf u).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
    have h := hpt u ⟨0, Metric.mem_closedBall_self zero_le_one⟩ x
    rw [hf0, sub_zero] at h
    have hd : dist u (⟨0, Metric.mem_closedBall_self zero_le_one⟩ : K) ≤ 1 := u.property
    rw [Real.norm_eq_abs]
    exact h.trans (by simpa using mul_le_mul_of_nonneg_left hd (show 0 ≤ Br r x from ENNReal.toReal_nonneg))
  refine ⟨hf,hLp,?_,?_⟩
  · intro x
    have hcℓ : ContinuousOn (ℓ x) (Metric.closedBall θ ρ) :=
      fun q hq ↦ (hder x q hq).continuousWithinAt
    have hcont := hcℓ.comp_continuous (hzm r) (hzρ r hr hrρ)
    exact ((hcont.sub continuous_const).sub
      ((continuous_const.inner (continuous_subtype_val.const_smul r)))).div_const r
  · intro s t
    rw [hL]
    have hi := integrable_pow_of_memLp ((hLp s).sub (hLp t)) 6 (by norm_num)
    have hj := (integrable_pow_of_memLp (hBrLp r hr hrρ) 6 (by norm_num)).mul_const (dist s t ^ 6)
    rw [← integral_mul_const]
    apply integral_mono hi hj
    intro x
    have h := pow_le_pow_left₀ (abs_nonneg _) (hpt s t x) 6
    simpa [← abs_pow, abs_of_nonneg (show 0 ≤ (f s x - f t x)^6 by positivity), mul_pow] using h


end Asymptotics.Chaining
end
