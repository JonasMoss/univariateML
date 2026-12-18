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

structure ShellSixFields {X : Type*} [MeasurableSpace X] (ν : Measure X)
    (θ : EuclideanSpace ℝ (Fin d)) (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ) (score : X → (EuclideanSpace ℝ (Fin d))) where
  radius : ℝ
  radius_pos : 0 < radius
  lipschitz : ℝ → ℝ≥0
  bounded : ∃ L : ℝ≥0, ∀ r, 0 < r → r ≤ radius → lipschitz r ≤ L
  vanishing : Tendsto lipschitz (𝓝[>] 0) (𝓝 0)
  measurable_shell : ∀ r, 0 < r → r ≤ radius → ∀ u, Measurable (shellClass ℓ score θ r u)
  lp_shell : ∀ r, 0 < r → r ≤ radius → ∀ u, MemLp (shellClass ℓ score θ r u) 6 ν
  continuous_shell : ∀ r, 0 < r → r ≤ radius → ∀ x,
    Continuous (fun u ↦ shellClass ℓ score θ r u x)
  lip_shell : ∀ r, 0 < r → r ≤ radius → ∀ s t,
    (∫ x, (shellClass ℓ score θ r s x - shellClass ℓ score θ r t x)^6 ∂ν) ≤
      (lipschitz r : ℝ)^6 * dist s t ^ 6

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
    {θ : EuclideanSpace ℝ (Fin d)} {ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ} {score : X → (EuclideanSpace ℝ (Fin d))}

/-- A radius-independent sixth moment constant, with the vanishing shell
Lipschitz factor retained outside the geometric constant. -/
theorem ShellSixFields.shell_moment (H : ShellSixFields ν θ ℓ score)
    (hd : 0 < d) (hd6 : d < 6) (sample : IIDSample P ν) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ r, 0 < r → r ≤ H.radius → ∀ n,
    (∫⁻ w, ⨆ u : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1), ENNReal.ofReal |empiricalProcess sample
      (shellClass ℓ score θ r) n u w| ^ (6 : ℕ) ∂P)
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
  let f := shellClass ℓ score θ r
  let G := empiricalProcess sample f n
  let z : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin d))) 1) := ⟨0, Metric.mem_closedBall_self zero_le_one⟩
  have hz (w : Ω) : G z w = 0 := by
    have hfz (x : X) : f z x = 0 := by
      change shellResidual ℓ score θ (r • (0 : (EuclideanSpace ℝ (Fin d)))) x / r = 0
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
theorem ShellSixFields.shell_tail (H : ShellSixFields ν θ ℓ score)
    (hd : 0 < d) (hd6 : d < 6) (sample : IIDSample P ν) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ r, 0 < r → r ≤ H.radius → ∀ n (a : ℝ), 0 < a →
      P {w | ¬ ∀ u, |empiricalProcess sample (shellClass ℓ score θ r) n u w| < a}
        ≤ C * (H.lipschitz r : ℝ≥0∞)^6 / ENNReal.ofReal a ^ (6 : ℕ) := by
  obtain ⟨C,hC,hb⟩ := H.shell_moment hd hd6 sample
  refine ⟨C,hC,?_⟩
  intro r hr hrH n a ha
  let f := shellClass ℓ score θ r
  let G := empiricalProcess sample f n
  let K := Metric.closedBall (0 : EuclideanSpace ℝ (Fin d)) 1
  let z : K := ⟨0, Metric.mem_closedBall_self zero_le_one⟩
  have hz (w : Ω) : G z w = 0 := by
    have hfz (x : X) : f z x = 0 := by
      change shellResidual ℓ score θ (r • (0 : EuclideanSpace ℝ (Fin d))) x / r = 0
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
theorem ShellSixFields.peeling (H : ShellSixFields ν θ ℓ score)
    (hd : 0 < d) (hd6 : d < 6) (sample : IIDSample P ν)
    (ε : ℝ) (he : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > 0, δ ≤ H.radius ∧ ∀ n : ℕ, 0 < n →
      P {w | ¬ ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ →
        Real.sqrt (n : ℝ) * |empiricalProcess sample
          (shellResidual ℓ score θ) n h w| ≤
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
    |empiricalProcess sample (shellClass ℓ score θ (r j)) n u w| < a * 2^j}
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
      (shellClass ℓ score θ (r j)) n u w| < a*2^j := by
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
  have hscale : empiricalProcess sample (shellClass ℓ score θ (r j)) n u w =
      empiricalProcess sample (shellResidual ℓ score θ) n h w / r j := by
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
  have hst' : s * |empiricalProcess sample (shellResidual ℓ score θ) n h w| ≤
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


end Asymptotics.Chaining
end
