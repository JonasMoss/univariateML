module
public import Asymptotics.Families.SecondShell

set_option linter.style.header false
public section
open Metric Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.Chaining
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "K" => Metric.closedBall (0 : U) 1
def scalarShellZero : K := ⟨0,Metric.mem_closedBall_self zero_le_one⟩
local notation "z" => scalarShellZero
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- A radius-independent second moment constant, with the vanishing shell
Lipschitz factor retained outside the geometric constant. -/
theorem scalar_shell_moment (sample : IIDSample P ν)
    (f : ℝ → K → X → ℝ) (L : ℝ → ℝ≥0) (ρ : ℝ)
    (hzero : ∀ r x, f r z x = 0)
    (hm : ∀ r, 0<r → r≤ρ → ∀ u, Measurable (f r u))
    (hLp : ∀ r, 0<r → r≤ρ → ∀ u, MemLp (f r u) 2 ν)
    (hcont : ∀ r, 0<r → r≤ρ → ∀ x, Continuous (fun u ↦ f r u x))
    (hLip : ∀ r, 0<r → r≤ρ → ∀ s t, (∫ x,(f r s x-f r t x)^2 ∂ν)≤(L r : ℝ)^2*dist s t^2) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ r, 0 < r → r ≤ ρ → ∀ n,
    (∫⁻ w, ⨆ u : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin 1))) 1), ENNReal.ofReal |empiricalProcess sample
      (f r) n u w| ^ (2 : ℕ) ∂P)
      ≤ C * (L r : ℝ≥0∞)^2 := by
  obtain ⟨c,hc,hcov⟩ := compact_subtype_coveringExponent (by decide : 0 < (1:ℕ)) (isCompact_closedBall (0 : (EuclideanSpace ℝ (Fin 1))) 1)
  let β : ℝ≥0 := 1/8
  have hd' : (0 : ℝ) < ((1:ℕ):ℝ) := by norm_num
  have hd2' : ((1:ℕ):ℝ) < 2 := by norm_num
  have hβ : 0 < β := by norm_num [β]
  have hβ' : (β : ℝ) < (2-((1:ℕ):ℝ))/2 := by norm_num [β]
  refine ⟨kolmogorovConst 2 * constL c ((1:ℕ):ℝ) 2 2 β, ENNReal.mul_lt_top ENNReal.coe_lt_top
    (constL_lt_top hc.ne hd' (by norm_num) hd2' hβ'), ?_⟩
  intro r hr hrH n
  let fr := f r
  let G := empiricalProcess sample fr n
  have hz (w : Ω) : G z w = 0 := by
    simp [G, fr, empiricalProcess, normalizedScore, hzero]
  have hdist (u : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin 1))) 1)) : edist u z ≤ (1 : ℝ≥0) := by
    rw [edist_dist]
    apply ENNReal.ofReal_le_iff_le_toReal (by simp) |>.mpr
    change dist (u : (EuclideanSpace ℝ (Fin 1))) 0 ≤ 1
    exact u.property
  have hb := continuous_process_modulus_bound (p := 2) hcov hd' hd2' hβ
    (empiricalProcess_kolmogorov_pow (p := 2) (by decide) sample fr (hm r hr hrH)
      (hLp r hr hrH) (L r) (hLip r hr hrH) n)
    (empiricalProcess_continuous (p := 2) (by decide) (by decide) sample fr (hLp r hr hrH)
      (L r) (hLip r hr hrH) (hcont r hr hrH) n) 1
  calc
    _ ≤ (∫⁻ w, ⨆ (s : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin 1))) 1)) (t : {t : (Metric.closedBall (0 : (EuclideanSpace ℝ (Fin 1))) 1) // edist s t ≤ (1 : ℝ≥0)}),
        edist (G s w) (G t w) ^ (2 : ℝ) ∂P) := by
      apply lintegral_mono
      intro w
      refine iSup_le fun u ↦ le_iSup_of_le u (le_iSup_of_le ⟨z, hdist u⟩ ?_)
      simp [hz, edist_dist, ENNReal.rpow_ofNat, G, fr]
    _ ≤ _ := by
      convert hb using 1
      push_cast
      simp only [ENNReal.one_rpow, one_mul]
      ring


/-- Markov bound for the maximum on a fixed rescaled ball. -/
theorem scalar_shell_tail (sample : IIDSample P ν)
    (f : ℝ → K → X → ℝ) (L : ℝ → ℝ≥0) (ρ : ℝ)
    (hzero : ∀ r x, f r z x = 0)
    (hm : ∀ r, 0<r → r≤ρ → ∀ u, Measurable (f r u))
    (hLp : ∀ r, 0<r → r≤ρ → ∀ u, MemLp (f r u) 2 ν)
    (hcont : ∀ r, 0<r → r≤ρ → ∀ x, Continuous (fun u ↦ f r u x))
    (hLip : ∀ r, 0<r → r≤ρ → ∀ s t, (∫ x,(f r s x-f r t x)^2 ∂ν)≤(L r : ℝ)^2*dist s t^2) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ r, 0 < r → r ≤ ρ → ∀ n (a : ℝ), 0 < a →
      P {w | ¬ ∀ u, |empiricalProcess sample (f r) n u w| < a}
        ≤ C * (L r : ℝ≥0∞)^2 / ENNReal.ofReal a ^ (2 : ℕ) := by
  obtain ⟨C,hC,hb⟩ := scalar_shell_moment sample f L ρ hzero hm hLp hcont hLip
  refine ⟨C,hC,?_⟩
  intro r hr hrH n a ha
  let fr := f r
  let G := empiricalProcess sample fr n
  have hz (w : Ω) : G z w = 0 := by
    simp [G, fr, empiricalProcess, normalizedScore, hzero]
  have hG := empiricalProcess_kolmogorov_pow (p := 2) (by decide) sample fr (hm r hr hrH)
    (hLp r hr hrH) (L r) (hLip r hr hrH) n
  have hcont := empiricalProcess_continuous (p := 2) (by decide) (by decide) sample fr (hLp r hr hrH)
    (L r) (hLip r hr hrH) (hcont r hr hrH) n
  let B (w : Ω) := ⨆ u : K, ENNReal.ofReal |G u w| ^ (2 : ℕ)
  obtain ⟨D,hD,hdense⟩ := TopologicalSpace.exists_countable_dense K
  let : Countable D := hD
  let B' (w : Ω) := ⨆ u : D, edist (G u w) (G z w) ^ (2 : ℝ)
  have hm : AEMeasurable B' P := AEMeasurable.iSup fun u ↦ hG.aemeasurable_edist.pow_const _
  have he (w : Ω) : B w = B' w := by
    have hpoint (u : K) : ENNReal.ofReal |G u w| ^ (2 : ℕ) =
        edist (G u w) (G z w) ^ (2 : ℝ) := by
      simp [hz, edist_dist, ENNReal.rpow_ofNat]
    apply le_antisymm
    · let A : Set K := {u | edist (G u w) (G z w) ^ (2 : ℝ) ≤ B' w}
      have hclosed : IsClosed A := isClosed_le
        (ENNReal.continuous_rpow_const.comp (continuous_edist.comp ((hcont w).prodMk continuous_const)))
        continuous_const
      have hsub : D ⊆ A := fun u hu ↦ le_iSup (fun v : D ↦ edist (G v w) (G z w) ^ (2 : ℝ)) ⟨u,hu⟩
      have hcl := hclosed.closure_subset_iff.mpr hsub
      rw [hdense.closure_eq] at hcl
      exact iSup_le fun u ↦ (hpoint u).le.trans (hcl (mem_univ u))
    · exact iSup_le fun u ↦ (hpoint u).ge.trans (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ (2 : ℕ)) u)
  have hmB : AEMeasurable B P := hm.congr (ae_of_all _ fun w ↦ (he w).symm)
  calc
    _ ≤ P {w | ENNReal.ofReal a ^ (2 : ℕ) ≤ B w} := by
      apply measure_mono
      intro w hw
      push Not at hw
      obtain ⟨u,hu⟩ := hw
      exact (pow_le_pow_left' (ENNReal.ofReal_le_ofReal hu) 2).trans (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ (2 : ℕ)) u)
    _ ≤ (∫⁻ w, B w ∂P) / ENNReal.ofReal a ^ (2 : ℕ) :=
      meas_ge_le_lintegral_div hmB (by simp [ha]) (by finiteness)
    _ ≤ _ := ENNReal.div_le_div (hb r hr hrH n) le_rfl



end Asymptotics.Chaining
end
