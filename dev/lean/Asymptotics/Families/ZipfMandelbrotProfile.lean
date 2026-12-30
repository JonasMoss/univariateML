module

public import Asymptotics.Families.ZipfMandelbrotMass
public import UnivariateML.Family.ZipfMandelbrotPair

set_option linter.style.header false

/-!
# Zipf–Mandelbrot power with an estimated endpoint

## Deviations

The endpoint transfer holds the shift fixed. It applies to measurable power estimates
from joint fits whose global maximization failure probability tends
to zero. The fitted endpoint may be chosen by profiling.
For a known endpoint of two, the last theorem also covers the identifiable
coordinate with both shapes free.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real UnivariateML.ZipfMandelbrot

namespace Asymptotics.ZipfMandelbrot.Exponent

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 1)

variable {r : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {v : ℝ} {s : V}
  (sample : IIDSample P ((model r v).law s))

theorem sample_log (n : ℕ) (ω : Ω) (p : V) :
    sampleLogLikelihood sample (model r v).logDensity n ω p =
      log (likelihood (p 0) v (observations sample n ω) (r + 1)) := by
  rw [sampleLogLikelihood_eq_fin, finLogLikelihood, likelihood, log_prod]
  · simp_rw [logDensity_eq]
    rfl
  · intro i _
    exact (mass_pos _ _ (sample.obs i ω)).ne'

def fixedShift (v : ℝ) : Set (ℝ × ℝ) := {q | q.2 = v}

theorem transfer {n : ℕ} (hn : 0 < n) (ω : Ω)
    (he : peak (observations sample n ω) = r + 1) {p : V} {k : ℕ}
    (hf : GlobalFit (fixedShift v) (observations sample n ω) k (p 0, v)) :
    IsMaxOn (sampleLogLikelihood sample (model r v).logDensity n ω) univ p := by
  have hx : ∀ i, 0 < observations sample n ω i := fun _ ↦ Nat.succ_pos _
  rw [profile_iff hn _ _ hx, he] at hf
  intro q _
  change sampleLogLikelihood _ _ _ _ q ≤ sampleLogLikelihood _ _ _ _ p
  rw [sample_log, sample_log]
  have hp : 0 < likelihood (q 0) v (observations sample n ω) (r + 1) :=
    Finset.prod_pos fun i _ ↦ mass_pos _ _ (sample.obs i ω)
  exact Real.log_le_log hp (hf.2.2 (q 0, v) rfl)

theorem joint_limit [IsProbabilityMeasure P] (hr : 0 < r) (hv : -1 < v)
    (hx : ∀ i, Measurable (sample.obs i)) (k : ℕ → Ω → ℕ)
    (m : EstimatorSequence Ω V)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ GlobalFit (fixedShift v) (observations sample n ω)
      (k n ω) (m.estimate n ω 0, v)}) atTop (𝓝 0)) :
    Consistent P m.estimate s ∧ Efficient P m.estimate s ((model r v).information s) := by
  let G (n : ℕ) := {ω | peak (observations sample n ω) = r + 1}
  have hm (n : ℕ) : MeasurableSet (G n) := by
    have hdata : Measurable (fun ω (i : Fin n) ↦ sample.obs i ω) :=
      Measurable.of_eval fun i ↦ hx i.val
    exact hdata (Set.to_countable {x : Fin n → Fin (r + 1) |
      peak (ranks x) = r + 1}).measurableSet
  have hg := tendsto_measure_compl_of_ae_eventually hm (eventual_peak sample)
  have ht := hfit.add hg
  rw [add_zero] at ht
  apply mle_limit hr hv sample m
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hω
  by_cases he : ω ∈ G n
  · exact Or.inl fun hf ↦ hω ⟨mem_univ _, transfer sample hn ω he hf⟩
  · exact Or.inr he

/-- With two ranks the identifiable coordinate is the power rescaled to
a fixed reference shift v. A measurable selection anywhere on the joint
maximizing curve gives the same limit in this coordinate. -/
theorem two_rank_limit [IsProbabilityMeasure P] (hv : -1 < v)
    (data : IIDSample P ((model 1 v).law s))
    (a b : ℕ → Ω → ℝ) (m : EstimatorSequence Ω V)
    (hcoord : ∀ n ω, m.estimate n ω 0 = a n ω * spacing (b n ω) / spacing v)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ FixedEndpointFit {u | -1 < u.2}
      (observations data n ω) 2 (a n ω, b n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate s ∧ Efficient P m.estimate s ((model 1 v).information s) := by
  apply mle_limit (by decide) hv data m
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hfit
    (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hbad hf
  have hf' : exponentFit v (fun i : Fin n ↦ data.obs i ω) (m.estimate n ω 0) := by
    rw [hcoord]
    exact (two_profile _ hf.1 hv _).mp hf
  apply hbad
  refine ⟨mem_univ _, fun q _ ↦ ?_⟩
  change sampleLogLikelihood _ _ _ _ q ≤ sampleLogLikelihood _ _ _ _ (m.estimate n ω)
  rw [sample_log, sample_log]
  have hp : 0 < likelihood (q 0) v (observations data n ω) 2 :=
    Finset.prod_pos fun i _ ↦ mass_pos _ _ (data.obs i ω)
  exact Real.log_le_log hp (hf' (mem_univ (q 0)))

end

end Asymptotics.ZipfMandelbrot.Exponent
