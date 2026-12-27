module

public import Asymptotics.Families.FKMLRegularLikelihood
public import Asymptotics.Families.FKMLSupport
public import Asymptotics.Basic.Empirical
import all Asymptotics.Families.FKMLGlobalUSC
public import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Root-n likelihood windows for regular FKML

One square-integrable envelope per end controls all simultaneous location,
scale and shape changes. This also covers a newly finite end at shape zero.

## Deviations
Issue #114. The conclusion controls support. Uniform likelihood remainders
and localization of the global optimizer are separate questions.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal

namespace Asymptotics.FKMLRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- The increments of convergent empirical averages of squares give a
uniform bound on all observations, requiring only a second moment. -/
theorem maximum_small {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (s : IIDSample P ν) {f : X → ℝ} (hm : Measurable f) (hf : MemLp f 2 ν)
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ i < n, |f (s.obs i ω)| < ε * sqrt (n : ℝ) := by
  filter_upwards [s.empiricalMean_tendsto_ae (hm.pow_const 2) hf.integrable_sq] with ω hw
  let g (i : ℕ) := f (s.obs i ω)
  let M (n : ℕ) := empiricalMean s (fun x ↦ f x ^ 2) n ω
  have ht : Tendsto (fun n : ℕ ↦ ((n : ℝ) + 1)⁻¹) atTop (𝓝 0) :=
    (tendsto_atTop_add_const_right _ _ tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hi : Tendsto (fun n : ℕ ↦ (g n) ^ 2 / ((n : ℝ) + 1)) atTop (𝓝 0) := by
    have hl := (((hw.comp (tendsto_add_atTop_nat 1)).sub hw).add (hw.mul ht))
    rw [sub_self, mul_zero, add_zero] at hl
    refine hl.congr' ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
    simp only [Function.comp_apply, empiricalMean, Finset.sum_range_succ, smul_eq_mul,
      Nat.cast_add, Nat.cast_one, g]
    field_simp
    ring
  obtain ⟨N, hN⟩ := eventually_atTop.1 (hi.eventually_lt_const (show 0 < ε ^ 2 by positivity))
  have early : ∀ᶠ n : ℕ in atTop, ∀ j : Fin N, g j ^ 2 < (n : ℝ) * ε ^ 2 := by
    apply eventually_all.mpr
    intro j
    exact (tendsto_natCast_atTop_atTop.eventually_gt_atTop (g j ^ 2 / ε ^ 2)).mono
      fun _ h ↦ (div_lt_iff₀ (by positivity)).mp h
  filter_upwards [early] with n hn i hin
  have h : g i ^ 2 < (n : ℝ) * ε ^ 2 := by
    by_cases hlt : i < N
    · exact hn ⟨i, hlt⟩
    have he := (div_lt_iff₀ (by positivity : 0 < (i : ℝ) + 1)).mp (hN i (le_of_not_gt hlt))
    have hi' : (i : ℝ) + 1 ≤ n := by exact_mod_cast hin
    rw [mul_comm]
    exact he.trans_le (mul_le_mul_of_nonneg_left hi' (sq_nonneg _))
  apply lt_of_pow_lt_pow_left₀ 2 (by positivity)
  rw [sq_abs, mul_pow, sq_sqrt (by positivity), mul_comm]
  exact h

def guardSize (a p : ℝ) := 2 * p ^ (-a) + tail (-a) p

variable {a b p : ℝ}

theorem guard_memLp (ha : a < 1 / 2) : MemLp (guardSize a) 2 unitLaw :=
  ((power_memLp ha).const_mul 2).add (reflected_tail_memLp ha)

theorem guard_measurable (a : ℝ) : Measurable (guardSize a) := by
  unfold guardSize tail
  fun_prop

private theorem guard_identity (a : ℝ) (hp : 0 < p) :
    guardSize a p = (2 + tail a p) / p ^ a := by
  rw [guardSize, Real.rpow_neg hp.le, add_div, div_eq_mul_inv]
  congr 1
  by_cases hz : a = 0
  · simp [hz]
  simp only [tail, ite_eq_right hz, ite_eq_right (neg_ne_zero.mpr hz), Real.rpow_neg hp.le]
  have hn := (rpow_pos_of_pos hp a).ne'
  field_simp
  ring

private theorem feasible_end {d r m l t : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1)
    (hd : d ≤ tail a p + m) (hm : m ≤ r) (hl : -r ≤ l) (ht : t ≤ r)
    (ha : a + t ≤ 1) (hg : r * guardSize a p < 1) (hr : 0 ≤ r) :
    a + t ≤ 0 ∨ d < exp l / (a + t) := by
  rcases le_or_gt (a + t) 0 with h|h
  · exact Or.inl h
  apply Or.inr
  rw [lt_div_iff₀ h]
  rw [guard_identity a hp.1, ← mul_div_assoc, div_lt_iff₀ (rpow_pos_of_pos hp.1 _),
    one_mul] at hg
  have he : tail a p * a = 1 - p ^ a := by
    by_cases hz : a = 0
    · simp [hz]
    rw [tail, ite_eq_right hz, div_mul_cancel₀ _ hz]
  have h1 := mul_le_mul_of_nonneg_right (hd.trans (add_le_add_right hm _)) h.le
  have h2 := mul_le_mul_of_nonneg_left ht (tail_pos_local a hp).le
  have h3 := mul_le_mul_of_nonneg_left ha hr
  linarith only [he, hg, h1, h2, h3, hl, Real.add_one_le_exp l]

variable {q : Chart} {h : ScoreSpace}

/-- A single envelope test protects both ends of an observation simultaneously. -/
theorem window_interior (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hq : move q h ∈ domain)
    (hl : ‖h‖ * guardSize q.2.1 p < 1)
    (hr : ‖h‖ * guardSize q.2.2 (1 - p) < 1) :
    ∃ u ∈ Ioo (0 : ℝ) 1, physical (move q h) u = physical q p := by
  have hc (i : Fin 4) : -‖h‖ ≤ h i ∧ h i ≤ ‖h‖ := abs_le.mp (PiLp.norm_apply_le h i)
  have hp' : 1 - p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩
  apply interior_witness hq
  · have he := feasible_end (a := q.2.1) (d := tail q.2.1 p - tail q.2.2 (1 - p) + h 0)
      hp (by linarith [tail_pos_local q.2.2 hp']) (hc 0).2 (hc 1).1 (hc 2).2
      hq.2.1.2 hl (norm_nonneg h)
    refine he.imp_right fun hh ↦ ?_
    change q.1.1 + q.1.2 * h 0 - physical q p < q.1.2 * exp (h 1) / (q.2.1 + h 2)
    rw [mul_div_assoc]
    unfold physical
    linarith only [mul_lt_mul_of_pos_left hh hs]
  · have he := feasible_end (a := q.2.2) (d := tail q.2.2 (1 - p) - tail q.2.1 p + -h 0)
      hp' (by linarith [tail_pos_local q.2.1 hp]) (neg_le.mp (hc 0).1) (hc 1).1 (hc 3).2
      hq.2.2.2 hr (norm_nonneg h)
    refine he.imp_right fun hh ↦ ?_
    change physical q p - (q.1.1 + q.1.2 * h 0) < q.1.2 * exp (h 1) / (q.2.2 + h 3)
    rw [mul_div_assoc]
    unfold physical
    linarith only [mul_lt_mul_of_pos_left hh hs]

private theorem product_small {R g : ℝ} {n : ℕ} (hR : 0 < R) (hn : 0 < n)
    (hh : ‖h‖ ≤ R / sqrt (n : ℝ)) (hg : |g| < R⁻¹ * sqrt (n : ℝ)) : ‖h‖ * g < 1 := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  calc
    _ ≤ ‖h‖ * |g| := mul_le_mul_of_nonneg_left (le_abs_self _) (norm_nonneg _)
    _ ≤ R / sqrt (n : ℝ) * |g| := mul_le_mul_of_nonneg_right hh (abs_nonneg _)
    _ < R / sqrt (n : ℝ) * (R⁻¹ * sqrt (n : ℝ)) := mul_lt_mul_of_pos_left hg (by positivity)
    _ = 1 := by field_simp

private theorem sample_interior (s : IIDSample P unitLaw) :
    ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo (0 : ℝ) 1 := by
  apply ae_all_iff.mpr
  intro i
  exact ((s.law i).ae_iff (p := fun u ↦ u ∈ Ioo (0 : ℝ) 1)
      (measurableSet_setOfPred.mp measurableSet_Ioo)).mpr (ae_restrict_mem measurableSet_Ioo)

theorem regular_window (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (ha : q.2.1 < 1 / 2) (hb : q.2.2 < 1 / 2) (R : ℝ) (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ h : ScoreSpace, ‖h‖ ≤ R / sqrt (n : ℝ) →
      move q h ∈ domain → ∀ i < n, ∃ u ∈ Ioo (0 : ℝ) 1,
        physical (move q h) u = physical q (s.obs i ω) := by
  have hu := sample_interior s
  have hl := maximum_small s (guard_measurable _) (guard_memLp ha) (inv_pos.mpr hR)
  have hr := maximum_small s ((guard_measurable _).comp reflection.measurable)
    ((guard_memLp hb).comp_measurePreserving reflection) (inv_pos.mpr hR)
  filter_upwards [hu, hl, hr] with ω hω hL hR'
  filter_upwards [eventually_gt_atTop (0 : ℕ), hL, hR'] with n hn h₁ h₂
  intro h hh hq i hi
  exact window_interior hs (hω i) hq (product_small hR hn hh (h₁ i hi))
    (product_small hR hn hh (h₂ i hi))

/-- One probability-one event handles every bounded local alternative,
including random choices and every choice of held coordinates. -/
theorem all_regular_windows (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (ha : q.2.1 < 1 / 2) (hb : q.2.2 < 1 / 2) :
    ∀ᵐ ω ∂P, ∀ R : ℝ, ∀ᶠ n : ℕ in atTop, ∀ h : ScoreSpace, ‖h‖ ≤ R / sqrt (n : ℝ) →
      move q h ∈ domain → ∀ i < n, 0 < density (physical q (s.obs i ω)) (move q h) := by
  filter_upwards [ae_all_iff.mpr (fun k : ℕ ↦ regular_window s hs ha hb
    (k + 1) (by positivity))] with ω hω
  intro R
  obtain ⟨k, hk⟩ := exists_nat_gt R
  filter_upwards [hω k] with n hn
  intro h hh hq i hi
  obtain ⟨u, hu, he⟩ := hn h (hh.trans (div_le_div_of_nonneg_right
    (by linarith : R ≤ (k : ℝ) + 1) (sqrt_nonneg _))) hq i hi
  rw [← he, density_on hq hu]
  exact weight_pos hq hu

open InnerProductSpace ProbabilityTheory

theorem sample_gradient {n : ℕ} {u : Fin n → ℝ}
    (hs : 0 < q.1.2) (hu : ∀ i, u i ∈ Ioo (0 : ℝ) 1) :
    HasGradientAt (sampleLog q u) (totalScore q u) 0 := by
  have hd := (sample_analytic hs hu).differentiableAt.hasFDerivAt
  rw [hasGradientAt_iff_hasFDerivAt]
  suffices he : fderiv ℝ (sampleLog q u) 0 = toDual ℝ ScoreSpace (totalScore q u) by
    rwa [← he]
  ext v
  have hline : HasDerivAt (fun t : ℝ ↦ t • v) v 0 := by
    simpa using (hasDerivAt_id (0 : ℝ)).smul_const v
  exact (hd.comp_hasDerivAt_of_eq 0 hline (by simp)).unique (sample_deriv hs hu v)

/-- The Gaussian limit is for the gradient of the actual fixed-data log likelihood. -/
theorem gradient_clt [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (sqrt (n : ℝ))⁻¹ •
        gradient (sampleLog q (fun i : Fin n ↦ s.obs i ω)) 0)
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information q.2.1 q.2.2)) := by
  refine (vector_clt ha hb s).congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [sample_interior s] with ω hω
  rw [normalizedScore_eq_fin, (sample_gradient hs (fun i : Fin n ↦ hω i)).gradient]
  rfl

end Asymptotics.FKMLRegular
