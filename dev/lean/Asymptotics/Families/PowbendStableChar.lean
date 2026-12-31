module

public import Asymptotics.Families.PowbendStableCenter
public import Mathlib.MeasureTheory.Measure.LevyConvergence
public import Mathlib.Probability.Independence.CharacteristicFunction
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Characteristic functions for normalized stable fluctuations

The row transform is expanded after subtracting the compensation.
The remaining deterministic phase contributes a negligible quadratic
term even at the borderline of the first moment.

## Deviations

Only the marginal rank score is considered, with no claim about
joint convergence with the exponent score.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s : ℝ}

def row (s : ℝ) (n k : ℕ) := scaled s n k - baseline s n
def correction (t b : ℝ) := phase t b - 1 - (↑(t*b) : ℂ) * Complex.I

theorem phase_int (hs : 1 < s) (n : ℕ) (t : ℝ) :
    Integrable (fun k ↦ phase t (scaled s n k)) (μ s) := by
  let _ := prob (valid hs le_rfl)
  exact (integrable_const (1 : ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ (phase_norm _ _).le)

theorem linear_int (hs : 1 < s) (hu : s < 3) (hn : 0 < n) (t : ℝ) :
    Integrable (fun k ↦ (↑(t * centre s (scaled s n k)) : ℂ) * Complex.I) (μ s) :=
  ((centre_int hs hu hn).const_mul t).ofReal.mul_const _

theorem comp_limit (hs : 1 < s) (hu : s < 3) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℂ) * (∫ k, comp s t (scaled s n k) ∂μ s))
      atTop (𝓝 (exponent s t)) := by
  let _ := prob (valid hs le_rfl)
  have ht := (comp_test hs hu (le_refl |t|)).mean_limit hs
    (fun n hn ↦ ((phase_int hs n t).sub (integrable_const _)).sub (linear_int hs hu hn t))
  simpa only [exponent,Complex.real_smul,Complex.ofReal_natCast,Complex.ofReal_inv,
    div_eq_inv_mul] using ht

theorem correction_limit (hs : 1 < s) (hu : s < 3) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℂ) * correction t (baseline s n)) atTop (𝓝 0) := by
  have ht := (baseline_square hs hu).const_mul ((exp 1 + 3) * t ^ 2)
  rw [mul_zero] at ht
  rw [tendsto_zero_iff_norm_tendsto_zero]
  refine squeeze_zero (fun _ ↦ norm_nonneg _) (fun n ↦ ?_) ht
  rw [norm_mul,Complex.norm_natCast]
  refine (mul_le_mul_of_nonneg_left (quadratic (t * baseline s n)) (Nat.cast_nonneg n)).trans ?_
  exact le_of_eq (by ring)

theorem phase_sub (t x y : ℝ) : phase t (x - y) = phase t (-y) * phase t x := by
  unfold phase
  rw [← Complex.exp_add]
  congr 1
  push_cast
  ring

theorem row_identity (hs : 1 < s) (hu : s < 3) (hn : 0 < n) (t : ℝ) :
    charFun ((μ s).map (row s n)) t - 1 =
      phase t (-baseline s n) *
        ((∫ k, comp s t (scaled s n k) ∂μ s) - correction t (baseline s n)) := by
  let _ := prob (valid hs le_rfl)
  have he : charFun ((μ s).map (row s n)) t =
      ∫ k, phase t (scaled s n k - baseline s n) ∂μ s := by
    rw [charFun_apply_real,integral_map Measurable.of_discrete.aemeasurable (by fun_prop)]
    simp only [phase,row,Complex.ofReal_mul]
  rw [he]
  simp_rw [phase_sub]
  have h : phase t (-baseline s n) * phase t (baseline s n) = 1 := by
    rw [← phase_sub,sub_self]
    simp [phase]
  unfold comp correction
  rw [integral_const_mul,
    integral_sub (show Integrable (fun k ↦ phase t (scaled s n k) - 1) (μ s)
      from (phase_int hs n t).sub (integrable_const 1)) (linear_int hs hu hn t),
    integral_sub (phase_int hs n t) (integrable_const _),integral_const,probReal_univ,one_smul,
    integral_mul_const,integral_complex_ofReal,integral_const_mul]
  unfold baseline at *
  linear_combination h

theorem row_limit (hs : 1 < s) (hu : s < 3) (t : ℝ) :
    Tendsto (fun n ↦ charFun ((μ s).map (row s n)) t ^ n) atTop
      (𝓝 (characteristic s t)) := by
  have hc : Continuous (fun b ↦ phase t (-b)) := by unfold phase; fun_prop
  have ht := (hc.continuousAt.tendsto.comp (baseline_limit hs hu)).mul
    ((comp_limit hs hu t).sub (correction_limit hs hu t))
  have hz : phase t (-0) = 1 := by simp [phase]
  simp only [Function.comp_apply,hz,one_mul,sub_zero] at ht
  have h : Tendsto (fun n : ℕ ↦ (n : ℂ) * (charFun ((μ s).map (row s n)) t - 1))
      atTop (𝓝 (exponent s t)) := by
    apply ht.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [row_identity hs hu hn]
    ring
  simpa only [characteristic,add_sub_cancel] using Complex.tendsto_one_add_pow_exp_of_tendsto h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P (μ s))

def fluctuation (n : ℕ) (ω : Ω) := ∑ i ∈ Finset.range n, row s n (sample.obs i ω)

omit [IsProbabilityMeasure P] in
theorem fluctuation_eq (n : ℕ) (ω : Ω) :
    fluctuation sample n ω =
      total (data sample n ω) / scale s n - n * baseline s n := by
  simp only [fluctuation,total,row,scaled,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,data,
    ← Finset.sum_div,← Fin.sum_univ_eq_sum_range]

omit [IsProbabilityMeasure P] in
theorem fluctuation_meas (n : ℕ) : AEMeasurable (fluctuation sample n) P :=
  Finset.aemeasurable_fun_sum _ fun i _ ↦
    (show Measurable (row s n) from Measurable.of_discrete).comp_aemeasurable
      (sample.law i).aemeasurable

omit [IsProbabilityMeasure P] in
theorem fluctuation_char (hs : 1 < s) (hu : s < 3) (t : ℝ) :
    Tendsto (fun n ↦ charFun (P.map (fluctuation sample n)) t) atTop
      (𝓝 (characteristic s t)) := by
  refine (row_limit hs hu t).congr fun n ↦ ?_
  let Y := fun i ↦ row s n ∘ sample.obs i
  have hind : iIndepFun Y P := sample.independent.comp (fun _ ↦ row s n)
    (fun _ ↦ Measurable.of_discrete)
  have hid (i) : IdentDistrib (Y i) (row s n) P (μ s) :=
    ((sample.law i).identDistrib HasLaw.id).comp Measurable.of_discrete
  change _ = charFun (P.map (fun ω ↦ ∑ i ∈ Finset.range n, Y i ω)) t
  rw [(hind.restrict _).charFun_map_fun_finsetSum_eq_prod
    (fun i _ ↦ (hid i).aemeasurable_fst)]
  simp [fun i ↦ (hid i).map_eq]

open BoundedContinuousFunction in
theorem exists_measure (hs : 1 < s) (hu : s < 3) (sample : IIDSample P (μ s)) :
    ∃ Q : Measure ℝ, IsProbabilityMeasure Q ∧ charFun Q = characteristic s := by
  let M (n : ℕ) : ProbabilityMeasure ℝ :=
    ⟨P.map (fluctuation sample n),⟨by rw [Measure.map_apply_of_aemeasurable
      (fluctuation_meas sample n) MeasurableSet.univ,preimage_univ,measure_univ]⟩⟩
  have ht : IsTightMeasureSet (range (fun n ↦ (M n : Measure ℝ))) :=
    isTightMeasureSet_of_tendsto_charFun (characteristic_cont hs hu)
      (fluctuation_char sample hs hu)
  have hK : IsCompact (closure (range M)) := by
    apply isCompact_closure_of_isTightMeasureSet
    convert ht using 1
    ext x
    constructor
    · rintro ⟨u,⟨n,rfl⟩,rfl⟩
      exact ⟨n,rfl⟩
    rintro ⟨n,rfl⟩
    exact ⟨M n,⟨n,rfl⟩,rfl⟩
  have hm : ∀ᶠ n in atTop, M n ∈ closure (range M) :=
    .of_forall fun n ↦ subset_closure (mem_range_self n)
  obtain ⟨Q, _, hq⟩ := hK.exists_mapClusterPt_of_frequently hm.frequently
  refine ⟨Q,inferInstance,funext fun t ↦ ?_⟩
  let F (R : ProbabilityMeasure ℝ) := charFun (R : Measure ℝ) t
  have hF : Continuous F := by
    apply continuous_iff_continuousAt.mpr
    intro R
    have h := (ProbabilityMeasure.tendsto_iff_forall_integral_rclike_tendsto ℂ).mp
      (show Tendsto id (𝓝 R) (𝓝 R) from tendsto_id) (innerProbChar t)
    change Tendsto F (𝓝 R) (𝓝 (F R))
    simpa [F,charFun_eq_integral_innerProbChar] using h
  have hh := hq.continuousAt_comp hF.continuousAt
  let l := 𝓝 (F Q) ⊓ Filter.map (F ∘ M) atTop
  let : NeBot l := hh
  exact tendsto_nhds_unique (f := id)
    (show Tendsto id l (𝓝 (F Q)) from tendsto_id'.2 inf_le_left)
    (show Tendsto id l (𝓝 (characteristic s t)) from
      inf_le_right.trans (fluctuation_char sample hs hu t))

theorem fluctuation_limit (hs : 1 < s) (hu : s < 3)
    {Q : Measure ℝ} [IsProbabilityMeasure Q] (hQ : charFun Q = characteristic s) :
    TendstoInDistribution (fluctuation sample) atTop id (fun _ ↦ P) Q := by
  apply TendstoInDistribution.of_tendsto_charFun (fluctuation_meas sample) aemeasurable_id
  intro t
  rw [Measure.map_id,hQ]
  exact fluctuation_char sample hs hu t

end
end Asymptotics.Powbend.Stable
end
