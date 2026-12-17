module

public import Asymptotics.Basic.SmoothingPenalty
public import Asymptotics.Families.LeftEMGEdgeRace
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Gaussian smoothing of a translated exponential edge

Couple the positive gaps above the minimum by exponential spacings.
The finite race penalty converges uniformly on compact sets of
positive-width trials. This extends the fixed-trial calculation to
moving displacement and width, including random trials pathwise.

## Deviations

The criterion here has rate fixed at its true value. Its convergence
assumes a good spacing path and a strictly positive limiting width.
The zero-width decision and the profiled rate are separate questions.
-/

public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics.LeftEMGEdgePenalty

open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftEMGEdgeRace SmoothingPenalty

theorem loss_kernel : Kernel loss := by
  refine ⟨loss_continuous, loss_nonneg, loss_antitone, ?_⟩
  obtain ⟨C,_,hC⟩ := loss_bound 0
  refine ((integrableOn_exp_neg_Ioi (0 : ℝ)).const_mul C).mono'
    loss_continuous.aestronglyMeasurable ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with z hz
  rw [Real.norm_of_nonneg (loss_nonneg z)]
  exact hC z (le_of_lt hz)

variable {x : ℕ → ℝ}

/-- The intercept is random but common to all sample sizes. -/
theorem gap_bound (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail) :
    ∃ B : ℝ, ∀ i : ℕ, 1 / 2 * (i : ℝ) - B ≤ gap x i := by
  apply affine_of_eventually
  obtain ⟨N,hN⟩ := hg
  filter_upwards [eventually_ge_atTop N] with i hi
  rw [gap_eq x hx]
  linarith only [hx 1, hN i hi]

theorem penalty_summable (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    (D : ℝ) {T : ℝ} (hT : 0 < T) :
    Summable fun i ↦ loss ((gap x i - D) / T) := by
  obtain ⟨_,hb⟩ := gap_bound hx hg
  exact loss_kernel.summable (by norm_num : (0 : ℝ) < 1 / 2) hb D hT

theorem penalty_tendsto (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    {ι : Type*} {l : Filter ι} {u : ι → ℕ} {d t : ι → ℝ} {D T : ℝ}
    (hu : Tendsto u l atTop) (hd : Tendsto d l (𝓝 D))
    (ht : Tendsto t l (𝓝 T)) (hT : 0 < T) :
    Tendsto (fun j ↦ ∑ i ∈ Finset.range (u j - 1), loss ((raceGap (u j) x i - d j) / t j))
      l (𝓝 (∑' i, loss ((gap x i - D) / T))) := by
  obtain ⟨B,hb⟩ := gap_bound hx hg
  apply loss_kernel.tendsto_sum (by norm_num : (0 : ℝ) < 1 / 2)
    (Y := fun j ↦ raceGap (u j) x) (B := B)
    ((tendsto_sub_atTop_nat 1).comp hu) (fun i ↦ (raceGap_tendsto x i).comp hu) _ hd ht hT
  refine .of_forall fun j i hi ↦ (hb i).trans (gap_le_raceGap hx ?_)
  change i < u j - 1 at hi
  omega

theorem penalty_uniform (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    {X : Type*} [TopologicalSpace X] {K : Set X} {d t : X → ℝ}
    (hK : IsCompact K) (hd : ContinuousOn d K) (ht : ContinuousOn t K)
    (hp : ∀ z ∈ K, 0 < t z) :
    TendstoUniformlyOn
      (fun n z ↦ ∑ i ∈ Finset.range (n - 1), loss ((raceGap n x i - d z) / t z))
      (fun z ↦ ∑' i, loss ((gap x i - d z) / t z)) atTop K := by
  obtain ⟨B,hb⟩ := gap_bound hx hg
  apply loss_kernel.uniform_sum (by norm_num : (0 : ℝ) < 1 / 2)
    (Y := fun n ↦ raceGap n x) (B := B)
    (tendsto_sub_atTop_nat 1) (raceGap_tendsto x) _ hK hd ht hp
  exact .of_forall fun n i hi ↦ (hb i).trans (gap_le_raceGap hx (by omega))

/-- The minimum contributes one additional loss. The curvature cost
vanishes, even along moving trials. -/
theorem criterion_tendsto (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    {ι : Type*} {l : Filter ι} {u : ι → ℕ} {d t : ι → ℝ} {D T : ℝ}
    (hu : Tendsto u l atTop) (hd : Tendsto d l (𝓝 D))
    (ht : Tendsto t l (𝓝 T)) (hT : 0 < T) :
    Tendsto (fun j ↦ raceCriterion (u j) x (t j) (d j)) l (𝓝 (criterion x T D)) := by
  have hzero : Tendsto (fun j ↦ t j ^ 2 / (2 * (u j : ℝ))) l (𝓝 0) := by
    have hinv := tendsto_inv_atTop_zero.comp
      ((tendsto_natCast_atTop_atTop (R := ℝ)).comp hu)
    rw [show (fun j ↦ t j ^ 2 / (2 * (u j : ℝ))) =
         (fun j ↦ t j ^ 2 / 2 * (u j : ℝ)⁻¹) from funext fun j ↦ by ring]
    simpa only [mul_zero, Function.comp_def] using (((ht.pow 2).div_const 2).mul hinv)
  have hmin := loss_continuous.continuousAt.tendsto.comp (hd.neg.div ht hT.ne')
  simpa only [sub_zero, raceCriterion, criterion, Function.comp_def, Pi.div_apply] using
    (((hd.sub hzero).sub hmin).sub (penalty_tendsto hx hg hu hd ht hT))

theorem criterion_continuousOn (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    {X : Type*} [TopologicalSpace X] {K : Set X} {d t : X → ℝ}
    (hd : ContinuousOn d K) (ht : ContinuousOn t K) (hp : ∀ z ∈ K, 0 < t z) :
    ContinuousOn (fun z ↦ criterion x (t z) (d z)) K := by
  obtain ⟨B,hb⟩ := gap_bound hx hg
  intro z hz
  have htail := loss_kernel.tendsto_tsum (by norm_num : (0 : ℝ) < 1 / 2)
    hb (hd z hz).tendsto (ht z hz).tendsto (hp z hz)
  have hhead := loss_continuous.continuousAt.tendsto.comp
    ((hd z hz).tendsto.neg.div (ht z hz).tendsto (hp z hz).ne')
  exact ((hd z hz).tendsto.sub hhead).sub htail

/-- Compact convergence of the full fixed-rate edge contrast. -/
theorem criterion_uniform (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    {X : Type*} [TopologicalSpace X] {K : Set X} {d t : X → ℝ}
    (hK : IsCompact K) (hd : ContinuousOn d K) (ht : ContinuousOn t K)
    (hp : ∀ z ∈ K, 0 < t z) :
    TendstoUniformlyOn (fun n z ↦ raceCriterion n x (t z) (d z))
      (fun z ↦ criterion x (t z) (d z)) atTop K := by
  apply (tendstoLocallyUniformlyOn_iff_tendstoUniformlyOn_of_compact hK).mp
  apply tendstoLocallyUniformlyOn_iff_forall_tendsto.mpr
  intro z hz
  have h₁ : Tendsto Prod.fst ((atTop : Filter ℕ) ×ˢ 𝓝[K] z) atTop := tendsto_fst
  have h₂ : Tendsto Prod.snd ((atTop : Filter ℕ) ×ˢ 𝓝[K] z) (𝓝[K] z) := tendsto_snd
  have hlim := (criterion_continuousOn hx hg hd ht hp z hz).tendsto.comp h₂
  have htrial := criterion_tendsto hx hg h₁ ((hd z hz).tendsto.comp h₂)
    ((ht z hz).tendsto.comp h₂) (hp z hz)
  exact (hlim.prodMk_nhds htrial).mono_right (nhds_le_uniformity _)

end Asymptotics.LeftEMGEdgePenalty
