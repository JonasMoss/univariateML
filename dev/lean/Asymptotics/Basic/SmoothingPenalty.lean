module

public import Mathlib.Analysis.SumIntegralComparisons
public import Mathlib.MeasureTheory.Integral.IntegralEqImproper
public import Mathlib.Topology.UniformSpace.LocallyUniformConvergence
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Infinite endpoint penalties on positive-width trials

For a decreasing, integrable penalty, an affine lower bound on mark depths
supplies a summable majorant even with moving displacements and widths.
The sample arrays may be truncated at any rank tending to infinity.

## Deviations

These are pathwise sufficient conditions for compact convergence in
the smoothing theorem. The sample rows must satisfy a common affine
lower bound on all retained depths eventually. The result does not
handle zero width, selection or the probability law of the arrivals.
-/

public section

open Filter MeasureTheory Set Topology

namespace Asymptotics.SmoothingPenalty

/-- Analytic conditions used for the penalty series. -/
structure Kernel (ψ : ℝ → ℝ) : Prop where
  cont : Continuous ψ
  nonneg : ∀ z, 0 ≤ ψ z
  anti : Antitone ψ
  integrable : IntegrableOn ψ (Ioi 0)

variable {ψ : ℝ → ℝ} {c B : ℝ} {E : ℕ → ℝ}

/-- An affine change of scale preserves summability by the integral test. -/
theorem Kernel.summable_affine (hψ : Kernel ψ) (hc : 0 < c) (B : ℝ) :
    Summable fun i : ℕ ↦ ψ (c * i - B) := by
  have hp := half_pos hc
  have ha : Antitone (fun x : ℝ ↦ ψ (c / 2 * x)) :=
    fun _ _ h ↦ hψ.anti (mul_le_mul_of_nonneg_left h hp.le)
  have hi : IntegrableOn (fun x : ℝ ↦ ψ (c / 2 * x)) (Ioi 0) :=
    (integrableOn_Ioi_comp_mul_left_iff ψ 0 hp).mpr (by simpa using hψ.integrable)
  apply ((ha.antitoneOn _).summable_of_integrableOn_Ioi_zero hi
    (fun _ _ ↦ hψ.nonneg _)).of_norm_bounded_eventually_nat
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (B / (c / 2)))]
    with i hi'
  rw [Real.norm_of_nonneg (hψ.nonneg _)]
  apply hψ.anti
  linarith only [(div_le_iff₀ hp).mp hi']

/-- An affine lower bound absorbs the initial segment, which need not be positive. -/
theorem affine_of_eventually (h : ∀ᶠ i : ℕ in atTop, c * (i : ℝ) ≤ E i) :
    ∃ B : ℝ, ∀ i : ℕ, c * (i : ℝ) - B ≤ E i := by
  obtain ⟨N,hN⟩ := eventually_atTop.mp h
  obtain ⟨B,hB⟩ := ((Finset.range N).finite_toSet.image
    (fun i : ℕ ↦ c * (i : ℝ) - E i)).bddAbove
  refine ⟨max B 0, fun i ↦ ?_⟩
  by_cases hi : i < N
  · have hh := hB (mem_image_of_mem _ (Finset.mem_range.mpr hi :
      i ∈ (Finset.range N : Set ℕ)))
    exact sub_le_comm.mp ((show c * i - E i ≤ B from hh).trans (le_max_left B 0))
  · exact (sub_le_self _ (le_max_right B 0)).trans (hN i (le_of_not_gt hi))

/-- A strong law for the depths suffices. -/
theorem affine_of_ratio (h : Tendsto (fun i : ℕ ↦ E i / (i : ℝ)) atTop (𝓝 1)) :
    ∃ B : ℝ, ∀ i : ℕ, 1 / 2 * (i : ℝ) - B ≤ E i := by
  apply affine_of_eventually
  filter_upwards [h.eventually (lt_mem_nhds (by norm_num : (1:ℝ)/2 < 1)),
    eventually_gt_atTop 0] with i hi hi'
  exact ((lt_div_iff₀ (Nat.cast_pos.mpr hi')).mp hi).le

variable {ι : Type*} {l : Filter ι} {d t : ι → ℝ} {d₀ t₀ : ℝ} {Y : ι → ℕ → ℝ}

/-- A single summable majorant works along every sufficiently late trial. -/
theorem Kernel.envelope (hψ : Kernel ψ) (hc : 0 < c) (B : ℝ)
    (hd : Tendsto d l (𝓝 d₀)) (ht : Tendsto t l (𝓝 t₀)) (hp : 0 < t₀) :
    ∃ u : ℕ → ℝ, Summable u ∧ (∀ i, 0 ≤ u i) ∧
      ∀ᶠ a in l, ∀ (i : ℕ) (y : ℝ), c * i - B ≤ y → ‖ψ ((y - d a) / t a)‖ ≤ u i := by
  have hk : 0 < c / t₀ := div_pos hc hp
  let D := (B + d₀) / t₀ + 1
  refine ⟨_, hψ.summable_affine (half_pos hk) D, fun _ ↦ hψ.nonneg _, ?_⟩
  have hs : Tendsto (fun a ↦ c / t a) l (𝓝 (c / t₀)) :=
    tendsto_const_nhds.div ht hp.ne'
  have hb : Tendsto (fun a ↦ (B + d a) / t a) l (𝓝 ((B + d₀) / t₀)) :=
    (hd.const_add B).div ht hp.ne'
  filter_upwards [ht.eventually (lt_mem_nhds hp),
    hs.eventually (lt_mem_nhds (half_lt_self hk)),
    hb.eventually (gt_mem_nhds (show (B + d₀) / t₀ < D from lt_add_one _))]
    with a hta hsa hba
  intro i y hy
  rw [Real.norm_of_nonneg (hψ.nonneg _)]
  apply hψ.anti
  calc
    _ ≤ c / t a * i - (B + d a) / t a :=
      sub_le_sub (mul_le_mul_of_nonneg_right hsa.le (Nat.cast_nonneg i)) hba.le
    _ = (c * i - B - d a) / t a := by ring
    _ ≤ _ := div_le_div_of_nonneg_right (sub_le_sub hy le_rfl) hta.le


/-- The sum of penalties converges for any positive-width trial. -/
theorem Kernel.summable (hψ : Kernel ψ) (hc : 0 < c)
    (hE : ∀ i : ℕ, c * i - B ≤ E i) (d₀ : ℝ) (hp : 0 < t₀) :
    Summable fun i ↦ ψ ((E i - d₀) / t₀) := by
  apply (hψ.summable_affine (div_pos hc hp) ((B + d₀) / t₀)).of_norm_bounded
  intro i
  rw [Real.norm_of_nonneg (hψ.nonneg _)]
  apply hψ.anti
  calc
    _ = (c * i - B - d₀) / t₀ := by ring
    _ ≤ _ := div_le_div_of_nonneg_right (sub_le_sub (hE i) le_rfl) hp.le

/-- Continuity of the infinite penalty along a moving positive-width trial. -/
theorem Kernel.tendsto_tsum (hψ : Kernel ψ) (hc : 0 < c)
    (hE : ∀ i : ℕ, c * i - B ≤ E i)
    (hd : Tendsto d l (𝓝 d₀)) (ht : Tendsto t l (𝓝 t₀)) (hp : 0 < t₀) :
    Tendsto (fun a ↦ ∑' i, ψ ((E i - d a) / t a)) l (𝓝 (∑' i, ψ ((E i - d₀) / t₀))) := by
  obtain ⟨u,hu,_,hbound⟩ := hψ.envelope hc B hd ht hp
  refine tendsto_tsum_of_dominated_convergence
    (f := fun a i ↦ ψ ((E i - d a) / t a)) hu (fun i ↦ ?_) ?_
  · exact hψ.cont.continuousAt.tendsto.comp ((hd.const_sub (E i)).div ht hp.ne')
  · exact hbound.mono fun _ ha i ↦ ha i (E i) (hE i)

/-- The finite sum may change both its marks and its truncation point.
No convergence rate relating the two is required. -/
theorem Kernel.tendsto_sum (hψ : Kernel ψ) (hc : 0 < c)
    {N : ι → ℕ} (hN : Tendsto N l atTop)
    (hY : ∀ i, Tendsto (fun a ↦ Y a i) l (𝓝 (E i)))
    (hlow : ∀ᶠ a in l, ∀ i < N a, c * i - B ≤ Y a i)
    (hd : Tendsto d l (𝓝 d₀)) (ht : Tendsto t l (𝓝 t₀)) (hp : 0 < t₀) :
    Tendsto (fun a ↦ ∑ i ∈ Finset.range (N a), ψ ((Y a i - d a) / t a)) l
      (𝓝 (∑' i, ψ ((E i - d₀) / t₀))) := by
  obtain ⟨u,hu,hpos,hbound⟩ := hψ.envelope hc B hd ht hp
  let f (a : ι) (i : ℕ) := if i < N a then ψ ((Y a i - d a) / t a) else 0
  have hf (i : ℕ) : Tendsto (fun a ↦ f a i) l (𝓝 (ψ ((E i - d₀) / t₀))) := by
    apply (hψ.cont.continuousAt.tendsto.comp (((hY i).sub hd).div ht hp.ne')).congr'
    filter_upwards [hN.eventually (eventually_gt_atTop i)] with a ha
    exact (ite_eq_left ha).symm
  have hb : ∀ᶠ a in l, ∀ i, ‖f a i‖ ≤ u i := by
    filter_upwards [hbound,hlow] with a ha hla
    intro i
    by_cases hi : i < N a
    · simpa only [f,ite_eq_left hi] using ha i _ (hla i hi)
    · simpa only [f,ite_eq_right hi,norm_zero] using hpos i
  apply (tendsto_tsum_of_dominated_convergence hu hf hb).congr
  intro a
  rw [tsum_eq_sum (s := Finset.range (N a))]
  · exact Finset.sum_congr rfl fun i hi ↦ ite_eq_left (Finset.mem_range.mp hi)
  · exact fun i hi ↦ ite_eq_right (mt Finset.mem_range.mpr hi)

variable {X : Type*} [TopologicalSpace X] {K : Set X}

/-- Uniform convergence on every compact set of continuous positive-width
trials, for instance when fitting a shared width to several edges. -/
theorem Kernel.uniform_sum (hψ : Kernel ψ) (hc : 0 < c) [l.NeBot]
    {N : ι → ℕ} (hN : Tendsto N l atTop)
    (hY : ∀ i, Tendsto (fun a ↦ Y a i) l (𝓝 (E i)))
    (hlow : ∀ᶠ a in l, ∀ i < N a, c * i - B ≤ Y a i)
    {d t : X → ℝ} (hK : IsCompact K) (hd : ContinuousOn d K) (ht : ContinuousOn t K)
    (hp : ∀ x ∈ K, 0 < t x) :
    TendstoUniformlyOn (fun a x ↦ ∑ i ∈ Finset.range (N a), ψ ((Y a i - d x) / t x))
      (fun x ↦ ∑' i, ψ ((E i - d x) / t x)) l K := by
  have hE (i : ℕ) : c * i - B ≤ E i := by
    apply ge_of_tendsto (hY i)
    filter_upwards [hlow,hN.eventually (eventually_gt_atTop i)] with a ha hi
    exact ha i hi
  apply (tendstoLocallyUniformlyOn_iff_tendstoUniformlyOn_of_compact hK).mp
  apply tendstoLocallyUniformlyOn_iff_forall_tendsto.mpr
  intro x hx
  have h₁ : Tendsto Prod.fst (l ×ˢ 𝓝[K] x) l := tendsto_fst
  have h₂ : Tendsto Prod.snd (l ×ˢ 𝓝[K] x) (𝓝[K] x) := tendsto_snd
  have hd' := (hd x hx).tendsto.comp h₂
  have ht' := (ht x hx).tendsto.comp h₂
  have hlim := hψ.tendsto_tsum hc hE hd' ht' (hp x hx)
  have hsample := hψ.tendsto_sum hc (Y := fun p : ι × X ↦ Y p.1)
    (hN.comp h₁) (fun i ↦ (hY i).comp h₁) (h₁.eventually hlow) hd' ht' (hp x hx)
  exact (hlim.prodMk_nhds hsample).mono_right (nhds_le_uniformity _)

/-- In particular truncating a single series is uniform on compact trials. -/
theorem Kernel.uniform_truncation (hψ : Kernel ψ) (hc : 0 < c)
    (hE : ∀ i : ℕ, c * i - B ≤ E i)
    {d t : X → ℝ} (hK : IsCompact K) (hd : ContinuousOn d K) (ht : ContinuousOn t K)
    (hp : ∀ x ∈ K, 0 < t x) :
    TendstoUniformlyOn (fun n x ↦ ∑ i ∈ Finset.range n, ψ ((E i - d x) / t x))
      (fun x ↦ ∑' i, ψ ((E i - d x) / t x)) atTop K :=
  hψ.uniform_sum hc (Y := fun _ : ℕ ↦ E) tendsto_id (fun _ ↦ tendsto_const_nhds)
    (.of_forall fun _ i _ ↦ hE i) hK hd ht hp

end Asymptotics.SmoothingPenalty
