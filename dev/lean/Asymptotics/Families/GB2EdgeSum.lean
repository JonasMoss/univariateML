module

public import Mathlib.MeasureTheory.Integral.DominatedConvergence
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic

set_option linter.style.header false

/-! # Lower bound for costs at growing ranks

A step function places the ith cost on a half-open interval of length
one over the rank scale. Clipping at the integrable limit gives the
Fatou bound by dominated convergence. Only the sampled values of the
costs enter, so no measurability of the moving cost functions is needed.

## Deviations

This is pathwise. Convergence of rescaled depths is a hypothesis, and
the rank convention starts at zero.
-/

@[expose] public section
open MeasureTheory Real Set Filter Topology
namespace Asymptotics.GB2Edge

private theorem step_integral {H : ℝ} (hH : 0 < H) (N : ℕ) (c : ℕ → ℝ)
    (hc : ∀ i, 0 ≤ c i) :
    ∃ F : ℝ → ℝ, Integrable F volume ∧ (∀ v, 0 ≤ F v) ∧
      (∫ v, F v) = (∑ i ∈ Finset.range N, c i) / H ∧
      ∀ v : ℝ, 0 < v → v < N / H → F v = c ⌊H * v⌋₊ := by
  let I (i : ℕ) := Ico ((i:ℝ) / H) (((i:ℝ)+1)/H)
  let W (i : ℕ) := (I i).indicator (fun _ ↦ c i)
  have hi (i : ℕ) (_ : i ∈ Finset.range N) : Integrable (W i) volume :=
    (integrableOn_const (by simp [I])).integrable_indicator measurableSet_Ico
  refine ⟨fun v ↦ ∑ i ∈ Finset.range N, W i v, integrable_finsetSum _ hi,
    fun v ↦ Finset.sum_nonneg fun i _ ↦ indicator_nonneg (fun _ _ ↦ hc i) v, ?_, ?_⟩
  · rw [integral_finsetSum _ hi, Finset.sum_div]
    apply Finset.sum_congr rfl
    intro i _
    unfold W I
    rw [integral_indicator_const _ measurableSet_Ico, volume_real_Ico, ← sub_div,
      add_sub_cancel_left, max_eq_left (one_div_nonneg.mpr hH.le),
      smul_eq_mul, one_div, div_eq_inv_mul]
  · intro v hv hvN
    have hv' := (mul_pos hH hv).le
    have hn := (Nat.floor_lt hv').mpr ((lt_div_iff₀' hH).mp hvN)
    have hm (i : ℕ) : v ∈ I i ↔ ⌊H * v⌋₊ = i := by
      rw [Nat.floor_eq_iff hv', mem_Ico, div_le_iff₀' hH, lt_div_iff₀' hH]
    change (∑ i ∈ Finset.range N, W i v) = _
    rw [Finset.sum_eq_single_of_mem _ (Finset.mem_range.mpr hn),
      show W ⌊H * v⌋₊ v = c ⌊H * v⌋₊ from indicator_of_mem ((hm _).mpr rfl) _]
    exact fun i _ hi ↦ indicator_of_notMem (mt (hm i).mp hi.symm) _

/-- Every strict lower bound on the limiting positive-half-line integral
eventually bounds the normalized discrete cost from below. -/
theorem sum_lower {H : ℕ → ℝ} {N : ℕ → ℕ} {Y : ℕ → ℕ → ℝ}
    (hH : ∀ n, 0 < H n) (_ht : Tendsto H atTop atTop)
    (hN : Tendsto (fun n ↦ (N n : ℝ) / H n) atTop atTop)
    (hy : ∀ v : ℝ, 0 < v → Tendsto (fun n ↦ Y n ⌊H n * v⌋₊ / H n) atTop (𝓝 v))
    {g : ℕ → ℝ → ℝ} {f : ℝ → ℝ} (hg : ∀ n z, 0 ≤ g n z)
    (hf : IntegrableOn f (Ioi 0) volume)
    (hlim : ∀ v : ℝ, 0 < v → ∀ z : ℕ → ℝ, Tendsto z atTop (𝓝 v) →
      Tendsto (fun n ↦ g n (z n)) atTop (𝓝 (f v)))
    {a : ℝ} (ha : a < ∫ v in Ioi 0, f v) :
    ∀ᶠ n in atTop, a < (∑ i ∈ Finset.range (N n), g n (Y n i / H n)) / H n := by
  choose F hi hpos hsum he using fun n ↦ step_integral (hH n) (N n)
    (fun i ↦ g n (Y n i / H n)) (fun _ ↦ hg n _)
  have ht (v : ℝ) (hv : 0 < v) : Tendsto (fun n ↦ F n v) atTop (𝓝 (f v)) := by
    apply (hlim v hv _ (hy v hv)).congr'
    filter_upwards [hN.eventually (eventually_gt_atTop v)] with n hn
    exact (he n v hv hn).symm
  let μ := volume.restrict (Ioi (0:ℝ))
  have hfi : Integrable f μ := hf
  let L (n : ℕ) (v : ℝ) := min (F n v) (f v)
  have hm (n : ℕ) : AEStronglyMeasurable (L n) μ :=
    ((hi n).integrableOn.aemeasurable.min hfi.aemeasurable).aestronglyMeasurable
  have hb (n : ℕ) : ∀ᵐ v ∂μ, ‖L n v‖ ≤ |f v| := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with v hv
    have hfv : 0 ≤ f v := ge_of_tendsto (ht v hv) (.of_forall fun j ↦ hpos j v)
    have hL : 0 ≤ L n v := le_min (hpos n v) hfv
    rw [Real.norm_of_nonneg hL, abs_of_nonneg hfv]
    exact min_le_right _ _
  have hlim' : ∀ᵐ v ∂μ, Tendsto (fun n ↦ L n v) atTop (𝓝 (f v)) := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with v hv
    simpa only [min_self] using (ht v hv).min (tendsto_const_nhds (x := f v))
  have t := tendsto_integral_of_dominated_convergence _ hm hfi.abs hb hlim'
  filter_upwards [t.eventually (lt_mem_nhds ha)] with n hn
  rw [← hsum n]
  exact lt_of_lt_of_le hn ((integral_mono (hfi.abs.mono' (hm n) (hb n))
    (hi n).integrableOn (fun _ ↦ min_le_left _ _)).trans
    (setIntegral_le_integral (hi n) (ae_of_all _ (hpos n))))

end Asymptotics.GB2Edge
end
