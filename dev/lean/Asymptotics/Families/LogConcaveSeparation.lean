module

public import Asymptotics.Families.LogConcavePopulation
public import Asymptotics.Families.LogConcavePointwise
public import Asymptotics.Families.LogConcavePeak
public import Asymptotics.Families.LogConcaveSample

set_option linter.style.header false

/-! # Uniform separation of log-concave alternatives

If a class of normalized log-concave alternatives cannot approximate
the true log density pointwise, the entire class loses a fixed amount
of mean log likelihood with probability tending to one. The supports
can move, including closed endpoints in contact with observations.

## Deviations

The reference log density is finite and continuous on the real line
and integrable under its own law. Only feasible trials enter the comparison.
No measurability of the parameter index or of the supremum is required.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.LogConcaveFit
open SupportEmpiricalIntervals TauCeti.Probability Face

variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {f : ℝ → ℝ}
    {α : Type*} {D : α → Set ℝ} {g : α → ℝ → ℝ}

private theorem separate (hf : Continuous f) (hi : Integrable f ν)
    (hν : ν = volume.withDensity (fun z ↦ ENNReal.ofReal (exp (f z))))
    (hw : ∀ a b : ℝ, a < b → 0 < ν (Ioo a b))
    (hg : ∀ p, Density (D p) (g p))
    (hsep : ∀ p : ℕ → α, (∀ y, Tendsto (fun n ↦ g (p n) y) atTop (𝓝 (f y))) → False)
    {B : ℝ} (hB : 0 < B) :
    ∃ ε > (0:ℝ), ∀ p : α, (∀ z ∈ D p, exp (g p z) ≤ B) →
      ∃ K > (0:ℝ), (∫ z, (D p).indicator (fun x ↦ max (g p x + K) 0) z ∂ν) +
        (B + K) * (2 * ε) < (∫ z, f z ∂ν) + K - 2 * ε := by
  by_contra! h
  let r (n : ℕ) : ℝ := 1 / ((n:ℝ)+1)
  have hr : Tendsto r atTop (𝓝 0) := by
    simpa only [r, one_div, Pi.inv_def] using
      (tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop :
        Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop).inv_tendsto_atTop
  choose p hp hfit using fun n ↦ h (r n) (by unfold r; positivity)
  apply hsep p
  have hwit (a b : ℝ) (hab : a < b) (ε : ℝ) (hε : 0 < ε) :
      ∀ᶠ n in atTop, ∃ z ∈ Ioo a b, z ∈ D (p n) ∧ |g (p n) z - f z| < ε := by
    obtain ⟨K,hK,η,hη,hgap⟩ := window_penalty hf.measurable hi hν
      measurableSet_Ioo (hw a b hab) hε
    have ht : Tendsto (fun n ↦ (B + K) * (2 * r n) + 2 * r n) atTop (𝓝 0) := by
      simpa using ((hr.const_mul 2).const_mul (B+K)).add (hr.const_mul 2)
    filter_upwards [ht.eventually (gt_mem_nhds hη)] with n hn
    by_contra! hmiss
    have H := hg (p n)
    have hpen := hgap H (clipped_integrable ν H.support H.meas hB hK (hp n)) hmiss
    linarith only [hn, hpen, hfit n K hK]
  exact fun y ↦ (pointwise hf (fun n ↦ (hg (p n)).concave) hwit y).2

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem clip_mean [IsProbabilityMeasure P] (s : IIDSample P ν) (n : ℕ) (w : Ω)
    {A : Set ℝ} {l : ℝ → ℝ} (ha : MeasurableSet A) (hl : Measurable l)
    (hy : ∀ j : Fin (n+1), s.obs j w ∈ A) (K : ℝ) :
    empiricalMean s l (n+1) w + K ≤
      ∫ z, A.indicator (fun x ↦ max (l x + K) 0) z
        ∂(empiricalMeasure (fun j ↦ s.obs j w) n : Measure ℝ) := by
  rw [integral_empirical_eq s w n (((hl.add_const K).max measurable_const).indicator ha),
    mean_eq_fin, mean_eq_fin]
  have h : (∑ j : Fin (n+1), (l (s.obs j w) + K)) ≤
      ∑ j : Fin (n+1), A.indicator (fun x ↦ max (l x + K) 0) (s.obs j w) := by
    apply Finset.sum_le_sum
    intro j _
    rw [indicator_of_mem (hy j)]
    exact le_max_left _ _
  rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul] at h
  have hh := div_le_div_of_nonneg_right h (show (0:ℝ) ≤ ((n+1:ℕ):ℝ) by positivity)
  rwa [add_div, mul_div_cancel_left₀ _ (show ((n+1:ℕ):ℝ) ≠ 0 by positivity)] at hh

/-- A positive simultaneous gap in mean log likelihood for every feasible trial. -/
theorem uniform_gap [IsProbabilityMeasure P] [NullSingletonClass ν]
    (s : IIDSample P ν) (hf : Continuous f) (hi : Integrable f ν)
    (hν : ν = volume.withDensity (fun z ↦ ENNReal.ofReal (exp (f z))))
    (hw : ∀ a b : ℝ, a < b → 0 < ν (Ioo a b))
    (hg : ∀ p, Density (D p) (g p))
    (hsep : ∀ p : ℕ → α, (∀ y, Tendsto (fun n ↦ g (p n) y) atTop (𝓝 (f y))) → False) :
    ∃ η > (0:ℝ), ∀ᶠ i in highProbability P, ∀ p : α,
      (∀ j : Fin i.1, s.obs j i.2 ∈ D p) →
      empiricalMean s (g p) i.1 i.2 < empiricalMean s f i.1 i.2 - η := by
  obtain ⟨d,hd,hs⟩ := typical s hw hf.measurable hi
  let c := (∫ z, f z ∂ν) - 2
  obtain ⟨B,hB,hpeak⟩ := uniform_peak (c := c) hd
  obtain ⟨ε,hε,hpen⟩ := separate hf hi hν hw hg hsep hB
  let δ := min ε 1
  have hδ : 0 < δ := lt_min hε one_pos
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hs δ hδ] with i hi'
  obtain ⟨n,hn,hks,hf',hdev⟩ := hi'
  rw [hn]
  intro p hy
  by_contra! hfit
  have hL : c ≤ empiricalMean s (g p) (n+1) i.2 := by
    unfold c
    linarith only [hf', hfit, show δ ≤ 1 from min_le_right _ _]
  rw [mean_eq_fin] at hL
  have H := hg p
  have hp := hpeak (fun j : Fin (n+1) ↦ s.obs j i.2) (Nat.succ_pos _) (D p) (g p)
    hy H.concave H.integrable H.mass hdev hL
  obtain ⟨K,hK,hgap⟩ := hpen p hp
  let μ : Measure ℝ := empiricalMeasure (fun j ↦ s.obs j i.2) n
  have hcmp := clipped_upper μ ν H.support H.meas H.concave H.integrable hB hK hp
  have hm := clip_mean s n i.2 H.support H.meas hy K
  have hδε : δ ≤ ε := min_le_left _ _
  have hks' : kolmogorovSmirnovDist μ ν ≤ ε := hks.le.trans hδε
  have hb := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hks' (show (0:ℝ) ≤ 2 by norm_num))
    (add_pos hB hK).le
  linarith only [hgap, hcmp, hm, hδε, hb, hf', hfit]

end Asymptotics.LogConcaveFit
end
